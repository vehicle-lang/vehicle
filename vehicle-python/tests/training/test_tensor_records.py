"""Test that specifications using `@tensor` records can be used for training and search.

`@tensor` records are compiled away into the tensors that underlie them, so the
networks, datasets and quantified variables of type `Pair` are all tensors of
shape [2], and those of type `Image` are tensors of shape [2, 2]. The networks
are also given a batch dimension, as they are declared to have one.
"""

from pathlib import Path
from typing import Any, Callable, Dict, Tuple

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.common.progress import Falsified
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Flatten, Framework, Linear
from ..helpers.paths import DATA_PATH
from ..helpers.progress import counterexample_values, property_results
from ..helpers.searching import compile_and_search

SPEC_PATH = DATA_PATH / "test_tensor_records.vcl"
# The specification of a dataset of `@tensor` records, which cannot be searched.
DATASET_SPEC_PATH = DATA_PATH / "test_tensor_records_dataset.vcl"

# The properties in the specifications.
PROPERTIES = [
    "networkIO",
    "literalAndProjection",
    "tensorFields",
    "nestedInPlainRecord",
    "dataset",
]

# The properties that use each network.
USES_IMAGE_NETWORK = {"tensorFields"}

# The values of the points in the dataset `points`.
POINTS = [[0.1, 0.2], [0.3, -0.4], [0.5, 0.6]]

# A network that swaps the fields of a `Pair`.
SWAP = Linear([[0.0, 1.0], [1.0, 0.0]])


def loss_arguments(
    property_name: str,
    pair_network: Callable[[Any], Any],
    image_network: Callable[[Any], Any],
    points: Tuple[Any, ...],
) -> Dict[str, Any]:
    """The arguments that the loss function for the property takes."""
    if property_name in USES_IMAGE_NETWORK:
        return {"g": image_network}
    if property_name == "dataset":
        return {"n": len(points), "f": pair_network, "points": points}
    return {"f": pair_network}


# The variables that are sampled when training.
SAMPLED_VARIABLES = ["x", "r.point", "r.weight"]


def _load(framework: Framework, specification: Path = SPEC_PATH) -> Dict[str, Any]:
    # These tests only check the values and gradients of the losses, not how
    # good the search is, so use a cheap sampler. The variables of the record
    # in `nestedInPlainRecord` are sampled in nested loops, which with the
    # default sampler is slow. Will be fixed when samplers optimise
    # over multiple variables at once.
    sampler = framework.default_sampler(num_samples=2, num_steps=1)
    return load_loss_functions(
        specification,
        backend=framework.backend(),
        logic=vcl.DL2DifferentiableLogic(),
        samplers={name: sampler for name in SAMPLED_VARIABLES},
    )


@pytest.mark.parametrize("property_name", PROPERTIES)  # type: ignore[untyped-decorator]
def test_tensor_records_training(framework: Framework, property_name: str) -> None:
    specification = DATASET_SPEC_PATH if property_name == "dataset" else SPEC_PATH
    declarations = _load(framework, specification)
    framework.seed(0)
    pair_model = framework.network(Linear.random(2, 2))
    image_model = framework.network(Flatten(), Linear.random(4, 2))

    def pair_network(x: Any) -> Any:
        assert tuple(x.shape) == (1, 2), f"`f` was given a tensor of shape {x.shape}"
        return pair_model(x)

    def image_network(x: Any) -> Any:
        assert tuple(x.shape) == (1, 2, 2), f"`g` was given a tensor of shape {x.shape}"
        return image_model(x)

    points = tuple(framework.tensor(point) for point in POINTS)
    model = image_model if property_name in USES_IMAGE_NETWORK else pair_model

    loss, gradients = framework.loss_and_gradients(
        model,
        lambda: declarations[property_name](
            **loss_arguments(property_name, pair_network, image_network, points)
        ),
    )

    assert framework.is_finite(loss), f"Loss for {property_name} is not finite: {loss}"
    for gradient in gradients:
        assert gradient is not None, f"No gradient flows for {property_name}"


def test_tensor_records_dataset_value(framework: Framework) -> None:
    """The fields of a `@tensor` record in a dataset are the rows of its tensor."""
    declarations = _load(framework, DATASET_SPEC_PATH)
    points = tuple(framework.tensor(point) for point in POINTS)

    # `dataset` states `(f p).a >= p.b` for every point `p`, which holds for the
    # network that swaps its inputs...
    swap = framework.network(SWAP)
    loss = declarations["dataset"](n=len(points), f=swap, points=points)
    assert framework.to_python(loss) == 0

    # ... but not for the network that returns zero.
    def zero(x: Any) -> Any:
        return framework.tensor([[0.0, 0.0]])

    loss = declarations["dataset"](n=len(points), f=zero, points=points)
    assert framework.to_python(loss) > 0


def test_tensor_records_search(framework: Framework, tmp_path: Path) -> None:
    # Sums the rows of an `Image`.
    image_network = framework.network(
        Flatten(), Linear([[1.0, 0.0, 1.0, 0.0], [0.0, 1.0, 0.0, 1.0]])
    )

    events = compile_and_search(
        SPEC_PATH,
        tmp_path / "cache",
        backend=framework.backend(),
        logic=vcl.DL2DifferentiableLogic(),
        networks={"f": framework.network(SWAP), "g": image_network},
        num_restarts=3,
    )
    results = property_results(list(events))

    assert set(results) == {
        "networkIO",
        "literalAndProjection",
        "tensorFields",
        "nestedInPlainRecord",
    }

    # `networkIO` states `x.b >= x.a` for the swapping network, so any
    # counter-example found must violate it. The variable `x` is a `@tensor`
    # record, whose value is given by the value of each field.
    if isinstance(results["networkIO"], Falsified):
        counterexample = results["networkIO"].counterexample()
        assert counterexample is not None
        [(name, x)] = counterexample.variables.items()
        assert name == "x" and x.type_name == "Pair"
        assert isinstance(x.value, dict) and set(x.value) == {"a", "b"}
        assert float(x.value["b"]) < float(x.value["a"])

    # `nestedInPlainRecord` quantifies over a record that is not annotated
    # with `@tensor`, so its fields are searched for separately.
    if isinstance(results["nestedInPlainRecord"], Falsified):
        values = counterexample_values(results["nestedInPlainRecord"])
        assert set(values) == {"r.point", "r.weight"}
        assert set(values["r.point"]) == {"a", "b"}
        assert tuple(values["r.point"]["a"].shape) == ()
        assert tuple(values["r.weight"].shape) == ()
