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
from vehicle_lang.searching import search
from vehicle_lang.training import load_loss_functions

SPEC_PATH = Path(__file__).parent / "data" / "test_tensor_records.vcl"

# The properties in the specification.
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


def require_pytorch() -> Tuple[Any, Any]:
    torch_module = pytest.importorskip(
        "torch",
        reason="PyTorch extra is required for PyTorch @tensor record tests",
    )
    loss_module = pytest.importorskip(
        "vehicle_lang.backend.pytorch",
        reason="vehicle_lang[pytorch] extra is not installed",
    )
    return torch_module, loss_module


def require_tensorflow() -> Tuple[Any, Any]:
    tf_module = pytest.importorskip(
        "tensorflow",
        reason="TensorFlow extra is required for TensorFlow @tensor record tests",
    )
    loss_module = pytest.importorskip(
        "vehicle_lang.backend.tensorflow",
        reason="vehicle_lang[tensorflow] extra is not installed",
    )
    return tf_module, loss_module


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


@pytest.mark.parametrize("property_name", PROPERTIES)  # type: ignore[untyped-decorator]
def test_tensor_records_training_pytorch(property_name: str) -> None:
    torch, loss_pt = require_pytorch()
    declarations = load_loss_functions(
        SPEC_PATH, backend=loss_pt.PyTorchBackend(), logic=vcl.DL2DifferentiableLogic()
    )

    torch.manual_seed(0)
    pair_model = torch.nn.Linear(2, 2)
    image_model = torch.nn.Sequential(torch.nn.Flatten(), torch.nn.Linear(4, 2))

    def pair_network(x: Any) -> Any:
        assert tuple(x.shape) == (1, 2), f"`f` was given a tensor of shape {x.shape}"
        return pair_model(x)

    def image_network(x: Any) -> Any:
        assert tuple(x.shape) == (1, 2, 2), f"`g` was given a tensor of shape {x.shape}"
        return image_model(x)

    points = tuple(torch.tensor(point) for point in POINTS)
    model = image_model if property_name in USES_IMAGE_NETWORK else pair_model

    loss = declarations[property_name](
        **loss_arguments(property_name, pair_network, image_network, points)
    )
    loss.backward()

    assert torch.isfinite(loss), f"Loss for {property_name} is not finite: {loss}"
    for parameter in model.parameters():
        assert parameter.grad is not None, f"No gradient flows for {property_name}"


@pytest.mark.parametrize("property_name", PROPERTIES)  # type: ignore[untyped-decorator]
def test_tensor_records_training_tensorflow(property_name: str) -> None:
    tf, loss_tf = require_tensorflow()
    declarations = load_loss_functions(
        SPEC_PATH,
        backend=loss_tf.TensorFlowBackend(),
        logic=vcl.DL2DifferentiableLogic(),
    )

    tf.random.set_seed(0)
    pair_model = tf.keras.Sequential(
        [tf.keras.layers.Input(shape=(2,)), tf.keras.layers.Dense(2)]
    )
    image_model = tf.keras.Sequential(
        [
            tf.keras.layers.Input(shape=(2, 2)),
            tf.keras.layers.Flatten(),
            tf.keras.layers.Dense(2),
        ]
    )

    def pair_network(x: Any) -> Any:
        assert tuple(x.shape) == (1, 2), f"`f` was given a tensor of shape {x.shape}"
        return pair_model(x)

    def image_network(x: Any) -> Any:
        assert tuple(x.shape) == (1, 2, 2), f"`g` was given a tensor of shape {x.shape}"
        return image_model(x)

    points = tuple(tf.constant(point) for point in POINTS)
    model = image_model if property_name in USES_IMAGE_NETWORK else pair_model

    with tf.GradientTape() as tape:
        loss = declarations[property_name](
            **loss_arguments(property_name, pair_network, image_network, points)
        )
    gradients = tape.gradient(loss, model.trainable_variables)

    assert bool(tf.math.is_finite(loss)), (
        f"Loss for {property_name} is not finite: {loss}"
    )
    for gradient in gradients:
        assert gradient is not None, f"No gradient flows for {property_name}"


def test_tensor_records_dataset_value_pytorch() -> None:
    """The fields of a `@tensor` record in a dataset are the rows of its tensor."""
    torch, loss_pt = require_pytorch()
    declarations = load_loss_functions(
        SPEC_PATH, backend=loss_pt.PyTorchBackend(), logic=vcl.DL2DifferentiableLogic()
    )

    # `dataset` states `(f p).a >= p.b` for every point `p`, which holds for the
    # network that swaps its inputs...
    def swap(x: Any) -> Any:
        return torch.flip(x, dims=[1])

    points = tuple(torch.tensor(point) for point in POINTS)
    assert declarations["dataset"](n=len(points), f=swap, points=points) == 0

    # ... but not for the network that returns zero.
    def zero(x: Any) -> Any:
        return torch.zeros(1, 2)

    assert declarations["dataset"](n=len(points), f=zero, points=points) > 0


def test_tensor_records_search_pytorch() -> None:
    torch, loss_pt = require_pytorch()

    # A network that swaps its inputs.
    model = torch.nn.Linear(2, 2, bias=False)
    with torch.no_grad():
        model.weight.copy_(torch.tensor([[0.0, 1.0], [1.0, 0.0]]))

    def image_network(x: Any) -> Any:
        return torch.sum(x, dim=1)

    search_results = search(
        SPEC_PATH,
        backend=loss_pt.PyTorchBackend(),
        logic=vcl.DL2DifferentiableLogic(),
        # Search cannot yet be used for properties that quantify over the
        # indices of a dataset.
        declarations=["networkIO", "nestedInPlainRecord"],
        networks={"f": model, "g": image_network},
        num_searches=3,
    )

    assert set(search_results) == {"networkIO", "nestedInPlainRecord"}

    # `networkIO` states `x.b >= x.a` for the swapping network, so any
    # counter-example found must violate it. The variable `x` is a tensor
    # whose elements are the fields of the record.
    for samples in search_results["networkIO"]:
        for sample in samples:
            assert set(sample) == {"x"}
            x = sample["x"]
            assert tuple(x.shape) == (2,)
            assert x[1] < x[0]

    # `nestedInPlainRecord` quantifies over a record that is not annotated
    # with `@tensor`, so its fields are searched for separately.
    for samples in search_results["nestedInPlainRecord"]:
        for sample in samples:
            assert set(sample) == {"r.point", "r.weight"}
            assert tuple(sample["r.point"].shape) == (2,)
            assert tuple(sample["r.weight"].shape) == ()
