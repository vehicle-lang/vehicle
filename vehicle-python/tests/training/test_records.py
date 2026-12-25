"""Test that specifications using (non-tensor) records can be used for training and search."""

from pathlib import Path
from typing import Any, List

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.common.progress import Falsified
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework, Linear
from ..helpers.paths import DATA_PATH
from ..helpers.progress import counterexample_values, property_results
from ..helpers.searching import compile_and_search

SPEC_PATH = DATA_PATH / "test_records.vcl"

# The properties in the specification.
PROPERTIES = [
    "localRecord",
    "nestedRecord",
    "boolField",
    "boolFieldBothWays",
    "parameterisedRecord",
    "recordIf",
    "indexField",
]


# The variables that are sampled when training.
SAMPLED_VARIABLES = ["x", "r.point"]


def parameter_values(property_name: str, flag: Any) -> List[Any]:
    """The values of the parameters that the property takes before the network."""
    return [flag] if property_name == "recordIf" else []


# Only `recordIf` uses the flag, so only it is also tested with a tensor flag.
@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "property_name, tensor_flag",
    [*((name, False) for name in PROPERTIES), ("recordIf", True)],
)
def test_records_training(
    framework: Framework, property_name: str, tensor_flag: bool
) -> None:
    # This test only checks that the losses are finite and have gradients, not
    # how good the search is, so use a cheap sampler.
    sampler = framework.default_sampler(num_samples=2, num_steps=1)
    declarations = load_loss_functions(
        SPEC_PATH,
        backend=framework.backend(),
        logic=vcl.DL2DifferentiableLogic(),
        samplers={name: sampler for name in SAMPLED_VARIABLES},
    )
    framework.seed(0)
    model = framework.network(Linear.random(2, 2))
    flag = framework.tensor(True, "bool") if tensor_flag else True

    loss, gradients = framework.loss_and_gradients(
        model,
        lambda: declarations[property_name](
            *parameter_values(property_name, flag), model
        ),
    )

    assert framework.is_finite(loss), f"Loss for {property_name} is not finite: {loss}"
    for gradient in gradients:
        assert gradient is not None, f"No gradient flows for {property_name}"


def test_records_search(framework: Framework, tmp_path: Path) -> None:
    # A network that swaps its inputs.
    model = framework.network(Linear([[0.0, 1.0], [1.0, 0.0]]))

    events = compile_and_search(
        SPEC_PATH,
        tmp_path / "cache",
        backend=framework.backend(),
        logic=vcl.DL2DifferentiableLogic(),
        networks={"f": model},
        parameters={"flag": True},
        num_restarts=3,
    )
    results = property_results(list(events))

    assert set(results) == set(PROPERTIES)

    # `localRecord` states `x ! 1 >= x ! 0` for the swapping network, so any
    # counter-example found must violate it.
    if isinstance(results["localRecord"], Falsified):
        x = counterexample_values(results["localRecord"])["x"]
        assert float(x[1]) < float(x[0])
