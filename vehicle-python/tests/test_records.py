"""Test that specifications using (non-`@tensor`) records can be used for training and search."""

from pathlib import Path
from typing import Any, List, Tuple

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.searching import search
from vehicle_lang.training import load_loss_functions

SPEC_PATH = Path(__file__).parent / "data" / "test_records.vcl"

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


def require_pytorch() -> Tuple[Any, Any]:
    torch_module = pytest.importorskip(
        "torch",
        reason="PyTorch extra is required for PyTorch record tests",
    )
    loss_module = pytest.importorskip(
        "vehicle_lang.backend.pytorch",
        reason="vehicle_lang[pytorch] extra is not installed",
    )
    return torch_module, loss_module


def require_tensorflow() -> Tuple[Any, Any]:
    tf_module = pytest.importorskip(
        "tensorflow",
        reason="TensorFlow extra is required for TensorFlow record tests",
    )
    loss_module = pytest.importorskip(
        "vehicle_lang.backend.tensorflow",
        reason="vehicle_lang[tensorflow] extra is not installed",
    )
    return tf_module, loss_module


def parameter_values(property_name: str, flag: Any) -> List[Any]:
    """The values of the parameters that the property takes before the network."""
    return [flag] if property_name == "recordIf" else []


@pytest.mark.parametrize("property_name", PROPERTIES)  # type: ignore[untyped-decorator]
@pytest.mark.parametrize("tensor_flag", [False, True])  # type: ignore[untyped-decorator]
def test_records_training_pytorch(property_name: str, tensor_flag: bool) -> None:
    torch, loss_pt = require_pytorch()
    declarations = load_loss_functions(
        SPEC_PATH, backend=loss_pt.PyTorchBackend(), logic=vcl.DL2DifferentiableLogic()
    )

    torch.manual_seed(0)
    model = torch.nn.Linear(2, 2)
    flag = torch.tensor(True) if tensor_flag else True

    loss = declarations[property_name](*parameter_values(property_name, flag), model)
    loss.backward()

    assert torch.isfinite(loss), f"Loss for {property_name} is not finite: {loss}"
    for parameter in model.parameters():
        assert parameter.grad is not None, f"No gradient flows for {property_name}"


@pytest.mark.parametrize("property_name", PROPERTIES)  # type: ignore[untyped-decorator]
@pytest.mark.parametrize("tensor_flag", [False, True])  # type: ignore[untyped-decorator]
def test_records_training_tensorflow(property_name: str, tensor_flag: bool) -> None:
    tf, loss_tf = require_tensorflow()
    declarations = load_loss_functions(
        SPEC_PATH,
        backend=loss_tf.TensorFlowBackend(),
        logic=vcl.DL2DifferentiableLogic(),
    )

    tf.random.set_seed(0)
    model = tf.keras.Sequential(
        [tf.keras.layers.Input(shape=(2,)), tf.keras.layers.Dense(2)]
    )
    flag = tf.constant(True) if tensor_flag else True

    with tf.GradientTape() as tape:
        loss = declarations[property_name](
            *parameter_values(property_name, flag), model
        )
    gradients = tape.gradient(loss, model.trainable_variables)

    assert bool(tf.math.is_finite(loss)), (
        f"Loss for {property_name} is not finite: {loss}"
    )
    for gradient in gradients:
        assert gradient is not None, f"No gradient flows for {property_name}"


def test_records_search_pytorch() -> None:
    torch, loss_pt = require_pytorch()

    # A network that swaps its inputs.
    model = torch.nn.Linear(2, 2, bias=False)
    with torch.no_grad():
        model.weight.copy_(torch.tensor([[0.0, 1.0], [1.0, 0.0]]))

    search_results = search(
        SPEC_PATH,
        backend=loss_pt.PyTorchBackend(),
        logic=vcl.DL2DifferentiableLogic(),
        networks={"f": model},
        parameters={"flag": True},
        num_searches=3,
    )

    assert set(search_results) == set(PROPERTIES)

    # `localRecord` states `x ! 1 >= x ! 0` for the swapping network, so any
    # counter-example found must violate it.
    for samples in search_results["localRecord"]:
        for sample in samples:
            x = sample["x"]
            assert x[1] < x[0]
