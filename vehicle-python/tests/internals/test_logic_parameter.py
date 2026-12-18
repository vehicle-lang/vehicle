################
## Tensorflow ##
################

import pytest
from vehicle_lang.common import CustomDifferentiableLogic
from vehicle_lang.training import load_loss_functions

tf = pytest.importorskip(
    "tensorflow",
    reason="TensorFlow extra is required for this test",
)

###################
## Other imports ##
###################

from typing import Any

import vehicle_lang.backend.tensorflow as vcl_tf
from vehicle_lang.common import DL2DifferentiableLogic, QLLAdditiveDifferentiableLogic

from ..config import PYTHON_TEST_SPECS_PATH

##########
## Test ##
##########


def test_loss_parameter() -> None:
    loss_fn = load_loss_functions(
        specification=PYTHON_TEST_SPECS_PATH / "test_logic_parameters.vcl",
        backend=vcl_tf.TensorFlowBackend(),
        logic=CustomDifferentiableLogic("capucciAdditive"),
    )["property"]

    loss = loss_fn(
        p=1,
        f=lambda x: x,
    )
    print(loss)


def test_loss_parameter_inlined() -> None:
    """
    Tests that the values of parameters passed to `load_loss_functions` are
    inlined, and so are no longer arguments of the loss functions.
    """
    loss_fn = load_loss_functions(
        specification=PYTHON_TEST_SPECS_PATH / "test_logic_parameters.vcl",
        backend=vcl_tf.TensorFlowBackend(),
        logic=CustomDifferentiableLogic("capucciAdditive"),
        parameters={"p": 1},
    )["property"]

    loss = loss_fn(f=lambda x: x)
    assert bool(tf.math.is_finite(loss))


def test_custom_logic_parameter_inlined() -> None:
    """
    Tests that the values of parameters provided when creating a custom logic
    are inlined, and so are no longer arguments of the loss functions.
    """
    loss_fn = load_loss_functions(
        specification=PYTHON_TEST_SPECS_PATH / "test_logic_parameters.vcl",
        backend=vcl_tf.TensorFlowBackend(),
        logic=CustomDifferentiableLogic("capucciAdditive", p=1),
    )["property"]

    loss = loss_fn(f=lambda x: x)
    assert bool(tf.math.is_finite(loss))


def test_builtin_logic_parameter_as_argument() -> None:
    """
    Tests that if no value is provided for the parameter of the builtin
    `QLLAdditive` logic, it is an argument of the loss functions.
    """
    loss_fn = load_loss_functions(
        specification=PYTHON_TEST_SPECS_PATH / "test_qll_additive.vcl",
        backend=vcl_tf.TensorFlowBackend(),
        logic=QLLAdditiveDifferentiableLogic(),
    )["property"]

    loss = loss_fn(qllTemperature=1, f=lambda x: x)
    assert bool(tf.math.is_finite(loss))


def test_builtin_logic_parameter_inlined() -> None:
    """
    Tests that the value of the parameter of the builtin `QLLAdditive` logic is
    inlined if it is provided when creating the logic, which gives the same
    loss as passing it as an argument.
    """
    spec = PYTHON_TEST_SPECS_PATH / "test_qll_additive.vcl"
    inlined_loss_fn = load_loss_functions(
        specification=spec,
        backend=vcl_tf.TensorFlowBackend(),
        logic=QLLAdditiveDifferentiableLogic(qllTemperature=2),
    )["property"]
    argument_loss_fn = load_loss_functions(
        specification=spec,
        backend=vcl_tf.TensorFlowBackend(),
        logic=QLLAdditiveDifferentiableLogic(),
    )["property"]

    def network(x: Any) -> Any:
        return 2 * x

    inlined_loss = inlined_loss_fn(f=network)
    argument_loss = argument_loss_fn(qllTemperature=2, f=network)
    assert float(inlined_loss) == pytest.approx(float(argument_loss))


def test_builtin_logic_parameter_not_needed_by_other_logics() -> None:
    """
    Tests that the parameter of the builtin `QLLAdditive` logic is not needed
    when another logic is used.
    """
    loss_fn = load_loss_functions(
        specification=PYTHON_TEST_SPECS_PATH / "test_qll_additive.vcl",
        backend=vcl_tf.TensorFlowBackend(),
        logic=DL2DifferentiableLogic(),
    )["property"]

    loss_fn(f=lambda x: x)


def test_contradictory_parameter_values() -> None:
    """
    Tests that providing different values for a parameter via `parameters` and
    when creating the logic is an error.
    """
    with pytest.raises(ValueError, match="qllTemperature"):
        load_loss_functions(
            specification=PYTHON_TEST_SPECS_PATH / "test_qll_additive.vcl",
            backend=vcl_tf.TensorFlowBackend(),
            logic=QLLAdditiveDifferentiableLogic(qllTemperature=1),
            parameters={"qllTemperature": 2},
        )


def test_non_constant_parameter_value() -> None:
    """
    Tests that providing a value for a parameter that cannot be inlined is an
    error, as it should be passed to the loss functions instead.
    """
    with pytest.raises(TypeError, match="qllTemperature"):
        load_loss_functions(
            specification=PYTHON_TEST_SPECS_PATH / "test_qll_additive.vcl",
            backend=vcl_tf.TensorFlowBackend(),
            logic=QLLAdditiveDifferentiableLogic(qllTemperature=tf.constant([1.0])),
        )
