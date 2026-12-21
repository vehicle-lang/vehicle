"""Tests for the parameters of differentiable logics in loss functions."""

from typing import Any

import pytest
from vehicle_lang.common import (
    CustomDifferentiableLogic,
    DL2DifferentiableLogic,
    QLLAdditiveDifferentiableLogic,
)
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework
from ..helpers.paths import DATA_PATH


def test_loss_parameter(framework: Framework) -> None:
    """
    Tests that a parameter of a custom logic that is not given a value is an
    argument of the loss functions, which gives the same loss as inlining it.
    """
    spec = DATA_PATH / "test_logic_parameters.vcl"
    # Sample at fixed points, so that the losses can be compared.
    points = [framework.tensor(point) for point in (0.25, 0.5, 0.75)]

    def load(**parameters: Any) -> Any:
        return load_loss_functions(
            specification=spec,
            backend=framework.backend(),
            logic=CustomDifferentiableLogic("capucciAdditive"),
            parameters=parameters,
            samplers={"x": framework.fixed_points_sampler(points)},
        )["property"]

    def network(x: Any) -> Any:
        return 2 * x

    argument_loss_fn = load()
    inlined_loss_fn = load(p=1)

    argument_loss = framework.to_python(argument_loss_fn(p=1, f=network))
    inlined_loss = framework.to_python(inlined_loss_fn(f=network))
    assert argument_loss == pytest.approx(inlined_loss)
    # The value of the argument is used.
    assert framework.to_python(argument_loss_fn(p=2, f=network)) != pytest.approx(
        argument_loss
    )


def test_loss_parameter_inlined(framework: Framework) -> None:
    """
    Tests that the values of parameters passed to `load_loss_functions` are
    inlined, and so are no longer arguments of the loss functions.
    """
    loss_fn = load_loss_functions(
        specification=DATA_PATH / "test_logic_parameters.vcl",
        backend=framework.backend(),
        logic=CustomDifferentiableLogic("capucciAdditive"),
        parameters={"p": 1},
    )["property"]

    loss = loss_fn(f=lambda x: x)
    assert framework.is_finite(loss)


def test_custom_logic_parameter_inlined(framework: Framework) -> None:
    """
    Tests that the values of parameters provided when creating a custom logic
    are inlined, and so are no longer arguments of the loss functions.
    """
    loss_fn = load_loss_functions(
        specification=DATA_PATH / "test_logic_parameters.vcl",
        backend=framework.backend(),
        logic=CustomDifferentiableLogic("capucciAdditive", p=1),
    )["property"]

    loss = loss_fn(f=lambda x: x)
    assert framework.is_finite(loss)


def test_builtin_logic_parameter_as_argument(framework: Framework) -> None:
    """
    Tests that if no value is provided for the parameter of the builtin
    `QLLAdditive` logic, it is an argument of the loss functions.
    """
    loss_fn = load_loss_functions(
        specification=DATA_PATH / "test_qll_additive.vcl",
        backend=framework.backend(),
        logic=QLLAdditiveDifferentiableLogic(),
    )["property"]

    loss = loss_fn(qllTemperature=1, f=lambda x: x)
    assert framework.is_finite(loss)


def test_builtin_logic_parameter_inlined(framework: Framework) -> None:
    """
    Tests that the value of the parameter of the builtin `QLLAdditive` logic is
    inlined if it is provided when creating the logic, which gives the same
    loss as passing it as an argument.
    """
    spec = DATA_PATH / "test_qll_additive.vcl"
    inlined_loss_fn = load_loss_functions(
        specification=spec,
        backend=framework.backend(),
        logic=QLLAdditiveDifferentiableLogic(qllTemperature=2),
    )["property"]
    argument_loss_fn = load_loss_functions(
        specification=spec,
        backend=framework.backend(),
        logic=QLLAdditiveDifferentiableLogic(),
    )["property"]

    def network(x: Any) -> Any:
        return 2 * x

    inlined_loss = inlined_loss_fn(f=network)
    argument_loss = argument_loss_fn(qllTemperature=2, f=network)
    assert float(inlined_loss) == pytest.approx(float(argument_loss))


def test_builtin_logic_parameter_not_needed_by_other_logics(
    framework: Framework,
) -> None:
    """
    Tests that the parameter of the builtin `QLLAdditive` logic is not needed
    when another logic is used.
    """
    loss_fn = load_loss_functions(
        specification=DATA_PATH / "test_qll_additive.vcl",
        backend=framework.backend(),
        logic=DL2DifferentiableLogic(),
    )["property"]

    loss_fn(f=lambda x: x)


def test_contradictory_parameter_values(framework: Framework) -> None:
    """
    Tests that providing different values for a parameter via `parameters` and
    when creating the logic is an error.
    """
    with pytest.raises(ValueError, match="qllTemperature"):
        load_loss_functions(
            specification=DATA_PATH / "test_qll_additive.vcl",
            backend=framework.backend(),
            logic=QLLAdditiveDifferentiableLogic(qllTemperature=1),
            parameters={"qllTemperature": 2},
        )


def test_non_constant_parameter_value(framework: Framework) -> None:
    """
    Tests that providing a value for a parameter that cannot be inlined is an
    error, as it should be passed to the loss functions instead.
    """
    with pytest.raises(TypeError, match="qllTemperature"):
        load_loss_functions(
            specification=DATA_PATH / "test_qll_additive.vcl",
            backend=framework.backend(),
            logic=QLLAdditiveDifferentiableLogic(
                qllTemperature=framework.tensor([1.0])
            ),
        )
