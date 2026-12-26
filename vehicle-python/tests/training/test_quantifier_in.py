"""Quantifying over a list must give the same loss as writing out each element."""

from typing import Any

import pytest
from vehicle_lang.common import DL2DifferentiableLogic, VehicleDifferentiableLogic
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework, Linear
from ..helpers.paths import DATA_PATH

SPEC = DATA_PATH / "test_quantifier_in.vcl"


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    ("logic", "quantifier"),
    [
        pytest.param(VehicleDifferentiableLogic(), "forall", id="vehicle-forall"),
        pytest.param(VehicleDifferentiableLogic(), "exists", id="vehicle-exists"),
        pytest.param(DL2DifferentiableLogic(), "forall", id="dl2-forall"),
        pytest.param(
            DL2DifferentiableLogic(),
            "exists",
            id="dl2-exists",
            marks=pytest.mark.xfail(
                strict=True,
                reason="The disjunction of an empty list is `False`, i.e. infinity, "
                "which is not an identity of the disjunction of DL2, i.e. `*`.",
            ),
        ),
    ],
)
def test_quantifier_in_matches_unrolled(
    framework: Framework, logic: Any, quantifier: str
) -> None:
    declarations = load_loss_functions(SPEC, backend=framework.backend(), logic=logic)
    model = framework.network(Linear([[1.0, 0.0], [0.0, 1.0]]))

    loss, gradients = framework.loss_and_gradients(
        model, lambda: declarations[f"{quantifier}In"](model)
    )
    unrolled_loss, unrolled_gradients = framework.loss_and_gradients(
        model, lambda: declarations[f"{quantifier}Unrolled"](model)
    )

    assert framework.is_finite(loss)
    assert framework.to_python(loss) == pytest.approx(
        framework.to_python(unrolled_loss)
    )
    for gradient, unrolled_gradient in zip(gradients, unrolled_gradients, strict=True):
        assert (gradient is None) == (unrolled_gradient is None)
        if gradient is not None:
            assert framework.all(gradient == unrolled_gradient)
