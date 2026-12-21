"""A quantifier must aggregate its samples in its own direction.

`forall` is the worst case over the domain and `exists` is the best, so the two
must not return each other's value. The sampler here evaluates at fixed points
rather than searching, so only the aggregation is under test.
"""

from typing import Any

import pytest
from vehicle_lang.common import DL2DifferentiableLogic, VehicleDifferentiableLogic
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework
from ..helpers.paths import DATA_PATH

SPEC = DATA_PATH / "test_quantifier_direction.vcl"

# `f` is the identity, so the body `f [x] ! 0 >= 0.5` is violated at 0.0 and satisfied at 1.0.
POINTS = (0.0, 0.5, 1.0)


def _loss(framework: Framework, logic: Any, property_name: str) -> float:
    sampler = framework.fixed_points_sampler(
        [framework.tensor(point) for point in POINTS]
    )
    declarations = load_loss_functions(
        SPEC,
        backend=framework.backend(),
        logic=logic,
        samplers={"x": sampler},
        declarations=[property_name],
    )
    return float(framework.to_python(declarations[property_name](lambda x: x)))


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    ("logic", "universal", "existential"),
    [
        # VehicleLoss scores `x >= y` as `y - x`, so the body is 0.5, 0.0, -0.5.
        (VehicleDifferentiableLogic(), 0.5, -0.5),
        # DL2Loss clamps at zero, so the body is 0.5, 0.0, 0.0.
        (DL2DifferentiableLogic(), 0.5, 0.0),
    ],
    ids=["vehicle", "dl2"],
)
def test_quantifiers_are_not_swapped(
    framework: Framework, logic: Any, universal: float, existential: float
) -> None:
    assert _loss(framework, logic, "universal") == pytest.approx(universal)
    assert _loss(framework, logic, "existential") == pytest.approx(existential)
