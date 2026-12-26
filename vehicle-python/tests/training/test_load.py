"""
Tests that every specification used by the tests can be loaded as loss
functions in each backend.
"""

from pathlib import Path
from typing import Any, List

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework
from ..helpers.paths import DATA_PATH

# The specifications that cannot be compiled to loss functions, with why.
BOUNDS_ONLY = "Bounds-only quantifiers are not supported in loss functions"
UNSUPPORTED = {
    "test_quantifier_all.vcl": BOUNDS_ONLY,
    "test_quantifier_any.vcl": BOUNDS_ONLY,
    "test_bounds_only_quantifier.vcl": BOUNDS_ONLY,
    "test_resource_status.vcl": "It has no properties",
}


def _param(spec: Path) -> Any:
    marks = []
    if spec.name in UNSUPPORTED:
        marks.append(pytest.mark.skip(reason=UNSUPPORTED[spec.name]))
    return pytest.param(spec, id=spec.name, marks=marks)


SPECS: List[Any] = [_param(spec) for spec in sorted(DATA_PATH.glob("*.vcl"))]


@pytest.mark.parametrize("spec", SPECS)  # type: ignore[untyped-decorator]
def test_load_loss_functions(spec: Path, framework: Framework) -> None:
    declarations = load_loss_functions(
        spec, backend=framework.backend(), logic=vcl.DL2DifferentiableLogic()
    )
    assert declarations
