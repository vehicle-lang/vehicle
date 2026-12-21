"""
Tests that every specification used by the tests can be loaded, both as the
program that Vehicle compiles it to and as loss functions in each backend.
"""

from pathlib import Path
from typing import Any, List

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.backend.abstract import load_ast
from vehicle_lang.common.compiler._haskell.program import Program
from vehicle_lang.common.compiler.error import VehicleInternalError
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

# The specifications whose compilation to loss functions fails with an
# internal error, rather than the user error that it should.
INTERNAL_ERRORS = {
    "test_trivial.vcl": "'fromBoolTensorTC' is given a type with gradients",
    "test_resource_types.vcl": "Unsupported network types are internal errors",
}


def _param(spec: Path) -> Any:
    marks = []
    if spec.name in UNSUPPORTED:
        marks.append(pytest.mark.skip(reason=UNSUPPORTED[spec.name]))
    if spec.name in INTERNAL_ERRORS:
        reason = INTERNAL_ERRORS[spec.name]
        marks.append(
            pytest.mark.xfail(raises=VehicleInternalError, strict=True, reason=reason)
        )
    return pytest.param(spec, id=spec.name, marks=marks)


SPECS: List[Any] = [_param(spec) for spec in sorted(DATA_PATH.glob("*.vcl"))]


@pytest.mark.parametrize("spec", SPECS)  # type: ignore[untyped-decorator]
def test_load_ast(spec: Path) -> None:
    program = load_ast(spec, target=vcl.DL2DifferentiableLogic())
    assert isinstance(program, Program)


@pytest.mark.parametrize("spec", SPECS)  # type: ignore[untyped-decorator]
def test_load_loss_functions(spec: Path, framework: Framework) -> None:
    declarations = load_loss_functions(
        spec, backend=framework.backend(), logic=vcl.DL2DifferentiableLogic()
    )
    assert declarations
