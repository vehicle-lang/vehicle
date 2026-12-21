"""
Tests that every specification used by the tests can be loaded, both as the
program that Vehicle compiles it to and as loss functions in each backend.
"""

from pathlib import Path
from typing import List

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.backend.abstract import load_ast
from vehicle_lang.common.compiler._haskell.program import Program
from vehicle_lang.training import load_loss_functions

from ..config import HASKELL_GOLDEN_TESTS_PATH, PYTHON_TEST_SPECS_PATH
from ..helpers.frameworks import Framework

# Their quantifiers are only bounded, which Vehicle rejects when compiling to a
# loss function.
UNSUPPORTED = {"test_quantifier_all.vcl", "test_quantifier_any.vcl"}

SPECS: List[Path] = [
    *sorted(PYTHON_TEST_SPECS_PATH.glob("*.vcl")),
    *(
        HASKELL_GOLDEN_TESTS_PATH / "specifications" / name / "spec.vcl"
        for name in ["reachability", "monotonicity", "windController"]
    ),
]


def _id(spec: Path) -> str:
    return spec.name if spec.parent == PYTHON_TEST_SPECS_PATH else spec.parent.name


def _skip_unsupported(spec: Path) -> None:
    if spec.name in UNSUPPORTED:
        pytest.skip("Bounds-only quantifiers are not supported in loss functions")


@pytest.mark.parametrize("spec", SPECS, ids=_id)  # type: ignore[untyped-decorator]
def test_load_ast(spec: Path) -> None:
    _skip_unsupported(spec)
    program = load_ast(spec, target=vcl.DL2DifferentiableLogic())
    assert isinstance(program, Program)


@pytest.mark.parametrize("spec", SPECS, ids=_id)  # type: ignore[untyped-decorator]
def test_load_loss_functions(spec: Path, framework: Framework) -> None:
    _skip_unsupported(spec)
    declarations = load_loss_functions(
        spec, backend=framework.backend(), logic=vcl.DL2DifferentiableLogic()
    )
    assert declarations
