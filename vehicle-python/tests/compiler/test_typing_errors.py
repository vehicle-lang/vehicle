from pathlib import Path
from typing import List

import pytest
from vehicle_lang import VehicleUserError
from vehicle_lang.common.compiler.list import list_entities
from vehicle_lang.common.compiler.typecheck import typecheck

from ..helpers.paths import HASKELL_GOLDEN_TESTS_PATH

GOLDEN_SPECS = sorted((HASKELL_GOLDEN_TESTS_PATH / "errors" / "typing").glob("*/*.vcl"))


@pytest.mark.parametrize(
    "specification_path",
    GOLDEN_SPECS,
)  # type: ignore[untyped-decorator]
def test_errors(specification_path: Path) -> None:
    """
    Tests that the Python bindings successfully catch and propagate user errors from Vehicle.
    """
    print(f"Type-check {specification_path}")

    with pytest.raises(VehicleUserError):
        list_entities(specification_path)


MODULE_ERRORS = sorted(
    (HASKELL_GOLDEN_TESTS_PATH / "errors" / "modules").glob("*/spec.vcl")
)

# The lines of the errors that give absolute paths, which differ between runs.
_VARYING_LINE = "create the module at"


@pytest.mark.parametrize(
    "specification", MODULE_ERRORS, ids=lambda path: path.parent.name
)  # type: ignore[untyped-decorator]
def test_errors_printed_as_by_vehicle(specification: Path) -> None:
    """
    Tests that errors are printed as Vehicle prints them, including the file in
    which each is found, which may be a module that the specification imports,
    e.g. in `cyclicImports`.
    """
    error = typecheck(specification)
    assert error is not None
    golden = (specification.parent / "TypeCheck.err.golden").read_text()

    def lines(text: str) -> List[str]:
        return [line for line in text.splitlines() if _VARYING_LINE not in line]

    assert lines(str(error)) == lines(golden)
