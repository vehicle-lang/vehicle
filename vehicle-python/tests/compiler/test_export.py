"""
Tests for `export` and `export_as_assumptions`, which export a specification
to an ITP.
"""

from pathlib import Path

import pytest
from vehicle_lang import VehicleUserError
from vehicle_lang.common.compiler.typing import ITP
from vehicle_lang.exporting import export, export_as_assumptions
from vehicle_lang.verification import VerificationCache

from ..helpers.compile import FAKE_NETWORK, compile_queries
from ..helpers.paths import DATA_PATH

SPEC = DATA_PATH / "test_bounded.vcl"


@pytest.fixture  # type: ignore[untyped-decorator]
def cache(tmp_path: Path) -> VerificationCache:
    folder = compile_queries(SPEC, tmp_path / "cache", {"network": FAKE_NETWORK})
    return VerificationCache.open(folder)


@pytest.mark.parametrize("itp", list(ITP))  # type: ignore[untyped-decorator]
def test_export_returns_code(cache: VerificationCache, itp: ITP) -> None:
    code = export(itp, cache)
    assert code is not None and "bounded" in code


def test_export_to_file(tmp_path: Path, cache: VerificationCache) -> None:
    output = tmp_path / "Output.agda"
    result = export(ITP.Agda, cache, output_file=output, module_name="MyModule")
    assert result is None
    assert "module MyModule" in output.read_text(encoding="utf-8")


@pytest.mark.parametrize("itp", list(ITP))  # type: ignore[untyped-decorator]
def test_export_as_assumptions_returns_code(itp: ITP) -> None:
    code = export_as_assumptions(itp, SPEC)
    assert code is not None and "bounded" in code


def test_export_as_assumptions_to_file(tmp_path: Path) -> None:
    output = tmp_path / "Output.agda"
    result = export_as_assumptions(
        ITP.Agda, SPEC, output_file=output, module_name="MyModule"
    )
    assert result is None
    assert "module MyModule" in output.read_text(encoding="utf-8")


def test_export_as_assumptions_user_error(tmp_path: Path) -> None:
    spec = tmp_path / "spec.vcl"
    spec.write_text("p : Bool\np = undefinedName\n")
    with pytest.raises(VehicleUserError):
        export_as_assumptions(ITP.Agda, spec)
