"""
Tests for `export_from_cache` and `export_from_specification`, which export a
specification to an ITP.
"""

from pathlib import Path

import pytest
from vehicle_lang import VehicleInternalError, VehicleUserError
from vehicle_lang.common.compiler.typing import ITP
from vehicle_lang.exporting import export_from_cache, export_from_specification

from ..helpers.compile import FAKE_NETWORK, compile_queries
from ..helpers.paths import DATA_PATH

SPEC = DATA_PATH / "test_bounded.vcl"


@pytest.fixture  # type: ignore[untyped-decorator]
def cache(tmp_path: Path) -> Path:
    return compile_queries(SPEC, tmp_path / "cache", {"network": FAKE_NETWORK})


@pytest.mark.parametrize("itp", list(ITP))  # type: ignore[untyped-decorator]
def test_export_from_cache_returns_code(cache: Path, itp: ITP) -> None:
    code = export_from_cache(itp, cache=cache)
    assert code is not None and "bounded" in code


def test_export_from_cache_to_file(tmp_path: Path, cache: Path) -> None:
    output = tmp_path / "Output.agda"
    result = export_from_cache(
        ITP.Agda, cache=cache, output_file=output, module_name="MyModule"
    )
    assert result is None
    assert "module MyModule" in output.read_text(encoding="utf-8")


def test_export_from_missing_cache(tmp_path: Path) -> None:
    with pytest.raises(VehicleInternalError, match="verification cache"):
        export_from_cache(ITP.Agda, cache=tmp_path / "missing")


@pytest.mark.parametrize("itp", list(ITP))  # type: ignore[untyped-decorator]
def test_export_from_specification_returns_code(itp: ITP) -> None:
    code = export_from_specification(itp, specification=SPEC, declarations=["bounded"])
    assert code is not None and "bounded" in code


def test_export_from_specification_to_file(tmp_path: Path) -> None:
    output = tmp_path / "Output.agda"
    result = export_from_specification(
        ITP.Agda, specification=SPEC, output_file=output, module_name="MyModule"
    )
    assert result is None
    assert "module MyModule" in output.read_text(encoding="utf-8")


def test_export_from_specification_user_error(tmp_path: Path) -> None:
    spec = tmp_path / "spec.vcl"
    spec.write_text("p : Bool\np = undefinedName\n")
    with pytest.raises(VehicleUserError):
        export_from_specification(ITP.Agda, specification=spec)
