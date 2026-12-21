"""Tests for `export`, which exports a verification cache to an ITP."""

from pathlib import Path

import pytest
from vehicle_lang import VehicleInternalError
from vehicle_lang.common.compiler.compile import compile
from vehicle_lang.common.compiler.typing import ITP, QueryFormat
from vehicle_lang.exporting import export

from ..config import PYTHON_TEST_SPECS_PATH
from ..helpers.compile import FAKE_NETWORK


@pytest.fixture  # type: ignore[untyped-decorator]
def cache(tmp_path: Path) -> Path:
    cache = tmp_path / "cache"
    compile(
        PYTHON_TEST_SPECS_PATH / "test_bounded.vcl",
        target=QueryFormat.VNNLib,
        output_file=cache,
        networks={"network": FAKE_NETWORK},
    )
    return cache


@pytest.mark.parametrize("itp", list(ITP))  # type: ignore[untyped-decorator]
def test_export_returns_code(cache: Path, itp: ITP) -> None:
    code = export(itp, cache=cache)
    assert code is not None and "bounded" in code


def test_export_to_file(tmp_path: Path, cache: Path) -> None:
    output = tmp_path / "Output.agda"
    result = export(ITP.Agda, cache=cache, output_file=output, module_name="MyModule")
    assert result is None
    assert "module MyModule" in output.read_text(encoding="utf-8")


def test_export_missing_cache(tmp_path: Path) -> None:
    with pytest.raises(VehicleInternalError, match="verification cache"):
        export(ITP.Agda, cache=tmp_path / "missing")
