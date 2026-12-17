"""Tests for `export_to_itp`, which exports a verification cache to an ITP."""

from pathlib import Path

import pytest
import vehicle_lang.common as vcl

from ..config import PYTHON_TEST_SPECS_PATH


@pytest.fixture  # type: ignore[untyped-decorator]
def cache(tmp_path: Path) -> Path:
    cache = tmp_path / "cache"
    vcl.compile(
        PYTHON_TEST_SPECS_PATH / "test_bounded.vcl",
        vcl.QueryFormat.VNNLib,
        cache,
        networks={"network": PYTHON_TEST_SPECS_PATH / "fake.onnx"},
    )
    return cache


@pytest.mark.parametrize("itp", list(vcl.ITP))  # type: ignore[untyped-decorator]
def test_export_returns_code(cache: Path, itp: vcl.ITP) -> None:
    code = vcl.export_to_itp(itp, cache)
    assert code is not None and "bounded" in code


def test_export_to_file(tmp_path: Path, cache: Path) -> None:
    output = tmp_path / "Output.agda"
    result = vcl.export_to_itp(
        vcl.ITP.Agda, cache, output_file=output, module_name="MyModule"
    )
    assert result is None
    assert "module MyModule" in output.read_text(encoding="utf-8")


def test_export_missing_cache(tmp_path: Path) -> None:
    with pytest.raises(vcl.VehicleInternalError, match="verification cache"):
        vcl.export_to_itp(vcl.ITP.Agda, tmp_path / "missing")
