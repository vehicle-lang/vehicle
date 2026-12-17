"""Tests for `compile`, which compiles a specification to each kind of target."""

import json
from pathlib import Path
from typing import Any, Dict

import pytest
import vehicle_lang.common as vcl

from ..config import PYTHON_TEST_SPECS_PATH

SPEC = PYTHON_TEST_SPECS_PATH / "test_bounded.vcl"
NETWORKS = {"network": PYTHON_TEST_SPECS_PATH / "fake.onnx"}


def test_compile_loss(tmp_path: Path) -> None:
    output = tmp_path / "loss.json"
    vcl.compile(SPEC, vcl.DL2DifferentiableLogic(), output)
    assert json.loads(output.read_text(encoding="utf-8"))["tag"] == "Main"


def test_compile_loss_inlines_logic_parameters(tmp_path: Path) -> None:
    def compiled(temperature: Any) -> str:
        output = tmp_path / "loss.json"
        logic = vcl.QLLAdditiveDifferentiableLogic(qllTemperature=temperature)
        vcl.compile(SPEC, logic, output)
        return output.read_text(encoding="utf-8")

    assert compiled(2) != compiled(3)


@pytest.mark.parametrize("query_format", list(vcl.QueryFormat))  # type: ignore[untyped-decorator]
def test_compile_queries(tmp_path: Path, query_format: vcl.QueryFormat) -> None:
    output = tmp_path / "queries"
    vcl.compile(SPEC, query_format, output, networks=NETWORKS)
    assert (output / ".vcl-cache-index").is_file()


@pytest.mark.parametrize("itp", list(vcl.ITP))  # type: ignore[untyped-decorator]
def test_compile_itp(tmp_path: Path, itp: vcl.ITP) -> None:
    output = tmp_path / "Output"
    vcl.compile(SPEC, itp, output, declarations=["bounded"], module_name="MyModule")
    assert "bounded" in output.read_text(encoding="utf-8")


def test_compile_user_error(tmp_path: Path) -> None:
    spec = tmp_path / "spec.vcl"
    spec.write_text("p : Bool\np = undefinedName\n")
    with pytest.raises(vcl.VehicleUserError):
        vcl.compile(spec, vcl.ITP.Agda, tmp_path / "Output")


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "target, arguments",
    [
        (vcl.DL2DifferentiableLogic(), {"networks": NETWORKS}),
        (vcl.QueryFormat.VNNLib, {"module_name": "MyModule"}),
    ],
)
def test_compile_unsupported_argument(
    tmp_path: Path, target: Any, arguments: Dict[str, Any]
) -> None:
    with pytest.raises(ValueError, match=next(iter(arguments))):
        vcl.compile(SPEC, target, tmp_path / "output", **arguments)
