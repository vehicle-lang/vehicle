"""Tests for `compile`, which compiles a specification to each kind of target."""

import json
from pathlib import Path
from typing import Any, Dict

import pytest
import vehicle_lang.common as vcl
from vehicle_lang import VehicleUserError
from vehicle_lang.common.compiler.compile import compile
from vehicle_lang.common.compiler.typing import ITP, QueryFormat

from ..config import PYTHON_TEST_SPECS_PATH
from ..helpers.compile import FAKE_NETWORK

SPEC = PYTHON_TEST_SPECS_PATH / "test_bounded.vcl"
NETWORKS = {"network": FAKE_NETWORK}


def test_compile_loss(tmp_path: Path) -> None:
    output = tmp_path / "loss.json"
    compile(SPEC, target=vcl.DL2DifferentiableLogic(), output_file=output)
    assert json.loads(output.read_text(encoding="utf-8"))["tag"] == "Main"


def test_compile_loss_inlines_logic_parameters(tmp_path: Path) -> None:
    def compiled(temperature: Any) -> str:
        output = tmp_path / "loss.json"
        logic = vcl.QLLAdditiveDifferentiableLogic(qllTemperature=temperature)
        compile(SPEC, target=logic, output_file=output)
        return output.read_text(encoding="utf-8")

    assert compiled(2) != compiled(3)


@pytest.mark.parametrize("query_format", list(QueryFormat))  # type: ignore[untyped-decorator]
def test_compile_queries(tmp_path: Path, query_format: QueryFormat) -> None:
    output = tmp_path / "queries"
    compile(SPEC, target=query_format, output_file=output, networks=NETWORKS)
    assert (output / ".vcl-cache-index").is_file()


@pytest.mark.parametrize("itp", list(ITP))  # type: ignore[untyped-decorator]
def test_compile_itp(tmp_path: Path, itp: ITP) -> None:
    output = tmp_path / "Output"
    compile(
        SPEC,
        target=itp,
        output_file=output,
        declarations=["bounded"],
        module_name="MyModule",
    )
    assert "bounded" in output.read_text(encoding="utf-8")


def test_compile_user_error(tmp_path: Path) -> None:
    spec = tmp_path / "spec.vcl"
    spec.write_text("p : Bool\np = undefinedName\n")
    with pytest.raises(VehicleUserError):
        compile(spec, target=ITP.Agda, output_file=tmp_path / "Output")


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "target, arguments",
    [
        (vcl.DL2DifferentiableLogic(), {"networks": NETWORKS}),
        (QueryFormat.VNNLib, {"module_name": "MyModule"}),
    ],
)
def test_compile_unsupported_argument(
    tmp_path: Path, target: Any, arguments: Dict[str, Any]
) -> None:
    with pytest.raises(ValueError, match=next(iter(arguments))):
        compile(SPEC, target=target, output_file=tmp_path / "output", **arguments)
