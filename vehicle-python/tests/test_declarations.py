"""Tests for how the declarations of a specification are loaded into Python."""

from typing import Any

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.common.error import VehicleUserError

from .config import PYTHON_TEST_SPECS_PATH

BOUNDED = PYTHON_TEST_SPECS_PATH / "test_bounded.vcl"
KEYWORDS = PYTHON_TEST_SPECS_PATH / "test_python_keyword.vcl"


@pytest.fixture(params=["pytorch", "tensorflow"])  # type: ignore[untyped-decorator]
def backend(request: pytest.FixtureRequest) -> Any:
    pytest.importorskip({"pytorch": "torch"}.get(request.param, request.param))
    return pytest.importorskip(f"vehicle_lang.{request.param}")


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "logic",
    [
        vcl.DL2DifferentiableLogic(),
        vcl.QLLAdditiveDifferentiableLogic(qllTemperature=1),
    ],
)
def test_load_returns_only_specification_declarations(
    backend: Any, logic: vcl.DifferentiableLogic
) -> None:
    context = {"unrelated": 1}
    declarations = backend.load_specification(
        BOUNDED, logic=logic, declaration_context=context
    )
    assert declarations.keys() == {"bounded"}
    assert context == {"unrelated": 1}


def test_search_does_not_modify_context(backend: Any) -> None:
    context = {"unrelated": 1}
    backend.search(
        BOUNDED, networks={"network": lambda x: x}, declaration_context=context
    )
    assert context == {"unrelated": 1}


def test_load_python_keyword_names(backend: Any) -> None:
    declarations = backend.load_specification(KEYWORDS)
    assert declarations.keys() == {"pass"}
    assert float(declarations["pass"](lambda x: x)) <= 0.0


def test_search_python_keyword_names(backend: Any) -> None:
    results = backend.search(KEYWORDS, networks={"lambda": lambda x: x + 5.0})
    [samples] = results["pass"]
    assert len(samples) == 1 and "x" in samples[0]


def test_search_missing_network(backend: Any) -> None:
    with pytest.raises(VehicleUserError, match="network 'network'.*`networks`"):
        backend.search(BOUNDED)
