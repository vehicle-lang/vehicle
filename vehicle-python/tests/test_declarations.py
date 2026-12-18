"""Tests for how the declarations of a specification are loaded into Python."""

from typing import Any

import pytest
import vehicle_lang.common as vcl
from vehicle_lang import VehicleUserError
from vehicle_lang.backend import Backend
from vehicle_lang.searching import search
from vehicle_lang.training import load_loss_functions

from .config import PYTHON_TEST_SPECS_PATH

BOUNDED = PYTHON_TEST_SPECS_PATH / "test_bounded.vcl"
KEYWORDS = PYTHON_TEST_SPECS_PATH / "test_python_keyword.vcl"


@pytest.fixture(  # type: ignore[untyped-decorator]
    params=[("pytorch", "PyTorchBackend"), ("tensorflow", "TensorFlowBackend")]
)
def backend(request: pytest.FixtureRequest) -> Backend[Any]:
    module, backend = request.param
    pytest.importorskip({"pytorch": "torch"}.get(module, module))
    backend_class: type[Backend[Any]] = getattr(
        pytest.importorskip(f"vehicle_lang.backend.{module}"), backend
    )
    return backend_class()


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "logic",
    [
        vcl.DL2DifferentiableLogic(),
        vcl.QLLAdditiveDifferentiableLogic(qllTemperature=1),
    ],
)
def test_load_returns_only_specification_declarations(
    backend: Backend[Any], logic: vcl.DifferentiableLogic
) -> None:
    declarations = load_loss_functions(BOUNDED, backend=backend, logic=logic)
    assert declarations.keys() == {"bounded"}


def test_load_python_keyword_names(backend: Backend[Any]) -> None:
    declarations = load_loss_functions(KEYWORDS, backend=backend)
    assert declarations.keys() == {"pass"}
    assert float(declarations["pass"](lambda x: x)) <= 0.0


def test_search_python_keyword_names(backend: Backend[Any]) -> None:
    results = search(KEYWORDS, backend=backend, networks={"lambda": lambda x: x + 5.0})
    [samples] = results["pass"]
    assert len(samples) == 1 and "x" in samples[0]


def test_search_missing_network(backend: Backend[Any]) -> None:
    with pytest.raises(VehicleUserError, match="network 'network'.*`networks`"):
        search(BOUNDED, backend=backend)
