"""Tests `mapTensor`, which applies a function to every element of a tensor."""

from typing import Any

import pytest
from vehicle_lang.backend import Backend
from vehicle_lang.training import load_loss_functions

from .config import PYTHON_TEST_SPECS_PATH

SPEC = PYTHON_TEST_SPECS_PATH / "test_map_tensor.vcl"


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


def _identity(x: Any) -> Any:
    return x


def _negate(x: Any) -> Any:
    return -x


# Under DL2, `x >= 0` has loss `max(0, -x)` and a conjunction sums its losses.
# The input is `[[1, 2, 3], [4, 5, 6]]`, so with the negating network the
# properties are violated by `2 * (1 + ... + 6) = 42`, `2 * 6 = 12` and
# `1 + ... + 6 = 21` respectively.
@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "declaration, violation",
    [("rank2", 42.0), ("rank0", 12.0), ("boolean", 21.0)],
)
def test_map_tensor(backend: Backend[Any], declaration: str, violation: float) -> None:
    losses = load_loss_functions(SPEC, backend=backend, declarations=[declaration])
    loss = losses[declaration]
    assert float(loss(_identity)) == pytest.approx(0.0)
    assert float(loss(_negate)) == pytest.approx(violation)
