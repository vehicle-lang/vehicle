"""Tests loss functions that use tensors of indices, i.e. `Tensor (Index n) ds`."""

from typing import Any, Callable, Dict, Tuple

import pytest
from vehicle_lang.backend import Backend
from vehicle_lang.training import load_loss_functions

from .config import PYTHON_TEST_SPECS_PATH

SPEC = PYTHON_TEST_SPECS_PATH / "test_index_tensors.vcl"


@pytest.fixture(  # type: ignore[untyped-decorator]
    params=[("pytorch", "PyTorchBackend"), ("tensorflow", "TensorFlowBackend")]
)
def backend(request: pytest.FixtureRequest) -> Tuple[Backend[Any], Any]:
    """The backend, along with the labels `[2, 1]` as one of its tensors."""
    module, backend = request.param
    library = pytest.importorskip({"pytorch": "torch"}.get(module, module))
    backend_class: type[Backend[Any]] = getattr(
        pytest.importorskip(f"vehicle_lang.backend.{module}"), backend
    )
    if module == "pytorch":
        labels = library.tensor([2, 1], dtype=library.int64)
    else:
        labels = library.constant([2, 1], dtype=library.int64)
    return backend_class(), labels


def _negate(x: Any) -> Any:
    return -x


# Under DL2, `x >= 0` has loss `max(0, -x)` and a conjunction sums its losses.
# The input is `[1, 2, 3]` and the network negates it, so `literal` is violated
# by `3 + 1 + 2 = 6`, and `dataset`, whose labels are `[2, 1]`, by `3 + 2 = 5`.
@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "declaration, violation",
    [("literal", 6.0), ("dataset", 5.0)],
)
def test_index_tensors(
    backend: Tuple[Backend[Any], Any], declaration: str, violation: float
) -> None:
    library_backend, labels = backend
    losses = load_loss_functions(
        SPEC, backend=library_backend, declarations=[declaration]
    )
    loss: Callable[..., Any] = losses[declaration]
    arguments: Dict[str, Any] = {"f": _negate}
    if declaration == "dataset":
        arguments["labels"] = labels
    assert float(loss(**arguments)) == pytest.approx(violation)
