"""Tests that boolean tensors in loss functions are given a boolean type."""

from typing import Any, Callable

import pytest
from vehicle_lang.training import load_loss_functions

from ..config import PYTHON_TEST_SPECS_PATH
from ..helpers.frameworks import Framework

SPEC = PYTHON_TEST_SPECS_PATH / "test_bool_tensors.vcl"


def _network(x: Any) -> Any:
    return x


@pytest.mark.parametrize("strict", [True, False])  # type: ignore[untyped-decorator]
def test_const_bool_tensor(framework: Framework, strict: bool) -> None:
    # `constMask` is a boolean `const` tensor, used as the condition of a `where`.
    losses = load_loss_functions(
        SPEC, backend=framework.backend(), declarations=["constant"]
    )
    loss: Callable[..., Any] = losses["constant"]
    assert float(loss(strict, _network)) >= 0.0


def test_literal_bool_tensor(framework: Framework) -> None:
    # `literalMask` is a boolean tensor literal, used as the condition of a `where`.
    losses = load_loss_functions(
        SPEC, backend=framework.backend(), declarations=["literal"]
    )
    assert float(losses["literal"](_network)) >= 0.0
