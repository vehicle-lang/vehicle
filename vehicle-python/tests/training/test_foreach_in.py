"""The loss of a property that is a list must have an element for each element."""

from typing import Any, List

import pytest
from vehicle_lang.common import DL2DifferentiableLogic
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework, Linear
from ..helpers.paths import DATA_PATH


def _load(framework: Framework) -> Any:
    return load_loss_functions(
        DATA_PATH / "test_foreach_in.vcl",
        backend=framework.backend(),
        logic=DL2DifferentiableLogic(),
    )


def _losses(framework: Framework, name: str, points: List[Any]) -> Any:
    model = framework.network(Linear([[1.0, 0.0], [0.0, 1.0]]))
    tensors = [framework.tensor([point]) for point in points]
    return _load(framework)[name](points=tensors, f=model)


def test_foreach_in_matches_unrolled(framework: Framework) -> None:
    model = framework.network(Linear([[1.0, 0.0], [0.0, 1.0]]))
    losses = _losses(framework, "foreachIn", [[0.0, 1.0], [1.0, 2.0]])
    unrolled = _load(framework)["unrolled"](f=model)
    assert len(losses) == 2
    for loss, expected in zip(losses, unrolled, strict=True):
        assert framework.to_python(loss) == pytest.approx(framework.to_python(expected))


def test_foreach_in_nested(framework: Framework) -> None:
    losses = _losses(framework, "nested", [[0.0, 1.0], [1.0, 2.0]])
    # Under DL2 `x >= y` has loss `max(0, y - x)`.
    assert [[framework.to_python(x) for x in row] for row in losses] == [
        pytest.approx([2.0, 3.0]),
        pytest.approx([1.0, 2.0]),
    ]


def test_foreach_in_empty(framework: Framework) -> None:
    assert len(_losses(framework, "foreachIn", [])) == 0
