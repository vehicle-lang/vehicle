"""Test the loss of a dataset of records whose fields have different types."""

from typing import Any

import pytest
from vehicle_lang.common import DL2DifferentiableLogic
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework
from ..helpers.paths import DATA_PATH


def test_dataset_records(framework: Framework) -> None:
    correct = load_loss_functions(
        DATA_PATH / "test_dataset_records.vcl",
        backend=framework.backend(),
        logic=DL2DifferentiableLogic(),
    )["correct"]

    def network(point: Any) -> Any:
        return framework.tensor([1.0, -2.0, 0.0, 0.0]) * point[0]

    examples = [
        {"point": framework.tensor([1.0, 0.0]), "label": 0},
        {"point": framework.tensor([3.0, 0.0]), "label": 1},
    ]
    loss = correct(n=2, f=network, examples=examples)

    # Under DL2 `x >= 0` has loss `max(0, -x)`, and the network's scores for the
    # labels are 1 and -6.
    assert framework.to_python(loss) == pytest.approx([0.0, 6.0])
