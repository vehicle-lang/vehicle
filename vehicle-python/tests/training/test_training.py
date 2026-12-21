"""Test that loss functions from load_loss_functions are trainable with autodiff."""

from typing import Any, List

import pytest
import vehicle_lang.common as vcl
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework, Linear, ReLU, uniform
from ..helpers.paths import DATA_PATH

# Every test here trains a network.
pytestmark = pytest.mark.slow

SPEC = DATA_PATH / "test_trainable.vcl"

# The inputs at which the network's outputs are checked, and the data for the
# task loss, which is to learn `y = 2x`.
TEST_INPUTS = [0.0, 0.5, 1.0]
TRAINING_DATA = [(0.0, 0.0), (0.25, 0.5), (0.5, 1.0), (0.75, 1.5), (1.0, 2.0)]


def _constraint(framework: Framework) -> Any:
    """The loss of `output_bounded`, which states that the output is at most 5."""
    return load_loss_functions(
        SPEC, backend=framework.backend(), logic=vcl.VehicleDifferentiableLogic()
    )["output_bounded"]


def _outputs(framework: Framework, model: Any) -> List[float]:
    return [
        framework.to_python(model(framework.tensor([[x]]))[0, 0]) for x in TEST_INPUTS
    ]


def test_constraint_only_training(framework: Framework) -> None:
    """Training with only the constraint loss enforces the constraint."""
    constraint = _constraint(framework)

    # Large weights and bias, so that the constraint is initially violated.
    model = framework.network(
        Linear(uniform(8, 1, 5.0, 10.0), [0.0] * 8),
        ReLU(),
        Linear(uniform(1, 8, 1.0, 2.0, seed=1), [10.0]),
    )
    initial_loss = framework.to_python(constraint(model))
    initial_outputs = _outputs(framework, model)
    assert all(output > 5.0 for output in initial_outputs)

    optimiser = framework.adam(model, learning_rate=0.05)
    for _ in range(50):
        optimiser.step(lambda: constraint(model))

    assert framework.to_python(constraint(model)) < initial_loss
    assert max(_outputs(framework, model)) < max(initial_outputs)


def test_combined_training(framework: Framework) -> None:
    """Training with a task loss and the constraint loss reduces both."""
    constraint = _constraint(framework)

    # Moderate weights, so that the constraint is violated by some inputs but
    # not all, as otherwise the loss would be infinite.
    model = framework.network(
        Linear(uniform(8, 1, 1.0, 3.0), [0.0] * 8),
        ReLU(),
        Linear(uniform(1, 8, 0.5, 1.5, seed=1), [3.5]),
    )

    def task_loss() -> Any:
        errors = [
            (model(framework.tensor([[x]]))[0, 0] - y) ** 2 for x, y in TRAINING_DATA
        ]
        return sum(errors) / len(errors)

    def combined_loss() -> Any:
        return 0.5 * task_loss() + 0.5 * constraint(model)

    loss, gradients = framework.loss_and_gradients(model, combined_loss)
    assert framework.is_finite(loss)
    assert all(g is not None and framework.is_finite(g) for g in gradients)
    initial_loss = framework.to_python(loss)
    initial_task_loss = framework.to_python(task_loss())

    optimiser = framework.adam(model, learning_rate=0.01)
    for _ in range(20):
        optimiser.step(combined_loss)

    assert framework.to_python(combined_loss()) < initial_loss
    assert framework.to_python(task_loss()) < initial_task_loss
