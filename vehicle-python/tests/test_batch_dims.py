"""Tests that networks are called with the batch dimensions they were declared to have."""

from pathlib import Path
from typing import Any, Callable

import pytest

SPEC = Path(__file__).parent / "data" / "test_batch_dims.vcl"


def record_shapes(model: Any) -> tuple[Callable[[Any], Any], set[tuple[int, ...]]]:
    """Wraps the model so that the shapes of its inputs are recorded."""
    shapes: set[tuple[int, ...]] = set()

    def network(x: Any) -> Any:
        shapes.add(tuple(x.shape))
        return model(x)

    return network, shapes


def test_pytorch_batch_dims() -> None:
    torch = pytest.importorskip("torch")
    loss_pt = pytest.importorskip("vehicle_lang.pytorch")

    # Flattening only gives the right shape if there is a batch dimension.
    linear = torch.nn.Linear(2, 1, bias=False)
    with torch.no_grad():
        linear.weight.fill_(1.0)
    network, shapes = record_shapes(torch.nn.Sequential(torch.nn.Flatten(), linear))

    loss = loss_pt.load_specification(SPEC)["p"](network)
    loss.backward()
    assert loss.shape == ()
    assert linear.weight.grad is not None
    assert shapes == {(1, 2)}

    shapes.clear()
    [[counterexample]] = loss_pt.search(SPEC, networks={"f": network})["p"]
    assert counterexample["x"].shape == (2,)
    assert float(counterexample["x"].sum()) > 0.5
    assert shapes == {(1, 2)}


def test_tensorflow_batch_dims() -> None:
    tf = pytest.importorskip("tensorflow")
    loss_tf = pytest.importorskip("vehicle_lang.tensorflow")

    # Dense layers require a batch dimension.
    model = tf.keras.Sequential(
        [
            tf.keras.Input((2,)),
            tf.keras.layers.Dense(1, use_bias=False, kernel_initializer="ones"),
        ]
    )
    network, shapes = record_shapes(model)

    with tf.GradientTape() as tape:
        loss = loss_tf.load_specification(SPEC)["p"](network)
    [gradient] = tape.gradient(loss, model.trainable_variables)
    assert loss.shape == ()
    assert gradient is not None
    assert shapes == {(1, 2)}

    shapes.clear()
    [[counterexample]] = loss_tf.search(SPEC, networks={"f": network})["p"]
    assert counterexample["x"].shape == (2,)
    assert float(tf.reduce_sum(counterexample["x"])) > 0.5
    assert shapes == {(1, 2)}
