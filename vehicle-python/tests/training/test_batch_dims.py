"""Tests that networks are called with the batch dimensions they were declared to have."""

from pathlib import Path
from typing import Any, Callable

from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Flatten, Framework, Linear
from ..helpers.paths import DATA_PATH
from ..helpers.progress import counterexample_values, property_results
from ..helpers.searching import compile_and_search

SPEC = DATA_PATH / "test_batch_dims.vcl"


def record_shapes(model: Any) -> tuple[Callable[[Any], Any], set[tuple[int, ...]]]:
    """Wraps the model so that the shapes of its inputs are recorded."""
    shapes: set[tuple[int, ...]] = set()

    def network(x: Any) -> Any:
        shapes.add(tuple(x.shape))
        return model(x)

    return network, shapes


def test_batch_dims(framework: Framework, tmp_path: Path) -> None:
    # Flattening only gives the right shape if there is a batch dimension.
    model = framework.network(Flatten(), Linear([[1.0, 1.0]]))
    network, shapes = record_shapes(model)

    loss_function = load_loss_functions(SPEC, backend=framework.backend())["p"]
    loss, [gradient] = framework.loss_and_gradients(
        model, lambda: loss_function(network)
    )
    assert tuple(loss.shape) == ()
    assert gradient is not None
    assert shapes == {(1, 2)}

    shapes.clear()
    events = compile_and_search(
        SPEC, tmp_path / "cache", backend=framework.backend(), networks={"f": network}
    )
    x = counterexample_values(property_results(list(events))["p"])["x"]
    assert tuple(x.shape) == (2,)
    assert float(x[0]) + float(x[1]) > 0.5
    assert shapes == {(1, 2)}
