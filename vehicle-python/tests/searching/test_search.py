"""Test the generation of witnesses and adversarial examples for properties using gradient-based search."""

from typing import Any, Dict, List

import pytest
from vehicle_lang import VehicleUserError
from vehicle_lang.common import (
    QLLAdditiveDifferentiableLogic,
    VehicleDifferentiableLogic,
)
from vehicle_lang.searching import search

from ..config import HASKELL_GOLDEN_TESTS_PATH, PYTHON_TEST_SPECS_PATH
from ..helpers.frameworks import Framework, Linear, ReLU

BOUNDED = PYTHON_TEST_SPECS_PATH / "test_bounded.vcl"
INCREASING = PYTHON_TEST_SPECS_PATH / "test_increasing.vcl"
AND_GATE = HASKELL_GOLDEN_TESTS_PATH / "specifications" / "andGate" / "spec.vcl"

NUM_SEARCHES = 5


def _counterexamples(
    search_results: Dict[str, Any], property_name: str
) -> List[Dict[str, float]]:
    """The counterexamples found for the only property searched, as floats."""
    assert set(search_results) == {property_name}
    results = search_results[property_name]
    assert len(results) == NUM_SEARCHES
    found = []
    for samples in results:
        if len(samples) > 0:
            # A counterexample consists of only one sample.
            [sample] = samples
            found.append({name: float(value) for name, value in sample.items()})
    return found


def test_search_bounded(framework: Framework) -> None:
    # A network that calculates `y = 2x`.
    model = framework.network(Linear([[2.0]]))

    search_results = search(
        BOUNDED,
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        declarations=["network", "bounded"],
        networks={"network": model},
        num_searches=NUM_SEARCHES,
    )

    for sample in _counterexamples(search_results, "bounded"):
        x = sample["x"]
        output = 2.0 * x
        # The counterexample violates the property.
        assert 0 < x < 1
        assert not (0 < output < 1)


def test_search_and_gate(framework: Framework) -> None:
    # A network that calculates `x1 - x2`.
    model = framework.network(Linear([[1.0, -1.0]]))

    search_results = search(
        AND_GATE,
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        declarations=["andGate", "andGateCorrect"],
        # The specification does not declare that the network has a batch
        # dimension, so it has to be added to the input and removed from the
        # output.
        networks={"andGate": lambda x: model(x[None, :])[0]},
        num_searches=NUM_SEARCHES,
    )

    for sample in _counterexamples(search_results, "andGateCorrect"):
        x1, x2 = sample["x1"], sample["x2"]
        output = x1 - x2
        # The counterexample violates the property.
        assert (0 <= x1 <= 1) and (0 <= x2 <= 1)
        assert (
            (x1 >= 0.5 and x2 >= 0.5 and not output >= 0.5)
            or (x1 >= 0.5 and x2 <= 0.5 and not output <= 0.5)
            or (x1 <= 0.5 and x2 >= 0.5 and not output <= 0.5)
            or (x1 <= 0.5 and x2 <= 0.5 and not output <= 0.5)
        )


def test_search_increasing(framework: Framework) -> None:
    # A network that calculates `y = |x - 0.5|`.
    model = framework.network(
        Linear([[1.0], [-1.0]], [-0.5, 0.5]), ReLU(), Linear([[1.0, 1.0]])
    )

    search_results = search(
        INCREASING,
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        declarations=["f", "increasing"],
        networks={"f": model},
        num_searches=NUM_SEARCHES,
    )

    for sample in _counterexamples(search_results, "increasing"):
        x = sample["x"]
        output = abs(x - 0.5)
        # The counterexample violates the property.
        assert 0 < x < 1
        assert not (x <= output)


def test_search_logic_parameter(framework: Framework) -> None:
    """
    Tests that searching requires the values of the parameters of the logic,
    which can be provided when creating the logic or via `parameters`.
    """
    networks = {"network": framework.network(Linear([[1.0]]))}

    with pytest.raises(VehicleUserError, match="qllTemperature"):
        search(
            BOUNDED,
            backend=framework.backend(),
            logic=QLLAdditiveDifferentiableLogic(),
            networks=networks,
        )

    for logic, parameters in [
        (QLLAdditiveDifferentiableLogic(qllTemperature=1), {}),
        # Values passed via `parameters` are used as they are, and so must be tensors.
        (QLLAdditiveDifferentiableLogic(), {"qllTemperature": framework.tensor(1.0)}),
    ]:
        search_results = search(
            BOUNDED,
            backend=framework.backend(),
            logic=logic,
            networks=networks,
            parameters=parameters,
        )
        assert set(search_results.keys()) == {"bounded"}
