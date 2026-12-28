"""Test the generation of witnesses and adversarial examples for properties using gradient-based search."""

import asyncio
from pathlib import Path
from typing import Any, Dict, List

import pytest
from vehicle_lang import VehicleUserError
from vehicle_lang.common import (
    QLLAdditiveDifferentiableLogic,
    VehicleDifferentiableLogic,
)
from vehicle_lang.common.progress import (
    Falsified,
    Inconclusive,
    NoCounterexampleFound,
    NoWitnessFound,
    ProgressEvent,
    PropertyAddress,
    PropertyFinish,
    QueryAddress,
    QueryFinish,
    QuerySatisfied,
    QuerySkipped,
    QueryStart,
    QueryUndecided,
    SkipReason,
    Verified,
)
from vehicle_lang.searching import (
    InvalidSelectorError,
    Selector,
    _execute,
    compile_search,
    search,
)
from vehicle_lang.validation import PropertyStatus

from ..helpers.frameworks import Framework, Linear, ReLU
from ..helpers.paths import DATA_PATH
from ..helpers.progress import (
    check_event_order,
    counterexample_values,
    property_results,
)
from ..helpers.searching import compile_and_search

BOUNDED = DATA_PATH / "test_bounded.vcl"
INCREASING = DATA_PATH / "test_increasing.vcl"
AND_GATE = DATA_PATH / "test_and_gate.vcl"
MULTIPLE_INPUTS_NETWORK = DATA_PATH / "test_batched_multiple_inputs_network.vcl"

NUM_RESTARTS = 5


def _counterexample(
    events: List[ProgressEvent], property_name: str
) -> Dict[str, float]:
    """
    The counterexample found for the only property searched, as floats. The
    property searched is false, and the search must find a counterexample.
    """
    results = property_results(events)
    assert set(results) == {property_name}
    values = counterexample_values(results[property_name])
    return {name: float(value) for name, value in values.items()}


@pytest.mark.xfail(  # type: ignore[untyped-decorator]
    strict=True,
    reason="The search domain of `0 < x < 1` is [0, 1], and the search converges "
    "to `x = 1`, which is not a counterexample as the bound is strict.",
)
def test_search_bounded(framework: Framework, tmp_path: Path) -> None:
    framework.seed(0)
    # A network that calculates `y = 2x`.
    model = framework.network(Linear([[2.0]]))

    events = compile_and_search(
        BOUNDED,
        tmp_path / "cache",
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        networks={"network": model},
        num_restarts=NUM_RESTARTS,
    )

    x = _counterexample(list(events), "bounded")["x"]
    output = 2.0 * x
    # The counterexample violates the property.
    assert 0 < x < 1
    assert not (0 < output < 1)


def test_search_and_gate(framework: Framework, tmp_path: Path) -> None:
    framework.seed(0)
    # A network that calculates `x1 - x2`.
    model = framework.network(Linear([[1.0, -1.0]]))

    events = compile_and_search(
        AND_GATE,
        tmp_path / "cache",
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        # The specification does not declare that the network has a batch
        # dimension, so it has to be added to the input and removed from the
        # output.
        networks={"andGate": lambda x: model(x[None, :])[0]},
        num_restarts=NUM_RESTARTS,
    )

    sample = _counterexample(list(events), "andGateCorrect")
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


def test_search_increasing(framework: Framework, tmp_path: Path) -> None:
    framework.seed(0)
    # A network that calculates `y = |x - 0.5|`.
    model = framework.network(
        Linear([[1.0], [-1.0]], [-0.5, 0.5]), ReLU(), Linear([[1.0, 1.0]])
    )

    events = compile_and_search(
        INCREASING,
        tmp_path / "cache",
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        networks={"f": model},
        num_restarts=NUM_RESTARTS,
    )

    x = _counterexample(list(events), "increasing")["x"]
    output = abs(x - 0.5)
    # The counterexample violates the property.
    assert 0 < x < 1
    assert not (x <= output)


def test_search_multiple_inputs_network(framework: Framework, tmp_path: Path) -> None:
    """
    Tests searching with a network with several inputs, which is called with the
    fields of the input record as separate arguments, in the order in which they
    are declared. The network is declared to have a batch dimension.
    """
    framework.seed(0)

    def network(a: Any, b: Any) -> Any:
        return b[:, 1:] - a

    events = compile_and_search(
        MULTIPLE_INPUTS_NETWORK,
        tmp_path / "cache",
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        networks={"g": network},
        num_restarts=NUM_RESTARTS,
    )

    results = property_results(list(events))
    assert set(results) == {"bounded"}
    sample = counterexample_values(results["bounded"])
    a = framework.to_python(sample["x.a"])
    b = framework.to_python(sample["x.b"])
    # The counterexample violates the property.
    assert 0 <= a[0] <= 1 and 0 <= b[0] <= 1 and 0 <= b[1] <= 1
    assert b[1] - a[0] > 0.5


def test_search_logic_parameter(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that searching requires the values of the parameters of the logic,
    which can be provided when creating the logic or via `parameters`.
    """
    networks = {"network": framework.network(Linear([[1.0]]))}

    with pytest.raises(VehicleUserError, match="qllTemperature"):
        list(
            compile_and_search(
                BOUNDED,
                tmp_path / "cache",
                backend=framework.backend(),
                logic=QLLAdditiveDifferentiableLogic(),
                networks=networks,
            )
        )

    for logic, parameters in [
        (QLLAdditiveDifferentiableLogic(qllTemperature=1), {}),
        # Values passed via `parameters` are used as they are, and so must be tensors.
        (QLLAdditiveDifferentiableLogic(), {"qllTemperature": framework.tensor(1.0)}),
    ]:
        events = compile_and_search(
            BOUNDED,
            tmp_path / "cache",
            backend=framework.backend(),
            logic=logic,
            networks=networks,
            parameters=parameters,
        )
        assert set(property_results(list(events))) == {"bounded"}


# `f` is the identity.
UNDECIDED_SPEC = """\
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property holds:
  type = Bool
  definition = forall x . 0 <= x <= 1 => f [x] ! 0 <= 2

property conjunction:
  type = Bool
  definition = (exists x . 0 <= x <= 1 and f [x] ! 0 >= 5)
    and (forall y . 0 <= y <= 1 => f [y] ! 0 <= 0.5)
"""


def _search_undecided(
    framework: Framework, tmp_path: Path, num_restarts: int = 1
) -> List[ProgressEvent]:
    framework.seed(0)
    specification = tmp_path / "spec.vcl"
    specification.write_text(UNDECIDED_SPEC)
    events = compile_and_search(
        specification,
        tmp_path / "cache",
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        networks={"f": lambda x: x},
        num_restarts=num_restarts,
    )
    return list(events)


def test_search_no_counterexample(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that a property for which no counterexample is found is undecided
    rather than verified, as a counterexample may still exist.
    """
    events = _search_undecided(framework, tmp_path)
    holds = PropertyAddress("holds", ())
    query = QueryAddress(1, holds)
    assert property_results(events)["holds"] == Inconclusive(
        (NoCounterexampleFound((query,), ("x",)),)
    )
    assert QueryFinish(query, QueryUndecided()) in events


def test_search_undecided_conjunct(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that a conjunction is still searched after a conjunct is undecided,
    as a later conjunct may be false, which decides the conjunction.
    """
    events = _search_undecided(framework, tmp_path)
    conjunction = PropertyAddress("conjunction", ())
    first, second = QueryAddress(1, conjunction), QueryAddress(2, conjunction)
    assert QueryFinish(first, QueryUndecided()) in events
    assert QueryFinish(second, QuerySatisfied()) in events
    result = property_results(events)["conjunction"]
    # Only the counterexample is evidence, as it alone decides the conjunction.
    assert isinstance(result, Falsified)
    counterexample = result.counterexample()
    assert counterexample is not None and counterexample.query == second
    y = counterexample.variables["y"]
    assert y.type_name == "Real" and not isinstance(y.value, dict)
    assert 0.5 < float(y.value) <= 1


def test_search_undecided_witness(framework: Framework, tmp_path: Path) -> None:
    """Tests the evidence of an `exists` for which no witness is found."""
    framework.seed(0)
    specification = tmp_path / "spec.vcl"
    specification.write_text(
        UNDECIDED_SPEC.split("property")[0]
        + "property found:\n"
        + "  definition = exists x . 0 <= x <= 1 and f [x] ! 0 >= 5\n"
    )
    events = list(
        compile_and_search(
            specification,
            tmp_path / "cache",
            backend=framework.backend(),
            networks={"f": lambda x: x},
        )
    )
    found = PropertyAddress("found", ())
    assert property_results(events)["found"] == Inconclusive(
        (NoWitnessFound((QueryAddress(1, found),), ("x",)),)
    )


FOREACH_SPEC = """\
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

bounds : Vector Real 2
bounds = [0.5, 5]

property p:
  type = Vector Bool 2
  definition = foreach i . exists x . 0 <= x <= 1 and f [x] ! 0 >= bounds ! i
"""


FOREACH_IN_SPEC = """\
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = List Bool
  definition = foreach b in [0.5, 5] . exists x . 0 <= x <= 1 and f [x] ! 0 >= b
"""


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "source",
    [
        pytest.param(FOREACH_SPEC, id="vector"),
        pytest.param(FOREACH_IN_SPEC, id="list"),
    ],
)
def test_search_foreach(framework: Framework, tmp_path: Path, source: str) -> None:
    """
    Tests that each element of a property declared with `foreach` is searched
    as a separate individual property, as for verification.
    """
    framework.seed(0)
    specification = tmp_path / "spec.vcl"
    specification.write_text(source)
    events = list(
        compile_and_search(
            specification,
            tmp_path / "cache",
            backend=framework.backend(),
            networks={"f": lambda x: x},
        )
    )
    check_event_order(events)
    results = {
        e.property_address: e.result for e in events if isinstance(e, PropertyFinish)
    }
    first, second = PropertyAddress("p", (0,)), PropertyAddress("p", (1,))
    assert list(results) == [first, second]
    # A witness exists for the first element, but not for the second.
    assert isinstance(results[first], Verified)
    assert results[second] == Inconclusive(
        (NoWitnessFound((QueryAddress(1, second),), ("x",)),)
    )


def test_search_select(framework: Framework, tmp_path: Path) -> None:
    """Tests searching only some of the properties and queries."""
    framework.seed(0)
    specification = tmp_path / "spec.vcl"
    specification.write_text(UNDECIDED_SPEC)
    cache = compile_search(
        specification, tmp_path / "cache", logic=VehicleDifferentiableLogic()
    )
    conjunction = PropertyAddress("conjunction", ())
    holds = PropertyAddress("holds", ())
    first, second = QueryAddress(1, conjunction), QueryAddress(2, conjunction)

    def run(select: List[Selector]) -> List[ProgressEvent]:
        run = search(
            cache,
            backend=framework.backend(),
            networks={"f": lambda x: x},
            select=select,
        )
        return list(run)

    # The second query has a counterexample, but the first does not.
    events = run([second])
    results = property_results(events)
    assert list(results) == ["conjunction"]
    assert isinstance(results["conjunction"], Falsified)
    assert QuerySkipped(first, SkipReason.NOT_SELECTED) in events
    expected = {holds: None, conjunction: PropertyStatus.FALSIFIED}
    assert cache.read_results() == expected
    # An inconclusive search of some of the queries keeps the earlier result.
    assert isinstance(property_results(run([first]))["conjunction"], Inconclusive)
    assert cache.read_results() == expected
    with pytest.raises(InvalidSelectorError, match="'conjunction' are 1 to 2"):
        run(["conjunction:3"])
    # Raised by the call, rather than when iteration starts.
    with pytest.raises(InvalidSelectorError, match="expected the name"):
        search(cache, backend=framework.backend(), select=["p["])


def test_search_unbounded_variable(framework: Framework, tmp_path: Path) -> None:
    """
    Tests that a variable which the domain leaves unbounded starts the search
    at a finite point. Otherwise the gradient of `x`, which is optimised while
    `y` keeps its starting point, is not a number, and `x` is not optimised.
    """
    framework.seed(0)
    specification = tmp_path / "spec.vcl"
    specification.write_text(
        UNDECIDED_SPEC.split("property")[0]
        + "property found:\n"
        + "  definition = exists x y . 0 <= x <= 1 and f [x] ! 0 >= 0.9\n"
        + "    and 0.001 * f [x] ! 0 * f [y] ! 0 <= 1\n"
    )
    events = list(
        compile_and_search(
            specification,
            tmp_path / "cache",
            backend=framework.backend(),
            networks={"f": lambda x: x},
            num_restarts=1,
        )
    )
    found = PropertyAddress("found", ())
    assert QueryFinish(QueryAddress(1, found), QuerySatisfied()) in events


def test_search_restarts(
    framework: Framework, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """
    Tests that a query for which no witness is found is searched again, up to
    `num_restarts` times in all.
    """
    calls: List[str] = []
    _optimise_candidate = _execute._optimise_candidate

    def counting_search_witness(*args: Any, **kwargs: Any) -> Any:
        calls.append("search")
        return _optimise_candidate(*args, **kwargs)

    monkeypatch.setattr(_execute, "_optimise_candidate", counting_search_witness)
    events = _search_undecided(framework, tmp_path, num_restarts=3)
    # `holds` and the first conjunct of `conjunction` are never found, so are
    # each searched 3 times, while the second conjunct is found at once.
    assert [e.query_address for e in events if isinstance(e, QueryStart)] == [
        QueryAddress(1, PropertyAddress("holds", ())),
        QueryAddress(1, PropertyAddress("conjunction", ())),
        QueryAddress(2, PropertyAddress("conjunction", ())),
    ]
    assert len(calls) == 7


def test_search_invalid_restarts(framework: Framework, tmp_path: Path) -> None:
    # Raised by the call, rather than when iteration starts.
    with pytest.raises(ValueError, match="num_restarts"):
        compile_and_search(
            BOUNDED,
            tmp_path / "cache",
            backend=framework.backend(),
            networks={"network": framework.network(Linear([[1.0]]))},
            num_restarts=0,
        )


def test_search_async(framework: Framework, tmp_path: Path) -> None:
    """Tests that iterating a search asynchronously produces the same events."""
    expected = _search_undecided(framework, tmp_path)

    async def run() -> List[ProgressEvent]:
        framework.seed(0)
        return [
            event
            async for event in compile_and_search(
                tmp_path / "spec.vcl",
                tmp_path / "cache",
                backend=framework.backend(),
                logic=VehicleDifferentiableLogic(),
                networks={"f": lambda x: x},
            )
        ]

    events = asyncio.run(run())
    # The values found depend on the random starting points.
    assert [type(e) for e in events] == [type(e) for e in expected]
    assert property_results(events).keys() == property_results(expected).keys()


def test_search_cancel(framework: Framework, tmp_path: Path) -> None:
    """Tests that a cancelled search produces no more events."""
    specification = tmp_path / "spec.vcl"
    specification.write_text(UNDECIDED_SPEC)
    events: List[ProgressEvent] = []
    with compile_and_search(
        specification,
        tmp_path / "cache",
        backend=framework.backend(),
        logic=VehicleDifferentiableLogic(),
        networks={"f": lambda x: x},
    ) as run:
        for event in run:
            events.append(event)
            if isinstance(event, QueryStart):
                run.cancel()
    assert run.cancelled
    assert isinstance(events[-1], QueryStart)
