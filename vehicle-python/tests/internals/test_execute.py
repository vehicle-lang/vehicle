"""
Tests for verifying the properties in a verification cache, using a fake
solver that answers each query as it is told to.
"""

import shutil
import time
from pathlib import Path
from typing import Collection, Dict, List, Optional, Union

import pytest

from vehicle_lang import session
from vehicle_lang.verify._address import (
    PropertyAddress,
    QueryAddress,
    property_result_path,
)
from vehicle_lang.verify._events import (
    MultiPropertyFinish,
    MultiPropertyStart,
    ProgressEvent,
    PropertyFinish,
    PropertyStart,
    QueryError,
    QueryFinish,
    QuerySkipped,
    QueryStart,
    VerificationFinish,
    VerificationStart,
)
from vehicle_lang.verify._execute import execute_verification
from vehicle_lang.verify._integrity import AlteredResourcesError
from vehicle_lang.verify._plan import MetaNetwork
from vehicle_lang.verify._solver import QueryFailure, QueryResult, SolverTimedOut

from ..config import PYTHON_TEST_SPECS_PATH

SAT = QueryResult(True)
UNSAT = QueryResult(False)

# `p!0` is a disjunction of two queries, and `p!1` is a single negated query.
MULTIPROPERTY_SPEC = (PYTHON_TEST_SPECS_PATH / "test_multiproperty.vcl").read_text()

# `t` is decided during compilation, and `c` is the conjunction of a negated
# query (query 1) and a query (query 2).
STRUCTURE_SPEC = """\
@network
f : Real -> Real

@property
t : Bool
t = 1 > 0

@property
c : Bool
c = (forall x . 0 < x < 1 => f x <= 1) and (exists x . 0 < x < 1 and f x >= 3)
"""


class FakeSolver:
    """Answers each query by looking up the name of its file."""

    def __init__(
        self,
        answers: Dict[str, Union[QueryResult, QueryFailure]],
        delay: float = 0,
    ) -> None:
        self.answers = answers
        self.delay = delay
        self.queries: List[str] = []

    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        assert query_file.is_file()
        assert [name for name, _, _ in meta_network] == ["f"]
        assert set(variables) == {"f_X", "f_Y"}
        self.queries.append(query_file.name)
        time.sleep(self.delay)
        answer = self.answers[query_file.name]
        if isinstance(answer, QueryFailure):
            raise answer
        return answer


def _compile(tmp_path: Path, specification: str) -> Path:
    spec = tmp_path / "spec.vcl"
    spec.write_text(specification, encoding="utf-8")
    onnx = tmp_path / "net.onnx"
    shutil.copy(PYTHON_TEST_SPECS_PATH / "fake.onnx", onnx)
    cache = tmp_path / "cache"
    session.execute_command(
        [
            "compile",
            "queries",
            "--format",
            "VNNLibQueries",
            "--specification",
            str(spec),
            "--network",
            f"f:{onnx}",
            "--output",
            str(cache),
        ]
    )
    return cache


def _run(cache: Path, solver: FakeSolver) -> List[ProgressEvent]:
    events = list(execute_verification(cache, solver))
    _check_event_order(events)
    return events


def _check_event_order(events: List[ProgressEvent]) -> None:
    """Checks the guarantees on the order of events given by `verify`."""
    assert isinstance(events[0], VerificationStart)
    assert isinstance(events[-1], VerificationFinish)
    multi_property: Optional[str] = None
    property: Optional[PropertyAddress] = None
    query: Optional[QueryAddress] = None
    # The number of queries of the current property not yet run or skipped.
    remaining = 0
    for previous, event in zip(events, events[1:]):
        assert previous.timestamp <= event.timestamp
    for event in events[1:-1]:
        if isinstance(event, MultiPropertyStart):
            assert multi_property is None
            multi_property = event.propertyName
        elif isinstance(event, MultiPropertyFinish):
            assert property is None and event.propertyName == multi_property
            multi_property = None
        elif isinstance(event, PropertyStart):
            assert multi_property == event.propertyAddress.propertyName
            assert property is None
            property = event.propertyAddress
            remaining = event.totalQueries
        elif isinstance(event, PropertyFinish):
            assert query is None and event.propertyAddress == property
            # Every query was either run or skipped.
            assert remaining == 0
            property = None
        elif isinstance(event, QueryStart):
            assert query is None and event.queryAddress.property == property
            query = event.queryAddress
            remaining -= 1
        elif isinstance(event, QuerySkipped):
            assert query is None and event.queryAddress.property == property
            remaining -= 1
        elif isinstance(event, QueryFinish):
            assert event.queryAddress == query
            query = None
        elif isinstance(event, QueryError):
            # Ends both the query and its property.
            assert event.queryAddress == query
            query = None
            property = None
        else:
            raise AssertionError(f"unexpected event {event}")
    assert multi_property is None and property is None and query is None


def _result(cache: Path, address: PropertyAddress) -> str:
    return property_result_path(cache, address).read_text()


P0 = PropertyAddress("p", (0,))
P1 = PropertyAddress("p", (1,))
C = PropertyAddress("c", ())


def test_events(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver({"p-0-query1.txt": SAT, "p-1-query1.txt": UNSAT})
    assert _run(cache, solver) == [
        VerificationStart(),
        MultiPropertyStart("p"),
        PropertyStart(P0, 2),
        QueryStart(QueryAddress(1, P0)),
        QueryFinish(QueryAddress(1, P0), True),
        QuerySkipped(QueryAddress(2, P0)),
        PropertyFinish(P0, True),
        PropertyStart(P1, 1),
        QueryStart(QueryAddress(1, P1)),
        QueryFinish(QueryAddress(1, P1), False),
        PropertyFinish(P1, True),
        MultiPropertyFinish("p"),
        VerificationFinish(),
    ]
    # The second query of `p!0` is not needed.
    assert solver.queries == ["p-0-query1.txt", "p-1-query1.txt"]
    # Written as Haskell's `show` of a `Bool`, as `vehicle validate` reads it.
    assert _result(cache, P0) == "True"
    assert _result(cache, P1) == "True"
    output = session.execute_command(["validate", "--cache", str(cache)])
    assert output is not None and "Status: verified" in output


def test_unsatisfiable_query_does_not_stop_query_set(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver(
        {"p-0-query1.txt": UNSAT, "p-0-query2.txt": SAT, "p-1-query1.txt": UNSAT}
    )
    events = _run(cache, solver)
    assert solver.queries == ["p-0-query1.txt", "p-0-query2.txt", "p-1-query1.txt"]
    assert PropertyFinish(P0, True) in events


def test_unsatisfiable_query_set(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver(
        {"p-0-query1.txt": UNSAT, "p-0-query2.txt": UNSAT, "p-1-query1.txt": UNSAT}
    )
    events = _run(cache, solver)
    assert PropertyFinish(P0, False) in events
    assert _result(cache, P0) == "False"


def test_counterexample(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver({"p-0-query1.txt": SAT, "p-1-query1.txt": SAT})
    events = _run(cache, solver)
    # The query of `p!1` is negated, so a satisfying assignment falsifies it.
    assert PropertyFinish(P1, False) in events
    assert _result(cache, P1) == "False"


def test_trivial_property(tmp_path: Path) -> None:
    cache = _compile(tmp_path, STRUCTURE_SPEC)
    solver = FakeSolver({"c-query1.txt": UNSAT, "c-query2.txt": SAT})
    events = _run(cache, solver)
    t = PropertyAddress("t", ())
    start = events.index(PropertyStart(t, 0))
    assert events[start + 1] == PropertyFinish(t, True)
    assert _result(cache, t) == "True"


@pytest.mark.parametrize(
    "answers, queries, verified",
    [
        # The first conjunct is false, so the second is not needed.
        ((SAT, SAT), ["c-query1.txt"], False),
        ((UNSAT, UNSAT), ["c-query1.txt", "c-query2.txt"], False),
        ((UNSAT, SAT), ["c-query1.txt", "c-query2.txt"], True),
    ],
)  # type: ignore[untyped-decorator]
def test_conjunction(
    tmp_path: Path, answers: List[QueryResult], queries: List[str], verified: bool
) -> None:
    cache = _compile(tmp_path, STRUCTURE_SPEC)
    solver = FakeSolver({"c-query1.txt": answers[0], "c-query2.txt": answers[1]})
    events = _run(cache, solver)
    assert solver.queries == queries
    skipped = [e.queryAddress for e in events if isinstance(e, QuerySkipped)]
    # The queries that were not run were skipped.
    expected = [QueryAddress(2, C)] if len(queries) == 1 else []
    assert skipped == expected
    assert PropertyStart(C, 2) in events
    assert PropertyFinish(C, verified) in events
    assert _result(cache, C) == str(verified)


def test_query_failure(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    failure = SolverTimedOut(("solver", "verify", "p-0-query1.txt"))
    solver = FakeSolver({"p-0-query1.txt": failure, "p-1-query1.txt": UNSAT})
    events = _run(cache, solver)
    error = QueryError(QueryAddress(1, P0), failure)
    assert error.errorMessage == (
        "While verifying query 1 of property 'p!0': Verification timed out."
    )
    # The error takes the place of the property's `PropertyFinish` event, and
    # the remaining properties are still verified.
    assert events[2:5] == [
        PropertyStart(P0, 2),
        QueryStart(QueryAddress(1, P0)),
        error,
    ]
    # The remaining query of the property is not reported as skipped.
    assert not any(isinstance(e, QuerySkipped) for e in events)
    assert not any(
        isinstance(e, PropertyFinish) and e.propertyAddress == P0 for e in events
    )
    assert PropertyFinish(P1, True) in events
    assert solver.queries == ["p-0-query1.txt", "p-1-query1.txt"]
    assert _result(cache, P0) == "False"


def test_timestamps(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    delay = 0.1
    solver = FakeSolver({"p-0-query1.txt": SAT, "p-1-query1.txt": UNSAT}, delay)
    before = time.time()
    events = _run(cache, solver)
    after = time.time()
    assert all(before <= e.timestamp <= after for e in events)
    # The time the solver spent on a query is between its start and finish.
    starts = {e.queryAddress: e.timestamp for e in events if isinstance(e, QueryStart)}
    finishes = [e for e in events if isinstance(e, QueryFinish)]
    assert len(finishes) == 2
    for finish in finishes:
        assert finish.timestamp - starts[finish.queryAddress] >= delay


def test_resources_checked_before_verification(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    with open(tmp_path / "net.onnx", "ab") as network:
        network.write(b"altered")
    solver = FakeSolver({})
    with pytest.raises(AlteredResourcesError):
        execute_verification(cache, solver)
    assert solver.queries == []
