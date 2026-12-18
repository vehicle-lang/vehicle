"""
Tests for verifying the properties in a verification cache, using a fake
solver that answers each query as it is told to.
"""

import shutil
import time
from fractions import Fraction
from pathlib import Path
from typing import Collection, Dict, List, Optional, Union

import pytest
from vehicle_lang.common._cache import property_result_path
from vehicle_lang.common._integrity import AlteredResourcesError
from vehicle_lang.common.compiler._haskell.data import DenseTensor
from vehicle_lang.common.compiler._haskell.verification import (
    MetaNetwork,
    PropertyAddress,
    QueryAddress,
)
from vehicle_lang.common.compiler.bindings import session
from vehicle_lang.validation import validate
from vehicle_lang.verification._events import (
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
from vehicle_lang.verification._evidence import (
    CounterexampleFound,
    Falsified,
    NoCounterexampleExists,
    NoWitnessExists,
    PropertyResult,
    Verified,
    WitnessFound,
)
from vehicle_lang.verification._execute import execute_verification
from vehicle_lang.verification._reconstruct import QuantifiedVariableAssignment
from vehicle_lang.verification._solver import (
    QueryFailure,
    QueryResult,
    Satisfiable,
    SolverTimedOut,
    Unsatisfiable,
)

from ..config import PYTHON_TEST_SPECS_PATH

SAT = Satisfiable({"f_X": Fraction(1, 2), "f_Y": Fraction(0)})
UNSAT = Unsatisfiable()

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
            multi_property = event.property_name
        elif isinstance(event, MultiPropertyFinish):
            assert property is None and event.property_name == multi_property
            multi_property = None
        elif isinstance(event, PropertyStart):
            assert multi_property == event.property_address.propertyName
            assert property is None
            property = event.property_address
            remaining = event.total_queries
        elif isinstance(event, PropertyFinish):
            assert query is None and event.property_address == property
            # Every query was either run or skipped.
            assert remaining == 0
            property = None
        elif isinstance(event, QueryStart):
            assert query is None and event.query_address.property == property
            query = event.query_address
            remaining -= 1
        elif isinstance(event, QuerySkipped):
            assert query is None and event.query_address.property == property
            remaining -= 1
        elif isinstance(event, QueryFinish):
            assert event.query_address == query
            query = None
        elif isinstance(event, QueryError):
            # Ends both the query and its property.
            assert event.query_address == query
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


def _variable(name: str) -> Dict[str, QuantifiedVariableAssignment]:
    # The value given by `SAT`.
    return {
        name: QuantifiedVariableAssignment("Real", DenseTensor((), (Fraction(1, 2),)))
    }


def _witness(query: int, property: PropertyAddress, name: str = "x") -> WitnessFound:
    return WitnessFound(QueryAddress(query, property), _variable(name))


def _counterexample(
    query: int, property: PropertyAddress, name: str = "x"
) -> CounterexampleFound:
    return CounterexampleFound(QueryAddress(query, property), _variable(name))


def _no_witness(
    queries: List[int], property: PropertyAddress, name: str = "x"
) -> NoWitnessExists:
    return NoWitnessExists(tuple(QueryAddress(q, property) for q in queries), (name,))


def _no_counterexample(
    queries: List[int], property: PropertyAddress, name: str = "x"
) -> NoCounterexampleExists:
    return NoCounterexampleExists(
        tuple(QueryAddress(q, property) for q in queries), (name,)
    )


def test_events(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver({"p-0-query1.txt": SAT, "p-1-query1.txt": UNSAT})
    assert _run(cache, solver) == [
        VerificationStart(),
        MultiPropertyStart("p"),
        PropertyStart(P0, 2),
        QueryStart(QueryAddress(1, P0)),
        QueryFinish(QueryAddress(1, P0), True, SAT.assignment),
        QuerySkipped(QueryAddress(2, P0)),
        PropertyFinish(P0, Verified((_witness(1, P0),))),
        PropertyStart(P1, 1),
        QueryStart(QueryAddress(1, P1)),
        QueryFinish(QueryAddress(1, P1), False),
        PropertyFinish(P1, Verified((_no_counterexample([1], P1),))),
        MultiPropertyFinish("p"),
        VerificationFinish(),
    ]
    # The second query of `p!0` is not needed.
    assert solver.queries == ["p-0-query1.txt", "p-1-query1.txt"]
    # Written as `True` or `False`, as `vehicle validate` reads it.
    assert _result(cache, P0) == "True"
    assert _result(cache, P1) == "True"
    assert validate(cache)


def test_unsatisfiable_query_does_not_stop_query_set(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver(
        {"p-0-query1.txt": UNSAT, "p-0-query2.txt": SAT, "p-1-query1.txt": UNSAT}
    )
    events = _run(cache, solver)
    assert solver.queries == ["p-0-query1.txt", "p-0-query2.txt", "p-1-query1.txt"]
    assert PropertyFinish(P0, Verified((_witness(2, P0),))) in events


def test_unsatisfiable_query_set(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver(
        {"p-0-query1.txt": UNSAT, "p-0-query2.txt": UNSAT, "p-1-query1.txt": UNSAT}
    )
    events = _run(cache, solver)
    # Both queries were needed to show that there is no witness.
    assert PropertyFinish(P0, Falsified((_no_witness([1, 2], P0),))) in events
    assert _result(cache, P0) == "False"


def test_counterexample(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver({"p-0-query1.txt": SAT, "p-1-query1.txt": SAT})
    events = _run(cache, solver)
    # The query of `p!1` is negated, so a satisfying assignment falsifies it.
    assert PropertyFinish(P1, Falsified((_counterexample(1, P1),))) in events
    assert _result(cache, P1) == "False"


def test_trivial_property(tmp_path: Path) -> None:
    cache = _compile(tmp_path, STRUCTURE_SPEC)
    solver = FakeSolver({"c-query1.txt": UNSAT, "c-query2.txt": SAT})
    events = _run(cache, solver)
    t = PropertyAddress("t", ())
    start = events.index(PropertyStart(t, 0))
    assert events[start + 1] == PropertyFinish(t, Verified(()))
    assert _result(cache, t) == "True"


@pytest.mark.parametrize(
    "answers, queries, result",
    [
        # The first conjunct is false, so the second is not needed.
        ((SAT, SAT), ["c-query1.txt"], Falsified((_counterexample(1, C),))),
        # The second is false, which is enough without the first.
        (
            (UNSAT, UNSAT),
            ["c-query1.txt", "c-query2.txt"],
            Falsified((_no_witness([2], C),)),
        ),
        # Both are needed.
        (
            (UNSAT, SAT),
            ["c-query1.txt", "c-query2.txt"],
            Verified((_no_counterexample([1], C), _witness(2, C))),
        ),
    ],
)  # type: ignore[untyped-decorator]
def test_conjunction(
    tmp_path: Path,
    answers: List[QueryResult],
    queries: List[str],
    result: PropertyResult,
) -> None:
    cache = _compile(tmp_path, STRUCTURE_SPEC)
    solver = FakeSolver({"c-query1.txt": answers[0], "c-query2.txt": answers[1]})
    events = _run(cache, solver)
    assert solver.queries == queries
    skipped = [e.query_address for e in events if isinstance(e, QuerySkipped)]
    # The queries that were not run were skipped.
    expected = [QueryAddress(2, C)] if len(queries) == 1 else []
    assert skipped == expected
    assert PropertyStart(C, 2) in events
    finish = PropertyFinish(C, result)
    assert finish in events
    assert _result(cache, C) == str(finish.verified)


# In `d`, the quantifiers are queries 1, 2 and 3.
DISJUNCTION_SPEC = """\
@network
f : Real -> Real

@property
d : Bool
d = ((exists x . 0 < x < 1 and f x >= 1) and (exists y . 0 < y < 1 and f y >= 2))
  or (forall z . 0 < z < 1 => f z <= 3)
"""
D = PropertyAddress("d", ())


@pytest.mark.parametrize(
    "answers, result",
    [
        ((SAT, SAT, SAT), Verified((_witness(1, D, "x"), _witness(2, D, "y")))),
        # The witness for `x` is not evidence, as its conjunction is false.
        ((SAT, UNSAT, UNSAT), Verified((_no_counterexample([3], D, "z"),))),
        # Each disjunct is needed to show that the disjunction is false.
        (
            (SAT, UNSAT, SAT),
            Falsified((_no_witness([2], D, "y"), _counterexample(3, D, "z"))),
        ),
    ],
)  # type: ignore[untyped-decorator]
def test_disjunction(
    tmp_path: Path, answers: List[QueryResult], result: PropertyResult
) -> None:
    cache = _compile(tmp_path, DISJUNCTION_SPEC)
    solver = FakeSolver({f"d-query{i + 1}.txt": a for i, a in enumerate(answers)})
    assert PropertyFinish(D, result) in _run(cache, solver)


def test_single_quantifier_helpers(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    solver = FakeSolver({"p-0-query1.txt": SAT, "p-1-query1.txt": SAT})
    finishes = [e for e in _run(cache, solver) if isinstance(e, PropertyFinish)]
    # `p!0` is an `exists`, and `p!1` is a `forall`.
    verified, falsified = (finish.result for finish in finishes)
    assert isinstance(verified, Verified) and isinstance(falsified, Falsified)
    assert verified.witness() == _witness(1, P0)
    assert falsified.counterexample() == _counterexample(1, P1)
    # Decided during compilation.
    assert Verified(()).witness() is None
    assert Falsified(()).counterexample() is None


@pytest.mark.parametrize(
    "result",
    [
        # A `forall`.
        Verified((_no_counterexample([1], C),)),
        # Several quantifiers.
        Verified((_no_counterexample([1], C), _witness(2, C))),
        Verified((_witness(1, C), _witness(2, C))),
    ],
)  # type: ignore[untyped-decorator]
def test_witness_of_other_properties(result: Verified) -> None:
    with pytest.raises(ValueError, match="not a single `exists`.*single witness"):
        result.witness()


@pytest.mark.parametrize(
    "result",
    [
        # An `exists`.
        Falsified((_no_witness([1], C),)),
        # Several quantifiers.
        Falsified((_no_witness([1], C), _counterexample(2, C))),
    ],
)  # type: ignore[untyped-decorator]
def test_counterexample_of_other_properties(result: Falsified) -> None:
    with pytest.raises(ValueError, match="not a single `forall`.*counterexample"):
        result.counterexample()


def test_left_nested_conjunction(tmp_path: Path) -> None:
    # The conjuncts are verified in the order in which they are written.
    spec = """\
@network
f : Real -> Real

@property
n : Bool
n = ((exists x . 0 < x < 1 and f x >= 1) and (exists y . 0 < y < 1 and f y >= 2))
  and (exists z . 0 < z < 1 and f z >= 3)
"""
    cache = _compile(tmp_path, spec)
    solver = FakeSolver({f"n-query{i}.txt": SAT for i in (1, 2, 3)})
    events = _run(cache, solver)
    assert solver.queries == ["n-query1.txt", "n-query2.txt", "n-query3.txt"]
    n = PropertyAddress("n", ())
    evidence = (_witness(1, n, "x"), _witness(2, n, "y"), _witness(3, n, "z"))
    assert PropertyFinish(n, Verified(evidence)) in events


def test_query_failure(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    failure = SolverTimedOut(("solver", "verify", "p-0-query1.txt"))
    solver = FakeSolver({"p-0-query1.txt": failure, "p-1-query1.txt": UNSAT})
    events = _run(cache, solver)
    error = QueryError(QueryAddress(1, P0), failure)
    assert error.error_message == (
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
        isinstance(e, PropertyFinish) and e.property_address == P0 for e in events
    )
    assert PropertyFinish(P1, Verified((_no_counterexample([1], P1),))) in events
    assert solver.queries == ["p-0-query1.txt", "p-1-query1.txt"]
    assert _result(cache, P0) == "False"


def test_resources_checked_before_verification(tmp_path: Path) -> None:
    cache = _compile(tmp_path, MULTIPROPERTY_SPEC)
    with open(tmp_path / "net.onnx", "ab") as network:
        network.write(b"altered")
    solver = FakeSolver({})
    with pytest.raises(AlteredResourcesError):
        execute_verification(cache, solver)
    assert solver.queries == []
