"""
Tests for verifying the properties in a verification cache, using a fake
solver that answers each query as it is told to.
"""

from fractions import Fraction
from pathlib import Path
from typing import List, Optional, Sequence

import pytest
from vehicle_lang.common._cache import (
    PropertyStatus,
    VerificationCache,
    property_status,
)
from vehicle_lang.common._integrity import AlteredResourcesError
from vehicle_lang.common._selection import (
    InvalidSelectorError,
    Selector,
    parse_selectors,
)
from vehicle_lang.common.compiler._haskell.data import DenseTensor
from vehicle_lang.common.compiler._haskell.verification import (
    PropertyAddress,
    QueryAddress,
)
from vehicle_lang.common.progress import (
    Falsified,
    Inconclusive,
    ProgressEvent,
    PropertyFinish,
    PropertyResult,
    PropertyStart,
    QueryError,
    QueryFinish,
    QuerySkipped,
    QueryStart,
    QueryUndecided,
    SkipReason,
    Verified,
)
from vehicle_lang.validation import validate
from vehicle_lang.verification._execute import execute_verification
from vehicle_lang.verification._solver import (
    QueryResult,
    Satisfiable,
    SolverTimedOut,
    Unknown,
    Unsatisfiable,
)

from ..helpers.compile import MULTIPROPERTY_SPEC, compile_specification
from ..helpers.progress import check_event_order
from ..helpers.solvers import AcceptingChecker, FakeSolver
from ..helpers.verification import (
    P0,
    P1,
    counterexample,
    multiproperty_events,
    no_counterexample,
    no_counterexample_found,
    no_witness,
    no_witness_found,
    witness,
)

SAT = Satisfiable({"f_X": Fraction(1, 2), "f_Y": Fraction(0)})
UNSAT = Unsatisfiable()
UNKNOWN = Unknown()

# `p[0]` is a disjunction of two queries, and `p[1]` is a single negated query.
MULTIPROPERTY_SOURCE = MULTIPROPERTY_SPEC.read_text()

# `t` is decided during compilation, and `c` is the conjunction of a negated
# query (query 1) and a query (query 2).
STRUCTURE_SPEC = """\
network f:
  input x:
    type = Real
  output y:
    type = Real

property t:
  type = Bool
  definition = 1 > 0

property c:
  type = Bool
  definition = (forall x . 0 < x < 1 => f x <= 1) and (exists x . 0 < x < 1 and f x >= 3)
"""


def _run(
    cache: Path, solver: FakeSolver, select: Optional[Sequence[Selector]] = None
) -> List[ProgressEvent]:
    events = list(
        execute_verification(
            VerificationCache.open(cache),
            solver,
            AcceptingChecker(),
            parse_selectors(select),
        )
    )
    check_event_order(events)
    return events


def _result(cache: Path, address: PropertyAddress) -> Optional[PropertyStatus]:
    return VerificationCache.open(cache).read_result(address)


C = PropertyAddress("c", ())


def test_events(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver(
        {"p-0/query1.txt": UNSAT, "p-0/query2.txt": SAT, "p-1/query1.txt": UNSAT}
    )
    assert _run(cache, solver) == multiproperty_events(SAT.assignment)
    # An unsatisfiable query does not stop the rest of its query set.
    assert solver.queries == ["p-0/query1.txt", "p-0/query2.txt", "p-1/query1.txt"]
    assert _result(cache, P0) is PropertyStatus.VERIFIED
    assert _result(cache, P1) is PropertyStatus.VERIFIED
    assert validate(VerificationCache.open(cache))


def test_unsatisfiable_query_set(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver(
        {"p-0/query1.txt": UNSAT, "p-0/query2.txt": UNSAT, "p-1/query1.txt": UNSAT}
    )
    events = _run(cache, solver)
    # Both queries were needed to show that there is no witness.
    assert PropertyFinish(P0, Falsified((no_witness([1, 2], P0),))) in events
    assert _result(cache, P0) is PropertyStatus.FALSIFIED


def test_undecided_query_does_not_stop_query_set(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver(
        {"p-0/query1.txt": UNKNOWN, "p-0/query2.txt": SAT, "p-1/query1.txt": UNSAT}
    )
    events = _run(cache, solver)
    assert QueryFinish(QueryAddress(1, P0), QueryUndecided()) in events
    assert PropertyFinish(P0, Verified((witness(2, P0),))) in events


def test_undecided_query_set(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver(
        {"p-0/query1.txt": UNKNOWN, "p-0/query2.txt": UNSAT, "p-1/query1.txt": UNKNOWN}
    )
    events = _run(cache, solver)
    # Not every query of `p[0]` was shown to be unsatisfiable, so it is not
    # known whether there is a witness.
    assert PropertyFinish(P0, Inconclusive((no_witness_found([1, 2], P0),))) in events
    assert (
        PropertyFinish(P1, Inconclusive((no_counterexample_found([1], P1),))) in events
    )
    assert _result(cache, P0) is PropertyStatus.INCONCLUSIVE
    assert _result(cache, P1) is PropertyStatus.INCONCLUSIVE


def test_counterexample(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver({"p-0/query1.txt": SAT, "p-1/query1.txt": SAT})
    events = _run(cache, solver)
    # The query of `p[1]` is negated, so a satisfying assignment falsifies it.
    assert PropertyFinish(P1, Falsified((counterexample(1, P1),))) in events
    assert _result(cache, P1) is PropertyStatus.FALSIFIED


def test_trivial_property(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, STRUCTURE_SPEC).cache
    solver = FakeSolver({"c/query1.txt": UNSAT, "c/query2.txt": SAT})
    events = _run(cache, solver)
    t = PropertyAddress("t", ())
    start = events.index(PropertyStart(t, 0))
    assert events[start + 1] == PropertyFinish(t, Verified(()))
    assert _result(cache, t) is PropertyStatus.VERIFIED


@pytest.mark.parametrize(
    "answers, queries, result",
    [
        # The first conjunct is false, so the second is not needed.
        ((SAT, SAT), ["c/query1.txt"], Falsified((counterexample(1, C),))),
        # The second is false, which is enough without the first.
        (
            (UNSAT, UNSAT),
            ["c/query1.txt", "c/query2.txt"],
            Falsified((no_witness([2], C),)),
        ),
        # Both are needed.
        (
            (UNSAT, SAT),
            ["c/query1.txt", "c/query2.txt"],
            Verified((no_counterexample([1], C), witness(2, C))),
        ),
        # The first is undecided, but the second may still be false.
        (
            (UNKNOWN, UNSAT),
            ["c/query1.txt", "c/query2.txt"],
            Falsified((no_witness([2], C),)),
        ),
        # The second is true, which leaves the conjunction undecided.
        (
            (UNKNOWN, SAT),
            ["c/query1.txt", "c/query2.txt"],
            Inconclusive((no_counterexample_found([1], C),)),
        ),
    ],
)  # type: ignore[untyped-decorator]
def test_conjunction(
    tmp_path: Path,
    answers: List[QueryResult],
    queries: List[str],
    result: PropertyResult[DenseTensor],
) -> None:
    cache = compile_specification(tmp_path, STRUCTURE_SPEC).cache
    solver = FakeSolver({"c/query1.txt": answers[0], "c/query2.txt": answers[1]})
    events = _run(cache, solver)
    assert solver.queries == queries
    skipped = [e.query_address for e in events if isinstance(e, QuerySkipped)]
    # The queries that were not run were skipped.
    expected = [QueryAddress(2, C)] if len(queries) == 1 else []
    assert skipped == expected
    assert PropertyStart(C, 2) in events
    finish = PropertyFinish(C, result)
    assert finish in events
    assert _result(cache, C) is property_status(result)


# In `d`, the quantifiers are queries 1, 2 and 3.
DISJUNCTION_SPEC = """\
network f:
  input x:
    type = Real
  output y:
    type = Real

property d:
  type = Bool
  definition = ((exists x . 0 < x < 1 and f x >= 1) and (exists y . 0 < y < 1 and f y >= 2))
    or (forall z . 0 < z < 1 => f z <= 3)
"""
D = PropertyAddress("d", ())


@pytest.mark.parametrize(
    "answers, result",
    [
        ((SAT, SAT, SAT), Verified((witness(1, D, "x"), witness(2, D, "y")))),
        # The witness for `x` is not evidence, as its conjunction is false.
        ((SAT, UNSAT, UNSAT), Verified((no_counterexample([3], D, "z"),))),
        # Each disjunct is needed to show that the disjunction is false.
        (
            (SAT, UNSAT, SAT),
            Falsified((no_witness([2], D, "y"), counterexample(3, D, "z"))),
        ),
        # The first disjunct is undecided, but the second is true.
        ((UNKNOWN, SAT, UNSAT), Verified((no_counterexample([3], D, "z"),))),
        # The first disjunct is undecided, and the second is false.
        ((UNKNOWN, SAT, SAT), Inconclusive((no_witness_found([1], D, "x"),))),
    ],
)  # type: ignore[untyped-decorator]
def test_disjunction(
    tmp_path: Path, answers: List[QueryResult], result: PropertyResult[DenseTensor]
) -> None:
    cache = compile_specification(tmp_path, DISJUNCTION_SPEC).cache
    solver = FakeSolver({f"d/query{i + 1}.txt": a for i, a in enumerate(answers)})
    assert PropertyFinish(D, result) in _run(cache, solver)


def test_single_quantifier_helpers(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver({"p-0/query1.txt": SAT, "p-1/query1.txt": SAT})
    finishes = [e for e in _run(cache, solver) if isinstance(e, PropertyFinish)]
    # `p[0]` is an `exists`, and `p[1]` is a `forall`.
    verified, falsified = (finish.result for finish in finishes)
    assert isinstance(verified, Verified) and isinstance(falsified, Falsified)
    assert verified.witness() == witness(1, P0)
    assert falsified.counterexample() == counterexample(1, P1)
    # Decided during compilation.
    assert Verified(()).witness() is None
    assert Falsified(()).counterexample() is None


@pytest.mark.parametrize(
    "result",
    [
        # A `forall`.
        Verified((no_counterexample([1], C),)),
        # Several quantifiers.
        Verified((no_counterexample([1], C), witness(2, C))),
        Verified((witness(1, C), witness(2, C))),
    ],
)  # type: ignore[untyped-decorator]
def test_witness_of_other_properties(result: Verified[DenseTensor]) -> None:
    with pytest.raises(ValueError, match="not a single `exists`.*single witness"):
        result.witness()


@pytest.mark.parametrize(
    "result",
    [
        # An `exists`.
        Falsified((no_witness([1], C),)),
        # Several quantifiers.
        Falsified((no_witness([1], C), counterexample(2, C))),
    ],
)  # type: ignore[untyped-decorator]
def test_counterexample_of_other_properties(result: Falsified[DenseTensor]) -> None:
    with pytest.raises(ValueError, match="not a single `forall`.*counterexample"):
        result.counterexample()


def test_left_nested_conjunction(tmp_path: Path) -> None:
    # The conjuncts are verified in the order in which they are written.
    spec = """\
network f:
  input x:
    type = Real
  output y:
    type = Real

property n:
  type = Bool
  definition = ((exists x . 0 < x < 1 and f x >= 1) and (exists y . 0 < y < 1 and f y >= 2))
    and (exists z . 0 < z < 1 and f z >= 3)
"""
    cache = compile_specification(tmp_path, spec).cache
    solver = FakeSolver({f"n/query{i}.txt": SAT for i in (1, 2, 3)})
    events = _run(cache, solver)
    assert solver.queries == ["n/query1.txt", "n/query2.txt", "n/query3.txt"]
    n = PropertyAddress("n", ())
    evidence = (witness(1, n, "x"), witness(2, n, "y"), witness(3, n, "z"))
    assert PropertyFinish(n, Verified(evidence)) in events


def test_query_failure(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    failure = SolverTimedOut(("solver", "verify", "p-0/query1.txt"))
    solver = FakeSolver({"p-0/query1.txt": failure, "p-1/query1.txt": UNSAT})
    events = _run(cache, solver)
    error = QueryError(QueryAddress(1, P0), failure)
    assert error.error_message == (
        "While verifying query 1 of property 'p[0]': Verification timed out."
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
    assert PropertyFinish(P1, Verified((no_counterexample([1], P1),))) in events
    assert solver.queries == ["p-0/query1.txt", "p-1/query1.txt"]
    assert _result(cache, P0) is PropertyStatus.ERRORED


def test_resources_checked_before_verification(tmp_path: Path) -> None:
    compiled = compile_specification(tmp_path, MULTIPROPERTY_SOURCE)
    with open(compiled.network, "ab") as network:
        network.write(b"altered")
    solver = FakeSolver({})
    with pytest.raises(AlteredResourcesError):
        execute_verification(
            VerificationCache.open(compiled.cache), solver, AcceptingChecker()
        )
    assert solver.queries == []


################################################################################
# Selecting what to verify


def test_select_property(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver({"p-1/query1.txt": UNSAT})
    events = _run(cache, solver, ["p[1]"])
    assert solver.queries == ["p-1/query1.txt"]
    # There are no events for the property that is not selected.
    starts = [e.property_address for e in events if isinstance(e, PropertyStart)]
    assert starts == [P1]
    assert _result(cache, P0) is None
    assert _result(cache, P1) is PropertyStatus.VERIFIED
    # The whole specification has not been verified until `p[0]` is as well,
    # which keeps the result of `p[1]`.
    assert not validate(VerificationCache.open(cache))
    _run(cache, FakeSolver({"p-0/query1.txt": SAT}), ["p[0]"])
    assert validate(VerificationCache.open(cache))


def test_select_query_witness(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver({"p-0/query2.txt": SAT})
    events = _run(cache, solver, [QueryAddress(2, P0)])
    assert solver.queries == ["p-0/query2.txt"]
    assert PropertyStart(P0, 2) in events
    assert QuerySkipped(QueryAddress(1, P0), SkipReason.NOT_SELECTED) in events
    # A witness for one query is enough, so the result is recorded.
    assert PropertyFinish(P0, Verified((witness(2, P0),))) in events
    assert _result(cache, P0) is PropertyStatus.VERIFIED


def test_select_query_undecided(tmp_path: Path) -> None:
    """
    Tests that queries that are not selected are never assumed to be
    unsatisfiable, and that the property's earlier result is kept.
    """
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver({"p-0/query1.txt": UNSAT})
    events = _run(cache, solver, ["p[0]:1"])
    assert PropertyFinish(P0, Inconclusive((no_witness_found([1, 2], P0),))) in events
    assert _result(cache, P0) is None

    _run(cache, FakeSolver({"p-0/query1.txt": SAT}), ["p[0]"])
    assert _result(cache, P0) is PropertyStatus.VERIFIED
    _run(cache, solver, ["p[0]:1"])
    assert _result(cache, P0) is PropertyStatus.VERIFIED
    # Nor is it replaced if the query fails.
    failure = SolverTimedOut(("solver",))
    _run(cache, FakeSolver({"p-0/query1.txt": failure}), ["p[0]:1"])
    assert _result(cache, P0) is PropertyStatus.VERIFIED


def test_select_every_query(tmp_path: Path) -> None:
    # The same as selecting the property.
    cache = compile_specification(tmp_path, MULTIPROPERTY_SOURCE).cache
    solver = FakeSolver({"p-0/query1.txt": UNSAT, "p-0/query2.txt": UNKNOWN})
    _run(cache, solver, ["p[0]:1", "p[0]:2"])
    assert _result(cache, P0) is PropertyStatus.INCONCLUSIVE


@pytest.mark.parametrize(
    "number, answer, result",
    [
        # `c` is a conjunction of a `forall` and an `exists`. Its `forall`
        # holding does not show that it is true.
        (1, UNSAT, Inconclusive((no_witness_found([2], C),))),
        # A counterexample shows that it is false. The other query is reported
        # as not selected, although it is not needed either.
        (1, SAT, Falsified((counterexample(1, C),))),
        (2, UNSAT, Falsified((no_witness([2], C),))),
        (2, SAT, Inconclusive((no_counterexample_found([1], C),))),
    ],
)  # type: ignore[untyped-decorator]
def test_select_query_of_conjunction(
    tmp_path: Path,
    number: int,
    answer: QueryResult,
    result: PropertyResult[DenseTensor],
) -> None:
    cache = compile_specification(tmp_path, STRUCTURE_SPEC).cache
    solver = FakeSolver({f"c/query{number}.txt": answer})
    events = _run(cache, solver, [f"c:{number}"])
    assert PropertyFinish(C, result) in events
    other = QueryAddress(3 - number, C)
    assert [e for e in events if isinstance(e, QuerySkipped)] == [
        QuerySkipped(other, SkipReason.NOT_SELECTED)
    ]


def test_not_needed_reason(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, STRUCTURE_SPEC).cache
    events = _run(cache, FakeSolver({"c/query1.txt": SAT}), ["c"])
    assert QuerySkipped(QueryAddress(2, C), SkipReason.NOT_NEEDED) in events


def test_select_missing_before_verification(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, STRUCTURE_SPEC).cache
    # Raised by the call, before any event is produced. `t` is trivial.
    with pytest.raises(InvalidSelectorError, match="'t' has no queries"):
        execute_verification(
            VerificationCache.open(cache),
            FakeSolver({}),
            AcceptingChecker(),
            parse_selectors(["c", "t:1"]),
        )
