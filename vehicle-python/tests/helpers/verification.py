"""The addresses, evidence and events of verifying a specification."""

from fractions import Fraction
from pathlib import Path
from typing import Any, Dict, List, Mapping, Union

from vehicle_lang.common._cache import (
    CacheBackend,
    PropertyStatus,
    write_property_result,
)
from vehicle_lang.common.compiler._haskell.data import DenseTensor
from vehicle_lang.common.progress import (
    CounterexampleFound,
    MultiPropertyFinish,
    MultiPropertyStart,
    NoCounterexampleExists,
    NoCounterexampleFound,
    NoWitnessExists,
    NoWitnessFound,
    ProgressEvent,
    PropertyAddress,
    PropertyFinish,
    PropertyStart,
    QuantifiedVariableAssignment,
    QueryAddress,
    QueryFinish,
    QuerySatisfied,
    QueryStart,
    QueryUnsatisfiable,
    RunFinish,
    RunStart,
    Verified,
    WitnessFound,
)

# The properties of `MULTIPROPERTY_SPEC`.
P0 = PropertyAddress("p", (0,))
P1 = PropertyAddress("p", (1,))

# Rules for `vnnlibTestSolver` under which both properties of
# `MULTIPROPERTY_SPEC` hold, `p!0` with the witness `x = 0.5` from its second
# query. The rules only see the names of the query files, and only `p!0` has a
# second query, so it is the one that is satisfiable.
RULES: List[Dict[str, Any]] = [
    {
        "match": "query2.txt",
        "result": "sat",
        "assignments": {"f_X": [0.5], "f_Y": [0.25]},
    },
    {"match": "*", "result": "unsat"},
]


def record_result(cache: Path, address: PropertyAddress, verified: bool) -> None:
    """Records the result of a property, as `vehicle verify` does."""
    status = PropertyStatus.VERIFIED if verified else PropertyStatus.FALSIFIED
    write_property_result(cache, address, CacheBackend.VERIFICATION, status)


################################################################################
# Evidence


def scalar(value: Union[int, Fraction]) -> DenseTensor:
    return DenseTensor((), (Fraction(value),))


def real(value: Union[int, Fraction]) -> QuantifiedVariableAssignment[DenseTensor]:
    return QuantifiedVariableAssignment("Real", scalar(value))


def witness(
    query: int,
    property: PropertyAddress,
    name: str = "x",
    value: Fraction = Fraction(1, 2),
) -> WitnessFound[DenseTensor]:
    """A witness that assigns the value to the variable `name` of type `Real`."""
    return WitnessFound(QueryAddress(query, property), {name: real(value)})


def counterexample(
    query: int,
    property: PropertyAddress,
    name: str = "x",
    value: Fraction = Fraction(1, 2),
) -> CounterexampleFound[DenseTensor]:
    """A counterexample that assigns the value to the variable `name` of type `Real`."""
    return CounterexampleFound(QueryAddress(query, property), {name: real(value)})


def no_witness(
    queries: List[int], property: PropertyAddress, name: str = "x"
) -> NoWitnessExists:
    return NoWitnessExists(tuple(QueryAddress(q, property) for q in queries), (name,))


def no_counterexample(
    queries: List[int], property: PropertyAddress, name: str = "x"
) -> NoCounterexampleExists:
    return NoCounterexampleExists(
        tuple(QueryAddress(q, property) for q in queries), (name,)
    )


def no_witness_found(
    queries: List[int], property: PropertyAddress, name: str = "x"
) -> NoWitnessFound:
    return NoWitnessFound(tuple(QueryAddress(q, property) for q in queries), (name,))


def no_counterexample_found(
    queries: List[int], property: PropertyAddress, name: str = "x"
) -> NoCounterexampleFound:
    return NoCounterexampleFound(
        tuple(QueryAddress(q, property) for q in queries), (name,)
    )


################################################################################
# Events


def multiproperty_events(assignment: Mapping[str, Fraction]) -> List[ProgressEvent]:
    """
    The events of verifying `MULTIPROPERTY_SPEC`, when the first query of
    `p!0` is not satisfiable, its second is satisfied by the solver's
    assignment, whose value of `x` is 0.5, and the query of `p!1` is not
    satisfiable.
    """
    return [
        RunStart(),
        MultiPropertyStart("p"),
        PropertyStart(P0, 2),
        QueryStart(QueryAddress(1, P0)),
        QueryFinish(QueryAddress(1, P0), QueryUnsatisfiable()),
        QueryStart(QueryAddress(2, P0)),
        QueryFinish(QueryAddress(2, P0), QuerySatisfied(dict(assignment))),
        PropertyFinish(P0, Verified((witness(2, P0),))),
        PropertyStart(P1, 1),
        QueryStart(QueryAddress(1, P1)),
        QueryFinish(QueryAddress(1, P1), QueryUnsatisfiable()),
        PropertyFinish(P1, Verified((no_counterexample([1], P1),))),
        MultiPropertyFinish("p"),
        RunFinish(),
    ]
