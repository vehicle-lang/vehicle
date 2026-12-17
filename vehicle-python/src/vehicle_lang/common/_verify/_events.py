"""
The events that report the progress of verification.
"""

import time
from abc import ABCMeta
from dataclasses import dataclass, field
from typing import Optional

from ...compiler._haskell.verification import PropertyAddress, QueryAddress
from ._reconstruct import Witness
from ._solver import QueryFailure, QueryVariableAssignment


@dataclass(init=False)
class ProgressEvent(metaclass=ABCMeta):
    # When the event happened, in seconds since the epoch as given by
    # `time.time()`. It is taken when the work is done rather than when the
    # event is received, so e.g. the time the solver spent on a query is the
    # difference between the timestamps of its `QueryStart` event and its
    # `QueryFinish` or `QueryError` event. It is ignored when comparing events.
    timestamp: float = field(default_factory=time.time, compare=False, kw_only=True)

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class ProgressEvent")


@dataclass
class VerificationStart(ProgressEvent):
    pass


@dataclass
class VerificationFinish(ProgressEvent):
    pass


@dataclass
class MultiPropertyStart(ProgressEvent):
    property_name: str


@dataclass
class MultiPropertyFinish(ProgressEvent):
    property_name: str


@dataclass
class PropertyStart(ProgressEvent):
    property_address: PropertyAddress
    # The number of queries in the property. Each of them is either run, and
    # has a `QueryStart` event, or skipped, and has a `QuerySkipped` event,
    # unless one of them fails, ending the property with a `QueryError` event.
    total_queries: int


@dataclass
class PropertyFinish(ProgressEvent):
    property_address: PropertyAddress
    verified: bool
    # The values of the quantified variables in the specification that decided
    # the property, reconstructed from the solver's assignment to the variables
    # of the deciding query, if that query was satisfiable and the solver gave
    # an assignment. If the property is verified then the values show why,
    # e.g. by giving an `x` for `exists x . ...`, and otherwise they are a
    # counterexample.
    witness: Optional[Witness] = None


@dataclass
class QueryStart(ProgressEvent):
    query_address: QueryAddress


@dataclass
class QuerySkipped(ProgressEvent):
    """
    The query was not run, as the result of its property was decided without
    it, e.g. because an earlier query in a conjunction was false.
    """

    query_address: QueryAddress


@dataclass
class QueryFinish(ProgressEvent):
    query_address: QueryAddress
    satisfied: bool
    # The solver's satisfying assignment to the variables of the query, i.e.
    # the inputs and outputs of the networks, keyed by their names in the query
    # file (e.g. `f_X[0]` in VNN-LIB), if the query is satisfiable and the
    # solver gave one. See `PropertyFinish.witness` for the values of the
    # variables in the specification.
    assignment: Optional[QueryVariableAssignment] = None


@dataclass
class QueryError(ProgressEvent):
    query_address: QueryAddress
    # Why the query was not decided, e.g. `SolverTimedOut` if the solver ran
    # out of time, or `SolverFailed` with the solver's output if it failed.
    failure: QueryFailure

    @property
    def error_message(self) -> str:
        """A description of the failure, for people to read."""
        address = self.query_address
        return (
            f"While verifying query {address.queryID} of property "
            f"'{address.property}': {self.failure}"
        )
