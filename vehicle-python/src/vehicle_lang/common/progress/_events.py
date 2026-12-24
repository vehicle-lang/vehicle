"""
The events that report the progress of `verify` and `search`.
"""

import shlex
import subprocess
import sys
import time
from abc import ABCMeta
from dataclasses import dataclass, field
from enum import Enum
from fractions import Fraction
from typing import Dict, Generic, Optional, Tuple, Union

from typing_extensions import TypeAlias

from ..compiler._haskell.verification import PropertyAddress, QueryAddress
from ..compiler.error import VehicleError
from ._evidence import PropertyResult, Verified
from ._values import V

################################################################################
# The results of queries

# The values that a solver assigned to the variables of a query, keyed by the
# names used in the plan's `queryVariableMapping`, e.g. `f_X[0, 1]` for an
# element of a tensor and `f_X` for a scalar.
QueryVariableAssignment: TypeAlias = Dict[str, Fraction]


@dataclass(frozen=True)
class QuerySatisfied:
    """The query is satisfiable."""

    # The solver's satisfying assignment to the variables of the query, i.e.
    # the inputs and outputs of the networks, keyed by their names in the query
    # file (e.g. `f_X[0]` in VNN-LIB). `None` for `search`, which searches for
    # the values of the quantified variables directly. See
    # `PropertyFinish.result` for the values of the quantified variables.
    assignment: Optional[QueryVariableAssignment] = None


@dataclass(frozen=True)
class QueryUnsatisfiable:
    """The solver proved that the query is not satisfiable."""


@dataclass(frozen=True)
class QueryUndecided:
    """
    It is not known whether the query is satisfiable: the solver reported that
    it could not decide it, or `search` did not find a witness.
    """


QueryResult: TypeAlias = Union[QuerySatisfied, QueryUnsatisfiable, QueryUndecided]


# Failures are compared by their values, so that the `QueryError` events that
# carry them can be compared, which makes them unhashable.
@dataclass
class QueryFailure(VehicleError):
    """
    Raised when the solver does not decide a query, i.e. it fails, gives up,
    or gives an answer that cannot be used, and carried by the `QueryError`
    event for the query.
    """

    # The command that was run, so that the failure can be reproduced.
    command: Tuple[str, ...]

    def _reproducer(self) -> str:
        return f"The command run was:\n\n  {command_line(self.command)}"


def command_line(command: Tuple[str, ...]) -> str:
    """The command as it would be typed in a terminal on this platform."""
    if sys.platform == "win32":
        return subprocess.list2cmdline(command)
    return shlex.join(command)


################################################################################
# Events


@dataclass(init=False)
class ProgressEvent(metaclass=ABCMeta):
    # When the event happened, in seconds since the epoch as given by
    # `time.time()`. It is taken when the work is done rather than when the
    # event is received, so e.g. the time spent on a query is the difference
    # between the timestamps of its `QueryStart` event and its `QueryFinish` or
    # `QueryError` event. It is ignored when comparing events.
    timestamp: float = field(default_factory=time.time, compare=False, kw_only=True)

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class ProgressEvent")


@dataclass
class RunStart(ProgressEvent):
    pass


@dataclass
class RunFinish(ProgressEvent):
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
    # The number of queries in the property, whether or not they are selected. Each of them is either run, and
    # has a `QueryStart` event, or skipped, and has a `QuerySkipped` event,
    # unless one of them fails, ending the property with a `QueryError` event.
    total_queries: int


@dataclass
class PropertyFinish(ProgressEvent, Generic[V]):
    property_address: PropertyAddress
    # Whether the property is true, false or undecided, and the evidence for
    # it, e.g. the values of the quantified variables that were found.
    result: PropertyResult[V]

    @property
    def verified(self) -> bool:
        """Whether the property was shown to be true."""
        return isinstance(self.result, Verified)


@dataclass
class QueryStart(ProgressEvent):
    query_address: QueryAddress


class SkipReason(Enum):
    """Why a query was not run."""

    # The result of its property was decided without it, e.g. because an
    # earlier query in a conjunction was false.
    NOT_NEEDED = "not needed"
    # It was not selected by the `select` argument of `verify` or `search`,
    # whether or not it was needed, so it may leave its property undecided.
    NOT_SELECTED = "not selected"


@dataclass
class QuerySkipped(ProgressEvent):
    """The query was not run."""

    query_address: QueryAddress
    reason: SkipReason


@dataclass
class QueryFinish(ProgressEvent):
    query_address: QueryAddress
    result: QueryResult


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
