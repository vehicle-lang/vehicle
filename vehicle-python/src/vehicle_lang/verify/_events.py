"""
The events that report the progress of verification.
"""

from abc import ABCMeta
from dataclasses import dataclass
from typing import Optional

from ._address import PropertyAddress, QueryAddress
from ._reconstruct import Witness
from ._solver import QueryFailure, QueryVariableAssignment


@dataclass(init=False)
class ProgressEvent(metaclass=ABCMeta):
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
    propertyName: str


@dataclass
class MultiPropertyFinish(ProgressEvent):
    propertyName: str


@dataclass
class PropertyStart(ProgressEvent):
    propertyAddress: PropertyAddress


@dataclass
class PropertyFinish(ProgressEvent):
    propertyAddress: PropertyAddress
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
    queryAddress: QueryAddress


@dataclass
class QueryFinish(ProgressEvent):
    queryAddress: QueryAddress
    satisfied: bool
    # The solver's satisfying assignment to the variables of the query, i.e.
    # the inputs and outputs of the networks, keyed by their names in the query
    # file (e.g. `f_X[0]` in VNN-LIB), if the query is satisfiable and the
    # solver gave one. See `PropertyFinish.witness` for the values of the
    # variables in the specification.
    assignment: Optional[QueryVariableAssignment] = None


@dataclass
class QueryError(ProgressEvent):
    queryAddress: QueryAddress
    # Why the query was not decided, e.g. `SolverTimedOut` if the solver ran
    # out of time, or `SolverFailed` with the solver's output if it failed.
    failure: QueryFailure

    @property
    def errorMessage(self) -> str:
        """A description of the failure, for people to read."""
        address = self.queryAddress
        return (
            f"While verifying query {address.queryID} of property "
            f"'{address.property}': {self.failure}"
        )
