"""
The events that report the progress of verification.
"""

from abc import ABCMeta
from dataclasses import dataclass
from typing import Optional

from ._address import PropertyAddress, QueryAddress
from ._reconstruct import Witness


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
    # The values of the variables that decided the property, if it was decided
    # by a satisfiable query for which the solver gave a satisfying assignment.
    # If the property is verified then the values show why, e.g. by giving
    # an `x` for `exists x . ...`, and otherwise they are a counterexample.
    witness: Optional[Witness] = None


@dataclass
class QueryStart(ProgressEvent):
    queryAddress: QueryAddress


@dataclass
class QueryFinish(ProgressEvent):
    queryAddress: QueryAddress
    satisfied: bool
    # The values of the user variables, if the query is satisfiable and the
    # solver gave a satisfying assignment.
    witness: Optional[Witness] = None


@dataclass
class QueryError(ProgressEvent):
    queryAddress: QueryAddress
    errorMessage: str
