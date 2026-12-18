"""
Generic data types shared between the different outputs.

As with the other decoded types, the classes mirror the Haskell types: classes
are named after the Haskell constructors and their fields are in the same order
as, and named after, the constructor's fields. The relevant Haskell modules are
`Vehicle.Data.Code.BooleanExpr`, `Vehicle.Data.MaybeTrivial`,
`Vehicle.Data.Tensor` and `Vehicle.Data.AST.Name`.
"""

from abc import ABCMeta
from dataclasses import dataclass
from fractions import Fraction
from typing import Generic, Tuple, TypeVar

from typing_extensions import TypeAlias

from .decode import haskell

_T = TypeVar("_T")

################################################################################
# Boolean structure


@haskell
@dataclass(frozen=True)
class ConjunctAll(Generic[_T]):
    unConjunctAll: Tuple[_T, ...]


@haskell
@dataclass(frozen=True)
class DisjunctAll(Generic[_T]):
    unDisjunctAll: Tuple[_T, ...]


@haskell
@dataclass(frozen=True, init=False)
class BooleanExpr(Generic[_T], metaclass=ABCMeta):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class BooleanExpr")


@haskell
@dataclass(frozen=True)
class Query(BooleanExpr[_T]):
    value: _T


@haskell
@dataclass(frozen=True)
class Conjunct(BooleanExpr[_T]):
    conjuncts: ConjunctAll[BooleanExpr[_T]]


@haskell
@dataclass(frozen=True)
class Disjunct(BooleanExpr[_T]):
    disjuncts: DisjunctAll[BooleanExpr[_T]]


@haskell
@dataclass(frozen=True)
class QuerySet(Generic[_T]):
    """
    A query set, which arises from a single top-level quantifier. A `forall` is
    compiled to the negation of an `exists`, i.e. to a query set that looks for
    a counterexample, so the result of the query set is negated.
    """

    negated: bool
    querySet: _T


def boolean_expr_children(expr: BooleanExpr[_T]) -> Tuple[BooleanExpr[_T], ...]:
    """The immediate children of a conjunction or disjunction."""
    if isinstance(expr, Conjunct):
        return expr.conjuncts.unConjunctAll
    if isinstance(expr, Disjunct):
        return expr.disjuncts.unDisjunctAll
    return ()


################################################################################
# Trivial values


@haskell
@dataclass(frozen=True, init=False)
class MaybeTrivial(Generic[_T], metaclass=ABCMeta):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class MaybeTrivial")


@haskell
@dataclass(frozen=True)
class Trivial(MaybeTrivial[_T]):
    """A value whose truth was decided during compilation."""

    value: bool


@haskell
@dataclass(frozen=True)
class NonTrivial(MaybeTrivial[_T]):
    value: _T


################################################################################
# Tensors

TensorShape: TypeAlias = Tuple[int, ...]


@haskell
@dataclass(frozen=True, init=False)
class RatTensor(metaclass=ABCMeta):
    """A tensor of rationals (`Tensor Rational`)."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class RatTensor")


@haskell
@dataclass(frozen=True)
class DenseTensor(RatTensor):
    """A tensor whose elements are stored in row-major order."""

    shape: TensorShape
    values: Tuple[Fraction, ...]


@haskell
@dataclass(frozen=True)
class ConstantTensor(RatTensor):
    """A tensor every element of which is the same."""

    shape: TensorShape
    value: Fraction


def tensor_values(tensor: RatTensor) -> Tuple[Fraction, ...]:
    """The elements of a tensor in row-major order."""
    if isinstance(tensor, DenseTensor):
        return tensor.values
    assert isinstance(tensor, ConstantTensor)
    size = 1
    for dimension in tensor.shape:
        size *= dimension
    return (tensor.value,) * size


################################################################################
# Identifiers


@haskell
@dataclass(frozen=True)
class Identifier:
    modulePath: str
    identifierName: str
