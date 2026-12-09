"""
Generic data types shared between the JSON outputs of the Haskell
implementation, decoded using `vehicle_lang._ast._decode`.

As with the other decoded types, the classes mirror the Haskell types: classes
are named after the Haskell constructors and their fields are in the same order
as, and named after, the constructor's fields. The relevant Haskell modules are
`Vehicle.Data.Code.BooleanExpr`, `Vehicle.Data.MaybeTrivial`,
`Vehicle.Data.Tensor`, `Vehicle.Data.AST.Name` and `Vehicle.Compile.Resource`.
"""

from abc import ABCMeta
from dataclasses import dataclass
from fractions import Fraction
from typing import Generic, Tuple, TypeVar

from typing_extensions import TypeAlias

_T = TypeVar("_T")

################################################################################
# Boolean structure


@dataclass(frozen=True)
class ConjunctAll(Generic[_T]):
    unConjunctAll: Tuple[_T, ...]


@dataclass(frozen=True)
class DisjunctAll(Generic[_T]):
    unDisjunctAll: Tuple[_T, ...]


@dataclass(frozen=True, init=False)
class BooleanExpr(Generic[_T], metaclass=ABCMeta):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class BooleanExpr")


@dataclass(frozen=True)
class Query(BooleanExpr[_T]):
    value: _T


@dataclass(frozen=True)
class Conjunct(BooleanExpr[_T]):
    conjuncts: ConjunctAll[BooleanExpr[_T]]


@dataclass(frozen=True)
class Disjunct(BooleanExpr[_T]):
    disjuncts: DisjunctAll[BooleanExpr[_T]]


def boolean_expr_children(expr: BooleanExpr[_T]) -> Tuple[BooleanExpr[_T], ...]:
    """The immediate children of a conjunction or disjunction."""
    if isinstance(expr, Conjunct):
        return expr.conjuncts.unConjunctAll
    if isinstance(expr, Disjunct):
        return expr.disjuncts.unDisjunctAll
    return ()


################################################################################
# Trivial values


@dataclass(frozen=True, init=False)
class MaybeTrivial(Generic[_T], metaclass=ABCMeta):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class MaybeTrivial")


@dataclass(frozen=True)
class Trivial(MaybeTrivial[_T]):
    """A value whose truth was decided during compilation."""

    value: bool


@dataclass(frozen=True)
class NonTrivial(MaybeTrivial[_T]):
    value: _T


################################################################################
# Tensors

TensorShape: TypeAlias = Tuple[int, ...]


@dataclass(frozen=True, init=False)
class RatTensor(metaclass=ABCMeta):
    """A tensor of rationals (`Tensor Rational`)."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class RatTensor")


@dataclass(frozen=True)
class DenseTensor(RatTensor):
    """A tensor whose elements are stored in row-major order."""

    shape: TensorShape
    values: Tuple[Fraction, ...]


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
# Tensor representations


@dataclass(frozen=True)
class Identifier:
    modulePath: str
    identifierName: str


@dataclass(frozen=True, init=False)
class TensorRepresentation(metaclass=ABCMeta):
    """The structure of a tensor, which may be a record of tensors."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class TensorRepresentation")

    @property
    def shape(self) -> TensorShape:
        raise NotImplementedError


@dataclass(frozen=True)
class PlainTensor(TensorRepresentation):
    # The element type carries no information, as it is always either `()` or
    # the single constructor `NetworkRatType`.
    elementType: Tuple[()]
    dimensions: TensorShape

    @property
    def shape(self) -> TensorShape:
        return self.dimensions


@dataclass(frozen=True)
class RecordTensor(TensorRepresentation):
    """
    A record, which is stored as a tensor whose first dimension is its fields.
    Every field has the same shape.
    """

    identifier: Identifier
    fields: Tuple[Tuple[str, TensorRepresentation], ...]

    @property
    def shape(self) -> TensorShape:
        return (len(self.fields), *self.fields[0][1].shape)


@dataclass(frozen=True, init=False)
class IOModality(metaclass=ABCMeta):
    """The representation of the input or output of a network."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class IOModality")


@dataclass(frozen=True)
class UniModal(IOModality):
    representation: TensorRepresentation


@dataclass(frozen=True)
class MultiModal(IOModality):
    # The record type by which the specification represents the inputs or
    # outputs, and the representation of each of its fields, in order.
    identifier: Identifier
    representations: Tuple[Tuple[str, TensorRepresentation], ...]


################################################################################
# Networks


@dataclass(frozen=True)
class NetworkType:
    networkInputType: IOModality
    networkOutputType: IOModality
