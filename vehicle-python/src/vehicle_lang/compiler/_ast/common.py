"""
Generic data types shared between the JSON outputs of the Haskell
implementation, decoded using `vehicle_lang.compiler._ast._decode`.

As with the other decoded types, the classes mirror the Haskell types: classes
are named after the Haskell constructors and their fields are in the same order
as, and named after, the constructor's fields. The relevant Haskell modules are
`Vehicle.Data.Code.BooleanExpr`, `Vehicle.Data.MaybeTrivial`,
`Vehicle.Data.Tensor`, `Vehicle.Data.AST.Name` and `Vehicle.Compile.Resource`.
"""

from abc import ABCMeta
from dataclasses import dataclass
from fractions import Fraction
from typing import Generic, Tuple, TypeVar, cast

from typing_extensions import TypeAlias, override

_T = TypeVar("_T")
_Dims = TypeVar("_Dims")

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
class TensorRepresentation(Generic[_Dims], metaclass=ABCMeta):
    """
    The structure of a tensor, which may be a record of tensors. The type
    parameter is the type of the shapes of the tensors, which is `TensorShape`
    once they are all known, and `DimsSummary` in the output of `vehicle list`.
    """

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class TensorRepresentation")

    @property
    def shape(self) -> TensorShape:
        """The shape, raising a `ValueError` if it is not known."""
        raise NotImplementedError


@dataclass(frozen=True)
class PlainTensor(TensorRepresentation[_Dims]):
    # The element type carries no information, as it is always either `()` or
    # the single constructor `NetworkRatType`.
    elementType: Tuple[()]
    dimensions: _Dims

    @property
    @override
    def shape(self) -> TensorShape:
        dimensions: object = self.dimensions
        if isinstance(dimensions, DimsSummary):
            return dimensions.shape
        return cast(TensorShape, dimensions)


@dataclass(frozen=True)
class RecordTensor(TensorRepresentation[_Dims]):
    """
    A record, which is stored as a tensor whose first dimension is its fields.
    Every field has the same shape.
    """

    identifier: Identifier
    fields: Tuple[Tuple[str, TensorRepresentation[_Dims]], ...]

    @property
    @override
    def shape(self) -> TensorShape:
        return (len(self.fields), *self.fields[0][1].shape)


@dataclass(frozen=True, init=False)
class IOModality(Generic[_Dims], metaclass=ABCMeta):
    """The representation of the input or output of a network."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class IOModality")


@dataclass(frozen=True)
class UniModal(IOModality[_Dims]):
    representation: TensorRepresentation[_Dims]


@dataclass(frozen=True)
class MultiModal(IOModality[_Dims]):
    # The record type by which the specification represents the inputs or
    # outputs, and the representation of each of its fields, in order.
    identifier: Identifier
    representations: Tuple[Tuple[str, TensorRepresentation[_Dims]], ...]


################################################################################
# Sizes


@dataclass(frozen=True, init=False)
class SizeSummary(metaclass=ABCMeta):
    """
    The size of a dimension in the type of a resource, which may not be known,
    e.g. because it depends on the value of a parameter that was not provided.
    """

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class SizeSummary")

    @property
    def value(self) -> int:
        """The size, raising a `ValueError` if it is not known."""
        raise ValueError(f"the size {self} is not known")


@dataclass(frozen=True)
class KnownSize(SizeSummary):
    size: int

    @property
    @override
    def value(self) -> int:
        return self.size


@dataclass(frozen=True)
class OpaqueSize(SizeSummary):
    """
    The size is some other expression, given in its printed form, along with
    the names of the parameters whose values it depends on. For example, the
    size `n` for an unknown parameter `n` is `OpaqueSize("n", ("n",))`.
    """

    text: str
    parameters: Tuple[str, ...]


@dataclass(frozen=True, init=False)
class DimsSummary(metaclass=ABCMeta):
    """The dimensions of a tensor in the type of a resource."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class DimsSummary")

    @property
    def shape(self) -> TensorShape:
        """The shape, raising a `ValueError` if it is not known."""
        raise ValueError(f"the dimensions {self} are not known")


@dataclass(frozen=True)
class KnownDims(DimsSummary):
    """The number of dimensions is known, but not necessarily their sizes."""

    sizes: Tuple[SizeSummary, ...]

    @property
    @override
    def shape(self) -> TensorShape:
        return tuple(size.value for size in self.sizes)


@dataclass(frozen=True)
class OpaqueDims(DimsSummary):
    """
    The dimensions are some other expression, given in its printed form, along
    with the names of the parameters whose values it depends on.
    """

    text: str
    parameters: Tuple[str, ...]


################################################################################
# Networks


@dataclass(frozen=True)
class NetworkType(Generic[_Dims]):
    networkInputType: IOModality[_Dims]
    networkOutputType: IOModality[_Dims]


################################################################################
# Parameters


@dataclass(frozen=True, init=False)
class ParameterType(metaclass=ABCMeta):
    """The type of a parameter."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class ParameterType")


@dataclass(frozen=True)
class ParameterBoolType(ParameterType):
    pass


@dataclass(frozen=True)
class ParameterRealType(ParameterType):
    pass


@dataclass(frozen=True)
class ParameterNatType(ParameterType):
    pass


@dataclass(frozen=True)
class ParameterIndexType(ParameterType):
    size: SizeSummary


################################################################################
# Datasets


@dataclass(frozen=True, init=False)
class DatasetElementTypeBase(metaclass=ABCMeta):
    """
    The type of the elements of a dataset. This corresponds to the Haskell type
    `DatasetElementType`, whose name is taken by the constructor of the same
    name of `DatasetType`.
    """

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class DatasetElementTypeBase")


@dataclass(frozen=True)
class DatasetRealType(DatasetElementTypeBase):
    pass


@dataclass(frozen=True)
class DatasetNatType(DatasetElementTypeBase):
    pass


@dataclass(frozen=True)
class DatasetIndexType(DatasetElementTypeBase):
    size: SizeSummary


@dataclass(frozen=True, init=False)
class DatasetType(metaclass=ABCMeta):
    """The type of a dataset."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class DatasetType")


@dataclass(frozen=True)
class DatasetVectorType(DatasetType):
    elementType: DatasetType
    size: SizeSummary


@dataclass(frozen=True)
class DatasetListType(DatasetType):
    elementType: DatasetType


@dataclass(frozen=True)
class DatasetTensorType(DatasetType):
    elementType: DatasetElementTypeBase
    dimensions: DimsSummary


@dataclass(frozen=True)
class DatasetRecordType(DatasetType):
    identifier: Identifier
    fields: Tuple[Tuple[str, DatasetType], ...]


@dataclass(frozen=True)
class DatasetElementType(DatasetType):
    elementType: DatasetElementTypeBase
