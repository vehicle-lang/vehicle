"""
The types of networks, datasets and parameters.

As with the other decoded types, the classes mirror the Haskell types: classes
are named after the Haskell constructors and their fields are in the same order
as, and named after, the constructor's fields. The relevant Haskell modules are
`Vehicle.Compile.Resource` and `Vehicle.Data.Tensor.Representation`.
"""

from abc import ABCMeta
from dataclasses import dataclass
from typing import Generic, Tuple, TypeVar, cast

from typing_extensions import override

from .data import Identifier, TensorShape
from .decode import haskell

_Dims = TypeVar("_Dims")

################################################################################
# Tensor representations


@haskell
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


@haskell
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


@haskell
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


@haskell
@dataclass(frozen=True)
class TensorOfRecords(TensorRepresentation[_Dims]):
    """
    A tensor whose elements are tensor records, which is stored as a tensor
    with the dimensions of the records innermost. The dimensions are never
    empty.
    """

    dimensions: _Dims
    element: TensorRepresentation[_Dims]

    @property
    @override
    def shape(self) -> TensorShape:
        dimensions: object = self.dimensions
        if isinstance(dimensions, DimsSummary):
            outer = dimensions.shape
        else:
            outer = cast(TensorShape, dimensions)
        return (*outer, *self.element.shape)


@haskell
@dataclass(frozen=True, init=False)
class IOModality(Generic[_Dims], metaclass=ABCMeta):
    """The representation of the input or output of a network."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class IOModality")


@haskell
@dataclass(frozen=True)
class UniModal(IOModality[_Dims]):
    representation: TensorRepresentation[_Dims]


@haskell
@dataclass(frozen=True)
class MultiModal(IOModality[_Dims]):
    # The record type by which the specification represents the inputs or
    # outputs, and the representation of each of its fields, in order.
    identifier: Identifier
    representations: Tuple[Tuple[str, TensorRepresentation[_Dims]], ...]


################################################################################
# Sizes


@haskell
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


@haskell
@dataclass(frozen=True)
class KnownSize(SizeSummary):
    size: int

    @property
    @override
    def value(self) -> int:
        return self.size


@haskell
@dataclass(frozen=True)
class OpaqueSize(SizeSummary):
    """
    The size is some other expression, given in its printed form, along with
    the names of the parameters whose values it depends on. For example, the
    size `n` for an unknown parameter `n` is `OpaqueSize("n", ("n",))`.
    """

    text: str
    parameters: Tuple[str, ...]


@haskell
@dataclass(frozen=True, init=False)
class DimsSummary(metaclass=ABCMeta):
    """The dimensions of a tensor in the type of a resource."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class DimsSummary")

    @property
    def shape(self) -> TensorShape:
        """The shape, raising a `ValueError` if it is not known."""
        raise ValueError(f"the dimensions {self} are not known")


@haskell
@dataclass(frozen=True)
class KnownDims(DimsSummary):
    """The number of dimensions is known, but not necessarily their sizes."""

    sizes: Tuple[SizeSummary, ...]

    @property
    @override
    def shape(self) -> TensorShape:
        return tuple(size.value for size in self.sizes)


@haskell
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


@haskell
@dataclass(frozen=True)
class NetworkType(Generic[_Dims]):
    networkInputType: IOModality[_Dims]
    networkOutputType: IOModality[_Dims]


################################################################################
# Parameters


@haskell
@dataclass(frozen=True, init=False)
class ParameterType(metaclass=ABCMeta):
    """The type of a parameter."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class ParameterType")


@haskell
@dataclass(frozen=True)
class ParameterBoolType(ParameterType):
    pass


@haskell
@dataclass(frozen=True)
class ParameterRealType(ParameterType):
    pass


@haskell
@dataclass(frozen=True)
class ParameterNatType(ParameterType):
    pass


@haskell
@dataclass(frozen=True)
class ParameterIndexType(ParameterType):
    size: SizeSummary


################################################################################
# Datasets


@haskell
@dataclass(frozen=True, init=False)
class DatasetElementTypeBase(metaclass=ABCMeta):
    """
    The type of the elements of a dataset. This corresponds to the Haskell type
    `DatasetElementType`, whose name is taken by the constructor of the same
    name of `DatasetType`.
    """

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class DatasetElementTypeBase")


@haskell
@dataclass(frozen=True)
class DatasetRealType(DatasetElementTypeBase):
    pass


@haskell
@dataclass(frozen=True)
class DatasetNatType(DatasetElementTypeBase):
    pass


@haskell
@dataclass(frozen=True)
class DatasetIndexType(DatasetElementTypeBase):
    size: SizeSummary


@haskell
@dataclass(frozen=True, init=False)
class DatasetType(metaclass=ABCMeta):
    """The type of a dataset."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class DatasetType")


@haskell
@dataclass(frozen=True)
class DatasetVectorType(DatasetType):
    elementType: DatasetType
    size: SizeSummary


@haskell
@dataclass(frozen=True)
class DatasetListType(DatasetType):
    elementType: DatasetType


@haskell
@dataclass(frozen=True)
class DatasetTensorType(DatasetType):
    elementType: DatasetElementTypeBase
    dimensions: DimsSummary


@haskell
@dataclass(frozen=True)
class DatasetRecordType(DatasetType):
    identifier: Identifier
    fields: Tuple[Tuple[str, DatasetType], ...]


@haskell
@dataclass(frozen=True)
class DatasetElementType(DatasetType):
    elementType: DatasetElementTypeBase


@haskell
@dataclass(frozen=True)
class DatasetFilePerField(DatasetType):
    """
    The type of a record that is not a tensor record. As the fields may have
    different types, the values of each are provided in a separate file, under
    the name of the dataset followed by that of the field, e.g.
    `trainingData.image`.

    This, `DatasetVectorType` and `DatasetListType` correspond to the
    constructors of the Haskell type `DatasetLayout`. The other subclasses of
    `DatasetType` are the types of the values in a single file.
    """

    identifier: Identifier
    fields: Tuple[Tuple[str, DatasetType], ...]
