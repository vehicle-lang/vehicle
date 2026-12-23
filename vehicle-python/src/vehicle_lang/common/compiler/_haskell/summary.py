"""
The output of `vehicle list`, i.e. the types in the Haskell module `Vehicle.List`.
"""

from abc import ABCMeta
from dataclasses import dataclass
from itertools import product
from typing import List, Optional, Tuple

from typing_extensions import override

from ..error import VehicleInternalError
from .decode import haskell
from .error import VehicleUserError
from .provenance import Provenance
from .resource import (
    DatasetType,
    DimsSummary,
    NetworkType,
    ParameterType,
    TensorRepresentation,
)
from .verification import PropertyAddress

################################################################################
# Resource statuses


@haskell
@dataclass(frozen=True, init=False)
class ResourceStatus(metaclass=ABCMeta):
    """The status of the value of a network, dataset or parameter."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class ResourceStatus")

    @property
    def errors(self) -> Tuple[VehicleUserError, ...]:
        """The problems with the value provided for the resource, if any."""
        return ()


@haskell
@dataclass(frozen=True)
class NotProvided(ResourceStatus):
    """
    No value was provided for the resource (or, for an inferable parameter, its
    value could not be inferred).
    """


@haskell
@dataclass(frozen=True)
class Provided(ResourceStatus):
    """
    The value provided for the resource is valid. Note that the contents of
    network files are not currently checked against their types.
    """


@haskell
@dataclass(frozen=True)
class Inferred(ResourceStatus):
    """
    The value of the inferable parameter was inferred from the values of other
    resources.
    """

    value: int


@haskell
@dataclass(frozen=True)
class Invalid(ResourceStatus):
    """The value provided for the resource is invalid."""

    problems: Tuple[VehicleUserError, ...]

    @property
    @override
    def errors(self) -> Tuple[VehicleUserError, ...]:
        return self.problems


################################################################################
# Summaries


@haskell
@dataclass(frozen=True)
class TypeSummary:
    provenance: Provenance
    name: str
    typeText: str
    # The representation of the type as a tensor, if it is tensor-like (i.e. a
    # tensor, a `@tensor` record or a tensor of them).
    tensorRepresentation: Optional[TensorRepresentation[DimsSummary]]


@haskell
@dataclass(frozen=True)
class NetworkSummary:
    provenance: Provenance
    name: str
    typeText: str
    networkType: NetworkType[DimsSummary]
    batchDimensions: int
    status: ResourceStatus


@haskell
@dataclass(frozen=True)
class DatasetSummary:
    provenance: Provenance
    name: str
    typeText: str
    datasetType: DatasetType
    status: ResourceStatus


@haskell
@dataclass(frozen=True)
class ParameterSummary:
    provenance: Provenance
    name: str
    typeText: str
    parameterType: ParameterType
    inferable: bool
    status: ResourceStatus


@haskell
@dataclass(frozen=True)
class PropertySummary:
    provenance: Provenance
    name: str
    typeText: str
    dimensions: Optional[List[int]]
    # The resources the property depends on, in the order they are declared.
    dependencies: List[str]

    def addresses(self) -> List[PropertyAddress]:
        """
        Enumerate scalar addresses in a property with known dimensions, in
        row-major order. As in `PropertyAddress`, the indices of each address
        are stored innermost first.
        """
        if self.dimensions is None:
            raise VehicleInternalError(
                f"Cannot enumerate property {self.name!r}: dimensions are unknown"
            )
        return [
            PropertyAddress(self.name, tuple(reversed(indices)))
            for indices in product(*(range(dimension) for dimension in self.dimensions))
        ]


@haskell
@dataclass(frozen=True)
class LogicParameterSummary:
    """A parameter that a differentiable logic depends on."""

    name: str
    typeText: str
    parameterType: ParameterType
    # Whether the parameter is declared in the standard library, rather than in
    # the specification. Only the parameters declared in the specification are
    # also listed in `SpecificationSummary.parameters`.
    builtin: bool


@haskell
@dataclass(frozen=True)
class LogicSummary:
    """A differentiable logic that can be used to compile the specification to a loss function."""

    # The name used to refer to the logic when compiling.
    name: str
    # Whether the logic is built in to Vehicle, rather than defined in the specification.
    builtin: bool
    # The location of the logic's declaration, if it is defined in the specification.
    provenance: Optional[Provenance]
    # The parameters the logic depends on, in the order they are declared.
    parameters: List[LogicParameterSummary]


@haskell
@dataclass(frozen=True)
class UnknownResourceSummary:
    """A provided resource that does not correspond to any declaration."""

    # One of "Network", "Dataset" or "Parameter".
    resourceType: str
    name: str


@haskell
@dataclass(frozen=True)
class SpecificationSummary:
    types: List[TypeSummary]
    networks: List[NetworkSummary]
    datasets: List[DatasetSummary]
    parameters: List[ParameterSummary]
    properties: List[PropertySummary]
    logics: List[LogicSummary]
    unknownResources: List[UnknownResourceSummary]
