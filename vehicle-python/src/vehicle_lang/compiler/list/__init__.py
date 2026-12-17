import json
from abc import ABCMeta
from dataclasses import dataclass
from itertools import product
from pathlib import Path
from typing import Any, List, Mapping, Optional, Tuple

from typing_extensions import override
from vehicle_lang.common.verify import PropertyAddress

from ...common.error import VehicleInternalError, VehicleUserError
from ...common.typing import DeclarationName
from .._ast._decode import decode, haskell
from .._ast._nodes import Provenance
from .._ast.common import (
    DatasetElementType,
    DatasetElementTypeBase,
    DatasetIndexType,
    DatasetListType,
    DatasetNatType,
    DatasetRealType,
    DatasetRecordType,
    DatasetTensorType,
    DatasetType,
    DatasetVectorType,
    DimsSummary,
    Identifier,
    IOModality,
    KnownDims,
    KnownSize,
    MultiModal,
    NetworkType,
    OpaqueDims,
    OpaqueSize,
    ParameterBoolType,
    ParameterIndexType,
    ParameterNatType,
    ParameterRealType,
    ParameterType,
    PlainTensor,
    RecordTensor,
    SizeSummary,
    TensorRepresentation,
    UniModal,
)
from ..bindings import session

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


@haskell
@dataclass(frozen=True)
class NetworkSummary:
    provenance: Provenance
    name: str
    typeText: str
    networkType: NetworkType[DimsSummary]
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


def list_entities(
    specification: str | Path,
    networks: Mapping[DeclarationName, str | Path] = {},
    datasets: Mapping[DeclarationName, str | Path] = {},
    parameters: Mapping[DeclarationName, Any] = {},
) -> SpecificationSummary:
    """
    List all networks, datasets, parameters, properties, and differentiable
    logics in the specification.

    Not all resources need to be provided. Those that are provided are used to
    determine anything that depends on them, e.g. the dimensions of a property
    of type `Vector Bool n`, where `n` is inferred from the size of a dataset.

    Providing an invalid value for a resource does not raise an error. Instead,
    the problems with it are reported in the `status` of that resource, and it
    is otherwise treated as if its value were not provided. Any provided
    resources that do not correspond to a declaration in the specification are
    reported in `unknownResources`.

    :param specification: The path to the Vehicle specification file to list entities for.
    :param networks: A map from the network names in the specification to files containing the networks.
    :param datasets: A map from the dataset names in the specification to files containing the datasets.
    :param parameters: A map from the parameter names in the specification to their values.
    :return: A summary of all entities in the specification.
    """
    args = ["list", "--specification", str(specification), "--json"]
    for name, path in networks.items():
        args.extend(["--network", f"{name}:{path}"])
    for name, path in datasets.items():
        args.extend(["--dataset", f"{name}:{path}"])
    for name, value in parameters.items():
        args.extend(["--parameter", f"{name}:{value}"])

    # Call Vehicle
    out = session.execute_command(args)
    if out is None:
        raise VehicleInternalError("Vehicle did not return any output")

    try:
        return decode(SpecificationSummary, json.loads(out))
    except Exception as exc:
        raise VehicleInternalError(str(exc)) from exc


__all__ = [
    "SpecificationSummary",
    "TypeSummary",
    "NetworkSummary",
    "DatasetSummary",
    "ParameterSummary",
    "PropertySummary",
    "LogicSummary",
    "LogicParameterSummary",
    "UnknownResourceSummary",
    "list_entities",
    # Resource statuses
    "ResourceStatus",
    "NotProvided",
    "Provided",
    "Inferred",
    "Invalid",
    # Sizes
    "SizeSummary",
    "KnownSize",
    "OpaqueSize",
    "DimsSummary",
    "KnownDims",
    "OpaqueDims",
    # Networks
    "Identifier",
    "NetworkType",
    "IOModality",
    "UniModal",
    "MultiModal",
    "TensorRepresentation",
    "PlainTensor",
    "RecordTensor",
    # Parameters
    "ParameterType",
    "ParameterBoolType",
    "ParameterRealType",
    "ParameterNatType",
    "ParameterIndexType",
    # Datasets
    "DatasetType",
    "DatasetVectorType",
    "DatasetListType",
    "DatasetTensorType",
    "DatasetRecordType",
    "DatasetElementType",
    "DatasetElementTypeBase",
    "DatasetRealType",
    "DatasetNatType",
    "DatasetIndexType",
]
