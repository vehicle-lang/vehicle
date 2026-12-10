import json
from dataclasses import dataclass
from itertools import product
from pathlib import Path
from typing import Any, List, Mapping, Optional

from vehicle_lang.verify import PropertyAddress

from .. import session
from .._ast._decode import decode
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
from ..error import VehicleInternalError
from ..typing import DeclarationName


@dataclass(frozen=True)
class TypeSummary:
    provenance: Provenance
    name: str
    typeText: str


@dataclass(frozen=True)
class NetworkSummary:
    provenance: Provenance
    name: str
    typeText: str
    networkType: NetworkType[DimsSummary]


@dataclass(frozen=True)
class DatasetSummary:
    provenance: Provenance
    name: str
    typeText: str
    datasetType: DatasetType


@dataclass(frozen=True)
class ParameterSummary:
    provenance: Provenance
    name: str
    typeText: str
    parameterType: ParameterType
    inferable: bool


@dataclass(frozen=True)
class PropertySummary:
    provenance: Provenance
    name: str
    typeText: str
    dimensions: Optional[List[int]]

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


@dataclass(frozen=True)
class SpecificationSummary:
    types: List[TypeSummary]
    networks: List[NetworkSummary]
    datasets: List[DatasetSummary]
    parameters: List[ParameterSummary]
    properties: List[PropertySummary]


def list_entities(
    specification: str | Path,
    networks: Mapping[DeclarationName, str | Path] = {},
    datasets: Mapping[DeclarationName, str | Path] = {},
    parameters: Mapping[DeclarationName, Any] = {},
) -> SpecificationSummary:
    """
    List all networks, datasets, parameters, and properties in the specification.

    Not all resources need to be provided. Those that are provided are used to
    determine anything that depends on them, e.g. the dimensions of a property
    of type `Vector Bool n`, where `n` is inferred from the size of a dataset.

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
    "list_entities",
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
