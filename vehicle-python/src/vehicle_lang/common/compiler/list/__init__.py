import json
from pathlib import Path
from typing import Any, Mapping

from ..._cancellation import Cancellation
from .._haskell.data import Identifier
from .._haskell.decode import decode
from .._haskell.resource import (
    DatasetElementType,
    DatasetElementTypeBase,
    DatasetFilePerField,
    DatasetIndexType,
    DatasetListType,
    DatasetNatType,
    DatasetRealType,
    DatasetRecordType,
    DatasetTensorType,
    DatasetType,
    DatasetVectorType,
    DimsSummary,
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
    TensorOfRecords,
    TensorRepresentation,
    UniModal,
)
from .._haskell.summary import (
    DatasetSummary,
    Inferred,
    Invalid,
    LogicParameterSummary,
    LogicSummary,
    NetworkSummary,
    NotProvided,
    ParameterSummary,
    PropertySummary,
    Provided,
    ResourceStatus,
    SpecificationSummary,
    TypeSummary,
    UnknownResourceSummary,
)
from ..bindings import session
from ..error import VehicleInternalError
from ..typing import DeclarationName


def list_entities(
    specification: str | Path,
    *,
    networks: Mapping[DeclarationName, str | Path] | None = None,
    datasets: Mapping[DeclarationName, str | Path] | None = None,
    parameters: Mapping[DeclarationName, Any] | None = None,
    cancellation: Cancellation | None = None,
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
    :param cancellation: Cancels listing the entities, if given.
    :return: A summary of all entities in the specification.
    """
    args = ["list", "--specification", str(specification), "--json"]
    for name, path in (networks or {}).items():
        args.extend(["--network", f"{name}:{path}"])
    for name, path in (datasets or {}).items():
        args.extend(["--dataset", f"{name}:{path}"])
    for name, value in (parameters or {}).items():
        args.extend(["--parameter", f"{name}:{value}"])

    # Call Vehicle
    out = session.execute_command(args, cancellation)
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
    "TensorOfRecords",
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
    "DatasetFilePerField",
    "DatasetElementType",
    "DatasetElementTypeBase",
    "DatasetRealType",
    "DatasetNatType",
    "DatasetIndexType",
]
