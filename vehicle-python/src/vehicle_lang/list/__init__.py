import json
from abc import ABCMeta
from dataclasses import dataclass
from itertools import product
from pathlib import Path
from typing import Generic, List, Optional

from typing_extensions import TypeAlias
from typing_extensions import TypeVar as TypingTypeVar
from vehicle_lang.verify import PropertyAddress

from .. import session
from .._ast._decode import JsonValue, decode
from .._ast._nodes import Provenance
from ..error import VehicleInternalError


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


@dataclass(frozen=True)
class DatasetSummary:
    provenance: Provenance
    name: str
    typeText: str


@dataclass(frozen=True)
class ParameterSummary:
    provenance: Provenance
    name: str
    typeText: str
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


def list_entities(specification: str | Path) -> SpecificationSummary:
    """
    List all networks, datasets, parameters, and properties in the specification.

    :param specification: The path to the Vehicle specification file to list entities for.
    :return: A summary of all entities in the specification.
    """
    args = ["list", "--specification", str(specification), "--json"]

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
]
