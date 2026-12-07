"""
Addresses of the properties and queries in a compiled specification, and the
locations of the files in a verification cache that belong to them.

The file names must be kept in sync with `Vehicle.Verify.Core` and
`Vehicle.Verify.Specification.IO` in the Haskell implementation.
"""

from dataclasses import dataclass
from pathlib import Path
from typing import Tuple

CACHE_INDEX_FILE_NAME = ".vcl-cache-index"
PROPERTY_PLAN_FILE_EXTENSION = ".vcl-plan"
PROPERTY_RESULT_FILE_EXTENSION = ".vcl-result"


@dataclass(frozen=True)
class PropertyAddress:
    """
    The address of a single boolean property in a specification.

    Properties declared over tensors (e.g. via `foreach`) give rise to many
    individual properties, which are distinguished by their indices. As in the
    Haskell implementation, the indices are stored innermost first.
    """

    propertyName: str
    propertyIndices: Tuple[int, ...]

    def __str__(self) -> str:
        return "!".join(
            [self.propertyName, *(str(i) for i in reversed(self.propertyIndices))]
        )


@dataclass(frozen=True)
class QueryAddress:
    """
    The address of a single query used to verify a property. Queries are
    numbered from 1 in the order in which they occur in the property.
    """

    queryID: int
    property: PropertyAddress

    def __str__(self) -> str:
        return f"{self.property} [{self.queryID}]"


def cache_index_path(cache: Path) -> Path:
    """The location of the index of a verification cache."""
    return cache / CACHE_INDEX_FILE_NAME


def _property_file_prefix(address: PropertyAddress) -> str:
    return "-".join(
        [address.propertyName, *(str(i) for i in reversed(address.propertyIndices))]
    )


def property_plan_path(cache: Path, address: PropertyAddress) -> Path:
    """The location of the verification plan for a property."""
    return cache / (_property_file_prefix(address) + PROPERTY_PLAN_FILE_EXTENSION)


def property_result_path(cache: Path, address: PropertyAddress) -> Path:
    """The location of the verification result for a property."""
    return cache / (_property_file_prefix(address) + PROPERTY_RESULT_FILE_EXTENSION)


def query_path(cache: Path, address: QueryAddress) -> Path:
    """The location of the file containing a query."""
    prefix = _property_file_prefix(address.property)
    return cache / f"{prefix}-query{address.queryID}.txt"


def witness_folder_path(cache: Path, address: PropertyAddress) -> Path:
    """The location of the folder containing the witness for a property."""
    return cache / f"{address}-assignments"
