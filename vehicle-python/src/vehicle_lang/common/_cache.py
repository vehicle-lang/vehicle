"""
The locations and reading of the files in the verification cache that
`vehicle compile queries` writes. The types of their contents are defined in
`vehicle_lang.common.compiler._haskell.verification`.

The file names must be kept in sync with `Vehicle.Verify.Core` and
`Vehicle.Verify.Specification.IO` in the Haskell implementation.
"""

import json
from dataclasses import dataclass
from pathlib import Path
from typing import Type, TypeVar

from .compiler._haskell.decode import DecodeError, JsonValue, decode
from .compiler._haskell.program import Program
from .compiler._haskell.verification import (
    PropertyAddress,
    PropertyPlan,
    PropertyVerificationPlan,
    QueryAddress,
    SpecificationCacheIndex,
)
from .compiler.error import VehicleError

_T = TypeVar("_T")

CACHE_INDEX_FILE_NAME = ".vcl-cache-index"
WITNESS_PREDICATES_FILE_NAME = ".vcl-witness-predicates"
PROPERTY_PLAN_FILE_EXTENSION = ".vcl-plan"
PROPERTY_RESULT_FILE_EXTENSION = ".vcl-result"


################################################################################
# Errors


@dataclass(eq=False)
class VerificationCacheError(VehicleError):
    """
    Raised when a file in the verification cache cannot be read or decoded.
    """

    file: Path
    reason: str

    def __str__(self) -> str:
        return (
            f"Unable to read the verification cache file '{self.file}': {self.reason}"
        )


################################################################################
# File locations


def cache_index_path(cache: Path) -> Path:
    """The location of the index of a verification cache."""
    return cache / CACHE_INDEX_FILE_NAME


def witness_predicates_path(cache: Path) -> Path:
    """
    The location of the program containing the functions that check the
    results of the verifier for each query set.
    """
    return cache / WITNESS_PREDICATES_FILE_NAME


def property_folder(cache: Path, address: PropertyAddress) -> Path:
    """The folder that holds the files of a property."""
    name = "-".join(
        [address.propertyName, *(str(i) for i in reversed(address.propertyIndices))]
    )
    return cache / name


def property_plan_path(cache: Path, address: PropertyAddress) -> Path:
    """The location of the verification plan for a property."""
    return property_folder(cache, address) / ("plan" + PROPERTY_PLAN_FILE_EXTENSION)


def property_result_path(cache: Path, address: PropertyAddress) -> Path:
    """The location of the verification result for a property."""
    return property_folder(cache, address) / ("result" + PROPERTY_RESULT_FILE_EXTENSION)


def query_path(cache: Path, address: QueryAddress) -> Path:
    """The location of the file containing a query."""
    return property_folder(cache, address.property) / f"query{address.queryID}.txt"


################################################################################
# Reading files


def _read_json_file(file: Path, cls: Type[_T]) -> _T:
    try:
        text = file.read_text(encoding="utf-8")
    except OSError as e:
        raise VerificationCacheError(file, e.strerror or str(e)) from e
    try:
        value: JsonValue = json.loads(text)
    except json.JSONDecodeError as e:
        raise VerificationCacheError(file, f"invalid JSON: {e}") from e
    try:
        return decode(cls, value)
    except DecodeError as e:
        raise VerificationCacheError(file, str(e)) from e


def is_verification_cache(folder: Path) -> bool:
    """Whether the folder contains a verification cache."""
    return cache_index_path(folder).is_file()


def read_cache_index(cache: Path) -> SpecificationCacheIndex:
    """
    Reads the index of the verification cache in the given folder.

    :raises VerificationCacheError: if it cannot be read or decoded.
    """
    return _read_json_file(cache_index_path(cache), SpecificationCacheIndex)


def read_witness_predicates(cache: Path) -> Program:
    """
    Reads the witness predicates from the verification cache in the given folder.

    :raises VerificationCacheError: if it cannot be read or decoded.
    """
    return _read_json_file(witness_predicates_path(cache), Program)


def read_property_plan(cache: Path, address: PropertyAddress) -> PropertyPlan:
    """
    Reads the verification plan for a property from the verification cache in
    the given folder.

    :raises VerificationCacheError: if it cannot be read or decoded.
    """
    return read_property_plan_file(property_plan_path(cache, address))


def read_property_plan_file(file: Path) -> PropertyPlan:
    """
    Reads a verification plan from a file.

    :raises VerificationCacheError: if it cannot be read or decoded.
    """
    return _read_json_file(file, PropertyVerificationPlan).propertyPlan
