"""
Checks that the resources (the specification, networks and datasets) used to
compile a verification cache have not been moved or altered since, mirroring
`checkIntegrityOfResources` in `Vehicle.Resource` in the Haskell
implementation. Resources are identified by the SHA-256 hash of their contents.
"""

import hashlib
from dataclasses import dataclass
from enum import Enum
from pathlib import Path
from typing import List, Optional, Tuple

from ...compiler._haskell.verification import (
    ResourceIntegrityInfo,
    ResourcesIntegrityInfo,
)
from ..error import VehicleError

_CHUNK_SIZE = 1 << 20


def hash_file(path: str | Path) -> str:
    """
    The SHA-256 hash of the contents of a file, as a lowercase hexadecimal
    string, as stored in a verification cache.

    :raises OSError: if the file cannot be read.
    """
    digest = hashlib.sha256()
    with open(path, "rb") as file:
        while chunk := file.read(_CHUNK_SIZE):
            digest.update(chunk)
    return digest.hexdigest()


class ResourceStatus(Enum):
    UNCHANGED = "unchanged"
    ALTERED = "altered"
    MISSING = "missing"


def check_resource_integrity(resource: ResourceIntegrityInfo) -> ResourceStatus:
    """Checks whether a single resource has been moved or altered."""
    try:
        current_hash = hash_file(resource.filePath)
    except OSError:
        return ResourceStatus.MISSING
    if current_hash != resource.fileHash:
        return ResourceStatus.ALTERED
    return ResourceStatus.UNCHANGED


@dataclass(eq=False)
class ResourceIntegrityError(VehicleError):
    """
    Raised when the resources used to compile a verification cache have been
    moved or altered since.
    """

    resources: Tuple[ResourceIntegrityInfo, ...]

    @staticmethod
    def _describe(resources: Tuple[ResourceIntegrityInfo, ...]) -> str:
        return "\n".join(f"  {r.name} ({r.filePath})" for r in resources)


@dataclass(eq=False)
class MissingResourcesError(ResourceIntegrityError):
    def __str__(self) -> str:
        locations = "location" if len(self.resources) == 1 else "locations"
        return (
            "The following resources cannot be found:\n\n"
            f"{self._describe(self.resources)}\n\n"
            "To fix this problem, either move the missing files back to the "
            f"{locations} above or use Vehicle to re-compile the specification "
            f"with the new {locations}."
        )


@dataclass(eq=False)
class AlteredResourcesError(ResourceIntegrityError):
    def __str__(self) -> str:
        return (
            "The following resources have been altered since verification was "
            "last run:\n\n"
            f"{self._describe(self.resources)}\n\n"
            "To fix this problem, use Vehicle to re-verify the specification."
        )


def check_resources_integrity(
    resources: ResourcesIntegrityInfo,
) -> Optional[ResourceIntegrityError]:
    """
    Checks whether any of the resources used to compile a verification cache
    have been moved or altered. If some are missing, only those are reported.

    :returns: an error describing the problem, or `None` if there is none.
    """
    missing: List[ResourceIntegrityInfo] = []
    altered: List[ResourceIntegrityInfo] = []
    for resource in (
        resources.specificationSummary,
        *resources.networkSummaries,
        *resources.datasetSummaries,
    ):
        status = check_resource_integrity(resource)
        if status is ResourceStatus.MISSING:
            missing.append(resource)
        elif status is ResourceStatus.ALTERED:
            altered.append(resource)
    if missing:
        return MissingResourcesError(tuple(missing))
    if altered:
        return AlteredResourcesError(tuple(altered))
    return None
