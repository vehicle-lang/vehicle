"""
Checks whether the properties in a verification cache have been verified, and
whether the resources (the specification, networks and datasets) that they
were verified with are unchanged since, and reads the results of verifying and
searching the properties in a cache.

Originally ported from the Haskell implementation.
"""

from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Optional, Union

from ..common._cache import (
    CacheBackend,
    PropertyStatus,
    VerificationCacheError,
    cache_index_path,
    is_search_cache,
    is_verification_cache,
    read_cache_index,
    read_property_result,
    read_search_index,
)
from ..common._integrity import check_resources_integrity
from ..common.compiler._haskell.verification import (
    PropertyAddress,
    ResourcesIntegrityInfo,
    multi_property_leaves,
)


def validate(cache: Union[str, Path]) -> bool:
    """
    Checks whether the properties in a verification cache, written by
    `vehicle verify` or `vehicle compile queries`, have all been verified, and
    whether that verification still holds. The results of `search` in the
    cache are not used, as search cannot show that a property is true.

    :param cache: The folder containing the verification cache.
    :returns: Whether every property in the cache has been verified. A property
        whose queries have not been run, e.g. because the cache has only been
        compiled, has not been verified.
    :raises VerificationCacheError: If the cache cannot be read.
    :raises ResourceIntegrityError: If the specification, networks or datasets
        have been moved or altered since the cache was compiled, in which case
        it is not known whether the properties still hold.
    """
    cache = Path(cache)
    index = read_cache_index(cache)
    check_resources_integrity(index.resourcesIntegrityInfo)
    # Every result is read, so that an unreadable one is always reported.
    statuses = [
        read_property_result(cache, address, CacheBackend.VERIFICATION)
        for _, tree in index.properties
        for address in multi_property_leaves(tree)
    ]
    return all(status is PropertyStatus.VERIFIED for status in statuses)


@dataclass(frozen=True)
class PropertyResults:
    """
    The results of verifying and searching an individual property, as recorded
    in a cache.

    Each is `None` if the cache has not been compiled for that backend, or the
    property has not been verified or searched since it was compiled.
    """

    verification: Optional[PropertyStatus]
    search: Optional[PropertyStatus]

    def inconsistent(self) -> bool:
        """
        Whether verification and search disagree about whether the property
        holds. As the networks that were searched are not recorded in the cache,
        this may be because they were not those that were verified.
        """
        decided = {PropertyStatus.VERIFIED, PropertyStatus.FALSIFIED}
        return (
            self.verification in decided
            and self.search in decided
            and self.verification != self.search
        )


def read_results(cache: Union[str, Path]) -> Dict[PropertyAddress, PropertyResults]:
    """
    Reads the results of verifying and searching the properties in a cache,
    written by `vehicle verify` and `search`.

    Unlike `validate`, this does not check whether the specification, networks
    and datasets have been altered since the cache was compiled.

    :param cache: The folder containing the cache.
    :returns: The results of each individual property in the cache, in the
        order in which the properties were compiled for verification, followed
        by any that were only compiled for search.
    :raises VerificationCacheError: If the cache cannot be read, contains the
        output of neither backend, or the two backends' outputs were compiled
        from different versions of the specification.
    """
    cache = Path(cache)
    indexes: Dict[CacheBackend, List[PropertyAddress]] = {}
    integrity: Dict[CacheBackend, ResourcesIntegrityInfo] = {}
    if is_verification_cache(cache):
        verification_index = read_cache_index(cache)
        integrity[CacheBackend.VERIFICATION] = verification_index.resourcesIntegrityInfo
        indexes[CacheBackend.VERIFICATION] = [
            address
            for _, tree in verification_index.properties
            for address in multi_property_leaves(tree)
        ]
    if is_search_cache(cache):
        search_index = read_search_index(cache)
        integrity[CacheBackend.SEARCH] = search_index.resourcesIntegrityInfo
        indexes[CacheBackend.SEARCH] = [
            address
            for _, tree in search_index.properties
            for address in multi_property_leaves(tree)
        ]
    if not indexes:
        raise VerificationCacheError(
            cache_index_path(cache, CacheBackend.VERIFICATION),
            "the folder does not contain the output of compiling for "
            "verification or for search",
        )
    _check_same_specification(cache, integrity)

    addresses = list(dict.fromkeys(a for found in indexes.values() for a in found))
    return {
        address: PropertyResults(
            *(
                read_property_result(cache, address, backend)
                if address in indexes.get(backend, [])
                else None
                for backend in (CacheBackend.VERIFICATION, CacheBackend.SEARCH)
            )
        )
        for address in addresses
    }


def _check_same_specification(
    cache: Path, integrity: Dict[CacheBackend, ResourcesIntegrityInfo]
) -> None:
    """
    Checks that the outputs of the backends in the cache were compiled from the
    same version of the specification, as otherwise their results are not
    results of the same properties.
    """
    hashes = {
        backend: info.specificationSummary.fileHash
        for backend, info in integrity.items()
    }
    if len(set(hashes.values())) > 1:
        raise VerificationCacheError(
            cache_index_path(cache, CacheBackend.SEARCH),
            "the cache was compiled for search and for verification from "
            "different versions of the specification, so their results cannot "
            "be combined. Compile the specification into the cache again for "
            "the backend whose output is out of date.",
        )
