"""
Validating the verification caches of specifications, i.e. checking whether
their properties have been verified, and whether the resources (the
specification, networks and datasets) that they were verified with are
unchanged since.

`validate` was originally ported from the Haskell implementation.
"""

from ..common._cache import PropertyStatus as PropertyStatus
from ..common._cache import VerificationCache
from ..common._cache import VerificationCacheError as VerificationCacheError
from ..common._integrity import AlteredResourcesError as AlteredResourcesError
from ..common._integrity import MissingResourcesError as MissingResourcesError
from ..common._integrity import ResourceIntegrityError as ResourceIntegrityError
from ..common._integrity import check_resources_integrity

__all__ = [
    "validate",
    "PropertyStatus",
    "ResourceIntegrityError",
    "MissingResourcesError",
    "AlteredResourcesError",
    "VerificationCacheError",
]


def validate(cache: VerificationCache) -> bool:
    """
    Checks whether the properties in a verification cache have all been
    verified, by `vehicle_lang.verification.verify` or `vehicle verify`, and
    whether that verification still holds. The results of `search` in the
    cache are not used, as search cannot show that a property is true.

    :param cache: The verification cache.
    :returns: Whether every property in the cache has been verified. A property
        whose queries have not been run, e.g. because the cache has only been
        compiled, has not been verified.
    :raises VerificationCacheError: If the cache cannot be read.
    :raises ResourceIntegrityError: If the specification, networks or datasets
        have been moved or altered since the cache was compiled, in which case
        it is not known whether the properties still hold.
    """
    check_resources_integrity(cache.read_index().resourcesIntegrityInfo)
    results = cache.read_results()
    return all(status is PropertyStatus.VERIFIED for status in results.values())
