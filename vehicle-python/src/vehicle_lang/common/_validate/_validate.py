"""
Checks whether the properties in a verification cache have been verified, and
whether the resources (the specification, networks and datasets) that they
were verified with are unchanged since.

Originally ported from the Haskell implementation.
"""

from pathlib import Path
from typing import Union

from ...compiler._haskell.verification import PropertyAddress, multi_property_addresses
from .._verify._cache import (
    VerificationCacheError,
    property_result_path,
    read_cache_index,
)
from .._verify._integrity import check_resources_integrity


def validate(cache: Union[str, Path]) -> bool:
    """
    Checks whether the properties in a verification cache, written by
    `vehicle verify` or `vehicle compile queries`, have all been verified, and
    whether that verification still holds.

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
    integrity_error = check_resources_integrity(index.resourcesIntegrityInfo)
    if integrity_error is not None:
        raise integrity_error
    # Every result is read, so that an unreadable one is always reported.
    results = [
        _read_property_result(cache, address)
        for _, tree in index.properties
        for address in multi_property_addresses(tree)
    ]
    return all(results)


def _read_property_result(cache: Path, address: PropertyAddress) -> bool:
    """
    Whether the property was verified, as recorded in the cache by
    `vehicle verify`.

    :raises VerificationCacheError: If the result cannot be read.
    """
    file = property_result_path(cache, address)
    try:
        text = file.read_text(encoding="utf-8")
    except FileNotFoundError:
        # The property's queries have not been run.
        return False
    except OSError as e:
        raise VerificationCacheError(file, e.strerror or str(e)) from e
    value = text.strip()
    if value == "True":
        return True
    if value == "False":
        return False
    raise VerificationCacheError(
        file, f"expected 'True' or 'False', but found '{value}'"
    )
