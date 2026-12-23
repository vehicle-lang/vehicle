"""Searching for counter-examples and witnesses to the properties of specifications."""

import asyncio
import tempfile
from collections import defaultdict
from functools import partial
from pathlib import Path
from typing import (
    Any,
    AsyncGenerator,
    Generator,
    Iterable,
    Iterator,
    Mapping,
    Optional,
)

from ..backend import OptimisationBackend
from ..backend.abstract._builtins import Tensor
from ..backend.abstract._samplers import ABCSampler
from ..common._cache import (
    SPECIFICATION_FILE_EXTENSION,
    CacheBackend,
    InvalidSpecificationError,
    VerificationCacheError,
    is_search_cache,
    property_status,
    write_property_result,
)
from ..common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
    DL2DifferentiableLogic,
)
from ..common.progress import ProgressEvent, PropertyAddress, PropertyResult
from ._execute import execute_search
from ._prepare import compile_search_into_cache, read_compiled_search

__all__ = [
    "search",
    "search_async",
    "InvalidSpecificationError",
    "VerificationCacheError",
]

###################
## Search method ##
###################


def search(
    specification: str | Path,
    *,
    backend: OptimisationBackend[Tensor],
    logic: DifferentiableLogic = DL2DifferentiableLogic(),
    samplers: Mapping[str, ABCSampler[Any, Tensor]] | None = None,
    declarations: Iterable[DeclarationName] = (),
    networks: Mapping[DeclarationName, Any] | None = None,
    datasets: Mapping[DeclarationName, Any] | None = None,
    parameters: Mapping[DeclarationName, Any] | None = None,
    num_restarts: int = 1,
    cache: str | Path | None = None,
) -> Generator[ProgressEvent, None, None]:
    """
    Gradient-based search for counterexamples to, or witnesses of, the
    properties in a specification, producing progress events as the search
    proceeds.

    The events, and the guarantees on their order, are described in
    `vehicle_lang.common.progress`, and are the same as those of `verify`. A search
    that does not find a witness does not show that none exists, so a property
    is never shown to be true by the absence of a counterexample, nor false by
    the absence of a witness: it is `Inconclusive` instead. The values of the
    quantified variables in a witness or counterexample are tensors of the
    library used by `backend`.

    Each query is a separate search for a witness of part of a property. A
    query that does not find a witness is searched again, from a new starting
    point, up to `num_restarts` times in all, and is then reported as
    undecided (`QueryUndecided`).

    :param specification: The path to the Vehicle specification file to search,
        or to a cache that it has been compiled into for search, in which case
        `declarations` and `cache` are not used, and `logic` must be the logic
        that it was compiled with.
    :param backend: The tensor library used to search, e.g.
        `vehicle_lang.backend.pytorch.PyTorchBackend()`.
    :param logic: The differentiable logic used to compute the losses that are minimised.
    :param samplers: The samplers to use for the quantified variables, which must
        be for the same library as `backend`.
    :param declarations: The names of the declarations in the specification to search, defaults to all declarations.
    :param networks: A map from the network names in the specification to the networks.
    :param datasets: A map from the dataset names in the specification to the datasets.
    :param parameters: A map from the parameter names in the specification to their values.
    :param num_restarts: The number of times to search for a witness of each query before giving up.
    :param cache: The folder of the cache to compile the specification into,
        defaults to a temporary folder that is deleted afterwards. The cache
        may also contain the output of compiling the specification for
        verification, which is kept. The result of each property is written to
        the cache, and can be read with `vehicle_lang.validation.read_results`.

    :returns: An iterator over the progress events.
    :raises InvalidSpecificationError: If the specification is neither a `.vcl`
        file nor a cache compiled for search.
    :raises VerificationCacheError: If the cache cannot be read.
    :raises ValueError: If the cache was compiled with a different logic.
    """
    events = compile_and_execute_search(
        specification,
        backend,
        logic,
        samplers,
        declarations,
        networks,
        datasets,
        parameters,
        num_restarts,
        cache,
    )
    yield from events


async def search_async(
    specification: str | Path,
    *,
    backend: OptimisationBackend[Tensor],
    logic: DifferentiableLogic = DL2DifferentiableLogic(),
    samplers: Mapping[str, ABCSampler[Any, Tensor]] | None = None,
    declarations: Iterable[DeclarationName] = (),
    networks: Mapping[DeclarationName, Any] | None = None,
    datasets: Mapping[DeclarationName, Any] | None = None,
    parameters: Mapping[DeclarationName, Any] | None = None,
    num_restarts: int = 1,
    cache: str | Path | None = None,
) -> AsyncGenerator[ProgressEvent, None]:
    """
    Gradient-based search for counterexamples to, or witnesses of, the
    properties in a specification, producing progress events as the search
    proceeds, without blocking the event loop.

    The parameters, guarantees and errors are as for `search`. The search is
    run in another thread.
    """
    events = await asyncio.to_thread(
        compile_and_execute_search,
        specification,
        backend,
        logic,
        samplers,
        declarations,
        networks,
        datasets,
        parameters,
        num_restarts,
        cache,
    )
    while True:
        event = await asyncio.to_thread(next, events, None)
        if event is None:
            break
        yield event


def compile_and_execute_search(
    specification: str | Path,
    backend: OptimisationBackend[Tensor],
    logic: DifferentiableLogic,
    samplers: Mapping[str, ABCSampler[Any, Tensor]] | None,
    declarations: Iterable[DeclarationName],
    networks: Mapping[DeclarationName, Any] | None,
    datasets: Mapping[DeclarationName, Any] | None,
    parameters: Mapping[DeclarationName, Any] | None,
    num_restarts: int,
    cache: str | Path | None,
) -> Iterator[ProgressEvent]:
    """
    Compiles the specification into a cache, if it is not one already, and
    returns the events of searching it.
    """
    if num_restarts < 1:
        raise ValueError(f"num_restarts must be at least 1, not {num_restarts}")

    read = partial(
        read_compiled_search,
        logic=logic,
        networks=networks,
        datasets=datasets,
        parameters=parameters,
        translator=backend._translation(),
    )
    compile_into = partial(
        compile_search_into_cache,
        logic=logic,
        declarations=declarations,
    )
    path = Path(specification)
    folder: Optional[Path]
    if is_search_cache(path):
        folder = path
        compiled_search = read(folder)
    elif path.suffix == SPECIFICATION_FILE_EXTENSION and cache is not None:
        folder = Path(cache)
        compile_into(path, folder)
        compiled_search = read(folder)
    elif path.suffix == SPECIFICATION_FILE_EXTENSION:
        # Everything that is needed is read before the temporary folder is
        # deleted, and the results are not recorded.
        folder = None
        with tempfile.TemporaryDirectory(
            prefix="vehicle-", ignore_cleanup_errors=True
        ) as temporary:
            compile_into(path, Path(temporary))
            compiled_search = read(Path(temporary))
    else:
        raise InvalidSpecificationError(str(specification), CacheBackend.SEARCH)

    search_samplers: Mapping[str, ABCSampler[Any, Tensor]]
    if samplers is None:
        search_samplers = defaultdict(backend._default_search_sampler)
    else:
        search_samplers = samplers

    return execute_search(
        compiled_search,
        samplers=search_samplers,
        num_restarts=num_restarts,
        record_result=partial(_record_result, folder),
    )


def _record_result(
    folder: Optional[Path],
    address: PropertyAddress,
    result: Optional[PropertyResult[Any]],
) -> None:
    """Records the result of a property in the cache, if there is one."""
    if folder is not None:
        write_property_result(
            folder, address, CacheBackend.SEARCH, property_status(result)
        )
