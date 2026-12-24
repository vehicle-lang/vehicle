"""Searching for counter-examples and witnesses to the properties of specifications."""

from pathlib import Path
from typing import (
    Any,
    Mapping,
    Sequence,
)

from ..backend import OptimisationBackend
from ..backend.abstract._builtins import Tensor
from ..backend.abstract._samplers import ABCSampler
from ..common._cache import (
    Cache,
    SearchCache,
    VerificationCacheError,
)
from ..common._cancellation import Cancellation
from ..common._selection import InvalidSelectorError, Selector, parse_selectors
from ..common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
    DL2DifferentiableLogic,
)
from ..common.progress import Run
from ._prepare import compile_search_into_cache, prepare_search

__all__ = [
    "compile_search",
    "search",
    "SearchCache",
    "Selector",
    "InvalidSelectorError",
    "VerificationCacheError",
]

####################
## Compile method ##
####################


def compile_search(
    specification: str | Path,
    cache: str | Path,
    *,
    logic: DifferentiableLogic = DL2DifferentiableLogic(),
    cancellation: Cancellation | None = None,
) -> SearchCache:
    """
    Compile a Vehicle specification for search in a cache, ready to be searched
    by `search`.

    The values of the parameters of the logic are inlined into the compiled
    specification, whereas the values of the other parameters, and the
    networks and datasets, are only given when it is searched. The cache may
    also contain the output of compiling the specification for verification,
    which is kept.

    :param specification: The path to the Vehicle specification file to compile.
    :param cache: The folder in which to store the compiled specification,
        which must either not exist, be empty, or already contain a cache.
    :param logic: The differentiable logic used to compute the losses that are minimised.
    :param cancellation: Stops compiling when its `cancel` method is called from another thread, after which the cache must be compiled again before it is used.

    :returns: The compiled specification.

    :raises VehicleUserError: If the specification cannot be compiled.
    :raises Cancelled: If compiling is cancelled.
    """
    folder = Cache(Path(cache))
    compile_search_into_cache(
        specification,
        folder,
        logic=logic,
        cancellation=cancellation or Cancellation(),
    )
    return SearchCache(folder)


###################
## Search method ##
###################


def search(
    cache: SearchCache,
    *,
    backend: OptimisationBackend[Tensor],
    samplers: Mapping[str, ABCSampler[Any, Tensor]] | None = None,
    networks: Mapping[DeclarationName, Any] | None = None,
    datasets: Mapping[DeclarationName, Any] | None = None,
    parameters: Mapping[DeclarationName, Any] | None = None,
    num_restarts: int = 1,
    select: Sequence[Selector] | None = None,
) -> Run:
    """
    Gradient-based search for counterexamples to, or witnesses of, the
    properties in a specification that has been compiled for search.

    The cache is compiled by `compile_search`, or by `vehicle compile search`,
    in which case it is opened with `SearchCache.open`. The losses that are
    minimised are those of the logic that it was compiled with.

    The search starts when the run that is returned is iterated over,
    synchronously or asynchronously, and produces progress events as it
    proceeds. The events, and the guarantees on their order, are described in
    `vehicle_lang.common.progress`, and are the same as those of `verify`. A
    cancelled search stops once the query that it is searching, if any, is
    finished. A search that does not find a witness does not show that none
    exists, so a property is never shown to be true by the absence of a
    counterexample, nor false by the absence of a witness: it is
    `Inconclusive` instead. The values of the quantified variables in a
    witness or counterexample are tensors of the library used by `backend`.

    Each query is a separate search for a witness of part of a property. A
    query that does not find a witness is searched again, from a new starting
    point, up to `num_restarts` times in all, and is then reported as
    undecided (`QueryUndecided`).

    The result of each property is written to the cache, and can be read with
    `SearchCache.read_results`.

    :param cache: The specification compiled for search.
    :param backend: The tensor library used to search, e.g.
        `vehicle_lang.backend.pytorch.PyTorchBackend()`.
    :param samplers: The samplers to use for the quantified variables, which must
        be for the same library as `backend`.
    :param networks: A map from the network names in the specification to the networks.
    :param datasets: A map from the dataset names in the specification to the datasets.
    :param parameters: A map from the parameter names in the specification to
        their values. The parameters of the logic need not be given, as their
        values were inlined when the specification was compiled.
    :param num_restarts: The number of times to search for a witness of each query before giving up.
    :param select: The properties and queries to search, defaults to all of them.
        Each is the name of a property, e.g. `"p"`, an element of one, e.g.
        `"p[3]"`, or a single query, e.g. `"p[3]:2"`, or is a `PropertyAddress`
        or `QueryAddress` from an event. The queries that are not selected are
        undecided, so a property may be `Inconclusive` if only some of its
        queries are selected, in which case its recorded result is unchanged.
        The queries of `verify` are numbered differently.

    :returns: The run of the search.
    :raises ValueError: If `num_restarts` is less than 1, or, when iteration
        starts, if a value is given for a parameter whose value was inlined
        when the specification was compiled, and is different.
    :raises VerificationCacheError: When iteration starts, if the cache cannot
        be read.
    :raises InvalidSelectorError: If a selector is not of the right form, or, when iteration starts, if it selects a property or query that does not exist.
    """
    if num_restarts < 1:
        raise ValueError(f"num_restarts must be at least 1, not {num_restarts}")
    selectors = parse_selectors(select)
    return Run(
        # Preparing is quick, so there is nothing to cancel.
        lambda _cancellation: prepare_search(
            cache,
            backend,
            samplers,
            networks,
            datasets,
            parameters,
            num_restarts,
            selectors,
        )
    )
