"""Searching for counter-examples and witnesses to the properties of specifications."""

import asyncio
from collections import defaultdict
from pathlib import Path
from typing import Any, AsyncGenerator, Generator, Iterable, Iterator, Mapping

from ..backend import OptimisationBackend
from ..backend.abstract._builtins import Tensor
from ..backend.abstract._samplers import ABCSampler
from ..common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
    DL2DifferentiableLogic,
)
from ..common.progress import ProgressEvent
from ._execute import execute_search
from ._prepare import compile_search

__all__ = ["search", "search_async"]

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

    :param specification: The path to the Vehicle specification file to search.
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

    :returns: An iterator over the progress events.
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
) -> Iterator[ProgressEvent]:
    """Compiles the specification, and returns the events of searching it."""

    compiled_search = compile_search(
        specification,
        logic=logic,
        declarations=declarations,
        networks=networks,
        datasets=datasets,
        parameters=parameters,
        translator=backend._translation(),
    )

    if num_restarts < 1:
        raise ValueError(f"num_restarts must be at least 1, not {num_restarts}")

    search_samplers: Mapping[str, ABCSampler[Any, Tensor]]
    if samplers is None:
        search_samplers = defaultdict(backend._default_search_sampler)
    else:
        search_samplers = samplers

    return execute_search(
        compiled_search,
        samplers=search_samplers,
        initial_point=backend._initial_point,
        num_restarts=num_restarts,
    )
