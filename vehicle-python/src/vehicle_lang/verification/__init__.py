"""Verifying the properties of specifications."""

import asyncio
from pathlib import Path
from typing import (
    Any,
    AsyncGenerator,
    Generator,
    Iterable,
    Mapping,
    Optional,
    Sequence,
)

from ..common._cache import InvalidSpecificationError as InvalidSpecificationError
from ..common._cache import VerificationCacheError as VerificationCacheError
from ..common._integrity import AlteredResourcesError as AlteredResourcesError
from ..common._integrity import MissingResourcesError as MissingResourcesError
from ..common._integrity import ResourceIntegrityError as ResourceIntegrityError
from ..common.compiler.typing import DeclarationName
from ..common.progress import ProgressEvent
from ._solver import SolverAssignmentInvalid as SolverAssignmentInvalid
from ._solver import SolverFailed as SolverFailed
from ._solver import SolverFailureKind as SolverFailureKind
from ._solver import SolverTimedOut as SolverTimedOut
from ._verify import SolverNotFoundError as SolverNotFoundError
from ._verify import prepare_verification
from ._vnnlib import SolverNotSupportedError as SolverNotSupportedError
from ._worker import WorkerCrashed as WorkerCrashed

__all__ = [
    "verify",
    "verify_async",
    "SolverAssignmentInvalid",
    "SolverFailed",
    "SolverFailureKind",
    "SolverTimedOut",
    "WorkerCrashed",
    "AlteredResourcesError",
    "InvalidSpecificationError",
    "MissingResourcesError",
    "ResourceIntegrityError",
    "SolverNotFoundError",
    "SolverNotSupportedError",
    "VerificationCacheError",
]

###################
## Verify method ##
###################


def verify(
    specification: str | Path,
    solver: str | Path,
    *,
    properties: Optional[Iterable[DeclarationName]] = None,
    networks: Optional[Mapping[DeclarationName, str | Path]] = None,
    datasets: Optional[Mapping[DeclarationName, str | Path]] = None,
    parameters: Optional[Mapping[DeclarationName, Any]] = None,
    cache: Optional[str | Path] = None,
    timeout: Optional[int] = None,
    solver_args: Sequence[str] = (),
) -> Generator[ProgressEvent, None, None]:
    """
    Check whether properties in a Vehicle specification hold, producing
    progress events as verification proceeds.

    The specification is compiled to VNN-LIB queries, which are passed to the
    solver one at a time. The solver must implement the VNN-LIB 2 solver
    interface, i.e. report its name and version when run as `<solver> --name`
    and `<solver> --version`, and be run as
    `<solver> verify <query> --network <name>=<file> ... [--timeout <seconds>]`.

    The Marabou solver, recognised by having `Marabou` in the name of its
    executable, is also supported, but is deprecated. Its queries are compiled
    to Marabou's own query format instead.

    The events, and the guarantees on their order, are described in
    `vehicle_lang.common.progress`. A property is `Inconclusive` if the solver
    reported that it could not decide one of the queries needed to decide it.

    The problems that prevent verification from starting, e.g. a solver that
    cannot be found or a specification that cannot be compiled, are raised
    when iteration starts, before any event is produced.

    Closing the iterator before it is exhausted cancels verification, killing
    the solver if it is running.

    :param specification: The path to the Vehicle specification file to verify, or to a folder of queries compiled by `vehicle compile queries` in the format that the solver accepts, in which case `properties`, `networks`, `datasets`, `parameters` and `cache` are not used.
    :param solver: The path to the solver executable, or the name of the executable on the system path.
    :param properties: The names of the properties in the specification to verify, defaults to all declarations.
    :param networks: A map from the network names in the specification to files containing the networks.
    :param datasets: A map from the dataset names in the specification to files containing the datasets.
    :param parameters: A map from the parameter names in the specification to the values to be used in verification.
    :param cache: The folder in which to store the compiled queries and the verification results, defaults to a temporary folder that is deleted afterwards.
    :param timeout: The maximum time in seconds that the solver may spend on each query, defaults to no limit.
    :param solver_args: Extra arguments to pass to the solver, after the standard ones.

    :returns: An iterator over the progress events.

    :raises SolverNotFoundError: If the solver cannot be found.
    :raises SolverNotSupportedError: If the solver does not report its name and version, as solvers that implement the VNN-LIB 2 solver interface do.
    :raises InvalidSpecificationError: If the specification is neither a `.vcl` file nor a folder of compiled queries.
    :raises VehicleUserError: If the specification cannot be compiled.
    :raises VerificationCacheError: If the compiled queries cannot be read.
    :raises ResourceIntegrityError: If the specification, networks or datasets have been moved or altered since the queries were compiled.
    """
    verification = prepare_verification(
        specification,
        solver,
        properties,
        networks,
        datasets,
        parameters,
        cache,
        timeout,
        solver_args,
    )
    with verification:
        yield from verification.events


async def verify_async(
    specification: str | Path,
    solver: str | Path,
    *,
    properties: Optional[Iterable[DeclarationName]] = None,
    networks: Optional[Mapping[DeclarationName, str | Path]] = None,
    datasets: Optional[Mapping[DeclarationName, str | Path]] = None,
    parameters: Optional[Mapping[DeclarationName, Any]] = None,
    cache: Optional[str | Path] = None,
    timeout: Optional[int] = None,
    solver_args: Sequence[str] = (),
) -> AsyncGenerator[ProgressEvent, None]:
    """
    Check whether properties in a Vehicle specification hold, producing
    progress events as verification proceeds, without blocking the event loop.

    The parameters, guarantees and errors are as for `verify`.

    Cancelling the task that is iterating, or closing the iterator before it is
    exhausted, cancels verification, killing the solver if it is running.
    """
    verification = await asyncio.to_thread(
        prepare_verification,
        specification,
        solver,
        properties,
        networks,
        datasets,
        parameters,
        cache,
        timeout,
        solver_args,
    )
    with verification:
        while True:
            # The events are produced in another thread, as producing one
            # waits for the solver.
            event = await asyncio.to_thread(next, verification.events, None)
            if event is None:
                break
            yield event
