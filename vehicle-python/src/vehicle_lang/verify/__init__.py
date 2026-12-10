import asyncio
from pathlib import Path
from typing import (
    Any,
    AsyncGenerator,
    Generator,
    Iterable,
    List,
    Mapping,
    Optional,
    Sequence,
)

from ..typing import DeclarationName
from ._address import PropertyAddress as PropertyAddress
from ._address import QueryAddress as QueryAddress
from ._events import MultiPropertyFinish as MultiPropertyFinish
from ._events import MultiPropertyStart as MultiPropertyStart
from ._events import ProgressEvent as ProgressEvent
from ._events import PropertyFinish as PropertyFinish
from ._events import PropertyStart as PropertyStart
from ._events import QueryError as QueryError
from ._events import QueryFinish as QueryFinish
from ._events import QuerySkipped as QuerySkipped
from ._events import QueryStart as QueryStart
from ._events import VerificationFinish as VerificationFinish
from ._events import VerificationStart as VerificationStart
from ._integrity import AlteredResourcesError as AlteredResourcesError
from ._integrity import MissingResourcesError as MissingResourcesError
from ._integrity import ResourceIntegrityError as ResourceIntegrityError
from ._plan import VerificationCacheError as VerificationCacheError
from ._reconstruct import RecordValue as RecordValue
from ._reconstruct import Witness as Witness
from ._reconstruct import WitnessValue as WitnessValue
from ._reconstruct import WitnessVariable as WitnessVariable
from ._solver import QueryFailure as QueryFailure
from ._solver import QueryVariableAssignment as QueryVariableAssignment
from ._solver import SolverAssignmentInvalid as SolverAssignmentInvalid
from ._solver import SolverFailed as SolverFailed
from ._solver import SolverFailureKind as SolverFailureKind
from ._solver import SolverReturnedUnknown as SolverReturnedUnknown
from ._solver import SolverTimedOut as SolverTimedOut
from ._verify import InvalidSpecificationError as InvalidSpecificationError
from ._verify import SolverNotFoundError as SolverNotFoundError
from ._verify import Verification
from ._vnnlib import SolverNotSupportedError as SolverNotSupportedError
from ._worker import WorkerCrashed as WorkerCrashed

###################
## Verify method ##
###################


def verify_iter(
    specification: str | Path,
    solver: str | Path,
    properties: Optional[Iterable[DeclarationName]] = None,
    networks: Mapping[DeclarationName, str | Path] = {},
    datasets: Mapping[DeclarationName, str | Path] = {},
    parameters: Mapping[DeclarationName, Any] = {},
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

    It is guaranteed that:
        - The first event is a VerificationStart event.
        - The last event is a VerificationFinish event.
        - For every MultiPropertyStart event, there is a corresponding MultiPropertyFinish event with the same propertyName.
        - For every PropertyStart event, there is a corresponding PropertyFinish or QueryError event with the same property.
          A QueryError event means that the property could not be decided, and its `failure` says why.
        - For every QueryStart event, there is a corresponding QueryFinish or QueryError event with the same queryAddress.
        - A PropertyStart event gives the number of queries in the property, `totalQueries`. If the property ends with a PropertyFinish event,
          each of those queries has exactly one QueryStart event, if it was run, or QuerySkipped event, if its result was not needed, in between.
          If it ends with a QueryError event, the queries that had not yet been run or skipped are not reported.
        - Every event has a `timestamp`, the time at which it happened, as given by `time.time()`.
        - Higher-level property events (VerificationStart, MultiPropertyStart, PropertyStart) always start before lower-level property events, and finish after lower-level property events. For example, if a PropertyStart event for property P occurs between a MultiPropertyStart event for property P and its corresponding MultiPropertyFinish event, then the corresponding PropertyFinish event for property P also occurs between the same MultiPropertyStart and MultiPropertyFinish events.
    Other than that, the order is not guaranteed, and in particular, events from different properties may be interleaved in any order.

    The problems that prevent verification from starting, e.g. a solver that
    cannot be found or a specification that cannot be compiled, are raised
    when iteration starts, before any event is produced.

    Closing the iterator before it is exhausted cancels verification, killing
    the solver if it is running, and an interrupt (e.g. Ctrl+C) during
    compilation stops compiling. Either way, the temporary files are removed.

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
    verification = Verification(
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
    finished = False
    try:
        verification.prepare()
        yield from verification.events
        finished = True
    finally:
        if finished:
            verification.finish()
        else:
            verification.cancel()


async def verify_async(
    specification: str | Path,
    solver: str | Path,
    properties: Optional[Iterable[DeclarationName]] = None,
    networks: Mapping[DeclarationName, str | Path] = {},
    datasets: Mapping[DeclarationName, str | Path] = {},
    parameters: Mapping[DeclarationName, Any] = {},
    cache: Optional[str | Path] = None,
    timeout: Optional[int] = None,
    solver_args: Sequence[str] = (),
) -> AsyncGenerator[ProgressEvent, None]:
    """
    Check whether properties in a Vehicle specification hold, producing
    progress events as verification proceeds, without blocking the event loop.

    The parameters, guarantees and errors are as for `verify_iter`.

    Cancelling the task that is iterating, or closing the iterator before it is
    exhausted, cancels verification, killing the compiler or the solver if it
    is running, and removing the temporary files, even while the specification
    is being compiled.
    """
    verification = await asyncio.to_thread(
        Verification,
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
    finished = False
    try:
        # The specification is compiled in another thread, as compiling waits
        # for the compiler.
        await asyncio.to_thread(verification.prepare)
        while True:
            # The events are produced in another thread, as producing one
            # waits for the solver.
            event = await asyncio.to_thread(next, verification.events, None)
            if event is None:
                break
            yield event
        finished = True
    finally:
        if finished:
            verification.finish()
        else:
            verification.cancel()


def verify(
    specification: str | Path,
    solver: str | Path,
    properties: Optional[Iterable[DeclarationName]] = None,
    networks: Mapping[DeclarationName, str | Path] = {},
    datasets: Mapping[DeclarationName, str | Path] = {},
    parameters: Mapping[DeclarationName, Any] = {},
    cache: Optional[str | Path] = None,
    timeout: Optional[int] = None,
    solver_args: Sequence[str] = (),
) -> List[ProgressEvent]:
    """
    Check whether properties in a Vehicle specification hold, returning the
    progress events once verification has finished.

    The parameters, guarantees and errors are as for `verify_iter`.
    """
    return list(
        verify_iter(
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
    )
