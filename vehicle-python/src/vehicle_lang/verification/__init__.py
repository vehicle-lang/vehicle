"""Verifying the properties of specifications."""

from functools import partial
from pathlib import Path
from typing import (
    Any,
    Mapping,
    Optional,
    Sequence,
)

from ..backend import Backend
from ..common._cache import VerificationCache as VerificationCache
from ..common._cache import VerificationCacheError as VerificationCacheError
from ..common._cancellation import Cancellation
from ..common._integrity import AlteredResourcesError as AlteredResourcesError
from ..common._integrity import MissingResourcesError as MissingResourcesError
from ..common._integrity import ResourceIntegrityError as ResourceIntegrityError
from ..common._selection import InvalidSelectorError as InvalidSelectorError
from ..common._selection import Selector as Selector
from ..common._selection import parse_selectors
from ..common.compiler.typing import DeclarationName
from ..common.progress import Run
from . import _verify
from ._check import WitnessNotCheckable as WitnessNotCheckable
from ._check import WitnessRejected as WitnessRejected
from ._networks import (
    OutputFolderNotAVerificationCacheError as OutputFolderNotAVerificationCacheError,
)
from ._networks import UnknownNetworkShapeError as UnknownNetworkShapeError
from ._networks import UnsupportedNetworkError as UnsupportedNetworkError
from ._solver import SolverAssignmentInvalid as SolverAssignmentInvalid
from ._solver import SolverFailed as SolverFailed
from ._solver import SolverFailureKind as SolverFailureKind
from ._solver import SolverNotFoundError as SolverNotFoundError
from ._solver import SolverTimedOut as SolverTimedOut
from ._verify import prepare_verification
from ._vnnlib import SolverNotSupportedError as SolverNotSupportedError
from ._worker import WorkerCrashed as WorkerCrashed

__all__ = [
    "compile_queries",
    "verify",
    "VerificationCache",
    "Selector",
    "InvalidSelectorError",
    "SolverAssignmentInvalid",
    "SolverFailed",
    "SolverFailureKind",
    "SolverTimedOut",
    "WitnessNotCheckable",
    "WitnessRejected",
    "WorkerCrashed",
    "AlteredResourcesError",
    "MissingResourcesError",
    "OutputFolderNotAVerificationCacheError",
    "ResourceIntegrityError",
    "SolverNotFoundError",
    "SolverNotSupportedError",
    "UnknownNetworkShapeError",
    "UnsupportedNetworkError",
    "VerificationCacheError",
]

####################
## Compile method ##
####################


def compile_queries(
    specification: str | Path,
    cache: str | Path,
    *,
    solver: str | Path,
    backend: Backend[Any],
    networks: Optional[Mapping[DeclarationName, Any]] = None,
    datasets: Optional[Mapping[DeclarationName, str | Path]] = None,
    parameters: Optional[Mapping[DeclarationName, Any]] = None,
    cancellation: Optional[Cancellation] = None,
) -> VerificationCache:
    """
    Compile a Vehicle specification to queries in a verification cache, ready
    to be verified by `verify`.

    The queries are compiled to the format that the solver accepts, which is
    VNN-LIB, unless the solver is Marabou, recognised by having `Marabou` in
    the name of its executable, in which case it is Marabou's own query
    format. Support for Marabou is deprecated. The cache must be verified with
    a solver that accepts the same format.

    The networks belong to the library of the backend that is given, and each
    may be given either as a network of that library, or as the path to a file
    containing one:

    * `ONNXReferenceBackend`: an `onnx.ModelProto`, or a `.onnx` file.
    * `PyTorchBackend`: a `torch.nn.Module`, or a `.pt2` file saved by `torch.export.save`.
    * `TensorFlowBackend`: a Keras model, or a `.keras` or `.h5` file.

    The solver is given the networks as ONNX files, so any network that is not
    already an ONNX file is converted to ONNX, in the folder `.vcl-networks`
    of the cache, which for PyTorch and TensorFlow networks requires the
    `onnxscript` and `tf2onnx` packages respectively.

    :param specification: The path to the Vehicle specification file to compile.
    :param cache: The folder in which to store the compiled queries, which must either not exist, be empty, or already contain a cache.
    :param solver: The path to the solver executable that the cache is to be verified with, or the name of the executable on the system path.
    :param backend: The backend of the library that the networks belong to.
    :param networks: A map from the network names in the specification to the networks, or to files containing them.
    :param datasets: A map from the dataset names in the specification to files containing the datasets.
    :param parameters: A map from the parameter names in the specification to the values to be used in verification.
    :param cancellation: Stops compiling when its `cancel` method is called from another thread, after which the cache must be compiled again before it is used. If a network is being converted to ONNX, then compiling only stops once that is done.

    :returns: The verification cache.

    :raises SolverNotFoundError: If the solver cannot be found.
    :raises SolverNotSupportedError: If the solver does not report its name and version, as solvers that implement the VNN-LIB 2 solver interface do.
    :raises VehicleUserError: If the specification cannot be compiled.
    :raises UnsupportedNetworkError: If a network is neither a network of the backend's library nor a file that the backend can load.
    :raises UnknownNetworkShapeError: If a network must be converted to ONNX, but the shapes of its inputs are not known.
    :raises OutputFolderNotAVerificationCacheError: If a network must be converted to ONNX, but `cache` is a folder that contains other files.
    :raises Cancelled: If compiling is cancelled.
    """
    return _verify.compile_queries(
        specification,
        cache,
        solver,
        backend,
        networks,
        datasets,
        parameters,
        cancellation or Cancellation(),
    )


###################
## Verify method ##
###################


def verify(
    cache: VerificationCache,
    *,
    solver: str | Path,
    timeout: Optional[int] = None,
    solver_args: Sequence[str] = (),
    select: Optional[Sequence[Selector]] = None,
) -> Run:
    """
    Check whether the properties in a verification cache hold.

    The cache is compiled, in the format that the solver accepts, by
    `compile_queries`, or by `vehicle compile queries`, in which case it is
    opened with `VerificationCache.open`. Its queries are passed to the
    solver one at a time. The solver must implement the VNN-LIB 2 solver
    interface, i.e. report its name and version when run as `<solver> --name`
    and `<solver> --version`, and be run as
    `<solver> verify <query> --network <name>=<file> ... [--timeout <seconds>]`.

    The Marabou solver, recognised by having `Marabou` in the name of its
    executable, is also supported, but is deprecated.

    Each witness or counterexample found by the solver is checked by
    evaluating the property at it, with the ONNX files of the networks that
    the cache was compiled with, using the ONNX reference backend. If it does
    not satisfy the property then the query is reported as an error, a
    `QueryError` whose failure is `WitnessRejected`, and the property is left
    undecided.

    The result of verifying each property is recorded in the cache.

    Verification starts when the run that is returned is iterated over,
    synchronously or asynchronously, and produces progress events as it
    proceeds. The events, and the guarantees on their order, are described in
    `vehicle_lang.common.progress`. A property is `Inconclusive` if the solver
    reported that it could not decide one of the queries needed to decide it.
    Cancelling the run kills the solver if it is running.

    :param cache: The verification cache.
    :param solver: The path to the solver executable, or the name of the executable on the system path.
    :param timeout: The maximum time in seconds that the solver may spend on each query, defaults to no limit.
    :param solver_args: Extra arguments to pass to the solver, after the standard ones.
    :param select: The properties and queries to verify, defaults to all of them.
        Each is the name of a property, e.g. `"p"`, an element of one, e.g.
        `"p[3]"`, or a single query, e.g. `"p[3]:2"`, or is a `PropertyAddress`
        or `QueryAddress` from an event. The queries that are not selected are
        undecided, so a property may be `Inconclusive` if only some of its
        queries are selected, in which case its recorded result is unchanged.
        The queries of `search` are numbered differently.

    :returns: The run of the verification.

    :raises SolverNotFoundError: When iteration starts, if the solver cannot be found.
    :raises SolverNotSupportedError: When iteration starts, if the solver does not report its name and version, as solvers that implement the VNN-LIB 2 solver interface do.
    :raises VerificationCacheError: When iteration starts, if the cache cannot be read.
    :raises ResourceIntegrityError: When iteration starts, if the specification, networks or datasets have been moved or altered since the queries were compiled.
    :raises InvalidSelectorError: If a selector is not of the right form, or, when iteration starts, if it selects a property or query that does not exist.
    """
    return Run(
        partial(
            prepare_verification,
            cache,
            solver,
            timeout,
            solver_args,
            parse_selectors(select),
        )
    )
