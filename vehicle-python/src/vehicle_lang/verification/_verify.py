"""
Compiles a specification to queries in a verification cache, resolving its
networks, and verifies a verification cache by running its queries in a worker
process, checking the witnesses that the solver finds with the networks.
"""

from pathlib import Path
from typing import (
    Any,
    Iterator,
    List,
    Mapping,
    Optional,
    Sequence,
)

from typing_extensions import override

from ..backend import Backend
from ..common._cache import Cache, VerificationCache
from ..common._cancellation import Cancellation
from ..common._selection import SelectorPattern
from ..common.compiler.bindings import session
from ..common.compiler.typing import DeclarationName
from ..common.progress import ProgressEvent
from ..common.progress._run import Execution
from ._check import WitnessChecker
from ._execute import execute_verification
from ._networks import load_cached_networks, resolve_networks
from ._solver import Solver, locate_solver
from ._solver.marabou import MarabouSolver, is_marabou
from ._solver.vibecheck import VibecheckSolver, is_vibecheck
from ._solver.vnnlib import VNNLibSolver
from ._worker import SolverProcess


def make_solver(
    solver: str | Path,
    timeout: Optional[int] = None,
    solver_args: Sequence[str] = (),
) -> Solver:
    """
    The solver to verify with, which is either given by its path, or is the
    name of an executable on the system PATH.

    :raises SolverNotFoundError: if the solver cannot be found.
    :raises SolverNotSupportedError: if the solver does not implement the VNN-LIB 2 solver interface.
    """
    executable = locate_solver(solver)
    if is_marabou(executable):
        return MarabouSolver.create(executable, timeout, solver_args)
    vnnlib_solver = VNNLibSolver.create(executable, timeout, solver_args)
    if is_vibecheck(vnnlib_solver):
        return VibecheckSolver.from_vnnlib(vnnlib_solver)
    return vnnlib_solver


def compile_queries_raising_errors(
    specification: Path,
    cache: Path,
    networks: Mapping[DeclarationName, Path],
    datasets: Mapping[DeclarationName, str | Path],
    parameters: Mapping[DeclarationName, Any],
    cancellation: Optional[Cancellation] = None,
) -> None:
    """
    Compiles a specification to VNN-LIB queries in a verification cache, given the file of each network. Vehicle's output is
    captured, with its warnings printed to stderr and its errors raised.

    :raises VehicleUserError: if the specification cannot be compiled.
    :raises Cancelled: if compiling is cancelled.
    """
    args: List[str] = [
        "--json",
        "compile",
        "queries",
        "--specification",
        str(specification),
        "--cache",
        str(cache),
    ]
    for name, network in networks.items():
        args.extend(["--network", f"{name}:{network}"])
    for name, dataset in datasets.items():
        args.extend(["--dataset", f"{name}:{dataset}"])
    for name, value in parameters.items():
        args.extend(["--parameter", f"{name}:{value}"])
    session.execute_command(args, cancellation)


class Verification(Execution):
    """
    The execution of a verification run of a verification cache, which is
    prepared, i.e. the cache read and the witness predicates compiled, when it
    is created.
    """

    def __init__(
        self,
        cache: VerificationCache,
        solver: Solver,
        networks: Mapping[DeclarationName, Any],
        selectors: Optional[Sequence[SelectorPattern]],
        cancellation: Cancellation,
    ) -> None:
        """
        :param cache: the verification cache.
        :param solver: the solver to verify with.
        :param networks: the ONNX networks, loaded with the ONNX backend, with
            which the witnesses found by the solver are checked.
        :param selectors: which properties and queries to verify, or `None` to
            verify them all.
        :param cancellation: cancels the run, killing the solver.
        :raises VerificationCacheError: if the cache cannot be read.
        :raises ResourceIntegrityError: if any of the resources used to
            compile the cache have been moved or altered.
        :raises InvalidSelectorError: if a selector selects a property or query
            that does not exist.
        """
        self._process = SolverProcess(solver, cancellation)
        self._events = execute_verification(
            cache, self._process, WitnessChecker(cache, networks), selectors
        )

    @override
    def events(self) -> Iterator[ProgressEvent]:
        return self._events

    @override
    def close(self) -> None:
        """Stops the worker process."""
        self._process.close()


def compile_queries(
    specification: str | Path,
    cache: str | Path,
    backend: Backend[Any],
    networks: Optional[Mapping[DeclarationName, Any]],
    datasets: Optional[Mapping[DeclarationName, str | Path]],
    parameters: Optional[Mapping[DeclarationName, Any]],
    cancellation: Cancellation,
) -> VerificationCache:
    """
    Compiles the specification to queries, converting the networks that are not
    ONNX files to ONNX in the cache, and raising any errors. The parameters are as for
    `vehicle_lang.verification.compile_queries`.
    """
    folder = Cache(Path(cache))
    datasets = datasets or {}
    parameters = parameters or {}
    with folder.compiling(cancellation):
        files = resolve_networks(
            Path(specification),
            backend,
            networks or {},
            datasets,
            parameters,
            folder,
            cancellation,
        )
        compile_queries_raising_errors(
            Path(specification),
            folder.folder,
            files,
            datasets,
            parameters,
            cancellation,
        )
    return VerificationCache(folder)


def prepare_verification(
    cache: VerificationCache,
    solver: Solver,
    selectors: Optional[Sequence[SelectorPattern]],
    cancellation: Cancellation,
) -> Verification:
    """
    Prepares to verify the selected parts of the cache with the solver, raising
    any errors.
    """
    return Verification(
        cache, solver, load_cached_networks(cache), selectors, cancellation
    )
