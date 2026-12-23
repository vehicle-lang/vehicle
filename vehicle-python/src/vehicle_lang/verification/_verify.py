"""
Prepares and runs the verification of a specification: finds the solver,
compiles the specification to queries if needed, and runs the queries in a
worker process.
"""

import shutil
import tempfile
from dataclasses import dataclass
from functools import partial
from pathlib import Path
from types import TracebackType
from typing import (
    Any,
    Callable,
    Iterable,
    Iterator,
    List,
    Mapping,
    Optional,
    Sequence,
    Type,
)

from ..common._cache import (
    SPECIFICATION_FILE_EXTENSION,
    CacheBackend,
    InvalidSpecificationError,
    is_verification_cache,
)
from ..common._interrupts import keep_interrupt_handler
from ..common.compiler.bindings import session
from ..common.compiler.error import VehicleError
from ..common.compiler.typing import DeclarationName
from ..common.progress import ProgressEvent
from ._execute import execute_verification
from ._marabou import MarabouSolver, is_marabou
from ._solver import Solver
from ._vnnlib import VNNLibSolver
from ._worker import SolverProcess


@dataclass(eq=False)
class SolverNotFoundError(VehicleError):
    """Raised when the solver executable cannot be found."""

    solver: str

    def __str__(self) -> str:
        return (
            "Could not locate the solver either at the location:\n"
            f"  {Path(self.solver).absolute()}\n"
            f"or as an executable named '{self.solver}' on the system PATH.\n"
            "Please either provide the path to the solver or add it to the "
            "PATH environment variable."
        )


def locate_solver(solver: str | Path) -> str:
    """
    The location of the solver executable, which is either given by its path,
    or is the name of an executable on the system PATH.

    :raises SolverNotFoundError: if the solver cannot be found.
    """
    path = Path(solver).absolute()
    if path.is_file():
        return str(path)
    found = shutil.which(str(solver))
    if found is None:
        raise SolverNotFoundError(str(solver))
    return found


def make_solver(
    solver: str | Path,
    timeout: Optional[int] = None,
    solver_args: Sequence[str] = (),
) -> Solver:
    """
    The solver to verify with, which is either given by its path, or is the
    name of an executable on the system PATH.

    :raises SolverNotFoundError: if the solver cannot be found.
    :raises SolverNotSupportedError: if the solver does not implement the
        VNN-LIB 2 solver interface.
    """
    executable = locate_solver(solver)
    if is_marabou(executable):
        return MarabouSolver.create(executable, timeout, solver_args)
    return VNNLibSolver.create(executable, timeout, solver_args)


def compile_queries_command(
    specification: Path,
    cache: Path,
    query_format: str,
    properties: Optional[Iterable[DeclarationName]],
    networks: Mapping[DeclarationName, str | Path],
    datasets: Mapping[DeclarationName, str | Path],
    parameters: Mapping[DeclarationName, Any],
) -> List[str]:
    """
    The arguments to Vehicle that compile a specification to queries in the
    given format, e.g. `VNNLibQueries`, in a verification cache.

    Used both by `compile_queries_raising_errors`, and by `vehicle verify`,
    which runs Vehicle so that it prints its own warnings and errors.
    """
    args: List[str] = [
        "compile",
        "queries",
        "--format",
        query_format,
        "--specification",
        str(specification),
        "--cache",
        str(cache),
    ]
    for property_name in sorted(set(properties or [])):
        args.extend(["--declaration", property_name])
    for name, path in networks.items():
        args.extend(["--network", f"{name}:{path}"])
    for name, path in datasets.items():
        args.extend(["--dataset", f"{name}:{path}"])
    for name, value in parameters.items():
        args.extend(["--parameter", f"{name}:{value}"])
    return args


def compile_queries_raising_errors(
    specification: Path,
    cache: Path,
    query_format: str,
    properties: Optional[Iterable[DeclarationName]],
    networks: Mapping[DeclarationName, str | Path],
    datasets: Mapping[DeclarationName, str | Path],
    parameters: Mapping[DeclarationName, Any],
) -> None:
    """
    Compiles a specification to queries in the given format, e.g.
    `VNNLibQueries`, in a verification cache. Vehicle's output is captured,
    with its warnings printed to stderr and its errors raised.

    :raises VehicleUserError: if the specification cannot be compiled.
    """
    args = compile_queries_command(
        specification,
        cache,
        query_format,
        properties,
        networks,
        datasets,
        parameters,
    )
    with keep_interrupt_handler():
        session.execute_command(["--json", *args])


# Compiles a specification to queries in a verification cache, given the
# specification, the folder for the cache and the query format. Raises an
# exception if the specification cannot be compiled.
CompileQueries = Callable[[Path, Path, str], None]


class Verification:
    """
    A verification run, which is prepared, i.e. the specification compiled and
    the cache checked, when it is created.

    Use it as a context manager, and iterate over `events` to verify the
    specification. If the context is left by an exception then verification is
    cancelled, which kills the solver if it is running. `cancel` may also be
    called from another thread.
    """

    def __init__(
        self,
        specification: str | Path,
        solver: Solver,
        compile_queries: CompileQueries,
        cache: Optional[str | Path] = None,
    ) -> None:
        """
        :param specification: the specification file, or a verification cache,
            in which case `compile_queries` and `cache` are not used.
        :param solver: the solver to verify with.
        :param compile_queries: compiles the specification. Any exception that
            it raises is propagated.
        :param cache: the folder to compile the specification to, defaults to
            a temporary folder that is deleted afterwards.
        """
        self._temporary: Optional[tempfile.TemporaryDirectory[str]] = None
        self._process = SolverProcess(solver)
        try:
            path = Path(specification)
            if is_verification_cache(path):
                folder = path
            elif path.suffix == SPECIFICATION_FILE_EXTENSION:
                folder = self._make_folder(cache)
                compile_queries(path, folder, solver.query_format)
            else:
                raise InvalidSpecificationError(
                    str(specification), CacheBackend.VERIFICATION
                )
            self.events: Iterator[ProgressEvent] = execute_verification(
                folder, self._process
            )
        except BaseException:
            self._cleanup()
            raise

    def _make_folder(self, cache: Optional[str | Path]) -> Path:
        if cache is not None:
            return Path(cache)
        self._temporary = tempfile.TemporaryDirectory(
            prefix="vehicle-", ignore_cleanup_errors=True
        )
        return Path(self._temporary.name)

    def __enter__(self) -> "Verification":
        return self

    def __exit__(
        self,
        exc_type: Optional[Type[BaseException]],
        exc: Optional[BaseException],
        traceback: Optional[TracebackType],
    ) -> None:
        if exc_type is None:
            self.finish()
        else:
            self.cancel()

    def finish(self) -> None:
        """Stops the worker process, once verification has finished."""
        self._process.close()
        self._cleanup()

    def cancel(self) -> None:
        """Stops verifying, killing the solver if it is running."""
        self._process.kill()
        self._cleanup()

    def _cleanup(self) -> None:
        if self._temporary is not None:
            self._temporary.cleanup()


def prepare_verification(
    specification: str | Path,
    solver: str | Path,
    properties: Optional[Iterable[DeclarationName]],
    networks: Optional[Mapping[DeclarationName, str | Path]],
    datasets: Optional[Mapping[DeclarationName, str | Path]],
    parameters: Optional[Mapping[DeclarationName, Any]],
    cache: Optional[str | Path],
    timeout: Optional[int],
    solver_args: Sequence[str],
) -> Verification:
    """
    Finds the solver and prepares to verify the specification, raising any
    errors. The parameters are as for `verify`.
    """
    return Verification(
        specification,
        make_solver(solver, timeout, solver_args),
        partial(
            compile_queries_raising_errors,
            properties=properties,
            networks=networks or {},
            datasets=datasets or {},
            parameters=parameters or {},
        ),
        cache,
    )
