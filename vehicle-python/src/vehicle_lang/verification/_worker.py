"""
Runs the solver in a separate worker process, so that verification can be
cancelled at any time.

`vnnlib.solver.Solver.verify` cannot be interrupted: it returns only once the
solver exits. Each verification run therefore starts a worker process, in a
new process group, that runs the solver for each query in turn. Cancelling
verification kills the whole process group, which includes the solver.

The worker reads requests from its standard input and writes the responses to
its standard output, using `pickle`. It is started by `SolverProcess`.
"""

import os
import pickle
import signal
import subprocess
import sys
import threading
from dataclasses import dataclass, fields
from pathlib import Path
from types import TracebackType
from typing import IO, Any, Collection, Dict, Optional, Tuple, Type

from ..common.compiler._haskell.verification import MetaNetwork
from ..common.compiler.error import VehicleError
from ..common.progress import QueryFailure
from ._solver import (
    QueryResult,
    Solver,
    SolverAssignmentInvalid,
    SolverFailed,
    SolverTimedOut,
)

# The failures that can be sent back by the worker, by name.
_FAILURES: Dict[str, Type[QueryFailure]] = {
    cls.__name__: cls
    for cls in (
        SolverFailed,
        SolverTimedOut,
        SolverAssignmentInvalid,
    )
}

# How long to wait for an idle worker to exit after it is told to.
_EXIT_TIMEOUT = 5


@dataclass(frozen=True)
class _Request:
    solver: Solver
    query_file: Path
    meta_network: MetaNetwork
    variables: Tuple[str, ...]


# Either `("result", QueryResult)` or `("failure", name, fields)`.
_Response = Tuple[Any, ...]


@dataclass
class WorkerCrashed(QueryFailure):
    """The worker process running the solver stopped unexpectedly."""

    exit_code: Optional[int]

    def __str__(self) -> str:
        return (
            "The process running the solver stopped unexpectedly "
            f"(exit code {self.exit_code}).\n\n" + self._reproducer()
        )


class VerificationCancelled(VehicleError):
    """Raised by a query that was running when verification was cancelled."""


################################################################################
# The worker process


def _handle(request: _Request) -> _Response:
    try:
        result = request.solver.verify(
            request.query_file, request.meta_network, request.variables
        )
    except QueryFailure as failure:
        values = {f.name: getattr(failure, f.name) for f in fields(failure)}
        return ("failure", type(failure).__name__, values)
    return ("result", result)


def _serve(requests: IO[bytes], responses: IO[bytes]) -> None:
    while True:
        try:
            request = pickle.load(requests)
        except EOFError:
            return
        pickle.dump(_handle(request), responses)
        responses.flush()


def main() -> None:
    # Keep the responses separate from anything else written to the standard
    # output, by this process or the libraries it uses.
    responses = os.fdopen(os.dup(sys.stdout.fileno()), "wb")
    os.dup2(sys.stderr.fileno(), sys.stdout.fileno())
    _serve(sys.stdin.buffer, responses)


################################################################################
# Running the worker

# The environment variable in which the worker is given the `sys.path` of the
# process that starts it. It is removed before the worker does anything else,
# so that the solver gets the same environment as that process.
#
# The path is not given in `PYTHONPATH`, as that would be inherited by the
# solver. A solver written in Python, e.g. Marabou, would then import the
# standard library of the Python running `vehicle_lang`, which may be a
# different version.
_SYS_PATH = "VEHICLE_WORKER_SYS_PATH"

# The program run by the worker process.
_BOOTSTRAP = f"""\
import os, sys
sys.path[:] = os.environ.pop({_SYS_PATH!r}).split(os.pathsep)
from vehicle_lang.verification._worker import main
main()
"""


class SolverProcess:
    """
    Decides queries by running the solver in a worker process, which is
    started when first needed.

    Use it as a context manager. On leaving the context the worker is stopped,
    or killed together with the solver if the context is left by an exception.
    `kill` may be called from another thread to cancel a running query.
    """

    def __init__(self, solver: Solver) -> None:
        self.solver = solver
        self._process: Optional[subprocess.Popen[bytes]] = None
        self._killed = False
        self._lock = threading.Lock()

    def __enter__(self) -> "SolverProcess":
        return self

    def __exit__(
        self,
        exc_type: Optional[Type[BaseException]],
        exc: Optional[BaseException],
        traceback: Optional[TracebackType],
    ) -> None:
        if exc_type is None:
            self.close()
        else:
            self.kill()

    def _start(self) -> "subprocess.Popen[bytes]":
        kwargs: Dict[str, Any] = {}
        if sys.platform == "win32":
            kwargs["creationflags"] = subprocess.CREATE_NEW_PROCESS_GROUP
        else:
            kwargs["start_new_session"] = True
        # The worker imports `vehicle_lang` from the same place as this
        # process, as it is given this process's `sys.path`. An empty entry,
        # meaning the current folder, is kept, as `os.pathsep.join` and
        # `split` preserve it.
        path = os.pathsep.join(sys.path)
        return subprocess.Popen(
            [sys.executable, "-c", _BOOTSTRAP],
            env={**os.environ, _SYS_PATH: path},
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            **kwargs,
        )

    def command(self, query_file: Path, meta_network: MetaNetwork) -> Tuple[str, ...]:
        """The command run to verify a query."""
        return self.solver.command(query_file, meta_network)

    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        """
        Asks the solver whether the query is satisfiable.

        :raises QueryFailure: if the solver does not decide the query.
        :raises VerificationCancelled: if `kill` is called.
        """
        with self._lock:
            if self._killed:
                raise VerificationCancelled()
            if self._process is None or self._process.poll() is not None:
                self._process = self._start()
            process = self._process
        assert process.stdin is not None and process.stdout is not None

        request = _Request(self.solver, query_file, meta_network, tuple(variables))
        try:
            pickle.dump(request, process.stdin)
            process.stdin.flush()
            response: _Response = pickle.load(process.stdout)
        except (EOFError, OSError, pickle.UnpicklingError):
            if self._killed:
                raise VerificationCancelled() from None
            # The solver may have outlived the worker.
            _kill_process_group(process)
            exit_code = process.wait()
            raise WorkerCrashed(
                self.solver.command(query_file, meta_network), exit_code
            ) from None

        if response[0] == "result":
            result: QueryResult = response[1]
            return result
        _, name, values = response
        raise _FAILURES[name](**values)

    def close(self) -> None:
        """Stops the worker, which must not be running a query."""
        process = self._process
        if process is None:
            return
        assert process.stdin is not None and process.stdout is not None
        try:
            process.stdin.close()
            process.wait(_EXIT_TIMEOUT)
        except (OSError, subprocess.TimeoutExpired):
            self.kill()
        process.stdout.close()

    def kill(self) -> None:
        """Kills the worker and the solver, cancelling any running query."""
        with self._lock:
            self._killed = True
            process = self._process
        # Once the worker has been waited for, its process group ID may be
        # reused, but then its solver has already been killed.
        if process is None or process.returncode is not None:
            return
        _kill_process_group(process)
        process.wait()


def _kill_process_group(process: "subprocess.Popen[bytes]") -> None:
    if sys.platform == "win32":
        # Kills the worker and every process it started.
        subprocess.run(
            ["taskkill", "/F", "/T", "/PID", str(process.pid)],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        process.kill()
    else:
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            pass
