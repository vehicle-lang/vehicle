"""
Tests for running the solver in a worker process.
"""

import json
import os
import signal
import subprocess
import sys
import threading
import time
from dataclasses import dataclass
from pathlib import Path
from typing import ClassVar, Collection, Optional, Tuple

import pytest
from vehicle_lang.common.compiler._haskell.verification import MetaNetwork
from vehicle_lang.verification._solver import (
    QueryResult,
    Solver,
    SolverTimedOut,
    Unsatisfiable,
)
from vehicle_lang.verification._worker import (
    SolverProcess,
    VerificationCancelled,
    WorkerCrashed,
)

from ..conftest import TestSolver
from .test_vnnlib import QUERY, VARIABLES, _meta_network, vnnlib_solver


@pytest.fixture  # type: ignore[untyped-decorator]
def query(tmp_path: Path) -> Path:
    file = tmp_path / "query.txt"
    file.write_text(QUERY, encoding="utf-8")
    return file


def _worker_pid(process: SolverProcess) -> int:
    assert process._process is not None
    return process._process.pid


def test_results_and_failures(test_solver: TestSolver, query: Path) -> None:
    test_solver.configure([{"match": query.name, "result": "unsat"}])
    with SolverProcess(vnnlib_solver(test_solver.executable)) as process:
        assert process.verify(query, _meta_network(), VARIABLES) == Unsatisfiable()
        pid = _worker_pid(process)
        # The worker is reused for the next query.
        test_solver.configure([{"match": query.name, "result": "timed-out"}])
        with pytest.raises(SolverTimedOut):
            process.verify(query, _meta_network(), VARIABLES)
        assert _worker_pid(process) == pid


def test_worker_restarted(test_solver: TestSolver, query: Path) -> None:
    test_solver.configure([{"match": query.name, "result": "unsat"}])
    with SolverProcess(vnnlib_solver(test_solver.executable)) as process:
        process.verify(query, _meta_network(), VARIABLES)
        pid = _worker_pid(process)
        os.kill(pid, signal.SIGKILL if sys.platform != "win32" else signal.SIGTERM)
        assert process._process is not None
        process._process.wait()
        assert process.verify(query, _meta_network(), VARIABLES) == Unsatisfiable()
        assert _worker_pid(process) != pid


@pytest.mark.skipif(sys.platform == "win32", reason="Uses signals to kill the worker")  # type: ignore[untyped-decorator]
def test_worker_crash(test_solver: TestSolver, query: Path) -> None:
    test_solver.configure(
        [{"match": query.name, "result": "unsat", "delay_seconds": 60}]
    )
    with SolverProcess(vnnlib_solver(test_solver.executable)) as process:

        def crash() -> None:
            while process._process is None:
                time.sleep(0.05)
            time.sleep(1)
            os.kill(process._process.pid, signal.SIGKILL)

        threading.Thread(target=crash).start()
        start = time.monotonic()
        with pytest.raises(WorkerCrashed, match="stopped unexpectedly"):
            process.verify(query, _meta_network(), VARIABLES)
        assert time.monotonic() - start < 10


def test_kill(test_solver: TestSolver, query: Path) -> None:
    test_solver.configure(
        [{"match": query.name, "result": "unsat", "delay_seconds": 60}]
    )
    process = SolverProcess(vnnlib_solver(test_solver.executable))

    def kill() -> None:
        while process._process is None:
            time.sleep(0.05)
        time.sleep(1)
        process.kill()

    threading.Thread(target=kill).start()
    start = time.monotonic()
    with pytest.raises(VerificationCancelled):
        process.verify(query, _meta_network(), VARIABLES)
    assert time.monotonic() - start < 10
    # Once killed, no more queries are run.
    with pytest.raises(VerificationCancelled):
        process.verify(query, _meta_network(), VARIABLES)


# A solver that records the values of some environment variables, in a file
# next to it, and says that the query is not satisfiable.
ENVIRONMENT_SOLVER = """\
import json, os, sys
from pathlib import Path

names = ("PYTHONPATH", "VEHICLE_WORKER_SYS_PATH")
environment = {name: os.environ.get(name) for name in names}
Path(__file__).with_name("environment.json").write_text(json.dumps(environment))
"""


@dataclass(frozen=True)
class EnvironmentSolver(Solver):
    query_format: ClassVar[str] = "VNNLib"

    def command(self, query_file: Path, meta_network: MetaNetwork) -> Tuple[str, ...]:
        return (sys.executable, self.executable, str(query_file))

    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        subprocess.run(self.command(query_file, meta_network), check=True)
        return Unsatisfiable()


@pytest.mark.parametrize("pythonpath", [None, "", "lib"])  # type: ignore[untyped-decorator]
def test_solver_environment(
    pythonpath: Optional[str],
    query: Path,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    if pythonpath is None:
        monkeypatch.delenv("PYTHONPATH", raising=False)
    else:
        monkeypatch.setenv("PYTHONPATH", pythonpath)
    executable = tmp_path / "solver.py"
    executable.write_text(ENVIRONMENT_SOLVER, encoding="utf-8")
    solver = EnvironmentSolver(str(executable), "EnvironmentSolver", "1.0")
    with SolverProcess(solver) as process:
        assert process.verify(query, _meta_network(), VARIABLES) == Unsatisfiable()
    # The solver gets the environment of this process, without the path used
    # by the worker to import `vehicle_lang`.
    environment = json.loads((tmp_path / "environment.json").read_text())
    assert environment == {"PYTHONPATH": pythonpath, "VEHICLE_WORKER_SYS_PATH": None}
