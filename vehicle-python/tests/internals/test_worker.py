"""
Tests for running the solver in a worker process.
"""

import os
import signal
import sys
import threading
import time
from pathlib import Path

import pytest

from vehicle_lang.verify._solver import QueryResult, SolverTimedOut
from vehicle_lang.verify._worker import (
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
        assert process.verify(query, _meta_network(), VARIABLES) == QueryResult(False)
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
        assert process.verify(query, _meta_network(), VARIABLES) == QueryResult(False)
        assert _worker_pid(process) != pid


@pytest.mark.skipif(
    sys.platform == "win32", reason="Uses signals to kill the worker"
)  # type: ignore[untyped-decorator]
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
