"""
Tests for verifying specifications through the public API, using
`vnnlibTestSolver` to answer the queries.
"""

import asyncio
import sys
import time
from concurrent.futures import ThreadPoolExecutor
from fractions import Fraction
from pathlib import Path
from typing import List

import pytest
from vehicle_lang import VehicleUserError
from vehicle_lang.backend.onnx.reference import ONNXReferenceBackend
from vehicle_lang.common.progress import (
    ProgressEvent,
    PropertyFinish,
    QueryAddress,
    QueryError,
    QueryStart,
)
from vehicle_lang.validation import validate
from vehicle_lang.verification import (
    SolverFailed,
    SolverNotFoundError,
    SolverNotSupportedError,
    SolverTimedOut,
    VerificationCache,
    VerificationCacheError,
    compile_queries,
    verify,
)

from ..helpers.compile import MULTIPROPERTY_SPEC
from ..helpers.compile import compile_queries as compile_queries_internal
from ..helpers.networks import HALF_NETWORK
from ..helpers.paths import DATA_PATH
from ..helpers.solvers import SLOW_RULES, TestSolver, running_solvers
from ..helpers.verification import P0, P1, RULES, multiproperty_events

NETWORKS = {"f": HALF_NETWORK}

ONNX = ONNXReferenceBackend()

# The events when the solver answers as told by `RULES`.
EVENTS = multiproperty_events({"f_X": Fraction(1, 2), "f_Y": Fraction(1, 4)})


def _compile(test_solver: TestSolver, tmp_path: Path) -> VerificationCache:
    return compile_queries(
        MULTIPROPERTY_SPEC,
        tmp_path / "cache",
        solver=test_solver.executable,
        backend=ONNX,
        networks=NETWORKS,
    )


def test_verify(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    compiled = compile_queries(
        MULTIPROPERTY_SPEC,
        cache,
        solver=test_solver.executable,
        backend=ONNX,
        networks=NETWORKS,
    )
    assert compiled.folder == cache
    assert list(verify(compiled, solver=test_solver.executable)) == EVENTS
    # The cache can be validated, including when it is opened again.
    assert validate(compiled)
    assert validate(VerificationCache.open(cache))


def test_verify_async(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    cache = _compile(test_solver, tmp_path)

    async def collect() -> List[ProgressEvent]:
        run = verify(cache, solver=test_solver.executable)
        return [event async for event in run]

    assert asyncio.run(collect()) == EVENTS


def test_verify_in_threads(test_solver: TestSolver, tmp_path: Path) -> None:
    """Both steps can be run in a thread other than the main one."""
    test_solver.configure(RULES)
    with ThreadPoolExecutor(max_workers=1) as executor:
        cache = executor.submit(_compile, test_solver, tmp_path).result()
        events = executor.submit(
            lambda: list(verify(cache, solver=test_solver.executable))
        ).result()
    assert events == EVENTS


def test_verify_compiled_queries(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    compile_queries_internal(MULTIPROPERTY_SPEC, cache, NETWORKS)
    compiled = VerificationCache.open(cache)
    assert list(verify(compiled, solver=test_solver.executable)) == EVENTS


def test_solver_found_on_path(
    test_solver: TestSolver, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    test_solver.configure(RULES)
    monkeypatch.setenv("PATH", str(Path(test_solver.executable).parent))
    cache = compile_queries(
        MULTIPROPERTY_SPEC,
        tmp_path / "cache",
        solver="vnnlibTestSolver",
        backend=ONNX,
        networks=NETWORKS,
    )
    assert list(verify(cache, solver="vnnlibTestSolver")) == EVENTS


def test_timeout(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    cache = _compile(test_solver, tmp_path)
    events = list(verify(cache, solver=test_solver.executable, timeout=1))
    errors = [e for e in events if isinstance(e, QueryError)]
    assert [e.query_address for e in errors] == [
        QueryAddress(1, P0),
        QueryAddress(1, P1),
    ]
    assert all(isinstance(e.failure, SolverTimedOut) for e in errors)
    assert not any(isinstance(e, PropertyFinish) for e in events)


def test_solver_args(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    cache = _compile(test_solver, tmp_path)
    # The extra arguments come after the standard ones, so here they give a
    # timeout that `vnnlibTestSolver` understands.
    events = list(
        verify(cache, solver=test_solver.executable, solver_args=["--timeout", "1"])
    )
    errors = [e for e in events if isinstance(e, QueryError)]
    assert len(errors) == 2
    assert all(isinstance(e.failure, SolverTimedOut) for e in errors)


def test_solver_not_supported(test_solver: TestSolver, tmp_path: Path) -> None:
    cache = _compile(test_solver, tmp_path)
    # Like a solver that does not implement the VNN-LIB 2 solver interface,
    # `vnnlibTestSolver` cannot give its name without its `[solver]` table.
    test_solver.config.write_text("", encoding="utf-8")
    with pytest.raises(SolverNotSupportedError, match="--name"):
        _compile(test_solver, tmp_path)
    with pytest.raises(SolverNotSupportedError, match="--name"):
        list(verify(cache, solver=test_solver.executable))


def test_solver_error(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(
        [{"match": "*", "result": "unsat", "exit_code": 2, "stderr": "out of cheese"}]
    )
    cache = _compile(test_solver, tmp_path)
    events = list(verify(cache, solver=test_solver.executable))
    error = next(e for e in events if isinstance(e, QueryError))
    assert isinstance(error.failure, SolverFailed)
    assert error.failure.kind == "exit"
    assert error.failure.exit_code == 2
    assert error.failure.stderr.strip() == "out of cheese"
    assert "exit code 2" in error.error_message
    assert "out of cheese" in error.error_message


def test_solver_not_found(test_solver: TestSolver, tmp_path: Path) -> None:
    missing = tmp_path / "missing-solver"
    with pytest.raises(SolverNotFoundError, match="Could not locate the solver"):
        compile_queries(
            MULTIPROPERTY_SPEC,
            tmp_path / "cache",
            solver=missing,
            backend=ONNX,
            networks=NETWORKS,
        )
    cache = _compile(test_solver, tmp_path)
    with pytest.raises(SolverNotFoundError, match="Could not locate the solver"):
        list(verify(cache, solver=missing))


def test_not_a_verification_cache(tmp_path: Path) -> None:
    with pytest.raises(
        VerificationCacheError, match=r"\.vcl-cache-index.*compile_queries"
    ):
        VerificationCache.open(tmp_path)


def test_compile_error(test_solver: TestSolver, tmp_path: Path) -> None:
    spec = DATA_PATH / "test_quadratic_input.vcl"
    with pytest.raises(VehicleUserError, match="non-linear"):
        compile_queries(
            spec,
            tmp_path / "cache",
            solver=test_solver.executable,
            backend=ONNX,
            networks={"f": HALF_NETWORK},
        )


def test_errors_raised_before_events(test_solver: TestSolver, tmp_path: Path) -> None:
    cache = _compile(test_solver, tmp_path)
    run = verify(cache, solver=tmp_path / "missing-solver")
    with pytest.raises(SolverNotFoundError):
        next(iter(run))


def _assert_no_solvers_running() -> None:
    if sys.platform == "linux":
        assert running_solvers() == []


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_close_iterator_cancels(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(SLOW_RULES)
    stream = iter(
        verify(_compile(test_solver, tmp_path), solver=test_solver.executable)
    )
    for event in stream:
        if isinstance(event, QueryStart):
            break
    start = time.monotonic()
    stream.close()
    assert time.monotonic() - start < 10
    _assert_no_solvers_running()


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_cancel_task(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(SLOW_RULES)
    cache = _compile(test_solver, tmp_path)
    events: List[ProgressEvent] = []

    async def consume() -> None:
        async for event in verify(cache, solver=test_solver.executable):
            events.append(event)

    async def main() -> float:
        task = asyncio.create_task(consume())
        while not any(isinstance(e, QueryStart) for e in events):
            await asyncio.sleep(0.05)
        # Wait for the solver to start, which may be slow under load.
        if sys.platform == "linux":
            deadline = time.monotonic() + 30
            while not running_solvers() and time.monotonic() < deadline:
                await asyncio.sleep(0.05)
            assert len(running_solvers()) == 1
        else:
            await asyncio.sleep(1)
        start = time.monotonic()
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task
        return time.monotonic() - start

    assert asyncio.run(main()) < 10
    # The stream ended while the query was running.
    assert isinstance(events[-1], QueryStart)
    _assert_no_solvers_running()


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_leave_with_block_cancels(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(SLOW_RULES)
    cache = _compile(test_solver, tmp_path)
    with verify(cache, solver=test_solver.executable) as run:
        for event in run:
            if isinstance(event, QueryStart):
                break
    assert run.cancelled
    _assert_no_solvers_running()


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_cancel_from_another_thread(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(SLOW_RULES)
    cache = _compile(test_solver, tmp_path)
    run = verify(cache, solver=test_solver.executable)
    events: List[ProgressEvent] = []
    with ThreadPoolExecutor(max_workers=1) as executor:
        consumer = executor.submit(lambda: events.extend(run))
        while not any(isinstance(e, QueryStart) for e in events):
            time.sleep(0.05)
        # Give the solver time to start.
        time.sleep(1)
        start = time.monotonic()
        run.cancel()
        # Iteration ends without raising an exception.
        consumer.result()
    assert time.monotonic() - start < 10
    assert run.cancelled
    # The events ended while the query was running.
    assert isinstance(events[-1], QueryStart)
    _assert_no_solvers_running()


def test_cancel_before_start(test_solver: TestSolver, tmp_path: Path) -> None:
    run = verify(_compile(test_solver, tmp_path), solver=test_solver.executable)
    run.cancel()
    assert list(run) == []


def test_finished_run_is_not_cancelled(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    cache = _compile(test_solver, tmp_path)
    with verify(cache, solver=test_solver.executable) as run:
        assert list(run) == EVENTS
    assert not run.cancelled


def test_run_iterated_once(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    run = verify(_compile(test_solver, tmp_path), solver=test_solver.executable)
    list(run)
    with pytest.raises(RuntimeError, match="once"):
        list(run)
