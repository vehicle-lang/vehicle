"""
Tests for verifying specifications through the public API, using
`vnnlibTestSolver` to answer the queries.
"""

import asyncio
import sys
import time
from fractions import Fraction
from pathlib import Path
from typing import List

import pytest
from vehicle_lang import VehicleUserError
from vehicle_lang.common.progress import (
    MultiPropertyStart,
    ProgressEvent,
    PropertyFinish,
    QueryAddress,
    QueryError,
    QueryStart,
)
from vehicle_lang.validation import validate
from vehicle_lang.verification import (
    InvalidSpecificationError,
    SolverFailed,
    SolverNotFoundError,
    SolverNotSupportedError,
    SolverTimedOut,
    verify,
    verify_async,
)

from ..helpers.compile import FAKE_NETWORK, MULTIPROPERTY_SPEC, compile_queries
from ..helpers.paths import DATA_PATH
from ..helpers.solvers import SLOW_RULES, TestSolver, running_solvers
from ..helpers.verification import P0, P1, RULES, multiproperty_events

NETWORKS = {"f": FAKE_NETWORK}

# The events when the solver answers as told by `RULES`.
EVENTS = multiproperty_events({"f_X": Fraction(1, 2), "f_Y": Fraction(1, 4)})


def test_verify(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    events = list(
        verify(
            MULTIPROPERTY_SPEC, test_solver.executable, networks=NETWORKS, cache=cache
        )
    )
    assert events == EVENTS
    # The cache can be validated.
    assert validate(cache)


def test_verify_async(test_solver: TestSolver) -> None:
    test_solver.configure(RULES)

    async def collect() -> List[ProgressEvent]:
        stream = verify_async(
            MULTIPROPERTY_SPEC, test_solver.executable, networks=NETWORKS
        )
        return [event async for event in stream]

    assert asyncio.run(collect()) == EVENTS


def test_verify_compiled_queries(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    compile_queries(MULTIPROPERTY_SPEC, cache, NETWORKS)
    assert list(verify(cache, test_solver.executable)) == EVENTS


def test_properties(test_solver: TestSolver) -> None:
    test_solver.configure([{"match": "*", "result": "unsat"}])
    spec = DATA_PATH / "test_fourier_motzkin.vcl"
    events = list(
        verify(
            spec,
            test_solver.executable,
            properties=["unusedVar"],
            networks={"f": FAKE_NETWORK},
        )
    )
    names = [e.property_name for e in events if isinstance(e, MultiPropertyStart)]
    assert names == ["unusedVar"]


def test_solver_found_on_path(
    test_solver: TestSolver, monkeypatch: pytest.MonkeyPatch
) -> None:
    test_solver.configure(RULES)
    monkeypatch.setenv("PATH", str(Path(test_solver.executable).parent))
    assert (
        list(verify(MULTIPROPERTY_SPEC, "vnnlibTestSolver", networks=NETWORKS))
        == EVENTS
    )


def test_timeout(test_solver: TestSolver) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    events = list(
        verify(MULTIPROPERTY_SPEC, test_solver.executable, networks=NETWORKS, timeout=1)
    )
    errors = [e for e in events if isinstance(e, QueryError)]
    assert [e.query_address for e in errors] == [
        QueryAddress(1, P0),
        QueryAddress(1, P1),
    ]
    assert all(isinstance(e.failure, SolverTimedOut) for e in errors)
    assert not any(isinstance(e, PropertyFinish) for e in events)


def test_solver_args(test_solver: TestSolver) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    # The extra arguments come after the standard ones, so here they give a
    # timeout that `vnnlibTestSolver` understands.
    events = list(
        verify(
            MULTIPROPERTY_SPEC,
            test_solver.executable,
            networks=NETWORKS,
            solver_args=["--timeout", "1"],
        )
    )
    errors = [e for e in events if isinstance(e, QueryError)]
    assert len(errors) == 2
    assert all(isinstance(e.failure, SolverTimedOut) for e in errors)


def test_solver_not_supported(test_solver: TestSolver) -> None:
    # Like a solver that does not implement the VNN-LIB 2 solver interface,
    # `vnnlibTestSolver` cannot give its name without its `[solver]` table.
    test_solver.config.write_text("", encoding="utf-8")
    with pytest.raises(SolverNotSupportedError, match="--name"):
        list(verify(MULTIPROPERTY_SPEC, test_solver.executable, networks=NETWORKS))


def test_solver_error(test_solver: TestSolver) -> None:
    test_solver.configure(
        [{"match": "*", "result": "unsat", "exit_code": 2, "stderr": "out of cheese"}]
    )
    events = list(verify(MULTIPROPERTY_SPEC, test_solver.executable, networks=NETWORKS))
    error = next(e for e in events if isinstance(e, QueryError))
    assert isinstance(error.failure, SolverFailed)
    assert error.failure.kind == "exit"
    assert error.failure.exit_code == 2
    assert error.failure.stderr.strip() == "out of cheese"
    assert "exit code 2" in error.error_message
    assert "out of cheese" in error.error_message


def test_solver_not_found(tmp_path: Path) -> None:
    with pytest.raises(SolverNotFoundError, match="Could not locate the solver"):
        list(verify(MULTIPROPERTY_SPEC, tmp_path / "missing-solver", networks=NETWORKS))


def test_invalid_specification(test_solver: TestSolver, tmp_path: Path) -> None:
    with pytest.raises(InvalidSpecificationError, match="is not valid"):
        list(verify(tmp_path, test_solver.executable))


def test_compile_error(test_solver: TestSolver) -> None:
    spec = DATA_PATH / "test_quadratic_input.vcl"
    with pytest.raises(VehicleUserError, match="non-linear"):
        list(verify(spec, test_solver.executable, networks={"f": FAKE_NETWORK}))


def test_errors_raised_before_events(tmp_path: Path) -> None:
    stream = verify(MULTIPROPERTY_SPEC, tmp_path / "missing-solver", networks=NETWORKS)
    with pytest.raises(SolverNotFoundError):
        next(stream)


def _assert_no_solvers_running() -> None:
    if sys.platform == "linux":
        assert running_solvers() == []


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_close_iterator_cancels(test_solver: TestSolver) -> None:
    test_solver.configure(SLOW_RULES)
    stream = verify(MULTIPROPERTY_SPEC, test_solver.executable, networks=NETWORKS)
    for event in stream:
        if isinstance(event, QueryStart):
            break
    start = time.monotonic()
    stream.close()
    assert time.monotonic() - start < 10
    _assert_no_solvers_running()


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_cancel_task(test_solver: TestSolver) -> None:
    test_solver.configure(SLOW_RULES)
    events: List[ProgressEvent] = []

    async def consume() -> None:
        async for event in verify_async(
            MULTIPROPERTY_SPEC, test_solver.executable, networks=NETWORKS
        ):
            events.append(event)

    async def main() -> float:
        task = asyncio.create_task(consume())
        while not any(isinstance(e, QueryStart) for e in events):
            await asyncio.sleep(0.05)
        # Give the solver time to start.
        await asyncio.sleep(1)
        if sys.platform == "linux":
            assert len(running_solvers()) == 1
        start = time.monotonic()
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task
        return time.monotonic() - start

    assert asyncio.run(main()) < 10
    # The stream ended while the query was running.
    assert isinstance(events[-1], QueryStart)
    _assert_no_solvers_running()
