"""
Tests for verifying specifications through the public API, using
`vnnlibTestSolver` to answer the queries.
"""

import asyncio
import os
import shutil
import sys
import tempfile
import time
from fractions import Fraction
from pathlib import Path
from typing import Any, Dict, List

import pytest
from vehicle_lang import session
from vehicle_lang._ast.common import DenseTensor
from vehicle_lang.error import VehicleUserError
from vehicle_lang.verify import (
    AlteredResourcesError,
    InvalidSpecificationError,
    MultiPropertyFinish,
    MultiPropertyStart,
    ProgressEvent,
    PropertyAddress,
    PropertyFinish,
    PropertyStart,
    QueryAddress,
    QueryError,
    QueryFinish,
    QuerySkipped,
    QueryStart,
    SolverFailed,
    SolverNotFoundError,
    SolverNotSupportedError,
    SolverTimedOut,
    VerificationFinish,
    VerificationStart,
    Witness,
    WitnessVariable,
    verify,
    verify_async,
    verify_iter,
)

from ..config import HASKELL_GOLDEN_TESTS_PATH, PYTHON_TEST_SPECS_PATH
from ..conftest import TestSolver

SPEC = PYTHON_TEST_SPECS_PATH / "test_multiproperty.vcl"
NETWORK = PYTHON_TEST_SPECS_PATH / "fake.onnx"
NETWORKS = {"f": NETWORK}

P0 = PropertyAddress("p", (0,))
P1 = PropertyAddress("p", (1,))

# `p!0` holds if its first query is satisfiable, and `p!1` holds if its only
# query is not.
RULES: List[Dict[str, Any]] = [
    {
        "match": "p-0-query1.txt",
        "result": "sat",
        "assignments": {"f_X": [0.5], "f_Y": [0.25]},
    },
    {"match": "*", "result": "unsat"},
]

WITNESS: Witness = {"x": WitnessVariable("Real", DenseTensor((), (Fraction(1, 2),)))}

EVENTS: List[ProgressEvent] = [
    VerificationStart(),
    MultiPropertyStart("p"),
    PropertyStart(P0, 2),
    QueryStart(QueryAddress(1, P0)),
    QueryFinish(
        QueryAddress(1, P0), True, {"f_X": Fraction(1, 2), "f_Y": Fraction(1, 4)}
    ),
    # The second query of `p!0` is not needed.
    QuerySkipped(QueryAddress(2, P0)),
    PropertyFinish(P0, True, WITNESS),
    PropertyStart(P1, 1),
    QueryStart(QueryAddress(1, P1)),
    QueryFinish(QueryAddress(1, P1), False),
    PropertyFinish(P1, True),
    MultiPropertyFinish("p"),
    VerificationFinish(),
]

# Written by `vnnlibTestSolver` to say that a query is being answered.
SLOW_RULES: List[Dict[str, Any]] = [
    {"match": "*", "result": "unsat", "delay_seconds": 60}
]


# A specification with enough properties that compiling it takes a while.
SLOW_SPEC = """\
@network
f : Real -> Real

@property
slow : Tensor Bool [10000]
slow = foreach i . exists x . 0 <= x <= 1 and f x >= (if i == 0 then 0 else 1)
"""


def _slow_spec(tmp_path: Path) -> Path:
    spec = tmp_path / "slow.vcl"
    spec.write_text(SLOW_SPEC, encoding="utf-8")
    return spec


def _running_workers() -> List[int]:
    """The worker processes that compile and run the solver, on Linux."""
    found = []
    for pid in os.listdir("/proc"):
        if not pid.isdigit():
            continue
        try:
            cmdline = (Path("/proc") / pid / "cmdline").read_bytes()
        except OSError:
            continue
        if b"vehicle_lang.verify._worker" in cmdline:
            found.append(int(pid))
    return found


def _wait_until_compiling(folder: Path) -> None:
    """Waits until compiling has written some queries to the folder."""
    deadline = time.monotonic() + 60
    while not any(folder.rglob("slow-*-query1.txt")):
        assert time.monotonic() < deadline, "compiling did not start"
        time.sleep(0.05)


def _running_solvers() -> List[int]:
    """The processes running `vnnlibTestSolver verify` on Linux."""
    found = []
    for pid in os.listdir("/proc"):
        if not pid.isdigit():
            continue
        try:
            argv = (Path("/proc") / pid / "cmdline").read_bytes().split(b"\0")
        except OSError:
            continue
        # Run as `vnnlibTestSolver verify ...`, perhaps by an interpreter.
        if any(
            command.endswith(b"vnnlibTestSolver") and argument == b"verify"
            for command, argument in zip(argv, argv[1:])
        ):
            found.append(int(pid))
    return found


def test_verify(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    events = verify(SPEC, test_solver.executable, networks=NETWORKS, cache=cache)
    assert events == EVENTS
    # The cache can be validated by Vehicle.
    output = session.execute_command(["validate", "--cache", str(cache)])
    assert output is not None and "Status: verified" in output


def test_verify_iter(test_solver: TestSolver) -> None:
    test_solver.configure(RULES)
    assert list(verify_iter(SPEC, test_solver.executable, networks=NETWORKS)) == EVENTS


def test_verify_async(test_solver: TestSolver) -> None:
    test_solver.configure(RULES)

    async def collect() -> List[ProgressEvent]:
        stream = verify_async(SPEC, test_solver.executable, networks=NETWORKS)
        return [event async for event in stream]

    assert asyncio.run(collect()) == EVENTS


def test_verify_compiled_queries(test_solver: TestSolver, tmp_path: Path) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    session.execute_command(
        [
            "compile",
            "queries",
            "--format",
            "VNNLibQueries",
            "--specification",
            str(SPEC),
            "--network",
            f"f:{NETWORK}",
            "--output",
            str(cache),
        ]
    )
    assert verify(cache, test_solver.executable) == EVENTS


def test_properties(test_solver: TestSolver) -> None:
    test_solver.configure([{"match": "*", "result": "unsat"}])
    spec = HASKELL_GOLDEN_TESTS_PATH / "features/fourierMotzkin/spec.vcl"
    events = verify(
        spec,
        test_solver.executable,
        properties=["unusedVar"],
        networks={"f": spec.parent / "fake.onnx"},
    )
    names = [e.propertyName for e in events if isinstance(e, MultiPropertyStart)]
    assert names == ["unusedVar"]


def test_solver_found_on_path(
    test_solver: TestSolver, monkeypatch: pytest.MonkeyPatch
) -> None:
    test_solver.configure(RULES)
    monkeypatch.setenv("PATH", str(Path(test_solver.executable).parent))
    assert verify(SPEC, "vnnlibTestSolver", networks=NETWORKS) == EVENTS


def test_timeout(test_solver: TestSolver) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    events = verify(SPEC, test_solver.executable, networks=NETWORKS, timeout=1)
    errors = [e for e in events if isinstance(e, QueryError)]
    assert [e.queryAddress for e in errors] == [
        QueryAddress(1, P0),
        QueryAddress(1, P1),
    ]
    assert all(isinstance(e.failure, SolverTimedOut) for e in errors)
    assert not any(isinstance(e, PropertyFinish) for e in events)


def test_solver_args(test_solver: TestSolver) -> None:
    test_solver.configure([{"match": "*", "result": "unsat", "delay_seconds": 2}])
    # The extra arguments come after the standard ones, so here they give a
    # timeout that `vnnlibTestSolver` understands.
    events = verify(
        SPEC,
        test_solver.executable,
        networks=NETWORKS,
        solver_args=["--timeout", "1"],
    )
    errors = [e for e in events if isinstance(e, QueryError)]
    assert len(errors) == 2
    assert all(isinstance(e.failure, SolverTimedOut) for e in errors)


def test_solver_not_supported(test_solver: TestSolver) -> None:
    # Like a solver that does not implement the VNN-LIB 2 solver interface,
    # `vnnlibTestSolver` cannot give its name without its `[solver]` table.
    test_solver.config.write_text("", encoding="utf-8")
    with pytest.raises(SolverNotSupportedError, match="--name"):
        verify(SPEC, test_solver.executable, networks=NETWORKS)


def test_solver_error(test_solver: TestSolver) -> None:
    test_solver.configure(
        [{"match": "*", "result": "unsat", "exit_code": 2, "stderr": "out of cheese"}]
    )
    events = verify(SPEC, test_solver.executable, networks=NETWORKS)
    error = next(e for e in events if isinstance(e, QueryError))
    assert isinstance(error.failure, SolverFailed)
    assert error.failure.kind == "exit"
    assert error.failure.exit_code == 2
    assert error.failure.stderr.strip() == "out of cheese"
    assert "exit code 2" in error.errorMessage
    assert "out of cheese" in error.errorMessage


def test_solver_not_found(tmp_path: Path) -> None:
    with pytest.raises(SolverNotFoundError, match="Could not locate the solver"):
        verify(SPEC, tmp_path / "missing-solver", networks=NETWORKS)


def test_invalid_specification(test_solver: TestSolver, tmp_path: Path) -> None:
    with pytest.raises(InvalidSpecificationError, match="is not valid"):
        verify(tmp_path, test_solver.executable)


def test_compile_error(test_solver: TestSolver) -> None:
    spec = HASKELL_GOLDEN_TESTS_PATH / "errors/linearity/quadraticInput/spec.vcl"
    with pytest.raises(VehicleUserError, match="non-linear"):
        verify(spec, test_solver.executable, networks={"f": NETWORK})


def test_altered_network(test_solver: TestSolver, tmp_path: Path) -> None:
    spec = tmp_path / "spec.vcl"
    network = tmp_path / "net.onnx"
    shutil.copy(SPEC, spec)
    shutil.copy(NETWORK, network)
    cache = tmp_path / "cache"
    test_solver.configure(RULES)
    verify(spec, test_solver.executable, networks={"f": network}, cache=cache)
    with open(network, "ab") as file:
        file.write(b"altered")
    with pytest.raises(AlteredResourcesError):
        verify(cache, test_solver.executable)


def test_errors_raised_before_events(tmp_path: Path) -> None:
    stream = verify_iter(SPEC, tmp_path / "missing-solver", networks=NETWORKS)
    with pytest.raises(SolverNotFoundError):
        next(stream)


def _assert_no_solvers_running() -> None:
    if sys.platform == "linux":
        assert _running_solvers() == []


def test_close_iterator_cancels(test_solver: TestSolver) -> None:
    test_solver.configure(SLOW_RULES)
    stream = verify_iter(SPEC, test_solver.executable, networks=NETWORKS)
    for event in stream:
        if isinstance(event, QueryStart):
            break
    start = time.monotonic()
    stream.close()
    assert time.monotonic() - start < 10
    _assert_no_solvers_running()


def test_cancel_task(test_solver: TestSolver) -> None:
    test_solver.configure(SLOW_RULES)
    events: List[ProgressEvent] = []

    async def consume() -> None:
        async for event in verify_async(
            SPEC, test_solver.executable, networks=NETWORKS
        ):
            events.append(event)

    async def main() -> float:
        task = asyncio.create_task(consume())
        while not any(isinstance(e, QueryStart) for e in events):
            await asyncio.sleep(0.05)
        # Give the solver time to start.
        await asyncio.sleep(1)
        if sys.platform == "linux":
            assert len(_running_solvers()) == 1
        start = time.monotonic()
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task
        return time.monotonic() - start

    assert asyncio.run(main()) < 10
    # The stream ended while the query was running.
    assert isinstance(events[-1], QueryStart)
    _assert_no_solvers_running()


def test_cancel_task_during_compilation(
    test_solver: TestSolver, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    # The temporary folder for the queries is made in `temporary`.
    temporary = tmp_path / "temporary"
    temporary.mkdir()
    monkeypatch.setattr(tempfile, "tempdir", str(temporary))
    spec = _slow_spec(tmp_path)
    events: List[ProgressEvent] = []

    async def consume() -> None:
        async for event in verify_async(
            spec, test_solver.executable, networks=NETWORKS
        ):
            events.append(event)

    async def main() -> float:
        task = asyncio.create_task(consume())
        await asyncio.to_thread(_wait_until_compiling, temporary)
        start = time.monotonic()
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task
        return time.monotonic() - start

    assert asyncio.run(main()) < 10
    assert events == []
    # The partly compiled queries are removed, and the compiler is stopped.
    assert list(temporary.iterdir()) == []
    if sys.platform == "linux":
        assert _running_workers() == []


def test_cancelled_compilation_leaves_no_cache(
    test_solver: TestSolver, tmp_path: Path
) -> None:
    test_solver.configure(RULES)
    cache = tmp_path / "cache"
    verify(SPEC, test_solver.executable, networks=NETWORKS, cache=cache)
    assert (cache / ".vcl-cache-index").is_file()

    # Recompiling into the same cache, and cancelling part way through.
    async def main() -> None:
        stream = verify_async(
            _slow_spec(tmp_path), test_solver.executable, networks=NETWORKS, cache=cache
        )
        task = asyncio.create_task(stream.__anext__())
        await asyncio.to_thread(_wait_until_compiling, cache)
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task

    asyncio.run(main())
    # The cache is kept, but it is not mistaken for a complete one.
    assert cache.is_dir()
    assert not (cache / ".vcl-cache-index").exists()
    with pytest.raises(InvalidSpecificationError):
        verify(cache, test_solver.executable)
