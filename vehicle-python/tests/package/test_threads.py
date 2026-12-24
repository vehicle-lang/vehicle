"""
Tests that the compiler can be run in threads other than the main one, without
blocking them or capturing their output, and can be cancelled.
"""

import asyncio
import io
import os
import signal
import subprocess
import sys
import time
from concurrent.futures import ThreadPoolExecutor
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from typing import List

import pytest
from vehicle_lang import Cancellation, Cancelled, Specification
from vehicle_lang.backend.onnx import ONNXReferenceBackend
from vehicle_lang.common._cache import CACHE_MARKER_FILE_NAME, Cache, CacheBackend
from vehicle_lang.common.compiler.bindings import session
from vehicle_lang.searching import compile_search
from vehicle_lang.verification import compile_queries

from ..helpers.compile import FAKE_NETWORK
from ..helpers.paths import DATA_PATH
from ..helpers.running import (
    assert_soon,
    make_compiler_endless,
    make_compiler_wait,
    record_compiler_processes,
)
from ..helpers.solvers import TestSolver

SPEC = DATA_PATH / "test_wind_controller.vcl"


def _files(folder: Path) -> List[Path]:
    return sorted(path.relative_to(folder) for path in folder.rglob("*"))


################################################################################
# Threads


def test_other_threads_run_during_command(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    """
    The main thread runs while the compiler does, and what it prints is not
    captured.
    """
    make_compiler_wait(monkeypatch, tmp_path)
    processes = record_compiler_processes(monkeypatch)
    # The compiler only finishes once the main thread has created this file.
    printed = tmp_path / "printed"
    with (
        redirect_stdout(io.StringIO()) as out,
        redirect_stderr(io.StringIO()) as err,
        ThreadPoolExecutor(max_workers=1) as executor,
    ):
        future = executor.submit(session.check_output, [str(printed), "compiled"])
        processes.wait_for(1)
        print("out")
        print("err", file=sys.stderr)
        printed.touch()
        code, output, error, _ = future.result()
    assert (code, output, error) == (0, "compiled\n", None)
    assert out.getvalue() == "out\n"
    assert err.getvalue() == "err\n"


def test_unicode_output(tmp_path: Path) -> None:
    """The output does not depend on the encoding of the terminal."""
    specification = tmp_path / "spé∀.vcl"
    specification.write_text("p : Bool\np = foo", encoding="utf-8")
    code, _, err, _ = session.check_output(["typecheck", "-s", str(specification)])
    assert code != 0
    assert err is not None and "spé∀.vcl" in err


@pytest.mark.parametrize("same_cache", [True, False])  # type: ignore[untyped-decorator]
def test_compile_concurrently(tmp_path: Path, same_cache: bool) -> None:
    """
    A specification can be compiled at once into different caches, and into
    the same one, in which case they wait for each other.
    """

    def compile_into(name: str) -> List[Path]:
        return _files(compile_search(SPEC, tmp_path / name).folder)

    expected = compile_into("expected")
    names = ["cache"] * 4 if same_cache else list("0123")
    with ThreadPoolExecutor(max_workers=4) as executor:
        list(executor.map(lambda name: compile_search(SPEC, tmp_path / name), names))
    assert expected
    assert [_files(tmp_path / name) for name in names] == [expected] * 4


################################################################################
# Cancellation


def test_cancel_compile_search(monkeypatch: pytest.MonkeyPatch, tmp_path: Path) -> None:
    make_compiler_endless(monkeypatch, tmp_path)
    processes = record_compiler_processes(monkeypatch)
    cancellation = Cancellation()

    async def main() -> None:
        task = asyncio.create_task(
            asyncio.to_thread(
                compile_search, SPEC, tmp_path / "cache", cancellation=cancellation
            )
        )
        await asyncio.to_thread(processes.wait_for, 1)
        cancellation.cancel()
        with pytest.raises(Cancelled):
            await asyncio.wait_for(task, 10)

    asyncio.run(main())
    assert processes.all_stopped()


def test_cancel_compile_queries(
    test_solver: TestSolver, monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    make_compiler_endless(monkeypatch, tmp_path)
    processes = record_compiler_processes(monkeypatch)
    cancellation = Cancellation()
    with ThreadPoolExecutor(max_workers=1) as executor:
        future = executor.submit(
            compile_queries,
            SPEC,
            tmp_path / "cache",
            solver=test_solver.executable,
            backend=ONNXReferenceBackend(),
            networks={"controller": FAKE_NETWORK},
            cancellation=cancellation,
        )
        processes.wait_for(1)
        cancellation.cancel()
        with pytest.raises(Cancelled):
            future.result(10)
    assert processes.all_stopped()


def test_already_cancelled(monkeypatch: pytest.MonkeyPatch, tmp_path: Path) -> None:
    processes = record_compiler_processes(monkeypatch)
    cancellation = Cancellation()
    cancellation.cancel()
    with pytest.raises(Cancelled):
        compile_search(SPEC, tmp_path / "cache", cancellation=cancellation)
    assert processes.started == []


def test_cancel_while_waiting_for_cache(
    monkeypatch: pytest.MonkeyPatch, tmp_path: Path
) -> None:
    """
    Only one specification is compiled into a cache at a time, and those that
    are waiting can be cancelled, without affecting the one that is not.
    """
    make_compiler_endless(monkeypatch, tmp_path)
    processes = record_compiler_processes(monkeypatch)
    first, second = Cancellation(), Cancellation()
    with ThreadPoolExecutor(max_workers=2) as executor:
        running = executor.submit(
            compile_search, SPEC, tmp_path / "cache", cancellation=first
        )
        processes.wait_for(1)
        waiting = executor.submit(
            compile_search, SPEC, tmp_path / "cache", cancellation=second
        )
        time.sleep(0.2)
        second.cancel()
        with pytest.raises(Cancelled):
            waiting.result(10)
        assert len(processes.started) == 1
        assert not running.done()
        first.cancel()
        with pytest.raises(Cancelled):
            running.result(10)


@pytest.mark.parametrize("cancel_task", [True, False])  # type: ignore[untyped-decorator]
def test_cancel_run_while_compiling(
    test_solver: TestSolver,
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
    cancel_task: bool,
) -> None:
    """
    Cancelling a run, or the task iterating over it, stops the compiler, before
    the run has produced any events.
    """
    make_compiler_endless(monkeypatch, tmp_path)
    processes = record_compiler_processes(monkeypatch)
    specification = Specification(SPEC, backend="onnx", cache=tmp_path / "cache")
    run = specification.verify(
        solver=test_solver.executable, networks={"controller": FAKE_NETWORK}
    )

    async def collect() -> int:
        return len([event async for event in run])

    async def main() -> None:
        task = asyncio.create_task(collect())
        await asyncio.to_thread(processes.wait_for, 1)
        if cancel_task:
            task.cancel()
            with pytest.raises(asyncio.CancelledError):
                await asyncio.wait_for(task, 10)
        else:
            run.cancel()
            assert await asyncio.wait_for(task, 10) == 0

    asyncio.run(main())
    assert run.cancelled
    assert_soon(processes.all_stopped)


def test_recompile_after_interruption(tmp_path: Path) -> None:
    """
    A cache can be compiled into again if the compiler was killed part way
    through, in which case it contains some files but not the index.
    """
    expected = _files(compile_search(SPEC, tmp_path / "expected").folder)
    folder = tmp_path / "cache"
    compile_search(SPEC, folder)
    Cache(folder).index_path(CacheBackend.SEARCH).unlink()
    assert Cache(folder).is_cache()
    assert not Cache(folder).is_compiled(CacheBackend.SEARCH)
    compile_search(SPEC, folder)
    assert _files(folder) == expected


def test_recompile_cache_without_marker(tmp_path: Path) -> None:
    """Caches compiled by earlier versions of Vehicle can be recompiled."""
    folder = compile_search(SPEC, tmp_path / "cache").folder
    (folder / CACHE_MARKER_FILE_NAME).unlink()
    assert compile_search(SPEC, folder).folder == folder


@pytest.mark.slow  # type: ignore[untyped-decorator]
def test_cancel_at_any_time(tmp_path: Path) -> None:
    """
    Whenever the compiler is killed, the cache can be compiled into again, and
    if it has an index then it is complete.
    """
    folder = tmp_path / "cache"
    start = time.monotonic()
    expected = _files(compile_search(SPEC, folder).folder)
    duration = time.monotonic() - start
    with ThreadPoolExecutor(max_workers=1) as executor:
        for i in range(12):
            cancellation = Cancellation()
            future = executor.submit(
                compile_search, SPEC, folder, cancellation=cancellation
            )
            time.sleep(duration * i / 10)
            cancellation.cancel()
            try:
                future.result(10)
            except Cancelled:
                pass
            if Cache(folder).is_compiled(CacheBackend.SEARCH):
                assert _files(folder) == expected
    assert _files(compile_search(SPEC, folder).folder) == expected


################################################################################
# Ctrl+C


@pytest.mark.slow  # type: ignore[untyped-decorator]
@pytest.mark.skipif(sys.platform == "win32", reason="Uses signals")  # type: ignore[untyped-decorator]
def test_interrupt_compiler(monkeypatch: pytest.MonkeyPatch, tmp_path: Path) -> None:
    """Ctrl+C raises `KeyboardInterrupt` immediately, and stops the compiler."""
    make_compiler_endless(monkeypatch, tmp_path)
    processes = record_compiler_processes(monkeypatch)

    def interrupt() -> None:
        processes.wait_for(1)
        time.sleep(0.2)
        os.kill(os.getpid(), signal.SIGINT)

    with ThreadPoolExecutor(max_workers=1) as executor:
        executor.submit(interrupt)
        with pytest.raises(KeyboardInterrupt):
            compile_search(SPEC, tmp_path / "cache")
    assert processes.all_stopped()


@pytest.mark.slow  # type: ignore[untyped-decorator]
@pytest.mark.skipif(sys.platform == "win32", reason="Uses signals")  # type: ignore[untyped-decorator]
def test_interrupt_command_line() -> None:
    """Ctrl+C stops a command run by the Haskell compiler while it is running."""
    process = subprocess.Popen(
        [sys.executable, "-m", "vehicle_lang", "lsp"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    try:
        # The server only answers once it is running.
        assert process.stdin is not None and process.stdout is not None
        request = (
            b'{"jsonrpc":"2.0","id":1,"method":"initialize","params":'
            b'{"processId":null,"rootUri":null,"capabilities":{}}}'
        )
        process.stdin.write(b"Content-Length: %d\r\n\r\n%s" % (len(request), request))
        process.stdin.flush()
        assert process.stdout.readline().startswith(b"Content-Length")
        process.send_signal(signal.SIGINT)
        assert process.wait(timeout=10) == -signal.SIGINT
    finally:
        process.kill()
        process.communicate()
