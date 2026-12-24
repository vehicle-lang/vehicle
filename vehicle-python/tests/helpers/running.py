"""Doing something while the compiler is running in another thread."""

import subprocess
import time
from pathlib import Path
from typing import Any, Callable, List

import pytest
from vehicle_lang.common import _process
from vehicle_lang.common.compiler.bindings import _command
from vehicle_lang.common.compiler.bindings.session import _functions


class CompilerProcesses:
    """The processes that have been started to run the compiler."""

    def __init__(self) -> None:
        self.started: List["subprocess.Popen[Any]"] = []

    def wait_for(self, count: int) -> None:
        """Waits until this many processes have been started in total."""
        deadline = time.monotonic() + 20
        while len(self.started) < count:
            assert time.monotonic() < deadline, "the compiler was not started"
            time.sleep(0.005)

    def all_stopped(self) -> bool:
        return all(process.returncode is not None for process in self.started)


def record_compiler_processes(monkeypatch: pytest.MonkeyPatch) -> CompilerProcesses:
    """Records each process that is started to run the compiler."""
    processes = CompilerProcesses()

    def start(*args: Any, **kwargs: Any) -> "subprocess.Popen[Any]":
        process = _process.start_process(*args, **kwargs)
        processes.started.append(process)
        return process

    monkeypatch.setattr(_functions, "start_process", start)
    return processes


# A program that never finishes, run in place of the compiler, so that whether
# it is still running does not depend on the time taken to compile.
_ENDLESS_COMMAND = "import time\nwhile True: time.sleep(1)\n"


def make_compiler_endless(monkeypatch: pytest.MonkeyPatch, folder: Path) -> None:
    """Replaces the compiler by one that never finishes."""
    file = folder / "endless.py"
    file.write_text(_ENDLESS_COMMAND, encoding="utf-8")
    monkeypatch.setattr(_command, "__file__", str(file))


def assert_soon(condition: Callable[[], bool]) -> None:
    """Checks that the condition becomes true within a few seconds."""
    deadline = time.monotonic() + 10
    while not condition():
        assert time.monotonic() < deadline
        time.sleep(0.01)
