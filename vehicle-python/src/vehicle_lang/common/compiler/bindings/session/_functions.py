import json
import subprocess
import sys
from contextlib import contextmanager
from contextvars import ContextVar
from dataclasses import dataclass
from pathlib import Path
from typing import Iterator, List, Optional, Sequence

from ...._cancellation import Cancellation
from ...._process import kill_process_group, start_process
from ..._haskell.decode import DecodeError, decode
from ..._haskell.error import VehicleUserError
from ..._utils import temporary_files
from ...error import VehicleInternalError
from .. import _command
from ._session import Session


def check_call(args: Sequence[str]) -> int:
    """
    Execute a Vehicle command in this process, printing its output, and return
    its exit code. It blocks every thread until the command finishes.

    :param args: The command-line arguments to pass to Vehicle.
    :return: The exit code of the Vehicle command.
    """
    return Session().__enter__().check_call(args)


def check_output(
    args: Sequence[str],
    cancellation: Optional[Cancellation] = None,
) -> tuple[int, Optional[str], Optional[str], Optional[str]]:
    """
    Execute a Vehicle command in a new process and capture its output. It may
    be called from any thread, and does not block the others.

    :param args: The command-line arguments to pass to Vehicle.
    :param cancellation: Cancels the command, by killing the process.
    :return: A tuple of (exit_code, stdout, stderr, log_file_content).
    :raises Cancelled: If the command is cancelled.
    """
    cancellation = cancellation or Cancellation()
    cancellation.raise_if_cancelled()
    with temporary_files("log", prefix="vehicle") as (log,):
        # The process does not need any installed packages, so `-S` avoids the
        # time taken to find them.
        process = start_process(
            [
                sys.executable,
                *("-S", "-X", "utf8", _command.__file__),
                f"--redirect-logs={log}",
                *args,
            ],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            encoding="utf-8",
        )

        def kill() -> None:
            if process.returncode is None:
                kill_process_group(process)

        with process:
            try:
                cancellation.register(kill)
                try:
                    out, err = process.communicate()
                finally:
                    cancellation.unregister(kill)
            except BaseException:
                # E.g. cancelled before it was registered, or interrupted by
                # Ctrl+C, in which case `Popen` does not wait for the process.
                kill()
                process.wait()
                raise
        cancellation.raise_if_cancelled()
        return process.returncode, out or None, err or None, log.read_text()


@dataclass(frozen=True)
class GlobalOptions:
    """The global options of Vehicle, which are given before the command."""

    # Whether to suppress Vehicle's warnings.
    no_warnings: bool = False
    # The level of detail in Vehicle's logs.
    logging: Optional[str] = None
    # The compiler pass that logging is enabled for.
    logging_pass: Optional[str] = None
    # The file that Vehicle's logs, including its warnings, are appended to,
    # rather than being printed to stderr.
    log_file: Optional[Path] = None

    def args(self) -> List[str]:
        """
        The options as arguments to Vehicle, other than `log_file`, as the logs
        are always redirected to a file so that they can be captured.
        """
        args: List[str] = []
        if self.no_warnings:
            args.append("--no-warnings")
        if self.logging is not None:
            args.append(f"--logging={self.logging}")
        if self.logging_pass is not None:
            args.append(f"--loggingPass={self.logging_pass}")
        return args

    def write_log(self, log: str) -> None:
        """Writes Vehicle's logs to the log file, or else to stderr."""
        if self.log_file is None:
            print(log, file=sys.stderr)
        else:
            with self.log_file.open("a", encoding="utf-8") as file:
                file.write(log)


# The global options of Vehicle that are used by every command run by
# `execute_command` in the current context.
_GLOBAL_OPTIONS: ContextVar[GlobalOptions] = ContextVar(
    "vehicle_global_options", default=GlobalOptions()
)


@contextmanager
def global_options(options: GlobalOptions) -> Iterator[None]:
    """
    Uses the global options of Vehicle for every command run by
    `execute_command` in the context, e.g. by the command-line interfaces
    implemented in Python. They apply only to the current thread, and to tasks
    started from it, e.g. by `asyncio.to_thread`.
    """
    token = _GLOBAL_OPTIONS.set(options)
    try:
        yield
    finally:
        _GLOBAL_OPTIONS.reset(token)


def execute_command(
    args: Sequence[str],
    cancellation: Optional[Cancellation] = None,
) -> Optional[str]:
    """
    Execute a Vehicle command in a new process and return its output.

    Vehicle's logs, including its warnings, are printed to stderr, or written
    to the log file of the `global_options` that are in use.

    :param args: The command-line arguments to pass to Vehicle.
    :param cancellation: Cancels the command.
    :return: The output of the Vehicle command, or None if it failed.
    :raises Cancelled: If the command is cancelled.
    :raises VehicleInternalError: If the Vehicle command fails to execute.
    :raises VehicleUserError: If the Vehicle command executes but returns a non-zero exit code, indicating a user error in the specification.
    """
    options = _GLOBAL_OPTIONS.get()
    exit_code, out, err, log = check_output([*options.args(), *args], cancellation)

    if log is not None:
        options.write_log(log)

    if exit_code != 0:
        if err is None:
            raise VehicleInternalError(
                f"Vehicle command failed with no error message (exit code {exit_code})"
            )

        try:
            raise decode(List[VehicleUserError], json.loads(err))[0]
        except (json.JSONDecodeError, DecodeError):
            raise VehicleInternalError(err)

    return out


def close() -> None:
    """
    Close the Vehicle session and clean up the Haskell RTS.
    """
    Session().close()


def open(rts_args: Optional[Sequence[str]] = None) -> None:
    """
    Open a Vehicle session and initialize the Haskell RTS.

    :param rts_args: Optional runtime system arguments to pass to the Haskell RTS.
    """
    Session().open(rts_args)
