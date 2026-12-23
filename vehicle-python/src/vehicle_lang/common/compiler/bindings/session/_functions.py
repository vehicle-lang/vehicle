import json
import sys
from contextlib import contextmanager
from contextvars import ContextVar
from dataclasses import dataclass
from pathlib import Path
from typing import Iterator, List, Optional, Sequence

from ..._haskell.decode import DecodeError, decode
from ..._haskell.error import VehicleUserError
from ...error import VehicleInternalError
from ._session import Session


def check_call(args: Sequence[str]) -> int:
    """
    Execute a Vehicle command and return its exit code.

    :param args: The command-line arguments to pass to Vehicle.
    :return: The exit code of the Vehicle command.
    """
    return Session().__enter__().check_call(args)


def check_output(
    args: Sequence[str],
) -> tuple[int, Optional[str], Optional[str], Optional[str]]:
    """
    Execute a Vehicle command and capture its output.

    :param args: The command-line arguments to pass to Vehicle.
    :return: A tuple of (exit_code, stdout, stderr, log_file_content).
    """
    return Session().__enter__().check_output(args)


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
) -> Optional[str]:
    """
    Execute a Vehicle command and return its output.

    Vehicle's logs, including its warnings, are printed to stderr, or written
    to the log file of the `global_options` that are in use.

    :param args: The command-line arguments to pass to Vehicle.
    :return: The output of the Vehicle command, or None if it failed.
    :raises VehicleInternalError: If the Vehicle command fails to execute.
    :raises VehicleUserError: If the Vehicle command executes but returns a non-zero exit code, indicating a user error in the specification.
    """
    options = _GLOBAL_OPTIONS.get()
    exit_code, out, err, log = check_output([*options.args(), *args])

    if log is not None:
        options.write_log(log)

    if exit_code != 0:
        if err is None:
            raise VehicleInternalError("Vehicle command failed with no error message")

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
