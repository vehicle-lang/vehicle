import json
import sys
from typing import List, Optional, Sequence

from typing_extensions import TypeAlias

from .._ast._decode import DecodeError, decode
from ..error import VehicleInternalError, VehicleUserError
from ._session import Session


def check_call(args: Sequence[str]) -> int:
    """
    Execute a Vehicle command and return its exit code.

    :param args: The command-line arguments to pass to Vehicle.
    :return: The exit code of the Vehicle command.
    """
    return Session().__enter__().check_call(args)


# The exit code, standard output, standard error and logs of a Vehicle command.
CommandOutput: TypeAlias = tuple[int, Optional[str], Optional[str], Optional[str]]


def check_output(
    args: Sequence[str],
) -> CommandOutput:
    """
    Execute a Vehicle command and capture its output.

    :param args: The command-line arguments to pass to Vehicle.
    :return: A tuple of (exit_code, stdout, stderr, log_file_content).
    """
    return Session().__enter__().check_output(args)


def execute_command(
    args: Sequence[str],
) -> Optional[str]:
    """
    Execute a Vehicle command and return its output.

    Any warnings produced by Vehicle are printed to stderr.

    :param args: The command-line arguments to pass to Vehicle.
    :return: The output of the Vehicle command, or None if it failed.
    :raises VehicleInternalError: If the Vehicle command fails to execute.
    :raises VehicleUserError: If the Vehicle command executes but returns a non-zero exit code, indicating a user error in the specification.
    """
    return output_or_raise(check_output(args))


def output_or_raise(output: CommandOutput) -> Optional[str]:
    """
    The output of a Vehicle command run by `check_output`, as returned by
    `execute_command`, printing its warnings and raising its errors.

    :param output: The result of `check_output`.
    :raises VehicleInternalError: If the Vehicle command fails to execute.
    :raises VehicleUserError: If the Vehicle command returned a non-zero exit code.
    """
    exit_code, out, err, log = output

    if log is not None:
        print(log, file=sys.stderr)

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
