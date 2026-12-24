import signal
import sys
from typing import Optional, Sequence

import vehicle_lang.common.compiler.bindings.session

# The global options of Vehicle that take a value, which may be given either
# as the next argument or after an `=`.
_GLOBAL_OPTIONS_WITH_VALUES = ("--redirect-logs", "--logging", "--loggingPass")


def find_command(args: Sequence[str]) -> Optional[int]:
    """
    The position of the command, e.g. `verify`, in Vehicle's arguments, which
    is the first argument that is neither an option nor the value of one.
    Only the global options can come before the command.
    """
    skip = False
    for index, arg in enumerate(args):
        if skip:
            skip = False
        elif arg in _GLOBAL_OPTIONS_WITH_VALUES:
            skip = True
        elif not arg.startswith("-"):
            return index
    return None


def main() -> None:
    args = sys.argv[1:]
    # `vehicle verify` and `vehicle validate` are implemented in Python, and
    # every other command is passed through to the Haskell compiler.
    command = find_command(args)
    if command is not None:
        rest = [*args[:command], *args[command + 1 :]]
        if args[command] == "verify":
            from vehicle_lang.verification._cli import main as verify_main

            exit(verify_main(rest))
        if args[command] == "validate":
            from vehicle_lang.validation._cli import main as validate_main

            exit(validate_main(rest))
    # Ctrl+C stops this process immediately, as Python would only raise
    # `KeyboardInterrupt` once the Haskell compiler had finished.
    signal.signal(signal.SIGINT, signal.SIG_DFL)
    exit(vehicle_lang.common.compiler.bindings.session.check_call(args))


if __name__ == "__main__":
    main()
