"""
The program run by the process that `session.check_output` starts to run a
command of the Haskell compiler.

It is run as a script, rather than as a module, as importing `vehicle_lang`
takes several times longer than starting the compiler does.
"""

import sys


def main() -> None:
    # Found in the folder of this script.
    from _binding import (
        _unsafe_vehicle_free,
        _unsafe_vehicle_init,
        _unsafe_vehicle_main,
    )

    _unsafe_vehicle_init(["vehicle"])
    exit_code = _unsafe_vehicle_main(sys.argv[1:])
    _unsafe_vehicle_free()
    sys.exit(exit_code)


if __name__ == "__main__":
    main()
