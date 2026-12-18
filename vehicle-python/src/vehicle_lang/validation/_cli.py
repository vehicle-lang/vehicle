"""
The `vehicle validate` command, which checks whether the properties in a
verification cache have been verified and whether that verification still
holds, using the Python implementation.

It is run by `vehicle_lang.__main__`. Its text output is read by the Agda and
Rocq libraries, which accept a proof if it contains `Status: verified`, and
the Rocq library also requires the exit code to be 0. The output is therefore
the same as that of the Haskell implementation it replaced.
"""

import argparse
import sys
from typing import Sequence

from ..common._cli import VehicleArgumentParser
from ..common._integrity import ResourceIntegrityError
from ..common.compiler.error import VehicleError
from ._validate import validate


def _parser() -> argparse.ArgumentParser:
    parser = VehicleArgumentParser(
        prog="vehicle validate",
        description="Validate a verification result to check whether it still holds.",
    )
    parser.add_argument(
        "-c",
        "--cache",
        metavar="DIRECTORY",
        required=True,
        help=(
            "The location of the verification cache to validate. This is the "
            "folder generated via the `vehicle verify` command."
        ),
    )
    return parser


def main(args: Sequence[str]) -> int:
    """
    Runs `vehicle validate` with the arguments given, without the `validate`
    itself, and returns the exit code.

    The exit code is 0 whenever the cache can be read, whether or not the
    properties are verified, as the status is given by the output.
    """
    options = _parser().parse_args(args)
    integrity_error = None
    try:
        verified = validate(options.cache)
    except ResourceIntegrityError as e:
        integrity_error = e
    except VehicleError as e:
        sys.stderr.write(f"{e}\n")
        return 1

    if integrity_error is not None:
        sys.stdout.write(f"Status: unknown\n\n{integrity_error}\n")
    else:
        sys.stdout.write(f"Status: {'verified' if verified else 'unverified'}\n")
    return 0
