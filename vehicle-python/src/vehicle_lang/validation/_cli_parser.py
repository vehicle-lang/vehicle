"""The parsing of the arguments of the `vehicle validate` command."""

import argparse

from ..common._cli import VehicleArgumentParser


def parser() -> argparse.ArgumentParser:
    """The parser of the arguments of `vehicle validate`, without the `validate` itself."""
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
