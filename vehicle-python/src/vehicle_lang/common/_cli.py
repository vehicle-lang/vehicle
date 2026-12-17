"""
Shared by the commands that are implemented in Python, i.e. `vehicle verify`
and `vehicle validate`.
"""

import argparse
import sys
from typing import NoReturn


class VehicleArgumentParser(argparse.ArgumentParser):
    """Parses the arguments of a command, reporting errors as Vehicle does."""

    def error(self, message: str) -> NoReturn:
        # Vehicle exits with code 1 when its arguments cannot be parsed.
        self.print_usage(sys.stderr)
        self.exit(1, f"{self.prog}: error: {message}\n")
