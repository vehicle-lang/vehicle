"""
The errors output when a command fails, i.e. the type `VehicleUserError` in the
Haskell module `Vehicle.Compile.Error`.
"""

from dataclasses import dataclass
from typing import Optional

from ..error import VehicleError
from .decode import haskell
from .provenance import Provenance


@haskell
@dataclass(eq=False)
class VehicleUserError(VehicleError):
    """
    An error indicating a problem in the Vehicle specification encountered during compilation.
    """

    provenance: Optional[Provenance]
    problem: str
    fix: Optional[str]

    def __str__(self) -> str:
        """The error, written as it is by Vehicle when it is not run with `--json`."""
        location = f" in {self.provenance}" if self.provenance else ""
        fix = f"\nFix: {self.fix}" if self.fix else ""
        return f"Error{location}: {self.problem}{fix}"
