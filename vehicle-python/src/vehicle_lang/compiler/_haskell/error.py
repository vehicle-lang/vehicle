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
        location = f" at {self.provenance}" if self.provenance else ""
        fix_suggestion = f" Suggested fix: {self.fix}" if self.fix else ""
        return f"Error{location}: {self.problem}.{fix_suggestion}"
