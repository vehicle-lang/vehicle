"""Vehicle language Python bindings."""

from .common.compiler._haskell.error import VehicleUserError
from .common.compiler.error import VehicleError, VehicleInternalError

VERSION: str = "0.30.0"

__all__ = [
    "VERSION",
    "VehicleError",
    "VehicleInternalError",
    "VehicleUserError",
]
