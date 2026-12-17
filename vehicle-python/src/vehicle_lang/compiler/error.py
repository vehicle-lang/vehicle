from dataclasses import dataclass


class VehicleError(Exception):
    pass


# Frozen would reject the `__traceback__` assignment `contextlib` makes when re-raising.
# `eq=False` keeps the identity equality and hashing an exception inherits.
@dataclass(eq=False)
class VehicleInternalError(VehicleError):
    """
    An error indicating a bug in Vehicle itself.
    """

    message: str

    def __str__(self) -> str:
        return f"Vehicle threw an unexpected error: {self.message}"
