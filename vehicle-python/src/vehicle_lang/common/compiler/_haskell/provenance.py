"""Locations in a specification, i.e. the Haskell module `Vehicle.Data.AST.Provenance`."""

from dataclasses import dataclass
from pathlib import PurePath
from typing import TypedDict

from .decode import haskell


class AstLocation(TypedDict):
    """The location of a node of a Python `ast`, as its keyword arguments."""

    lineno: int
    col_offset: int
    end_lineno: int
    end_col_offset: int


@haskell
@dataclass(frozen=True)
class Provenance:
    lineno: int
    col_offset: int
    end_lineno: int
    end_col_offset: int
    # The file containing the location, which may be a module imported by the
    # specification rather than the specification itself.
    file: str

    def __str__(self) -> str:
        """The location, written as it is by Vehicle, e.g. in its errors."""
        if self.lineno == self.end_lineno:
            location = (
                f"Line {self.lineno}, Columns {self.col_offset}-{self.end_col_offset}"
            )
        else:
            location = (
                f"Line {self.lineno} Column {self.col_offset} - "
                f"Line {self.end_lineno} Column {self.end_col_offset}"
            )
        return f"file '{PurePath(self.file).name}' at {location}"

    def ast_location(self) -> AstLocation:
        """The location as the keyword arguments of the nodes of a Python `ast`."""
        return AstLocation(
            lineno=self.lineno,
            col_offset=self.col_offset,
            end_lineno=self.end_lineno,
            end_col_offset=self.end_col_offset,
        )


# The provenance of generated code, which has no location in a file, as for
# `noProvenance` in the Haskell implementation.
MISSING: Provenance = Provenance(0, 0, 0, 0, "unknown")
