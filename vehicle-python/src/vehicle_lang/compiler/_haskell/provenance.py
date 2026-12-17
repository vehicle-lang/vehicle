"""Locations in a specification, i.e. the Haskell module `Vehicle.Data.AST.Provenance`."""

from dataclasses import dataclass

from .decode import haskell


@haskell
@dataclass(frozen=True)
class Provenance:
    lineno: int
    col_offset: int
    end_lineno: int
    end_col_offset: int

    def __str__(self) -> str:
        if self.lineno == self.end_lineno:
            return f"Line {self.lineno}:{self.col_offset}-{self.end_col_offset}"
        return f"Lines {self.lineno}:{self.col_offset}-{self.end_lineno}:{self.end_col_offset}"


MISSING: Provenance = Provenance(0, 0, 0, 0)
