"""Searching specifications that have not yet been compiled for search."""

from pathlib import Path
from typing import Any

from vehicle_lang.common import DifferentiableLogic, DL2DifferentiableLogic
from vehicle_lang.common.progress import Run
from vehicle_lang.searching import compile_search, search


def compile_and_search(
    specification: Path,
    cache: Path,
    *,
    logic: DifferentiableLogic = DL2DifferentiableLogic(),
    **kwargs: Any,
) -> Run:
    """
    Compiles the specification for search into the cache, and returns the run
    of searching it, given the arguments of `search`.
    """
    compiled = compile_search(specification, cache, logic=logic)
    return search(compiled, **kwargs)
