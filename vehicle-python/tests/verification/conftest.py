"""
Fixtures for the tests of verification, which pytest makes available to every
test in this folder without them being imported.
"""

from pathlib import Path

import pytest

from ..helpers.solvers import QUERY


@pytest.fixture  # type: ignore[untyped-decorator]
def query(tmp_path: Path) -> Path:
    """The file of `QUERY`."""
    file = tmp_path / "query.txt"
    file.write_text(QUERY, encoding="utf-8")
    return file
