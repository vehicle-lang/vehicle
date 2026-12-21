"""
Fixtures for the tests of verification, which pytest makes available to every
test in this folder without them being imported.
"""

import shutil
import sys
from pathlib import Path

import pytest

from ..helpers.solvers import QUERY, TestSolver


@pytest.fixture  # type: ignore[untyped-decorator]
def test_solver(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> TestSolver:
    """
    `vnnlibTestSolver`, with its own configuration file, named by the
    `VNNLIB_TEST_SOLVER_CONFIG` environment variable, which the test fills in
    with `TestSolver.configure`.
    """
    executable = shutil.which("vnnlibTestSolver", path=str(Path(sys.executable).parent))
    if executable is None:
        executable = shutil.which("vnnlibTestSolver")
    assert executable is not None, "vnnlibTestSolver is not installed"
    config = tmp_path / "vnnlibTestSolver.toml"
    monkeypatch.setenv("VNNLIB_TEST_SOLVER_CONFIG", str(config))
    solver = TestSolver(executable, config)
    solver.configure([])
    return solver


@pytest.fixture  # type: ignore[untyped-decorator]
def query(tmp_path: Path) -> Path:
    """The file of `QUERY`."""
    file = tmp_path / "query.txt"
    file.write_text(QUERY, encoding="utf-8")
    return file
