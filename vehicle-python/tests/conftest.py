"""
Fixtures shared by the tests in more than one folder, which pytest makes
available to every test without them being imported, and the skipping of the
tests whose dependencies are not installed.
"""

import shutil
import sys
from importlib.util import find_spec
from pathlib import Path

import pytest

from .helpers.frameworks import FRAMEWORKS, Framework
from .helpers.solvers import TestSolver

# The modules needed by the tests with each mark, which are registered in
# `pyproject.toml`.
REQUIRED_MODULES = {
    "requires_torch": "torch",
    "requires_tensorflow": "tensorflow",
}


def pytest_runtest_setup(item: pytest.Item) -> None:
    for mark, module in REQUIRED_MODULES.items():
        if item.get_closest_marker(mark) and find_spec(module) is None:
            pytest.skip(f"{module} is not installed")


@pytest.fixture(  # type: ignore[untyped-decorator]
    params=[pytest.param(name, marks=mark) for name, (_, mark) in FRAMEWORKS.items()]
)
def framework(request: pytest.FixtureRequest) -> Framework:
    """Each machine learning framework in turn, if it is installed."""
    framework, _ = FRAMEWORKS[request.param]
    return framework()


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
