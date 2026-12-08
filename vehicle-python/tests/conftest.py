"""
Shared pytest fixtures, which pytest makes available to every test in this
folder and its subfolders without them being imported.

It provides the `test_solver` fixture, which gives the tests of verification
a solver whose answers they control. The solver is `vnnlibTestSolver`, from the
`vnnlib-test-solver` package in the `test` extra, which implements the VNN-LIB 2
solver interface but, instead of solving each query, answers it according to
rules in a configuration file, e.g. returning `sat` with a given assignment,
timing out, or failing with an exit code. Each test gets its own configuration
file, named by the `VNNLIB_TEST_SOLVER_CONFIG` environment variable, which the
test fills in with `TestSolver.configure`.
"""

import json
import shutil
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Dict, List

import pytest


def _toml_value(value: Any) -> str:
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, (int, float)):
        return repr(value)
    if isinstance(value, str):
        # A JSON string is also a TOML basic string.
        return json.dumps(value)
    if isinstance(value, list):
        return "[" + ", ".join(_toml_value(v) for v in value) + "]"
    if isinstance(value, dict):
        entries = (f"{json.dumps(k)} = {_toml_value(v)}" for k, v in value.items())
        return "{ " + ", ".join(entries) + " }"
    raise TypeError(f"cannot write {value!r} as TOML")


@dataclass
class TestSolver:
    """
    The solver `vnnlibTestSolver`, which answers each query as told by the
    rules in its configuration file. Each rule is matched against the name of
    the query file, and the first that matches is used.
    """

    # Stops pytest from collecting this class as a test.
    __test__ = False

    executable: str
    config: Path

    def configure(self, rules: List[Dict[str, Any]]) -> None:
        """
        Sets the rules, each a dictionary with the keys of a `[[rules]]` entry,
        e.g. `{"match": "p-query1.txt", "result": "unsat"}`.
        """
        lines = ["[solver]", 'name = "vnnlibTestSolver"', 'version = "1.0.0"']
        for rule in rules:
            lines.extend(["", "[[rules]]"])
            lines.extend(f"{key} = {_toml_value(v)}" for key, v in rule.items())
        self.config.write_text("\n".join(lines) + "\n", encoding="utf-8")


@pytest.fixture  # type: ignore[untyped-decorator]
def test_solver(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> TestSolver:
    executable = shutil.which("vnnlibTestSolver", path=str(Path(sys.executable).parent))
    if executable is None:
        executable = shutil.which("vnnlibTestSolver")
    assert executable is not None, "vnnlibTestSolver is not installed"
    config = tmp_path / "vnnlibTestSolver.toml"
    monkeypatch.setenv("VNNLIB_TEST_SOLVER_CONFIG", str(config))
    solver = TestSolver(executable, config)
    solver.configure([])
    return solver
