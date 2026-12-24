"""
Tests for running queries through the vibecheck solver, using
`vnnlibTestSolver` to give the same output and exit codes as vibecheck.
"""

from fractions import Fraction
from pathlib import Path

import pytest
from vehicle_lang.verification._solver import (
    QueryResult,
    Satisfiable,
    SolverAssignmentInvalid,
    SolverFailed,
    SolverTimedOut,
    Unknown,
    Unsatisfiable,
)
from vehicle_lang.verification._solver.vibecheck import VibecheckSolver
from vehicle_lang.verification._solver.vnnlib import VNNLibSolver
from vehicle_lang.verification._verify import make_solver

from ..helpers.solvers import QUERY_VARIABLES, TestSolver, meta_network

SAT_OUTPUT = "sat\nf_X real [2]\n0.5\n-1e-3\nf_Y real []\n2\n"

SATISFIABLE = Satisfiable(
    {"f_X[0]": Fraction(1, 2), "f_X[1]": Fraction(-1, 1000), "f_Y": Fraction(2)}
)


def _verify(
    test_solver: TestSolver, query: Path, stdout: str, exit_code: int
) -> QueryResult:
    test_solver.configure(
        [
            {
                "match": query.name,
                "result": "unknown",
                "raw_stdout": stdout,
                "exit_code": exit_code,
            }
        ],
        name="vibecheck",
    )
    solver = make_solver(test_solver.executable)
    assert isinstance(solver, VibecheckSolver)
    return solver.verify(query, meta_network(), QUERY_VARIABLES)


def test_make_solver(test_solver: TestSolver) -> None:
    test_solver.configure([], name="vibecheck")
    assert make_solver(test_solver.executable, 10, ["--flag"]) == VibecheckSolver(
        test_solver.executable, "vibecheck", "1.0.0", 10, ("--flag",)
    )


def test_make_other_solver(test_solver: TestSolver) -> None:
    assert type(make_solver(test_solver.executable)) is VNNLibSolver


# vibecheck currently exits with code 1, and should exit with code 0.
@pytest.mark.parametrize("exit_code", [0, 1])  # type: ignore[untyped-decorator]
def test_answers(test_solver: TestSolver, query: Path, exit_code: int) -> None:
    assert _verify(test_solver, query, SAT_OUTPUT, exit_code) == SATISFIABLE
    assert _verify(test_solver, query, "unknown\n", exit_code) == Unknown()
    with pytest.raises(SolverTimedOut):
        _verify(test_solver, query, "timed-out\n", exit_code)


def test_unsat(test_solver: TestSolver, query: Path) -> None:
    assert _verify(test_solver, query, "unsat\n", 0) == Unsatisfiable()


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "stdout, exit_code",
    [
        pytest.param("", 1, id="crash"),
        pytest.param("unsat\n", 1, id="unsat"),
        pytest.param(SAT_OUTPUT, 2, id="other-exit-code"),
    ],
)
def test_failure(
    test_solver: TestSolver, query: Path, stdout: str, exit_code: int
) -> None:
    with pytest.raises(SolverFailed) as info:
        _verify(test_solver, query, stdout, exit_code)
    assert info.value.kind == "exit"
    assert info.value.exit_code == exit_code


def test_malformed_assignment(test_solver: TestSolver, query: Path) -> None:
    with pytest.raises(SolverFailed, match="on line 2") as info:
        _verify(test_solver, query, "sat\n0.5\n", 1)
    assert info.value.kind == "malformed"


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "stdout, message",
    [
        ("sat\n", "no values for"),
        ("sat\nf_X real [2]\n0.5\n1\n", "no values for f_Y"),
        ("sat\nf_X real [2]\n0.5\nf_Y real []\n1\n", "has 1 values"),
        ("sat\nf_X real [2]\n0.5\nnan\nf_Y real []\n1\n", "'nan' for f_X"),
    ],
)
def test_invalid_assignment(
    test_solver: TestSolver, query: Path, stdout: str, message: str
) -> None:
    with pytest.raises(SolverAssignmentInvalid, match=message):
        _verify(test_solver, query, stdout, 1)
