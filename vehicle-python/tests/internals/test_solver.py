"""
Tests for running single queries through a VNN-LIB solver, using
`vnnlibTestSolver` to give each answer.
"""

import sys
from fractions import Fraction
from pathlib import Path

import pytest

from vehicle_lang._ast.common import NetworkType, PlainTensor, UniModal
from vehicle_lang.verify._plan import MetaNetwork, NetworkContextInfo
from vehicle_lang.verify._solver import (
    QueryResult,
    Solver,
    SolverAssignmentInvalid,
    SolverFailed,
    SolverReturnedUnknown,
    SolverTimedOut,
    network_arguments,
)

from ..config import PYTHON_TEST_SPECS_PATH
from ..conftest import TestSolver

# Written by hand rather than compiled by Vehicle, so that these tests only
# depend on the solver interface.
QUERY = """\
(vnnlib-version <2.0>)

(declare-network f
  (declare-input f_X real [2])
  (declare-output f_Y real [])
)

(assert (>= f_Y 0.0))
(assert (and (<= 0.0 f_X[0]) (<= f_X[0] 1.0)))
(assert (and (<= 0.0 f_X[1]) (<= f_X[1] 1.0)))
"""

VARIABLES = ["f_X[0]", "f_X[1]", "f_Y"]


def _network_type() -> NetworkType:
    return NetworkType(UniModal(PlainTensor((), (2,))), UniModal(PlainTensor((), ())))


def _meta_network(applications: int = 1) -> MetaNetwork:
    info = NetworkContextInfo(
        str(PYTHON_TEST_SPECS_PATH / "fake.onnx"), _network_type()
    )
    return (("f", info, applications),)


@pytest.fixture  # type: ignore[untyped-decorator]
def query(tmp_path: Path) -> Path:
    file = tmp_path / "query.txt"
    file.write_text(QUERY, encoding="utf-8")
    return file


def _verify(test_solver: TestSolver, query: Path, **rule: object) -> QueryResult:
    test_solver.configure([{"match": query.name, **rule}])
    return Solver(test_solver.executable).verify(query, _meta_network(), VARIABLES)


def test_network_arguments() -> None:
    path = str(PYTHON_TEST_SPECS_PATH / "fake.onnx")
    assert network_arguments(_meta_network(1)) == {"f": path}
    assert network_arguments(_meta_network(3)) == {"f": path, "f_2": path, "f_3": path}


def test_unsat(test_solver: TestSolver, query: Path) -> None:
    assert _verify(test_solver, query, result="unsat") == QueryResult(False)


def test_sat(test_solver: TestSolver, query: Path) -> None:
    result = _verify(
        test_solver,
        query,
        result="sat",
        assignments={"f_X": [0.5, -0.25], "f_Y": [2.0]},
    )
    assert result == QueryResult(
        True,
        {
            "f_X[0]": Fraction(1, 2),
            "f_X[1]": Fraction(-1, 4),
            "f_Y": Fraction(2),
        },
    )


def test_incomplete_assignment(test_solver: TestSolver, query: Path) -> None:
    # `vnnlibTestSolver` refuses to give a partial assignment, so is told
    # exactly what to print instead.
    test_solver.configure(
        [
            {
                "match": query.name,
                "result": "sat",
                "raw_stdout": "sat\nf_X real [2]\n0.5\n1e-3\n",
            }
        ]
    )
    solver = Solver(test_solver.executable)
    with pytest.raises(SolverAssignmentInvalid, match="no values for f_Y"):
        solver.verify(query, _meta_network(), VARIABLES)
    # Variables that are not needed may be left out.
    result = solver.verify(query, _meta_network(), VARIABLES[:2])
    assert result.assignment == {"f_X[0]": Fraction(1, 2), "f_X[1]": Fraction(1, 1000)}


def test_invalid_value(test_solver: TestSolver, query: Path) -> None:
    test_solver.configure(
        [
            {
                "match": query.name,
                "result": "sat",
                "raw_stdout": "sat\nf_X real [2]\n0.5\nnan\nf_Y real []\n1\n",
            }
        ]
    )
    with pytest.raises(SolverAssignmentInvalid, match="'nan' for f_X\\[1\\]"):
        Solver(test_solver.executable).verify(query, _meta_network(), VARIABLES)


def test_timed_out(test_solver: TestSolver, query: Path) -> None:
    with pytest.raises(SolverTimedOut, match="timed out"):
        _verify(test_solver, query, result="timed-out")


def test_timeout_is_passed_to_solver(test_solver: TestSolver, query: Path) -> None:
    test_solver.configure(
        [{"match": query.name, "result": "unsat", "delay_seconds": 2}]
    )
    with pytest.raises(SolverTimedOut) as info:
        Solver(test_solver.executable, timeout=1).verify(
            query, _meta_network(), VARIABLES
        )
    assert info.value.command[-2:] == ("--timeout", "1")


def test_unknown(test_solver: TestSolver, query: Path) -> None:
    with pytest.raises(SolverReturnedUnknown, match="could not decide"):
        _verify(test_solver, query, result="unknown")


def test_exit_code(test_solver: TestSolver, query: Path) -> None:
    with pytest.raises(SolverFailed) as info:
        _verify(test_solver, query, result="unsat", exit_code=3, stderr="out of cheese")
    assert info.value.kind == "exit"
    message = str(info.value)
    assert "exit code 3" in message
    assert "out of cheese" in message
    # The command is given so that the failure can be reproduced.
    assert f"verify {query} --network f=" in message


@pytest.mark.skipif(
    sys.platform == "win32", reason="Processes are not killed by signals on Windows"
)  # type: ignore[untyped-decorator]
def test_crash(test_solver: TestSolver, query: Path) -> None:
    with pytest.raises(SolverFailed, match="was killed by the signal") as info:
        _verify(test_solver, query, result="unsat", crash=True)
    assert info.value.kind == "signal"


def test_malformed_output(test_solver: TestSolver, query: Path) -> None:
    with pytest.raises(SolverFailed, match="could not be understood") as info:
        _verify(test_solver, query, result="unsat", raw_stdout="maybe\n")
    assert info.value.kind == "malformed"


def test_launch_failure(tmp_path: Path, query: Path) -> None:
    solver = Solver(str(tmp_path / "missing-solver"))
    with pytest.raises(SolverFailed, match="could not be run") as info:
        solver.verify(query, _meta_network(), VARIABLES)
    assert info.value.kind == "launch"
