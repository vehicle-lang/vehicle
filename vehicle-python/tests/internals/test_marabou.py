"""
Tests for running queries through the Marabou solver, using a fake Marabou
that gives the output it is told to.

Support for Marabou is deprecated, and these tests are kept apart so that they
can be removed with it.
"""

import json
import sys
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path
from typing import Any, Dict, List

import pytest
from vehicle_lang.common.compiler._haskell.data import DenseTensor
from vehicle_lang.verification import (
    MultiPropertyFinish,
    MultiPropertyStart,
    NoCounterexampleExists,
    PropertyAddress,
    PropertyFinish,
    PropertyStart,
    QuantifiedVariableAssignment,
    QueryAddress,
    QueryFinish,
    QuerySkipped,
    QueryStart,
    VerificationFinish,
    VerificationStart,
    Verified,
    WitnessFound,
    verify,
)
from vehicle_lang.verification._marabou import (
    MarabouSolver,
    is_marabou,
    parse_marabou_output,
)
from vehicle_lang.verification._solver import (
    Satisfiable,
    SolverAssignmentInvalid,
    SolverFailed,
    SolverTimedOut,
    Unsatisfiable,
)
from vehicle_lang.verification._verify import make_solver

from ..config import PYTHON_TEST_SPECS_PATH
from .test_vnnlib import _meta_network

pytestmark = pytest.mark.skipif(
    sys.platform == "win32", reason="The fake Marabou is run as a script"
)

COMMAND = ("Marabou", "net.onnx", "query.txt")

SAT_OUTPUT = """\
Some logging
sat
Input assignment:
\tx0 = 0.5
\tx1 = -1e-3

Output:
\ty0 = 2
"""

# Records its arguments in `calls.jsonl`, and answers as told by the entry in
# `answers.json` for the name of the query file, or else by the entry `*`.
FAKE_MARABOU = """\
import json, os, signal, sys
from pathlib import Path

folder = Path(__file__).parent
with open(folder / "calls.jsonl", "a") as calls:
    calls.write(json.dumps(sys.argv[1:]) + "\\n")
answers = json.loads((folder / "answers.json").read_text())
answer = answers.get(Path(sys.argv[2]).name, answers.get("*"))
if answer.get("signal"):
    os.kill(os.getpid(), signal.SIGKILL)
sys.stdout.write(answer.get("stdout", ""))
sys.stderr.write(answer.get("stderr", ""))
sys.exit(answer.get("exit_code", 0))
"""


@dataclass
class FakeMarabou:
    executable: str
    folder: Path

    def answer(self, answers: Dict[str, Dict[str, Any]]) -> None:
        """Sets the answers, keyed by the name of the query file or `*`."""
        (self.folder / "answers.json").write_text(json.dumps(answers))

    def calls(self) -> List[List[str]]:
        """The arguments that the fake Marabou has been run with."""
        lines = (self.folder / "calls.jsonl").read_text().splitlines()
        return [json.loads(line) for line in lines]

    def solver(self, **kwargs: Any) -> MarabouSolver:
        return MarabouSolver(self.executable, "Marabou", "2.0", **kwargs)


@pytest.fixture  # type: ignore[untyped-decorator]
def marabou(tmp_path: Path) -> FakeMarabou:
    folder = tmp_path / "marabou"
    folder.mkdir()
    executable = folder / "Marabou"
    executable.write_text(f"#!{sys.executable}\n{FAKE_MARABOU}")
    executable.chmod(0o755)
    fake = FakeMarabou(str(executable), folder)
    fake.answer({"*": {"stdout": "unsat\n"}})
    return fake


@pytest.fixture  # type: ignore[untyped-decorator]
def query(tmp_path: Path) -> Path:
    file = tmp_path / "query.txt"
    file.write_text("y0 >= 0.0\nx0 >= 0.0\nx0 <= 1.0\n")
    return file


VARIABLES = ["x0", "x1", "y0"]


################################################################################
# Parsing the output


def test_unsat() -> None:
    assert parse_marabou_output("unsat\n", COMMAND) == Unsatisfiable()


def test_timeout() -> None:
    with pytest.raises(SolverTimedOut):
        parse_marabou_output("Timeout\n", COMMAND)


def test_sat() -> None:
    assert parse_marabou_output(SAT_OUTPUT, COMMAND) == Satisfiable(
        {"x0": Fraction(1, 2), "x1": Fraction(-1, 1000), "y0": Fraction(2)},
    )


@pytest.mark.parametrize(
    "output, message",
    [
        ("maybe\n", "Cannot find 'sat'"),
        ("sat\nx0 = 1\n", "Could not find strings"),
        ("sat\nInput assignment:\nx0 = 1 = 2\nOutput:\n", "Could not split"),
    ],
)  # type: ignore[untyped-decorator]
def test_malformed(output: str, message: str) -> None:
    with pytest.raises(SolverFailed, match=message) as info:
        parse_marabou_output(output, COMMAND)
    assert info.value.kind == "malformed"


def test_invalid_value() -> None:
    output = "sat\nInput assignment:\nx0 = nan\nOutput:\n"
    with pytest.raises(SolverAssignmentInvalid, match="'nan' for x0"):
        parse_marabou_output(output, COMMAND)


################################################################################
# Running Marabou


def test_is_marabou() -> None:
    assert is_marabou("/opt/Marabou/build/Marabou")
    assert is_marabou("Marabou.exe")
    assert not is_marabou("/opt/Marabou/build/vnnlibSolver")


def test_make_solver(marabou: FakeMarabou) -> None:
    with pytest.warns(FutureWarning, match="Marabou solver is deprecated"):
        solver = make_solver(marabou.executable, 10, ["--verbosity", "0"])
    assert solver == marabou.solver(timeout=10, solver_args=("--verbosity", "0"))


def test_command(marabou: FakeMarabou, query: Path) -> None:
    solver = marabou.solver(timeout=10, solver_args=("--verbosity", "0"))
    assert solver.verify(query, _meta_network(), VARIABLES) == Unsatisfiable()
    network = _meta_network()[0][1].networkFilepath
    assert marabou.calls() == [
        [network, str(query), "--timeout", "10", "--verbosity", "0"]
    ]


def test_verify_sat(marabou: FakeMarabou, query: Path) -> None:
    marabou.answer({"*": {"stdout": SAT_OUTPUT}})
    result = marabou.solver().verify(query, _meta_network(), VARIABLES)
    assert isinstance(result, Satisfiable) and result.assignment["y0"] == 2


def test_incomplete_assignment(marabou: FakeMarabou, query: Path) -> None:
    marabou.answer({"*": {"stdout": SAT_OUTPUT}})
    with pytest.raises(SolverAssignmentInvalid, match="no values for x2"):
        marabou.solver().verify(query, _meta_network(), [*VARIABLES, "x2"])


def test_exit_code(marabou: FakeMarabou, query: Path) -> None:
    marabou.answer({"*": {"exit_code": 3, "stderr": "out of cheese"}})
    with pytest.raises(SolverFailed) as info:
        marabou.solver().verify(query, _meta_network(), VARIABLES)
    assert info.value.kind == "exit"
    message = str(info.value)
    assert "exit code 3" in message
    assert "out of cheese" in message
    assert f"Marabou {_meta_network()[0][1].networkFilepath} {query}" in message


def test_crash(marabou: FakeMarabou, query: Path) -> None:
    marabou.answer({"*": {"signal": True}})
    with pytest.raises(SolverFailed, match="killed by the signal SIGKILL") as info:
        marabou.solver().verify(query, _meta_network(), VARIABLES)
    assert info.value.kind == "signal"


def test_launch_failure(tmp_path: Path, query: Path) -> None:
    solver = MarabouSolver(str(tmp_path / "Marabou"), "Marabou", "2.0")
    with pytest.raises(SolverFailed, match="could not be run") as info:
        solver.verify(query, _meta_network(), VARIABLES)
    assert info.value.kind == "launch"


def test_multiple_network_applications(marabou: FakeMarabou, query: Path) -> None:
    with pytest.raises(SolverFailed, match="applies networks 2 times"):
        marabou.solver().verify(query, _meta_network(2), VARIABLES)
    assert not (marabou.folder / "calls.jsonl").exists()


################################################################################
# Verifying a specification


def test_verify_specification(marabou: FakeMarabou, tmp_path: Path) -> None:
    # As in `test_verify`, `p!0` holds if its first query is satisfiable,
    # and `p!1` holds if its only query is not.
    marabou.answer(
        {
            "p-0-query1.txt": {
                "stdout": "sat\nInput assignment:\nx0 = 0.5\nOutput:\ny0 = 0.25\n"
            },
            "*": {"stdout": "unsat\n"},
        }
    )
    spec = PYTHON_TEST_SPECS_PATH / "test_multiproperty.vcl"
    with pytest.warns(FutureWarning):
        events = list(
            verify(
                spec,
                marabou.executable,
                networks={"f": PYTHON_TEST_SPECS_PATH / "fake.onnx"},
                cache=tmp_path / "cache",
            )
        )
    p0 = PropertyAddress("p", (0,))
    p1 = PropertyAddress("p", (1,))
    witness = WitnessFound(
        QueryAddress(1, p0),
        {"x": QuantifiedVariableAssignment("Real", DenseTensor((), (Fraction(1, 2),)))},
    )
    no_counterexample = NoCounterexampleExists((QueryAddress(1, p1),), ("x",))
    assert events == [
        VerificationStart(),
        MultiPropertyStart("p"),
        PropertyStart(p0, 2),
        QueryStart(QueryAddress(1, p0)),
        QueryFinish(
            QueryAddress(1, p0), True, {"x0": Fraction(1, 2), "y0": Fraction(1, 4)}
        ),
        QuerySkipped(QueryAddress(2, p0)),
        PropertyFinish(p0, Verified((witness,))),
        PropertyStart(p1, 1),
        QueryStart(QueryAddress(1, p1)),
        QueryFinish(QueryAddress(1, p1), False),
        PropertyFinish(p1, Verified((no_counterexample,))),
        MultiPropertyFinish("p"),
        VerificationFinish(),
    ]
    # The queries are compiled to Marabou's query format.
    queries = [Path(call[1]) for call in marabou.calls()]
    assert [q.name for q in queries] == ["p-0-query1.txt", "p-1-query1.txt"]
    assert "x0 <= 1.0" in queries[0].read_text()
