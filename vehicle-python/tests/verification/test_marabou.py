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
from vehicle_lang.backend.onnx.reference import ONNXReferenceBackend
from vehicle_lang.common._cancellation import Cancellation
from vehicle_lang.verification import (
    VerificationCache,
    compile_queries,
    verify,
)
from vehicle_lang.verification._solver import (
    Satisfiable,
    SolverAssignmentInvalid,
    SolverFailed,
    SolverTimedOut,
    Unsatisfiable,
)
from vehicle_lang.verification._solver.marabou import (
    MarabouSolver,
    is_marabou,
    parse_marabou_output,
)
from vehicle_lang.verification._verify import make_solver
from vehicle_lang.verification._worker import SolverProcess

from ..helpers.compile import MULTIPROPERTY_SPEC
from ..helpers.networks import HALF_NETWORK
from ..helpers.solvers import QUERY, QUERY_VARIABLES, meta_network, query_name
from ..helpers.verification import multiproperty_events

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
# `answers.json` for the name of the translated query, its file's path relative
# to the cache as given by `query_name`, or else by the entry `*`.
FAKE_MARABOU = """\
import json, os, signal, sys
from pathlib import Path

folder = Path(__file__).parent
with open(folder / "calls.jsonl", "a") as calls:
    calls.write(json.dumps(sys.argv[1:]) + "\\n")
answers = json.loads((folder / "answers.json").read_text())
query = Path(sys.argv[2])
answer = answers.get(f"{query.parent.name}/{query.name}", answers.get("*"))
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
        """Sets the answers, keyed by the name of the query or `*`."""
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
    file = tmp_path / "query1.txt"
    file.write_text(QUERY, encoding="utf-8")
    return file


# The translation of `QUERY`.
TRANSLATED_QUERY = """\
y0 >= 0.0
x0 >= 0.0
x0 <= 1.0
x1 >= 0.0
x1 <= 1.0
"""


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
    assert solver.verify(query, meta_network(), QUERY_VARIABLES) == Unsatisfiable()
    network = meta_network()[0][1].networkFilepath
    translated = query.with_name("query1.marabou.txt")
    assert marabou.calls() == [
        [network, str(translated), "--timeout", "10", "--verbosity", "0"]
    ]
    assert solver.command(query, meta_network()) == (
        marabou.executable,
        *marabou.calls()[0],
    )
    assert translated.read_text(encoding="utf-8") == TRANSLATED_QUERY


def test_verify_sat(marabou: FakeMarabou, query: Path) -> None:
    marabou.answer({"*": {"stdout": SAT_OUTPUT}})
    result = marabou.solver().verify(query, meta_network(), QUERY_VARIABLES)
    # The assignment is to the variables of the original query.
    assert result == Satisfiable(
        {"f_X[0]": Fraction(1, 2), "f_X[1]": Fraction(-1, 1000), "f_Y": Fraction(2)}
    )


def test_incomplete_assignment(marabou: FakeMarabou, query: Path) -> None:
    marabou.answer({"*": {"stdout": SAT_OUTPUT}})
    with pytest.raises(SolverAssignmentInvalid, match="no values for g_X"):
        marabou.solver().verify(query, meta_network(), [*QUERY_VARIABLES, "g_X"])


def test_exit_code(marabou: FakeMarabou, query: Path) -> None:
    marabou.answer({"*": {"exit_code": 3, "stderr": "out of cheese"}})
    with pytest.raises(SolverFailed) as info:
        marabou.solver().verify(query, meta_network(), QUERY_VARIABLES)
    assert info.value.kind == "exit"
    message = str(info.value)
    assert "exit code 3" in message
    assert "out of cheese" in message
    translated = query.with_name("query1.marabou.txt")
    assert f"Marabou {meta_network()[0][1].networkFilepath} {translated}" in message


def test_crash(marabou: FakeMarabou, query: Path) -> None:
    marabou.answer({"*": {"signal": True}})
    with pytest.raises(SolverFailed, match="killed by the signal SIGKILL") as info:
        marabou.solver().verify(query, meta_network(), QUERY_VARIABLES)
    assert info.value.kind == "signal"


def test_launch_failure(tmp_path: Path, query: Path) -> None:
    solver = MarabouSolver(str(tmp_path / "Marabou"), "Marabou", "2.0")
    with pytest.raises(SolverFailed, match="could not be run") as info:
        solver.verify(query, meta_network(), QUERY_VARIABLES)
    assert info.value.kind == "launch"


def test_untranslatable_query(marabou: FakeMarabou, query: Path) -> None:
    query.write_text(QUERY + "(assert (!= f_Y 0.5))\n", encoding="utf-8")
    with pytest.raises(SolverFailed, match="which Marabou does not support"):
        marabou.solver().verify(query, meta_network(), QUERY_VARIABLES)
    assert not (marabou.folder / "calls.jsonl").exists()


def test_constant_inputs_warning(marabou: FakeMarabou, query: Path) -> None:
    """The warning is raised in this process, not the worker's."""
    constant = "(assert (== f_X[0] 0.5))\n(assert (== f_X[1] 0.5))\n"
    query.write_text(QUERY + constant, encoding="utf-8")
    with SolverProcess(marabou.solver(), Cancellation()) as process:
        with pytest.warns(UserWarning, match="issues/670"):
            result = process.verify(query, meta_network(), QUERY_VARIABLES)
    assert result == Unsatisfiable()


################################################################################
# Verifying a specification


def _compile(cache: Path) -> VerificationCache:
    return compile_queries(
        MULTIPROPERTY_SPEC,
        cache,
        backend=ONNXReferenceBackend(),
        networks={"f": HALF_NETWORK},
    )


def test_recompiling_deletes_translated_queries(
    marabou: FakeMarabou, tmp_path: Path
) -> None:
    cache = _compile(tmp_path / "cache")
    with pytest.warns(FutureWarning):
        list(verify(cache, solver=marabou.executable))
    assert list(cache.folder.rglob("*.marabou.txt"))
    _compile(tmp_path / "cache")
    assert not list(cache.folder.rglob("*.marabou.txt"))


def test_verify_specification(marabou: FakeMarabou, tmp_path: Path) -> None:
    # As in `test_verify`, `p[0]` holds if its second query is satisfiable,
    # and `p[1]` holds if its only query is not.
    marabou.answer(
        {
            "p-0/query2.marabou.txt": {
                "stdout": "sat\nInput assignment:\nx0 = 0.5\nOutput:\ny0 = 0.25\n"
            },
            "*": {"stdout": "unsat\n"},
        }
    )
    cache = _compile(tmp_path / "cache")
    with pytest.warns(FutureWarning):
        events = list(verify(cache, solver=marabou.executable))
    assignment = {"f_X": Fraction(1, 2), "f_Y": Fraction(1, 4)}
    assert events == multiproperty_events(assignment)
    # Marabou is given the translated queries.
    queries = [Path(call[1]) for call in marabou.calls()]
    assert [query_name(q) for q in queries] == [
        "p-0/query1.marabou.txt",
        "p-0/query2.marabou.txt",
        "p-1/query1.marabou.txt",
    ]
    assert "x0 <= 1.0" in queries[0].read_text()
