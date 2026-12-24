"""
Solvers whose answers the tests control, and the queries they are given.

There are two kinds:

- `TestSolver` is `vnnlibTestSolver`, from the `vnnlib-test-solver` package in
  the `test` extra, which implements the VNN-LIB 2 solver interface but,
  instead of solving each query, answers it according to rules in a
  configuration file, e.g. returning `sat` with a given assignment, timing
  out, or failing with an exit code. It is run as a separate process, as a
  real solver is, and is given by the `test_solver` fixture.
- `FakeSolver` answers in this process, for tests of what is done with the
  answers rather than how they are obtained.
"""

import json
import os
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path
from typing import (
    Any,
    Collection,
    Dict,
    List,
    Mapping,
    Optional,
    Sequence,
    Tuple,
    Union,
)

from vehicle_lang.common.compiler._haskell.data import DenseTensor, TensorShape
from vehicle_lang.common.compiler._haskell.resource import (
    NetworkType,
    PlainTensor,
    UniModal,
)
from vehicle_lang.common.compiler._haskell.verification import (
    MetaNetwork,
    NetworkContextInfo,
    UserVariableInfo,
)
from vehicle_lang.common.progress import QueryFailure
from vehicle_lang.verification._solver import QueryResult, Satisfiable
from vehicle_lang.verification._solver.vnnlib import VNNLibSolver

from .compile import FAKE_NETWORK

################################################################################
# vnnlibTestSolver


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

    def configure(
        self, rules: List[Dict[str, Any]], name: str = "vnnlibTestSolver"
    ) -> None:
        """
        Sets the rules, each a dictionary with the keys of a `[[rules]]` entry,
        e.g. `{"match": "query1.txt", "result": "unsat"}`. As the rules
        only see the name of the file, not its folder, they cannot tell apart
        queries with the same number in different properties.

        The solver reports that it is called `name`.
        """
        lines = ["[solver]", f"name = {_toml_value(name)}", 'version = "1.0.0"']
        for rule in rules:
            lines.extend(["", "[[rules]]"])
            lines.extend(f"{key} = {_toml_value(v)}" for key, v in rule.items())
        self.config.write_text("\n".join(lines) + "\n", encoding="utf-8")


# Rules under which every query takes long enough to be cancelled.
SLOW_RULES: List[Dict[str, Any]] = [
    {"match": "*", "result": "unsat", "delay_seconds": 60}
]


def running_solvers() -> List[int]:
    """The processes running `vnnlibTestSolver verify`, found in `/proc` on Linux."""
    found = []
    for pid in os.listdir("/proc"):
        if not pid.isdigit():
            continue
        try:
            argv = (Path("/proc") / pid / "cmdline").read_bytes().split(b"\0")
        except OSError:
            continue
        # Run as `vnnlibTestSolver verify ...`, perhaps by an interpreter.
        if any(
            command.endswith(b"vnnlibTestSolver") and argument == b"verify"
            for command, argument in zip(argv, argv[1:])
        ):
            found.append(int(pid))
    return found


def vnnlib_solver(
    executable: str, timeout: Optional[int] = None, solver_args: Tuple[str, ...] = ()
) -> VNNLibSolver:
    """The solver at `executable`, without asking it for its name and version."""
    return VNNLibSolver(executable, "vnnlibTestSolver", "1.0.0", timeout, solver_args)


################################################################################
# A single query


# Written by hand rather than compiled by Vehicle, so that the tests of running
# a single query only depend on the solver interface.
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

QUERY_VARIABLES = ["f_X[0]", "f_X[1]", "f_Y"]


def meta_network(applications: int = 1) -> MetaNetwork:
    """The networks of `QUERY`, in which `f` is applied the given number of times."""
    network_type: NetworkType[TensorShape] = NetworkType(
        UniModal(PlainTensor((), (2,))), UniModal(PlainTensor((), ()))
    )
    info = NetworkContextInfo(str(FAKE_NETWORK), network_type)
    return (("f", info, applications),)


################################################################################
# A solver in this process


Answer = Union[QueryResult, QueryFailure]


def satisfiable(assignment: Mapping[str, Union[int, Fraction]]) -> Satisfiable:
    return Satisfiable({name: Fraction(value) for name, value in assignment.items()})


def query_name(query_file: Path) -> str:
    """
    The path of a query file relative to the cache, e.g. `p-0/query1.txt`,
    which identifies the query, unlike the name of the file alone.
    """
    return f"{query_file.parent.name}/{query_file.name}"


class FakeSolver:
    """
    Answers each query of a specification whose only network is `f`, as given
    by `answers` for its name, or else by `default`, and records the names of
    the queries it is asked. The name of a query is the path of its file
    relative to the cache, e.g. `p-0/query1.txt`.
    """

    def __init__(
        self, answers: Mapping[str, Answer] = {}, default: Optional[Answer] = None
    ) -> None:
        self.answers = answers
        self.default = default
        self.queries: List[str] = []

    def command(self, query_file: Path, meta_network: MetaNetwork) -> Tuple[str, ...]:
        return ("fake-solver", str(query_file))

    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        assert query_file.is_file()
        assert [name for name, _, _ in meta_network] == ["f"]
        name = query_name(query_file)
        self.queries.append(name)
        answer = self.answers.get(name, self.default)
        assert answer is not None, f"no answer for {name}"
        if isinstance(answer, QueryFailure):
            raise answer
        if isinstance(answer, Satisfiable):
            assert set(variables) <= answer.assignment.keys()
        return answer


class AcceptingChecker:
    """
    Accepts every witness, for the tests of what is done with the solver's
    answers, which use networks that are not real, and so cannot be checked.
    It records the witness predicates that it is asked to check.
    """

    def __init__(self) -> None:
        self.predicates: List[str] = []

    def check(
        self,
        predicate: str,
        tensors: Sequence[Tuple[str, UserVariableInfo, DenseTensor]],
        command: Tuple[str, ...],
    ) -> None:
        self.predicates.append(predicate)
