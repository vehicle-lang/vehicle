"""
The interface to the solvers that decide queries: what they are asked, the
answers they give, and the ways in which they fail.
"""

import shutil
import signal
from abc import ABC, abstractmethod
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path
from typing import (
    ClassVar,
    Collection,
    FrozenSet,
    Literal,
    Optional,
    Tuple,
    Union,
)

from typing_extensions import TypeAlias

from ..common.compiler._haskell.verification import MetaNetwork
from ..common.compiler.error import VehicleError
from ..common.progress import QueryFailure, QueryVariableAssignment


@dataclass(frozen=True)
class Satisfiable:
    """The query is satisfiable, as shown by the values of its variables."""

    assignment: QueryVariableAssignment


@dataclass(frozen=True)
class Unsatisfiable:
    """The query is not satisfiable."""


@dataclass(frozen=True)
class Unknown:
    """The solver reported that it could not decide whether the query is satisfiable."""


# The answer that the solver gave to a query.
QueryResult: TypeAlias = Union[Satisfiable, Unsatisfiable, Unknown]


################################################################################
# Failures


# How the solver failed: it could not be started, was killed by a signal, exited
# with an error, gave output that could not be understood, or something else.
SolverFailureKind: TypeAlias = Literal["launch", "signal", "exit", "malformed", "other"]


@dataclass
class SolverFailed(QueryFailure):
    """
    The solver could not be run, failed, or gave output that is not valid.

    Only plain values are kept, so that the failure can be sent between
    processes.
    """

    kind: SolverFailureKind
    reason: str
    stdout: str = ""
    stderr: str = ""
    exit_code: Optional[int] = None
    signal: Optional[int] = None
    output_line: Optional[int] = None

    def __str__(self) -> str:
        if self.kind == "launch":
            return f"The solver could not be run: {self.reason}."
        parts = [f"The solver {self._describe()}."]
        output = (self.stderr or self.stdout).strip()
        if output:
            parts.append(f"Its output was:\n\n{_indent(output)}")
        parts.append(self._reproducer())
        return "\n\n".join(parts)

    def _describe(self) -> str:
        if self.kind == "signal":
            return _describe_signal(self.signal)
        if self.kind == "exit":
            return f"failed with exit code {self.exit_code}"
        if self.kind == "malformed":
            where = f" on line {self.output_line}" if self.output_line else ""
            return f"gave output that could not be understood{where}: {self.reason}"
        return f"failed: {self.reason}"


@dataclass
class SolverTimedOut(QueryFailure):
    """The solver did not decide the query within the time limit."""

    def __str__(self) -> str:
        return "Verification timed out."


@dataclass
class SolverAssignmentInvalid(QueryFailure):
    """The solver said that the query is satisfiable, but its witness is unusable."""

    reason: str

    def __str__(self) -> str:
        return f"The witness provided by the solver {self.reason}.\n\n" + (
            self._reproducer()
        )


def _describe_signal(number: Optional[int]) -> str:
    if number is None:
        return "was killed by a signal"
    try:
        name = signal.Signals(number).name
    except ValueError:
        name = str(number)
    message = f"was killed by the signal {name}"
    if name == "SIGILL":
        return f"{message}, which indicates a bug in the solver itself"
    if name == "SIGKILL":
        return f"{message}, which is often (but not always) a result of it running out of memory"
    return message


def _indent(text: str) -> str:
    return "\n".join(f"  {line}" for line in text.splitlines())


################################################################################
# Solvers


@dataclass(frozen=True)
class Solver(ABC):
    """
    A solver that decides queries.

    Solvers are sent to the worker process that runs them, so must be
    picklable.
    """

    executable: str
    # The name and version that the solver reports.
    name: str
    version: str
    # The maximum time in seconds to spend on each query, if any.
    timeout: Optional[int] = None
    # Extra arguments, passed to the solver after the standard ones.
    solver_args: Tuple[str, ...] = ()

    # The format of the queries that the solver accepts, as passed to
    # `vehicle compile queries --format`.
    query_format: ClassVar[str]

    @abstractmethod
    def command(self, query_file: Path, meta_network: MetaNetwork) -> Tuple[str, ...]:
        """The command run to verify a query."""

    @abstractmethod
    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        """
        Asks the solver whether the query is satisfiable.

        :param query_file: the file containing the query.
        :param meta_network: the networks used in the query.
        :param variables: the variables that a satisfying assignment must give
            values for.
        :raises QueryFailure: if the solver fails, or gives an answer that
            cannot be used.
        """


def parse_value(name: str, text: str, command: Tuple[str, ...]) -> Fraction:
    """
    The value that the solver assigned to a variable, e.g. `0.5` or `1e-3`.

    :raises SolverAssignmentInvalid: if the value is not a number.
    """
    try:
        return Fraction(text)
    except (ValueError, ZeroDivisionError):
        raise SolverAssignmentInvalid(
            command, f"has the value '{text}' for {name}, which is not a number"
        ) from None


def check_assignment_complete(
    assignment: QueryVariableAssignment,
    variables: Collection[str],
    command: Tuple[str, ...],
) -> None:
    """
    :raises SolverAssignmentInvalid: if the assignment has no value for one of
        the variables.
    """
    missing: FrozenSet[str] = frozenset(variables) - assignment.keys()
    if missing:
        raise SolverAssignmentInvalid(
            command,
            "is incomplete, as it has no values for " + ", ".join(sorted(missing)),
        )


################################################################################
# Locating the solver


@dataclass(eq=False)
class SolverNotFoundError(VehicleError):
    """Raised when the solver executable cannot be found."""

    solver: str

    def __str__(self) -> str:
        return (
            "Could not locate the solver either at the location:\n"
            f"  {Path(self.solver).absolute()}\n"
            f"or as an executable named '{self.solver}' on the system PATH.\n"
            "Please either provide the path to the solver or add it to the "
            "PATH environment variable."
        )


def locate_solver(solver: str | Path) -> str:
    """
    The location of the solver executable, which is either given by its path,
    or is the name of an executable on the system PATH.

    :raises SolverNotFoundError: if the solver cannot be found.
    """
    path = Path(solver).absolute()
    if path.is_file():
        return str(path)
    found = shutil.which(str(solver))
    if found is None:
        raise SolverNotFoundError(str(solver))
    return found
