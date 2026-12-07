"""
Runs a single query through a solver that implements the VNN-LIB 2 solver
interface, using `vnnlib.solver.Solver`, and interprets the response, mirroring
`invokeSolver` in `Vehicle.Verify.Specification.Execute` and the parser in
`Vehicle.Verify.Solver.VNNLIB` in the Haskell implementation.
"""

import itertools
import shlex
import signal
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path
from typing import Collection, Dict, FrozenSet, List, Literal, Optional, Tuple

import vnnlib.solver
from typing_extensions import TypeAlias

from ..error import VehicleError
from ._plan import MetaNetwork

# The values that a solver assigned to the variables of a query, keyed by the
# names used in the plan's `queryVariableMapping`, e.g. `f_X[0, 1]` for an
# element of a tensor and `f_X` for a scalar.
QueryVariableAssignment: TypeAlias = Dict[str, Fraction]


@dataclass(frozen=True)
class QueryResult:
    """The answer to a query that the solver decided."""

    satisfiable: bool
    # The values of the variables, if the query is satisfiable and the solver
    # gave them.
    assignment: Optional[QueryVariableAssignment] = None


################################################################################
# Failures


@dataclass(eq=False)
class QueryFailure(VehicleError):
    """
    Raised when the solver does not decide a query, i.e. it fails, gives up,
    or gives an answer that cannot be used.
    """

    # The command that was run, so that the failure can be reproduced.
    command: Tuple[str, ...]

    def _reproducer(self) -> str:
        return f"The command run was:\n\n  {shlex.join(self.command)}"


# How the solver failed, following the subclasses of `vnnlib.solver.SolverError`.
SolverFailureKind: TypeAlias = Literal["launch", "signal", "exit", "malformed", "other"]


@dataclass(eq=False)
class SolverFailed(QueryFailure):
    """
    The solver could not be run, failed, or gave output that is not valid.

    The details of the `vnnlib.solver.SolverError` are copied, rather than the
    error kept, so that the failure can be sent between processes.
    """

    kind: SolverFailureKind
    reason: str
    stdout: str = ""
    stderr: str = ""
    exit_code: Optional[int] = None
    signal: Optional[int] = None
    output_line: Optional[int] = None

    @staticmethod
    def from_solver_error(error: vnnlib.solver.SolverError) -> "SolverFailed":
        kind: SolverFailureKind = "other"
        if isinstance(error, vnnlib.solver.SolverLaunchFailed):
            kind = "launch"
        elif isinstance(error, vnnlib.solver.SolverTerminatedBySignal):
            kind = "signal"
        elif isinstance(error, vnnlib.solver.SolverExitedWithError):
            kind = "exit"
        elif isinstance(error, vnnlib.solver.SolverOutputMalformed):
            kind = "malformed"
        return SolverFailed(
            command=(error.executable, *error.arguments),
            kind=kind,
            reason=error.reason,
            stdout=error.stdout,
            stderr=error.stderr,
            exit_code=error.exit_code,
            signal=error.signal,
            output_line=error.output_line,
        )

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


@dataclass(eq=False)
class SolverTimedOut(QueryFailure):
    """The solver did not decide the query within the time limit."""

    def __str__(self) -> str:
        return "Verification timed out."


@dataclass(eq=False)
class SolverReturnedUnknown(QueryFailure):
    """The solver reported that it could not decide the query."""

    def __str__(self) -> str:
        return (
            "The solver could not decide whether the query is satisfiable.\n\n"
            + self._reproducer()
        )


@dataclass(eq=False)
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
# Running queries


def network_arguments(meta_network: MetaNetwork) -> Dict[str, str]:
    """
    The networks to pass to the solver, keyed by the names of the networks in
    the query. A network applied more than once is declared once for each
    application, the first named after the network and the rest suffixed by
    the number of the application, as in `compileNetworkName` in
    `Vehicle.Verify.QueryFormat.VNNLIB`.
    """
    networks: Dict[str, str] = {}
    for name, info, applications in meta_network:
        for application in range(1, applications + 1):
            key = name if application == 1 else f"{name}_{application}"
            networks[key] = info.networkFilepath
    return networks


def _flatten_assignment(
    assignments: List[vnnlib.solver.TensorAssignment], command: Tuple[str, ...]
) -> QueryVariableAssignment:
    result: QueryVariableAssignment = {}
    for tensor in assignments:
        indices = list(itertools.product(*(range(d) for d in tensor.shape)))
        if len(indices) != len(tensor.values):
            raise SolverAssignmentInvalid(
                command,
                f"has {len(tensor.values)} values for the variable {tensor.name} "
                f"of shape {list(tensor.shape)}",
            )
        for index, text in zip(indices, tensor.values):
            name = (
                f"{tensor.name}[{', '.join(map(str, index))}]" if index else tensor.name
            )
            try:
                result[name] = Fraction(text)
            except (ValueError, ZeroDivisionError):
                raise SolverAssignmentInvalid(
                    command, f"has the value '{text}' for {name}, which is not a number"
                ) from None
    return result


@dataclass(frozen=True)
class Solver:
    """A solver that implements the VNN-LIB 2 solver interface."""

    executable: str
    # The maximum time in seconds to spend on each query, if any.
    timeout: Optional[int] = None

    def command(self, query_file: Path, meta_network: MetaNetwork) -> Tuple[str, ...]:
        """The command run to verify a query."""
        command = [self.executable, "verify", str(query_file)]
        for name, path in network_arguments(meta_network).items():
            command.extend(["--network", f"{name}={path}"])
        if self.timeout is not None:
            command.extend(["--timeout", str(self.timeout)])
        return tuple(command)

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
        :raises QueryFailure: if the solver does not decide the query.
        """
        networks = network_arguments(meta_network)
        command = self.command(query_file, meta_network)
        solver = vnnlib.solver.Solver(self.executable)
        try:
            response = solver.verify(str(query_file), networks, self.timeout)
        except vnnlib.solver.SolverError as e:
            raise SolverFailed.from_solver_error(e) from e

        status = response.status
        if status == vnnlib.solver.VerificationResult.Unsat:
            return QueryResult(satisfiable=False)
        if status == vnnlib.solver.VerificationResult.TimedOut:
            raise SolverTimedOut(command)
        if status == vnnlib.solver.VerificationResult.Unknown:
            raise SolverReturnedUnknown(command)
        if response.assignments is None:
            return QueryResult(satisfiable=True)

        assignment = _flatten_assignment(response.assignments, command)
        missing: FrozenSet[str] = frozenset(variables) - assignment.keys()
        if missing:
            raise SolverAssignmentInvalid(
                command,
                "is incomplete, as it has no values for " + ", ".join(sorted(missing)),
            )
        return QueryResult(satisfiable=True, assignment=assignment)
