"""
Runs queries through the Marabou solver, which predates the VNN-LIB 2 solver
interface, mirroring `Vehicle.Verify.Solver.Marabou` in the Haskell
implementation.

Support for Marabou is deprecated, and is kept apart so that it can be removed
by deleting this module, its tests, and its use in `_verify.make_solver`.
"""

import subprocess
import warnings
from dataclasses import dataclass
from pathlib import Path
from typing import ClassVar, Collection, List, Optional, Sequence, Tuple

from ._plan import MetaNetwork
from ._solver import (
    QueryResult,
    QueryVariableAssignment,
    Solver,
    SolverFailed,
    SolverTimedOut,
    check_assignment_complete,
    parse_value,
)


def is_marabou(executable: str) -> bool:
    """Whether the solver executable is Marabou, judged by its name."""
    return "Marabou" in Path(executable).name


@dataclass(frozen=True)
class MarabouSolver(Solver):
    """The Marabou solver, run as `Marabou <network> <query>`."""

    query_format: ClassVar[str] = "MarabouQueries"

    @staticmethod
    def create(
        executable: str,
        timeout: Optional[int] = None,
        solver_args: Sequence[str] = (),
    ) -> "MarabouSolver":
        warnings.warn(
            "Support for the Marabou solver is deprecated, and will be removed "
            "in a future version of Vehicle. Please use a solver that implements "
            "the VNN-LIB 2 solver interface instead.",
            FutureWarning,
            stacklevel=2,
        )
        # Marabou does not report its version, so it is assumed to be 2.0, as
        # in the Haskell implementation.
        return MarabouSolver(executable, "Marabou", "2.0", timeout, tuple(solver_args))

    def command(self, query_file: Path, meta_network: MetaNetwork) -> Tuple[str, ...]:
        networks = [info.networkFilepath for _, info, _ in meta_network]
        command = [self.executable, *networks, str(query_file)]
        if self.timeout is not None:
            command.extend(["--timeout", str(self.timeout)])
        command.extend(self.solver_args)
        return tuple(command)

    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        command = self.command(query_file, meta_network)
        applications = sum(applications for _, _, applications in meta_network)
        if applications != 1:
            # Queries in Marabou's format cannot apply more than one network,
            # so this is only reached for queries in another format.
            raise SolverFailed(
                command,
                kind="other",
                reason=(
                    f"the query applies networks {applications} times, but "
                    "Marabou only supports queries that apply a network once"
                ),
            )
        try:
            completed = subprocess.run(
                command, stdin=subprocess.DEVNULL, capture_output=True, text=True
            )
        except OSError as e:
            raise SolverFailed(command, kind="launch", reason=str(e)) from e

        if completed.returncode < 0:
            raise SolverFailed(
                command,
                kind="signal",
                reason="killed by a signal",
                signal=-completed.returncode,
                stdout=completed.stdout,
                stderr=completed.stderr,
            )
        if completed.returncode != 0:
            raise SolverFailed(
                command,
                kind="exit",
                reason="exited with an error",
                exit_code=completed.returncode,
                stdout=completed.stdout,
                stderr=completed.stderr,
            )

        result = parse_marabou_output(completed.stdout, command)
        if result.assignment is not None:
            check_assignment_complete(result.assignment, variables, command)
        return result


def parse_marabou_output(output: str, command: Tuple[str, ...]) -> QueryResult:
    """
    Interprets Marabou's output, which has a line `sat`, `unsat` or `Timeout`
    giving the result. A `sat` line is followed by the assignment:

        Input assignment:
            x0 = 0.5
        Output:
            y0 = 2

    :raises QueryFailure: if Marabou did not decide the query.
    """
    lines = output.splitlines()
    index = next(
        (i for i, line in enumerate(lines) if line in ("sat", "unsat", "Timeout")),
        None,
    )
    if index is None:
        raise _malformed(command, output, "Cannot find 'sat', 'unsat' or 'Timeout'")
    if lines[index] == "Timeout":
        raise SolverTimedOut(command)
    if lines[index] == "unsat":
        return QueryResult(satisfiable=False)

    rest = [line for line in lines[index + 1 :] if line.strip()]
    try:
        inputs = rest.index("Input assignment:")
        outputs = rest.index("Output:")
    except ValueError:
        raise _malformed(
            command, output, "Could not find strings 'Input assignment:' and 'Output:'"
        ) from None
    assignment_lines = rest[inputs + 1 : outputs] + rest[outputs + 1 :]
    assignment: QueryVariableAssignment = {}
    for line in assignment_lines:
        parts: List[str] = [part.strip() for part in line.split("=")]
        if len(parts) != 2:
            raise _malformed(
                command, output, f"Could not split assignment line '{line}' on '=' sign"
            )
        name, value = parts
        assignment[name] = parse_value(name, value, command)
    return QueryResult(satisfiable=True, assignment=assignment)


def _malformed(command: Tuple[str, ...], output: str, reason: str) -> SolverFailed:
    return SolverFailed(command, kind="malformed", reason=reason, stdout=output)
