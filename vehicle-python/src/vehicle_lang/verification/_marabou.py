"""
Runs queries through the Marabou solver, which predates the VNN-LIB 2 solver
interface, by first translating them to Marabou's own query format.

Support for Marabou is deprecated, and is kept apart so that it can be removed
by deleting this module, `_marabou_query`, their tests, and the use of this
module in `_verify.make_solver`.
"""

import subprocess
import warnings
from dataclasses import dataclass
from pathlib import Path
from typing import Collection, List, Optional, Sequence, Tuple

from ..common.compiler._haskell.verification import MetaNetwork
from ..common.progress import QueryVariableAssignment
from ._marabou_query import QueryNotTranslatable, translate_query
from ._solver import (
    QueryResult,
    Satisfiable,
    Solver,
    SolverFailed,
    SolverTimedOut,
    Unsatisfiable,
    check_assignment_complete,
    parse_value,
)


def is_marabou(executable: str) -> bool:
    """Whether the solver executable is Marabou, judged by its name."""
    return "Marabou" in Path(executable).name


def translated_query_path(query_file: Path) -> Path:
    """
    The file that the translation of a query is written to, which is kept next
    to the query so that the command run can be reproduced. It is deleted with
    the query, see `isQueryFile` in `Vehicle.Verify.Cache`.
    """
    return query_file.with_suffix(".marabou.txt")


@dataclass(frozen=True)
class MarabouSolver(Solver):
    """
    The Marabou solver, run as `Marabou <network> <query>`, where the query is
    the translation of the VNN-LIB query to Marabou's format.
    """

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
        command = [self.executable, *networks, str(translated_query_path(query_file))]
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
        try:
            query = translate_query(query_file)
        except QueryNotTranslatable as e:
            raise SolverFailed(command, kind="other", reason=str(e)) from e
        translated_query_path(query_file).write_text(query.text, encoding="utf-8")
        if query.inputs_constant:
            warnings.warn(
                "In some of the queries all the network inputs are fixed to be "
                "constants. There is a known bug in Marabou that it sometimes "
                "erroneously returns 'unsat' for such queries, so the results "
                "of verification may be incorrect. See "
                "https://github.com/NeuralNetworkVerification/Marabou/issues/670 "
                "for details.",
                stacklevel=2,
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
        if not isinstance(result, Satisfiable):
            return result
        # Report the assignment in terms of the variables of the original query.
        assignment = {
            query.variables.get(name, name): value
            for name, value in result.assignment.items()
        }
        check_assignment_complete(assignment, variables, command)
        return Satisfiable(assignment)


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
        return Unsatisfiable()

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
    return Satisfiable(assignment)


def _malformed(command: Tuple[str, ...], output: str, reason: str) -> SolverFailed:
    return SolverFailed(command, kind="malformed", reason=reason, stdout=output)
