"""
Runs queries through solvers that implement the VNN-LIB 2 solver interface,
using `vnnlib.solver.Solver`, and interprets their responses, mirroring
`invokeSolver` in `Vehicle.Verify.Specification.Execute` and the parser in
`Vehicle.Verify.Solver.VNNLIB` in the Haskell implementation.
"""

import itertools
from dataclasses import dataclass
from pathlib import Path
from typing import ClassVar, Collection, Dict, List, Optional, Sequence, Tuple

import vnnlib.solver

from ..error import VehicleError
from ._plan import MetaNetwork
from ._solver import (
    QueryResult,
    QueryVariableAssignment,
    Solver,
    SolverAssignmentInvalid,
    SolverFailed,
    SolverFailureKind,
    SolverReturnedUnknown,
    SolverTimedOut,
    check_assignment_complete,
    parse_value,
)


@dataclass(eq=False)
class SolverNotSupportedError(VehicleError):
    """
    Raised when the solver does not report its name and version, as solvers
    that implement the VNN-LIB 2 solver interface do.
    """

    solver: str
    failure: SolverFailed

    def __str__(self) -> str:
        return (
            f"The solver '{self.solver}' does not appear to implement the "
            "VNN-LIB 2 solver interface, as it could not report its name and "
            f"version.\n\n{self.failure}"
        )


def _failure_from_solver_error(error: vnnlib.solver.SolverError) -> SolverFailed:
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
            result[name] = parse_value(name, text, command)
    return result


@dataclass(frozen=True)
class VNNLibSolver(Solver):
    """A solver that implements the VNN-LIB 2 solver interface."""

    query_format: ClassVar[str] = "VNNLibQueries"

    @staticmethod
    def create(
        executable: str,
        timeout: Optional[int] = None,
        solver_args: Sequence[str] = (),
    ) -> "VNNLibSolver":
        """
        The solver at the location given, with the name and version that it
        reports.

        :raises SolverNotSupportedError: if the solver does not report them.
        """
        solver = vnnlib.solver.Solver(executable)
        try:
            name = solver.name()
            version = solver.version()
        except vnnlib.solver.SolverError as e:
            raise SolverNotSupportedError(
                executable, _failure_from_solver_error(e)
            ) from e
        return VNNLibSolver(executable, name, version, timeout, tuple(solver_args))

    def command(self, query_file: Path, meta_network: MetaNetwork) -> Tuple[str, ...]:
        command = [self.executable, "verify", str(query_file)]
        for name, path in network_arguments(meta_network).items():
            command.extend(["--network", f"{name}={path}"])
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
        networks = network_arguments(meta_network)
        command = self.command(query_file, meta_network)
        solver = vnnlib.solver.Solver(self.executable)
        try:
            response = solver.verify(
                str(query_file),
                networks,
                self.timeout,
                extra_arguments=list(self.solver_args),
            )
        except vnnlib.solver.SolverError as e:
            raise _failure_from_solver_error(e) from e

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
        check_assignment_complete(assignment, variables, command)
        return QueryResult(satisfiable=True, assignment=assignment)
