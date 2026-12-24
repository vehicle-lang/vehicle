"""
Runs queries through solvers that implement the VNN-LIB 2 solver interface,
using `vnnlib.solver.Solver`, and interprets their responses.
"""

import itertools
from dataclasses import dataclass
from pathlib import Path
from typing import (
    Collection,
    Dict,
    Iterable,
    List,
    NamedTuple,
    Optional,
    Sequence,
    Tuple,
)

import vnnlib.solver

from ...common.compiler._haskell.verification import MetaNetwork
from ...common.compiler.error import VehicleError
from ...common.progress import QueryVariableAssignment
from . import (
    QueryResult,
    Satisfiable,
    Solver,
    SolverAssignmentInvalid,
    SolverFailed,
    SolverFailureKind,
    SolverTimedOut,
    Unknown,
    Unsatisfiable,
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
    `Vehicle.Verify.Query.VNNLIB`.
    """
    networks: Dict[str, str] = {}
    for name, info, applications in meta_network:
        for application in range(1, applications + 1):
            key = name if application == 1 else f"{name}_{application}"
            networks[key] = info.networkFilepath
    return networks


def element_name(tensor: str, index: Sequence[int]) -> str:
    """
    The name of an element of a tensor in a query, e.g. `f_X[0, 1]`, or `f_X`
    if the tensor is a scalar, as in the plan's `queryVariableMapping`.
    """
    return f"{tensor}[{', '.join(map(str, index))}]" if index else tensor


def element_names(tensor: str, shape: Sequence[int]) -> List[str]:
    """The names of the elements of a tensor in a query, in row-major order."""
    indices = itertools.product(*(range(d) for d in shape))
    return [element_name(tensor, index) for index in indices]


class TensorValues(NamedTuple):
    """The values that a solver gave to a tensor, as text in row-major order."""

    name: str
    shape: Sequence[int]
    values: List[str]


def satisfiable(
    tensors: Iterable[TensorValues],
    variables: Collection[str],
    command: Tuple[str, ...],
) -> Satisfiable:
    """
    The result for a query that the solver satisfied with the tensors given.

    :raises SolverAssignmentInvalid: if the values of the tensors are not
        valid, or do not include all of the variables.
    """
    assignment: QueryVariableAssignment = {}
    for tensor in tensors:
        names = element_names(tensor.name, tensor.shape)
        if len(names) != len(tensor.values):
            raise SolverAssignmentInvalid(
                command,
                f"has {len(tensor.values)} values for the variable {tensor.name} "
                f"of shape {list(tensor.shape)}",
            )
        for name, text in zip(names, tensor.values):
            assignment[name] = parse_value(name, text, command)
    check_assignment_complete(assignment, variables, command)
    return Satisfiable(assignment)


@dataclass(frozen=True)
class VNNLibSolver(Solver):
    """A solver that implements the VNN-LIB 2 solver interface."""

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
            return Unsatisfiable()
        if status == vnnlib.solver.VerificationResult.TimedOut:
            raise SolverTimedOut(command)
        if status == vnnlib.solver.VerificationResult.Unknown:
            return Unknown()
        if response.assignments is None:
            raise SolverAssignmentInvalid(command, "is missing")

        tensors = [
            TensorValues(tensor.name, tensor.shape, tensor.values)
            for tensor in response.assignments
        ]
        return satisfiable(tensors, variables, command)
