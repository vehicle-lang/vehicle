"""
Runs queries through the vibecheck solver, which implements the VNN-LIB 2
solver interface except for its exit codes.

It exits with code 1, which signifies an error, whenever the answer is anything
other than `unsat`, although the answer that it prints is valid. See
https://github.com/stanleybak/vibecheck-nn/issues/3. Once that is fixed, this
package can be removed by deleting it, its tests, and the use of it in
`_verify.make_solver`. Until then it also works with versions with the fix.
"""

import re
from dataclasses import dataclass, replace
from pathlib import Path
from typing import Collection, List, Sequence

from typing_extensions import override

from ....common.compiler._haskell.verification import MetaNetwork
from .. import QueryResult, SolverFailed, SolverTimedOut, Unknown
from ..vnnlib import TensorValues, VNNLibSolver, satisfiable


def is_vibecheck(solver: VNNLibSolver) -> bool:
    """Whether the solver is vibecheck, judged by the name that it reports."""
    return solver.name == "vibecheck"


@dataclass(frozen=True)
class VibecheckSolver(VNNLibSolver):
    """The vibecheck solver, whose answers are accepted despite its exit code."""

    @staticmethod
    def from_vnnlib(solver: VNNLibSolver) -> "VibecheckSolver":
        return VibecheckSolver(
            solver.executable,
            solver.name,
            solver.version,
            solver.timeout,
            solver.solver_args,
        )

    @override
    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        try:
            return super().verify(query_file, meta_network, variables)
        except SolverFailed as failure:
            if failure.kind != "exit" or failure.exit_code != 1:
                raise
            # Python also exits with code 1 if vibecheck crashes, in which case
            # there is no answer. `unsat` is not accepted, as vibecheck exits
            # with code 0 for it.
            answer, *lines = failure.stdout.splitlines() or [""]
            if answer == "unknown":
                return Unknown()
            if answer == "timed-out":
                raise SolverTimedOut(failure.command) from None
            if answer == "sat":
                tensors = _parse_assignment(lines, failure)
                return satisfiable(tensors, variables, failure.command)
            raise


# The line before the values of a tensor, e.g. `f_X real [2,3]`.
_TENSOR_HEADER = re.compile(r"(\S+) \S+ \[([\d, ]*)\]")


def _parse_assignment(
    lines: Sequence[str], failure: SolverFailed
) -> List[TensorValues]:
    """
    Parses the assignment printed after `sat`, in which each tensor is given by
    a header followed by its values in row-major order, one on each line. This
    is needed as `vnnlib` does not expose the method for parsing the output of
    a solver that fails.

    TODO: fix this when it is exposed in the next release of vnnlib-1.3.

    :param failure: the failure that the output came from.
    :raises SolverFailed: if a value comes before the first header.
    """
    tensors: List[TensorValues] = []
    # The answer is on the first line.
    for number, line in enumerate(lines, start=2):
        header = _TENSOR_HEADER.fullmatch(line.strip())
        if header is not None:
            shape = [int(size) for size in header[2].split(",") if size.strip()]
            tensors.append(TensorValues(header[1], shape, []))
        elif tensors:
            tensors[-1].values.append(line.strip())
        elif line.strip():
            raise replace(
                failure,
                kind="malformed",
                reason="expected the name, type and shape of a variable",
                output_line=number,
            )
    return tensors
