"""
The `vehicle verify` command, which verifies a specification using the
Python implementation, and reports its progress as text. Its arguments are
parsed by `vehicle_lang.verification._cli_parser`.
"""

import argparse
import shlex
import sys
import tempfile
import warnings
from contextlib import ExitStack, contextmanager
from dataclasses import dataclass, field
from fractions import Fraction
from pathlib import Path
from typing import (
    IO,
    Dict,
    Iterator,
    Optional,
    Sequence,
    Set,
    Union,
)

from typing_extensions import TypeAlias

from ..backend import load_backend
from ..common._cache import (
    CACHE_INDEX_FILE_NAME,
    SPECIFICATION_FILE_EXTENSION,
    Cache,
    VerificationCache,
)
from ..common.compiler._haskell.data import DenseTensor
from ..common.compiler._haskell.verification import PropertyAddress
from ..common.compiler.bindings import session
from ..common.compiler.error import VehicleError
from ..common.progress import (
    CounterexampleFound,
    Falsified,
    Inconclusive,
    MultiPropertyFinish,
    MultiPropertyStart,
    NoCounterexampleExists,
    NoCounterexampleFound,
    NoWitnessExists,
    NoWitnessFound,
    ProgressEvent,
    PropertyFinish,
    PropertyStart,
    QueryAddress,
    QueryError,
    QueryFinish,
    QuerySkipped,
    RunStart,
    SkipReason,
    Verified,
    WitnessFound,
    WitnessValue,
)
from . import compile_queries, verify
from ._check import WitnessNotCheckable, WitnessRejected
from ._cli_parser import global_options, parser
from ._solver import SolverTimedOut
from ._verify import make_solver

################################################################################
# Running the command

# The exit code if interrupted by the user, e.g. by Ctrl+C.
_INTERRUPTED = 130


def main(args: Sequence[str]) -> int:
    """
    Runs `vehicle verify` with the arguments given, without the `verify`
    itself, and returns the exit code.
    """
    options = parser().parse_args(args)
    try:
        solver_args = shlex.split(options.solver_args or "")
    except ValueError as e:
        return _fatal(f"The solver arguments could not be split: {e}.")

    with (
        _printing_warnings(options.no_warnings),
        session.global_options(global_options(options)),
        ExitStack() as stack,
    ):
        try:
            # The solver is found first, so that a missing solver is reported
            # before compiling, and its name is used in the report.
            solver = make_solver(options.solver, options.timeout, solver_args)
            cache = _verification_cache(options, stack)
        except KeyboardInterrupt:
            return _INTERRUPTED
        except ModuleNotFoundError as e:
            # The library of the backend is not installed.
            return _fatal(str(e))
        except VehicleError as e:
            return _fatal(str(e))

        reporter = TextReporter(solver.name, options.no_sat_print)
        run = verify(
            cache,
            solver=options.solver,
            timeout=options.timeout,
            solver_args=solver_args,
            select=options.select,
        )
        try:
            with run:
                for event in run:
                    reporter.report(event)
        except KeyboardInterrupt:
            return _INTERRUPTED
        except VehicleError as e:
            # E.g. the resources used to compile the cache have been altered.
            return _fatal(str(e))
    return 0


def _verification_cache(
    options: argparse.Namespace, stack: ExitStack
) -> VerificationCache:
    """
    The verification cache to verify, which is the specification if it is a
    verification cache, and otherwise the cache that it is compiled to. If no
    cache is given then it is compiled to a temporary folder, which is deleted
    when the stack is closed.

    :raises ModuleNotFoundError: if the library of the backend is not installed.
    :raises VehicleError: if the specification cannot be compiled.
    """
    path = Path(options.specification)
    given = Cache(path).verification()
    if given is not None:
        return given
    if path.suffix != SPECIFICATION_FILE_EXTENSION:
        raise InvalidSpecificationError(options.specification)
    if options.cache is not None:
        folder = Path(options.cache)
    else:
        folder = Path(
            stack.enter_context(
                tempfile.TemporaryDirectory(
                    prefix="vehicle-", ignore_cleanup_errors=True
                )
            )
        )
    return compile_queries(
        path,
        folder,
        solver=options.solver,
        backend=load_backend(options.backend),
        networks=dict(options.network),
        datasets=dict(options.dataset),
        parameters=dict(options.parameter),
    )


@dataclass(eq=False)
class InvalidSpecificationError(VehicleError):
    """
    Raised when the specification is neither a specification file nor a
    verification cache.
    """

    specification: str

    def __str__(self) -> str:
        return (
            f"The specification '{self.specification}' is not valid. It must "
            f"either be a {SPECIFICATION_FILE_EXTENSION} file, or a folder "
            f"containing a {CACHE_INDEX_FILE_NAME} file generated by "
            "`vehicle compile queries`."
        )


@contextmanager
def _printing_warnings(suppress: bool) -> Iterator[None]:
    """
    Prints each distinct warning raised in the context, e.g. that a solver is
    deprecated, as `Warning: ...`, unless warnings are suppressed.
    """
    with warnings.catch_warnings():
        warnings.simplefilter("ignore" if suppress else "default")
        warnings.showwarning = lambda message, *_args, **_kwargs: _warn(str(message))
        yield


def _fatal(message: str) -> int:
    sys.stderr.write(message + "\n")
    return 1


def _warn(message: str) -> None:
    sys.stderr.write(f"Warning: {message}\n")


################################################################################
# Reporting progress


@dataclass
class _PropertyProgress:
    address: PropertyAddress
    # The number of queries in the property, if progress is being shown.
    queries: Optional[int]
    queries_run: int = 0
    # The queries that were not run because they were not selected.
    not_selected: Set[QueryAddress] = field(default_factory=set)


_Evidence: TypeAlias = Union[
    WitnessFound[DenseTensor],
    NoCounterexampleExists,
    CounterexampleFound[DenseTensor],
    NoWitnessExists,
    NoCounterexampleFound,
    NoWitnessFound,
]

_GREEN = "92"
_YELLOW = "93"
_RED = "91"


class TextReporter:
    """
    Reports the progress of verification as text, with a line for the result
    of each property, followed by its witnesses or counterexamples, if any.
    Progress through the queries of a property is shown only on a terminal.
    """

    def __init__(
        self,
        solver_name: str,
        no_sat_print: bool = False,
        out: Optional[IO[str]] = None,
        err: Optional[IO[str]] = None,
    ) -> None:
        self.solver_name = solver_name
        self.no_sat_print = no_sat_print
        self.out = out or sys.stdout
        self.err = err or sys.stderr
        self._terminal = self.out.isatty()
        self._property: Optional[_PropertyProgress] = None
        # The number of properties in the current multi-property with each
        # result.
        self._counts: Dict[str, int] = {}

    def report(self, event: ProgressEvent) -> None:
        if isinstance(event, RunStart):
            self._write("Verifying properties:\n")
        elif isinstance(event, MultiPropertyStart):
            self._counts = dict.fromkeys(["verified", "falsified", "unknown"], 0)
        elif isinstance(event, PropertyStart):
            queries = event.total_queries if self._terminal else None
            self._property = _PropertyProgress(event.property_address, queries)
            self._show_progress()
        elif isinstance(event, QueryFinish):
            progress = self._current()
            progress.queries_run += 1
            self._show_progress()
        elif isinstance(event, QuerySkipped):
            if event.reason is SkipReason.NOT_SELECTED:
                self._current().not_selected.add(event.query_address)
        elif isinstance(event, QueryError):
            failure = event.failure
            if isinstance(failure, SolverTimedOut):
                self._result("unknown", f"{self.solver_name} timed out")
                return
            if isinstance(failure, WitnessRejected):
                cause = f"the witness found by {self.solver_name} was rejected"
            elif isinstance(failure, WitnessNotCheckable):
                cause = f"the witness found by {self.solver_name} could not be checked"
            else:
                cause = f"{self.solver_name} errored"
            self._result("unknown", cause)
            self.err.write(f"Error: {event.error_message}\n")
            self.err.flush()
        elif isinstance(event, PropertyFinish):
            self._report_finish(event)
        elif isinstance(event, MultiPropertyFinish):
            total = sum(self._counts.values())
            if total > 1:
                counts = ", ".join(
                    f"{count} {status}"
                    for status, count in self._counts.items()
                    if count
                )
                self._write(f"  {event.property_name}: {counts}\n")

    def _current(self) -> _PropertyProgress:
        assert self._property is not None, "no property is being verified"
        return self._property

    def _show_progress(self) -> None:
        progress = self._current()
        if progress.queries is not None:
            self._write(
                f"\r  {progress.address}: "
                f"{progress.queries_run}/{progress.queries} queries"
            )

    def _report_finish(self, event: PropertyFinish[DenseTensor]) -> None:
        result = event.result
        if isinstance(result, Verified):
            status = "verified"
        elif isinstance(result, Falsified):
            status = "falsified"
        else:
            assert isinstance(result, Inconclusive)
            status = "unknown"
        evidence: Sequence[_Evidence] = result.evidence
        not_selected = self._current().not_selected
        if not evidence:
            self._result(status, "trivial")
            return
        if len(evidence) == 1:
            [only] = evidence
            self._result(status, self._description(only, not_selected))
            self._values(only)
            return
        # Each witness or counterexample is shown separately, but the proofs that
        # none exist, and the failures to decide whether one exists, are only
        # counted, as there may be very many, e.g. if the property has a
        # `forall` over the indices of a tensor.
        if isinstance(result, Inconclusive):
            summary = f"{len(evidence)} sub-properties are undecided"
        else:
            summary = f"decided by {len(evidence)} sub-properties"
        self._result(status, summary)
        proofs: Dict[str, int] = {}
        for item in evidence:
            description = self._description(item, not_selected)
            if isinstance(item, (WitnessFound, CounterexampleFound)):
                self._write(f"    {description}\n")
                self._values(item)
            else:
                proofs[description] = proofs.get(description, 0) + 1
        for description, count in proofs.items():
            suffix = f" for {count} sub-properties" if count > 1 else ""
            self._write(f"    {description}{suffix}\n")

    def _description(self, evidence: _Evidence, not_selected: Set[QueryAddress]) -> str:
        if isinstance(evidence, NoCounterexampleExists):
            return f"{self.solver_name} proved no counterexample exists"
        if isinstance(evidence, NoWitnessExists):
            return f"{self.solver_name} proved no witness exists"
        if isinstance(
            evidence, (NoCounterexampleFound, NoWitnessFound)
        ) and not not_selected.isdisjoint(evidence.queries):
            return "not all queries were run"
        if isinstance(evidence, NoCounterexampleFound):
            return (
                f"{self.solver_name} could not decide whether a counterexample exists"
            )
        if isinstance(evidence, NoWitnessFound):
            return f"{self.solver_name} could not decide whether a witness exists"
        kind = "witness" if isinstance(evidence, WitnessFound) else "counterexample"
        return f"{self.solver_name} found a {kind}"

    def _values(self, evidence: _Evidence) -> None:
        if self.no_sat_print:
            return
        if isinstance(evidence, (WitnessFound, CounterexampleFound)):
            for name, variable in evidence.variables.items():
                self._write(f"      {name}: {_value_text(variable.value)}\n")

    def _result(self, status: str, evidence: str) -> None:
        progress = self._current()
        self._property = None
        if progress.queries is not None:
            # Replaces the progress shown on the line.
            self._write("\r\x1b[K")
        if status in self._counts:
            self._counts[status] += 1
        colour = {"verified": _GREEN, "falsified": _RED}.get(status, _YELLOW)
        if self._terminal:
            status = f"\x1b[{colour}m{status}\x1b[m"
        self._write(f"  {progress.address}: {status} - {evidence}\n")

    def _write(self, text: str) -> None:
        self.out.write(text)
        self.out.flush()


################################################################################
# Printing witnesses and counterexamples


def _value_text(value: WitnessValue[DenseTensor]) -> str:
    """The value of a variable, e.g. `[-2.4, -1.6]` or `{ a = 0.2, b = 0.5 }`."""
    if isinstance(value, DenseTensor):
        return _tensor_text(value)
    fields = ", ".join(f"{name} = {_tensor_text(t)}" for name, t in value.items())
    return f"{{ {fields} }}"


def _tensor_text(tensor: DenseTensor) -> str:
    """A tensor written as nested lists, e.g. `[[1.0, 2.0], [3.0, 4.0]]`."""

    def go(shape: Sequence[int], values: Sequence[Fraction]) -> str:
        if not shape:
            return repr(float(values[0]))
        size = len(values) // shape[0] if shape[0] else 0
        rows = [
            go(shape[1:], values[i * size : (i + 1) * size]) for i in range(shape[0])
        ]
        return "[" + ", ".join(rows) + "]"

    return go(tensor.shape, tensor.values)
