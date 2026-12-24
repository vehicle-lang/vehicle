"""
Verifies the properties in a verification cache by running their queries
through a solver, reporting progress as it goes.

The boolean structure of each property is evaluated by
`vehicle_lang.common.progress._evaluate`, and each of its query sets is decided by
running its queries in turn until one is satisfiable. The witness given by the
solver for a satisfiable query is checked before it is accepted, and if it is
rejected then the query is reported as an error. The result of each
property is written to the cache (`<property>/verification.vcl-result`) so
that `vehicle validate` and the interactive theorem prover backends can read it.
"""

from dataclasses import dataclass
from functools import partial
from pathlib import Path
from typing import (
    Collection,
    Generator,
    Iterator,
    Optional,
    Protocol,
    Sequence,
    Tuple,
    Union,
)

from typing_extensions import TypeAlias, override

from ..common._cache import VerificationCache, property_status
from ..common._integrity import check_resources_integrity
from ..common._selection import SelectedProperty, SelectorPattern
from ..common.compiler._haskell.data import DenseTensor
from ..common.compiler._haskell.verification import (
    MetaNetwork,
    PartitionPlan,
    PropertyAddress,
    QueryAddress,
    QueryPlan,
    QuerySetPlan,
    UserVariableInfo,
    multi_property_leaves,
    query_set_query_plans,
)
from ..common.progress import (
    ProgressEvent,
    PropertyResult,
    QueryError,
    QueryFailure,
    QueryFinish,
    QuerySatisfied,
    QueryStart,
    QueryUndecided,
    QueryUnsatisfiable,
)
from ..common.progress._evaluate import (
    PropertyErrored,
    QuerySetDecider,
    QuerySetOutcome,
    QuerySetSatisfied,
    QuerySetUndecided,
    QuerySetUnsatisfiable,
    evaluate_run,
    skip_query,
)
from ._reconstruct import reconstruct_tensors, variable_assignments
from ._solver import QueryResult, Satisfiable, Unknown, Unsatisfiable


class QuerySolver(Protocol):
    """Something that can decide queries, e.g. `vehicle_lang.verification._solver.Solver`."""

    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        """:raises QueryFailure: if the solver fails."""
        ...

    def command(self, query_file: Path, meta_network: MetaNetwork) -> Tuple[str, ...]:
        """The command run to verify a query, so that it can be reproduced."""
        ...


class WitnessCheck(Protocol):
    """
    Something that can check the witnesses found by the solver, e.g.
    `vehicle_lang.verification._check.WitnessChecker`.
    """

    def check(
        self,
        predicate: str,
        tensors: Sequence[Tuple[str, UserVariableInfo, DenseTensor]],
        command: Tuple[str, ...],
    ) -> None:
        """:raises QueryFailure: if the witness is rejected."""
        ...


def execute_verification(
    cache: VerificationCache,
    solver: QuerySolver,
    checker: WitnessCheck,
    selectors: Optional[Sequence[SelectorPattern]] = None,
) -> Iterator[ProgressEvent]:
    """
    Verifies the selected properties in a verification cache, or all of them if
    the selectors are `None`, checking each witness found by the solver with
    the checker.

    The cache index is read, the resources used to compile the cache are
    checked and the selection is resolved before any event is produced, so problems with them are raised
    directly.

    :raises VerificationCacheError: if the cache cannot be read.
    :raises ResourceIntegrityError: if any of the resources used to compile the
        cache have been moved or altered.
    :raises InvalidSelectorError: if a selector selects a property or query that
        does not exist.
    """
    index = cache.read_index()
    check_resources_integrity(index.resourcesIntegrityInfo)
    return evaluate_run(
        [(name, multi_property_leaves(tree)) for name, tree in index.properties],
        selectors,
        cache.read_plan,
        _QuerySetVerifier(cache, solver, checker),
        partial(_write_property_result, cache),
    )


@dataclass(frozen=True)
class _Witness:
    """A satisfiable query, and the checked values of the user variables."""

    tensors: Tuple[Tuple[str, UserVariableInfo, DenseTensor], ...]


# The result of a query, once a witness found by the solver has been checked.
_CheckedResult: TypeAlias = Union[_Witness, Unsatisfiable, Unknown]


@dataclass(frozen=True)
class _QuerySetVerifier(QuerySetDecider[QuerySetPlan, DenseTensor]):
    """Decides a query set by running its queries through the solver in turn."""

    cache: VerificationCache
    solver: QuerySolver
    checker: WitnessCheck

    @override
    def query_addresses(self, query_set: QuerySetPlan) -> Sequence[QueryAddress]:
        return [query.queryAddress for query in query_set_query_plans(query_set)]

    @override
    def decide(
        self, query_set: QuerySetPlan, selected: SelectedProperty
    ) -> Generator[ProgressEvent, None, QuerySetOutcome[DenseTensor]]:
        # The query set is satisfiable if any of the queries in any of its
        # partitions are, so stop at the first satisfiable query.
        queries = [
            (partition, query)
            for partition in query_set.partitions.unDisjunctAll
            for query in partition.partitionQueries.unDisjunctAll
        ]
        undecided = False
        for index, (partition, query) in enumerate(queries):
            if not selected.includes(query.queryAddress):
                yield skip_query(selected, query.queryAddress)
                undecided = True
                continue
            result = yield from self._verify_query(query_set, partition, query)
            if isinstance(result, _Witness):
                for _, skipped in queries[index + 1 :]:
                    yield skip_query(selected, skipped.queryAddress)
                variables = variable_assignments(result.tensors)
                return QuerySetSatisfied(query.queryAddress, variables)
            undecided = undecided or isinstance(result, Unknown)

        addresses = tuple(query.queryAddress for _, query in queries)
        user_variables = query_set.querySetVariables
        names = tuple(
            user_variables.variable_name(v)
            for v, _ in user_variables.ordered_user_variables()
        )
        if undecided:
            return QuerySetUndecided(addresses, names)
        return QuerySetUnsatisfiable(addresses, names)

    def _verify_query(
        self, query_set: QuerySetPlan, partition: PartitionPlan, query: QueryPlan
    ) -> Generator[ProgressEvent, None, _CheckedResult]:
        """
        Runs the query, and checks the witness found if it is satisfiable,
        before reporting the result.
        """
        address = query.queryAddress
        query_file = self.cache.query_path(address)
        yield QueryStart(address)
        try:
            result = self.solver.verify(
                query_file,
                query.metaNetwork,
                query.queryVariableMapping.keys(),
            )
            checked = self._check(query_set, partition, query, query_file, result)
        except QueryFailure as failure:
            yield QueryError(address, failure)
            raise PropertyErrored() from failure
        if isinstance(result, Satisfiable):
            yield QueryFinish(address, QuerySatisfied(result.assignment))
        elif isinstance(result, Unsatisfiable):
            yield QueryFinish(address, QueryUnsatisfiable())
        else:
            assert isinstance(result, Unknown)
            yield QueryFinish(address, QueryUndecided())
        return checked

    def _check(
        self,
        query_set: QuerySetPlan,
        partition: PartitionPlan,
        query: QueryPlan,
        query_file: Path,
        result: QueryResult,
    ) -> _CheckedResult:
        """
        Checks the witness found by the solver, if the query is satisfiable.

        :raises QueryFailure: if the witness is rejected.
        """
        if not isinstance(result, Satisfiable):
            return result
        tensors = reconstruct_tensors(
            query_set.querySetVariables,
            query.queryVariableMapping,
            query.querySteps + partition.partitionSteps,
            result.assignment,
        )
        self.checker.check(
            query_set.witnessPredicate,
            tensors,
            self.solver.command(query_file, query.metaNetwork),
        )
        return _Witness(tuple(tensors))


def _write_property_result(
    cache: VerificationCache,
    address: PropertyAddress,
    result: Optional[PropertyResult[DenseTensor]],
) -> None:
    cache.write_result(address, property_status(result))
