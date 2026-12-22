"""
Verifies the properties in a verification cache by running their queries
through a solver, reporting progress as it goes.

The boolean structure of each property is evaluated by
`vehicle_lang.common.progress._evaluate`, and each of its query sets is decided by
running its queries in turn until one is satisfiable. The result of each
property is written to the cache (`<property>/result.vcl-result`) so that
`vehicle validate` and the interactive theorem prover backends can read it.
"""

from dataclasses import dataclass
from functools import partial
from pathlib import Path
from typing import Collection, Generator, Iterator, Optional, Protocol, Sequence

from typing_extensions import override

from ..common._cache import (
    property_result_path,
    query_path,
    read_cache_index,
    read_property_plan,
)
from ..common._integrity import check_resources_integrity
from ..common.compiler._haskell.data import DenseTensor
from ..common.compiler._haskell.verification import (
    MetaNetwork,
    PropertyAddress,
    QueryAddress,
    QueryPlan,
    QuerySetPlan,
    multi_property_addresses,
    query_set_query_plans,
)
from ..common.progress import (
    ProgressEvent,
    PropertyResult,
    QueryError,
    QueryFailure,
    QueryFinish,
    QuerySatisfied,
    QuerySkipped,
    QueryStart,
    QueryUndecided,
    QueryUnsatisfiable,
    Verified,
)
from ..common.progress._evaluate import (
    PropertyErrored,
    QuerySetDecider,
    QuerySetOutcome,
    QuerySetSatisfied,
    QuerySetUndecided,
    QuerySetUnsatisfiable,
    evaluate_run,
)
from ._reconstruct import reconstruct_variables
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


def execute_verification(cache: Path, solver: QuerySolver) -> Iterator[ProgressEvent]:
    """
    Verifies all the properties in a verification cache.

    The cache index is read and the resources used to compile the cache are
    checked before any event is produced, so problems with them are raised
    directly.

    :raises VerificationCacheError: if the cache cannot be read.
    :raises ResourceIntegrityError: if any of the resources used to compile the
        cache have been moved or altered.
    """
    index = read_cache_index(cache)
    check_resources_integrity(index.resourcesIntegrityInfo)
    return evaluate_run(
        [(name, multi_property_addresses(tree)) for name, tree in index.properties],
        partial(read_property_plan, cache),
        _QuerySetVerifier(cache, solver),
        partial(_write_property_result, cache),
    )


@dataclass(frozen=True)
class _QuerySetVerifier(QuerySetDecider[QuerySetPlan, DenseTensor]):
    """Decides a query set by running its queries through the solver in turn."""

    cache: Path
    solver: QuerySolver

    @override
    def query_addresses(self, query_set: QuerySetPlan) -> Sequence[QueryAddress]:
        return [query.queryAddress for query in query_set_query_plans(query_set)]

    @override
    def decide(
        self, query_set: QuerySetPlan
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
            result = yield from self._verify_query(query)
            if isinstance(result, Satisfiable):
                for _, skipped in queries[index + 1 :]:
                    yield QuerySkipped(skipped.queryAddress)
                variables = reconstruct_variables(
                    query_set.querySetVariables,
                    query.queryVariableMapping,
                    query.querySteps + partition.partitionSteps,
                    result.assignment,
                )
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
        self, query: QueryPlan
    ) -> Generator[ProgressEvent, None, QueryResult]:
        address = query.queryAddress
        yield QueryStart(address)
        try:
            result = self.solver.verify(
                query_path(self.cache, address),
                query.metaNetwork,
                query.queryVariableMapping.keys(),
            )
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
        return result


def _write_property_result(
    cache: Path,
    address: PropertyAddress,
    result: Optional[PropertyResult[DenseTensor]],
) -> None:
    # Written as `True` or `False`, the format read by `vehicle validate`, so
    # a property that was not shown to be true is written as `False`.
    verified = isinstance(result, Verified)
    property_result_path(cache, address).write_text(str(verified), encoding="utf-8")
