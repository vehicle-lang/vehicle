"""
Verifies the properties in a verification cache by running their queries
through a solver, reporting progress as it goes.

Each property is verified by evaluating its boolean structure lazily, from
left to right, skipping the parts whose value cannot change the result. The
result of each property is written to the cache (`<property>.vcl-result`) so
that `vehicle validate` and the interactive theorem prover backends can read
it.
"""

from dataclasses import dataclass
from pathlib import Path
from typing import (
    Callable,
    Collection,
    Dict,
    Generator,
    Iterable,
    Iterator,
    List,
    Optional,
    Protocol,
    Tuple,
    TypeVar,
    Union,
)

from ..common._cache import (
    property_result_path,
    query_path,
    read_cache_index,
    read_property_plan,
)
from ..common._integrity import check_resources_integrity
from ..common.compiler._haskell.data import (
    BooleanExpr,
    Conjunct,
    Disjunct,
    DisjunctAll,
    NonTrivial,
    Query,
    QuerySet,
    Trivial,
)
from ..common.compiler._haskell.verification import (
    CompilationStep,
    MetaNetwork,
    MultiPropertyTree,
    PartitionPlan,
    PropertyAddress,
    QueryAddress,
    QueryPlan,
    QuerySetPlan,
    QuerySetVariables,
    multi_property_addresses,
    property_plan_size,
    query_plans,
    query_set_query_plans,
)
from ._events import (
    MultiPropertyFinish,
    MultiPropertyStart,
    ProgressEvent,
    PropertyFinish,
    PropertyStart,
    QueryError,
    QueryFinish,
    QuerySkipped,
    QueryStart,
    VerificationFinish,
    VerificationStart,
)
from ._evidence import (
    CounterexampleFound,
    Falsified,
    NoCounterexampleExists,
    NoWitnessExists,
    PropertyResult,
    Verified,
    WitnessFound,
)
from ._reconstruct import QuantifiedVariableAssignment, reconstruct_variables
from ._solver import QueryFailure, QueryResult, Satisfiable

_A = TypeVar("_A")


class QuerySolver(Protocol):
    """Something that can decide queries, e.g. `vehicle_lang.verification._solver.Solver`."""

    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        """:raises QueryFailure: if the query is not decided."""
        ...


@dataclass(frozen=True)
class _SatisfiableQuery:
    """A satisfiable query, and the user variables of its query set."""

    address: QueryAddress
    variables: Dict[str, QuantifiedVariableAssignment]


class _PropertyErrored(Exception):
    """A query of the property was not decided, so neither is the property."""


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
    return _verify_specification(cache, solver, index.properties)


def _verify_specification(
    cache: Path,
    solver: QuerySolver,
    properties: Tuple[Tuple[str, MultiPropertyTree], ...],
) -> Iterator[ProgressEvent]:
    yield VerificationStart()
    for name, tree in properties:
        yield MultiPropertyStart(name)
        for address in multi_property_addresses(tree):
            yield from _verify_property(cache, solver, address)
        yield MultiPropertyFinish(name)
    yield VerificationFinish()


def _verify_property(
    cache: Path, solver: QuerySolver, address: PropertyAddress
) -> Iterator[ProgressEvent]:
    plan = read_property_plan(cache, address)
    yield PropertyStart(address, property_plan_size(plan))
    try:
        if isinstance(plan, Trivial):
            result: PropertyResult = Verified(()) if plan.value else Falsified(())
        else:
            assert isinstance(plan, NonTrivial)
            result = yield from _verify_boolean_expr(cache, solver, plan.value)
    except _PropertyErrored:
        # The `QueryError` event takes the place of the `PropertyFinish`
        # event, and the property is recorded as not verified. The queries
        # that were not run are not reported as skipped, as the property has
        # already ended.
        _write_property_result(cache, address, False)
        return
    finish = PropertyFinish(address, result)
    _write_property_result(cache, address, finish.verified)
    yield finish


def _verify_boolean_expr(
    cache: Path, solver: QuerySolver, expr: BooleanExpr[QuerySet[QuerySetPlan]]
) -> Generator[ProgressEvent, None, PropertyResult]:
    if isinstance(expr, Query):
        query_set: QuerySet[QuerySetPlan] = expr.value
        return (yield from _verify_query_set(cache, solver, query_set))
    if isinstance(expr, Conjunct):
        # The first false conjunct is enough to show that the conjunction is
        # false, but every conjunct is needed to show that it is true.
        conjuncts = expr.conjuncts.unConjunctAll
        true_evidence: List[Union[WitnessFound, NoCounterexampleExists]] = []
        for index, conjunct in enumerate(conjuncts):
            result = yield from _verify_boolean_expr(cache, solver, conjunct)
            if isinstance(result, Falsified):
                for skipped in conjuncts[index + 1 :]:
                    yield from _skip_queries(query_plans(skipped))
                return result
            true_evidence.extend(result.evidence)
        return Verified(tuple(true_evidence))
    # Dually, the first true disjunct is enough to show that the disjunction is
    # true, but every disjunct is needed to show that it is false.
    assert isinstance(expr, Disjunct)
    disjuncts = expr.disjuncts.unDisjunctAll
    false_evidence: List[Union[CounterexampleFound, NoWitnessExists]] = []
    for index, disjunct in enumerate(disjuncts):
        result = yield from _verify_boolean_expr(cache, solver, disjunct)
        if isinstance(result, Verified):
            for skipped in disjuncts[index + 1 :]:
                yield from _skip_queries(query_plans(skipped))
            return result
        false_evidence.extend(result.evidence)
    return Falsified(tuple(false_evidence))


def _verify_query_set(
    cache: Path, solver: QuerySolver, query_set: QuerySet[QuerySetPlan]
) -> Generator[ProgressEvent, None, PropertyResult]:
    # The query set is satisfiable if any of the queries in any of its
    # partitions are, so stop at the first satisfiable query.
    plan = query_set.querySet
    variables = plan.querySetVariables
    satisfiable = yield from _until_satisfiable(
        plan.partitions,
        lambda partition: _verify_partition(cache, solver, variables, partition),
        lambda partition: partition.partitionQueries.unDisjunctAll,
    )
    # A `forall` is compiled to the negation of a query set that looks for a
    # counterexample.
    if satisfiable is not None:
        address, values = satisfiable.address, satisfiable.variables
        if query_set.negated:
            return Falsified((CounterexampleFound(address, values),))
        return Verified((WitnessFound(address, values),))
    queries = tuple(q.queryAddress for q in query_set_query_plans(plan))
    names = tuple(
        variables.variable_name(v) for v, _ in variables.ordered_user_variables()
    )
    if query_set.negated:
        return Verified((NoCounterexampleExists(queries, names),))
    return Falsified((NoWitnessExists(queries, names),))


def _verify_partition(
    cache: Path,
    solver: QuerySolver,
    variables: QuerySetVariables,
    partition: PartitionPlan,
) -> Generator[ProgressEvent, None, Optional[_SatisfiableQuery]]:
    return (
        yield from _until_satisfiable(
            partition.partitionQueries,
            lambda query: _verify_query(
                cache, solver, variables, partition.partitionSteps, query
            ),
            lambda query: (query,),
        )
    )


def _until_satisfiable(
    disjuncts: DisjunctAll[_A],
    verify: Callable[[_A], Generator[ProgressEvent, None, Optional[_SatisfiableQuery]]],
    queries: Callable[[_A], Iterable[QueryPlan]],
) -> Generator[ProgressEvent, None, Optional[_SatisfiableQuery]]:
    """
    Verifies the disjuncts in turn until one is satisfiable, skipping the
    queries of the rest. Returns the satisfiable query, if there is one.
    """
    items = disjuncts.unDisjunctAll
    for index, item in enumerate(items):
        satisfiable = yield from verify(item)
        if satisfiable is not None:
            for skipped in items[index + 1 :]:
                yield from _skip_queries(queries(skipped))
            return satisfiable
    return None


def _skip_queries(queries: Iterable[QueryPlan]) -> Iterator[ProgressEvent]:
    for query in queries:
        yield QuerySkipped(query.queryAddress)


def _verify_query(
    cache: Path,
    solver: QuerySolver,
    variables: QuerySetVariables,
    partition_steps: Tuple[CompilationStep, ...],
    query: QueryPlan,
) -> Generator[ProgressEvent, None, Optional[_SatisfiableQuery]]:
    address = query.queryAddress
    yield QueryStart(address)
    try:
        result = solver.verify(
            query_path(cache, address),
            query.metaNetwork,
            query.queryVariableMapping.keys(),
        )
    except QueryFailure as failure:
        yield QueryError(address, failure)
        raise _PropertyErrored() from failure
    if not isinstance(result, Satisfiable):
        yield QueryFinish(address, False)
        return None
    yield QueryFinish(address, True, result.assignment)
    return _SatisfiableQuery(
        address,
        reconstruct_variables(
            variables,
            query.queryVariableMapping,
            query.querySteps + partition_steps,
            result.assignment,
        ),
    )


def _write_property_result(
    cache: Path, address: PropertyAddress, verified: bool
) -> None:
    # Written as `True` or `False`, the format read by `vehicle validate`.
    property_result_path(cache, address).write_text(str(verified), encoding="utf-8")
