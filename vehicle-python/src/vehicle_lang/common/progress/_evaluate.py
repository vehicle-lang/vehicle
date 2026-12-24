"""
Decides the properties of a specification, reporting progress as it goes.

The evaluation of the boolean structure of a property is shared between
`verify` and `search`, which differ only in how they decide a single query set,
i.e. a top-level quantifier. Each property is evaluated lazily, from left to
right, skipping the parts whose value cannot change the result.
"""

from abc import ABC, abstractmethod
from dataclasses import dataclass
from typing import (
    Callable,
    Dict,
    Generator,
    Generic,
    Iterable,
    Iterator,
    List,
    Optional,
    Sequence,
    Tuple,
    TypeVar,
    Union,
)

from typing_extensions import TypeAlias

from .._selection import SelectedProperty, SelectorPattern, resolve_selection
from ..compiler._haskell.data import (
    BooleanExpr,
    Conjunct,
    Disjunct,
    MaybeTrivial,
    NonTrivial,
    Query,
    QuerySet,
    Trivial,
    boolean_expr_children,
)
from ..compiler._haskell.verification import PropertyAddress, QueryAddress
from ._events import (
    MultiPropertyFinish,
    MultiPropertyStart,
    ProgressEvent,
    PropertyFinish,
    PropertyStart,
    QuerySkipped,
    RunFinish,
    RunStart,
    SkipReason,
)
from ._evidence import (
    CounterexampleFound,
    Falsified,
    Inconclusive,
    NoCounterexampleExists,
    NoCounterexampleFound,
    NoWitnessExists,
    NoWitnessFound,
    PropertyResult,
    Verified,
    WitnessFound,
)
from ._values import QuantifiedVariableAssignment, V

# The contents of a query set, as each backend represents it.
L = TypeVar("L")
L_contra = TypeVar("L_contra", contravariant=True)

################################################################################
# Deciding query sets


@dataclass(frozen=True)
class QuerySetSatisfied(Generic[V]):
    """The query set is satisfiable, as shown by one of its queries."""

    query: QueryAddress
    # The quantified variables, keyed by their names, in the order in which they
    # are bound.
    variables: Dict[str, QuantifiedVariableAssignment[V]]


@dataclass(frozen=True)
class QuerySetUnsatisfiable:
    """It was proved that none of the queries in the query set are satisfiable."""

    queries: Tuple[QueryAddress, ...]
    # The names of the quantified variables, in the order in which they are bound.
    variables: Tuple[str, ...]


@dataclass(frozen=True)
class QuerySetUndecided:
    """
    None of the queries in the query set were found to be satisfiable, but not
    all of them were proved to be unsatisfiable.
    """

    queries: Tuple[QueryAddress, ...]
    # The names of the quantified variables, in the order in which they are bound.
    variables: Tuple[str, ...]


QuerySetOutcome: TypeAlias = Union[
    QuerySetSatisfied[V], QuerySetUnsatisfiable, QuerySetUndecided
]


class PropertyErrored(Exception):
    """
    Raised by `QuerySetDecider.decide`, after it has produced a `QueryError`
    event, when a query was not decided because of a failure, which leaves its
    property undecided.
    """


class QuerySetDecider(ABC, Generic[L_contra, V]):
    """How a backend decides the query sets of a property."""

    @abstractmethod
    def query_addresses(self, query_set: L_contra) -> Sequence[QueryAddress]:
        """The addresses of the queries in the query set, in order."""

    @abstractmethod
    def decide(
        self, query_set: L_contra, selected: SelectedProperty
    ) -> Generator[ProgressEvent, None, QuerySetOutcome[V]]:
        """
        Decides whether the query set is satisfiable, producing a `QueryStart`
        event followed by a `QueryFinish` event for each query that it runs and
        a `QuerySkipped` event, given by `skip_query`, for each query that it
        does not, in order.

        Only the queries that are selected are run. The others are undecided,
        so the query set is only unsatisfiable if all of its queries are
        selected.

        :raises PropertyErrored: after producing a `QueryError` event in place
            of the `QueryFinish` event of a query, if the query could not be
            decided because of a failure. The remaining queries are not
            reported.
        """


def skip_query(selected: SelectedProperty, address: QueryAddress) -> QuerySkipped:
    """The event for a query of the selected property that is not run."""
    if selected.includes(address):
        return QuerySkipped(address, SkipReason.NOT_NEEDED)
    return QuerySkipped(address, SkipReason.NOT_SELECTED)


################################################################################
# Evaluating properties

# The boolean structure of a property, as each backend represents it.
PropertyTree: TypeAlias = MaybeTrivial[BooleanExpr[QuerySet[L]]]

# Called with the result of each property, or `None` if a query failed, before
# its `PropertyFinish` event is produced. It is not called for a property that
# is left undecided when only some of its queries are selected, so that the
# result of an earlier run is not replaced by a less informative one.
ResultRecorder: TypeAlias = Callable[
    [PropertyAddress, Optional[PropertyResult[V]]], None
]


def evaluate_run(
    properties: Iterable[Tuple[str, Sequence[PropertyAddress]]],
    selectors: Optional[Sequence[SelectorPattern]],
    property_tree: Callable[[PropertyAddress], PropertyTree[L]],
    decider: QuerySetDecider[L, V],
    record_result: ResultRecorder[V],
) -> Iterator[ProgressEvent]:
    """
    Decides the selected properties of a specification. The selection is
    resolved before any event is produced, so problems with it are raised
    directly.

    :param properties: the name of each property in the specification, and the
        addresses of the individual properties that it gives rise to, e.g. via
        `foreach`.
    :param selectors: which properties and queries to run, or `None` to run
        them all.
    :param property_tree: the boolean structure of an individual property.
    :param decider: how to decide the query sets of the properties.
    :param record_result: called with the result of each individual property.
    :raises InvalidSelectorError: if a selector selects a property or query that
        does not exist.
    """
    selection = resolve_selection(
        selectors,
        properties,
        lambda address: _query_addresses(decider, property_tree(address)),
    )
    return _evaluate_selection(selection, property_tree, decider, record_result)


def _evaluate_selection(
    selection: Iterable[Tuple[str, Sequence[SelectedProperty]]],
    property_tree: Callable[[PropertyAddress], PropertyTree[L]],
    decider: QuerySetDecider[L, V],
    record_result: ResultRecorder[V],
) -> Iterator[ProgressEvent]:
    yield RunStart()
    for name, properties in selection:
        yield MultiPropertyStart(name)
        for selected in properties:
            tree = property_tree(selected.address)
            yield from _evaluate_property(selected, tree, decider, record_result)
        yield MultiPropertyFinish(name)
    yield RunFinish()


def _evaluate_property(
    selected: SelectedProperty,
    tree: PropertyTree[L],
    decider: QuerySetDecider[L, V],
    record_result: ResultRecorder[V],
) -> Iterator[ProgressEvent]:
    address = selected.address
    yield PropertyStart(address, len(_query_addresses(decider, tree)))
    try:
        if isinstance(tree, Trivial):
            result: PropertyResult[V] = Verified(()) if tree.value else Falsified(())
        else:
            assert isinstance(tree, NonTrivial)
            result = yield from _evaluate_boolean_expr(decider, selected, tree.value)
    except PropertyErrored:
        # The `QueryError` event takes the place of the `PropertyFinish`
        # event. The queries that were not run are not reported as skipped, as
        # the property has already ended.
        if selected.only is None:
            record_result(address, None)
        return
    if selected.only is None or not isinstance(result, Inconclusive):
        record_result(address, result)
    yield PropertyFinish(address, result)


def _query_addresses(
    decider: QuerySetDecider[L, V], tree: PropertyTree[L]
) -> List[QueryAddress]:
    if isinstance(tree, Trivial):
        return []
    assert isinstance(tree, NonTrivial)
    return _expr_query_addresses(decider, tree.value)


def _expr_query_addresses(
    decider: QuerySetDecider[L, V], expr: BooleanExpr[QuerySet[L]]
) -> List[QueryAddress]:
    if isinstance(expr, Query):
        return list(decider.query_addresses(expr.value.querySet))
    return [
        address
        for child in boolean_expr_children(expr)
        for address in _expr_query_addresses(decider, child)
    ]


def _skip(
    decider: QuerySetDecider[L, V],
    selected: SelectedProperty,
    exprs: Iterable[BooleanExpr[QuerySet[L]]],
) -> Iterator[ProgressEvent]:
    for expr in exprs:
        for address in _expr_query_addresses(decider, expr):
            yield skip_query(selected, address)


_Undecided: TypeAlias = Union[NoCounterexampleFound, NoWitnessFound]


def _evaluate_boolean_expr(
    decider: QuerySetDecider[L, V],
    selected: SelectedProperty,
    expr: BooleanExpr[QuerySet[L]],
) -> Generator[ProgressEvent, None, PropertyResult[V]]:
    if isinstance(expr, Query):
        return (yield from _evaluate_query_set(decider, selected, expr.value))
    undecided: List[_Undecided] = []
    if isinstance(expr, Conjunct):
        # The first false conjunct is enough to show that the conjunction is
        # false, but every conjunct is needed to show that it is true.
        conjuncts = expr.conjuncts.unConjunctAll
        true_evidence: List[Union[WitnessFound[V], NoCounterexampleExists]] = []
        for index, conjunct in enumerate(conjuncts):
            result = yield from _evaluate_boolean_expr(decider, selected, conjunct)
            if isinstance(result, Falsified):
                yield from _skip(decider, selected, conjuncts[index + 1 :])
                return result
            if isinstance(result, Inconclusive):
                undecided.extend(result.evidence)
            else:
                true_evidence.extend(result.evidence)
        if undecided:
            return Inconclusive(tuple(undecided))
        return Verified(tuple(true_evidence))
    # Dually, the first true disjunct is enough to show that the disjunction is
    # true, but every disjunct is needed to show that it is false.
    assert isinstance(expr, Disjunct)
    disjuncts = expr.disjuncts.unDisjunctAll
    false_evidence: List[Union[CounterexampleFound[V], NoWitnessExists]] = []
    for index, disjunct in enumerate(disjuncts):
        result = yield from _evaluate_boolean_expr(decider, selected, disjunct)
        if isinstance(result, Verified):
            yield from _skip(decider, selected, disjuncts[index + 1 :])
            return result
        if isinstance(result, Inconclusive):
            undecided.extend(result.evidence)
        else:
            false_evidence.extend(result.evidence)
    if undecided:
        return Inconclusive(tuple(undecided))
    return Falsified(tuple(false_evidence))


def _evaluate_query_set(
    decider: QuerySetDecider[L, V],
    selected: SelectedProperty,
    query_set: QuerySet[L],
) -> Generator[ProgressEvent, None, PropertyResult[V]]:
    outcome = yield from decider.decide(query_set.querySet, selected)
    # A `forall` is compiled to the negation of a query set that looks for a
    # counterexample.
    negated = query_set.negated
    if isinstance(outcome, QuerySetSatisfied):
        if negated:
            return Falsified((CounterexampleFound(outcome.query, outcome.variables),))
        return Verified((WitnessFound(outcome.query, outcome.variables),))
    if isinstance(outcome, QuerySetUnsatisfiable):
        if negated:
            return Verified(
                (NoCounterexampleExists(outcome.queries, outcome.variables),)
            )
        return Falsified((NoWitnessExists(outcome.queries, outcome.variables),))
    assert isinstance(outcome, QuerySetUndecided)
    if negated:
        return Inconclusive(
            (NoCounterexampleFound(outcome.queries, outcome.variables),)
        )
    return Inconclusive((NoWitnessFound(outcome.queries, outcome.variables),))
