"""
Searches for witnesses and counterexamples to the properties of a
specification, reporting progress as it goes.

The boolean structure of each property is evaluated by
`vehicle_lang.common.progress._evaluate`, and each of its query sets is decided by
searching for a witness of each of its queries in turn until one is found. A
search that does not find a witness does not show that none exists, so a query
set is never shown to be unsatisfiable.
"""

from __future__ import annotations

from dataclasses import dataclass
from functools import partial
from typing import (
    Any,
    Callable,
    Dict,
    Generator,
    Generic,
    Iterator,
    List,
    Mapping,
    Optional,
    Sequence,
    Tuple,
    cast,
)

from typing_extensions import override

from ..backend.abstract._builtins import Tensor
from ..backend.abstract._samplers import ABCSampler
from ..backend.abstract._translation import py_identifier
from ..common._cache import SearchCache, property_status
from ..common._selection import SelectedProperty, SelectorPattern
from ..common.compiler._haskell.data import (
    DisjunctAll,
)
from ..common.compiler._haskell.program import (
    RecordDomain,
    SearchQuery,
    SearchUserVariable,
    TensorDomain,
)
from ..common.compiler._haskell.verification import PropertyAddress, QueryAddress
from ..common.progress import (
    ProgressEvent,
    PropertyResult,
    QuantifiedVariableAssignment,
    QueryFinish,
    QuerySatisfied,
    QueryStart,
    QueryUndecided,
    WitnessValue,
)
from ..common.progress._evaluate import (
    PropertyTree,
    QuerySetDecider,
    QuerySetOutcome,
    QuerySetSatisfied,
    QuerySetUndecided,
    evaluate_run,
    skip_query,
)
from ..common.progress._run import Execution
from ..common.progress._values import ReconstructionError, witness_value


@dataclass
class CompiledSearchVariable(Generic[Tensor]):
    """
    A variable of a search, with its dimensions and bounds compiled to values
    of the backend's library.
    """

    name: str
    dims: Any
    lower_bound: Tensor
    upper_bound: Tensor


@dataclass
class CompiledSearch(Generic[Tensor]):
    """A specification compiled for searching."""

    # The compiled functions, i.e. the loss of each search declaration and the
    # function that checks whether a candidate is a witness, keyed by name.
    functions: dict[str, Any]
    # The name of each property declaration, and the addresses of the
    # individual properties that it gives rise to, e.g. via `foreach`.
    properties: Sequence[Tuple[str, Sequence[PropertyAddress]]]
    # The boolean structure of each individual property.
    trees: Mapping[PropertyAddress, PropertyTree[DisjunctAll[SearchQuery]]]
    # The variables of each search declaration, in the order in which they are
    # bound, keyed by the name of the declaration.
    variables: dict[str, List[CompiledSearchVariable[Tensor]]]


class SearchExecution(Execution):
    """
    The execution of a search for a counterexample or witness for each
    property in a specification, which records the result of each individual
    property in the cache.

    It cannot be interrupted while it is searching for a witness of a query,
    so a cancelled run of it stops at its next event.
    """

    def __init__(
        self,
        compiled_search: CompiledSearch[Tensor],
        cache: SearchCache,
        samplers: Mapping[str, ABCSampler[Any, Tensor]],
        num_restarts: int,
        selectors: Optional[Sequence[SelectorPattern]],
    ) -> None:
        """
        :param compiled_search: the specification compiled for searching.
        :param cache: the cache that it was compiled into.
        :param samplers: the samplers to use for each variable to optimise.
        :param num_restarts: the number of times to search for a witness of
            each query before giving up.
        :param selectors: which properties and queries to search, or `None` to
            search them all.
        :raises InvalidSelectorError: if a selector selects a property or query
            that does not exist.
        """
        self._events = evaluate_run(
            compiled_search.properties,
            selectors,
            compiled_search.trees.__getitem__,
            _QuerySetSearcher(compiled_search, samplers, num_restarts),
            partial(_record_result, cache),
        )

    @override
    def events(self) -> Iterator[ProgressEvent]:
        return self._events

    @override
    def close(self) -> None:
        pass


def _record_result(
    cache: SearchCache,
    address: PropertyAddress,
    result: Optional[PropertyResult[Any]],
) -> None:
    """Records the result of a property in the cache."""
    cache.write_result(address, property_status(result))


@dataclass(frozen=True)
class _QuerySetSearcher(QuerySetDecider[DisjunctAll[SearchQuery], Tensor]):
    """Decides a query set by searching for a witness of each query in turn."""

    compiled_search: CompiledSearch[Tensor]
    samplers: Mapping[str, ABCSampler[Any, Tensor]]
    num_restarts: int

    @override
    def query_addresses(
        self, query_set: DisjunctAll[SearchQuery]
    ) -> Sequence[QueryAddress]:
        return [query.searchQueryAddress for query in query_set.unDisjunctAll]

    @override
    def decide(
        self, query_set: DisjunctAll[SearchQuery], selected: SelectedProperty
    ) -> Generator[ProgressEvent, None, QuerySetOutcome[Tensor]]:
        queries = query_set.unDisjunctAll
        for index, query in enumerate(queries):
            if not selected.includes(query.searchQueryAddress):
                yield skip_query(selected, query.searchQueryAddress)
                continue
            yield QueryStart(query.searchQueryAddress)
            witness = self._find_witness(query.searchQueryName)
            if witness is None:
                yield QueryFinish(query.searchQueryAddress, QueryUndecided())
                continue
            yield QueryFinish(query.searchQueryAddress, QuerySatisfied())
            for skipped in queries[index + 1 :]:
                yield skip_query(selected, skipped.searchQueryAddress)
            return QuerySetSatisfied(
                query.searchQueryAddress, self._witness_variables(query, witness)
            )

        # The variables of the query set, which are those of its queries.
        names = dict.fromkeys(
            variable.searchVariableName
            for query in queries
            for variable in query.searchQueryVariables
        )
        return QuerySetUndecided(
            tuple(query.searchQueryAddress for query in queries), tuple(names)
        )

    def _find_witness(self, name: str) -> Optional[Dict[str, Tensor]]:
        """A witness of the query, if one is found within the restarts."""
        functions = self.compiled_search.functions
        loss_fn = _with_variable_names(functions[name])
        bool_fn = _with_variable_names(functions[f"{name}_bool"])
        variables = self.compiled_search.variables[name]
        for _ in range(self.num_restarts):
            candidate = _optimise_candidate(variables, loss_fn, self.samplers)
            # Check whether the candidate found by gradient descent is a witness.
            if bool(bool_fn(**candidate)):
                return candidate
        return None

    def _witness_variables(
        self, query: SearchQuery, witness: Dict[str, Tensor]
    ) -> Dict[str, QuantifiedVariableAssignment[Tensor]]:
        """
        The values of the quantified variables in the witness, keyed by their
        names in the specification. The variables of the search are matched
        with those of the query by position, as the names of the variables of
        the search may have been changed to make them unique.
        """
        user_variables = query.searchQueryVariables
        search_variables = self.compiled_search.variables[query.searchQueryName]
        if len(user_variables) != len(search_variables):
            raise ReconstructionError(
                f"the search {query.searchQueryName} has "
                f"{len(search_variables)} variables but its query has "
                f"{len(user_variables)}"
            )
        return {
            user_variable.searchVariableName: QuantifiedVariableAssignment(
                user_variable.searchVariableType,
                _user_variable_value(user_variable, witness[search_variable.name]),
            )
            for user_variable, search_variable in zip(user_variables, search_variables)
        }


def _user_variable_value(
    variable: SearchUserVariable, value: Tensor
) -> WitnessValue[Tensor]:
    """
    Converts the value of a variable back into the form that the variable had
    in the specification, e.g. a record.
    """
    domain = variable.searchVariableDomain
    if isinstance(domain, TensorDomain):
        return value
    assert isinstance(domain, RecordDomain)
    return witness_value(
        variable.searchVariableName, domain.representation, value, _unstack
    )


def _unstack(tensor: Tensor) -> Sequence[Tensor]:
    """Splits a tensor of the backend along its first dimension."""
    return list(cast(Any, tensor))


def _with_variable_names(fn: Callable[..., Any]) -> Callable[..., Any]:
    """Allows a compiled query to be called with the names of the variables in
    the specification, which may not be valid Python identifiers (e.g. `r.a`)."""
    return lambda **inputs: fn(
        **{py_identifier(name): value for name, value in inputs.items()}
    )


def _optimise_candidate(
    variables: Sequence[CompiledSearchVariable[Tensor]],
    loss_fn: Callable[..., Any],
    samplers: Mapping[str, ABCSampler[Any, Tensor]],
) -> dict[str, Tensor]:
    """
    Uses gradient descent to search for a candidate witness, i.e. values of the
    variables that minimise the loss, which must then be checked. A round-robin
    approach is used to find an optimal value for each variable in turn.

    Args:
        variables: The name, dims, lower bound and upper bound of each variable to optimise
        loss_fn: A callable representing the loss function to minimise
        samplers: A dictionary of Sampler objects for each variable to optimise, which
            also give the starting value of each variable
    Returns:
        A dictionary containing the optimised value of each variable
    """

    # Helper function to update current inputs after optimising a variable
    def update_current_inputs(
        current_inputs: dict[str, Tensor],
        variable: CompiledSearchVariable[Tensor],
        value: Tensor,
    ) -> dict[str, Tensor]:
        new_inputs = current_inputs.copy()
        new_inputs[variable.name] = value
        return new_inputs

    # Set starting points for all variables
    current_inputs = {
        variable.name: samplers[variable.name].initial_point(
            variable.dims, variable.lower_bound, variable.upper_bound
        )
        for variable in variables
    }

    # Find an optimal value for each variable one at a time while keeping all
    # other variables constant
    for variable in variables:
        sampler = samplers[variable.name]
        _, new_values = sampler.get_loss_and_input(
            dims=variable.dims,
            lower_bound=variable.lower_bound,
            upper_bound=variable.upper_bound,
            search_lambda=lambda value: loss_fn(
                **update_current_inputs(current_inputs, variable, value)
            ),
        )
        # The sampler gives a batch of values, of which the first is used.
        new_value: Tensor = cast(Any, new_values)[0]
        current_inputs = update_current_inputs(current_inputs, variable, new_value)

    return current_inputs
