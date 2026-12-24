"""
Selecting which of the properties of a specification, and which of their
queries, are run by `verify` and `search`.
"""

import re
from dataclasses import dataclass
from typing import (
    Callable,
    Dict,
    FrozenSet,
    Iterable,
    List,
    Optional,
    Sequence,
    Set,
    Tuple,
    Union,
)

from typing_extensions import TypeAlias

from .compiler._haskell.verification import (
    PropertyAddress,
    QueryAddress,
    format_property,
)
from .compiler.error import VehicleError

# What a user gives to select something to run: the address of a property or
# query, e.g. from an event, or the same written as a string:
#
# - `p` selects every individual property of the declaration `p`;
# - `p[3]` selects the element of `p` at index 3, or every element under it if
#   `p` has more dimensions;
# - `p[3]:2` selects query 2 of the individual property `p[3]`.
Selector: TypeAlias = Union[str, PropertyAddress, QueryAddress]


@dataclass(eq=False)
class InvalidSelectorError(VehicleError):
    """
    Raised when a selector is not of the right form, or selects a property or
    query that does not exist.
    """

    selector: str
    reason: str

    def __str__(self) -> str:
        return f"The selector '{self.selector}' is not valid: {self.reason}."


################################################################################
# Parsing


@dataclass(frozen=True)
class SelectorPattern:
    """
    A parsed selector, which may match several individual properties, and which
    is only resolved to their addresses once the specification is compiled.
    """

    name: str
    # The leading indices of the properties selected, outermost first, unlike
    # those of a `PropertyAddress`.
    indices: Tuple[int, ...]
    # The number of the query selected, or `None` if they all are.
    query: Optional[int]

    def __str__(self) -> str:
        name = format_property(self.name, self.indices)
        return name if self.query is None else f"{name}:{self.query}"


_SELECTOR = re.compile(r"([^!:\[\]\s]+)(?:\[([0-9]+(?:, *[0-9]+)*)\])?(?::([0-9]+))?")


def parse_selector(selector: Selector) -> SelectorPattern:
    """:raises InvalidSelectorError: if it is a string that is not of the right form."""
    if isinstance(selector, QueryAddress):
        return SelectorPattern(
            selector.property.propertyName,
            _outermost_first(selector.property),
            selector.queryID,
        )
    if isinstance(selector, PropertyAddress):
        return SelectorPattern(selector.propertyName, _outermost_first(selector), None)
    match = _SELECTOR.fullmatch(selector)
    if match is None:
        raise InvalidSelectorError(
            selector,
            "expected the name of a property, optionally followed by indices "
            "and the number of a query, e.g. 'p', 'p[3]' or 'p[3]:2'",
        )
    name, indices, query = match.groups()
    return SelectorPattern(
        name,
        () if indices is None else tuple(map(int, indices.split(","))),
        None if query is None else int(query),
    )


def parse_selectors(
    selectors: Optional[Iterable[Selector]],
) -> Optional[Tuple[SelectorPattern, ...]]:
    """
    Parses the selectors given by a user, where `None` selects everything.

    :raises InvalidSelectorError: if any are not of the right form.
    :raises TypeError: if given a single string, which is itself an iterable of
        strings and so is not rejected by type checkers.
    """
    if selectors is None:
        return None
    if isinstance(selectors, str):
        raise TypeError(
            f"Expected a sequence of selectors, not a string. Use [{selectors!r}]."
        )
    return tuple(parse_selector(selector) for selector in selectors)


def _outermost_first(address: PropertyAddress) -> Tuple[int, ...]:
    return tuple(reversed(address.propertyIndices))


################################################################################
# Resolving


@dataclass(frozen=True)
class SelectedProperty:
    """An individual property to run, and which of its queries to run."""

    address: PropertyAddress
    # The queries to run if only some of them are selected, or `None` if they
    # all are.
    only: Optional[FrozenSet[QueryAddress]]

    def includes(self, query: QueryAddress) -> bool:
        """Whether the query, which belongs to the property, is selected."""
        return self.only is None or query in self.only


def resolve_selection(
    selectors: Optional[Sequence[SelectorPattern]],
    properties: Iterable[Tuple[str, Sequence[PropertyAddress]]],
    query_addresses: Callable[[PropertyAddress], Sequence[QueryAddress]],
) -> List[Tuple[str, List[SelectedProperty]]]:
    """
    Finds everything selected by at least one of the selectors, in the order of
    the properties.

    :param selectors: the selectors, or `None` to select everything.
    :param properties: the name of each property declaration, and the addresses
        of the individual properties that it gives rise to.
    :param query_addresses: the addresses of the queries of a property. Only
        called for the properties whose queries are individually selected.
    :raises InvalidSelectorError: if a selector selects a property or query that
        does not exist.
    """
    declarations = dict(properties)
    if selectors is None:
        return [
            (name, [SelectedProperty(address, None) for address in addresses])
            for name, addresses in declarations.items()
        ]

    names: Set[str] = set()
    whole: Set[PropertyAddress] = set()
    partial: Dict[PropertyAddress, List[SelectorPattern]] = {}
    for selector in selectors:
        addresses = _matching_addresses(selector, declarations)
        names.add(selector.name)
        if selector.query is None:
            whole.update(addresses)
        elif [_outermost_first(address) for address in addresses] == [selector.indices]:
            partial.setdefault(addresses[0], []).append(selector)
        else:
            raise InvalidSelectorError(
                str(selector),
                f"a query must belong to an individual property, but "
                f"'{selector.name}' has more indices than were given",
            )

    only = {
        address: _selected_queries(address, group, query_addresses(address))
        for address, group in partial.items()
    }
    return [
        (
            name,
            [
                SelectedProperty(a, None if a in whole else only[a])
                for a in addresses
                if a in whole or a in only
            ],
        )
        for name, addresses in declarations.items()
        if name in names
    ]


def _matching_addresses(
    selector: SelectorPattern,
    declarations: Dict[str, Sequence[PropertyAddress]],
) -> List[PropertyAddress]:
    addresses = declarations.get(selector.name)
    if addresses is None:
        available = ", ".join(f"'{name}'" for name in declarations)
        raise InvalidSelectorError(
            str(selector),
            f"there is no property '{selector.name}', only {available}",
        )
    depth = len(selector.indices)
    matching = [a for a in addresses if _outermost_first(a)[:depth] == selector.indices]
    if not matching and depth > 0:
        if not addresses:
            reason = f"'{selector.name}' is empty"
        elif addresses[0].propertyIndices:
            reason = (
                f"the elements of '{selector.name}' are '{addresses[0]}' "
                f"to '{addresses[-1]}'"
            )
        else:
            reason = f"'{selector.name}' is a single property, and has no indices"
        raise InvalidSelectorError(str(selector), reason)
    return matching


def _selected_queries(
    address: PropertyAddress,
    selectors: Sequence[SelectorPattern],
    queries: Sequence[QueryAddress],
) -> Optional[FrozenSet[QueryAddress]]:
    """The queries selected, or `None` if they are all of those of the property."""
    by_number = {query.queryID: query for query in queries}
    selected: Set[QueryAddress] = set()
    for selector in selectors:
        assert selector.query is not None
        if selector.query not in by_number:
            if queries:
                reason = f"the queries of '{address}' are 1 to {len(queries)}"
            else:
                reason = (
                    f"'{address}' has no queries, as it was decided during compilation"
                )
            raise InvalidSelectorError(str(selector), reason)
        selected.add(by_number[selector.query])
    return None if len(selected) == len(queries) else frozenset(selected)
