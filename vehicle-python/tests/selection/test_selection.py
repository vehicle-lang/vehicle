"""Tests for selecting the properties and queries that are run."""

from typing import Any, Dict, List, Optional, Sequence, cast

import pytest
from vehicle_lang.common._selection import (
    InvalidSelectorError,
    Selector,
    SelectorPattern,
    parse_selector,
    parse_selectors,
    resolve_selection,
)
from vehicle_lang.common.progress import PropertyAddress, QueryAddress


def _p(*indices: int) -> PropertyAddress:
    """The element of `p` at the indices, given outermost first."""
    return PropertyAddress("p", tuple(reversed(indices)))


Q = PropertyAddress("q", ())
PROPERTIES = [
    ("p", [_p(i, j) for i in range(2) for j in range(3)]),
    ("q", [Q]),
    ("empty", []),
]


def _queries(address: PropertyAddress) -> List[QueryAddress]:
    return [QueryAddress(number, address) for number in (1, 2, 3)]


def _resolve(
    select: Optional[Sequence[Selector]],
) -> Dict[PropertyAddress, Optional[List[int]]]:
    """The numbers of the queries selected of each property, or `None` for all."""
    selection = resolve_selection(parse_selectors(select), PROPERTIES, _queries)
    return {
        p.address: None if p.only is None else sorted(q.queryID for q in p.only)
        for _, properties in selection
        for p in properties
    }


@pytest.mark.parametrize(
    "selector, expected",
    [
        ("p", SelectorPattern("p", (), None)),
        ("p[3,10]", SelectorPattern("p", (3, 10), None)),
        ("p[3, 10]", SelectorPattern("p", (3, 10), None)),
        ("p[3]:2", SelectorPattern("p", (3,), 2)),
        ("p:2", SelectorPattern("p", (), 2)),
        (_p(1, 2), SelectorPattern("p", (1, 2), None)),
        (QueryAddress(4, _p(1, 2)), SelectorPattern("p", (1, 2), 4)),
    ],
)  # type: ignore[untyped-decorator]
def test_parse(selector: Selector, expected: SelectorPattern) -> None:
    assert parse_selector(selector) == expected
    # Addresses are written as they are printed.
    assert parse_selector(str(expected)) == expected


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "selector",
    ["", "[1]", "p[]", "p[x]", "p[-1]", "p[1", "p[1,]", "p[1][2]", "p!1"]
    + ["p:", "p:1:2", "p:1[2]", "p q", "p\n"],
)
def test_parse_malformed(selector: str) -> None:
    with pytest.raises(InvalidSelectorError, match="expected the name of a property"):
        parse_selector(selector)


def test_parse_single_string() -> None:
    with pytest.raises(TypeError, match=r"Use \['robust'\]"):
        parse_selectors(cast(Any, "robust"))


def test_resolve() -> None:
    everything = {a: None for _, addresses in PROPERTIES for a in addresses}
    assert _resolve(None) == everything
    assert _resolve([]) == {}
    assert _resolve(["q"]) == {Q: None}
    # The outermost index is given first.
    assert _resolve(["p[1]"]) == {_p(1, 0): None, _p(1, 1): None, _p(1, 2): None}
    assert _resolve(["p[1,2]"]) == _resolve([_p(1, 2)]) == {_p(1, 2): None}
    assert _resolve(["empty"]) == {}


def test_resolve_union() -> None:
    assert _resolve(["q:3", "q:1", "q:3"]) == {Q: [1, 3]}
    assert _resolve(["q:1", "q"]) == {Q: None}
    assert _resolve(["q:1", "q:2", "q:3"]) == {Q: None}
    # In the order of the specification, whatever the order of the selectors.
    assert list(_resolve(["q", "p[1,0]", "p[0,1]"])) == [_p(0, 1), _p(1, 0), Q]


@pytest.mark.parametrize(
    "selector, reason",
    [
        ("r", "there is no property 'r', only 'p', 'q', 'empty'"),
        ("p[2]", "the elements of 'p' are 'p[0,0]' to 'p[1,2]'"),
        ("p[0,0,0]", "the elements of 'p' are"),
        ("q[0]", "'q' is a single property, and has no indices"),
        ("empty[0]", "'empty' is empty"),
        ("q:0", "the queries of 'q' are 1 to 3"),
        ("q:4", "the queries of 'q' are 1 to 3"),
        ("p[0]:1", "a query must belong to an individual property"),
    ],
)  # type: ignore[untyped-decorator]
def test_resolve_missing(selector: str, reason: str) -> None:
    with pytest.raises(InvalidSelectorError) as error:
        _resolve([selector])
    assert f"The selector '{selector}' is not valid: {reason}" in str(error.value)
