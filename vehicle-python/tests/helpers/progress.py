"""Checks on the progress events of `verify` and `search`."""

from typing import Any, Dict, List, Optional

from vehicle_lang.common.progress import (
    Falsified,
    MultiPropertyFinish,
    MultiPropertyStart,
    ProgressEvent,
    PropertyAddress,
    PropertyFinish,
    PropertyResult,
    PropertyStart,
    QueryAddress,
    QueryError,
    QueryFinish,
    QuerySkipped,
    QueryStart,
    RunFinish,
    RunStart,
)


def check_event_order(events: List[ProgressEvent]) -> None:
    """Checks the guarantees on the order of events given in `vehicle_lang.common.progress`."""
    assert isinstance(events[0], RunStart)
    assert isinstance(events[-1], RunFinish)
    multi_property: Optional[str] = None
    property: Optional[PropertyAddress] = None
    query: Optional[QueryAddress] = None
    # The number of queries of the current property not yet run or skipped.
    remaining = 0
    for previous, event in zip(events, events[1:]):
        assert previous.timestamp <= event.timestamp
    for event in events[1:-1]:
        if isinstance(event, MultiPropertyStart):
            assert multi_property is None
            multi_property = event.property_name
        elif isinstance(event, MultiPropertyFinish):
            assert property is None and event.property_name == multi_property
            multi_property = None
        elif isinstance(event, PropertyStart):
            assert multi_property == event.property_address.propertyName
            assert property is None
            property = event.property_address
            remaining = event.total_queries
        elif isinstance(event, PropertyFinish):
            assert query is None and event.property_address == property
            # Every query was either run or skipped.
            assert remaining == 0
            property = None
        elif isinstance(event, QueryStart):
            assert query is None and event.query_address.property == property
            query = event.query_address
            remaining -= 1
        elif isinstance(event, QuerySkipped):
            assert query is None and event.query_address.property == property
            remaining -= 1
        elif isinstance(event, QueryFinish):
            assert event.query_address == query
            query = None
        elif isinstance(event, QueryError):
            # Ends both the query and its property.
            assert event.query_address == query
            query = None
            property = None
        else:
            raise AssertionError(f"unexpected event {event}")
    assert multi_property is None and property is None and query is None


def property_results(events: List[ProgressEvent]) -> Dict[str, PropertyResult[Any]]:
    """
    The result of each property, keyed by its name, after checking the order
    of the events. Each property must have a single individual property, i.e.
    must not be declared over a tensor, e.g. via `foreach`.
    """
    check_event_order(events)
    finishes = [e for e in events if isinstance(e, PropertyFinish)]
    results = {e.property_address.propertyName: e.result for e in finishes}
    assert len(results) == len(finishes)
    return results


def counterexample_values(result: PropertyResult[Any]) -> Dict[str, Any]:
    """
    The values of the variables of the counterexample to a property that is a
    single `forall`, which must have been found.
    """
    assert isinstance(result, Falsified), f"no counterexample was found: {result}"
    counterexample = result.counterexample()
    assert counterexample is not None
    return {name: v.value for name, v in counterexample.variables.items()}
