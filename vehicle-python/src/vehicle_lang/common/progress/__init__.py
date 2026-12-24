"""
The progress events produced by the runs of `vehicle_lang.verification.verify`
and `vehicle_lang.searching.search`, and the results and evidence that they
carry.

Both functions decide the properties of a specification, and report their
progress in the same way, so that the same code can consume either. Each
property gives rise to one or more individual properties (e.g. via `foreach`),
and each individual property is decided by running a number of queries.

It is guaranteed that:
    - The first event is a RunStart event.
    - The last event is a RunFinish event.
    - For every MultiPropertyStart event, there is a corresponding MultiPropertyFinish event with the same property_name.
    - For every PropertyStart event, there is a corresponding PropertyFinish or QueryError event with the same property.
      A QueryError event means that the property could not be decided because of a failure, and its `failure` says why.
    - For every QueryStart event, there is a corresponding QueryFinish or QueryError event with the same query_address.
    - A PropertyStart event gives the number of queries in the property, `total_queries`. If the property ends with a PropertyFinish event,
      each of those queries has exactly one QueryStart event, if it was run, or QuerySkipped event, whose `reason` says why it was not, in between.
      If it ends with a QueryError event, the queries that had not yet been run or skipped are not reported.
    - If only some of the properties were selected, with the `select` argument, then there are no events for the others.
    - Every event has a `timestamp`, the time at which it happened, as given by `time.time()`.
    - Higher-level property events (RunStart, MultiPropertyStart, PropertyStart) always start before lower-level property events, and finish after lower-level property events. For example, if a PropertyStart event for property P occurs between a MultiPropertyStart event for property P and its corresponding MultiPropertyFinish event, then the corresponding PropertyFinish event for property P also occurs between the same MultiPropertyStart and MultiPropertyFinish events.
Other than that, the order is not guaranteed, and in particular, events from different properties may be interleaved in any order.

If the run is cancelled then the events end wherever it was cancelled, so the
run, and any multi-properties, properties and queries that had started, have
no events that finish them.

New kinds of event may be added in future, so code that consumes the events should ignore the events that it does not recognise.

The result of a property, in its PropertyFinish event, is `Verified` if it was
shown to be true, `Falsified` if it was shown to be false, and `Inconclusive`
otherwise, e.g. if the solver could not decide one of its queries, if one of
its queries that was needed was not selected to be run, or if `search` did not find a counterexample, which does not show that none exists.
"""

from ..compiler._haskell.verification import PropertyAddress as PropertyAddress
from ..compiler._haskell.verification import QueryAddress as QueryAddress
from ._events import MultiPropertyFinish as MultiPropertyFinish
from ._events import MultiPropertyStart as MultiPropertyStart
from ._events import ProgressEvent as ProgressEvent
from ._events import PropertyFinish as PropertyFinish
from ._events import PropertyStart as PropertyStart
from ._events import QueryError as QueryError
from ._events import QueryFailure as QueryFailure
from ._events import QueryFinish as QueryFinish
from ._events import QueryResult as QueryResult
from ._events import QuerySatisfied as QuerySatisfied
from ._events import QuerySkipped as QuerySkipped
from ._events import QueryStart as QueryStart
from ._events import QueryUndecided as QueryUndecided
from ._events import QueryUnsatisfiable as QueryUnsatisfiable
from ._events import QueryVariableAssignment as QueryVariableAssignment
from ._events import RunFinish as RunFinish
from ._events import RunStart as RunStart
from ._events import SkipReason as SkipReason
from ._evidence import CounterexampleFound as CounterexampleFound
from ._evidence import Falsified as Falsified
from ._evidence import Inconclusive as Inconclusive
from ._evidence import NoCounterexampleExists as NoCounterexampleExists
from ._evidence import NoCounterexampleFound as NoCounterexampleFound
from ._evidence import NoWitnessExists as NoWitnessExists
from ._evidence import NoWitnessFound as NoWitnessFound
from ._evidence import PropertyResult as PropertyResult
from ._evidence import Verified as Verified
from ._evidence import WitnessFound as WitnessFound
from ._run import Run as Run
from ._values import QuantifiedVariableAssignment as QuantifiedVariableAssignment
from ._values import RecordValue as RecordValue
from ._values import WitnessValue as WitnessValue

__all__ = [
    "PropertyAddress",
    "QueryAddress",
    # Runs
    "Run",
    # Events
    "ProgressEvent",
    "RunStart",
    "RunFinish",
    "MultiPropertyStart",
    "MultiPropertyFinish",
    "PropertyStart",
    "PropertyFinish",
    "QueryStart",
    "QueryFinish",
    "QuerySkipped",
    "SkipReason",
    "QueryError",
    # The results of queries
    "QueryResult",
    "QuerySatisfied",
    "QueryUnsatisfiable",
    "QueryUndecided",
    "QueryVariableAssignment",
    "QueryFailure",
    # The results of properties
    "PropertyResult",
    "Verified",
    "Falsified",
    "Inconclusive",
    "WitnessFound",
    "NoCounterexampleExists",
    "CounterexampleFound",
    "NoWitnessExists",
    "NoCounterexampleFound",
    "NoWitnessFound",
    # The values of quantified variables
    "QuantifiedVariableAssignment",
    "RecordValue",
    "WitnessValue",
]
