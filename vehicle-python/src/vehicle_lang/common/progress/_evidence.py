"""
The result of deciding a property, and the evidence for it.

A property is a boolean expression over query sets, each of which comes from a
single top-level quantifier in the specification, e.g.
`(exists x . ...) and (forall y . ...)`. Negation is pushed inside the query
sets, so the query sets that decide a property all have the same truth value as
the property itself: a conjunction is true because all of its conjuncts are, and
false because one of them is, and dually for a disjunction. The evidence is
therefore a flat sequence rather than a tree, and the evidence that a property
is true is of different types to the evidence that it is false.

A property may also be undecided, e.g. because `search` did not find a
counterexample, which does not show that none exists. Properties are combined
as in Kleene's three-valued logic: a conjunction is false if any conjunct is
false, and otherwise undecided if any conjunct is undecided, and dually for a
disjunction.
"""

from dataclasses import dataclass
from typing import Any, Dict, Generic, Optional, Sequence, Tuple, Type, TypeVar, Union

from typing_extensions import TypeAlias

from ..compiler._haskell.verification import QueryAddress
from ._values import QuantifiedVariableAssignment, V

################################################################################
# Evidence that a property is true


@dataclass(frozen=True)
class WitnessFound(Generic[V]):
    """
    An `exists` is true, as values were found that satisfy its body.

    This is also the evidence for an expression without quantifiers that needed
    the solver, e.g. `f 0 > 1`, in which case there are no variables.
    """

    # The satisfiable query.
    query: QueryAddress
    # The quantified variables, keyed by their names, in the order in which they
    # are bound.
    variables: Dict[str, QuantifiedVariableAssignment[V]]


@dataclass(frozen=True)
class NoCounterexampleExists:
    """A `forall` is true, as the solver proved that nothing violates its body."""

    # The queries, all of which are unsatisfiable.
    queries: Tuple[QueryAddress, ...]
    # The names of the quantified variables, in the order in which they are bound.
    variables: Tuple[str, ...]


################################################################################
# Evidence that a property is false


@dataclass(frozen=True)
class CounterexampleFound(Generic[V]):
    """A `forall` is false, as values were found that violate its body."""

    # The satisfiable query.
    query: QueryAddress
    # The quantified variables, keyed by their names, in the order in which they
    # are bound.
    variables: Dict[str, QuantifiedVariableAssignment[V]]


@dataclass(frozen=True)
class NoWitnessExists:
    """
    An `exists` is false, as the solver proved that nothing satisfies its body.

    This is also the evidence for an expression without quantifiers that needed
    the solver, e.g. `f 0 > 1`, in which case there are no variables.
    """

    # The queries, all of which are unsatisfiable.
    queries: Tuple[QueryAddress, ...]
    # The names of the quantified variables, in the order in which they are bound.
    variables: Tuple[str, ...]


################################################################################
# Evidence that a property is undecided


@dataclass(frozen=True)
class NoCounterexampleFound:
    """
    A `forall` is undecided, as no counterexample was found, but neither was it
    shown that none exists, e.g. because the solver could not decide one of the
    queries, because one of them was not selected to be run, or because
    `search` never shows that none exists.
    """

    # The queries, none of which were found to be satisfiable.
    queries: Tuple[QueryAddress, ...]
    # The names of the quantified variables, in the order in which they are bound.
    variables: Tuple[str, ...]


@dataclass(frozen=True)
class NoWitnessFound:
    """
    An `exists` is undecided, as no witness was found, but neither was it shown
    that none exists, e.g. because the solver could not decide one of the
    queries, because one of them was not selected to be run, or because
    `search` never shows that none exists.
    """

    # The queries, none of which were found to be satisfiable.
    queries: Tuple[QueryAddress, ...]
    # The names of the quantified variables, in the order in which they are bound.
    variables: Tuple[str, ...]


################################################################################
# Results

_Found = TypeVar("_Found", bound=Union[WitnessFound[Any], CounterexampleFound[Any]])


def _single(
    evidence: Sequence[object], kind: Type[_Found], expected: str
) -> Optional[_Found]:
    """
    The only evidence, if it is of the given kind, or `None` if there is no
    evidence.

    :raises ValueError: otherwise, as the property is not a single quantifier
        of the expected kind.
    """
    if not evidence:
        return None
    if len(evidence) == 1 and isinstance(evidence[0], kind):
        return evidence[0]
    raise ValueError(
        f"the property is not a single {expected}, so it does not have a single "
        f"{kind.__name__.removesuffix('Found').lower()}: see `evidence` instead"
    )


@dataclass(frozen=True)
class Verified(Generic[V]):
    """The property is true."""

    # Everything that was needed to show it, in the order in which it was found.
    # Empty if the property was decided during compilation.
    evidence: Tuple[Union[WitnessFound[V], NoCounterexampleExists], ...]

    def witness(self) -> Optional[WitnessFound[V]]:
        """
        The witness for a property that is of the form of a single `exists`, e.g.
        `exists x . ...`.

        :returns: `None` if the property was decided during compilation, otherwise the witness.
        :raises ValueError: if the property is not a single `exists`, e.g. it is a `forall` or has several quantifiers.
        """
        return _single(self.evidence, WitnessFound, "`exists`")


@dataclass(frozen=True)
class Falsified(Generic[V]):
    """The property is false."""

    # Everything that was needed to show it, in the order in which it was found.
    # Empty if the property was decided during compilation.
    evidence: Tuple[Union[CounterexampleFound[V], NoWitnessExists], ...]

    def counterexample(self) -> Optional[CounterexampleFound[V]]:
        """
        The counterexample for a property that is of the form of a `forall`, e.g. `forall x . ...`.

        :returns: `None` if the property was decided during compilation, otherwise the counterexample.
        :raises ValueError: if the property is not a single `forall`, e.g. it is an `exists` or has several quantifiers.
        """
        return _single(self.evidence, CounterexampleFound, "`forall`")


@dataclass(frozen=True)
class Inconclusive:
    """
    The property is undecided: it was neither shown to be true nor to be false.
    """

    # The quantifiers that were not decided, and which therefore leave the
    # property undecided, in the order in which they were tried. The other
    # quantifiers, which were decided, are not included.
    evidence: Tuple[Union[NoCounterexampleFound, NoWitnessFound], ...]


PropertyResult: TypeAlias = Union[Verified[V], Falsified[V], Inconclusive]
