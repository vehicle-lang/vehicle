"""
The result of verifying a property, and the evidence for it.

A property is a boolean expression over query sets, each of which comes from a
single top-level quantifier in the specification, e.g.
`(exists x . ...) and (forall y . ...)`. Negation is pushed inside the query
sets, so the query sets that decide a property all have the same truth value as
the property itself: a conjunction is true because all of its conjuncts are, and
false because one of them is, and dually for a disjunction. The evidence is
therefore a flat sequence rather than a tree, and the evidence that a property
is true is of different types to the evidence that it is false.
"""

from dataclasses import dataclass
from typing import Dict, Optional, Sequence, Tuple, Type, TypeVar, Union

from typing_extensions import TypeAlias

from ..common.compiler._haskell.verification import QueryAddress
from ._reconstruct import QuantifiedVariableAssignment

################################################################################
# Evidence that a property is true


@dataclass(frozen=True)
class WitnessFound:
    """
    An `exists` is true, as the solver found values that satisfy its body.

    This is also the evidence for an expression without quantifiers that needed
    the solver, e.g. `f 0 > 1`, in which case there are no variables.
    """

    # The satisfiable query.
    query: QueryAddress
    # The quantified variables, keyed by their names, in the order in which they
    # are bound.
    variables: Dict[str, QuantifiedVariableAssignment]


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
class CounterexampleFound:
    """A `forall` is false, as the solver found values that violate its body."""

    # The satisfiable query.
    query: QueryAddress
    # The quantified variables, keyed by their names, in the order in which they
    # are bound.
    variables: Dict[str, QuantifiedVariableAssignment]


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
# Results

_Found = TypeVar("_Found", WitnessFound, CounterexampleFound)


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
class Verified:
    """The property is true."""

    # Everything that was needed to show it, in the order in which it was found.
    # Empty if the property was decided during compilation, without the solver.
    evidence: Tuple[Union[WitnessFound, NoCounterexampleExists], ...]

    def witness(self) -> Optional[WitnessFound]:
        """
        The witness for a property that is of the form of a single `exists`, e.g.
        `exists x . ...`.

        :returns: `None` if the property was decided during compilation, otherwise the witness.
        :raises ValueError: if the property is not a single `exists`, e.g. it is a `forall` or has several quantifiers.
        """
        return _single(self.evidence, WitnessFound, "`exists`")


@dataclass(frozen=True)
class Falsified:
    """The property is false."""

    # Everything that was needed to show it, in the order in which it was found.
    # Empty if the property was decided during compilation, without the solver.
    evidence: Tuple[Union[CounterexampleFound, NoWitnessExists], ...]

    def counterexample(self) -> Optional[CounterexampleFound]:
        """
        The counterexample for a property that is of the form of a `forall`, e.g. `forall x . ...`.

        :returns: `None` if the property was decided during compilation, otherwise the counterexample.
        :raises ValueError: if the property is not a single `forall`, e.g. it is an `exists` or has several quantifiers.
        """
        return _single(self.evidence, CounterexampleFound, "`forall`")


PropertyResult: TypeAlias = Union[Verified, Falsified]
