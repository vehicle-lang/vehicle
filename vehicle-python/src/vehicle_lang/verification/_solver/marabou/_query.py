"""
Translates VNN-LIB queries to Marabou's query format.

Marabou's format is less expressive than VNN-LIB: a query is about a single
network with one input and one output, whose elements are the variables
`x0, x1, ...` and `y0, y1, ...`, and is a conjunction of non-strict linear
constraints with one on each line, e.g. `+x0 -2.0y1 <= 0.5`.

Support for Marabou is deprecated, and this is only used by the solver in
the enclosing package, with which it can be removed.
"""

from dataclasses import dataclass
from decimal import Decimal
from fractions import Fraction
from pathlib import Path
from typing import Dict, Iterator, Mapping, Sequence, Tuple

import vnnlib.query as vnnlib

from ....common.compiler.error import VehicleError
from ..vnnlib import element_name, element_names

################################################################################
# Errors


@dataclass(eq=False)
class QueryNotTranslatable(VehicleError):
    """Raised when a query cannot be translated to Marabou's query format."""

    reason: str

    def __str__(self) -> str:
        return self.reason


################################################################################
# Queries


@dataclass(frozen=True)
class MarabouQuery:
    """A query in Marabou's format."""

    text: str
    # The name in the VNN-LIB query, e.g. `f_X[0, 1]`, of each of the
    # variables in Marabou's query, e.g. `x1`.
    variables: Mapping[str, str]
    # Whether every input of the network is fixed to a constant.
    inputs_constant: bool


def translate_query(query_file: Path) -> MarabouQuery:
    """
    Translates the VNN-LIB query in the file to Marabou's format.

    Marabou does not support strict inequalities, so they are relaxed to
    non-strict ones. Every solution of the original query is therefore also a
    solution of the translation, but not the reverse, so while `unsat` can be
    relied on, a satisfying assignment must be checked.

    :raises QueryNotTranslatable: if the file is not a VNN-LIB query, or uses
        features that Marabou does not support.
    """
    try:
        query = vnnlib.parse_query_file(str(query_file))
    except vnnlib.VNNLibException as e:
        raise QueryNotTranslatable(
            f"the query is not in the VNN-LIB format ({e}). If it was compiled "
            "by an earlier version of Vehicle, or to Marabou's own query "
            "format, then compile the specification again"
        ) from e

    names = _marabou_names(query)
    constraints = [
        _constraint(comparison, names)
        for assertion in query.assertions
        for comparison in _conjuncts(assertion.expr)
    ]
    fixed = {
        constraint.terms[0][1]
        for constraint in constraints
        if constraint.relation == "=" and len(constraint.terms) == 1
    }
    return MarabouQuery(
        text="".join(f"{constraint}\n" for constraint in constraints),
        variables={marabou: original for original, marabou in names.items()},
        inputs_constant=all(
            name in fixed for name in names.values() if name.startswith("x")
        ),
    )


def _marabou_names(query: vnnlib.Query) -> Dict[str, str]:
    """
    Marabou's name for each element of the network's input and output, keyed
    by its name in the query.
    """
    if len(query.networks) != 1:
        raise QueryNotTranslatable(
            f"the query applies networks {len(query.networks)} times, but "
            "Marabou only supports queries that apply a network once"
        )
    network = query.networks[0]
    if len(network.inputs) != 1 or len(network.outputs) != 1:
        raise QueryNotTranslatable(
            f"the network '{network.name}' has {len(network.inputs)} inputs and "
            f"{len(network.outputs)} outputs, but Marabou only supports networks "
            "with a single input and a single output"
        )
    if network.hidden:
        raise QueryNotTranslatable(
            "the query refers to hidden nodes of the network "
            f"'{network.name}', which Marabou does not support"
        )
    names: Dict[str, str] = {}
    for prefix, tensor in (("x", network.inputs[0]), ("y", network.outputs[0])):
        for position, name in enumerate(element_names(tensor.name, tensor.shape)):
            names[name] = f"{prefix}{position}"
    return names


################################################################################
# Constraints

_FLIPPED = {"<=": ">=", ">=": "<=", "=": "="}


@dataclass(frozen=True)
class _Constraint:
    # The coefficients and variables, of which there is at least one.
    terms: Sequence[Tuple[Fraction, str]]
    relation: str
    constant: Fraction

    def __str__(self) -> str:
        if len(self.terms) == 1:
            lhs = self.terms[0][1]
        else:
            lhs = " ".join(_term(coefficient, name) for coefficient, name in self.terms)
        return f"{lhs} {self.relation} {_number(self.constant)}"


def _term(coefficient: Fraction, name: str) -> str:
    if coefficient == 1:
        return f"+{name}"
    if coefficient == -1:
        return f"-{name}"
    return f"{_number(coefficient)}{name}"


def _number(value: Fraction) -> str:
    """The value as a floating point number, without an exponent."""
    return format(Decimal(repr(float(value))), "f")


def _conjuncts(expr: vnnlib.BoolExpr) -> Iterator[vnnlib.Comparison]:
    if isinstance(expr, vnnlib.And):
        for arg in expr.args:
            yield from _conjuncts(arg)
    elif isinstance(expr, vnnlib.Comparison):
        yield expr
    else:
        raise QueryNotTranslatable(
            f"the query contains the disjunction '{expr}', which Marabou does "
            "not support"
        )


def _relation(comparison: vnnlib.Comparison) -> str:
    if isinstance(comparison, (vnnlib.LessThan, vnnlib.LessEqual)):
        return "<="
    if isinstance(comparison, (vnnlib.GreaterThan, vnnlib.GreaterEqual)):
        return ">="
    if isinstance(comparison, vnnlib.Equal):
        return "="
    raise QueryNotTranslatable(
        f"the query contains the constraint '{comparison}', which Marabou does "
        "not support"
    )


def _constraint(comparison: vnnlib.Comparison, names: Mapping[str, str]) -> _Constraint:
    relation = _relation(comparison)
    difference = _linear(comparison.lhs) - _linear(comparison.rhs)
    terms = [(c, names[name]) for name, c in difference.coefficients.items() if c != 0]
    constant = -difference.constant
    if not terms:
        raise QueryNotTranslatable(
            f"the constraint '{comparison}' does not depend on any variables, "
            "which Marabou does not support"
        )
    if len(terms) == 1:
        # Marabou mishandles coefficients in bounds on a single variable. See
        # https://github.com/NeuralNetworkVerification/Marabou/issues/625
        [(coefficient, name)] = terms
        if coefficient < 0:
            relation = _FLIPPED[relation]
        return _Constraint([(Fraction(1), name)], relation, constant / coefficient)
    return _Constraint(terms, relation, constant)


################################################################################
# Linear expressions


@dataclass(frozen=True)
class _Linear:
    """
    A linear expression over the variables of the query.

    This is used rather than `vnnlib`'s `to_linear_expr`, which silently drops
    terms whose coefficients are smaller than 1e-9.
    """

    coefficients: Mapping[str, Fraction]
    constant: Fraction

    def scale(self, factor: Fraction) -> "_Linear":
        return _Linear(
            {name: factor * c for name, c in self.coefficients.items()},
            factor * self.constant,
        )

    def __add__(self, other: "_Linear") -> "_Linear":
        coefficients = dict(self.coefficients)
        for name, c in other.coefficients.items():
            coefficients[name] = coefficients.get(name, Fraction(0)) + c
        return _Linear(coefficients, self.constant + other.constant)

    def __sub__(self, other: "_Linear") -> "_Linear":
        return self + other.scale(Fraction(-1))


def _linear(expr: vnnlib.ArithExpr) -> _Linear:
    if isinstance(expr, vnnlib.Var):
        name = element_name(expr.name, expr.indices)
        return _Linear({name: Fraction(1)}, Fraction(0))
    if isinstance(expr, vnnlib.Literal):
        return _Linear({}, Fraction(expr.lexeme))
    if isinstance(expr, vnnlib.Negate):
        return _linear(expr.expr).scale(Fraction(-1))
    result = _Linear({}, Fraction(0))
    if isinstance(expr, vnnlib.Plus):
        for arg in expr.args:
            result += _linear(arg)
        return result
    if isinstance(expr, vnnlib.Minus):
        result = _linear(expr.head)
        for arg in expr.rest:
            result -= _linear(arg)
        return result
    if isinstance(expr, vnnlib.Multiply):
        result = _Linear({}, Fraction(1))
        for arg in map(_linear, expr.args):
            if not arg.coefficients:
                result = result.scale(arg.constant)
            elif not result.coefficients:
                result = arg.scale(result.constant)
            else:
                raise QueryNotTranslatable(
                    f"the query contains the non-linear expression '{expr}', "
                    "which Marabou does not support"
                )
        return result
    raise QueryNotTranslatable(
        f"the query contains the expression '{expr}', which Marabou does not support"
    )
