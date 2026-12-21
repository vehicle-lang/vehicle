"""Tests the values of declarations compiled by `load_loss_functions`.

Each case gives a declaration in a specification, the arguments that it is
applied to, if it is a function, and its expected value under DL2.

Declarations that do not depend on a network, dataset or quantified variable
are compiled to their values rather than to functions. Properties among them
are compiled to booleans rather than to losses.
"""

from typing import Any, Dict, Optional

import pytest
from vehicle_lang.common import DL2DifferentiableLogic
from vehicle_lang.training import load_loss_functions

from ..helpers.frameworks import Framework
from ..helpers.paths import DATA_PATH


def _identity(x: Any) -> Any:
    return x


def _negate(x: Any) -> Any:
    return -x


def _multiple_inputs(a: Any, b: Any) -> Any:
    """A network with inputs `a` and `b` and output `[b[1] - a[0]]`."""
    return b[1:] - a


# The cases, as (specification, declaration, arguments, expected value), where
# the arguments are `None` if the declaration is compiled to a value.
CASES = [
    # Arithmetic
    ("test_addition", "rat", None, 8.0),
    ("test_addition", "prop", None, True),
    ("test_constant", "nat", None, 5.0),
    ("test_constant", "prop", None, True),
    ("test_division", "rat", None, 3.0),
    ("test_division", "prop", None, True),
    ("test_multiplication", "multiplication", None, 12.0),
    ("test_multiplication", "prop", None, True),
    ("test_negation", "negation", None, -5.0),
    ("test_negation", "prop", None, True),
    ("test_subtraction", "rat", None, 4.0),
    ("test_subtraction", "prop", None, True),
    ("test_variable", "var", None, 2.0),
    ("test_variable", "prop", None, True),
    # Comparisons
    ("test_indicator", "prop", None, False),
    ("test_maximum", "prop", None, False),
    ("test_minimum", "prop", None, True),
    # Tensors
    ("test_at", "tensor", None, [2.0, 3.0, 5.0]),
    ("test_at", "prop", None, False),
    ("test_tensor", "tensor", None, [5.0, 2.0, 16.0, 7.0]),
    ("test_tensor", "prop", None, True),
    # Networks: under DL2, `x >= 0` has loss `max(0, -x)`.
    ("test_network", "prop", {"network": _identity}, 0.0),
    ("test_network", "prop", {"network": _negate}, 1.0),
    # Networks with several inputs are called with the fields of the input record
    # as separate arguments, in the order in which they are declared. The output
    # is `[3 - 1] = [2]`, which is 2 less than required.
    ("test_multiple_inputs_network", "prop", {"f": _multiple_inputs}, 2.0),
    # A loss combined with a boolean that has no gradients. With `f` the
    # identity, `f [1] ! 0 >= 3` has loss 2, and under DL2 false is infinity
    # and the negation of a loss `x` is `1 / x`.
    ("test_constant_booleans", "andF", {"f": _identity}, float("inf")),
    ("test_constant_booleans", "andT", {"f": _identity}, 2.0),
    ("test_constant_booleans", "orF", {"f": _identity}, 2.0),
    ("test_constant_booleans", "orT", {"f": _identity}, 0.0),
    ("test_constant_booleans", "impFL", {"f": _identity}, 0.0),
    ("test_constant_booleans", "impTL", {"f": _identity}, 2.0),
    ("test_constant_booleans", "impLF", {"f": _identity}, 0.5),
    ("test_constant_booleans", "impLT", {"f": _identity}, 0.0),
]


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "specification, declaration, arguments, expected",
    CASES,
    ids=[f"{spec}-{decl}-{i}" for i, (spec, decl, _, _) in enumerate(CASES)],
)
def test_loss_value(
    framework: Framework,
    specification: str,
    declaration: str,
    arguments: Optional[Dict[str, Any]],
    expected: Any,
) -> None:
    declarations = load_loss_functions(
        DATA_PATH / f"{specification}.vcl",
        backend=framework.backend(),
        logic=DL2DifferentiableLogic(),
    )
    value = declarations[declaration]
    if arguments is not None:
        value = value(**arguments)
    assert framework.to_python(value) == pytest.approx(expected)
