"""
Tests for translating VNN-LIB queries to Marabou's query format.

Support for Marabou is deprecated, and these tests are kept apart so that they
can be removed with it.
"""

from pathlib import Path

import pytest
from vehicle_lang.verification._solver.marabou._query import (
    MarabouQuery,
    QueryNotTranslatable,
    translate_query,
)

NETWORK = """\
(declare-network f
  (declare-input f_X real [2, 2])
  (declare-output f_Y real [2])
)
"""


def _translate(tmp_path: Path, body: str, networks: str = NETWORK) -> MarabouQuery:
    file = tmp_path / "query1.txt"
    file.write_text(f"(vnnlib-version <2.0>)\n{networks}\n{body}\n", encoding="utf-8")
    return translate_query(file)


@pytest.mark.parametrize(
    "expr, expected",
    [
        ("(<= f_Y[0] 0.5)", "y0 <= 0.5"),
        ("(>= f_Y[1] 0.5)", "y1 >= 0.5"),
        ("(== f_Y[1] 0.5)", "y1 = 0.5"),
        # Strict inequalities are relaxed.
        ("(< f_Y[0] 0.5)", "y0 <= 0.5"),
        ("(> f_Y[0] 0.5)", "y0 >= 0.5"),
        # The elements of tensors are numbered in row-major order.
        ("(<= f_X[1, 0] 0.5)", "x2 <= 0.5"),
        # The variable may be on either side.
        ("(<= 0.5 f_X[0, 1])", "x1 >= 0.5"),
        ("(<= f_Y[0] f_Y[1])", "+y0 -y1 <= 0.0"),
        # Bounds on a single variable have no coefficient.
        ("(<= (* 2.0 f_Y[0]) 1.0)", "y0 <= 0.5"),
        ("(<= (* -2.0 f_Y[0]) 1.0)", "y0 >= -0.5"),
        ("(<= (- f_Y[0]) 1.0)", "y0 >= -1.0"),
        (
            "(<= (+ f_X[0, 0] (- f_Y[0]) (* -2.5 f_Y[1])) 1.0)",
            "+x0 -y0 -2.5y1 <= 1.0",
        ),
        ("(<= (- f_Y[0] f_Y[1] 1.0) 1.0)", "+y0 -y1 <= 2.0"),
        # Small coefficients are kept, and written without an exponent.
        (
            "(<= (+ (* 0.0000000001 f_Y[0]) f_Y[1]) 1.0)",
            "0.0000000001y0 +y1 <= 1.0",
        ),
        ("(and (<= 0.0 f_Y[0]) (<= f_Y[0] 1.0))", "y0 >= 0.0\ny0 <= 1.0"),
    ],
)  # type: ignore[untyped-decorator]
def test_constraints(tmp_path: Path, expr: str, expected: str) -> None:
    assert _translate(tmp_path, f"(assert {expr})").text == f"{expected}\n"


def test_variables(tmp_path: Path) -> None:
    networks = """\
(declare-network f
  (declare-input f_X real [1, 2])
  (declare-output f_Y real [])
)
"""
    query = _translate(tmp_path, "(assert (<= f_Y 0.5))", networks)
    assert query.text == "y0 <= 0.5\n"
    assert query.variables == {"x0": "f_X[0, 0]", "x1": "f_X[0, 1]", "y0": "f_Y"}


@pytest.mark.parametrize(
    "bounds, constant",
    [
        ("(assert (== f_X[0] 0.5))\n(assert (== f_X[1] 0.5))", True),
        ("(assert (== f_X[0] 0.5))\n(assert (<= f_X[1] 0.5))", False),
        ("(assert (== f_X[0] 0.5))\n(assert (== f_Y[1] 0.5))", False),
        ("(assert (== f_X[0] f_X[1]))", False),
    ],
)  # type: ignore[untyped-decorator]
def test_inputs_constant(tmp_path: Path, bounds: str, constant: bool) -> None:
    networks = NETWORK.replace("[2, 2]", "[2]")
    assert _translate(tmp_path, bounds, networks).inputs_constant == constant


@pytest.mark.parametrize(
    "expr, message",
    [
        ("(or (<= f_Y[0] 0.5) (>= f_Y[1] 0.5))", "disjunction"),
        ("(!= f_Y[0] 0.5)", "contains the constraint"),
        ("(<= (* f_Y[0] f_Y[1]) 0.5)", "non-linear"),
        ("(<= (+ f_Y[0] (- f_Y[0])) 0.5)", "does not depend on any variables"),
    ],
)  # type: ignore[untyped-decorator]
def test_unsupported_constraints(tmp_path: Path, expr: str, message: str) -> None:
    with pytest.raises(QueryNotTranslatable, match=message):
        _translate(tmp_path, f"(assert {expr})")


def test_multiple_applications(tmp_path: Path) -> None:
    networks = """\
(declare-network f
  (declare-input f_X real [1])
  (declare-output f_Y real [1])
)
(declare-network f_2
  (equal-to f)
  (declare-input f_2_X real [1])
  (declare-output f_2_Y real [1])
)
"""
    with pytest.raises(QueryNotTranslatable, match="applies networks 2 times"):
        _translate(tmp_path, "(assert (<= f_Y[0] f_2_Y[0]))", networks)


def test_multiple_inputs(tmp_path: Path) -> None:
    networks = """\
(declare-network f
  (declare-input f_X_a real [1])
  (declare-input f_X_b real [1])
  (declare-output f_Y real [1])
)
"""
    with pytest.raises(QueryNotTranslatable, match="2 inputs and 1 outputs"):
        _translate(tmp_path, "(assert (<= f_Y[0] 0.5))", networks)


def test_not_vnnlib(tmp_path: Path) -> None:
    """E.g. a cache compiled to Marabou's query format by an earlier version."""
    file = tmp_path / "query1.txt"
    file.write_text("y0 >= 0.0\nx0 <= 1.0\n", encoding="utf-8")
    with pytest.raises(QueryNotTranslatable, match="compile the specification again"):
        translate_query(file)
