"""
Tests for reconstructing the values of the user variables from a solver's
satisfying assignment.
"""

from fractions import Fraction
from pathlib import Path
from typing import Dict, List, Union

import pytest
from vehicle_lang.common._cache import VerificationCache
from vehicle_lang.common.compiler._haskell.data import (
    DenseTensor,
    Identifier,
    TensorShape,
)
from vehicle_lang.common.compiler._haskell.resource import PlainTensor, RecordTensor
from vehicle_lang.common.compiler._haskell.verification import (
    NestedSliceVariable,
    QueryAddress,
)
from vehicle_lang.common.progress import (
    CounterexampleFound,
    Falsified,
    ProgressEvent,
    PropertyFinish,
    QuantifiedVariableAssignment,
    QueryFinish,
    QuerySatisfied,
    Verified,
    WitnessFound,
)
from vehicle_lang.common.progress._values import ReconstructionError
from vehicle_lang.verification._execute import execute_verification
from vehicle_lang.verification._reconstruct import (
    _child_variables,
    _number_of_slice_variables,
)

from ..helpers.compile import MULTIPROPERTY_SPEC, compile_specification
from ..helpers.solvers import AcceptingChecker, FakeSolver, satisfiable
from ..helpers.verification import P0, P1, counterexample, real, scalar, witness


def _solver(assignment: Dict[str, Union[int, Fraction]]) -> FakeSolver:
    """Says that every query is satisfiable, with the given assignment."""
    return FakeSolver(default=satisfiable(assignment))


def _property_values(
    events: List[ProgressEvent], name: str
) -> Dict[str, QuantifiedVariableAssignment[DenseTensor]]:
    [finish] = [
        e
        for e in events
        if isinstance(e, PropertyFinish) and e.property_address.propertyName == name
    ]
    [evidence] = finish.result.evidence
    assert isinstance(evidence, (WitnessFound, CounterexampleFound))
    return evidence.variables


def test_counterexample(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SPEC.read_text()).cache
    solver = _solver({"f_X": Fraction(1, 2), "f_Y": 2})
    events = list(
        execute_verification(VerificationCache.open(cache), solver, AcceptingChecker())
    )
    # The query of `p[1]` is negated, so the values are a counterexample.
    assert PropertyFinish(P1, Falsified((counterexample(1, P1),))) in events
    # The query's event has the solver's assignment to the query variables.
    assignment = {"f_X": Fraction(1, 2), "f_Y": Fraction(2)}
    assert QueryFinish(QueryAddress(1, P1), QuerySatisfied(assignment)) in events
    # The query of `p[0]` is not, so the values show that `p[0]` holds.
    assert PropertyFinish(P0, Verified((witness(1, P0),))) in events


def test_unknown_variable(tmp_path: Path) -> None:
    cache = compile_specification(tmp_path, MULTIPROPERTY_SPEC.read_text()).cache
    solver = _solver({"f_X": Fraction(1, 2), "f_Y": 2, "g_X": 0})
    with pytest.raises(ReconstructionError, match="unknown variables g_X"):
        list(
            execute_verification(
                VerificationCache.open(cache), solver, AcceptingChecker()
            )
        )


def test_tensor(tmp_path: Path) -> None:
    spec = """\
network f:
  input x:
    type = Tensor Real [2]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = exists (x : Tensor Real [2]) . (forall i . 0 <= x ! i <= 1) and f x ! 0 >= 0
"""
    cache = compile_specification(tmp_path, spec).cache
    solver = _solver({"f_X[0]": Fraction(1, 4), "f_X[1]": 1, "f_Y[0]": 3})
    witness = _property_values(
        list(
            execute_verification(
                VerificationCache.open(cache), solver, AcceptingChecker()
            )
        ),
        "p",
    )
    assert witness == {
        "x": QuantifiedVariableAssignment(
            "Tensor Real [2]", DenseTensor((2,), (Fraction(1, 4), Fraction(1)))
        )
    }


def test_type_synonym(tmp_path: Path) -> None:
    spec = """\
type Input = Tensor Real [2]
type Vec n = Tensor Real [n]

network f:
  input x:
    type = Input
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = exists (x : Input) . (forall i . 0 <= x ! i <= 1) and
    (exists (y : Vec 1) . y ! 0 == x ! 1 and f [x ! 0, y ! 0] ! 0 >= 0)
"""
    cache = compile_specification(tmp_path, spec).cache
    solver = _solver({"f_X[0]": Fraction(1, 4), "f_X[1]": 1, "f_Y[0]": 3})
    witness = _property_values(
        list(
            execute_verification(
                VerificationCache.open(cache), solver, AcceptingChecker()
            )
        ),
        "p",
    )
    # The types are as written in the specification.
    assert {name: v.type_name for name, v in witness.items()} == {
        "x": "Input",
        "y": "Vec 1",
    }


def test_equality(tmp_path: Path) -> None:
    spec = """\
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = exists x y . 0 <= x <= 1 and y == 2 * x + 1 and f [ y ] ! 0 >= 0
"""
    cache = compile_specification(tmp_path, spec).cache
    solver = _solver({"f_X[0]": 2, "f_Y[0]": 0})
    witness = _property_values(
        list(
            execute_verification(
                VerificationCache.open(cache), solver, AcceptingChecker()
            )
        ),
        "p",
    )
    assert witness == {"x": real(Fraction(1, 2)), "y": real(2)}


def test_fourier_motzkin(tmp_path: Path) -> None:
    spec = """\
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = exists x y . x < 2 and y < 3 and x >= 1 and y >= 2 and f [x + y] ! 0 >= 0
"""
    cache = compile_specification(tmp_path, spec).cache
    solver = _solver({"f_X[0]": 4, "f_Y[0]": 0})
    witness = _property_values(
        list(
            execute_verification(
                VerificationCache.open(cache), solver, AcceptingChecker()
            )
        ),
        "p",
    )
    x, y = witness["x"].value, witness["y"].value
    assert isinstance(x, DenseTensor) and isinstance(y, DenseTensor)
    [xv], [yv] = x.values, y.values
    assert 1 <= xv < 2 and 2 <= yv < 3 and xv + yv == 4
    assert (xv, yv) == (Fraction(3, 2), Fraction(5, 2))


def test_fourier_motzkin_tensor(tmp_path: Path) -> None:
    spec = """\
network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property p:
  type = Bool
  definition = exists (x : Tensor Real [5]) .
    (forall i . 0 < x ! i < 10) and
    x ! 3 >= 2 and
    x ! 2 + x ! 3 >= 1 and
    x ! 1 - 2 * (x ! 3) >= 2.5 and
    f [ x ! 0 + x ! 1 ] ! 0 >= 2
"""
    cache = compile_specification(tmp_path, spec).cache
    solver = _solver({"f_X[0]": 10, "f_Y[0]": 3})
    witness = _property_values(
        list(
            execute_verification(
                VerificationCache.open(cache), solver, AcceptingChecker()
            )
        ),
        "p",
    )
    values = (
        Fraction(7, 8),
        Fraction(73, 8),
        Fraction(5),
        Fraction(23, 8),
        Fraction(5),
    )
    assert witness == {
        "x": QuantifiedVariableAssignment("Tensor Real [5]", DenseTensor((5,), values))
    }


def test_record(tmp_path: Path) -> None:
    spec = """\
tensor record Pair:
  a : Real
  b : Real

network f:
  input x:
    type = Pair
  output y:
    type = Pair

property p:
  type = Bool
  definition = forall x . { a = 0, b = 0 } <= x <= { a = 10, b = 10 } => (f x).a > x.a
"""
    cache = compile_specification(tmp_path, spec).cache
    solver = _solver({"f_X[0]": 1, "f_X[1]": 2, "f_Y[0]": 0, "f_Y[1]": Fraction(1, 3)})
    witness = _property_values(
        list(
            execute_verification(
                VerificationCache.open(cache), solver, AcceptingChecker()
            )
        ),
        "p",
    )
    assert witness == {
        "x": QuantifiedVariableAssignment[DenseTensor](
            "Pair", {"a": scalar(1), "b": scalar(2)}
        )
    }


def test_slice_variables() -> None:
    # A tensor of shape [2, 3], its 2 rows and its 6 elements.
    assert _number_of_slice_variables((2, 3)) == 9
    assert _number_of_slice_variables(()) == 1

    matrix = NestedSliceVariable(PlainTensor((), (2, 3)), 10)
    rows = _child_variables(matrix)
    assert rows is not None
    assert [row.nestedStartingVariable for row in rows] == [11, 15]
    elements = _child_variables(rows[1])
    assert elements is not None
    assert [e.nestedStartingVariable for e in elements] == [16, 17, 18]
    assert _child_variables(elements[0]) is None

    pair: RecordTensor[TensorShape] = RecordTensor(
        Identifier("M", "Pair"),
        (("a", PlainTensor((), (2,))), ("b", PlainTensor((), (2,)))),
    )
    record = NestedSliceVariable(pair, 0)
    fields = _child_variables(record)
    assert fields is not None
    assert [f.nestedStartingVariable for f in fields] == [1, 4]
