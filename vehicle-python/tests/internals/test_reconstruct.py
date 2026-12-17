"""
Tests for reconstructing the values of the user variables from a solver's
satisfying assignment.
"""

from fractions import Fraction
from pathlib import Path
from typing import Collection, Dict, List, Union

import pytest
from vehicle_lang.common._verify._events import (
    ProgressEvent,
    PropertyFinish,
    QueryFinish,
)
from vehicle_lang.common._verify._execute import execute_verification
from vehicle_lang.common._verify._reconstruct import (
    ReconstructionError,
    Witness,
    WitnessVariable,
    _child_variables,
    _number_of_slice_variables,
)
from vehicle_lang.common._verify._solver import QueryResult
from vehicle_lang.compiler._haskell.data import DenseTensor, Identifier, TensorShape
from vehicle_lang.compiler._haskell.resource import PlainTensor, RecordTensor
from vehicle_lang.compiler._haskell.verification import (
    MetaNetwork,
    NestedSliceVariable,
    PropertyAddress,
    QueryAddress,
)

from ..config import PYTHON_TEST_SPECS_PATH
from .test_execute import _compile


class AssigningSolver:
    """Says that every query is satisfiable, with the given assignment."""

    def __init__(self, assignment: Dict[str, Union[int, Fraction]]) -> None:
        self.assignment = {k: Fraction(v) for k, v in assignment.items()}

    def verify(
        self,
        query_file: Path,
        meta_network: MetaNetwork,
        variables: Collection[str],
    ) -> QueryResult:
        assert set(variables) <= self.assignment.keys()
        return QueryResult(True, dict(self.assignment))


def _scalar(value: Union[int, Fraction]) -> DenseTensor:
    return DenseTensor((), (Fraction(value),))


def _real(value: Union[int, Fraction]) -> WitnessVariable:
    return WitnessVariable("Real", _scalar(value))


def _property_witness(events: List[ProgressEvent], name: str) -> Witness:
    [finish] = [
        e
        for e in events
        if isinstance(e, PropertyFinish) and e.property_address.propertyName == name
    ]
    assert finish.witness is not None
    return finish.witness


def test_counterexample(tmp_path: Path) -> None:
    spec = (PYTHON_TEST_SPECS_PATH / "test_multiproperty.vcl").read_text()
    cache = _compile(tmp_path, spec)
    solver = AssigningSolver({"f_X": Fraction(1, 2), "f_Y": 2})
    events = list(execute_verification(cache, solver))
    witness: Witness = {"x": _real(Fraction(1, 2))}
    p1 = PropertyAddress("p", (1,))
    # The query of `p!1` is negated, so the witness is a counterexample.
    assert PropertyFinish(p1, False, witness) in events
    # The query's event has the solver's assignment to the query variables.
    assignment = {"f_X": Fraction(1, 2), "f_Y": Fraction(2)}
    assert QueryFinish(QueryAddress(1, p1), True, assignment) in events
    # The query of `p!0` is not, so the witness shows that `p!0` holds.
    p0 = PropertyAddress("p", (0,))
    assert PropertyFinish(p0, True, witness) in events


def test_unknown_variable(tmp_path: Path) -> None:
    spec = (PYTHON_TEST_SPECS_PATH / "test_multiproperty.vcl").read_text()
    cache = _compile(tmp_path, spec)
    solver = AssigningSolver({"f_X": Fraction(1, 2), "f_Y": 2, "g_X": 0})
    with pytest.raises(ReconstructionError, match="unknown variables g_X"):
        list(execute_verification(cache, solver))


def test_unsatisfiable_has_no_witness(tmp_path: Path) -> None:
    spec = (PYTHON_TEST_SPECS_PATH / "test_multiproperty.vcl").read_text()
    cache = _compile(tmp_path, spec)

    class Unsat:
        def verify(
            self,
            query_file: Path,
            meta_network: MetaNetwork,
            variables: Collection[str],
        ) -> QueryResult:
            return QueryResult(False)

    events = list(execute_verification(cache, Unsat()))
    properties = [e for e in events if isinstance(e, PropertyFinish)]
    queries = [e for e in events if isinstance(e, QueryFinish)]
    assert properties and all(e.witness is None for e in properties)
    assert queries and all(e.assignment is None for e in queries)


def test_tensor(tmp_path: Path) -> None:
    spec = """\
@network
f : Tensor Real [2] -> Tensor Real [1]

@property
p : Bool
p = exists (x : Tensor Real [2]) . (forall i . 0 <= x ! i <= 1) and f x ! 0 >= 0
"""
    cache = _compile(tmp_path, spec)
    solver = AssigningSolver({"f_X[0]": Fraction(1, 4), "f_X[1]": 1, "f_Y[0]": 3})
    witness = _property_witness(list(execute_verification(cache, solver)), "p")
    assert witness == {
        "x": WitnessVariable(
            "Tensor Real [2]", DenseTensor((2,), (Fraction(1, 4), Fraction(1)))
        )
    }


def test_type_synonym(tmp_path: Path) -> None:
    spec = """\
type Input = Tensor Real [2]
type Vec n = Tensor Real [n]

@network
f : Input -> Tensor Real [1]

@property
p : Bool
p = exists (x : Input) . (forall i . 0 <= x ! i <= 1) and
  (exists (y : Vec 1) . y ! 0 == x ! 1 and f [x ! 0, y ! 0] ! 0 >= 0)
"""
    cache = _compile(tmp_path, spec)
    solver = AssigningSolver({"f_X[0]": Fraction(1, 4), "f_X[1]": 1, "f_Y[0]": 3})
    witness = _property_witness(list(execute_verification(cache, solver)), "p")
    # The types are as written in the specification.
    assert {name: v.type_name for name, v in witness.items()} == {
        "x": "Input",
        "y": "Vec 1",
    }


def test_equality(tmp_path: Path) -> None:
    spec = """\
@network
f : Tensor Real [1] -> Tensor Real [1]

@property
p : Bool
p = exists x y . 0 <= x <= 1 and y == 2 * x + 1 and f [ y ] ! 0 >= 0
"""
    cache = _compile(tmp_path, spec)
    solver = AssigningSolver({"f_X[0]": 2, "f_Y[0]": 0})
    witness = _property_witness(list(execute_verification(cache, solver)), "p")
    assert witness == {"x": _real(Fraction(1, 2)), "y": _real(2)}


def test_fourier_motzkin(tmp_path: Path) -> None:
    spec = """\
@network
f : Tensor Real [1] -> Tensor Real [1]

@property
p : Bool
p = exists x y . x < 2 and y < 3 and x >= 1 and y >= 2 and f [x + y] ! 0 >= 0
"""
    cache = _compile(tmp_path, spec)
    solver = AssigningSolver({"f_X[0]": 4, "f_Y[0]": 0})
    witness = _property_witness(list(execute_verification(cache, solver)), "p")
    x, y = witness["x"].value, witness["y"].value
    assert isinstance(x, DenseTensor) and isinstance(y, DenseTensor)
    [xv], [yv] = x.values, y.values
    assert 1 <= xv < 2 and 2 <= yv < 3 and xv + yv == 4
    assert (xv, yv) == (Fraction(3, 2), Fraction(5, 2))


def test_fourier_motzkin_tensor(tmp_path: Path) -> None:
    spec = """\
@network
f : Tensor Real [1] -> Tensor Real [1]

@property
p : Bool
p = exists (x : Tensor Real [5]) .
  (forall i . 0 < x ! i < 10) and
  x ! 3 >= 2 and
  x ! 2 + x ! 3 >= 1 and
  x ! 1 - 2 * (x ! 3) >= 2.5 and
  f [ x ! 0 + x ! 1 ] ! 0 >= 2
"""
    cache = _compile(tmp_path, spec)
    solver = AssigningSolver({"f_X[0]": 10, "f_Y[0]": 3})
    witness = _property_witness(list(execute_verification(cache, solver)), "p")
    values = (
        Fraction(7, 8),
        Fraction(73, 8),
        Fraction(5),
        Fraction(23, 8),
        Fraction(5),
    )
    assert witness == {
        "x": WitnessVariable("Tensor Real [5]", DenseTensor((5,), values))
    }


def test_record(tmp_path: Path) -> None:
    spec = """\
@tensor
record Pair where
  { a : Real
  , b : Real
  }

@network
f : Pair -> Pair

@property
p : Bool
p = forall x . { a = 0, b = 0 } <= x <= { a = 10, b = 10 } => (f x).a > x.a
"""
    cache = _compile(tmp_path, spec)
    solver = AssigningSolver(
        {"f_X[0]": 1, "f_X[1]": 2, "f_Y[0]": 0, "f_Y[1]": Fraction(1, 3)}
    )
    witness = _property_witness(list(execute_verification(cache, solver)), "p")
    assert witness == {"x": WitnessVariable("Pair", {"a": _scalar(1), "b": _scalar(2)})}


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
