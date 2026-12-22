"""
Tests of the ONNX backend, which, unlike the other backends, is always
installed, and cannot be used to train or search, and so is not one of the
frameworks given by the `framework` fixture.
"""

from pathlib import Path
from typing import Any, Dict, Optional

import numpy as np
import onnx
import pytest
from vehicle_lang.backend.abstract import load_ast
from vehicle_lang.backend.onnx import ONNXReferenceBackend
from vehicle_lang.backend.onnx.reference._translation import ONNXBuiltins
from vehicle_lang.common import DL2DifferentiableLogic
from vehicle_lang.common.compiler._haskell.error import VehicleUserError

from ..helpers.paths import DATA_PATH
from ..training.test_loss import CASES

BUILTINS = ONNXBuiltins()

# The specifications of the cases of the other backends that have quantifiers,
# which the ONNX backend does not support.
QUANTIFIED = {"test_multiple_inputs_network"}

ONNX_CASES = [
    pytest.param(
        *case,
        id=f"{case[0]}-{case[1]}-{i}",
        marks=[pytest.mark.skip(reason="It has quantifiers")]
        if case[0] in QUANTIFIED
        else [],
    )
    for i, case in enumerate(CASES)
]


def _load(specification: Path) -> dict[str, Any]:
    """
    The declarations of the specification compiled with the ONNX backend,
    which does not yet have an entry point of its own.
    """
    program = load_ast(specification, target=DL2DifferentiableLogic())
    return (
        ONNXReferenceBackend()
        ._translation()
        .compile_program(
            program, path=specification, declaration_context={}, samplers={}
        )
    )


################################################################################
# Specifications


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "specification, declaration, arguments, expected", ONNX_CASES
)
def test_loss_value(
    specification: str,
    declaration: str,
    arguments: Optional[Dict[str, Any]],
    expected: Any,
) -> None:
    value = _load(DATA_PATH / f"{specification}.vcl")[declaration]
    if arguments is not None:
        value = value(**arguments)
    assert np.asarray(value).tolist() == pytest.approx(expected)


def test_quantifiers_are_rejected() -> None:
    with pytest.raises(VehicleUserError, match="'x'.*ONNX backend"):
        _load(DATA_PATH / "test_bounded.vcl")


################################################################################
# Builtins


def test_rationals_are_float32() -> None:
    # Python numbers and arrays of other types are converted.
    result = BUILTINS.AddRatTensor(np.array([1.0, 2.0], dtype=np.float64), 0.5)
    assert result.dtype == np.float32
    assert result.tolist() == [1.5, 2.5]


def test_boolean_reductions() -> None:
    xs = np.array([[True, False], [True, True]])
    assert BUILTINS.BoolReduceAnd(xs).tolist() is False
    assert BUILTINS.BoolReduceOr(xs).tolist() is True
    # The reductions of no elements are their identities.
    empty = np.zeros((0,), dtype=np.bool_)
    assert BUILTINS.BoolReduceAnd(empty).tolist() is True
    assert BUILTINS.BoolReduceOr(empty).tolist() is False


@pytest.mark.parametrize(  # type: ignore[untyped-decorator]
    "op, expected",
    [
        ("Eq", [True, False, False]),
        ("Ne", [False, True, True]),
        ("Le", [True, True, False]),
        ("Lt", [False, True, False]),
        ("Ge", [True, False, True]),
        ("Gt", [False, False, True]),
    ],
)
def test_comparisons(op: Any, expected: Any) -> None:
    x = np.array([1.0, 1.0, 3.0])
    y = np.array([1.0, 2.0, 2.0])
    assert BUILTINS.BoolCompareRatTensor(op, [3], [], x, y).tolist() == expected


def test_comparison_reduces_innermost_dimensions() -> None:
    x = np.array([[1.0, 2.0], [3.0, 4.0]])
    y = np.array([[1.0, 2.0], [3.0, 5.0]])
    assert BUILTINS.BoolCompareRatTensor("Eq", [2], [2], x, y).tolist() == [
        True,
        False,
    ]
    assert BUILTINS.BoolCompareRatTensor("Eq", [], [2, 2], x, y).tolist() is False


def test_index_comparison() -> None:
    assert BUILTINS.BoolCompareIndex("Lt", 1, 2).tolist() is True


def test_reductions() -> None:
    xs = np.array([[1.0, 2.0], [3.0, 4.0]])
    assert BUILTINS.ReduceAddRatTensor(xs).tolist() == 10.0
    assert BUILTINS.ReduceMulRatTensor(xs).tolist() == 24.0
    assert BUILTINS.ReduceMinRatTensor(xs).tolist() == 1.0
    assert BUILTINS.ReduceMaxRatTensor(xs).tolist() == 4.0


def test_const_tensor() -> None:
    result = BUILTINS.ConstTensor("IndexElementType", 3, (2, 3))
    assert result.dtype == np.int64
    assert result.tolist() == [[3, 3, 3], [3, 3, 3]]


def test_dense_tensor_of_fractions() -> None:
    from fractions import Fraction

    # The generated code gives rational literals as fractions, although the type
    # of `DenseTensor` does not allow them.
    values: list[Any] = [Fraction(1, 2), 2, 3, 4]
    result = BUILTINS.DenseTensor("RatElementType", values, (2, 2))
    assert result.dtype == np.float32
    assert result.tolist() == [[0.5, 2.0], [3.0, 4.0]]


def test_transpose_reverses_dimensions() -> None:
    assert BUILTINS.Transpose(np.zeros((1, 2, 3), dtype=np.float32)).shape == (3, 2, 1)


def test_stack_tensor_of_scalars() -> None:
    result = BUILTINS.StackTensor("RatElementType", [1.0, 2.0])
    assert result.dtype == np.float32
    assert result.tolist() == [1.0, 2.0]


def test_at_tensor() -> None:
    xs = np.array([[1.0, 2.0], [3.0, 4.0]], dtype=np.float32)
    assert BUILTINS.AtTensor(xs, 1).tolist() == [3.0, 4.0]
    assert BUILTINS.AtTensor(BUILTINS.AtTensor(xs, 1), 0).shape == ()
    with pytest.raises(IndexError):
        BUILTINS.AtTensor(xs, 2)


def test_foreach_and_map_tensor() -> None:
    xs = BUILTINS.ForeachTensor(
        3, lambda i: BUILTINS.StackTensor("IndexElementType", [i, i])
    )
    assert xs.tolist() == [[0, 0], [1, 1], [2, 2]]
    doubled = BUILTINS.MapTensor(lambda x: BUILTINS.AddRatTensor(x, x), xs)
    assert doubled.tolist() == [[0.0, 0.0], [2.0, 2.0], [4.0, 4.0]]


def test_map_tensor_keeps_shape() -> None:
    # The function may change the element type, here from rationals to booleans.
    xs = np.arange(12, dtype=np.float32).reshape(2, 3, 2)
    result = BUILTINS.MapTensor(
        lambda x: BUILTINS.BoolCompareRatTensor("Lt", [], [], x, 5.0), xs
    )
    assert result.dtype == np.bool_
    assert result.tolist() == (xs < 5.0).tolist()
    # A scalar is a tensor with one element.
    assert BUILTINS.MapTensor(BUILTINS.NegRatTensor, np.array(2.0)).tolist() == -2.0


def test_tensors_without_elements_cannot_be_built_element_by_element() -> None:
    with pytest.raises(ValueError, match="first dimension is 0"):
        BUILTINS.ForeachTensor(0, lambda i: np.array(1.0, dtype=np.float32))


def test_where_tensor() -> None:
    condition = np.array([True, False])
    x = np.array([1.0, 2.0], dtype=np.float32)
    y = np.array([3.0, 4.0], dtype=np.float32)
    assert BUILTINS.WhereTensor(x, condition, y).tolist() == [1.0, 4.0]


def test_where_tensor_rejects_mismatched_types() -> None:
    # The types are checked against the specification of the ONNX operator.
    condition = np.array([True, False])
    x = np.array([1.0, 2.0], dtype=np.float32)
    y = np.array([3.0, 4.0], dtype=np.float64)
    with pytest.raises(onnx.checker.ValidationError):
        BUILTINS.WhereTensor(x, condition, y)


def test_if_selects_between_records() -> None:
    x = {"a": np.array(1.0, dtype=np.float32), "b": [np.array(2.0, dtype=np.float32)]}
    y = {"a": np.array(3.0, dtype=np.float32), "b": [np.array(4.0, dtype=np.float32)]}
    result = BUILTINS.BoolIf(np.array(False), x, y)
    assert result["a"].tolist() == 3.0
    assert result["b"][0].tolist() == 4.0
    assert BUILTINS.BoolIf(True, x, y) is x
