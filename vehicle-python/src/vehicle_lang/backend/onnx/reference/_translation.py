"""
The interpretation of Vehicle's builtins in ONNX, each of which evaluates the
corresponding ONNX operators with the reference implementation of the ONNX
specification, `onnx.reference.ReferenceEvaluator`.
"""

from __future__ import annotations

import ast as py
from dataclasses import dataclass
from fractions import Fraction
from functools import lru_cache
from typing import Any, Callable, Sequence

import numpy as np
import numpy.typing as npt
import onnx
from onnx import helper
from onnx.reference import ReferenceEvaluator
from typing_extensions import TypeAlias, assert_never, override

from ....common.compiler._haskell import program as vcl
from ....common.compiler._haskell.error import VehicleUserError
from ....common.compiler._haskell.program import ComparisonOp, TensorElementType
from ...abstract import PythonTranslation
from ...abstract._builtins import ABCBuiltins

Array: TypeAlias = npt.NDArray[Any]

# The version of the ONNX operators used. It must be at least 20, the first in
# which `ReduceMin` and `ReduceMax` accept booleans.
OPSET = 21

# The representation of each of Vehicle's tensor element types.
BOOL = np.dtype(np.bool_)
RAT = np.dtype(np.float32)
INDEX = np.dtype(np.int64)


################################################################################
### Evaluation of ONNX operators
################################################################################


# The type of an input of an operator: whether it is a tensor or a sequence of
# tensors, and the element type and rank of the tensors.
InputType: TypeAlias = tuple[bool, np.dtype[Any], int]


def _input_type(x: Array | list[Array]) -> InputType:
    if isinstance(x, list):
        # The elements of a sequence have the same type, but an empty sequence
        # gives no type, which is never needed, as no sequence is ever empty.
        return (True, x[0].dtype, x[0].ndim)
    return (False, x.dtype, x.ndim)


@lru_cache(maxsize=None)
def _evaluator(
    op: str,
    input_types: tuple[InputType, ...],
    attributes: tuple[tuple[str, Any], ...],
) -> ReferenceEvaluator:
    """
    An evaluator of a model with one node, which applies the operator to inputs
    of the given types.
    """
    inputs = [
        (
            helper.make_tensor_sequence_value_info
            if is_sequence
            else helper.make_tensor_value_info
        )(f"x{i}", helper.np_dtype_to_tensor_dtype(dtype), [None] * rank)
        for i, (is_sequence, dtype, rank) in enumerate(input_types)
    ]
    node = helper.make_node(
        op,
        [input.name for input in inputs],
        ["y"],
        **{
            name: list(value) if isinstance(value, tuple) else value
            for name, value in attributes
        },
    )
    # Inferring the type of the output also checks that the operator accepts
    # inputs of these types, which the evaluator does not.
    output_types = onnx.shape_inference.infer_node_outputs(
        onnx.defs.get_schema(op, OPSET),
        node,
        {input.name: input.type for input in inputs},
    )
    graph = helper.make_graph(
        [node], op, inputs, [helper.make_value_info("y", output_types["y"])]
    )
    model = helper.make_model(graph, opset_imports=[helper.make_opsetid("", OPSET)])
    return ReferenceEvaluator(model)


def _evaluate(op: str, *inputs: Array | list[Array], **attributes: Any) -> Any:
    """Applies the ONNX operator to the inputs."""
    evaluator = _evaluator(
        op,
        tuple(_input_type(x) for x in inputs),
        tuple(sorted(attributes.items())),
    )
    [output] = evaluator.run(None, {f"x{i}": x for i, x in enumerate(inputs)})
    return output


def _run(op: str, *inputs: Array | list[Array], **attributes: Any) -> Array:
    """Applies the ONNX operator, whose output is a tensor, to the inputs."""
    return np.asarray(_evaluate(op, *inputs, **attributes))


def _comparison(op: ComparisonOp, x: Array, y: Array) -> Array:
    match op:
        case "Eq":
            return _run("Equal", x, y)
        case "Ne":
            return _run("Not", _run("Equal", x, y))
        case "Le":
            return _run("LessOrEqual", x, y)
        case "Lt":
            return _run("Less", x, y)
        case "Ge":
            return _run("GreaterOrEqual", x, y)
        case "Gt":
            return _run("Greater", x, y)
        case _:
            assert_never(op)


def _stack(xs: Sequence[Array]) -> Array:
    """The arrays, which have the same type and shape, along a new first axis."""
    if not xs:
        raise ValueError(
            "The ONNX backend cannot build a tensor whose first dimension is 0 "
            "element by element, as the shape of its elements is unknown"
        )
    return _run("ConcatFromSequence", list(xs), axis=0, new_axis=1)


def _split(xs: Array) -> list[Array]:
    """The arrays along the first axis of the array."""
    return list(_evaluate("SplitToSequence", xs, axis=0, keepdims=0))


def _reshape(xs: Array, shape: Sequence[int]) -> Array:
    # `allowzero` makes a dimension of 0 mean 0, rather than that of the input.
    return _run("Reshape", xs, _index(shape), allowzero=1)


################################################################################
### Conversion of values to arrays
################################################################################


def _dtype(element_type: TensorElementType) -> np.dtype[Any]:
    match element_type:
        case "BoolElementType":
            return BOOL
        case "RatElementType":
            return RAT
        case "IndexElementType":
            return INDEX
        case _:
            assert_never(element_type)


def _array(element_type: TensorElementType, value: Any) -> Array:
    """The value, e.g. a Python number or an array, as an array of the type."""
    return np.asarray(value, dtype=_dtype(element_type))


def _rat(value: Any) -> Array:
    return _array("RatElementType", value)


def _bool(value: Any) -> Array:
    return _array("BoolElementType", value)


def _index(value: Any) -> Array:
    return _array("IndexElementType", value)


def _infer_array(value: Any) -> Array:
    """
    The value as an array whose element type is inferred from it: a Python
    number has the type that represents its Vehicle type, e.g. the value of a
    parameter, and an array keeps its own.
    """
    if isinstance(value, (bool, np.bool_)):
        return _bool(value)
    if isinstance(value, int):
        return _index(value)
    if isinstance(value, (float, Fraction)):
        return _rat(value)
    return np.asarray(value)


################################################################################
### Interpretations of Vehicle builtins in ONNX
################################################################################


@dataclass(frozen=True)
class ONNXBuiltins(ABCBuiltins[float, Array]):
    @override
    def BoolNot(self, x: Array) -> Array:
        return _run("Not", _bool(x))

    @override
    def BoolAnd(self, x: Array, y: Array) -> Array:
        return _run("And", _bool(x), _bool(y))

    @override
    def BoolOr(self, x: Array, y: Array) -> Array:
        return _run("Or", _bool(x), _bool(y))

    @override
    def BoolImplies(self, x: Array, y: Array) -> Array:
        return _run("Or", _run("Not", _bool(x)), _bool(y))

    @override
    def BoolCompareIndex(self, op: ComparisonOp, x: int, y: int) -> Array:
        return _comparison(op, _index(x), _index(y))

    @override
    def BoolCompareNat(self, op: ComparisonOp, x: int, y: int) -> Array:
        return _comparison(op, _index(x), _index(y))

    @override
    def BoolCompareRatTensor(
        self,
        op: ComparisonOp,
        pointwise_dims: Sequence[int],
        reduce_dims: Sequence[int],
        x: Array,
        y: Array,
    ) -> Array:
        result = _comparison(op, _rat(x), _rat(y))
        if not reduce_dims:
            return result
        # The dimensions that are reduced are the innermost ones.
        axes = np.arange(-len(reduce_dims), 0, dtype=INDEX)
        return _run("ReduceMin", result, axes, keepdims=0)

    @override
    def BoolReduceAnd(self, x: Array) -> Array:
        return _run("ReduceMin", _bool(x), keepdims=0)

    @override
    def BoolReduceOr(self, x: Array) -> Array:
        return _run("ReduceMax", _bool(x), keepdims=0)

    @override
    def BoolIf(self, c: Any, x: Any, y: Any) -> Any:
        # A condition that is a plain Python bool (e.g. a `Bool` parameter)
        # simply selects a branch.
        if isinstance(c, (bool, np.bool_)):
            return x if c else y
        return _select(_bool(c), x, y)

    @override
    def NegRatTensor(self, x: Array) -> Array:
        return _run("Neg", _rat(x))

    @override
    def AddRatTensor(self, x: Array, y: Array) -> Array:
        return _run("Add", _rat(x), _rat(y))

    @override
    def SubRatTensor(self, x: Array, y: Array) -> Array:
        return _run("Sub", _rat(x), _rat(y))

    @override
    def MulRatTensor(self, x: Array, y: Array) -> Array:
        return _run("Mul", _rat(x), _rat(y))

    @override
    def DivRatTensor(self, x: Array, y: Array) -> Array:
        return _run("Div", _rat(x), _rat(y))

    @override
    def MinRatTensor(self, x: Array, y: Array) -> Array:
        return _run("Min", _rat(x), _rat(y))

    @override
    def MaxRatTensor(self, x: Array, y: Array) -> Array:
        return _run("Max", _rat(x), _rat(y))

    @override
    def PowRatTensor(self, x: Array, y: float) -> Array:
        return _run("Pow", _rat(x), _rat(y))

    @override
    def LogRatTensor(self, x: Array) -> Array:
        return _run("Log", _rat(x))

    @override
    def ExpRatTensor(self, x: Array) -> Array:
        return _run("Exp", _rat(x))

    @override
    def ReduceAddRatTensor(self, xs: Array) -> Array:
        return _run("ReduceSum", _rat(xs), keepdims=0)

    @override
    def ReduceMulRatTensor(self, x: Array) -> Array:
        return _run("ReduceProd", _rat(x), keepdims=0)

    @override
    def ReduceMinRatTensor(self, x: Array) -> Array:
        return _run("ReduceMin", _rat(x), keepdims=0)

    @override
    def ReduceMaxRatTensor(self, x: Array) -> Array:
        return _run("ReduceMax", _rat(x), keepdims=0)

    @override
    def WhereTensor(self, input: Array, condition: Array, false_value: Array) -> Array:
        return _run(
            "Where", _bool(condition), _infer_array(input), _infer_array(false_value)
        )

    @override
    def Transpose(self, xs: Array) -> Array:
        # By default, `Transpose` reverses the order of the dimensions.
        return _run("Transpose", _infer_array(xs))

    @override
    def StackTensor(
        self, element_type: TensorElementType, tensors: Sequence[Array]
    ) -> Array:
        # The elements may be Python scalars, e.g. the values of parameters.
        return _stack([_array(element_type, x) for x in tensors])

    @override
    def ConstTensor(
        self,
        element_type: TensorElementType,
        value: Array | float | bool,
        shape: Sequence[int],
    ) -> Array:
        return _run("Expand", _array(element_type, value), _index(shape))

    @override
    def DenseTensor(
        self,
        element_type: TensorElementType,
        values: Sequence[float | bool],
        shape: Sequence[int],
    ) -> Array:
        # A literal is data rather than an operation, so is not built by ONNX.
        return _array(element_type, values).reshape(shape)

    @override
    def AtTensor(self, xs: Array, i: int) -> Array:
        return _run("Gather", _infer_array(xs), _index(i), axis=0)

    @override
    def ForeachTensor(self, size: int, function: Callable[[int], Array]) -> Array:
        # The function, which is given as Python, is applied to each index in
        # turn, as its body may use the index as a Python `int`, e.g. to index
        # a vector, and so cannot be the body of an ONNX `Loop`.
        return _stack([_infer_array(function(i)) for i in range(size)])

    @override
    def MapTensor(self, function: Callable[[Array], Array], xs: Array) -> Array:
        # The function, which is given as Python, is applied to each element in
        # turn, which are taken out of the tensor, and put back, by operators.
        xs = _infer_array(xs)
        elements = _split(_reshape(xs, [-1]))
        ys = _stack([_infer_array(function(x)) for x in elements])
        return _reshape(ys, xs.shape)


def _select(c: Array, x: Any, y: Any) -> Any:
    """
    Selects between the branches of a conditional. They are tensors, or records
    (dicts), vectors (lists), lists (tuples) or nestings of them, which have the
    same structure as they have the same type, and so corresponding elements are
    selected between.
    """
    if isinstance(x, dict) and isinstance(y, dict):
        return {key: _select(c, x[key], y[key]) for key in x}
    if isinstance(x, list) and isinstance(y, list):
        return [_select(c, x_elem, y_elem) for x_elem, y_elem in zip(x, y)]
    if isinstance(x, tuple) and isinstance(y, tuple):
        return tuple(_select(c, x_elem, y_elem) for x_elem, y_elem in zip(x, y))
    if isinstance(x, np.ndarray) and isinstance(y, np.ndarray):
        return _run("Where", c, x, y)
    # Other elements (e.g. indices) cannot be selected between symbolically, so
    # this requires the condition to be concrete.
    return x if bool(c) else y


################################################################################
### ONNX Translation
################################################################################


@dataclass(frozen=True, init=False)
class ONNXTranslation(PythonTranslation):
    def __init__(self) -> None:
        super().__init__(builtins=ONNXBuiltins())

    @override
    def translate_SearchRatTensor(self, expression: vcl.SearchRatTensor) -> py.expr:
        variables = ", ".join(
            f"'{variable.binder.name}'" for variable in expression.variables
        )
        raise VehicleUserError(
            provenance=None,
            problem=(
                f"The quantified variables {variables} cannot be used with the "
                "ONNX backend, as it does not support quantifiers"
            ),
            fix=(
                "Use a backend that can search for values of the variables, "
                "e.g. `vehicle_lang.backend.pytorch.PyTorchBackend()`"
            ),
        )
