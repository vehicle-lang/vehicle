"""
Small ONNX networks for the tests of verification, whose outputs agree with
the answers that the tests make the solver give, so that the witnesses found
by the solver are accepted when they are checked.
"""

from pathlib import Path
from typing import Sequence

import onnx
from onnx import TensorProto, helper

from .paths import DATA_PATH

# A network of type `Real -> Real` that halves its input, i.e. `f 0.5 = 0.25`,
# written by `affine_network(HALF_NETWORK, 0.5)`.
HALF_NETWORK = DATA_PATH / "half.onnx"

_OPSET = [helper.make_opsetid("", 21)]


def _save(
    file: Path,
    input_shape: Sequence[int],
    output_shape: Sequence[int],
    nodes: Sequence[onnx.NodeProto],
    weights: Sequence[onnx.TensorProto],
) -> Path:
    x = helper.make_tensor_value_info("x", TensorProto.FLOAT, list(input_shape))
    y = helper.make_tensor_value_info("y", TensorProto.FLOAT, list(output_shape))
    graph = helper.make_graph(list(nodes), file.stem, [x], [y], list(weights))
    model = helper.make_model(graph, opset_imports=_OPSET)
    onnx.checker.check_model(model, full_check=True)
    onnx.save(model, file)
    return file


def affine_network(
    file: Path, scale: float, offset: float = 0.0, shape: Sequence[int] = ()
) -> Path:
    """
    Writes a network that computes `scale * x + offset` element-wise, for
    inputs of the given shape, which by default is that of a scalar. The scale
    and offset are tensors of that shape, so that the output only has that
    shape if the input does.
    """
    size = 1
    for dimension in shape:
        size *= dimension
    return _save(
        file,
        shape,
        shape,
        [
            helper.make_node("Mul", ["x", "scale"], ["scaled"]),
            helper.make_node("Add", ["scaled", "offset"], ["y"]),
        ],
        [
            helper.make_tensor("scale", TensorProto.FLOAT, shape, [scale] * size),
            helper.make_tensor("offset", TensorProto.FLOAT, shape, [offset] * size),
        ],
    )


def linear_network(file: Path, weights: Sequence[Sequence[float]]) -> Path:
    """
    Writes a network that multiplies its input, a vector, by the weights, which
    are given as one row per output.
    """
    columns = [list(column) for column in zip(*weights)]
    return _save(
        file,
        [len(columns)],
        [len(weights)],
        [helper.make_node("MatMul", ["x", "weights"], ["y"])],
        [
            helper.make_tensor(
                "weights",
                TensorProto.FLOAT,
                [len(columns), len(weights)],
                [value for column in columns for value in column],
            )
        ],
    )
