"""
The ONNX reference backend, which evaluates the properties of specifications with the
semantics of the ONNX operators, as given by the reference implementation of
the ONNX specification.

Unlike the PyTorch and TensorFlow backends, it cannot be used to train with or
search specifications, and so does not support quantifiers.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any, Callable, List, Optional, Sequence, Tuple

import numpy as np
import onnx
from onnx import helper
from onnx.reference import ReferenceEvaluator
from typing_extensions import override

from ....common.compiler._haskell.data import TensorShape
from ....common.compiler._haskell.resource import (
    IOModality,
    MultiModal,
    NetworkType,
    UniModal,
)
from ... import Backend
from ._translation import Array, ONNXTranslation, _rat

__all__ = ["ONNXReferenceBackend"]


class ONNXReferenceBackend(Backend[Array]):
    """Compiles the properties of a specification to ONNX operators."""

    @override
    def _translation(self) -> ONNXTranslation:
        return ONNXTranslation()

    @override
    def _library_name(self) -> str:
        return "ONNX"

    @override
    def _is_network(self, value: Any) -> bool:
        return isinstance(value, onnx.ModelProto)

    @override
    def _network_file_extensions(self) -> Sequence[str]:
        return (".onnx",)

    @override
    def _load_network(self, file: Path) -> onnx.ModelProto:
        return onnx.load(file)

    @override
    def _export_model_to_onnx(
        self,
        network: onnx.ModelProto,
        input_shapes: Sequence[Sequence[int]],
        file: Path,
    ) -> None:
        onnx.save(network, file)

    @override
    def _network_function(
        self, network: onnx.ModelProto, network_type: NetworkType[TensorShape]
    ) -> Callable[..., Array]:
        """
        Evaluates the network with the reference implementation, taking an array
        for each of its inputs, in order, and returning its only output.

        As the solvers do, the inputs and output are reshaped between the shapes
        of the model and the shapes in the specification, which often differ by
        dimensions of size 1, e.g. a model may take an input of shape [1, 1, 1, 5]
        where the specification has [5]. Any batch dimensions of the arguments,
        i.e. their dimensions beyond those in the specification, are kept in the
        output.
        """
        evaluator = ReferenceEvaluator(network)
        # Models written with old versions of ONNX also list their weights as inputs.
        weights = {initializer.name for initializer in network.graph.initializer}
        inputs = [
            (
                input.name,
                helper.tensor_dtype_to_np_dtype(input.type.tensor_type.elem_type),
                _model_shape(input),
            )
            for input in network.graph.input
            if input.name not in weights
        ]
        [first_input_shape, *_] = _shapes(network_type.networkInputType)
        [output_shape] = _shapes(network_type.networkOutputType)
        name = network.graph.name or "network"

        def apply(*arguments: Array) -> Array:
            if len(arguments) != len(inputs):
                raise TypeError(
                    f"the ONNX network '{name}' has {len(inputs)} inputs, but was "
                    f"applied to {len(arguments)}"
                )
            batch_shape = arguments[0].shape[
                : arguments[0].ndim - len(first_input_shape)
            ]
            feeds = {}
            for (input_name, dtype, shape), argument in zip(inputs, arguments):
                array = np.asarray(argument, dtype=dtype)
                feeds[input_name] = array if shape is None else array.reshape(shape)
            outputs = evaluator.run(None, feeds)
            if len(outputs) != 1:
                raise TypeError(
                    f"the ONNX network '{name}' has {len(outputs)} outputs, but "
                    "networks with several outputs are not supported"
                )
            return _rat(np.asarray(outputs[0]).reshape(batch_shape + output_shape))

        return apply


def _shapes(modality: IOModality[TensorShape]) -> List[TensorShape]:
    """The shape of each of the tensors of an input or output of a network."""
    if isinstance(modality, UniModal):
        return [modality.representation.shape]
    assert isinstance(modality, MultiModal)
    return [representation.shape for _, representation in modality.representations]


def _model_shape(value: onnx.ValueInfoProto) -> Optional[Tuple[int, ...]]:
    """
    The shape of an input of the model, to reshape an array to, in which a
    dimension of unknown size is -1, unless more than one is unknown.
    """
    if not value.type.tensor_type.HasField("shape"):
        return None
    shape = tuple(
        dim.dim_value if dim.HasField("dim_value") else -1
        for dim in value.type.tensor_type.shape.dim
    )
    return shape if shape.count(-1) <= 1 else None
