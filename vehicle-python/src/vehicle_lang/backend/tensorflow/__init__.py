"""The TensorFlow backend for training with, and searching, specifications."""

from __future__ import annotations

from pathlib import Path
from typing import TYPE_CHECKING, Any, Callable, Sequence

from typing_extensions import override

from ...common._utils import require_optional_dependency
from ...common.compiler._haskell.data import TensorShape
from ...common.compiler._haskell.resource import NetworkType
from .. import OptimisationBackend
from ._translation import TensorFlowTranslation
from .samplers import DefaultTensorFlowSampler, TensorFlowSampler

if TYPE_CHECKING:
    import tensorflow as tf
    import tf2onnx
else:  # pragma: no cover - exercised implicitly
    tf = require_optional_dependency(
        "tensorflow",
        extra="tensorflow",
        feature="The TensorFlow loss backend",
    )
    tf2onnx = require_optional_dependency(
        "tf2onnx",
        extra="tensorflow",
        feature="Verifying TensorFlow networks",
    )

__all__ = [
    "TensorFlowBackend",
    "TensorFlowSampler",
    "DefaultTensorFlowSampler",
]


class TensorFlowBackend(OptimisationBackend[tf.Tensor]):
    """Compiles the properties of a specification to TensorFlow."""

    @override
    def _translation(self) -> TensorFlowTranslation:
        return TensorFlowTranslation()

    @override
    def _library_name(self) -> str:
        return "TensorFlow"

    @override
    def _is_network(self, value: Any) -> bool:
        return isinstance(value, tf.keras.Model)

    @override
    def _network_file_extensions(self) -> Sequence[str]:
        return (".keras", ".h5")

    @override
    def _load_network(self, file: Path) -> tf.keras.Model:
        return tf.keras.models.load_model(file)

    @override
    def _export_model_to_onnx(
        self, network: tf.keras.Model, input_shapes: Sequence[Sequence[int]], file: Path
    ) -> None:

        input_signature = [
            tf.TensorSpec(tuple(shape), tf.float32, name=f"input{i}")
            for i, shape in enumerate(input_shapes)
        ]
        tf2onnx.convert.from_keras(
            network, input_signature=input_signature, output_path=str(file)
        )

    @override
    def _network_function(
        self, network: tf.keras.Model, network_type: NetworkType[TensorShape]
    ) -> Callable[..., tf.Tensor]:
        def apply(*inputs: tf.Tensor) -> tf.Tensor:
            # Keras models with several inputs take them as a list.
            output: tf.Tensor = network(inputs[0] if len(inputs) == 1 else list(inputs))
            return output

        return apply

    @override
    def _default_training_sampler(self) -> TensorFlowSampler:
        return DefaultTensorFlowSampler()

    @override
    def _default_search_sampler(self) -> TensorFlowSampler:
        # By default, we only optimise each bound variable for one trajectory with 10 steps
        return DefaultTensorFlowSampler(num_samples=1, num_steps=10)
