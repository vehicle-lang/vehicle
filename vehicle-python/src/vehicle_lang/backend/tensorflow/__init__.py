"""The TensorFlow backend for training with, and searching, specifications."""

from __future__ import annotations

from typing import TYPE_CHECKING

from ...common._utils import require_optional_dependency
from ...searching._execute import CompiledSearchVariable
from .. import OptimisationBackend
from ._translation import TensorFlowTranslation
from .samplers import DefaultTensorFlowSampler, TensorFlowSampler

if TYPE_CHECKING:
    import tensorflow as tf
else:  # pragma: no cover - exercised implicitly
    tf = require_optional_dependency(
        "tensorflow",
        extra="tensorflow",
        feature="The TensorFlow loss backend",
    )

__all__ = [
    "TensorFlowBackend",
    "TensorFlowSampler",
    "DefaultTensorFlowSampler",
]


class TensorFlowBackend(OptimisationBackend[tf.Tensor]):
    """Compiles the properties of a specification to TensorFlow."""

    def _translation(self) -> TensorFlowTranslation:
        return TensorFlowTranslation()

    def _default_training_sampler(self) -> TensorFlowSampler:
        return DefaultTensorFlowSampler()

    def _default_search_sampler(self) -> TensorFlowSampler:
        # By default, we only optimise each bound variable for one trajectory with 10 steps
        return DefaultTensorFlowSampler(num_samples=1, num_steps=10)

    def _initial_point(self, bound_var: CompiledSearchVariable[tf.Tensor]) -> tf.Tensor:
        lower_bound = tf.cast(bound_var.lower_bound, tf.float32)
        upper_bound = tf.cast(bound_var.upper_bound, tf.float32)
        range_size = upper_bound - lower_bound
        return (
            lower_bound
            + tf.random.uniform(shape=bound_var.dims, dtype=tf.float32) * range_size
        )
