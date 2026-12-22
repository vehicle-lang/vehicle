"""The TensorFlow backend for training with, and searching, specifications."""

from __future__ import annotations

from typing import TYPE_CHECKING

from ...common._utils import require_optional_dependency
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
