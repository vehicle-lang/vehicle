"""
The ONNX reference backend, which evaluates the properties of specifications with the
semantics of the ONNX operators, as given by the reference implementation of
the ONNX specification.

Unlike the PyTorch and TensorFlow backends, it cannot be used to train with or
search specifications, and so does not support quantifiers.
"""

from __future__ import annotations

from ... import Backend
from ._translation import Array, ONNXTranslation

__all__ = ["ONNXReferenceBackend"]


class ONNXReferenceBackend(Backend[Array]):
    """Compiles the properties of a specification to ONNX operators."""

    def _translation(self) -> ONNXTranslation:
        return ONNXTranslation()
