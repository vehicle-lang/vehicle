"""The PyTorch backend for training with, and searching, specifications."""

from __future__ import annotations

from typing import TYPE_CHECKING

from ...common._utils import require_optional_dependency
from ...searching._execute import CompiledSearchVariable
from .. import OptimisationBackend
from ._translation import PyTorchTranslation
from .samplers import DefaultPyTorchSampler, PyTorchSampler

if TYPE_CHECKING:
    import torch
else:  # pragma: no cover - exercised implicitly
    torch = require_optional_dependency(
        "torch",
        extra="pytorch",
        feature="The PyTorch loss backend",
    )

__all__ = [
    "PyTorchBackend",
    "PyTorchSampler",
    "DefaultPyTorchSampler",
]


class PyTorchBackend(OptimisationBackend[torch.Tensor]):
    """Compiles the properties of a specification to PyTorch."""

    def _translation(self) -> PyTorchTranslation:
        return PyTorchTranslation()

    def _default_training_sampler(self) -> PyTorchSampler:
        return DefaultPyTorchSampler()

    def _default_search_sampler(self) -> PyTorchSampler:
        # By default, we only optimise each bound variable for one trajectory with 10 steps
        return DefaultPyTorchSampler(num_samples=1, num_steps=10)

    def _initial_point(
        self, bound_var: CompiledSearchVariable[torch.Tensor]
    ) -> torch.Tensor:
        lower_bound: torch.Tensor = bound_var.lower_bound
        upper_bound: torch.Tensor = bound_var.upper_bound
        range_size = upper_bound - lower_bound
        return (
            lower_bound
            + torch.rand(bound_var.dims, dtype=lower_bound.dtype) * range_size
        )
