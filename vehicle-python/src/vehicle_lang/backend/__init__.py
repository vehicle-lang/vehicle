"""
The tensor libraries that the properties of specifications can be compiled to,
and the interface that each of them implements.
"""

from __future__ import annotations

from abc import ABC, abstractmethod
from typing import TYPE_CHECKING, Any, Generic

from .abstract import PythonTranslation
from .abstract._builtins import Tensor
from .abstract._samplers import ABCSampler

if TYPE_CHECKING:
    # Imported only for type checking, as `vehicle_lang.searching` imports this module.
    from ..searching._execute import CompiledSearchVariable


class Backend(ABC, Generic[Tensor]):
    """
    A tensor library that the properties of a specification can be compiled to,
    e.g. `vehicle_lang.backend.onnx.ONNXReferenceBackend()`.
    """

    @abstractmethod
    def _translation(self) -> PythonTranslation:
        """The translation of specifications to Python code that uses the library."""


class OptimisationBackend(Backend[Tensor]):
    """
    A tensor library that can also be used to optimise the properties of a
    specification, i.e. to train with them or to search them, e.g.
    `vehicle_lang.backend.pytorch.PyTorchBackend()`.
    """

    @abstractmethod
    def _default_training_sampler(self) -> ABCSampler[Any, Tensor]:
        """The sampler used when training for each variable without one."""

    @abstractmethod
    def _default_search_sampler(self) -> ABCSampler[Any, Tensor]:
        """The sampler used when searching for each variable without one."""

    @abstractmethod
    def _initial_point(self, bound_var: CompiledSearchVariable[Tensor]) -> Tensor:
        """A uniformly random starting point within the bound variable's bounds."""
