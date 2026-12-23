"""The PyTorch backend for training with, and searching, specifications."""

from __future__ import annotations

from pathlib import Path
from typing import TYPE_CHECKING, Any, Callable, Sequence

from typing_extensions import override

from ...common._utils import require_optional_dependency
from ...common.compiler._haskell.data import TensorShape
from ...common.compiler._haskell.resource import NetworkType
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
    # The ONNX exporter of `torch.export` requires the `onnxscript` package.
    require_optional_dependency(
        "onnxscript",
        extra="pytorch",
        feature="Verifying PyTorch networks",
    )

__all__ = [
    "PyTorchBackend",
    "PyTorchSampler",
    "DefaultPyTorchSampler",
]


class PyTorchBackend(OptimisationBackend[torch.Tensor]):
    """Compiles the properties of a specification to PyTorch."""

    @override
    def _translation(self) -> PyTorchTranslation:
        return PyTorchTranslation()

    @override
    def _library_name(self) -> str:
        return "PyTorch"

    @override
    def _is_network(self, value: Any) -> bool:
        return isinstance(value, torch.nn.Module)

    @override
    def _network_file_extensions(self) -> Sequence[str]:
        return (".pt2",)

    @override
    def _load_network(self, file: Path) -> torch.nn.Module:
        # A program exported by `torch.export.save`, unlike a pickled module,
        # can be loaded without running arbitrary code.
        return torch.export.load(file).module()

    @override
    def _export_model_to_onnx(
        self,
        network: torch.nn.Module,
        input_shapes: Sequence[Sequence[int]],
        file: Path,
    ) -> None:
        example_inputs = tuple(torch.zeros(tuple(shape)) for shape in input_shapes)
        torch.onnx.export(
            network,
            example_inputs,
            str(file),
            # The weights are kept in the file, which would otherwise not be
            # the only file that the network depends on.
            external_data=False,
            verbose=False,
        )

    @override
    def _network_function(
        self, network: torch.nn.Module, network_type: NetworkType[TensorShape]
    ) -> Callable[..., torch.Tensor]:
        def apply(*inputs: torch.Tensor) -> torch.Tensor:
            with torch.no_grad():
                output: torch.Tensor = network(*inputs)
            return output

        return apply

    @override
    def _default_training_sampler(self) -> PyTorchSampler:
        return DefaultPyTorchSampler()

    @override
    def _default_search_sampler(self) -> PyTorchSampler:
        return DefaultPyTorchSampler(num_samples=1, num_steps=10)
