"""
The tensor libraries that the properties of specifications can be compiled to,
and the interface that each of them implements.
"""

from __future__ import annotations

from abc import ABC, abstractmethod
from pathlib import Path
from typing import Any, Callable, Generic, Literal, Sequence, assert_never, get_args

from ..common.compiler._haskell.data import TensorShape
from ..common.compiler._haskell.resource import NetworkType
from .abstract import PythonTranslation
from .abstract._builtins import Tensor
from .abstract._samplers import ABCSampler


class Backend(ABC, Generic[Tensor]):
    """
    A tensor library that the properties of a specification can be compiled to,
    e.g. `vehicle_lang.backend.onnx.ONNXReferenceBackend()`.
    """

    @abstractmethod
    def _translation(self) -> PythonTranslation:
        """The translation of specifications to Python code that uses the library."""

    @abstractmethod
    def _library_name(self) -> str:
        """The name of the library, as it is shown to the user, e.g. `PyTorch`."""

    @abstractmethod
    def _is_network(self, value: Any) -> bool:
        """Whether the value is a network of the library, e.g. a PyTorch module."""

    @abstractmethod
    def _network_file_extensions(self) -> Sequence[str]:
        """The extensions of the files that `_load_network` loads, e.g. `.onnx`."""

    @abstractmethod
    def _load_network(self, file: Path) -> Any:
        """
        Loads a network of the library from a file, whose extension is one of
        `_network_file_extensions`.
        """

    @abstractmethod
    def _export_model_to_onnx(
        self, network: Any, input_shapes: Sequence[Sequence[int]], file: Path
    ) -> None:
        """
        Writes the network to the file in the ONNX format, given the shape of
        each of its inputs, including any batch dimensions.
        """

    @abstractmethod
    def _network_function(
        self, network: Any, network_type: NetworkType[TensorShape]
    ) -> Callable[..., Tensor]:
        """
        The function that applies the network to tensors of the library, with
        one argument for each of its inputs, including any batch dimensions,
        as the networks are applied by the compiled specification.

        :param network_type: the type of the network in the specification,
            without its batch dimensions, which the shapes of the network's
            own inputs and outputs may differ from, e.g. those of an ONNX model,
            which the solvers reshape to the types in the specification.
        """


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


# The names of the backends that can optimise.
OptimisationBackendName = Literal["pytorch", "tensorflow"]

# The names of the backends, as given to `vehicle_lang.Specification` and to
# `vehicle verify --backend`.
BackendName = Literal["onnx", OptimisationBackendName]

BACKEND_NAMES: Sequence[BackendName] = get_args(BackendName)


def load_backend(name: BackendName) -> Backend[Any]:
    """
    The backend with the given name. Its library is only imported now, as the
    libraries of the backends are optional dependencies.

    :raises ValueError: If there is no backend with the name.
    :raises ModuleNotFoundError: If the library of the backend is not installed.
    """
    # The type checker rejects other names, but untyped code can give them.
    if name not in BACKEND_NAMES:
        names = ", ".join(repr(known) for known in BACKEND_NAMES)
        raise ValueError(f"Unknown backend {name!r}, expected one of {names}")
    match name:
        case "onnx":
            from .onnx.reference import ONNXReferenceBackend

            return ONNXReferenceBackend()
        case "pytorch":
            from .pytorch import PyTorchBackend

            return PyTorchBackend()
        case "tensorflow":
            from .tensorflow import TensorFlowBackend

            return TensorFlowBackend()
        case _:
            assert_never(name)
