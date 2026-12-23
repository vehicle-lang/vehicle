"""
The machine learning frameworks that Vehicle has loss backends for, behind one
interface, so that each test of the backends can be written once and run with
every framework. The `framework` fixture gives each of them in turn.

Networks are described by framework-independent layers, from which each
framework builds a network of its own kind, i.e. a PyTorch module or a Keras
model, as a user would pass to Vehicle.
"""

import random
from abc import ABC, abstractmethod
from dataclasses import dataclass
from typing import Any, Callable, Dict, List, Optional, Sequence, Tuple, Union

import pytest
from vehicle_lang.backend import OptimisationBackend, OptimisationBackendName

################################################################################
# Networks


@dataclass(frozen=True)
class Linear:
    """A fully connected layer, whose weights are given as one row per output."""

    weights: Sequence[Sequence[float]]
    bias: Optional[Sequence[float]] = None

    @property
    def inputs(self) -> int:
        return len(self.weights[0])

    @property
    def outputs(self) -> int:
        return len(self.weights)

    @staticmethod
    def random(inputs: int, outputs: int, seed: int = 0) -> "Linear":
        """A layer whose weights and bias are drawn uniformly from [-1, 1]."""
        weights = uniform(outputs, inputs, -1.0, 1.0, seed)
        [bias] = uniform(1, outputs, -1.0, 1.0, seed + 1)
        return Linear(weights, bias)


@dataclass(frozen=True)
class ReLU:
    pass


@dataclass(frozen=True)
class Flatten:
    """Flattens all but the batch dimension."""


Layer = Union[Linear, ReLU, Flatten]


def uniform(
    rows: int, columns: int, low: float, high: float, seed: int = 0
) -> List[List[float]]:
    """A matrix of values drawn uniformly from [low, high]."""
    generator = random.Random(seed)
    return [[generator.uniform(low, high) for _ in range(columns)] for _ in range(rows)]


################################################################################
# Frameworks


class Optimiser(ABC):
    @abstractmethod
    def step(self, loss: Callable[[], Any]) -> Any:
        """Takes a step that reduces the loss, and returns its value before it."""


class Framework(ABC):
    # The name of the framework's backend, which also identifies the tests run
    # with the framework.
    name: OptimisationBackendName

    # The base class of the samplers of the framework.
    Sampler: type

    # The exception raised when a quantifier's domain is empty.
    empty_domain_error: type[Exception]

    @abstractmethod
    def backend(self) -> OptimisationBackend[Any]: ...

    @abstractmethod
    def seed(self, seed: int) -> None:
        """Seeds the framework's random numbers, which the samplers use."""

    @abstractmethod
    def default_sampler(self, **kwargs: Any) -> Any: ...

    def fixed_points_sampler(self, points: Sequence[Any]) -> Any:
        """
        A sampler that evaluates the body of a quantifier at the given points
        rather than searching, so that a test can predict its value.
        """
        framework = self

        class FixedPointsSampler(self.Sampler):  # type: ignore[name-defined,misc]
            def initial_point(
                self, dims: Sequence[int], lower_bound: Any, upper_bound: Any
            ) -> Any:
                return points[0]

            def _get_loss_and_input(
                self,
                dims: Sequence[int],
                lower_bound: Any,
                upper_bound: Any,
                search_lambda: Callable[[Any], Any],
            ) -> Tuple[Any, Any]:
                losses = [framework.reshape(search_lambda(p), ()) for p in points]
                return framework.stack(losses), framework.stack(points)

        return FixedPointsSampler()

    @abstractmethod
    def tensor(self, values: Any, dtype: str = "float32") -> Any:
        """A tensor of the values, with the type of the given name, e.g. `int64`."""

    @abstractmethod
    def to_python(self, tensor: Any) -> Any:
        """
        The value of the tensor as a Python number or boolean, or as nested
        lists of them, detached from any computation of gradients.
        """

    @abstractmethod
    def stack(self, tensors: Sequence[Any]) -> Any:
        """The tensors, which have the same shape, stacked along a new first dimension."""

    @abstractmethod
    def reshape(self, tensor: Any, shape: Sequence[int]) -> Any: ...

    @abstractmethod
    def all(self, tensor: Any) -> bool:
        """Whether every element of the boolean tensor is true."""

    @abstractmethod
    def is_finite(self, tensor: Any) -> bool:
        """Whether every element of the tensor is finite."""

    @abstractmethod
    def network(self, *layers: Layer) -> Any:
        """A network made of the layers, which may be trained."""

    @abstractmethod
    def loss_and_gradients(
        self, network: Any, loss: Callable[[], Any]
    ) -> Tuple[Any, List[Any]]:
        """
        The loss, and its gradient with respect to each parameter of the
        network, which is `None` if the loss does not depend on the parameter.
        """

    @abstractmethod
    def adam(self, network: Any, learning_rate: float) -> Optimiser: ...


class PyTorch(Framework):
    name = "pytorch"

    def __init__(self) -> None:
        import torch
        from vehicle_lang.backend.pytorch import PyTorchBackend, PyTorchSampler
        from vehicle_lang.backend.pytorch.samplers import DefaultPyTorchSampler

        self.torch = torch
        self._backend = PyTorchBackend
        self._default_sampler = DefaultPyTorchSampler
        self.Sampler = PyTorchSampler
        self.empty_domain_error = ValueError

    def backend(self) -> OptimisationBackend[Any]:
        return self._backend()

    def seed(self, seed: int) -> None:
        self.torch.manual_seed(seed)

    def default_sampler(self, **kwargs: Any) -> Any:
        return self._default_sampler(**kwargs)

    def tensor(self, values: Any, dtype: str = "float32") -> Any:
        return self.torch.tensor(values, dtype=getattr(self.torch, dtype))

    def to_python(self, tensor: Any) -> Any:
        return self.torch.as_tensor(tensor).detach().tolist()

    def stack(self, tensors: Sequence[Any]) -> Any:
        return self.torch.stack(list(tensors))

    def reshape(self, tensor: Any, shape: Sequence[int]) -> Any:
        return self.torch.as_tensor(tensor).reshape(tuple(shape))

    def all(self, tensor: Any) -> bool:
        return bool(self.torch.all(tensor))

    def is_finite(self, tensor: Any) -> bool:
        return self.all(self.torch.isfinite(self.torch.as_tensor(tensor)))

    def network(self, *layers: Layer) -> Any:
        nn = self.torch.nn
        modules: List[Any] = []
        for layer in layers:
            if isinstance(layer, Linear):
                linear = nn.Linear(
                    layer.inputs, layer.outputs, bias=layer.bias is not None
                )
                with self.torch.no_grad():
                    linear.weight.copy_(self.tensor(layer.weights))
                    if layer.bias is not None:
                        linear.bias.copy_(self.tensor(layer.bias))
                modules.append(linear)
            elif isinstance(layer, ReLU):
                modules.append(nn.ReLU())
            elif isinstance(layer, Flatten):
                modules.append(nn.Flatten())
            else:
                raise TypeError(f"unknown layer {layer}")
        return nn.Sequential(*modules)

    def loss_and_gradients(
        self, network: Any, loss: Callable[[], Any]
    ) -> Tuple[Any, List[Any]]:
        network.zero_grad(set_to_none=True)
        value = loss()
        value.backward()
        return value, [parameter.grad for parameter in network.parameters()]

    def adam(self, network: Any, learning_rate: float) -> Optimiser:
        return _PyTorchAdam(
            self.torch.optim.Adam(network.parameters(), lr=learning_rate)
        )


@dataclass
class _PyTorchAdam(Optimiser):
    optimiser: Any

    def step(self, loss: Callable[[], Any]) -> Any:
        self.optimiser.zero_grad()
        value = loss()
        value.backward()
        self.optimiser.step()
        return value


class TensorFlow(Framework):
    name = "tensorflow"

    def __init__(self) -> None:
        import tensorflow as tf
        from vehicle_lang.backend.tensorflow import (
            TensorFlowBackend,
            TensorFlowSampler,
        )
        from vehicle_lang.backend.tensorflow.samplers import DefaultTensorFlowSampler

        self.tf = tf
        self._backend = TensorFlowBackend
        self._default_sampler = DefaultTensorFlowSampler
        self.Sampler = TensorFlowSampler
        self.empty_domain_error = tf.errors.InvalidArgumentError

    def backend(self) -> OptimisationBackend[Any]:
        return self._backend()

    def seed(self, seed: int) -> None:
        self.tf.random.set_seed(seed)

    def default_sampler(self, **kwargs: Any) -> Any:
        return self._default_sampler(**kwargs)

    def tensor(self, values: Any, dtype: str = "float32") -> Any:
        return self.tf.constant(values, dtype=getattr(self.tf, dtype))

    def to_python(self, tensor: Any) -> Any:
        return self.tf.convert_to_tensor(tensor).numpy().tolist()

    def stack(self, tensors: Sequence[Any]) -> Any:
        return self.tf.stack(list(tensors))

    def reshape(self, tensor: Any, shape: Sequence[int]) -> Any:
        return self.tf.reshape(tensor, tuple(shape))

    def all(self, tensor: Any) -> bool:
        return bool(self.tf.reduce_all(tensor))

    def is_finite(self, tensor: Any) -> bool:
        return self.all(self.tf.math.is_finite(tensor))

    def network(self, *layers: Layer) -> Any:
        keras = self.tf.keras
        constant = keras.initializers.Constant
        modules: List[Any] = []
        for layer in layers:
            if isinstance(layer, Linear):
                # Keras stores the transpose of the weights, one row per input.
                kernel = self.tf.transpose(self.tensor(layer.weights))
                modules.append(
                    keras.layers.Dense(
                        layer.outputs,
                        kernel_initializer=constant(kernel),
                        use_bias=layer.bias is not None,
                        bias_initializer=constant(self.tensor(layer.bias or [])),
                    )
                )
            elif isinstance(layer, ReLU):
                modules.append(keras.layers.ReLU())
            elif isinstance(layer, Flatten):
                modules.append(keras.layers.Flatten())
            else:
                raise TypeError(f"unknown layer {layer}")
        return keras.Sequential(modules)

    def loss_and_gradients(
        self, network: Any, loss: Callable[[], Any]
    ) -> Tuple[Any, List[Any]]:
        with self.tf.GradientTape() as tape:
            value = loss()
        return value, tape.gradient(value, network.trainable_variables)

    def adam(self, network: Any, learning_rate: float) -> Optimiser:
        return _TensorFlowAdam(
            self, network, self.tf.keras.optimizers.Adam(learning_rate=learning_rate)
        )


@dataclass
class _TensorFlowAdam(Optimiser):
    framework: TensorFlow
    network: Any
    optimiser: Any

    def step(self, loss: Callable[[], Any]) -> Any:
        value, gradients = self.framework.loss_and_gradients(self.network, loss)
        self.optimiser.apply_gradients(zip(gradients, self.network.trainable_variables))
        return value


# The frameworks, with the marks of the tests that use them, by name.
FRAMEWORKS: Dict[str, Tuple[Callable[[], Framework], pytest.MarkDecorator]] = {
    "pytorch": (PyTorch, pytest.mark.requires_torch),
    "tensorflow": (TensorFlow, pytest.mark.requires_tensorflow),
}
