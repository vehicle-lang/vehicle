from abc import ABCMeta, abstractmethod
from enum import Enum
from typing import Any, Callable, Mapping, Optional

from typing_extensions import Protocol, TypeAlias

DeclarationName: TypeAlias = str
"""
A name of a top-level declaration in a Vehicle specification file.
"""

QuantifiedVariableName: TypeAlias = str
"""
A name of a quantified variable in a Vehicle specification file.
"""


class Target(Protocol):
    """
    Translation targets from Vehicle to Python.

    Valid values are either `Explicit` or any member of `DifferentiableLogic`.
    """

    @property
    def _vehicle_option_name(self) -> str: ...


class Explicit(Enum):
    """
    The direct translation from Vehicle to Python.
    """

    Explicit = 1

    @property
    def _vehicle_option_name(self) -> str:
        return "Explicit"


class DifferentiableLogic(metaclass=ABCMeta):
    @abstractmethod
    def _vehicle_option_name(self) -> str: ...

    def _vehicle_parameters(self) -> Mapping[DeclarationName, Any]:
        """
        The values of the parameters of the logic that were provided when it was
        created. These are inlined into the loss functions when they are compiled.
        """
        return {}


class VehicleDifferentiableLogic(DifferentiableLogic):
    def _vehicle_option_name(self) -> str:
        return "VehicleLoss"


class DL2DifferentiableLogic(DifferentiableLogic):
    def _vehicle_option_name(self) -> str:
        return "DL2Loss"


class QLLAdditiveDifferentiableLogic(DifferentiableLogic):
    """
    A logic whose conjunction and disjunction are smooth approximations of `max`
    and `min`, whose sharpness is controlled by the parameter `qllTemperature`.

    If `qllTemperature` is provided, then its value is inlined into the loss
    functions when they are compiled. Otherwise, the loss functions take it as
    an argument instead, which allows its value to be changed during training.
    """

    def __init__(self, *, qllTemperature: Optional[Any] = None) -> None:
        self._parameters = (
            {} if qllTemperature is None else {"qllTemperature": qllTemperature}
        )

    def _vehicle_option_name(self) -> str:
        return "QLLAdditive"

    def _vehicle_parameters(self) -> Mapping[DeclarationName, Any]:
        return self._parameters


class CustomDifferentiableLogic(DifferentiableLogic):
    """
    A differentiable logic referred to by name: either one declared in the
    specification, or one of the logics built in to Vehicle.

    The values of any of the parameters that the logic depends on can be
    provided as keyword arguments, in which case they are inlined into the loss
    functions when they are compiled. The loss functions take any other
    parameters as arguments instead.
    """

    def __init__(self, name: str, /, **parameters: Any) -> None:
        self._name = name
        self._parameters = parameters

    def _vehicle_option_name(self) -> str:
        return self._name

    def _vehicle_parameters(self) -> Mapping[DeclarationName, Any]:
        return self._parameters


class LossBackend(Enum):
    """
    The backends supported for loss function computation.
    """

    TensorFlow = 1
    PyTorch = 2

    @property
    def _vehicle_option_name(self) -> str:
        return {
            LossBackend.TensorFlow: "TensorFlow",
            LossBackend.PyTorch: "PyTorch",
        }[self]


class LossMode(Enum):
    """
    The use cases for which loss functions can be generated.
    """

    Training = 1
    Search = 2

    def _vehicle_option_name(self) -> str:
        return {
            LossMode.Training: "Training",
            LossMode.Search: "Search",
        }[self]


class QueryFormat(Enum):
    """
    The query formats supported by Vehicle.
    """

    VNNLib = 1
    Marabou = 2

    def _vehicle_option_name(self) -> str:
        return {
            QueryFormat.VNNLib: "VNNLibQueries",
            QueryFormat.Marabou: "MarabouQueries",
        }[self]


class ITP(Enum):
    """
    The ITPs supported by Vehicle.
    """

    Agda = 1
    Rocq = 2

    def _vehicle_option_name(self) -> str:
        return {ITP.Agda: "Agda", ITP.Rocq: "Rocq"}[self]


class ExportTarget(Enum):
    """
    The target to export to. Only Agda is currently supported.
    """

    Agda = 1
    Rocq = 2

    def _vehicle_option_name(self) -> str:
        return {ExportTarget.Agda: "Agda", ExportTarget.Rocq: "Rocq"}[self]


class _SamplerProtocol(Protocol):
    def get_loss(self, *args: Any, **kwargs: Any) -> Any: ...


TranslationFactory = Callable[[], Any]
SamplerFactory = Callable[[], _SamplerProtocol]
