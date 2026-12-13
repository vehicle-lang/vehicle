"""Backend-specific helpers for Vehicle loss compilation."""

from numbers import Real
from pathlib import Path
from typing import TYPE_CHECKING, Any, Iterable, Mapping

from .. import session as session
from .._ast import _nodes
from ..error import VehicleInternalError
from ..typing import (
    DeclarationName,
    DifferentiableLogic,
    LossMode,
    VehicleDifferentiableLogic,
)

__all__ = ["load_ast", "tensorflow", "pytorch"]

if TYPE_CHECKING:  # pragma: no cover - import-time only typing aid
    from . import pytorch as pytorch
    from . import tensorflow as tensorflow


def load_ast(
    path: str | Path,
    *,
    mode: LossMode = LossMode.Training,
    declarations: Iterable[DeclarationName] = (),
    target: DifferentiableLogic = VehicleDifferentiableLogic(),
    parameters: Mapping[DeclarationName, Any] = {},
) -> _nodes.Program:
    """
    Compile a specification to the AST of its loss functions.

    The values of the provided parameters, along with those of the parameters
    provided when creating the logic, are inlined into the loss functions. Any
    other parameters remain arguments of the loss functions.
    """
    parameter_values = _merge_parameters(target, parameters)
    args = [
        "--json",
        "compile",
        "loss",
        "--lossMode",
        mode._vehicle_option_name(),
        "--logic",
        target._vehicle_option_name(),
        f"--specification={path}",
        *[f"--declaration={declaration_name}" for declaration_name in declarations],
        *[
            f"--parameter={name}:{_format_parameter_value(name, value)}"
            for name, value in parameter_values.items()
        ],
    ]
    out = session.execute_command(args)
    if out is None:
        raise VehicleInternalError("no output")
    return _nodes.Program.from_json(out)


def _merge_parameters(
    logic: DifferentiableLogic, parameters: Mapping[DeclarationName, Any]
) -> dict[DeclarationName, Any]:
    """
    Combines the values of the parameters provided directly with those provided
    when creating the logic, which must not contradict each other.
    """
    merged = dict(parameters)
    for name, value in logic._vehicle_parameters().items():
        if name in merged and merged[name] != value:
            raise ValueError(
                f"Contradictory values {merged[name]!r} and {value!r} were provided "
                f"for the parameter {name!r} by `parameters` and by the logic."
            )
        merged[name] = value
    return merged


def _format_parameter_value(name: DeclarationName, value: Any) -> str:
    """
    Formats the value of a parameter so that it can be passed to Vehicle, which
    is only possible for constants, as their values are inlined when compiling.
    """
    if isinstance(value, Real):
        return str(value)
    raise TypeError(
        f"The value {value!r} provided for the parameter {name!r} is not a "
        "boolean or a number, and so cannot be inlined into the loss functions. "
        "Instead, do not provide it when loading the specification, and pass it "
        "to the loss functions as an argument."
    )
