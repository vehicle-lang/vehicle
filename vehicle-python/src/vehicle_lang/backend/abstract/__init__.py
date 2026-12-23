"""Translate Vehicle loss ASTs into executable Python."""

from numbers import Real
from pathlib import Path
from typing import Any, Iterable, List, Mapping

from ...common.compiler._haskell import program as vcl
from ...common.compiler._utils import merge_parameters
from ...common.compiler.bindings import session as session
from ...common.compiler.error import VehicleInternalError
from ...common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
    VehicleDifferentiableLogic,
)
from ._translation import PythonTranslation

__all__ = ["load_ast", "PythonTranslation"]


def load_ast(
    specification: str | Path,
    *,
    declarations: Iterable[DeclarationName] = (),
    target: DifferentiableLogic = VehicleDifferentiableLogic(),
    parameters: Mapping[DeclarationName, Any] | None = None,
) -> vcl.Program:
    """
    Compile a specification to the AST of its loss functions for training.

    The values of the provided parameters, along with those of the parameters
    provided when creating the logic, are inlined into the loss functions. Any
    other parameters remain arguments of the loss functions.
    """
    # `--json` is needed for errors in the specification to be raised as a
    # `VehicleUserError`.
    args = loss_compile_options(specification, declarations, target, parameters)
    out = session.execute_command(["--json", "compile", "train", *args])
    if out is None:
        raise VehicleInternalError("no output")
    return vcl.Program.from_json(out)


def loss_compile_options(
    specification: str | Path,
    declarations: Iterable[DeclarationName],
    target: DifferentiableLogic,
    parameters: Mapping[DeclarationName, Any] | None,
) -> List[str]:
    """
    The options shared by `vehicle compile train` and `vehicle compile search`,
    which compile the given declarations of a specification using a logic,
    inlining the values of the given parameters and of those of the logic.
    """
    parameter_values = merge_parameters(target, parameters or {})
    return [
        "--logic",
        target._vehicle_option_name(),
        f"--specification={specification}",
        *[f"--declaration={declaration_name}" for declaration_name in declarations],
        *[
            f"--parameter={name}:{format_parameter_value(name, value)}"
            for name, value in parameter_values.items()
        ],
    ]


def format_parameter_value(name: DeclarationName, value: Any) -> str:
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
