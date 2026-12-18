"""Loading the properties of specifications as loss functions for training."""

from __future__ import annotations

from collections import defaultdict
from pathlib import Path
from typing import Any, Iterable, Mapping

from ..backend import Backend
from ..backend.abstract import load_ast
from ..backend.abstract._samplers import ABCSampler
from ..common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
    DL2DifferentiableLogic,
    LossMode,
)

__all__ = ["load_specification"]


def load_specification(
    specification: str | Path,
    *,
    backend: Backend,
    logic: DifferentiableLogic = DL2DifferentiableLogic(),
    samplers: Mapping[str, ABCSampler[Any, Any]] | None = None,
    declarations: Iterable[DeclarationName] = (),
    declaration_context: dict[str, Any] | None = None,
    parameters: Mapping[DeclarationName, Any] = {},
) -> dict[str, Any]:
    """
    Load the loss functions of a specification.

    :param backend: The tensor library that the loss functions are compiled to,
        e.g. `vehicle_lang.backend.pytorch.PyTorchBackend()`.
    :param samplers: The samplers to use for the quantified variables, which must
        be for the same library as `backend`.
    :param parameters: The values of parameters in the specification. Each
        value is inlined into the loss functions when they are compiled, and so
        is fixed for as long as they are used; it must be a boolean or a number.
        The values of the parameters of the logic can also be provided when
        creating it, e.g. `QLLAdditiveDifferentiableLogic(qllTemperature=1)`.
        Parameters whose values are not provided are instead added as arguments
        to the generated loss function instead, which allows their values to be
        changed between calls during training.
    """

    # Copied, as compiling the program adds its declarations to the context.
    declaration_context = dict(declaration_context or {})

    if samplers is None:
        default_sampler = backend.default_training_sampler()
        sampler_losses: Mapping[str, Any] = defaultdict(
            lambda: default_sampler.get_loss
        )
    else:
        sampler_losses = {k: s.get_loss for k, s in samplers.items()}

    program = load_ast(
        specification,
        mode=LossMode.Training,
        target=logic,
        declarations=declarations,
        parameters=parameters,
    )

    compiled_declarations: dict[str, Any] = backend.translation().compile_program(
        path=specification,
        program=program,
        samplers=sampler_losses,
        declaration_context=declaration_context,
    )

    # The logic and its parameters are also compiled, as the loss functions use
    # them, but are not part of what was asked for.
    internal = {logic._vehicle_option_name(), *logic._vehicle_parameters()}
    return {
        name: value
        for name, value in compiled_declarations.items()
        if name not in internal
    }
