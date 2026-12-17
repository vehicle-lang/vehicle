"""Shared helpers for training with backend-specific loss modules."""

from __future__ import annotations

from collections import defaultdict
from pathlib import Path
from typing import Any, Iterable, Mapping

from ..translation import load_ast
from ..typing import (
    DeclarationName,
    DifferentiableLogic,
    LossMode,
    SamplerFactory,
    TranslationFactory,
)


def load_training_loss(
    path: str | Path,
    *,
    logic: DifferentiableLogic,
    samplers: Mapping[str, Any] | None,
    declarations: Iterable[DeclarationName],
    declaration_context: dict[str, Any] | None,
    parameters: Mapping[DeclarationName, Any],
    translation_factory: TranslationFactory,
    default_sampler_factory: SamplerFactory,
) -> dict[str, Any]:
    """Load a specification for training."""

    # Copied, as compiling the program adds its declarations to the context.
    declaration_context = dict(declaration_context or {})

    if samplers is None:
        default_sampler = default_sampler_factory()
        samplers = defaultdict(lambda: default_sampler.get_loss)
    else:
        samplers = {k: s.get_loss for k, s in samplers.items()}

    program = load_ast(
        path,
        mode=LossMode.Training,
        target=logic,
        declarations=declarations,
        parameters=parameters,
    )

    translator = translation_factory()
    compiled_declarations: dict[str, Any] = translator.compile_program(
        path=path,
        program=program,
        samplers=samplers,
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
