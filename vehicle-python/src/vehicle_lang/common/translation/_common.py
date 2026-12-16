"""Shared helpers for backend-specific loss modules."""

from __future__ import annotations

from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path
from typing import (
    Any,
    Callable,
    Iterable,
    List,
    Mapping,
    Protocol,
    Sequence,
    cast,
)

from ...compiler._ast._nodes import BooleanTree, Program, SearchMain
from ..search._compile import Quantifiers, restructure_search_loss
from ..typing import DeclarationName, DifferentiableLogic, LossMode
from . import PythonTranslation, _merge_parameters, load_ast


class _SamplerProtocol(Protocol):
    def get_loss(self, *args: Any, **kwargs: Any) -> Any: ...


@dataclass
class SearchData:
    declarations: dict[str, Any]
    boolean_trees: Sequence[BooleanTree]
    search_bounds: dict[str, Any]


@dataclass
class BoundVarData:
    name: str
    dims: Any
    lower_bound: Any
    upper_bound: Any


TranslationFactory = Callable[[], Any]
SamplerFactory = Callable[[], _SamplerProtocol]


def load_loss_ast(
    path: str | Path,
    mode: LossMode,
    logic: DifferentiableLogic,
    declarations: Iterable[DeclarationName],
    parameters: Mapping[DeclarationName, Any],
) -> Program:
    """
    Load a loss AST for training or search, inlining the values of the provided
    parameters and of the parameters provided when creating the logic.
    """

    return load_ast(
        path,
        mode=mode,
        target=logic,
        declarations=declarations,
        parameters=parameters,
    )


def translate_loss(
    path: str | Path,
    program: Program,
    samplers: Mapping[str, Any],
    declaration_context: dict[str, Any],
    translator: PythonTranslation,
) -> dict[str, Any]:
    """Translate a loss function using a provided backend factory."""

    return translator.compile_program(
        program=program,
        path=path,
        declaration_context=declaration_context,
        samplers=samplers,
    )


def translate_search_bounds(
    path: str | Path,
    quantifiers: dict[str, Quantifiers],
    declaration_context: dict[str, Any],
    translator: PythonTranslation,
) -> dict[str, List[BoundVarData]]:
    """Translate quantifier bounds for search using a backend factory."""

    properties_bound_vars = {}
    for property_name, qs in quantifiers.items():
        bound_vars = []
        for q in qs:
            dims = translator.compile_expression(
                expression=q.dims,
                path=path,
                declaration_context=declaration_context,
            )
            lower_bound = translator.compile_expression(
                expression=q.lower_bound,
                path=path,
                declaration_context=declaration_context,
            )
            upper_bound = translator.compile_expression(
                expression=q.upper_bound,
                path=path,
                declaration_context=declaration_context,
            )
            bound_var = BoundVarData(
                name=q.name, dims=dims, lower_bound=lower_bound, upper_bound=upper_bound
            )
            bound_vars.append(bound_var)
        properties_bound_vars[property_name] = bound_vars

    return properties_bound_vars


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

    if declaration_context is None:
        declaration_context = {}

    if samplers is None:
        default_sampler = default_sampler_factory()
        samplers = defaultdict(lambda: default_sampler.get_loss)
    else:
        samplers = {k: s.get_loss for k, s in samplers.items()}

    program = load_loss_ast(
        path,
        mode=LossMode.Training,
        logic=logic,
        declarations=declarations,
        parameters=parameters,
    )

    translator = translation_factory()
    compiled_declarations = translate_loss(
        path,
        program=program,
        samplers=samplers,
        declaration_context=declaration_context,
        translator=translator,
    )

    return compiled_declarations


def load_search_loss(
    path: str | Path,
    *,
    logic: DifferentiableLogic,
    declarations: Iterable[DeclarationName],
    declaration_context: dict[str, Any] | None,
    networks: dict[DeclarationName, Any] | None = None,
    datasets: dict[DeclarationName, Any] | None = None,
    parameters: dict[DeclarationName, Any] | None = None,
    translation_factory: TranslationFactory,
) -> SearchData:
    """Load a specification for search."""

    if declaration_context is None:
        declaration_context = {}
    if networks is None:
        networks = {}
    if datasets is None:
        datasets = {}
    if parameters is None:
        parameters = {}

    # The values of the parameters of the logic are inlined, whereas the values
    # of the other parameters are added to the declaration context, so that
    # their values do not need to be numbers. They must not contradict each other.
    _merge_parameters(logic, parameters)
    search_program = load_loss_ast(
        path,
        mode=LossMode.Search,
        logic=logic,
        declarations=declarations,
        parameters={},
    )
    search_program = cast(SearchMain, search_program)

    quantifiers, restructured_program = restructure_search_loss(
        search_program.program,
        declaration_context=declaration_context,
        networks=networks,
        datasets=datasets,
        parameters=parameters,
    )

    translator = translation_factory()
    compiled_declarations = translate_loss(
        path,
        program=restructured_program,
        samplers={},
        declaration_context=declaration_context,
        translator=translator,
    )

    search_bounds = translate_search_bounds(
        path,
        quantifiers=quantifiers,
        declaration_context=declaration_context,
        translator=translator,
    )

    return SearchData(
        declarations=compiled_declarations,
        boolean_trees=search_program.trees,
        search_bounds=search_bounds,
    )
