from collections import defaultdict
from pathlib import Path
from typing import (
    Any,
    Callable,
    Iterable,
    List,
    Mapping,
    MutableMapping,
    cast,
)

from ...compiler._haskell.program import (
    Binder,
    DefAbstract,
    DefFunction,
    Expression,
    Lam,
    Main,
    SearchMain,
    SearchRatTensor,
)
from ...compiler._utils import merge_parameters
from ..error import VehicleUserError
from ..translation import PythonTranslation, load_ast, py_identifier
from ..translation._samplers import ABCSampler
from ..typing import DeclarationName, DifferentiableLogic, LossMode, TranslationFactory
from ._tree import (
    BoundVarData,
    InitialPointFn,
    SearchData,
    SearchResults,
    search_properties,
)

Quantifiers = List[SearchRatTensor]
Binders = List[Binder]


def search(
    path: str | Path,
    *,
    logic: DifferentiableLogic,
    samplers: Mapping[str, ABCSampler[Any, Any]] | None,
    declarations: Iterable[DeclarationName],
    declaration_context: dict[str, Any] | None,
    networks: dict[DeclarationName, Any] | None,
    datasets: dict[DeclarationName, Any] | None,
    parameters: dict[DeclarationName, Any] | None,
    num_searches: int,
    translation_factory: TranslationFactory,
    default_sampler_factory: Callable[[], ABCSampler[Any, Any]],
    initial_point: InitialPointFn,
) -> dict[str, SearchResults]:
    """Compile and search a specification using backend-specific samplers."""

    search_data = load_search_loss(
        path,
        logic=logic,
        declarations=declarations,
        declaration_context=declaration_context,
        networks=networks,
        datasets=datasets,
        parameters=parameters,
        translation_factory=translation_factory,
    )

    search_samplers: Mapping[str, ABCSampler[Any, Any]]
    if samplers is None:
        search_samplers = defaultdict(default_sampler_factory)
    else:
        search_samplers = samplers

    return search_properties(
        search_data,
        samplers=search_samplers,
        initial_point=initial_point,
        num_searches=num_searches,
    )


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

    # Copied, as compiling the program adds its declarations to the context.
    declaration_context = dict(declaration_context or {})
    if networks is None:
        networks = {}
    if datasets is None:
        datasets = {}
    if parameters is None:
        parameters = {}

    # The values of the parameters of the logic are inlined, whereas the values
    # of the other parameters are added to the declaration context, so that
    # their values do not need to be numbers. They must not contradict each other.
    merge_parameters(logic, parameters)
    search_program = load_ast(
        path,
        mode=LossMode.Search,
        target=logic,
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
    compiled_declarations = translator.compile_program(
        path=path,
        program=restructured_program,
        samplers={},
        declaration_context=declaration_context,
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


def restructure_search_loss(
    program: Main,
    declaration_context: MutableMapping[str, Any],
    networks: dict[DeclarationName, Any],
    datasets: dict[DeclarationName, Any],
    parameters: dict[DeclarationName, Any],
) -> tuple[dict[str, Quantifiers], Main]:
    """
    Restructures loss ASTs for search to allow them to be evaluated at inputs.
    Adds implementations of networks, datasets and parameters to the declaration context.
    """
    # The values of each sort of resource, and how to provide a missing one.
    resources = {
        "Network": (networks, "provide it via `networks`"),
        "Dataset": (datasets, "provide it via `datasets`"),
        "Parameter": (
            parameters,
            "provide it via `parameters`, or when creating the logic if it is one of the logic's parameters",
        ),
    }
    quantifiers_dict = {}
    new_decls = []

    for decl in program.declarations:
        if isinstance(decl, DefAbstract):
            if decl.sort in resources:
                values, fix = resources[decl.sort]
                if decl.name not in values:
                    raise VehicleUserError(
                        provenance=None,
                        problem=f"No value was provided for the {decl.sort.lower()} '{decl.name}', which is required when searching",
                        fix=fix,
                    )
                declaration_context[py_identifier(decl.name)] = values[decl.name]

        elif isinstance(decl, DefFunction):
            quantifiers, binders, body = separate_quantifiers_binders(decl)
            quantifiers_dict[decl.name] = quantifiers
            reformed_body = reform_lambdas(binders, body)
            new_decl = DefFunction(
                name=decl.name,
                lhsBinderCount=len(binders),
                isProperty=True,
                type=decl.type,
                body=reformed_body,
            )
            new_decls.append(new_decl)

    return quantifiers_dict, Main(new_decls)


def separate_quantifiers_binders(
    decl: DefFunction,
) -> tuple[Quantifiers, Binders, Expression]:
    """
    Traverses a loss AST and separates its quantifiers, binders, and body (underneath all quantifiers).
    """
    all_nodes_traversed = []
    quantifiers = []
    binders = []

    def traverse_loss(node: Expression) -> None:
        all_nodes_traversed.append(node)
        if isinstance(node, SearchRatTensor):
            quantifiers.append(node)
            binders.append(node.search_lambda.binder)
            traverse_loss(node.search_lambda.body)
        else:
            return

    traverse_loss(decl.body)

    if len(all_nodes_traversed) == 0:
        raise TypeError("There should be at least one node in the loss AST.")

    return quantifiers, binders, all_nodes_traversed[-1]


def reform_lambdas(binders: Binders, body: Expression) -> Expression:
    """
    Reforms lambdas around the body of a loss AST.
    """
    # Reverse the order of binders as the lambdas are reformed from inside out
    binders_copy = binders.copy()
    binders_copy.reverse()
    new_body = body

    for binder in binders_copy:
        new_body = Lam(binder, body=new_body)

    return new_body
