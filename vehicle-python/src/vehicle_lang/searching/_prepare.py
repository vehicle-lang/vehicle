from pathlib import Path
from typing import (
    Any,
    Iterable,
    List,
    Mapping,
    MutableMapping,
    cast,
)

from ..backend.abstract import PythonTranslation, load_ast
from ..backend.abstract._translation import py_identifier
from ..common.compiler._haskell.error import VehicleUserError
from ..common.compiler._haskell.program import (
    Binder,
    DefAbstract,
    DefFunction,
    Expression,
    Lam,
    Main,
    SearchMain,
    SearchRatTensor,
    SearchVariable,
)
from ..common.compiler._utils import merge_parameters
from ..common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
    LossMode,
)
from ._execute import (
    CompiledSearch,
    CompiledSearchVariable,
)


def compile_search(
    specification: str | Path,
    *,
    logic: DifferentiableLogic,
    declarations: Iterable[DeclarationName],
    networks: Mapping[DeclarationName, Any] | None = None,
    datasets: Mapping[DeclarationName, Any] | None = None,
    parameters: Mapping[DeclarationName, Any] | None = None,
    translator: PythonTranslation,
) -> CompiledSearch[Any]:
    """Compiles a specification for searching."""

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
        specification,
        mode=LossMode.Search,
        target=logic,
        declarations=declarations,
        parameters={},
    )
    search_program = cast(SearchMain, search_program)

    # The context that the generated code is run in, which is shared by the
    # loss functions and the bounds of the variables.
    declaration_context: dict[str, Any] = {}
    _add_resources_to_context(
        search_program.program,
        declaration_context=declaration_context,
        networks=networks,
        datasets=datasets,
        parameters=parameters,
    )

    variables_by_declaration, program = _split_root_searches(search_program.program)

    functions = translator.compile_program(
        path=specification,
        program=program,
        samplers={},
        declaration_context=declaration_context,
    )

    variables = _compile_search_variables(
        specification,
        variables_by_declaration=variables_by_declaration,
        declaration_context=declaration_context,
        translator=translator,
    )

    return CompiledSearch(
        functions=functions,
        trees=search_program.trees,
        variables=variables,
    )


def _compile_search_variables(
    specification: str | Path,
    variables_by_declaration: dict[str, List[SearchVariable]],
    declaration_context: dict[str, Any],
    translator: PythonTranslation,
) -> dict[str, List[CompiledSearchVariable[Any]]]:
    """
    Compiles the dimensions and bounds of the variables of each search
    declaration to values of the backend's library.
    """

    def compile_expression(expression: Expression) -> Any:
        return translator.compile_expression(
            expression=expression,
            path=specification,
            declaration_context=declaration_context,
        )

    return {
        declaration_name: [
            CompiledSearchVariable(
                name=variable.binder.name,
                dims=compile_expression(variable.dims),
                lower_bound=compile_expression(variable.lower_bound),
                upper_bound=compile_expression(variable.upper_bound),
            )
            for variable in variables
        ]
        for declaration_name, variables in variables_by_declaration.items()
    }


def _add_resources_to_context(
    program: Main,
    declaration_context: MutableMapping[str, Any],
    networks: Mapping[DeclarationName, Any],
    datasets: Mapping[DeclarationName, Any],
    parameters: Mapping[DeclarationName, Any],
) -> None:
    """
    Adds the values of the networks, datasets and parameters declared in the
    program to the declaration context.

    :raises VehicleUserError: if no value was provided for one of them.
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
    for decl in program.declarations:
        if isinstance(decl, DefAbstract) and decl.sort in resources:
            values, fix = resources[decl.sort]
            if decl.name not in values:
                raise VehicleUserError(
                    provenance=None,
                    problem=f"No value was provided for the {decl.sort.lower()} '{decl.name}', which is required when searching",
                    fix=fix,
                )
            declaration_context[py_identifier(decl.name)] = values[decl.name]


def _split_root_searches(
    program: Main,
) -> tuple[dict[str, List[SearchVariable]], Main]:
    """
    Splits the search at the root of each function declaration into its
    variables and a function of them, so that the declaration can be evaluated
    at the values of its variables. Returns the variables of each declaration,
    keyed by its name, and the program of the functions.
    """
    variables_by_declaration = {}
    functions = []
    for decl in program.declarations:
        if isinstance(decl, DefFunction):
            variables, body = _split_root_search(decl)
            variables_by_declaration[decl.name] = variables
            function = DefFunction(
                name=decl.name,
                isProperty=True,
                type=decl.type,
                body=_lambda([v.binder for v in variables], body),
            )
            functions.append(function)
    return variables_by_declaration, Main(functions)


def _split_root_search(
    decl: DefFunction,
) -> tuple[List[SearchVariable], Expression]:
    """
    Separates the variables of the search at the root of a declaration, if
    there is one, from its body. Directly nested searches are merged by the
    compiler, so the body is never a search.
    """
    if isinstance(decl.body, SearchRatTensor):
        return list(decl.body.variables), decl.body.body
    return [], decl.body


def _lambda(binders: List[Binder], body: Expression) -> Expression:
    """A lambda with the binders around the body, if there are any."""
    if not binders:
        return body
    return Lam(binders=list(binders), body=body)
