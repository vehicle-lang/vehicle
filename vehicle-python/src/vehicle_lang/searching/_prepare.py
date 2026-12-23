from pathlib import Path
from typing import (
    Any,
    Iterable,
    List,
    Mapping,
    MutableMapping,
)

from ..backend.abstract import (
    PythonTranslation,
    format_parameter_value,
    loss_compile_options,
)
from ..backend.abstract._translation import py_identifier
from ..common._cache import read_search_index, read_search_program, read_search_tree
from ..common._interrupts import keep_interrupt_handler
from ..common.compiler._haskell.error import VehicleUserError
from ..common.compiler._haskell.program import (
    Binder,
    DefAbstract,
    DefFunction,
    Expression,
    Lam,
    Main,
    SearchRatTensor,
    SearchVariable,
)
from ..common.compiler._haskell.verification import (
    SearchCacheIndex,
    multi_property_leaves,
)
from ..common.compiler._utils import merge_parameters
from ..common.compiler.bindings import session
from ..common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
)
from ._execute import (
    CompiledSearch,
    CompiledSearchVariable,
)


def compile_search_into_cache(
    specification: str | Path,
    cache: Path,
    *,
    logic: DifferentiableLogic,
    declarations: Iterable[DeclarationName],
) -> None:
    """
    Compiles a specification for searching into a cache. The values of the
    parameters of the logic are inlined, whereas the values of the other
    parameters are only provided when the search is run.

    :raises VehicleUserError: if the specification cannot be compiled.
    """
    args = loss_compile_options(specification, declarations, logic, parameters={})
    with keep_interrupt_handler():
        session.execute_command(
            ["--json", "compile", "search", *args, "--cache", str(cache)]
        )


def read_compiled_search(
    cache: Path,
    *,
    logic: DifferentiableLogic,
    networks: Mapping[DeclarationName, Any] | None = None,
    datasets: Mapping[DeclarationName, Any] | None = None,
    parameters: Mapping[DeclarationName, Any] | None = None,
    translator: PythonTranslation,
) -> CompiledSearch[Any]:
    """
    Reads a specification compiled for searching from a cache, and compiles
    its functions to the backend's library.

    :raises VerificationCacheError: if the cache cannot be read.
    :raises ValueError: if the cache was compiled with a different logic.
    """
    if networks is None:
        networks = {}
    if datasets is None:
        datasets = {}
    if parameters is None:
        parameters = {}

    index = read_search_index(cache)
    _check_logic(cache, index, logic)
    # The values of the parameters of the logic were inlined, whereas the
    # values of the other parameters are added to the declaration context, so
    # that their values do not need to be numbers. They must not contradict
    # each other.
    merge_parameters(logic, parameters)
    program = read_search_program(cache)
    properties = [
        (name, multi_property_leaves(tree)) for name, tree in index.properties
    ]
    trees = {
        address: read_search_tree(cache, address).booleanExpression
        for _, addresses in properties
        for address in addresses
    }
    specification = index.resourcesIntegrityInfo.specificationSummary.filePath

    # The context that the generated code is run in, which is shared by the
    # loss functions and the bounds of the variables.
    declaration_context: dict[str, Any] = {}
    _add_resources_to_context(
        program,
        declaration_context=declaration_context,
        networks=networks,
        datasets=datasets,
        parameters=parameters,
    )

    variables_by_declaration, functions_program = _split_root_searches(program)

    functions = translator.compile_program(
        path=specification,
        program=functions_program,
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
        properties=properties,
        trees=trees,
        variables=variables,
    )


def _check_logic(
    cache: Path, index: SearchCacheIndex, logic: DifferentiableLogic
) -> None:
    """
    Checks that the cache was compiled with the logic, including the values of
    its parameters, as they were inlined into the compiled functions.

    :raises ValueError: if it was not.
    """
    name = logic._vehicle_option_name()
    if index.logic != name:
        raise ValueError(
            f"The cache '{cache}' was compiled for search with the logic "
            f"{index.logic}, not {name}. Pass that logic to `search`, or "
            "compile the specification into the cache again."
        )
    recorded = index.resourcesIntegrityInfo.parameterSummaries
    for parameter, value in logic._vehicle_parameters().items():
        formatted = format_parameter_value(parameter, value)
        if recorded.get(parameter) != formatted:
            raise ValueError(
                f"The cache '{cache}' was compiled for search with the value "
                f"{recorded.get(parameter)!r} for the parameter {parameter!r} "
                f"of the logic, not {formatted!r}. Compile the specification "
                "into the cache again."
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
