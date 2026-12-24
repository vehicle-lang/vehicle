from collections import defaultdict
from pathlib import Path
from typing import (
    Any,
    List,
    Mapping,
    Optional,
    Sequence,
)

from ..backend import OptimisationBackend
from ..backend.abstract import (
    PythonTranslation,
    Resources,
    format_parameter_value,
    loss_compile_options,
)
from ..backend.abstract._builtins import Tensor
from ..backend.abstract._samplers import ABCSampler
from ..common._cache import Cache, SearchCache
from ..common._cancellation import Cancellation
from ..common._selection import SelectorPattern
from ..common.compiler._haskell.program import (
    Binder,
    Declaration,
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
from ..common.compiler.bindings import session
from ..common.compiler.typing import (
    DeclarationName,
    DifferentiableLogic,
)
from ._execute import (
    CompiledSearch,
    CompiledSearchVariable,
    SearchExecution,
)


def compile_search_into_cache(
    specification: str | Path,
    cache: Cache,
    *,
    logic: DifferentiableLogic,
    cancellation: Cancellation,
) -> None:
    """
    Compiles a specification for searching into a cache. The values of the
    parameters of the logic are inlined, whereas the values of the other
    parameters are only provided when the search is run.

    :raises VehicleUserError: if the specification cannot be compiled.
    :raises Cancelled: if compiling is cancelled.
    """
    args = loss_compile_options(specification, logic, parameters={})
    with cache.compiling(cancellation):
        session.execute_command(
            ["--json", "compile", "search", *args, "--cache", str(cache.folder)],
            cancellation,
        )


def prepare_search(
    cache: SearchCache,
    backend: OptimisationBackend[Tensor],
    samplers: Mapping[str, ABCSampler[Any, Tensor]] | None,
    networks: Mapping[DeclarationName, Any] | None,
    datasets: Mapping[DeclarationName, Any] | None,
    parameters: Mapping[DeclarationName, Any] | None,
    num_restarts: int,
    selectors: Optional[Sequence[SelectorPattern]],
) -> SearchExecution:
    """
    Reads the specification compiled for searching from the cache, and
    prepares to search it, raising any errors. The parameters are as for
    `vehicle_lang.searching.search`, except that the selectors have been parsed.

    :raises VerificationCacheError: if the cache cannot be read.
    :raises ValueError: if a value is given for a parameter whose value was
        inlined when the specification was compiled, and is different.
    :raises InvalidSelectorError: if a selector selects a property or query that
        does not exist.
    """
    compiled_search = read_compiled_search(
        cache,
        networks=networks,
        datasets=datasets,
        parameters=parameters,
        translator=backend._translation(),
    )

    search_samplers: Mapping[str, ABCSampler[Any, Tensor]]
    if samplers is None:
        search_samplers = defaultdict(backend._default_search_sampler)
    else:
        search_samplers = samplers

    return SearchExecution(
        compiled_search, cache, search_samplers, num_restarts, selectors
    )


def read_compiled_search(
    cache: SearchCache,
    *,
    networks: Mapping[DeclarationName, Any] | None = None,
    datasets: Mapping[DeclarationName, Any] | None = None,
    parameters: Mapping[DeclarationName, Any] | None = None,
    translator: PythonTranslation,
) -> CompiledSearch[Any]:
    """
    Reads a specification compiled for searching from a cache, and compiles
    its functions to the backend's library.

    :raises VerificationCacheError: if the cache cannot be read.
    :raises ValueError: if a value is given for a parameter whose value was
        inlined when the specification was compiled, and is different.
    """
    if networks is None:
        networks = {}
    if datasets is None:
        datasets = {}
    if parameters is None:
        parameters = {}

    index = cache.read_index()
    _check_inlined_parameters(cache, index, parameters)
    program = cache.read_program()
    properties = [
        (name, multi_property_leaves(tree)) for name, tree in index.properties
    ]
    trees = {
        address: cache.read_tree(address).booleanExpression
        for _, addresses in properties
        for address in addresses
    }
    specification = index.resourcesIntegrityInfo.specificationSummary.filePath

    # The context that the generated code is run in, which is shared by the
    # loss functions and the bounds of the variables, which may refer to the
    # resources defined by the program.
    declaration_context: dict[str, Any] = {}

    variables_by_declaration, functions_program = _split_root_searches(program)

    functions = translator.compile_program(
        path=specification,
        program=functions_program,
        samplers={},
        declaration_context=declaration_context,
        resources=Resources(networks, datasets, parameters),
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


def _check_inlined_parameters(
    cache: SearchCache,
    index: SearchCacheIndex,
    parameters: Mapping[DeclarationName, Any],
) -> None:
    """
    Checks that the values given for the parameters do not contradict those
    that were inlined when the specification was compiled, i.e. those of the
    parameters of the logic. The values of the other parameters are added to
    the declaration context, so that they do not need to be numbers.

    :raises ValueError: if they do.
    """
    inlined = index.resourcesIntegrityInfo.parameterSummaries
    for name, value in parameters.items():
        if name not in inlined:
            continue
        formatted = format_parameter_value(name, value)
        if formatted != inlined[name]:
            raise ValueError(
                f"The value {formatted!r} was given for the parameter {name!r}, "
                f"but the cache '{cache.folder}' was compiled for search with "
                f"the value {inlined[name]!r}, which was inlined. Compile the "
                "specification into the cache again with the new value."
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


def _split_root_searches(
    program: Main,
) -> tuple[dict[str, List[SearchVariable]], Main]:
    """
    Splits the search at the root of each function declaration into its
    variables and a function of them, so that the declaration can be evaluated
    at the values of its variables. Returns the variables of each declaration,
    keyed by its name, and the program of the functions and the declarations
    of the resources that they use.
    """
    variables_by_declaration = {}
    declarations: List[Declaration] = []
    for decl in program.declarations:
        if isinstance(decl, DefAbstract):
            declarations.append(decl)
        elif isinstance(decl, DefFunction):
            variables, body = _split_root_search(decl)
            variables_by_declaration[decl.name] = variables
            function = DefFunction(
                name=decl.name,
                isProperty=True,
                type=decl.type,
                body=_lambda([v.binder for v in variables], body),
            )
            declarations.append(function)
    return variables_by_declaration, Main(declarations)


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
