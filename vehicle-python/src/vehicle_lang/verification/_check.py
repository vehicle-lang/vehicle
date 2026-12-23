"""
Checks the witnesses found by the solver, by evaluating the witness predicate
of their query set at them, using the backend given to verify with and the
networks themselves.

A witness that does not satisfy its witness predicate is rejected, as the
solver, the conversion of the networks to ONNX, or the precision of the
arithmetic used by the solver or the backend must have gone wrong.
"""

from dataclasses import dataclass
from fractions import Fraction
from typing import Any, Callable, Dict, Mapping, Sequence, Set, Tuple

from ..backend.abstract import Resources
from ..backend.onnx.reference import ONNXReferenceBackend
from ..common._cache import VerificationCache
from ..common.compiler._haskell import program as vcl
from ..common.compiler._haskell.data import (
    BooleanExpr,
    DenseTensor,
    NonTrivial,
    Query,
    TensorShape,
    boolean_expr_children,
)
from ..common.compiler._haskell.resource import NetworkType
from ..common.compiler._haskell.verification import (
    QuerySetPlan,
    UserVariableInfo,
    multi_property_leaves,
    query_set_query_plans,
)
from ..common.compiler.error import VehicleError
from ..common.compiler.typing import DeclarationName
from ..common.progress import QueryFailure

################################################################################
# Failures


def _values_text(values: Sequence[Tuple[str, DenseTensor]]) -> str:
    def tensor_text(tensor: DenseTensor) -> str:
        def go(shape: Sequence[int], values: Sequence[Fraction]) -> str:
            if not shape:
                return str(values[0])
            size = len(values) // shape[0] if shape[0] else 0
            rows = [
                go(shape[1:], values[i * size : (i + 1) * size])
                for i in range(shape[0])
            ]
            return "[" + ", ".join(rows) + "]"

        return go(tensor.shape, tensor.values)

    if not values:
        return "  (there are no variables)"
    return "\n".join(f"  {name} = {tensor_text(tensor)}" for name, tensor in values)


@dataclass
class WitnessRejected(QueryFailure):
    """
    The solver said that the query is satisfiable, but the values that it gave
    do not satisfy the property when it is evaluated with the ONNX networks.
    """

    # The values of the quantified variables, in the order in which they are bound.
    values: Tuple[Tuple[str, DenseTensor], ...]

    def __str__(self) -> str:
        return (
            "The solver said that the query is satisfiable, but the values that "
            "it found are not a witness when the property is evaluated with "
            "the ONNX networks given to the solver:\n\n"
            f"{_values_text(self.values)}\n\n"
            "This may be caused by a bug in the solver, or by the values lying "
            "so close to a boundary in the property that rounding errors in "
            "either the solver or the evaluation decide which side of it they "
            "lie on.\n\n" + self._reproducer()
        )


@dataclass
class WitnessNotCheckable(QueryFailure):
    """
    The solver said that the query is satisfiable, but whether the values that
    it gave satisfy the property could not be checked.
    """

    # The values of the quantified variables, in the order in which they are bound.
    values: Tuple[Tuple[str, DenseTensor], ...]
    # Why the property could not be evaluated.
    reason: str

    def __str__(self) -> str:
        return (
            "The solver said that the query is satisfiable, but the values that "
            "it found could not be checked by evaluating the property with the "
            f"ONNX networks given to the solver, as {self.reason}:\n\n"
            f"{_values_text(self.values)}\n\n" + self._reproducer()
        )


@dataclass(eq=False)
class _NetworkHasSeveralOutputs(VehicleError):
    """Raised when a network with several outputs is applied in a witness predicate."""

    name: str

    def __str__(self) -> str:
        return (
            f"the network '{self.name}' has several outputs, which is not yet "
            "supported when checking witnesses"
        )


################################################################################
# Checking


class WitnessChecker:
    """
    The witness predicates of a verification cache, compiled with the ONNX
    backend.
    """

    def __init__(
        self, cache: VerificationCache, networks: Mapping[DeclarationName, Any]
    ) -> None:
        """
        :param cache: the verification cache.
        :param networks: the ONNX networks that the cache was compiled with,
            loaded with the ONNX backend and keyed by their names.
        :raises VerificationCacheError: if the cache cannot be read.
        :raises VehicleUserError: if no network was given for one of the
            networks that the witness predicates use.
        """
        self._backend = ONNXReferenceBackend()
        translation = self._backend._translation()
        self._builtins = translation.builtins
        program = cache.read_witness_predicates()
        assert isinstance(program, vcl.Main)
        predicates, network_types = _read_plans(cache)
        program = vcl.Main(
            [_as_function(decl, predicates) for decl in program.declarations]
        )
        resources = Resources(
            networks={
                decl.name: _network_function(
                    self._backend, decl, networks, network_types
                )
                for decl in program.declarations
                if isinstance(decl, vcl.DefAbstract) and decl.name in networks
            }
        )
        self._predicates: Mapping[str, Callable[..., Any]] = (
            translation.compile_program(
                program,
                path=cache.witness_predicates_path,
                declaration_context={},
                samplers={},
                resources=resources,
            )
        )

    def check(
        self,
        predicate: str,
        tensors: Sequence[Tuple[str, UserVariableInfo, DenseTensor]],
        command: Tuple[str, ...],
    ) -> None:
        """
        Checks that the values of the variables of a query set, in the order
        in which they are bound, are a witness for it.

        :param predicate: the name of the query set's witness predicate.
        :param tensors: the variables, as given by `reconstruct_tensors`.
        :param command: the command that the solver was run with.
        :raises WitnessRejected: if they are not a witness.
        :raises WitnessNotCheckable: if the predicate cannot be evaluated.
        """
        values = tuple((name, tensor) for name, _, tensor in tensors)
        arguments = [
            self._builtins.DenseTensor("RatElementType", tensor.values, tensor.shape)
            for _, tensor in values
        ]
        try:
            holds = bool(self._predicates[predicate](*arguments))
        except _NetworkHasSeveralOutputs as e:
            raise WitnessNotCheckable(command, values, str(e)) from e
        except Exception as e:
            # E.g. the network does not accept inputs of the shapes in the
            # specification.
            reason = f"evaluating it failed with the error '{e}'"
            raise WitnessNotCheckable(command, values, reason) from e
        if not holds:
            raise WitnessRejected(command, values)


def _network_function(
    backend: ONNXReferenceBackend,
    decl: vcl.DefAbstract,
    networks: Mapping[DeclarationName, Any],
    network_types: Mapping[str, NetworkType[TensorShape]],
) -> Callable[..., Any]:
    """The function that applies the network in the witness predicates."""
    assert isinstance(decl.type, vcl.Pi), f"the network {decl.name} is not a function"
    if not isinstance(decl.type.output_type, vcl.TensorType):

        def several_outputs(*inputs: Any) -> Any:
            raise _NetworkHasSeveralOutputs(decl.name)

        return several_outputs
    return backend._network_function(networks[decl.name], network_types[decl.name])


def _as_function(decl: vcl.Declaration, predicates: Set[str]) -> vcl.Declaration:
    """
    Makes a witness predicate without arguments a function without arguments,
    as otherwise it would be evaluated when the program is compiled, before
    there is any witness to check.
    """
    if (
        isinstance(decl, vcl.DefFunction)
        and decl.name in predicates
        and not isinstance(decl.body, vcl.Lam)
    ):
        return vcl.DefFunction(
            name=decl.name,
            isProperty=decl.isProperty,
            type=decl.type,
            body=vcl.Lam(binders=[], body=decl.body),
        )
    return decl


def _read_plans(
    cache: VerificationCache,
) -> Tuple[Set[str], Dict[str, NetworkType[TensorShape]]]:
    """
    The names of the witness predicates of the query sets in the cache, and
    the type in the specification of each network that the queries use.
    """
    names: Set[str] = set()
    network_types: Dict[str, NetworkType[TensorShape]] = {}

    def go(expr: BooleanExpr[Any]) -> None:
        if isinstance(expr, Query):
            query_set: QuerySetPlan = expr.value.querySet
            names.add(query_set.witnessPredicate)
            for query in query_set_query_plans(query_set):
                for network, info, _ in query.metaNetwork:
                    network_types[network] = info.networkType
        else:
            for child in boolean_expr_children(expr):
                go(child)

    index = cache.read_index()
    for _, tree in index.properties:
        for address in multi_property_leaves(tree):
            plan = cache.read_plan(address)
            if isinstance(plan, NonTrivial):
                go(plan.value)
    return names, network_types
