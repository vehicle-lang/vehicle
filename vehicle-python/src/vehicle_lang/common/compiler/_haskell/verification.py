"""
The contents of the cache that `vehicle compile queries` and
`vehicle compile search` write: the index of each (the
verification index `.vcl-cache-index` and the search index `.vcl-search-index`),
which lists the properties and the resources used to compile them, and one
verification plan (`<property>/plan.vcl-plan`) for each property, which
describes how to verify it using the queries. The search tree of each property
is a `BooleanTree` from `program`.

The files are JSON produced by the generic Aeson instances of the
corresponding types in the Haskell implementation, using `jsonOptions` so that
every constructor is tagged. The classes below therefore mirror the Haskell
types: classes are named after the Haskell constructors, their fields are in
the same order as the constructor's fields, and the fields of records are
named after the record's fields. In addition:

* Maps with keys that are not strings are encoded as lists of pairs.
* `()`, and enumerations with a single constructor, are encoded as `[]`.

The relevant Haskell modules are `Vehicle.Verify.Specification`,
`Vehicle.Verify.Core`, `Vehicle.Resource`, `Vehicle.Compile.Resource` and
`Vehicle.Data.*`. The types that are not specific to verification plans, such
as `BooleanExpr`, tensors and network types, are in `data` and `resource`. The
program containing the witness predicates is a `Program` from `program`.
"""

from abc import ABCMeta
from dataclasses import dataclass
from fractions import Fraction
from typing import Dict, Generic, List, Literal, Tuple, TypeVar

from typing_extensions import TypeAlias

from .data import (
    BooleanExpr,
    DisjunctAll,
    MaybeTrivial,
    NonTrivial,
    Query,
    QuerySet,
    RatTensor,
    TensorShape,
    boolean_expr_children,
)
from .decode import haskell
from .resource import NetworkType, TensorRepresentation

################################################################################
# Addresses


def format_property(name: str, indices: Tuple[int, ...]) -> str:
    """
    A property, or an element of one, as it is shown to the user, e.g. `p` or
    `p[0,1]`, given its indices from the outermost to the innermost.
    """
    if not indices:
        return name
    return f"{name}[{','.join(map(str, indices))}]"


@haskell
@dataclass(frozen=True)
class PropertyAddress:
    """
    The address of a single boolean property in a specification.

    Properties declared over tensors (e.g. via `foreach`) give rise to many
    individual properties, which are distinguished by their indices.
    """

    propertyName: str
    propertyIndices: Tuple[int, ...]

    def __str__(self) -> str:
        """The address as a selector for `verify` and `search`, e.g. `p[0,1]`."""
        return format_property(self.propertyName, tuple(reversed(self.propertyIndices)))


@haskell
@dataclass(frozen=True)
class QueryAddress:
    """
    The address of a single query used to verify a property. Queries are
    numbered from 1 in the order in which they occur in the property.
    """

    queryID: int
    property: PropertyAddress

    def __str__(self) -> str:
        return f"{self.property} [{self.queryID}]"


################################################################################
# Variables
#
# Variables are identified by their de Bruijn level. The variables in a query
# set are named by `QuerySetVariables.vehicleVariableCtx`.

SliceVariable: TypeAlias = int


@haskell
@dataclass(frozen=True)
class NestedSliceVariable:
    """
    A tensor variable together with the variables for all of its slices, which
    are numbered consecutively from the starting variable in depth-first order.
    e.g. a tensor of shape [2, 3] with starting variable `v` covers the
    variables `v` (the tensor), `v + 1` (its first row), `v + 2`, `v + 3`,
    `v + 4` (the elements of the first row), `v + 5` (its second row) etc.
    """

    nestedTensorRep: TensorRepresentation[TensorShape]
    nestedStartingVariable: SliceVariable


################################################################################
# Linear expressions and bounds


@haskell
@dataclass(frozen=True)
class Sparse:
    """
    A linear expression, i.e. the Haskell type `LinearExpr`, whose only
    constructor is `Sparse`. It represents
    `sum(c * v for v, c in coefficients) + constantValue`, where every variable
    and the constant are tensors of the same shape.
    """

    coefficients: Tuple[Tuple[SliceVariable, Fraction], ...]
    constantValue: RatTensor


InequalityRelation: TypeAlias = Literal["Strict", "NonStrict"]


@haskell
@dataclass(frozen=True)
class LowerBound:
    lowerBoundRel: InequalityRelation
    lowerBoundValue: Sparse


@haskell
@dataclass(frozen=True)
class UpperBound:
    upperBoundRel: InequalityRelation
    upperBoundValue: Sparse


@haskell
@dataclass(frozen=True)
class SliceBounds:
    lowerBounds: Tuple[LowerBound, ...]
    upperBounds: Tuple[UpperBound, ...]


################################################################################
# Compilation steps
#
# The steps taken to eliminate the user variables during compilation. They are
# replayed to reconstruct the values of the user variables from the values of
# the network input and output variables returned by the solver.

ReconstructionDepth: TypeAlias = Literal["AllDimensions", "OneDimension"]


@haskell
@dataclass(frozen=True, init=False)
class CompilationStep(metaclass=ABCMeta):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class CompilationStep")


@haskell
@dataclass(frozen=True)
class SolveEquality(CompilationStep):
    """The variable (and all of its slices) is equal to the expression."""

    variable: NestedSliceVariable
    expression: Sparse


@haskell
@dataclass(frozen=True)
class SolveInequalities(CompilationStep):
    """The variable lies within the bounds."""

    variable: SliceVariable
    bounds: SliceBounds


@haskell
@dataclass(frozen=True)
class ReconstructTensorVariable(CompilationStep):
    """The variable is the stack of its slices, up to the given depth."""

    variable: NestedSliceVariable
    depth: ReconstructionDepth


################################################################################
# Networks


@haskell
@dataclass(frozen=True)
class NetworkContextInfo:
    networkFilepath: str
    networkType: NetworkType[TensorShape]


# The networks used in a query, each with the number of times it is applied.
MetaNetwork: TypeAlias = Tuple[Tuple[str, NetworkContextInfo, int], ...]


################################################################################
# Verification plans


@haskell
@dataclass(frozen=True)
class QueryPlan:
    """The information that is specific to a single query."""

    queryAddress: QueryAddress
    metaNetwork: MetaNetwork
    # Maps the names of the variables in the query to the network input and
    # output element variables they represent.
    queryVariableMapping: Dict[str, SliceVariable]
    # Applied before the partition's steps during reconstruction.
    querySteps: Tuple[CompilationStep, ...]


@haskell
@dataclass(frozen=True)
class PartitionPlan:
    """The queries generated from a single partition, any of which may be SAT."""

    # Applied after the query-specific steps during reconstruction.
    partitionSteps: Tuple[CompilationStep, ...]
    partitionQueries: DisjunctAll[QueryPlan]


@haskell
@dataclass(frozen=True)
class UserVariableInfo:
    # The representation of the variable, which records whether it was
    # originally a record.
    userVariableRep: TensorRepresentation[TensorShape]
    # The name of the variable's type as it would be written in the
    # specification, e.g. `Image` for a variable declared as `x : Image`.
    userVariableType: str


@haskell
@dataclass(frozen=True)
class QuerySetVariables:
    # The names of the variables, innermost first.
    vehicleVariableCtx: Tuple[str, ...]
    userVariables: Tuple[Tuple[SliceVariable, UserVariableInfo], ...]

    def variable_name(self, variable: SliceVariable) -> str:
        """The name of the variable at the given level."""
        return self.vehicleVariableCtx[-1 - variable]

    def ordered_user_variables(self) -> List[Tuple[SliceVariable, UserVariableInfo]]:
        """The user variables, in the order in which they are bound."""
        return sorted(self.userVariables, key=lambda pair: pair[0])


@haskell
@dataclass(frozen=True)
class QuerySetPlan:
    """
    The queries arising from a single top-level quantifier. The query set is
    satisfied if any of the queries in any of its partitions are SAT.
    """

    querySetVariables: QuerySetVariables
    partitions: DisjunctAll[PartitionPlan]
    # The name of the query set's witness predicate in the specification's
    # witness predicates: a function that takes the values of the user
    # variables, in the order in which they are bound, and returns true if they
    # are a witness for the query set, i.e. a witness for an `exists` or a
    # counterexample for a `forall`.
    witnessPredicate: str


PropertyPlan: TypeAlias = MaybeTrivial[BooleanExpr[QuerySet[QuerySetPlan]]]


@haskell
@dataclass(frozen=True)
class PropertyVerificationPlan:
    propertyPlan: PropertyPlan


def query_set_query_plans(query_set: QuerySetPlan) -> List[QueryPlan]:
    """The plans for all the queries in a query set, in order."""
    return [
        query
        for partition in query_set.partitions.unDisjunctAll
        for query in partition.partitionQueries.unDisjunctAll
    ]


def query_plans(expr: BooleanExpr[QuerySet[QuerySetPlan]]) -> List[QueryPlan]:
    """The plans for all the queries in a property, in order."""
    if isinstance(expr, Query):
        return query_set_query_plans(expr.value.querySet)
    return [q for child in boolean_expr_children(expr) for q in query_plans(child)]


def property_plan_size(plan: PropertyPlan) -> int:
    """The number of queries in a property plan."""
    if isinstance(plan, NonTrivial):
        return len(query_plans(plan.value))
    return 0


################################################################################
# Cache index


_P = TypeVar("_P")


@haskell
@dataclass(frozen=True, init=False)
class MultiPropertyTree(Generic[_P], metaclass=ABCMeta):
    """
    The Haskell type `MultiProperty`: the individual properties that a property
    declaration gives rise to, e.g. via `foreach`, with a value for each.
    """

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class MultiPropertyTree")


@haskell
@dataclass(frozen=True)
class SingleProperty(MultiPropertyTree[_P]):
    property: _P


@haskell
@dataclass(frozen=True)
class MultiProperty(MultiPropertyTree[_P]):
    """Multiple, implicitly conjoined, properties, e.g. generated by `foreach`."""

    properties: Tuple[MultiPropertyTree[_P], ...]


def multi_property_leaves(tree: MultiPropertyTree[_P]) -> List[_P]:
    """The values of the individual properties, depth-first."""
    if isinstance(tree, SingleProperty):
        return [tree.property]
    assert isinstance(tree, MultiProperty)
    return [p for child in tree.properties for p in multi_property_leaves(child)]


@haskell
@dataclass(frozen=True)
class ResourceIntegrityInfo:
    name: str
    filePath: str
    # The SHA-256 hash of the file's contents as a lowercase hexadecimal string.
    fileHash: str


@haskell
@dataclass(frozen=True)
class ResourcesIntegrityInfo:
    specificationSummary: ResourceIntegrityInfo
    networkSummaries: Tuple[ResourceIntegrityInfo, ...]
    datasetSummaries: Tuple[ResourceIntegrityInfo, ...]
    parameterSummaries: Dict[str, str]


@haskell
@dataclass(frozen=True)
class SpecificationCacheIndex:
    resourcesIntegrityInfo: ResourcesIntegrityInfo
    properties: Tuple[Tuple[str, MultiPropertyTree[PropertyAddress]], ...]


@haskell
@dataclass(frozen=True)
class SearchCacheIndex:
    """
    The index of the output of compiling a specification for search, which is
    stored in the same cache as that for verification.
    """

    # The specification and the parameters used to compile it. Search is not
    # given the networks or datasets until it is run.
    resourcesIntegrityInfo: ResourcesIntegrityInfo
    # The differentiable logic whose losses are searched, as passed to `--logic`.
    logic: str
    properties: Tuple[Tuple[str, MultiPropertyTree[PropertyAddress]], ...]
