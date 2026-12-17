"""
Decoding of the verification cache that `vehicle compile queries` writes: the
cache index (`.vcl-cache-index`), which lists the properties and the resources
used to compile them, and one verification plan (`<property>.vcl-plan`) for
each property, which describes how to verify it using the queries.

The files are JSON produced by the generic Aeson instances of the
corresponding types in the Haskell implementation, using `jsonOptions` so that
every constructor is tagged, which are decoded using
`vehicle_lang.compiler._ast._decode`. The classes below therefore mirror the Haskell
types: classes are named after the Haskell constructors, their fields are in
the same order as the constructor's fields, and the fields of records are
named after the record's fields. In addition:

* Maps with keys that are not strings are encoded as lists of pairs.
* `()`, and enumerations with a single constructor, are encoded as `[]`.

The relevant Haskell modules are `Vehicle.Verify.Specification`,
`Vehicle.Verify.Core`, `Vehicle.Resource`, `Vehicle.Compile.Resource` and
`Vehicle.Data.*`. The types that are not specific to verification plans, such
as `BooleanExpr`, tensors and network types, are in `vehicle_lang.compiler._ast.common`.
"""

import json
from abc import ABCMeta
from dataclasses import dataclass
from fractions import Fraction
from pathlib import Path
from typing import Dict, List, Literal, Tuple, Type, TypeVar

from typing_extensions import TypeAlias

from ...compiler._ast._decode import DecodeError, JsonValue, decode, haskell
from ...compiler._ast.common import (
    BooleanExpr,
    DisjunctAll,
    MaybeTrivial,
    NetworkType,
    NonTrivial,
    Query,
    RatTensor,
    TensorRepresentation,
    TensorShape,
    boolean_expr_children,
)
from ..error import VehicleError
from ._address import (
    PropertyAddress,
    QueryAddress,
    cache_index_path,
    property_plan_path,
)

_T = TypeVar("_T")

################################################################################
# Errors


@dataclass(eq=False)
class VerificationCacheError(VehicleError):
    """
    Raised when a file in the verification cache cannot be read or decoded.
    """

    file: Path
    reason: str

    def __str__(self) -> str:
        return (
            f"Unable to read the verification cache file '{self.file}': {self.reason}"
        )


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


@haskell
@dataclass(frozen=True)
class QuerySetPlan:
    """
    The queries arising from a single top-level quantifier. The query set is
    satisfied if any of the queries in any of its partitions are SAT, and the
    result should be negated if `negated` is true.
    """

    negated: bool
    querySetVariables: QuerySetVariables
    partitions: DisjunctAll[PartitionPlan]


PropertyPlan: TypeAlias = MaybeTrivial[BooleanExpr[QuerySetPlan]]


@haskell
@dataclass(frozen=True)
class PropertyVerificationPlan:
    propertyPlan: PropertyPlan


def query_plans(expr: BooleanExpr[QuerySetPlan]) -> List[QueryPlan]:
    """The plans for all the queries in a property, in order."""
    if isinstance(expr, Query):
        query_set: QuerySetPlan = expr.value
        return [
            query
            for partition in query_set.partitions.unDisjunctAll
            for query in partition.partitionQueries.unDisjunctAll
        ]
    return [q for child in boolean_expr_children(expr) for q in query_plans(child)]


def property_plan_size(plan: PropertyPlan) -> int:
    """The number of queries in a property plan."""
    if isinstance(plan, NonTrivial):
        return len(query_plans(plan.value))
    return 0


################################################################################
# Cache index


@haskell
@dataclass(frozen=True, init=False)
class MultiPropertyTree(metaclass=ABCMeta):
    """The Haskell type `MultiProperty PropertyAddress`."""

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class MultiPropertyTree")


@haskell
@dataclass(frozen=True)
class SingleProperty(MultiPropertyTree):
    address: PropertyAddress


@haskell
@dataclass(frozen=True)
class MultiProperty(MultiPropertyTree):
    """Multiple, implicitly conjoined, properties, e.g. generated by `foreach`."""

    properties: Tuple[MultiPropertyTree, ...]


def multi_property_addresses(tree: MultiPropertyTree) -> List[PropertyAddress]:
    """The addresses of the individual properties, depth-first."""
    if isinstance(tree, SingleProperty):
        return [tree.address]
    assert isinstance(tree, MultiProperty)
    return [a for child in tree.properties for a in multi_property_addresses(child)]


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
    properties: Tuple[Tuple[str, MultiPropertyTree], ...]


################################################################################
# Reading files


def _read_json_file(file: Path, cls: Type[_T]) -> _T:
    try:
        text = file.read_text(encoding="utf-8")
    except OSError as e:
        raise VerificationCacheError(file, e.strerror or str(e)) from e
    try:
        value: JsonValue = json.loads(text)
    except json.JSONDecodeError as e:
        raise VerificationCacheError(file, f"invalid JSON: {e}") from e
    try:
        return decode(cls, value)
    except DecodeError as e:
        raise VerificationCacheError(file, str(e)) from e


def is_verification_cache(folder: Path) -> bool:
    """Whether the folder contains a verification cache."""
    return cache_index_path(folder).is_file()


def read_cache_index(cache: Path) -> SpecificationCacheIndex:
    """
    Reads the index of the verification cache in the given folder.

    :raises VerificationCacheError: if it cannot be read or decoded.
    """
    return _read_json_file(cache_index_path(cache), SpecificationCacheIndex)


def read_property_plan(cache: Path, address: PropertyAddress) -> PropertyPlan:
    """
    Reads the verification plan for a property from the verification cache in
    the given folder.

    :raises VerificationCacheError: if it cannot be read or decoded.
    """
    return read_property_plan_file(property_plan_path(cache, address))


def read_property_plan_file(file: Path) -> PropertyPlan:
    """
    Reads a verification plan from a file.

    :raises VerificationCacheError: if it cannot be read or decoded.
    """
    return _read_json_file(file, PropertyVerificationPlan).propertyPlan
