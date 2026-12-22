"""
The programs output when compiling to loss functions, i.e. the types exported by the
Haskell module `Vehicle.Backend.Loss.JSON`.
"""

import json
from abc import ABCMeta
from dataclasses import dataclass, field
from fractions import Fraction
from typing import Generic, Literal, Sequence, Tuple

from typing_extensions import Self, TypeAlias
from typing_extensions import TypeVar as TypingTypeVar

from .data import BooleanExpr, DisjunctAll, MaybeTrivial, QuerySet, TensorShape
from .decode import JsonValue, decode, haskell
from .provenance import Provenance
from .resource import TensorRepresentation
from .verification import MultiPropertyTree, PropertyAddress, QueryAddress

Name: TypeAlias = str
ComparisonOp: TypeAlias = Literal["Eq", "Ne", "Le", "Lt", "Ge", "Gt"]
TensorElementType: TypeAlias = Literal[
    "BoolElementType", "RatElementType", "IndexElementType"
]


@dataclass(frozen=True, init=False)
class AST(metaclass=ABCMeta):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class AST")

    @classmethod
    def from_dict(cls, value: JsonValue) -> Self:
        return decode(cls, value)

    @classmethod
    def from_json(cls, value: str) -> Self:
        return cls.from_dict(json.loads(value))


################################################################################
# Extended rationals
################################################################################


@haskell
@dataclass(frozen=True, init=False)
class ExtendedFraction(AST):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class ExtendedFraction")


@haskell
@dataclass(frozen=True)
class Finite(ExtendedFraction):
    value: Fraction


@haskell
@dataclass(frozen=True)
class PosInfinity(ExtendedFraction):
    pass


@haskell
@dataclass(frozen=True)
class NegInfinity(ExtendedFraction):
    pass


################################################################################
# Values
################################################################################


DType = TypingTypeVar("DType", bool, float, int, ExtendedFraction)


################################################################################
# Tensors
################################################################################


@haskell
@dataclass(frozen=True)
class Tensor(AST, Generic[DType]):
    shape: Sequence[int]

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class Tensor")


@haskell
@dataclass(frozen=True)
class DenseTensor(Tensor[DType], Generic[DType]):
    shape: Sequence[int]
    values: Sequence[DType]


@haskell
@dataclass(frozen=True)
class ConstantTensor(Tensor[DType], Generic[DType]):
    shape: Sequence[int]
    value: DType


################################################################################
# Builtin Types
################################################################################


@haskell
@dataclass(frozen=True, init=False)
class BuiltinType(AST):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class BuiltinType")


@haskell
@dataclass(frozen=True)
class Pi(BuiltinType):
    """Uncurried function type: Pi input_types output_type, where the output
    type is never itself a Pi type."""

    input_types: Sequence[BuiltinType]
    output_type: BuiltinType


@haskell
@dataclass(frozen=True)
class RatType(BuiltinType):
    """Rational number type: RatType"""


@haskell
@dataclass(frozen=True)
class BoolType(BuiltinType):
    """Boolean type: BoolType"""


@haskell
@dataclass(frozen=True)
class VectorType(BuiltinType):
    """Vector type: VectorType base_type"""

    base_type: BuiltinType


@haskell
@dataclass(frozen=True)
class TensorType(BuiltinType):
    """Tensor type: TensorType base_type"""

    base_type: BuiltinType


@haskell
@dataclass(frozen=True)
class DimensionType(BuiltinType):
    """Dimension type: DimensionType"""


@haskell
@dataclass(frozen=True)
class ListType(BuiltinType):
    """List type: ListType base_type"""

    base_type: BuiltinType


@haskell
@dataclass(frozen=True)
class DimensionIndexType(BuiltinType):
    """DimensionIndex type: DimensionIndexType"""


@haskell
@dataclass(frozen=True)
class TypeVar(BuiltinType):
    """Type variable: TypeVar name arguments"""

    name: str
    spine: Sequence[BuiltinType]


################################################################################
# Expressions
################################################################################


@haskell
@dataclass(frozen=True)
class Binder(AST):
    provenance: Provenance = field(repr=False)
    name: Name
    type: BuiltinType


@haskell
@dataclass(frozen=True, init=False)
class Expression(AST):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class Expression")


@haskell
@dataclass(frozen=True)
class Lam(Expression):
    """Uncurried lambda: there is at least one binder, and the body is never
    itself a lambda."""

    binders: Sequence[Binder]
    body: Expression


@haskell
@dataclass(frozen=True)
class Var(Expression):
    name: str
    arguments: Sequence[Expression]


@haskell
@dataclass(frozen=True)
class Let(Expression):
    bound: Expression
    binder: Binder
    body: Expression


@haskell
@dataclass(frozen=True)
class Record(Expression):
    fields: Sequence[tuple[Name, Expression]]


@haskell
@dataclass(frozen=True)
class RecordAcc(Expression):
    record: Expression
    field: Name
    arguments: Sequence[Expression]


@haskell
@dataclass(frozen=True)
class BoolTensor(Expression):
    contents: Tensor[bool]


@haskell
@dataclass(frozen=True)
class BoolNot(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class BoolAnd(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class BoolOr(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class BoolImplies(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class BoolCompareIndex(Expression):
    op: ComparisonOp
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class BoolCompareNat(Expression):
    op: ComparisonOp
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class BoolCompareRatTensor(Expression):
    op: ComparisonOp
    p_dims: Expression
    r_dims: Expression
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class BoolReduceAnd(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class BoolReduceOr(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class BoolIf(Expression):
    c: Expression
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class RatTensor(Expression):
    contents: Tensor[ExtendedFraction]


@haskell
@dataclass(frozen=True)
class NegRatTensor(Expression):
    """Unary negation: NegRatTensor expr"""

    x: Expression


@haskell
@dataclass(frozen=True)
class AddRatTensor(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class SubRatTensor(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class MulRatTensor(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class DivRatTensor(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class MinRatTensor(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class MaxRatTensor(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class PowRatTensor(Expression):
    x: Expression
    y: Expression


@haskell
@dataclass(frozen=True)
class LogRatTensor(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class ExpRatTensor(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class ReduceAddRatTensor(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class ReduceMulRatTensor(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class ReduceMinRatTensor(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class ReduceMaxRatTensor(Expression):
    x: Expression


@haskell
@dataclass(frozen=True)
class SearchVariable(AST):
    """
    A variable of a search. Its dimensions and bounds are in the scope of the
    variables of the search before it, so its bounds may depend on them.
    """

    binder: Binder
    dims: Expression
    lower_bound: Expression
    upper_bound: Expression


@haskell
@dataclass(frozen=True)
class SearchRatTensor(Expression):
    """
    A search for the minimum of the body over the variables. Directly nested
    searches are merged, so the body of a search is never a search.
    """

    variables: Sequence[SearchVariable]
    body: Expression


@haskell
@dataclass(frozen=True)
class WhereTensor(Expression):
    input_tensor: Expression
    condition: Expression
    false_value: Expression


@haskell
@dataclass(frozen=True)
class Transpose(Expression):
    """Transpose: reverses all axes of a tensor (numpy-style)."""

    xs: Expression


@haskell
@dataclass(frozen=True)
class Dimension(Expression):
    value: int


@haskell
@dataclass(frozen=True)
class DimensionIndex(Expression):
    """An index, i.e. a tensor of indices of rank zero."""

    i: int


@haskell
@dataclass(frozen=True)
class IndexTensor(Expression):
    """A tensor of indices of non-zero rank."""

    contents: Tensor[int]


@haskell
@dataclass(frozen=True)
class ConstTensor(Expression):
    element_type: TensorElementType
    c: Expression
    ds: Expression


@haskell
@dataclass(frozen=True)
class StackTensor(Expression):
    element_type: TensorElementType
    xs: Sequence[Expression]


@haskell
@dataclass(frozen=True)
class AtTensor(Expression):
    """At tensor: AtTensor tensor index"""

    xs: Expression
    i: Expression


@haskell
@dataclass(frozen=True)
class ForeachTensor(Expression):
    """Foreach tensor: ForeachTensor size function"""

    size: Expression
    function: Expression


@haskell
@dataclass(frozen=True)
class MapTensor(Expression):
    """Applies the function to every (scalar) element of a tensor of any rank."""

    function: Expression
    xs: Expression


@haskell
@dataclass(frozen=True)
class VectorLiteral(Expression):
    elements: Sequence[Expression]


@haskell
@dataclass(frozen=True)
class AtVector(Expression):
    """At vector: AtVector vector index"""

    xs: Expression
    i: Expression


@haskell
@dataclass(frozen=True)
class ForeachVector(Expression):
    """Foreach vector: ForeachVector size function"""

    size: Expression
    function: Expression


@haskell
@dataclass(frozen=True)
class ListNil(Expression):
    pass


@haskell
@dataclass(frozen=True)
class ListCons(Expression):
    x: Expression
    xs: Expression


@haskell
@dataclass(frozen=True)
class FoldList(Expression):
    """Right fold: FoldList function initial list"""

    function: Expression
    initial: Expression
    xs: Expression


@haskell
@dataclass(frozen=True)
class MapList(Expression):
    function: Expression
    xs: Expression


@haskell
@dataclass(frozen=True)
class ReverseList(Expression):
    xs: Expression


@haskell
@dataclass(frozen=True)
class AppendList(Expression):
    xs: Expression
    ys: Expression


################################################################################
# Declarations
################################################################################


@haskell
@dataclass(frozen=True, init=False)
class Declaration(AST, metaclass=ABCMeta):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class Declaration")


@haskell
@dataclass(frozen=True)
class DefFunction(Declaration):
    name: Name
    isProperty: bool
    type: BuiltinType
    body: Expression


@haskell
@dataclass(frozen=True)
class DefAbstract(Declaration):
    name: Name
    sort: str
    type: BuiltinType


################################################################################
# Boolean Tree
################################################################################


@haskell
@dataclass(frozen=True, init=False)
class QuantifierDomain(metaclass=ABCMeta):
    """
    What a quantified variable originally ranged over in the specification, as
    the Haskell type `Vehicle.Data.Builtin.Core.BasicOperations.QuantifierDomain`.
    """

    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class QuantifierDomain")


@haskell
@dataclass(frozen=True)
class TensorDomain(QuantifierDomain):
    """The variable was a tensor."""


@haskell
@dataclass(frozen=True)
class RecordDomain(QuantifierDomain):
    """
    The variable was a `@tensor` record with the given representation, whose
    first dimension indexes its fields.
    """

    representation: TensorRepresentation[TensorShape]


@haskell
@dataclass(frozen=True)
class SearchUserVariable:
    """A quantified variable of a search, as needed to describe its value."""

    searchVariableName: Name
    # The name of the variable's type as it would be written in the
    # specification, e.g. `Image` for a variable declared as `x : Image`.
    searchVariableType: str
    searchVariableDomain: QuantifierDomain


@haskell
@dataclass(frozen=True)
class SearchQuery:
    """
    One of the searches that may find a witness for a query set: its address,
    the name of the declaration to search, and the variables that it searches
    for, in the order in which they are bound, which is also the order of the
    variables of the search at the root of the declaration.
    """

    searchQueryAddress: QueryAddress
    searchQueryName: Name
    searchQueryVariables: Tuple[SearchUserVariable, ...]


@haskell
@dataclass(frozen=True)
class BooleanTree(AST):
    """
    The boolean structure of an individual property, as the Haskell type
    `Vehicle.Backend.LossSearch.BooleanTree`. Each query set is a disjunction
    of the searches that may find a witness for it.
    """

    provenance: Provenance = field(repr=False)
    address: PropertyAddress
    booleanExpression: MaybeTrivial[BooleanExpr[QuerySet[DisjunctAll[SearchQuery]]]]


################################################################################
# Modules
################################################################################


@haskell
@dataclass(frozen=True, init=False)
class Program(AST):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class Program")


@haskell
@dataclass(frozen=True)
class Main(Program):
    declarations: Sequence[Declaration]


@haskell
@dataclass(frozen=True)
class SearchMain(Program):
    """
    Stores properties in a specification in the form of boolean trees which are
    traversed for counter-example search, and a program including leaves of the
    trees as boolean expressions and loss.
    """

    # The boolean tree of each individual property, grouped by the property
    # declaration it comes from, as in the verification cache index.
    trees: Sequence[Tuple[Name, MultiPropertyTree[BooleanTree]]]
    program: Main
