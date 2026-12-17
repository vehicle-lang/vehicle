import json
from abc import ABCMeta, abstractmethod
from dataclasses import dataclass, field
from fractions import Fraction
from pathlib import Path
from typing import Generic, Literal, Sequence

from typing_extensions import Self, TypeAlias, override
from typing_extensions import TypeVar as TypingTypeVar

from ._decode import JsonValue, decode, haskell

Name: TypeAlias = str
UniverseLevel: TypeAlias = int
ComparisonOp: TypeAlias = Literal["Eq", "Ne", "Le", "Lt", "Ge", "Gt"]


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

    @classmethod
    def from_file(cls, path: str | Path) -> Self:
        with open(path, "r", encoding="utf-8") as file:
            return cls.from_json(file.read())


################################################################################
# Provenance
################################################################################


@haskell
@dataclass(frozen=True)
class Provenance(AST):
    lineno: int
    col_offset: int
    end_lineno: int
    end_col_offset: int

    def __str__(self) -> str:
        if self.lineno == self.end_lineno:
            return f"Line {self.lineno}:{self.col_offset}-{self.end_col_offset}"
        return f"Lines {self.lineno}:{self.col_offset}-{self.end_lineno}:{self.end_col_offset}"


MISSING: Provenance = Provenance(0, 0, 0, 0)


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
    """Pi type: Pi input_type output_type"""

    input_type: BuiltinType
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
class DimensionsType(BuiltinType):
    """Dimensions type: DimensionsType"""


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
    binder: Binder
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
class SearchRatTensor(Expression):
    name: str
    dims: Expression
    lower_bound: Expression
    upper_bound: Expression
    search_lambda: Lam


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
class DimensionNil(Expression):
    pass


@haskell
@dataclass(frozen=True)
class DimensionCons(Expression):
    e1: Expression
    e2: Expression


@haskell
@dataclass(frozen=True)
class DimensionIndex(Expression):
    i: int


@haskell
@dataclass(frozen=True)
class ConstTensor(Expression):
    c: Expression
    ds: Expression


@haskell
@dataclass(frozen=True)
class StackTensor(Expression):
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


################################################################################
# Declarations
################################################################################


@haskell
@dataclass(frozen=True, init=False)
class Declaration(AST, metaclass=ABCMeta):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class Declaration")

    @abstractmethod
    def get_name(self) -> Name: ...


@haskell
@dataclass(frozen=True)
class DefFunction(Declaration):
    name: Name
    lhsBinderCount: int
    isProperty: bool
    type: BuiltinType
    body: Expression

    @override
    def get_name(self) -> Name:
        return self.name


@haskell
@dataclass(frozen=True)
class DefAbstract(Declaration):
    name: Name
    sort: str
    type: BuiltinType

    @override
    def get_name(self) -> Name:
        return self.name


################################################################################
# Boolean Tree
################################################################################


@haskell
@dataclass(frozen=True)
class BooleanExpression(AST):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class BooleanExpression")


@haskell
@dataclass(frozen=True)
class Conjunct(BooleanExpression):
    conjunct_all: Sequence[BooleanExpression]


@haskell
@dataclass(frozen=True)
class Disjunct(BooleanExpression):
    disjunct_all: Sequence[BooleanExpression]


@haskell
@dataclass(frozen=True)
class NonTrivialQuery(BooleanExpression):
    negated: bool
    disjunct_all: Sequence[Name]


@haskell
@dataclass(frozen=True)
class TrivialQuery(BooleanExpression):
    boolean_value: bool


@haskell
@dataclass(frozen=True)
class BooleanTree(AST):
    provenance: Provenance = field(repr=False)
    name: Name
    boolean_expression: BooleanExpression


################################################################################
# Modules
################################################################################


@haskell
@dataclass(frozen=True, init=False)
class Program(AST):
    def __init__(self) -> None:
        raise TypeError("Cannot instantiate abstract class Program")

    @override
    @classmethod
    def from_dict(cls, value: JsonValue) -> Self:
        return decode(cls, value)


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

    trees: Sequence[BooleanTree]
    program: Main
