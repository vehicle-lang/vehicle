module Vehicle.Data.Builtin.Core
  ( module Vehicle.Data.Builtin.Core,
    module X,
  )
where

import Control.DeepSeq (NFData (..))
import Data.Hashable (Hashable (..))
import Data.Serialize (Serialize)
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..))
import Vehicle.Data.AST.Name (HasName (..), Identifier, Name)
import Vehicle.Data.AST.Provenance (Provenance)
import Vehicle.Data.Builtin.Core.BasicOperations as X
import Vehicle.Data.Builtin.Core.Derived as X
import Vehicle.Data.Builtin.Core.TypeClass as X
  ( TypeClass (..),
    TypeClassOp (..),
  )
import Vehicle.Data.Real
import Vehicle.Data.Tensor

--------------------------------------------------------------------------------
-- Types

-- | Constructors for types in the language. The types and type-classes
-- are viewed as constructors for `Type`.
data BuiltinType
  = UnitType
  | BoolType
  | IndexType
  | NatType
  | RatType
  | ListType
  | VectorType
  | TensorType
  | EnumType Enumeration
  | TensorRecordType Identifier
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, Serialize)

instance Pretty BuiltinType where
  pretty = \case
    UnitType -> "Unit"
    BoolType -> "Bool"
    IndexType -> "Index"
    NatType -> "Nat"
    RatType -> "Rat"
    ListType -> "List"
    VectorType -> "Vector"
    TensorType -> "Tensor"
    EnumType e -> pretty (nameOf (enumIdentifier e))
    TensorRecordType r -> pretty (nameOf r)

--------------------------------------------------------------------------------
-- Enumerations

-- | An enumerated type declared by the user, e.g. `enum Colour = Red | Green`.
-- The builtins that operate on enums carry it, so that they can be typed,
-- normalised and printed without reference to the declaration.
data Enumeration = Enumeration
  { enumIdentifier :: Identifier,
    -- | The names of the constructors, in order.
    enumConstructors :: [Name]
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, Serialize)

-- | The number of constructors of the enum.
enumSize :: Enumeration -> Int
enumSize = length . enumConstructors

-- | The name of the constructor of the enum with the provided index.
enumConstructorName :: Enumeration -> Int -> Name
enumConstructorName e i = enumConstructors e !! i

--------------------------------------------------------------------------------
-- Case expressions

-- | The patterns of the alternatives of a case expression, in source order.
-- The pattern itself is not stored here: the pattern of a `CasePatternExpr`
-- is an argument of the `Case` builtin, so that it is scoped and typed in the
-- same way as any other expression.
data CasePattern
  = -- | A pattern that is an expression, e.g. `Red`, `True` or `2`. Once the
    -- case expression has been checked after type-checking (see
    -- `Vehicle.Compile.Type.Case`), the patterns are distinct constructor
    -- values (e.g. `EnumTensorLiteral` or `IndexTensorLiteral`) of the type of the
    -- scrutinee, from which the index of the constructor can be read.
    CasePatternExpr
  | -- | The wildcard pattern `_`, along with its location (which, as for all
    -- provenances, is ignored when comparing patterns).
    CasePatternWildcard Provenance
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, Serialize)

--------------------------------------------------------------------------------
-- Constructors

-- | Constructors for types in the language. The types and type-classes
-- are viewed as constructors for `Type`.
data BuiltinConstructor
  = Nil
  | Cons
  | UnitLiteral
  | -- | A tensor of indices. The size of the index type is an implicit
    -- argument, as it cannot be determined from the values.
    IndexTensorLiteral IndexTensor
  | NatLiteral Int
  | VectorLiteral
  | BoolTensorLiteral (Tensor Bool)
  | NatTensorLiteral (Tensor Int)
  | RatTensorLiteral (Tensor ExtendedRational)
  | EnumTensorLiteral Enumeration IndexTensor
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, Serialize)

instance Pretty BuiltinConstructor where
  pretty = \case
    Nil -> "nil"
    Cons -> "::"
    UnitLiteral -> "()"
    NatLiteral n -> pretty n
    IndexTensorLiteral x -> pretty x
    VectorLiteral -> "vecLit"
    BoolTensorLiteral x -> pretty x
    NatTensorLiteral x -> pretty x
    RatTensorLiteral x -> pretty x
    EnumTensorLiteral e t -> pretty (mapTensor (enumConstructorName e) t)

--------------------------------------------------------------------------------
-- Builtin

data BuiltinFunction
  = -- Boolean operations
    Not
  | And
  | Or
  | Implies
  | QuantifyRatTensor Quantifier QuantifierDomain
  | QuantifyFiniteTensor Quantifier
  | QuantifyRecord Quantifier
  | If
  | CompareIndex ComparisonOp
  | CompareNat ComparisonOp
  | CompareRatTensor ComparisonOp
  | ReduceAndTensor
  | ReduceOrTensor
  | -- Rat operations
    Add AddDomain
  | Mul MulDomain
  | Neg NegDomain
  | Sub SubDomain
  | Div DivDomain
  | Min MinDomain
  | Max MaxDomain
  | Pow PowDomain
  | Log LogDomain
  | Exp ExpDomain
  | ReduceAddRatTensor
  | ReduceMulRatTensor
  | ReduceMinRatTensor
  | ReduceMaxRatTensor
  | -- Tensor operations
    AtTensor
  | StackTensor
  | ConstTensor
  | Iterate
  | ForeachTensor
  | MapTensor
  | Transpose
  | WhereTensor
  | SearchRatTensor
  | -- Vector operations
    AtVector
  | ForeachVector
  | -- List operations
    FoldList
  | MapList
  | ReverseList
  | AppendList
  | -- | A case expression over a finite type, e.g. `case x of A -> e1 ; _ -> e2`.
    Case [CasePattern]
  | -- Enum operations
    EnumToIndex Enumeration
  | EnumFromIndex Enumeration
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, Serialize)

-- TODO all the show instances should really be obtainable from the grammar
-- somehow.
instance Pretty BuiltinFunction where
  pretty = \case
    And -> "and"
    Or -> "or"
    Not -> "not"
    Implies -> "=>"
    QuantifyRatTensor q _ -> pretty q
    QuantifyFiniteTensor q -> case q of
      Forall -> "quantifyForallFiniteTensor"
      Exists -> "quantifyExistsFiniteTensor"
    QuantifyRecord q -> pretty q
    If -> "if"
    Case {} -> "case"
    ReduceAndTensor -> "reduceAndTensor"
    ReduceOrTensor -> "reduceOrTensor"
    Neg dom -> "neg" <> pretty dom
    Add dom -> "add" <> pretty dom
    Sub dom -> "sub" <> pretty dom
    Mul dom -> "mul" <> pretty dom
    Div dom -> "div" <> pretty dom
    Min dom -> "min" <> pretty dom
    Max dom -> "max" <> pretty dom
    Pow dom -> "pow" <> pretty dom
    Log dom -> "log" <> pretty dom
    Exp dom -> "exp" <> pretty dom
    ReduceAddRatTensor -> "reduceAddRatTensor"
    ReduceMulRatTensor -> "reduceMulRatTensor"
    ReduceMinRatTensor -> "reduceMinRatTensor"
    ReduceMaxRatTensor -> "reduceMaxRatTensor"
    CompareIndex op -> comparisonOpName op <> "Index"
    CompareNat op -> comparisonOpName op <> "Nat"
    CompareRatTensor op -> comparisonOpName op <> "RatTensor"
    FoldList -> "foldList"
    MapList -> "mapList"
    ReverseList -> "reverseList"
    AppendList -> "appendList"
    ForeachTensor -> "foreachTensor"
    MapTensor -> "mapTensor"
    ForeachVector -> "foreachVector"
    Iterate -> "iterate"
    AtTensor -> "atTensor"
    AtVector -> "atVector"
    StackTensor {} -> "stack"
    ConstTensor -> "const"
    Transpose -> "transpose"
    SearchRatTensor -> "search"
    WhereTensor -> "where"
    EnumToIndex e -> "toIndex" <> pretty (nameOf (enumIdentifier e))
    EnumFromIndex e -> "fromIndex" <> pretty (nameOf (enumIdentifier e))

data BuiltinCast
  = -- Cast operations
    FromNat FromNatDomain
  | FromRat FromRatDomain
  | FromVectorToList
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, Serialize)

instance Pretty BuiltinCast where
  pretty = \case
    FromNat dom -> "fromNatTo" <> pretty dom
    FromRat dom -> "fromRatTo" <> pretty dom
    FromVectorToList -> "fromVectorToList"

--------------------------------------------------------------------------------
-- Negation

class Negatable a where
  neg :: a -> a

instance Negatable ComparisonOp where
  neg = \case
    Eq -> Ne
    Ne -> Eq
    Le -> Gt
    Lt -> Ge
    Ge -> Lt
    Gt -> Le

instance Negatable Quantifier where
  neg Forall = Exists
  neg Exists = Forall
