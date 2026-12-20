module Vehicle.Data.Builtin.Interface.Type where

import Data.Proxy (Proxy)
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Type.Core (InstanceHead)
import Vehicle.Compile.Type.Monad.Class (MonadTypeChecker)
import Vehicle.Data.AST.Expr.Scoped (CheckingType)
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Code.DSL
import Vehicle.Data.DSL
import Vehicle.Libraries.Stdlib (isFiniteIdent)
import Vehicle.Prelude (Provenance, Relevance (..))
import Prelude hiding (iterate)

class (NormalisableBuiltin builtin, Ord builtin) => TypableBuiltin builtin where
  -- | Construct a type for the builtin
  typeBuiltin :: (MonadTypeChecker builtin m) => Provenance -> builtin -> m (CheckingType builtin)

  -- | Can meta variables depend on other values in the scope?
  -- Efficiency hack for polarity/linearity subsystems.
  useDependentMetas :: Proxy builtin -> Bool

  -- | Is the builtin a constructor?
  isConstructor :: builtin -> Bool

  -- | Is the builtin a constraint for a casting operation (e.g. of literals, tensors etc.)
  isCastConstraint :: InstanceHead builtin -> Bool

typeOfBuiltinType :: (HasStandardBuiltins builtin) => BuiltinType -> DSLExpr builtin
typeOfBuiltinType = \case
  UnitType -> type0
  BoolType -> type0
  IndexType -> tNat .~> type0
  NatType -> type0
  RatType -> type0
  VectorType -> type0 ~> tDim .~> type0
  ListType -> type0 ~> type0
  TensorType -> type0 ~> tDims .~> type0
  EnumType {} -> type0
  TensorRecordType {} -> type0

typeOfBuiltinFunction :: (HasStandardBuiltins builtin) => BuiltinFunction -> DSLExpr builtin
typeOfBuiltinFunction = \case
  -- Boolean operations
  Not -> typeOfTensorOp1 tBool
  And -> typeOfTensorOp2 tBool
  Or -> typeOfTensorOp2 tBool
  Implies -> typeOfTensorOp2 tBool
  QuantifyRatTensor _ _ -> forAllDims $ \pointwiseDims ->
    forAllDims $ \baseDims ->
      typeOfQuantifier (tRatTensor (append tNat pointwiseDims baseDims)) pointwiseDims
  QuantifyFiniteTensor _ -> typeOfQuantifyFiniteTensor
  QuantifyRecord _ -> forAllTypes $ \ts -> typeOfQuantifier ts dimNil
  If -> typeOfIf
  Case patterns -> typeOfCase patterns
  ReduceAndTensor -> typeOfTensorBoolReduceOp
  ReduceOrTensor -> typeOfTensorBoolReduceOp
  -- Arithmetic operations
  Neg dom -> case dom of
    NegRatTensor -> typeOfTensorOp1 tRat
  Add dom -> case dom of
    AddNat -> tNat ~> tNat ~> tNat
    AddRatTensor -> typeOfTensorOp2 tRat
  Sub dom -> case dom of
    SubRatTensor -> typeOfTensorOp2 tRat
  Mul dom -> case dom of
    MulNat -> tNat ~> tNat ~> tNat
    MulRatTensor -> typeOfTensorOp2 tRat
  Div dom -> case dom of
    DivRatTensor -> typeOfTensorOp2 tRat
  Min dom -> case dom of
    MinRatTensor -> typeOfTensorOp2 tRat
  Max dom -> case dom of
    MaxRatTensor -> typeOfTensorOp2 tRat
  Pow dom -> case dom of
    PowRatTensor -> forAllDims $ \dims -> tRatTensor dims ~> tRatTensor dimNil ~> tRatTensor dims
  Log dom -> case dom of
    LogRatTensor -> forAllDims $ \dims -> tRatTensor dims ~> tRatTensor dims
  Exp dom -> case dom of
    ExpRatTensor -> forAllDims $ \dims -> tRatTensor dims ~> tRatTensor dims
  ReduceAddRatTensor -> typeOfTensorRatReduceOp
  ReduceMulRatTensor -> typeOfTensorRatReduceOp
  ReduceMinRatTensor -> typeOfTensorRatReduceOp
  ReduceMaxRatTensor -> typeOfTensorRatReduceOp
  CompareIndex {} ->
    forAllIrrelevantNat "n1" $ \n1 ->
      forAllIrrelevantNat "n2" $ \n2 ->
        tIndexTensor n1 dimNil ~> tIndexTensor n2 dimNil ~> tBoolTensor dimNil
  CompareNat {} ->
    tNat ~> tNat ~> tBoolTensor dimNil
  CompareRatTensor {} ->
    forAllDims $ \pointwiseDims ->
      forAllDims $ \reduceDims ->
        tRatTensor (append tNat pointwiseDims reduceDims) ~> tRatTensor (append tNat pointwiseDims reduceDims) ~> tBoolTensor pointwiseDims
  -- Container functions
  FoldList -> typeOfFold tListRaw
  MapList -> typeOfMap tListRaw
  ReverseList -> typeOfReverseList
  AppendList -> forAllTypes $ \t -> tList t ~> tList t ~> tList t
  AtVector -> typeOfAtVector
  AtTensor -> typeOfAtTensor
  StackTensor -> typeOfStackTensor
  ConstTensor -> typeOfConstTensor
  ForeachTensor -> typeOfForeachTensor
  MapTensor -> typeOfMapTensor
  ForeachVector -> typeOfForeachVector
  Iterate -> forAllTypes $ \t -> ((t ~> t) ~> t ~> t) ~> tNat ~> t
  Transpose -> typeOfTranspose
  SearchRatTensor ->
    forAllDims $ \dims ->
      tRatTensor dims
        ~> tRatTensor dims
        ~> (tRatTensor dims ~> tRatTensor dimNil)
        ~> tRatTensor dims
  WhereTensor ->
    forAllDims $ \dims ->
      tRatTensor dims
        ~> tBoolTensor dims
        ~> tRatTensor dimNil
        ~> tRatTensor dims
  EnumToIndex e -> tEnumTensor e dimNil ~> tEnumIndex e
  EnumFromIndex e -> tEnumIndex e ~> tEnumTensor e dimNil

-- | The dimensions are relevant as they are needed to evaluate the quantifier.
typeOfQuantifyFiniteTensor :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfQuantifyFiniteTensor =
  forAll "t" type0 $ \t ->
    forAllIrrelevantNat "n" $ \n ->
      forAll "ds" tDims $ \ds ->
        (tIndexTensor n dimNil ~> tTensor t dimNil)
          ~> (tTensor t ds ~> tBoolTensor dimNil)
          ~> tBoolTensor dimNil

-- | The type of the indices of the constructors of an enum.
tEnumIndex :: (HasStandardBuiltins builtin) => Enumeration -> DSLExpr builtin
tEnumIndex e = tIndexTensor (natLit (enumSize e)) dimNil

typeOfBuiltinConstructor :: (HasStandardBuiltins builtin) => BuiltinConstructor -> DSLExpr builtin
typeOfBuiltinConstructor = \case
  Nil -> typeOfNil
  Cons -> typeOfCons
  UnitLiteral -> tUnit
  IndexTensorLiteral t -> forAllIrrelevantNat "n" $ \n -> tIndexTensor n (shapeOf t)
  NatLiteral {} -> tNat
  VectorLiteral {} -> typeOfVecLiteral
  NatTensorLiteral t -> tNatTensor (shapeOf t)
  BoolTensorLiteral t -> tBoolTensor (shapeOf t)
  RatTensorLiteral t -> tRatTensor (shapeOf t)
  EnumTensorLiteral e t -> tEnumTensor e (shapeOf t)

typeOfTCOp1 :: (DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
typeOfTCOp1 constraint =
  forAll "A" type0 $ \t1 ->
    forAll "B" type0 $ \t2 ->
      constraint t1 t2 ~~~> t1 ~> t2

typeOfTCOp2 :: (DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin) -> DSLExpr builtin
typeOfTCOp2 constraint =
  forAll "A" type0 $ \t1 ->
    forAll "B" type0 $ \t2 ->
      forAll "C" type0 $ \t3 ->
        constraint t1 t2 t3 ~~~> t1 ~> t2 ~> t3

typeOfTensorOp1 :: (BuiltinHasStandardTypes builtin) => DSLExpr builtin -> DSLExpr builtin
typeOfTensorOp1 tElem = forAllDims $ \dims -> tTensor tElem dims ~> tTensor tElem dims

typeOfTensorOp2 :: (BuiltinHasStandardTypes builtin) => DSLExpr builtin -> DSLExpr builtin
typeOfTensorOp2 tElem = forAllDims $ \dims -> tTensor tElem dims ~> tTensor tElem dims ~> tTensor tElem dims

typeOfConstTensor :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfConstTensor =
  forAll "A" type0 $ \tElem ->
    tTensor tElem dimNil ~> forAllExpl "dims" tDims (\dims -> tTensor tElem dims)

typeOfTensorReduceOp ::
  (BuiltinHasStandardTypes builtin, BuiltinHasStandardData builtin) =>
  DSLExpr builtin ->
  DSLExpr builtin
typeOfTensorReduceOp tElem =
  forAllDims $ \dims -> tTensor tElem dims ~> tTensor tElem dimNil

typeOfTensorRatReduceOp :: (BuiltinHasStandardTypes builtin, BuiltinHasStandardData builtin) => DSLExpr builtin
typeOfTensorRatReduceOp = typeOfTensorReduceOp tRat

typeOfTensorBoolReduceOp :: (BuiltinHasStandardTypes builtin, BuiltinHasStandardData builtin) => DSLExpr builtin
typeOfTensorBoolReduceOp = typeOfTensorReduceOp tBool

typeOfIf :: (BuiltinHasStandardTypes builtin, BuiltinHasStandardData builtin) => DSLExpr builtin
typeOfIf =
  forAll "A" type0 $ \t ->
    tBoolTensor dimNil ~> t ~> t ~> t

-- | The type of a case expression with the provided patterns, e.g. for
-- `case x of A -> e1 ; _ -> e2` it is:
--
--   {t : Type} -> {n : Nat} -> {{IsFinite t n}} -> {r : Type} ->
--     t -> t -> r -> r -> r
--
-- i.e. the scrutinee, then the pattern and body of the first alternative,
-- and then the body of the wildcard alternative.
typeOfCase :: (HasStandardBuiltins builtin) => [CasePattern] -> DSLExpr builtin
typeOfCase patterns =
  forAll "t" type0 $ \t ->
    forAll "n" tNat $ \n ->
      freeVar isFiniteIdent
        @@ [t, n]
        ~~~> forAll "r" type0 (\r -> t ~> foldr (alternative t r) r patterns)
  where
    alternative t r pat result = case pat of
      CasePatternExpr -> t ~> r ~> result
      CasePatternWildcard {} -> r ~> result

typeOfNil :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfNil =
  forAll "A" type0 $ \tElem ->
    tList tElem

typeOfCons :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfCons =
  forAll "A" type0 $ \tElem ->
    tElem ~> tList tElem ~> tList tElem

typeOfReverseList :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfReverseList =
  forAll "A" type0 $ \tElem ->
    tList tElem ~> tList tElem

typeOfAtVector :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfAtVector =
  forAll "A" type0 $ \tElem ->
    forAllDim Irrelevant $ \d ->
      tVector tElem d ~> tIndexTensor d dimNil ~> tElem

typeOfAtTensor :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfAtTensor =
  forAll "A" type0 $ \tElem ->
    forAllDim Irrelevant $ \d ->
      forAllDims $ \ds ->
        tTensor tElem (dimCons d ds) ~> tIndexTensor d dimNil ~> tTensor tElem ds

typeOfTranspose :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfTranspose =
  forAll "A" type0 $ \tElem ->
    forAllDims $ \ds ->
      tTensor tElem ds ~> tTensor tElem (reverseDims ds)

typeOfVecLiteralCast :: (HasStandardBuiltins builtin) => DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
typeOfVecLiteralCast tCont tElem d =
  iterate type0 (\fn t -> tElem ~> fn @@ [t]) d tCont

typeOfVecLiteral :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfVecLiteral =
  forAllTypes $ \t ->
    forAllDim Relevant $ \d ->
      typeOfVecLiteralCast (tVector t d) t d

typeOfStackTensor :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfStackTensor =
  forAllTypes $ \t ->
    forAllDim Relevant $ \d ->
      forAllDims $ \ds ->
        typeOfVecLiteralCast (tTensor t (dimCons d ds)) (tTensor t ds) d

typeOfForeach :: DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
typeOfForeach tCont tInd tElem =
  (tInd ~> tElem) ~> tCont

typeOfForeachTensor :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfForeachTensor =
  forAll "A" type0 $ \tElem ->
    forAll "d" tDim $ \d ->
      forAllDims $ \ds ->
        typeOfForeach (tTensor tElem (dimCons d ds)) (tIndexTensor d dimNil) (tTensor tElem ds)

-- | The function is applied to the elements of the tensor, which are scalar
-- tensors, as for the elements produced by `foreach` and `!`. The dimensions
-- are relevant as they are needed to evaluate the map.
typeOfMapTensor :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfMapTensor =
  forAll "A" type0 $ \a ->
    forAll "B" type0 $ \b ->
      forAll "ds" tDims $ \ds ->
        (tTensor a dimNil ~> tTensor b dimNil) ~> tTensor a ds ~> tTensor b ds

typeOfForeachVector :: (HasStandardBuiltins builtin) => DSLExpr builtin
typeOfForeachVector =
  forAll "A" type0 $ \tElem ->
    forAll "d" tDim $ \d ->
      typeOfForeach (tVector tElem d) (tIndexTensor d dimNil) tElem

typeOfMap :: (HasStandardBuiltins builtin) => DSLExpr builtin -> DSLExpr builtin
typeOfMap f =
  forAll "A" type0 $ \a ->
    forAll "B" type0 $ \b ->
      (a ~> b) ~> f @@ [a] ~> f @@ [b]

typeOfFold :: (HasStandardBuiltins builtin) => DSLExpr builtin -> DSLExpr builtin
typeOfFold f =
  forAll "A" type0 $ \a ->
    forAll "B" type0 $ \b ->
      (a ~> b ~> b) ~> b ~> f @@ [a] ~> b

typeOfQuantifier :: (HasStandardBuiltins builtin) => DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
typeOfQuantifier t dims = (t ~> tBoolTensor dims) ~> tBoolTensor dims
