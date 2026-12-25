{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Loss.Type
  ( typeLossBuiltin,
  )
where

import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Monad
import Vehicle.Data.Builtin.Interface.Type
import Vehicle.Data.Builtin.Loss
import Vehicle.Data.Builtin.Standard
  ( BuiltinConstructor (..),
    BuiltinFunction (..),
    BuiltinType (..),
  )
import Vehicle.Data.Code.DSL
import Vehicle.Data.DSL
import Prelude hiding (iterate, pi)

--------------------------------------------------------------------------------
-- Typing
--------------------------------------------------------------------------------

instance TypableBuiltin (LossBuiltin 'Train) where
  typeBuiltin = typeLossBuiltin
  useDependentMetas _ = True
  isConstructor = isLossConstructor
  isCastConstraint = isLossCastConstraint

isLossCastConstraint :: InstanceHead (LossBuiltin mode) -> Bool
isLossCastConstraint e = case e of
  Right (LossBuiltinTypeClass HasBoolLiterals) -> True
  _ -> False

isLossConstructor :: LossBuiltin mode -> Bool
isLossConstructor = \case
  StandardBuiltinType {} -> False
  StandardBuiltinConstructor {} -> True
  StandardBuiltinFunction {} -> False
  LossBuiltinFunction {} -> False
  LossBuiltinType {} -> False
  LossBuiltinConstructor {} -> True
  LossBuiltinTypeClass {} -> False
  LossBuiltinTypeClassOp {} -> False
  LossBuiltinCast {} -> False

typeLossBuiltin :: (MonadTypeChecker (LossBuiltin mode) m) => Provenance -> LossBuiltin mode -> m (CheckingType (LossBuiltin mode))
typeLossBuiltin p = \case
  b -> return $ fromDSL p $ case b of
    StandardBuiltinType t -> typeStandardBuiltinType t
    StandardBuiltinFunction f -> typeStandardFunction f
    StandardBuiltinConstructor c -> typeStandardConstructor c
    LossBuiltinType t -> typeLossBuiltinType t
    LossBuiltinConstructor c -> typeLossBuiltinConstructor c
    LossBuiltinTypeClass t -> typeLossTypeClass t
    LossBuiltinTypeClassOp t -> typeLossTypeClassOp t
    LossBuiltinCast t -> typeLossCast t
    LossBuiltinFunction t -> typeLossFunction t

typeLossBuiltinType :: LossBuiltinType -> DSLExpr (LossBuiltin mode)
typeLossBuiltinType = \case
  GradientType -> type0

typeLossCast :: LossBuiltinCast -> DSLExpr (LossBuiltin mode)
typeLossCast = \case
  FromBoolTensorToBoolTensor -> forAllDims $ \ds -> tBoolTensor ds ~> tBoolTensor ds
  FromBoolTensorToRatTensor -> forAllDims $ \ds -> tRatTensor dimNil ~> tRatTensor dimNil ~> tBoolTensor ds ~> tRatTensor ds

typeLossFunction :: LossBuiltinFunction -> DSLExpr (LossBuiltin mode)
typeLossFunction = \case
  IfWhoseConditionHasGradients -> developerError "should not be typing `IfWhoseConditionHasGradients`"
  StackRatTensor -> typeOfStackRatTensor
  IfRatTensor -> typeIfRatTensor tBool

typeStandardBuiltinType :: BuiltinType -> DSLExpr (LossBuiltin mode)
typeStandardBuiltinType = \case
  UnitType -> type0
  BoolType -> type0
  IndexType -> tNat ~> type0
  EnumType {} -> type0
  TensorRecordType {} -> type0
  NatType -> type0
  RatType -> tGradient .~> type0
  ListType -> type0 ~> type0
  VectorType -> type0 ~> tNat ~> type0
  TensorType -> type0 ~> tList tNat ~> type0

typeStandardConstructor :: BuiltinConstructor -> DSLExpr (LossBuiltin mode)
typeStandardConstructor c = case c of
  RatTensorLiteral rs -> tRatTensorWithoutGradients (shapeOf rs)
  -- The same....
  Nil -> typeOfBuiltinConstructor c
  Cons -> typeOfBuiltinConstructor c
  UnitLiteral -> typeOfBuiltinConstructor c
  IndexTensorLiteral {} -> typeOfBuiltinConstructor c
  NatLiteral {} -> typeOfBuiltinConstructor c
  -- TODO: known bug. Have to separate out veclit into a specialised rat type that takes the max over gradients
  VectorLiteral -> typeOfBuiltinConstructor c
  BoolTensorLiteral {} -> typeOfBuiltinConstructor c
  NatTensorLiteral {} -> typeOfBuiltinConstructor c
  EnumTensorLiteral {} -> typeOfBuiltinConstructor c

typeLossBuiltinConstructor :: LossBuiltinConstructor -> DSLExpr (LossBuiltin mode)
typeLossBuiltinConstructor = \case
  WithGradients -> tGradient
  WithoutGradients -> tGradient

typeLossTypeClass :: LossBuiltinTypeClass -> DSLExpr (LossBuiltin mode)
typeLossTypeClass = \case
  HasBoolLiterals -> type0 ~> type0
  HasNot -> type0 ~> type0
  HasAnd -> type0 ~> type0 ~> type0 ~> type0
  HasOr -> type0 ~> type0 ~> type0 ~> type0
  HasImplies -> type0 ~> type0 ~> type0 ~> type0
  HasReduceAnd -> type0 ~> type0
  HasReduceOr -> type0 ~> type0
  HasPointwiseRatTensorCompare {} -> type0 ~> type0 ~> type0 ~> type0
  HasReducedRatTensorCompare {} -> type0 ~> type0 ~> type0 ~> type0
  HasExists -> type0 ~> type0
  HasIfRatTensor -> type0 ~> type0
  HasIfNonRatTensor -> type0 ~> type0
  MaxGradients {} -> tGradient ~> tGradient ~> tGradient ~> tGradient
  ValidDatasetType -> type0 ~> type0
  ValidParamType -> type0 ~> type0

typeLossTypeClassOp :: LossBuiltinTypeClassOp -> DSLExpr (LossBuiltin mode)
typeLossTypeClassOp = \case
  FromBoolTensorTC ->
    forAllTypes $ \t ->
      hasBoolLiterals t
        .~~~> forAllDims
          ( \dims ->
              tBoolTensor dims
                ~> tTensor t dims
          )
  NotTCOp -> unaryOp HasNot
  AndTCOp -> binaryOp hasAnd
  OrTCOp -> binaryOp hasOr
  ImpliesTCOp -> binaryOp hasImplies
  ReduceAndTCOp -> reductionOp HasReduceAnd
  ReduceOrTCOp -> reductionOp HasReduceOr
  CompareRatTensorPointwiseTCOp op ->
    forAllTypeTriples $ \t1 t2 t3 ->
      hasPointwiseRatTensorComparison op t1 t2 t3
        ~~~> typeOfPointwiseCompareRatTensor t1 t2 t3
  CompareRatTensorReducedTCOp op ->
    forAllTypeTriples $ \t1 t2 t3 ->
      hasReducedRatTensorComparison op t1 t2 t3
        ~~~> typeOfReducedCompareRatTensor t1 t2 t3
  IfRatTensorTCOp ->
    forAllTypes $ \t ->
      hasIfRatTensor t
        ~~~> typeIfRatTensor t
  IfNonRatTensorTCOp ->
    forAllTypes $ \t ->
      hasIfNonRatTensor t
        ~~~> typeNonRatTensorIf t
  ExistsTCOp ->
    forAllTypes $ \t ->
      hasExists t
        ~~~> typeOfQuantifierOrSearch t
  where
    unaryOp tc =
      forAllTypes $ \t ->
        lossTypeClass tc
          @@ [t]
          ~~~> typeOfGenericOp1 t

    binaryOp tc =
      forAllTypeTriples $ \t1 t2 t3 ->
        tc t1 t2 t3
          ~~~> typeOfGenericOp2 t1 t2 t3

    reductionOp tc =
      forAllTypes $ \t ->
        lossTypeClass tc
          @@ [t]
          ~~~> forAllDims (\dims -> tTensor t dims ~> tTensor t dimNil)

typeStandardFunction :: BuiltinFunction -> DSLExpr (LossBuiltin mode)
typeStandardFunction f = case f of
  QuantifyRatTensor Exists _ -> typeOfQuantifierOrSearch tBool
  QuantifyRecord {} -> removed
  QuantifyFiniteTensor {} -> removed
  QuantifyRatTensor Forall _ -> removed
  CompareRatTensor {} -> typeOfCompareRatTensor tRatWithoutGradients tRatWithoutGradients tBool
  Neg NegRatTensor -> typeOfGenericGradOp1
  Add AddRatTensor -> typeOfGenericGradOp2
  Mul MulRatTensor -> typeOfGenericGradOp2
  Sub SubRatTensor -> typeOfGenericGradOp2
  Div DivRatTensor -> typeOfGenericGradOp2
  Min MinRatTensor -> typeOfGenericGradOp2
  Max MaxRatTensor -> typeOfGenericGradOp2
  Pow PowRatTensor -> typeOfPowRatTensor
  Log LogRatTensor -> typeOfGenericGradOp1
  Exp ExpRatTensor -> typeOfGenericGradOp1
  ReduceAddRatTensor -> typeOfReductionGradOp1
  ReduceMulRatTensor -> typeOfReductionGradOp1
  ReduceMinRatTensor -> typeOfReductionGradOp1
  ReduceMaxRatTensor -> typeOfReductionGradOp1
  SearchRatTensor {} -> forAllGradients $ \g -> typeOfQuantifierOrSearch (tRat .@@ [g])
  WhereTensor ->
    forAllGradients $ \g ->
      forAllDims $ \dims ->
        tTensor (tRat .@@ [g]) dims
          ~> tBoolTensor dims
          ~> tRatTensorWithoutGradients dimNil
          ~> tTensor (tRat .@@ [g]) dims
  StackTensor -> typeOfBuiltinFunction f
  CompareIndex {} -> typeOfBuiltinFunction f
  CompareNat {} -> typeOfBuiltinFunction f
  Add AddNat -> typeOfBuiltinFunction f
  Mul MulNat -> typeOfBuiltinFunction f
  Not -> typeOfBuiltinFunction f
  And -> typeOfBuiltinFunction f
  Or -> typeOfBuiltinFunction f
  If -> typeNonRatTensorIf tBool
  Implies -> typeOfBuiltinFunction f
  ReduceAndTensor -> typeOfBuiltinFunction f
  ReduceOrTensor -> typeOfBuiltinFunction f
  AtTensor -> typeOfBuiltinFunction f
  ConstTensor -> typeOfBuiltinFunction f
  Iterate -> typeOfBuiltinFunction f
  ForeachTensor -> typeOfBuiltinFunction f
  Transpose -> typeOfBuiltinFunction f
  MapTensor -> typeOfBuiltinFunction f
  AtVector -> typeOfBuiltinFunction f
  ForeachVector -> typeOfBuiltinFunction f
  FoldList -> typeOfBuiltinFunction f
  MapList -> typeOfBuiltinFunction f
  ReverseList -> typeOfBuiltinFunction f
  AppendList -> typeOfBuiltinFunction f
  Case {} -> developerError "Case expressions are not yet supported after type checking"
  EnumToIndex {} -> typeOfBuiltinFunction f
  EnumFromIndex {} -> typeOfBuiltinFunction f
  where
    removed = developerError $ pretty f <+> "should have been removed prior to loss type-checking"

typeOfStackRatTensor :: DSLExpr (LossBuiltin mode)
typeOfStackRatTensor =
  forAll "n" tNat $ \n ->
    forAllDim Relevant $ \d ->
      forAllDims $ \ds ->
        iterate (tGradient ~> type0) (accumulateGradient ds) n (finalTensor d ds)
          @@ [withoutGradients]
  where
    finalTensor d ds =
      explLam "g" tGradient $ \g ->
        tTensor (tRat .@@ [g]) (dimCons d ds)

accumulateGradient ::
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode)
accumulateGradient ds recurse base =
  explLam "g" tGradient $ \maxGradientSoFar ->
    forAllGradients $ \elementGradient ->
      forAllGradients $ \newMaxGradient ->
        maxGradients maxGradientSoFar elementGradient newMaxGradient
          .~~~> tTensor (tRat .@@ [elementGradient]) ds
          ~> (recurse @@ [base])
          @@ [newMaxGradient]

typeOp1 :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeOp1 t = t ~> t

typeOfGenericOp1 :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeOfGenericOp1 t = forAllDims $ \dims -> tTensor t dims ~> tTensor t dims

typeOfGenericOp2 :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeOfGenericOp2 t1 t2 t3 = forAllDims $ \dims -> tTensor t1 dims ~> tTensor t2 dims ~> tTensor t3 dims

typeOfGenericGradOp1 :: DSLExpr (LossBuiltin mode)
typeOfGenericGradOp1 =
  forAllGradients $ \g ->
    forAllDims $ \dims ->
      typeOp1 (tTensor (tRat .@@ [g]) dims)

typeOfReductionGradOp1 :: DSLExpr (LossBuiltin mode)
typeOfReductionGradOp1 =
  forAllGradients $ \g ->
    forAllDims $ \dims ->
      tTensor (tRat .@@ [g]) dims ~> tTensor (tRat .@@ [g]) dimNil

typeOfGenericGradOp2 :: DSLExpr (LossBuiltin mode)
typeOfGenericGradOp2 =
  forAllGradientTriples $ \g1 g2 g3 ->
    maxGradients g1 g2 g3
      .~~~> forAllDims
        ( \dims ->
            tTensor (tRat .@@ [g1]) dims
              ~> tTensor (tRat .@@ [g2]) dims
              ~> tTensor (tRat .@@ [g3]) dims
        )

typeOfPowRatTensor :: DSLExpr (LossBuiltin mode)
typeOfPowRatTensor =
  forAllGradients $ \g ->
    forAllDims $ \dims ->
      tTensor (tRat .@@ [g]) dims ~> tRatTensorWithoutGradients dimNil ~> tTensor (tRat .@@ [g]) dims

typeOfPointwiseCompareRatTensor :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeOfPointwiseCompareRatTensor t1 t2 t3 =
  forAllDims $ \dims ->
    tTensor t1 dims
      ~> tTensor t2 dims
      ~> tTensor t3 dims

typeOfReducedCompareRatTensor :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeOfReducedCompareRatTensor t1 t2 t3 =
  forAllDims $ \dims ->
    tTensor t1 dims
      ~> tTensor t2 dims
      ~> tTensor t3 dimNil

typeOfCompareRatTensor :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeOfCompareRatTensor t1 t2 t3 =
  forAllDims $ \pointwiseDims ->
    forAllDims $ \reduceDims ->
      tTensor t1 (append tNat pointwiseDims reduceDims)
        ~> tTensor t2 (append tNat pointwiseDims reduceDims)
        ~> tTensor t3 pointwiseDims

typeNonRatTensorIf :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeNonRatTensorIf inputType =
  forAllTypes $ \t ->
    tTensor inputType dimNil ~> t ~> t ~> t

-- | The two branches need not have the same gradient, e.g. `if c then x else 0.0`, so the result
-- takes the join of them.
typeIfRatTensor :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeIfRatTensor conditionType =
  forAllGradientTriples $ \g1 g2 g3 ->
    maxGradients g1 g2 g3
      .~~~> pi
        (Just "ds")
        Explicit
        Irrelevant
        tDims
        ( \dims ->
            tTensor conditionType dimNil
              ~> tTensor (tRat .@@ [g1]) dims
              ~> tTensor (tRat .@@ [g2]) dims
              ~> tTensor (tRat .@@ [g3]) dims
        )

typeOfQuantifierOrSearch :: DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)
typeOfQuantifierOrSearch outputType = do
  forAllDims $ \dims ->
    forAllGradientPairs $ \g1 g2 ->
      -- Lower bounds for search space
      tTensor (tRat .@@ [g1]) dims
        ~>
        -- Upper bounds for search space
        tTensor (tRat .@@ [g2]) dims
        ~>
        -- Function to optimise for. The input variable always has gradients
        -- as we will be using PGD to optimise over it.
        (tRatTensorWithGradients dims ~> tTensor outputType dimNil)
        ~>
        -- Return type
        tTensor outputType dimNil
