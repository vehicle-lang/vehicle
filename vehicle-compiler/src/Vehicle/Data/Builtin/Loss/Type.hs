{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Loss.Type
  ( typeLossBuiltin,
  )
where

import Control.Monad (foldM, void)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Proxy (Proxy (..))
import Vehicle.Backend.ITP.Core (ComparisonType (..), decideIfPointwiseOrReductionComparison)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class (getDecl, prependMissingFreeVarImplicitArgs)
import Vehicle.Compile.Type.System
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Interface.Type
import Vehicle.Data.Builtin.Loss
import Vehicle.Data.Builtin.Standard
  ( Builtin (..),
    BuiltinConstructor (..),
    BuiltinFunction (..),
    BuiltinType (..),
  )
import Vehicle.Data.Code.DSL
import Vehicle.Data.Code.Interface.Args (IfArgs (..), IsArgs (..), StackTensorArgs (..))
import Vehicle.Data.Code.Interface.Patterns
import Vehicle.Data.DSL
import Vehicle.Data.DifferentiableLogic (TensorDifferentiableLogicField (..))
import Vehicle.Data.Variable.Bound.Context.Generic (BoundCtx)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))
import Vehicle.Libraries.Stdlib (differentiableTensorLogicIdent)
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
  ValidNetworkGradients -> tGradient ~> tGradient ~> type0
  ValidNetworkIOType -> tGradient ~> type0 ~> type0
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

--------------------------------------------------------------------------------
-- TypeSystem
--------------------------------------------------------------------------------

instance (TypableBuiltin (LossBuiltin mode)) => HasTypeSystem (LossBuiltin mode) where
  convertFromStandardBuiltins x = prependMissingFreeVarImplicitArgs =<< convertToLossBuiltins x
  restrictDeclType = restrictDecidabilityDeclType
  restrictRecordAnnotatedAsTensor = restrictDecidabilityRecordAnnotatedAsTensor
  subtyping = Nothing
  additionalChecksAfterTyping = return
  auxiliaryDeclarations _ _ = []
  auxiliaryConstraints = Nothing

  -- Every `Real` in a record field becomes `Real ?g` (and every `Bool` a hole),
  -- so records become polymorphic in the gradients (and proposition types) of
  -- their fields.
  generaliseRecordDefinitions _ = True

convertToLossBuiltins ::
  forall m mode.
  (MonadTypeChecker (LossBuiltin mode) m) =>
  ScopedDecl Builtin ->
  m (UncheckedDecl (LossBuiltin mode))
convertToLossBuiltins uncheckedDecl = do
  let decl = fmap weakenMetas uncheckedDecl

  -- General all occurrences of the type `Real` get replaced with `Real ?` with a hole
  -- for the gradient information to be inferred.
  let mkRealTypeArg = (`Hole` "_")

  -- A `Bool` is a proposition, which is translated either to a `Bool` or to a loss value
  -- depending on whether it has gradients, so the type is left to be inferred.
  let mkPropositionType = (`Hole` "_")

  case decl of
    -- The exception is the record declaration of a DifferentiableLogic whose operations we know
    -- will only be applied to places with gradient information and therefore `Real` is
    -- replaced with `Real WithGradients` and `Real WithoutGradients` otherwise.
    DefRecord info@(DefRecordInfo _ _ _ telescope fields _) | identifierOf decl == differentiableTensorLogicIdent -> do
      let mkRealTypeArgWithGradients p' = Builtin p' (LossBuiltinConstructor WithGradients)
      let mkRealTypeArgWithoutGradients p' = Builtin p' (LossBuiltinConstructor WithoutGradients)
      telescope' <- traverse (traverse (updateBuiltins mkRealTypeArg mkPropositionType)) telescope

      let updateField (fieldName, fieldType) = do
            let isElement = nameOf fieldName `elem` ([nameOf TruthityElement, nameOf FalsityElement] :: [Name])
            let mkArgFn = if isElement then mkRealTypeArgWithoutGradients else mkRealTypeArgWithGradients
            fieldType' <- updateBuiltins mkArgFn mkPropositionType fieldType
            return (fieldName, fieldType')

      fields' <- traverse updateField fields
      return $ DefRecord info {defRecordParameters = telescope', defRecordFields = fields'}
    -- In a resource a `Bool` is data supplied from outside rather than a proposition, so it stays
    -- a `Bool`.
    _ | isExternalResourceDecl decl -> do
      let mkBoolType p' = Builtin p' (StandardBuiltinType BoolType)
      traverse (updateBuiltins mkRealTypeArg mkBoolType) decl
    _ -> traverse (updateBuiltins mkRealTypeArg mkPropositionType) decl
  where
    updateBuiltins ::
      (Provenance -> UncheckedExpr (LossBuiltin mode)) ->
      (Provenance -> UncheckedExpr (LossBuiltin mode)) ->
      UncheckedExpr Builtin ->
      m (UncheckedExpr (LossBuiltin mode))
    updateBuiltins mkRealTypeArg mkBoolTypeExpr = traverseBuiltinsM (updateBuiltin mkRealTypeArg mkBoolTypeExpr)

    updateBuiltin ::
      (Provenance -> UncheckedExpr (LossBuiltin mode)) ->
      (Provenance -> UncheckedExpr (LossBuiltin mode)) ->
      BuiltinUpdate m Name MetaID Builtin (LossBuiltin mode)
    updateBuiltin mkRatTypeArg mkBoolTypeExpr p b args =
      case b of
        BuiltinFunction f -> do
          case f of
            -- Convert to type-classes for resolution
            Not -> convertTo 1 (LossBuiltinTypeClassOp NotTCOp)
            And -> convertTo 3 (LossBuiltinTypeClassOp AndTCOp)
            Or -> convertTo 3 (LossBuiltinTypeClassOp OrTCOp)
            Implies -> convertTo 3 (LossBuiltinTypeClassOp ImpliesTCOp)
            CompareRatTensor op -> case decideIfPointwiseOrReductionComparison args of
              -- This is a hack as in order to implement this properly we need
              -- to equip the `reduce` operations with the dimensions to reduce so that
              -- we can define the correct general instance.
              Reduced rArgs -> return $ normAppList (Builtin p (LossBuiltinTypeClassOp $ CompareRatTensorReducedTCOp op)) (prependHoles 3 rArgs)
              Pointwise pArgs -> return $ normAppList (Builtin p (LossBuiltinTypeClassOp $ CompareRatTensorPointwiseTCOp op)) (prependHoles 3 pArgs)
            ReduceAndTensor -> convertTo 1 (LossBuiltinTypeClassOp ReduceAndTCOp)
            ReduceOrTensor -> convertTo 1 (LossBuiltinTypeClassOp ReduceOrTCOp)
            QuantifyRatTensor Exists _ -> convertTo 1 (LossBuiltinTypeClassOp ExistsTCOp)
            Neg NegRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            Add AddRatTensor -> convertTo 3 (StandardBuiltinFunction f)
            Sub SubRatTensor -> convertTo 3 (StandardBuiltinFunction f)
            Mul MulRatTensor -> convertTo 3 (StandardBuiltinFunction f)
            Div DivRatTensor -> convertTo 3 (StandardBuiltinFunction f)
            Min MinRatTensor -> convertTo 3 (StandardBuiltinFunction f)
            Max MaxRatTensor -> convertTo 3 (StandardBuiltinFunction f)
            Pow PowRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            Exp ExpRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            Log LogRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            ReduceAddRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            ReduceMulRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            ReduceMinRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            ReduceMaxRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            WhereTensor -> convertTo 1 (StandardBuiltinFunction f)
            SearchRatTensor -> convertTo 1 (StandardBuiltinFunction f)
            -- Polymorphic functions that may need to specialised to Rat
            If -> case getExpr accessSpine args of
              Just (IfArgs (ITensorType IRatTypeWithGradients dims) c x y) ->
                return $
                  normAppList
                    (Builtin p (LossBuiltinTypeClassOp IfRatTensorTCOp))
                    [explicitIrrelevant dims, explicit c, explicit x, explicit y]
              _ -> convertTo 1 (LossBuiltinTypeClassOp IfNonRatTensorTCOp)
            StackTensor -> case getExpr accessSpine args of
              -- Only rational stacks carry gradients, and the arity replaces the element type.
              Just (StackTensorArgs elementType d ds xs)
                | isRatType elementType ->
                    return $
                      normAppList (Builtin p (LossBuiltinFunction StackRatTensor)) $
                        implicit (arityOf xs) : implicit d : implicit ds : fmap explicit xs
              _ -> sameFunction f
            -- Nothing needs to change
            Add AddNat -> sameFunction f
            Mul MulNat -> sameFunction f
            FoldList -> sameFunction f
            MapList -> sameFunction f
            ReverseList -> sameFunction f
            Case {} -> developerError "Case expressions are not yet supported after type checking"
            EnumToIndex {} -> sameFunction f
            EnumFromIndex {} -> sameFunction f
            AppendList -> sameFunction f
            Iterate -> sameFunction f
            Transpose -> sameFunction f
            MapTensor -> sameFunction f
            AtTensor -> sameFunction f
            ConstTensor -> sameFunction f
            ForeachTensor -> sameFunction f
            ForeachVector -> sameFunction f
            AtVector -> sameFunction f
            CompareIndex {} -> sameFunction f
            CompareNat {} -> sameFunction f
            -- Should have been eliminated
            QuantifyRatTensor Forall _ -> developerError "`forall`s should have been eliminated"
            QuantifyRecord {} -> developerError "quantifiers should have been eliminated"
            QuantifyFiniteTensor {} -> developerError "quantifiers over finite types should have been expanded"
        BuiltinConstructor c -> return $ case c of
          BoolTensorLiteral {} -> castWith FromBoolTensorTC (sameConstructor c)
          _ -> sameConstructor c
        BuiltinType t -> case t of
          RatType -> return $ normAppList (Builtin p $ StandardBuiltinType t) [explicitIrrelevant (mkRatTypeArg p)]
          BoolType -> return $ mkBoolTypeExpr p
          _ -> return $ normAppList (Builtin p $ StandardBuiltinType t) args
        DerivedFunction {} -> developerError $ "Derived builtin" <+> quotePretty b <+> "should have been unfolded"
        _ -> monomorphisationError b args
      where
        -- Nothing changes
        sameFunction f = return $ normAppList (Builtin p (StandardBuiltinFunction f)) args
        sameConstructor c = normAppList (Builtin p $ StandardBuiltinConstructor c) args

        arityOf elements = Builtin p (StandardBuiltinConstructor (NatLiteral (length elements)))

        -- `Real` has already been given its gradient argument by the time the stack is reached.
        isRatType = \case
          Builtin _ (StandardBuiltinType RatType) -> True
          App (Builtin _ (StandardBuiltinType RatType)) _ -> True
          _ -> False

        -- Apply a cast
        prependHoles n xs = replicate n (implicit $ Hole p "_") <> xs
        castWith f original = normAppList (Builtin p $ LossBuiltinTypeClassOp f) [explicit original]
        convertTo n f = return $ normAppList (Builtin p f) (prependHoles n args)

restrictDecidabilityDeclType ::
  forall m mode.
  (MonadTypeChecker (LossBuiltin mode) m, TypableBuiltin (LossBuiltin mode)) =>
  RestrictedDecl ->
  DeclProvenance ->
  CheckingType (LossBuiltin mode) ->
  m (CheckingType (LossBuiltin mode))
restrictDecidabilityDeclType declSort (ident, p) declType = do
  freeEnv <- getFreeCtx (Proxy @(LossBuiltin mode))
  let origin = freshInstanceOrigin $ InstanceTypeRestrictionOrigin $ TypeRestrictionOrigin freeEnv (ident, provenanceOf declType) (Left declSort) declType
  let addConstraint ctx tc args = do
        let expr = App (Builtin p (LossBuiltinTypeClass tc)) (fmap explicit args)
        void $ createFreshInstanceConstraint False ctx p origin Irrelevant expr

  case declSort of
    RestrictedNetwork -> restrictLossNetworkType p addConstraint declType
    RestrictedDataset -> addConstraint mempty ValidDatasetType (declType :| [])
    RestrictedParameter {} -> addConstraint mempty ValidParamType (declType :| [])
    RestrictedProperty -> return ()

  return declType

-- | Restricts the type of a network. The input of a network is either a tensor
-- or, for a network with several inputs, a record whose fields are tensors
-- (`@tensor` records have already been erased). Its output is a tensor, as
-- networks with several outputs are rejected before type-checking. The fields
-- of the input may have different gradients, in which case the gradient of the
-- input as a whole is the maximum of them, and the gradient of the output is
-- determined from it by `ValidNetworkGradients`, which depends on the loss mode.
restrictLossNetworkType ::
  forall m mode.
  (MonadTypeChecker (LossBuiltin mode) m, TypableBuiltin (LossBuiltin mode)) =>
  Provenance ->
  (BoundCtx (CheckingType (LossBuiltin mode)) -> LossBuiltinTypeClass -> NonEmpty (CheckingExpr (LossBuiltin mode)) -> m ()) ->
  CheckingType (LossBuiltin mode) ->
  m ()
restrictLossNetworkType p addConstraint declType = case declType of
  Pi _ binder outputType -> do
    inputComponents <- components (typeOf binder)
    inputGradients <- traverse componentGradient inputComponents
    inputGradient <- foldM maxGradient (NonEmpty.head inputGradients) (NonEmpty.tail inputGradients)
    outputGradient <- freshGradient
    addConstraint mempty ValidNetworkGradients (inputGradient :| [outputGradient])
    -- The output type is in the scope of the input (although it cannot depend on it).
    addConstraint [binder] ValidNetworkIOType (outputGradient :| [outputType])
  _ -> developerError "Network type should have been checked to be a function by the standard type system"
  where
    freshGradient :: m (CheckingExpr (LossBuiltin mode))
    freshGradient = freshMetaExpr p (Builtin p (LossBuiltinType GradientType)) Irrelevant mempty

    componentGradient :: CheckingType (LossBuiltin mode) -> m (CheckingExpr (LossBuiltin mode))
    componentGradient component = do
      g <- freshGradient
      addConstraint mempty ValidNetworkIOType (g :| [component])
      return g

    maxGradient :: CheckingExpr (LossBuiltin mode) -> CheckingExpr (LossBuiltin mode) -> m (CheckingExpr (LossBuiltin mode))
    maxGradient g1 g2 = do
      g3 <- freshGradient
      addConstraint mempty MaxGradients (g1 :| [g2, g3])
      return g3

    -- The tensors that make up the input of the network.
    components :: CheckingType (LossBuiltin mode) -> m (NonEmpty (CheckingType (LossBuiltin mode)))
    components typ = case toHead typ of
      (FreeVar _ recordIdent, typeArgs) -> do
        decl <- getDecl (Proxy @(LossBuiltin mode)) recordIdent
        case decl of
          DefRecord (DefRecordInfo _ _ _ telescope fields _)
            | length telescope == length typeArgs,
              Just nonEmptyFields <- NonEmpty.nonEmpty fields -> do
                -- The types of the fields may refer to the record's type parameters,
                -- which are substituted simultaneously as the arguments may refer to
                -- variables bound outside the record type.
                let args = reverse (fmap argExpr typeArgs)
                let substParam i = maybe (Left (i - Ix (length args))) Right (args !!? unIx i)
                let instantiate fieldType = substituteDB 0 substParam (weakenMetas fieldType)
                return $ fmap (instantiate . snd) nonEmptyFields
            | otherwise -> developerError $ "Malformed record type" <+> quotePretty recordIdent
          -- A type synonym, which is unfolded.
          DefFunction DefFunctionInfo {defFunctionBody = body} -> components (substArgs (weakenMetas body) typeArgs)
          DefPostulate {} -> unexpectedType recordIdent
          DefNetwork {} -> unexpectedType recordIdent
          DefDataset {} -> unexpectedType recordIdent
          DefParameter {} -> unexpectedType recordIdent
          DefEnum {} -> unexpectedType recordIdent
      _ -> return (typ :| [])

    unexpectedType :: Identifier -> m a
    unexpectedType ident = developerError $ "Unexpected type of network input" <+> quotePretty ident

restrictDecidabilityRecordAnnotatedAsTensor ::
  forall m mode.
  (MonadTypeChecker (LossBuiltin mode) m) =>
  DeclProvenance ->
  [GenericRecordField (CheckingType (LossBuiltin mode))] ->
  m ()
restrictDecidabilityRecordAnnotatedAsTensor (_ident, _p) _fields =
  return ()
