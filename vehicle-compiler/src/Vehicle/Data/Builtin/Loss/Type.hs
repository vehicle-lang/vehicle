{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Loss.Type
  ( typeLossBuiltin,
  )
where

import Control.Monad.Reader (ReaderT, ask, local, runReaderT)
import Control.Monad.State (StateT, evalStateT, get, put, runStateT)
import Control.Monad.Trans (lift)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Proxy (Proxy (..))
import Data.Text (pack)
import Vehicle.Backend.ITP.Core (ComparisonType (..), decideIfPointwiseOrReductionComparison)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Bidirectional (checkDeclType)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class (getDeclType, prependMissingFreeVarImplicitArgs)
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
import Vehicle.Data.Variable.Bound.Level (dbLevelToIndex)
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

instance (TypableBuiltin (LossBuiltin mode), KnownLossMode mode) => HasTypeSystem (LossBuiltin mode) where
  convertExpr = convertLossExpr
  convertRecord = convertLossRecord
  restrictPropertyType _ t = return t
  checkParameter info = traverse (checkLossResourceType ValidParamType (RestrictedParameter (defParameterSort info)) (defParameterIdentifier info, defParameterProvenance info)) info
  checkDataset info = traverse (checkLossResourceType ValidDatasetType RestrictedDataset (defDatasetIdentifier info, defDatasetProvenance info)) info
  checkNetwork info = checkNetworkWithoutEncoding (checkLossNetworkType (defNetworkIdentifier info, defNetworkProvenance info)) info
  restrictRecordAnnotatedAsTensor = restrictDecidabilityRecordAnnotatedAsTensor
  subtyping = Nothing
  additionalChecksAfterTyping = return
  auxiliaryDeclarations _ _ = []
  auxiliaryConstraints = Nothing

  -- Every `Real` in a record field becomes `Real ?g` (and every `Bool` a hole),
  -- so records become polymorphic in the gradients (and proposition types) of
  -- their fields.
  generaliseRecordDefinitions _ = True

-- | Converts the builtins of an expression. Every `Real` is given a hole for
-- its gradient, and every `Bool` (a proposition, which is translated either to
-- a `Bool` or to a loss value depending on whether it has gradients) is
-- replaced by a hole, both to be inferred.
convertLossExpr ::
  (MonadTypeChecker (LossBuiltin mode) m) =>
  ScopedExpr Builtin ->
  m (UncheckedExpr (LossBuiltin mode))
convertLossExpr expr = do
  convertedExpr <- convertLossBuiltins id (return . lossHole) lossHole (weakenMetas expr)
  prependMissingFreeVarImplicitArgs convertedExpr

-- | Converts the builtins of a record declaration, as `convertLossExpr`. The
-- exception is the record declaration of a DifferentiableLogic, whose
-- operations we know will only be applied to places with gradient information,
-- and therefore the `Real`s in its fields are given `WithGradients`, apart
-- from those of its truthity and falsity elements, which are given
-- `WithoutGradients`.
convertLossRecord ::
  (MonadTypeChecker (LossBuiltin mode) m) =>
  DefRecordInfo (ScopedExpr Builtin) ->
  m (DefRecordInfo (UncheckedExpr (LossBuiltin mode)))
convertLossRecord info
  | defRecordIdentifier info == differentiableTensorLogicIdent = do
      telescope <- traverse (traverse convertLossExpr) (defRecordParameters info)
      fields <- traverse convertField (defRecordFields info)
      return info {defRecordParameters = telescope, defRecordFields = fields}
  | otherwise = traverse convertLossExpr info
  where
    convertField (fieldName, fieldType) = do
      let isElement = nameOf fieldName `elem` ([nameOf TruthityElement, nameOf FalsityElement] :: [Name])
      let gradient = LossBuiltinConstructor (if isElement then WithoutGradients else WithGradients)
      convertedType <- convertLossBuiltins id (\p -> return $ Builtin p gradient) lossHole (weakenMetas fieldType)
      fieldType' <- prependMissingFreeVarImplicitArgs convertedType
      return (fieldName, fieldType')

lossHole :: Provenance -> UncheckedExpr (LossBuiltin mode)
lossHole p = Hole p "_"

-- | Converts the builtins of an expression to those of the loss type system,
-- taking the gradient argument of each `Real` and the type of each `Bool`
-- from the provided functions. The traversal of the scope of each binder is
-- wrapped in the provided function.
convertLossBuiltins ::
  forall n mode.
  (Monad n) =>
  (forall a. n a -> n a) ->
  (Provenance -> n (UncheckedExpr (LossBuiltin mode))) ->
  (Provenance -> UncheckedExpr (LossBuiltin mode)) ->
  UncheckedExpr Builtin ->
  n (UncheckedExpr (LossBuiltin mode))
convertLossBuiltins underBinder mkRatTypeArg mkBoolTypeExpr =
  traverseBuiltinsUnderBindersM (const underBinder) convertLossBuiltin
  where
    convertLossBuiltin :: BuiltinUpdate n Name MetaID Builtin (LossBuiltin mode)
    convertLossBuiltin p b args =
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
          RatType -> do
            gradient <- mkRatTypeArg p
            return $ normAppList (Builtin p $ StandardBuiltinType t) [explicitIrrelevant gradient]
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

-- | Checks the type of a dataset or parameter, and that it is valid for the
-- resource, which fixes the gradients of its `Real`s.
checkLossResourceType ::
  forall m mode.
  (MonadTypeChecker (LossBuiltin mode) m, HasTypeSystem (LossBuiltin mode)) =>
  LossBuiltinTypeClass ->
  RestrictedDecl ->
  DeclProvenance ->
  ScopedExpr Builtin ->
  m (CheckingType (LossBuiltin mode))
checkLossResourceType validType declSort (ident, p) uncheckedType = do
  -- The gradients of the `Real`s are left to be inferred, and a `Bool` is
  -- data supplied from outside rather than a proposition, so it stays a
  -- `Bool`.
  convertedType <- convertLossBuiltins id (return . lossHole) lossBoolType (weakenMetas uncheckedType)
  checkedType <- checkDeclType ident =<< prependMissingFreeVarImplicitArgs convertedType

  freeEnv <- getFreeCtx (Proxy @(LossBuiltin mode))
  let expr = App (Builtin p (LossBuiltinTypeClass validType)) [explicit checkedType]
  let origin = freshInstanceOrigin $ InstanceTypeRestrictionOrigin $ TypeRestrictionOrigin freeEnv (ident, provenanceOf checkedType) (Left declSort) checkedType
  _ <- createFreshInstanceConstraint False mempty p origin Irrelevant expr
  return checkedType

-- | Checks the type of a network, which is polymorphic in the gradients of
-- its input. In train mode, where we differentiate with respect to the
-- weights of the network, its output always has gradients. In search mode,
-- where we differentiate with respect to the quantified variables, its output
-- has the maximum of the gradients of its input.
--
-- The type is the standard type of the network prefixed by an implicit binder
-- `{gi : Gradient}` for each gradient in its input, so that e.g. the fields of
-- a record of inputs may have different gradients. The gradients are both
-- those of the `Real`s that occur in the type, and those that the declarations
-- it refers to (e.g. type synonyms and records) have been generalised over.
-- Each gradient in its output is `WithGradients` in train mode. In search mode
-- it is the maximum of those of the input, which is computed by a chain of
-- `MaxGradients` instance arguments:
--
-- > {g1 g2 g3 : Gradient} -> {m1 : Gradient} -> {{MaxGradients g1 g2 m1}} ->
-- >   {m2 : Gradient} -> {{MaxGradients m1 g3 m2}} -> Input g1 g2 g3 -> Output m2
checkLossNetworkType ::
  forall m mode.
  (MonadTypeChecker (LossBuiltin mode) m, HasTypeSystem (LossBuiltin mode), KnownLossMode mode) =>
  DeclProvenance ->
  ScopedExpr Builtin ->
  m (CheckingType (LossBuiltin mode))
checkLossNetworkType (ident, p) uncheckedType = case weakenMetas uncheckedType of
  Pi piProv inputBinder outputType -> do
    -- The i-th gradient of the input is first the free variable with index i,
    -- which is reindexed once the number of gradients, and hence of binders
    -- preceding the input, is known.
    (inputBinder', numGradients) <- flip runStateT 0 $ traverse (convertWith inputGradient) inputBinder
    let (prefixBinders, outputGradient) = gradientBinders numGradients
    let numPrefixBinders = length prefixBinders
    let inputGradientIndex i = Ix (numPrefixBinders - 1 - unIx i)
    let inputBinder'' = fmap (substituteDB 0 (Left . inputGradientIndex)) inputBinder'
    -- The output lies beneath the prefix binders and the binder of the input.
    let outputDepth = Lv (numPrefixBinders + 1)
    outputType' <- flip evalStateT 0 $ convertWith (\d p' -> return $ outputGradient (outputDepth + d) p') outputType
    let networkType = foldr (Pi p) (Pi piProv inputBinder'' outputType') prefixBinders
    checkDeclType ident networkType
  _ -> developerError $ "The type of the network" <+> quotePretty ident <+> "is not syntactically a function type"
  where
    -- A fresh gradient of the input, at the provided depth beneath the input.
    inputGradient :: Lv -> Provenance -> StateT Int m (UncheckedExpr (LossBuiltin mode))
    inputGradient depth p' = do
      i <- get
      put (i + 1)
      return $ BoundVar p' (Ix (unLv depth + i))

    -- The binders that precede the input of a network with the provided
    -- number of input gradients, and the gradient of its output at the provided
    -- depth (counted from the outermost binder).
    gradientBinders :: Int -> ([UncheckedBinder (LossBuiltin mode)], Lv -> Provenance -> UncheckedExpr (LossBuiltin mode))
    gradientBinders n = (inputGradientBinders <> maxBinders, outputGradient)
      where
        inputGradientBinders = [gradientBinder ("g" <> pack (show i)) | i <- [1 .. n]]

        -- In search mode, for 1 <= j < n, the binder of `mj` is at level
        -- n + 2(j-1), followed by that of the instance `MaxGradients m(j-1) g(j+1) mj`,
        -- where `m0` is `g1`.
        maxBinders = case lossModeVal (Proxy @mode) of
          Train -> []
          Search -> concat [maxBinder j | j <- [1 .. n - 1]]

        maxBinder j =
          let mjLevel = Lv (n + 2 * (j - 1))
              -- The instance lies beneath the binder of `mj`.
              var lvl = BoundVar p (dbLevelToIndex (mjLevel + 1) lvl)
              constraint = App (Builtin p (LossBuiltinTypeClass MaxGradients)) (explicit <$> var (maxLevel (j - 1)) :| [var (Lv j), var mjLevel])
           in [gradientBinder ("m" <> pack (show j)), Binder (BinderDisplayForm OnlyType True) (Instance True) Irrelevant constraint]

        -- The level of `mj`, where `m0` is `g1`.
        maxLevel j
          | j == 0 = Lv 0
          | otherwise = Lv (n + 2 * (j - 1))

        outputGradient depth p' = case lossModeVal (Proxy @mode) of
          Train -> Builtin p' (LossBuiltinConstructor WithGradients)
          Search
            | n == 0 -> Builtin p' (LossBuiltinConstructor WithoutGradients)
            | otherwise -> BoundVar p' (dbLevelToIndex depth (maxLevel (n - 1)))

    gradientBinder :: Name -> UncheckedBinder (LossBuiltin mode)
    gradientBinder name = Binder (BinderDisplayForm (NameAndType name p) True) (Implicit True) Irrelevant (Builtin p (LossBuiltinType GradientType))

    -- Converts the builtins of part of the type of the network, where the
    -- provided function gives each gradient at the depth beneath that part.
    convertWith ::
      (Lv -> Provenance -> StateT Int m (UncheckedExpr (LossBuiltin mode))) ->
      UncheckedExpr Builtin ->
      StateT Int m (UncheckedExpr (LossBuiltin mode))
    convertWith mkGradient expr = flip runReaderT 0 $ do
      let gradient p' = ask >>= \depth -> lift (mkGradient depth p')
      convertedExpr <- convertLossBuiltins (local (+ 1)) gradient lossBoolType expr
      traverseFreeVarsM (const (local (+ 1))) (supplyGradientArgs gradient) convertedExpr

    -- Supplies the gradients that the declaration has been generalised over,
    -- which are its leading implicit binders that were inserted by the
    -- compiler and that are of type `Gradient`.
    supplyGradientArgs ::
      (Provenance -> ReaderT Lv (StateT Int m) (UncheckedExpr (LossBuiltin mode))) ->
      FreeVarUpdate (ReaderT Lv (StateT Int m)) Name MetaID (LossBuiltin mode)
    supplyGradientArgs gradient recurse p' freeIdent args = do
      declType <- lift $ lift $ getDeclType (Proxy @(LossBuiltin mode)) freeIdent
      args' <- traverse (traverse recurse) args
      gradientArgs <- traverse (\binder -> Arg (visibilityOf binder) (relevanceOf binder) <$> gradient p') (generalisedGradientBinders declType)
      return $ normAppList (FreeVar p' freeIdent) (gradientArgs <> args')

    generalisedGradientBinders :: CheckingType (LossBuiltin mode) -> [CheckingBinder (LossBuiltin mode)]
    generalisedGradientBinders = \case
      Pi _ binder result
        | wasInsertedByCompiler binder && isImplicit binder && isGradientType (typeOf binder) ->
            binder : generalisedGradientBinders result
      _ -> []

    isGradientType :: CheckingType (LossBuiltin mode) -> Bool
    isGradientType = \case
      Builtin _ (LossBuiltinType GradientType) -> True
      _ -> False

-- | The type of a `Bool` in a resource, which is data supplied from outside
-- rather than a proposition, and so stays a `Bool`.
lossBoolType :: Provenance -> UncheckedExpr (LossBuiltin mode)
lossBoolType p = Builtin p (StandardBuiltinType BoolType)

restrictDecidabilityRecordAnnotatedAsTensor ::
  forall m mode.
  (MonadTypeChecker (LossBuiltin mode) m) =>
  DeclProvenance ->
  [GenericRecordField (CheckingType (LossBuiltin mode))] ->
  m ()
restrictDecidabilityRecordAnnotatedAsTensor (_ident, _p) _fields =
  return ()
