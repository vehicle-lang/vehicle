{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Loss.TypeSystem () where

import Control.Monad.Reader (ReaderT, ask, local, runReaderT)
import Control.Monad.State (StateT, evalStateT, get, put, runStateT)
import Control.Monad.Trans (lift)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Proxy (Proxy (..))
import Data.Text (pack)
import Vehicle.Backend.ITP.Core (ComparisonType (..), decideIfPointwiseOrReductionComparison)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Bidirectional (checkDeclType, checkNetworkTypes)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class (getDeclType, prependMissingFreeVarImplicitArgs)
import Vehicle.Compile.Type.System
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Interface.Type
import Vehicle.Data.Builtin.Loss
import Vehicle.Data.Builtin.Loss.Type ()
import Vehicle.Data.Builtin.Standard
  ( Builtin (..),
    BuiltinConstructor (..),
    BuiltinFunction (..),
    BuiltinType (..),
  )
import Vehicle.Data.Code.Interface.Args (IfArgs (..), IsArgs (..), StackTensorArgs (..))
import Vehicle.Data.Code.Interface.Patterns
import Vehicle.Data.DifferentiableLogic (TensorDifferentiableLogicField (..))
import Vehicle.Data.Variable.Bound.Level (dbLevelToIndex)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))
import Vehicle.Libraries.Stdlib (differentiableTensorLogicIdent)
import Prelude hiding (iterate, pi)

--------------------------------------------------------------------------------
-- Type system
--------------------------------------------------------------------------------

instance (TypableBuiltin (LossBuiltin mode), KnownLossMode mode) => TypeSystem (LossBuiltin mode) where
  convertExpr = convertLossExpr
  convertRecord = convertLossRecord
  restrictPropertyType _ = return
  checkParameter = checkParameterDecl
  checkDataset = checkDatasetDecl
  checkNetwork = checkNetworkDecl
  restrictRecordAnnotatedAsTensor = restrictDecidabilityRecordAnnotatedAsTensor
  subtypingSystem = Nothing
  additionalChecksAfterTyping = return
  generateAdditionalDeclarations _ _ = []
  additionalConstraintSystem = Nothing

  -- Every `Real` in a record field becomes `Real ?g` (and every `Bool` a hole),
  -- so records become polymorphic in the gradients (and proposition types) of
  -- their fields.
  generaliseRecordDefinitions _ = True

--------------------------------------------------------------------------------
-- Resources
--------------------------------------------------------------------------------

-- | Checks the type of a parameter, and that it is valid for a parameter.
checkParameterDecl ::
  (MonadTypeChecker (LossBuiltin mode) m, TypeSystem (LossBuiltin mode)) =>
  DefParameterInfo (ScopedExpr Builtin) ->
  m (DefParameterInfo (CheckingExpr (LossBuiltin mode)))
checkParameterDecl info = do
  let declSort = RestrictedParameter (defParameterSort info)
  let declProv = (defParameterIdentifier info, defParameterProvenance info)
  checkedType <- checkLossResourceType ValidParamType declSort declProv (defParameterType info)
  return info {defParameterType = checkedType}

-- | Checks the type of a dataset, and that it is valid for a dataset.
checkDatasetDecl ::
  (MonadTypeChecker (LossBuiltin mode) m, TypeSystem (LossBuiltin mode)) =>
  DefDatasetInfo (ScopedExpr Builtin) ->
  m (DefDatasetInfo (CheckingExpr (LossBuiltin mode)))
checkDatasetDecl info = do
  let declProv = (defDatasetIdentifier info, defDatasetProvenance info)
  checkedType <- checkLossResourceType ValidDatasetType RestrictedDataset declProv (defDatasetType info)
  return info {defDatasetType = checkedType}

-- | Checks the types of the inputs and output of a network.
checkNetworkDecl ::
  (MonadTypeChecker (LossBuiltin mode) m, TypeSystem (LossBuiltin mode), KnownLossMode mode) =>
  DefNetworkInfo (ScopedExpr Builtin) ->
  m (DefNetworkInfo (CheckingExpr (LossBuiltin mode)))
checkNetworkDecl info = do
  let declProv = (defNetworkIdentifier info, defNetworkProvenance info)
  checkNetworkWithoutCodings info $
    checkLossNetworkTypes declProv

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
  (MonadTypeChecker (LossBuiltin mode) m, TypeSystem (LossBuiltin mode)) =>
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

-- | Checks the types of a network, which is polymorphic in the gradients of
-- its input. In train mode, where we differentiate with respect to the
-- weights of the network, its output always has gradients. In search mode,
-- where we differentiate with respect to the quantified variables, its output
-- has the maximum of the gradients of its input.
--
-- The types are the standard ones, beneath an implicit type parameter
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
checkLossNetworkTypes ::
  forall m mode.
  (MonadTypeChecker (LossBuiltin mode) m, TypeSystem (LossBuiltin mode), KnownLossMode mode) =>
  DeclProvenance ->
  NonEmpty (ScopedExpr Builtin) ->
  ScopedExpr Builtin ->
  m (NetworkTypes (CheckingType (LossBuiltin mode)))
checkLossNetworkTypes (ident, p) inputTypes outputType = do
  -- The i-th gradient of the input is first the free variable with index i,
  -- which is reindexed once the number of gradients, and hence of type
  -- parameters, is known.
  (inputTypes', numGradients) <- flip runStateT 0 $ traverse (convertWith inputGradient . weakenMetas) inputTypes
  let (typeParameters, outputGradient) = gradientBinders numGradients
  let numTypeParameters = length typeParameters
  let inputGradientIndex i = Ix (numTypeParameters - 1 - unIx i)
  let inputTypes'' = fmap (substituteDB 0 (Left . inputGradientIndex)) inputTypes'
  outputType' <- flip evalStateT 0 $ convertWith (\d p' -> return $ outputGradient (Lv numTypeParameters + d) p') (weakenMetas outputType)
  checkNetworkTypes ident typeParameters inputTypes'' outputType'
  where
    -- A fresh gradient of the input, at the provided depth beneath the input.
    inputGradient :: Lv -> Provenance -> StateT Int m (UncheckedExpr (LossBuiltin mode))
    inputGradient depth p' = do
      i <- get
      put (i + 1)
      return $ BoundVar p' (Ix (unLv depth + i))

    -- The type parameters of a network with the provided number of input
    -- gradients, and the gradient of its output at the provided depth (counted
    -- from the outermost binder).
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
