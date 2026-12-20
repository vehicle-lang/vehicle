{- HLINT ignore "Use fewer imports" -}
module Vehicle.Backend.Solver.UserVariableElimination
  ( eliminateExists,
    eliminateExistless,
    compileBoolExpr,
  )
where

import Control.Applicative (Applicative (..))
import Control.Monad (forM, forM_)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadReader (..), asks)
import Control.Monad.State (MonadState (..), gets, modify)
import Control.Monad.Trans.Writer.CPS (runWriterT)
import Control.Monad.Writer.Class (MonadWriter (..))
-- Needed as Applicative is exported by Prelude in GHC 9.6 and above.

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map qualified as Map
import Data.Map.Ordered qualified as OMap
import Data.Set (Set)
import Data.Text (Text)
import Vehicle.Backend.Solver.UserVariableElimination.Core
import Vehicle.Backend.Solver.UserVariableElimination.EliminateExists (eliminateQuantifiedVariable)
import Vehicle.Backend.Solver.UserVariableElimination.LinearExpr (LinearityError (..), compileLinearAssertion)
import Vehicle.Backend.Solver.UserVariableElimination.PurifyAssertion (purifyAssertion)
import Vehicle.Compile.Constants.Rational
import Vehicle.Compile.Erase.TensorRecords (getQuantifiedVariableRepresentation)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core (lookupNetworkInfo)
import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Simplify (simplifyDims, simplifyTensor)
import Vehicle.Compile.Normalise.Simplify.If (unfoldIf)
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Normalise.Unblock (OperationUnblockingFunction, TypeUnblockingFunction, UnblockingActions (..), lowerNot, unblockSliceVariable)
import Vehicle.Compile.Normalise.Unblock qualified as Unblocking
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly, prettyVerbose)
import Vehicle.Compile.Resource
import Vehicle.Compile.Variable (createUserVar)
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.BooleanExpr (IfTree, elimIfTree)
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.MaybeTrivial
import Vehicle.Data.Tensor (TensorShape, shapeOf)
import Vehicle.Data.Variable.Bound.Context.Name (getNameContext, prettyFriendlyInCtx)
import Vehicle.Data.Variable.Bound.Level
import Vehicle.Verify.Core
import Vehicle.Verify.QueryFormat (QueryFormat (..), QueryFormatID, supportsStrictInequalities)
import Prelude hiding (Applicative (..))

eliminateExists ::
  (MonadQueryStructure m) =>
  QuantifyRatTensorArgs (Thunk Builtin) (Closure Builtin) ->
  m CompiledBoolExpr
eliminateExists (QuantifyRatTensorArgs _pDims _bDims binder closure domain) = do
  let varName = getBinderName binder
  let subpassDoc = "elimination of existential quantifier over" <+> quotePretty varName
  logCompilerSection2 MidDetail subpassDoc $ do
    -- Get the shape and name of the quantified variable
    namedCtx <- getNameContext
    propertyProv <- asks propertyProvenance
    userVarShapeValue <- createUserVar propertyProv namedCtx binder
    maybeShape <- getDims userVarShapeValue
    userVarShape <- case maybeShape of
      Just shape -> return shape
      _ -> throwError [VariableSizeTensorQuantification propertyProv namedCtx binder userVarShapeValue]

    -- Update the global context, remembering whether the variable was
    -- originally a record so that it can be described as such.
    let userVarRep = getQuantifiedVariableRepresentation domain userVarShape
    userVarType <- getUserVariableTypeName binder userVarRep
    globalCtx <- get
    (userVar, newGlobalCtx) <- addUserVarToGlobalContext binder userVarRep userVarType globalCtx
    put newGlobalCtx

    -- Normalise the expression
    let normBody = extendClosureWithBound closure binder (toLv userVar)

    -- Recursively compile the expression.
    (compiledBody, networkInputEqualities) <-
      logCompilerSection2 MidDetail "reduction of body to assertion tree" $
        runWriterT (compileBoolExpr normBody)

    -- Prepend network equalities to the tree (prepending is important for
    -- performance as the search for constraints will find them first.)
    networkEqPartitions <-
      logCompilerSection2 MidDetail "reduction of network equalities to assertion tree" $
        networkEqualitiesToPartition networkInputEqualities

    let finalPartitions = andTrivial andPartitions (compiledPartitions compiledBody) networkEqPartitions

    -- Solve for the user variable
    partitions <- eliminateQuantifiedVariable finalPartitions userVar

    -- The quantified variable is the user variable in the witness condition of
    -- the body, so the witness condition of the quantifier is that of its body.
    -- The network input equalities are not part of it, as they are introduced
    -- by compilation.
    return $ CompiledBoolExpr partitions True (witnessCondition compiledBody)

-- | The name of the type of a user variable, as it would be written in the
-- specification. Type synonyms, e.g. `Image`, are preserved, as the type of
-- the binder has not yet been normalised. The type of a record variable has
-- already been replaced by its tensor representation, so the name of the
-- record is used instead, including as the type of the elements of a tensor
-- of records.
getUserVariableTypeName ::
  (MonadQueryStructure m) =>
  UnforcedBinder Builtin ->
  TensorRepresentation () TensorShape ->
  m Text
getUserVariableTypeName binder = \case
  RecordTensor ident _ -> return $ nameOf ident
  PlainTensor {} -> layoutAsText <$> prettyFriendlyInCtx (typeOf binder)
  TensorOfRecords dims recordRep -> do
    recordTypeName <- getUserVariableTypeName binder recordRep
    return $ "Tensor " <> recordTypeName <> " " <> layoutAsText (pretty dims)

eliminateExistless ::
  (MonadQueryStructure m) =>
  Thunk Builtin ->
  m CompiledBoolExpr
eliminateExistless value = do
  (compiledValue, equalities) <- runWriterT $ compileBoolExpr value
  networkEqPartitions <- networkEqualitiesToPartition equalities
  let partitions = andTrivial andPartitions (compiledPartitions compiledValue) networkEqPartitions
  return $ compiledValue {compiledPartitions = partitions}

-- | Attempts to compile an arbitrary expression of type `Bool` down to a tree
-- of assertions implicitly existentially quantified by a set of network
-- input/output variables.
compileBoolExpr ::
  (MonadQuantifierBody m) =>
  Thunk Builtin ->
  m CompiledBoolExpr
compileBoolExpr value = do
  showEntry value
  compiledValue <- compileBoolExprStructure value
  -- If no quantifier was eliminated then the expression can be checked as it
  -- is, which avoids trusting the rewrites made during compilation, e.g. the
  -- lowering of negations, as they are then checked as well. Otherwise the
  -- witness condition built from its structure is used, in which each
  -- eliminated quantifier has been replaced by its body.
  let finalValue
        | eliminatedQuantifier compiledValue = compiledValue
        | otherwise = compiledValue {witnessCondition = value}
  showExit finalValue

-- | Compiles the boolean structure of an expression.
compileBoolExprStructure ::
  (MonadQuantifierBody m) =>
  Thunk Builtin ->
  m CompiledBoolExpr
compileBoolExprStructure value = do
  forcedValue <- simplifyTensor value
  case toBoolValue forcedValue of
    ----------------
    -- Base cases --
    ----------------
    VBoolLiteral b -> return $ CompiledBoolExpr (Trivial b) False value
    VCompareRatTensor (op, args) -> purifyAndCompileAssertion value op args
    VQuantifyRatTensor (Forall, _) -> throwUndiagnosed UnsupportedAlternatingQuantifiers
    VAnd (TensorOp2Args dims x y) -> andCompiledBoolExprs dims <$> compileBoolExpr x <*> compileBoolExpr y
    VOr (TensorOp2Args dims x y) -> orCompiledBoolExprs dims <$> compileBoolExpr x <*> compileBoolExpr y
    VImplies args -> compileBoolExpr $ elimImplies args
    VQuantifyRatTensor (Exists, args) -> eliminateExists args
    ---------------------
    -- Recursive cases --
    ---------------------
    VNot arg -> compileBoolExpr =<< lowerNot (Unblocking.unblockBoolExpr unblockingActions) arg
    VBoolIf args -> compileBoolExpr =<< unfoldIf args
    VCompareNat {} -> unblockAndRec forcedValue
    VCompareIndex {} -> unblockAndRec forcedValue
    VReduceAndTensor {} -> unblockAndRec forcedValue
    VQuantifyFiniteTensor {} -> unblockAndRec forcedValue
    VReduceOrTensor {} -> unblockAndRec forcedValue
    VBoolTensorAt {} -> unblockAndRec forcedValue
    VBoolVectorAt {} -> unblockAndRec forcedValue
    VBoolFoldList {} -> unblockAndRec forcedValue
    VBoolParameter {} -> unblockAndRec forcedValue
    VBoolBoundVar {} -> developerError "Quantifiers over finite types should have been unfolded during normalisation"
  where
    unblockAndRec e = compileBoolExpr =<< Unblocking.unblockBoolExpr unblockingActions (Forced e)

-- | Compiles a comparison, which is the given value. No quantifiers are
-- eliminated (see `comparisonPartPartitions`), so the witness condition is the
-- comparison itself.
purifyAndCompileAssertion ::
  forall m.
  (MonadQuantifierBody m) =>
  Thunk Builtin ->
  ComparisonOp ->
  TensorComparisonArgs (Thunk Builtin) ->
  m CompiledBoolExpr
purifyAndCompileAssertion value op args
  | op == Ne =
      -- We can't use non-equalities so just eliminate it
      compileBoolExpr =<< eliminateNotEqualRatTensor args
  | otherwise =
      logCompilerSection2 MaxDetail "assertion compilation" $ do
        maybePurifiedValue <- purifyAssertion unblockingActions op args
        partitions <- elimIfTree elimBranch elimLeaf maybePurifiedValue
        return $
          CompiledBoolExpr
            { compiledPartitions = partitions,
              -- Returning `False` here relies on the expression not eliminating a quantifier.
              -- This holds as a quantifier can only occur in a comparison in the condition of an `if`,
              -- which occurs both positively and negatively once the `if` is lifted out, and so is rejected as
              -- alternating quantifiers.
              eliminatedQuantifier = False,
              witnessCondition = value
            }
  where
    elimLeaf ::
      (ComparisonOp, TensorComparisonArgs (Thunk Builtin)) ->
      m (MaybeTrivial Partitions)
    elimLeaf assertion = do
      resultOrError <- compilePurifiedAssertion assertion
      case resultOrError of
        Left recExpr -> compiledPartitions <$> compileBoolExpr recExpr
        Right linearAssertion -> return $ mkTrivialPartition linearAssertion

    elimBranch ::
      Thunk Builtin ->
      MaybeTrivial Partitions ->
      MaybeTrivial Partitions ->
      m (MaybeTrivial Partitions)
    elimBranch c x y = do
      c' <- compiledPartitions <$> compileBoolExpr c
      let notC = Forced $ mkExpr accessNotTensor $ TensorOp1Args (Forced IDimNil) c
      notC' <- compiledPartitions <$> compileBoolExpr notC
      let cAndx = andTrivial andPartitions c' x
      let notCAndy = andTrivial andPartitions notC' y
      return $ orTrivial orPartitions cAndx notCAndy

compilePurifiedAssertion ::
  (MonadQuantifierBody m) =>
  (ComparisonOp, TensorComparisonArgs (Thunk Builtin)) ->
  m (Either (Thunk Builtin) LinearAssertion)
compilePurifiedAssertion (op, args@(TensorComparisonArgs _pDims dims xs ys)) = do
  maybeShape <- getDims . Forced =<< simplifyDims dims
  shape <- case maybeShape of
    Just concreteShape -> return concreteShape
    Nothing -> do
      nameCtx <- getNameContext
      developerError $ "Non-concrete dimensions found" <+> prettyFriendly (WithContext dims nameCtx)

  maybeLinearAssertion <- compileLinearAssertion findVariableFromLevel op shape xs ys
  case maybeLinearAssertion of
    Right assertion -> do
      return $ Right assertion
    Left NonLinearity ->
      throwUndiagnosed UnsupportedNonLinearConstraint
    Left (UnexpectedExpr e) ->
      developerError ("unexpected expression" <+> prettyVerbose e)
    Left (TrivialExpr b) ->
      return $ Left $ Forced $ IBoolLiteral b
    Left (UnreducedExpr e) -> do
      logDebugM MaxDetail $ do
        exprDoc <- prettyFriendlyInCtx e
        return $ "non-variable-terms:" <+> exprDoc
      elementComparisonValue <- eliminateTensorAssertion op args
      logDebugM MaxDetail $ do
        newValueDoc <- prettyFriendlyInCtx elementComparisonValue
        return $ "converting-to-element-assertions:" <+> newValueDoc
      return $ Left elementComparisonValue

findVariableFromLevel :: (MonadQueryStructure m) => Lv -> m SliceVariable
findVariableFromLevel = return . SliceVariable

--------------------------------------------------------------------------------
-- Unblocking

type MonadQuantifierBody m =
  ( MonadQueryStructure m,
    MonadWriter NetworkInputEqualities m
  )

unblockingActions ::
  (MonadQuantifierBody m) =>
  UnblockingActions m
unblockingActions =
  UnblockingActions
    { unblockBoundVar = unblockQuantifiedBoundVar,
      unblockNetworkApp = unblockNetworkApplication,
      unblockDatasetOrParameter = \_ _ -> unexpectedExprError "solver compilation" "dataset or parameter"
    }

unblockQuantifiedBoundVar ::
  (MonadQuantifierBody m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  Lv ->
  UnforcedSpine Builtin ->
  m (IfTree (Thunk Builtin) (Thunk Builtin))
unblockQuantifiedBoundVar unblock lv spine = case spine of
  _ : _ -> unexpectedExprError "purification" "bound var with non-empty spine"
  [] -> unblockSliceVariable unblock (SliceVariable lv)

unblockNetworkApplication ::
  (MonadQuantifierBody m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  Identifier ->
  OperationUnblockingFunction NetworkAppArgs (Thunk Builtin) m
unblockNetworkApplication unblockFnTensor unblockFnRecord ident (NetworkAppArgs arg) = do
  let name = nameOf ident
  networkInfo <- asks (lookupNetworkInfo name . networkCtx)
  let typ = networkType networkInfo

  -- Reuse an existing application of the same network to a syntactically
  -- identical input if there is one, otherwise create a new one.
  maybeKey <- networkArgCacheKey arg
  maybeCached <- case maybeKey of
    Nothing -> return Nothing
    Just key -> gets (Map.lookup (name, key) . networkApplicationCache)

  CachedNetworkApplication {..} <- case maybeCached of
    Just cached -> do
      logDebug MaxDetail "reusing-existing-network-application"
      return cached
    Nothing -> do
      newApp <- createNetworkApplication name networkInfo arg
      forM_ maybeKey $ \key ->
        modify $ \ctx -> ctx {networkApplicationCache = Map.insert (name, key) newApp (networkApplicationCache ctx)}
      return newApp

  -- Note that even if the application is reused, the input equalities must be
  -- emitted again as we may be in a different scope to the one in which they
  -- were originally created.
  tell cachedInputEqualities

  logDebugM MaxDetail $ do
    inputEqualityDoc <- vsep <$> traverse prettyFriendlyInCtx (Map.elems cachedInputEqualities)
    replacementExprDoc <- prettyFriendlyInCtx cachedOutputExpr
    return $
      "note-input-equality" <+> inputEqualityDoc
        <> line
        <> "replace-expr" <+> replacementExprDoc

  -- Unblock depending on the type of the output expression from our network
  case networkOutputType typ of
    UniModal {} -> unblockFnTensor cachedOutputExpr
    MultiModal {} -> unblockFnRecord cachedOutputExpr

-- | Creates a new network application, returning the expression representing
-- its output and the equalities between its input variables and the value the
-- network is applied to.
--
-- For a multi-modal network, the value the network is applied to is a record
-- and each of its fields is equated with the corresponding input variable.
-- Likewise the output is a record with a field for each output variable.
createNetworkApplication ::
  (MonadQueryStructure m) =>
  Name ->
  NetworkContextInfo ->
  Thunk Builtin ->
  m CachedNetworkApplication
createNetworkApplication name networkInfo arg = do
  let NetworkType inputReps _ = networkType networkInfo

  -- Split the argument into the value for each of the network's inputs.
  argComponents <- case inputReps of
    UniModal _ -> return $ UniModal arg
    MultiModal recordIdent reps -> do
      forcedArg <- forceThunk arg
      let projectField (field, _) = do
            let fieldName = FieldName mempty field
            fieldValue <- case forcedArg of
              -- The value of the field is deliberately not forced, so that it
              -- is displayed as written by the user in any error messages.
              VRecord _ fields -> return $ lookupRecordFieldS fields fieldName
              _ -> Forced <$> forceRecordAcc (recordType recordIdent) (Forced forcedArg) fieldName []
            return (field, fieldValue)
      MultiModal recordIdent <$> traverse projectField reps

  -- The low-level network representation works over tensors
  -- Create tensors representing the network inputs and outputs
  (inputVars, outputVarExprs) <- addNetworkApplicationToGlobalCtx name networkInfo argComponents

  -- Create the equality between each input variable and its value
  let inputValues = zipModalities inputReps argComponents
  inputEqualities <- forM (toList $ zipModalities inputVars inputValues) $ \(inputVar, (rep, value)) ->
    (inputVar,) <$> mkNetworkInputEquality inputVar rep value

  -- Construct the expression representing the output of the network.
  let outputExpr = case outputVarExprs of
        UniModal outputValue -> outputValue
        MultiModal recordIdent fieldValues -> do
          let fields = OMap.fromList [(FieldName mempty field, value) | (field, value) <- fieldValues]
          Forced $ VRecord (recordType recordIdent) fields

  return $
    CachedNetworkApplication
      { cachedOutputExpr = outputExpr,
        cachedInputEqualities = Map.fromList inputEqualities
      }
  where
    -- Note that the type arguments of a parameterised record are not stored,
    -- and therefore its type is not fully applied. This is okay as the type of
    -- a record value or field access is only used when printing it.
    recordType recordIdent = Forced $ VFreeVar recordIdent []

-- | Creates the equality between a network input variable and the value it
-- is equal to.
mkNetworkInputEquality ::
  (MonadQueryStructure m) =>
  NetworkInputTensorVariable ->
  TensorRepresentation NetworkBaseType TensorShape ->
  Thunk Builtin ->
  m (Thunk Builtin)
mkNetworkInputEquality inputVar rep value = do
  let inputVarExpr = Forced $ VBoundVar (toLv inputVar) []
  toComparison
    ( Eq,
      TensorOp2Args
        { tensorOp2Dims = Forced $ mkDims (shapeOf rep),
          tensorOp2Arg1 = inputVarExpr,
          tensorOp2Arg2 = value
        }
    )

--------------------------------------------------------------------------------
-- Elimination operations

eliminateNotEqualRatTensor ::
  (MonadQueryStructure m) =>
  TensorComparisonArgs (Thunk Builtin) ->
  m (Thunk Builtin)
eliminateNotEqualRatTensor args = do
  PropertyMetaData {..} <- ask
  if supportsStrictInequalities queryFormat
    then throwError [UnsupportedInequality (queryFormatID queryFormat) propertyProvenance]
    else do
      let leq = Forced $ mkExpr accessCompareRatTensor (Le, args)
      let geq = Forced $ mkExpr accessCompareRatTensor (Ge, args)
      return $ Forced $ mkExpr accessOrTensor $ TensorOp2Args (tensorPointwiseDims args) leq geq

eliminateTensorAssertion ::
  forall m.
  (MonadQueryStructure m) =>
  ComparisonOp ->
  TensorComparisonArgs (Thunk Builtin) ->
  m (Thunk Builtin)
eliminateTensorAssertion op (TensorComparisonArgs _pDims rDims xs ys) = do
  forcedDims <- simplifyDims rDims
  case forcedDims of
    IDimNil -> do
      -- For scalar comparisons, directly apply the comparison
      toComparison (op, TensorOp2Args (Forced forcedDims) xs ys)
    IDimCons d ds -> do
      forcedDim <- forceThunk d
      case forcedDim of
        INatLiteral n -> do
          -- TODO switch to use `etaReduceTensor`?
          let tElem = Forced IRatType
          let d0Arg = Forced IDimNil
          let mkAt vs i = Forced $ mkExpr accessAtTensor (AtTensorArgs tElem d ds vs (Forced $ IIndexLiteral i d))
          let mkStackElement i = do
                let xsi = mkAt xs i
                let ysi = mkAt ys i
                toComparison (op, TensorOp2Args ds xsi ysi)
          stackElements <- traverse mkStackElement [0 .. (n - 1)] :: m [Thunk Builtin]
          let stackExpr = Forced $ mkExpr accessStackTensor (StackTensorArgs (Forced IBoolType) d d0Arg stackElements)
          let result = Forced $ mkExpr accessReduceAnd (TensorReductionArgs (Forced $ mkDims [n]) stackExpr)
          return result
        _ -> developerError ("unexpected dimension" <+> prettyVerbose d)
    _ -> developerError ("unexpected dimensions" <+> prettyVerbose rDims)

toComparison ::
  (MonadNorm Builtin m) =>
  (ComparisonOp, TensorOp2Args (Thunk Builtin)) ->
  m (Thunk Builtin)
toComparison (op, TensorOp2Args dims xs ys) = do
  return $
    Forced $
      mkExpr
        accessCompareRatTensor
        ( op,
          TensorComparisonArgs
            { tensorPointwiseDims = Forced IDimNil,
              tensorReduceDims = dims,
              tensorOp2Arg1 = xs,
              tensorOp2Arg2 = ys
            }
        )

networkEqualitiesToPartition ::
  (MonadQueryStructure m) =>
  NetworkInputEqualities ->
  m (MaybeTrivial Partitions)
networkEqualitiesToPartition = go mempty
  where
    -- Takes the set of input variables whose equalities have already been included.
    -- This is used to avoid including the equality for reused applications twice.
    go ::
      (MonadQueryStructure m) =>
      Set NetworkInputTensorVariable ->
      NetworkInputEqualities ->
      m (MaybeTrivial Partitions)
    go processed equalities = do
      let networkEqualities = Map.elems equalities
      logDebugM MaxDetail $ do
        networkEqDocs <- traverse prettyFriendlyInCtx networkEqualities
        return $ vsep networkEqDocs <> line

      let newProcessed = processed <> Map.keysSet equalities
      results <- forM networkEqualities $ \equality -> do
        (partitions, newNetworkEqualities) <- runWriterT (compiledPartitions <$> compileBoolExpr equality)
        let unprocessedEqualities = Map.withoutKeys newNetworkEqualities newProcessed
        if null unprocessedEqualities
          then return partitions
          else andTrivial andPartitions partitions <$> go newProcessed unprocessedEqualities

      return $ foldr (andTrivial andPartitions) (Trivial True) results

--------------------------------------------------------------------------------
-- Vector operations preservation

-- | Throws an error that is not yet diagnosed. This should be caught higher up
-- the query compilation process, where the original source of the problem
-- can be located by re-analysing the original program.
throwUndiagnosed ::
  (MonadPropertyStructure m, MonadError (NonEmpty BackendError) m) =>
  (QueryFormatID -> DeclProvenance -> Diagnosis a -> BackendError) ->
  m b
throwUndiagnosed mkError = do
  PropertyMetaData {..} <- ask
  throwError [mkError (queryFormatID queryFormat) propertyProvenance Undiagnosed]

showEntry :: (MonadQueryStructure m) => Thunk Builtin -> m ()
showEntry v = do
  logDebugM MaxDetail $ do
    vDoc <- prettyFriendlyInCtx v
    return $ "elim-enter" <+> vDoc
  incrCallDepth

showExit ::
  (MonadQueryStructure m) =>
  CompiledBoolExpr ->
  m CompiledBoolExpr
showExit v = do
  decrCallDepth
  logDebugM MaxDetail $ do
    -- vDoc <- prettyExternalInCtx v
    return $ "elim-exit" <+> pretty (partitionsSize (compiledPartitions v)) -- vDoc
  return v
