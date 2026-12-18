module Vehicle.Backend.Solver
  ( compileToQueries,
  )
where

import Control.Monad (unless, when)
import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader (..), ReaderT (..))
import Control.Monad.State (StateT (..))
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map qualified as Map
import Data.Maybe (maybeToList)
import Data.Proxy (Proxy (..))
import Data.Text qualified as Text
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removeDirectoryRecursive)
import Vehicle.Backend.Solver.QueryCompilation (compilePartitionsToQueries)
import Vehicle.Backend.Solver.UserVariableElimination (eliminateExistless, eliminateExists)
import Vehicle.Backend.Solver.UserVariableElimination.Core
import Vehicle.Backend.Solver.UserVariableElimination.Error
import Vehicle.Backend.WitnessPredicate (WitnessPredicate, WitnessPredicates, exportWitnessPredicates, mkWitnessPredicate, removeDiscardedQuantifiers, witnessPredicatesToJSON)
import Vehicle.Compile.Erase.Enums (eraseEnums)
import Vehicle.Compile.Erase.Records (RecordCtx, eraseRecordQuantifier, eraseTensorRecords)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources (ExpandedResourcesResult (..), expandResources, resourceErrors)
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.Normalise.Core (BuiltinEvaluationResult (..))
import Vehicle.Compile.Normalise.Evaluate (elimImplies, evalAnd, evalOr)
import Vehicle.Compile.Normalise.Simplify (simplifyTensor)
import Vehicle.Compile.Normalise.Simplify.If (unfoldIf)
import Vehicle.Compile.Normalise.Simplify.Not (negateQuantifierBody)
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Normalise.Unblock (UnblockingActions (..), lowerNot, unblockBoolExpr)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly, prettyFriendlyEmptyCtx)
import Vehicle.Compile.Print.Warning ()
import Vehicle.Compile.Property (traverseMultiProperty)
import Vehicle.Compile.Resource (TensorRepresentation)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.BooleanExpr
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.MaybeTrivial (MaybeTrivial (..), andTrivial, orTrivial)
import Vehicle.Data.Tensor (TensorShape, shapeOf)
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Bound.Context.Tensor
import Vehicle.Data.Variable.Bound.Level (UserSliceVariable, toLv)
import Vehicle.Data.Variable.Free.Context
import Vehicle.Prelude.Warning (CompileWarning (..))
import Vehicle.Verify.Core
import Vehicle.Verify.QueryFormat
import Vehicle.Verify.Specification
import Vehicle.Verify.Specification.IO

--------------------------------------------------------------------------------
-- Compilation to individual queries

-- | Compiles the provided program to individual queries suitable for a
-- solver and outputs them. We need to output them as they are generated as
-- otherwise storing all the queries can result in an out-of-memory errors.
compileToQueries ::
  (MonadStdIO m, MonadBackend m) =>
  QueryFormat ->
  Prog Builtin ->
  Resources ->
  Maybe FilePath ->
  m ()
compileToQueries queryFormat typedProg resources maybeVerificationFolder = do
  -- Expand out the external resources in the specification (datasets, networks etc.)
  expandedResources@ExpandedResourcesResult {..} <- expandResources resources typedProg

  -- Queries can only be compiled if all the resources were provided, and
  -- their values are valid.
  case resourceErrors expandedResources of
    err : errs -> throwError $ fmap ResourceError (err :| errs)
    [] -> return ()
  case missingResources of
    r : rs -> throwError [ResourceError $ ResourcesNotProvided (r :| rs)]
    [] -> return ()
  case uninferableParameters of
    r : rs -> throwError [ResourceError $ InferableParametersUninferrable (r :| rs)]
    [] -> return ()

  -- Replace the `@tensor` records in the specification with their underlying
  -- tensors. Note that this must happen after the resources are expanded, as
  -- the types of the networks are calculated from the original records.
  enumFreeProg <- eraseEnums expandedProg
  (tensorRecordFreeProg, recordCtx) <- eraseTensorRecords enumFreeProg

  -- Create the global settings object
  let settings =
        CompilationSettings
          { originalProg = typedProg,
            queryFormat = queryFormat,
            networkCtx = networkContext,
            recordCtx = recordCtx,
            outputLocation = maybeVerificationFolder
          }

  -- Create a fresh verification folder if required.
  traverse_ prepareVerificationFolder maybeVerificationFolder

  -- Perform the actual compilation
  (properties, witnessPredicates) <- compileProg settings tensorRecordFreeProg

  -- Check that there were actually properties in the specification.
  when (null properties) $
    throwError [NoPropertiesFound]

  -- Write out the folder
  case maybeVerificationFolder of
    Nothing -> return ()
    Just folder -> do
      let verificationPlan = SpecificationCacheIndex integrityInfo properties
      writeSpecificationCacheIndex folder verificationPlan
      writeWitnessPredicates folder (witnessPredicatesToJSON witnessPredicates)

-- | Creates an empty verification folder. If the folder already contains a
-- verification cache then the cache is deleted, as otherwise the results of
-- an earlier verification would be left in it and could be mistaken for those
-- of the new queries. To avoid deleting the user's files, any other non-empty
-- folder is rejected.
prepareVerificationFolder :: (MonadIO m, MonadBackend m) => FilePath -> m ()
prepareVerificationFolder folder = do
  exists <- liftIO $ doesPathExist folder
  when exists $ do
    isDirectory <- liftIO $ doesDirectoryExist folder
    isEmpty <- if isDirectory then liftIO $ null <$> listDirectory folder else return False
    isCache <- liftIO $ doesFileExist (specificationCacheIndexFileName folder)
    if isCache
      then liftIO $ removeDirectoryRecursive folder
      else unless isEmpty $ throwError [OutputFolderNotAVerificationCache folder]
  liftIO $ createDirectoryIfMissing True folder

--------------------------------------------------------------------------------
-- Getting properties

data CompilationSettings = CompilationSettings
  { originalProg :: Prog Builtin,
    queryFormat :: QueryFormat,
    networkCtx :: NetworkContext,
    recordCtx :: RecordCtx,
    outputLocation :: Maybe FilePath
  }

compileProg ::
  (MonadStdIO m, MonadBackend m) =>
  CompilationSettings ->
  Prog Builtin ->
  m ([(Name, MultiProperty PropertyAddress)], WitnessPredicates)
compileProg settings (Main decls) = do
  properties <- runFreshFreeContextT (Proxy @Builtin) $ compileDecls settings decls
  let propertyAddresses = [(name, fmap fst multiProperty) | (name, multiProperty) <- properties]
  let witnessPredicates = foldMap (foldMap snd . snd) properties
  return (propertyAddresses, witnessPredicates)

compileDecls ::
  (MonadStdIO m, MonadBackend m, MonadFreeContext Builtin m) =>
  CompilationSettings ->
  [Decl Builtin] ->
  m [(Name, MultiProperty (PropertyAddress, WitnessPredicates))]
compileDecls settings = \case
  [] -> return []
  (d : ds) -> do
    property <- case d of
      DefFunction p ident anns typ body
        | isAnnotatedAsProperty anns ->
            Just <$> do
              let name = nameOf ident
              let prov = (ident, p)
              logCompilerSection2 MinDetail ("property" <+> quotePretty name) $ do
                multiProperty <- compilePropertyDecl settings prov typ body `catchError` handlePropertyCompileError settings prov
                return (name, multiProperty)
      _ -> return Nothing

    addDeclEntryToContext d $ do
      properties <- compileDecls settings ds
      return $ maybeToList property ++ properties

compilePropertyDecl ::
  (MonadStdIO m, MonadBackend m, MonadFreeContext Builtin m) =>
  CompilationSettings ->
  DeclProvenance ->
  Type Builtin ->
  Expr Builtin ->
  m (MultiProperty (PropertyAddress, WitnessPredicates))
compilePropertyDecl settings prov typ body = do
  let compilePropertyFn = compileSingleProperty settings prov
  let normType = Unforced emptyBoundEnv typ
  let normBody = Unforced emptyBoundEnv body
  errorOrResult <- traverseMultiProperty compilePropertyFn (nameOf prov) normType normBody
  case errorOrResult of
    Left err -> throwError [MultiPropertyTraveralError prov err]
    Right result -> return result

-- | Compiles an individual property of type `Bool`, and returns the witness
-- predicates of its query sets.
compileSingleProperty ::
  (MonadStdIO m, MonadBackend m, MonadFreeContext Builtin m) =>
  CompilationSettings ->
  DeclProvenance ->
  PropertyAddress ->
  Thunk Builtin ->
  m (PropertyAddress, WitnessPredicates)
compileSingleProperty CompilationSettings {..} prov propertyAddress expr =
  logCompilerSection2 MinDetail ("property" <+> quotePretty propertyAddress) $ do
    let propertyMetaData =
          PropertyMetaData
            { propertyProvenance = prov,
              propertyAddress = propertyAddress,
              ..
            }

    plan <- runReaderT (runSupplyT [1 :: QueryID ..] $ compileQueries expr) propertyMetaData
    let witnessPredicatePrefix = Text.pack (calculatePropertyFilePrefix propertyAddress)
    (queries, witnessPredicates) <- exportWitnessPredicates prov witnessPredicatePrefix plan

    -- Warn if trivial.
    case queries of
      Trivial status -> logWarning (TrivialProperty propertyAddress status)
      _ -> return ()

    case outputLocation of
      Nothing -> return ()
      Just folder -> writePropertyVerificationPlan folder propertyAddress (PropertyVerificationPlan queries)

    return (propertyAddress, witnessPredicates)

type MonadCompileQuery m =
  ( MonadPropertyStructure m,
    MonadSupply QueryID m,
    MonadStdIO m,
    MonadError (NonEmpty BackendError) m
  )

-- | Compiles the top-level structure of a property until it hits the first quantifier.
-- Assumptions - expression is well-typed in the empty context and of type Bool.
compileQueries ::
  forall m.
  (MonadCompileQuery m) =>
  Thunk Builtin ->
  m (GenericPropertyPlan WitnessPredicate)
compileQueries expr = do
  showTopLevelEntry expr
  forcedValue <- runFreshTensorBoundContextT $ simplifyTensor expr
  showTopLevelExit =<< case toBoolValue forcedValue of
    ----------------
    -- Base cases --
    ----------------
    VBoolLiteral b -> return $ Trivial b
    VQuantifyRatTensor (Exists, args) ->
      compileQuantifiedQuerySet False args
    VQuantifyRatTensor (Forall, args) -> do
      logDebug MaxDetail $ "negate" <+> pretty Forall
      let negatedArgs = negateQuantifierBody args
      compileQuantifiedQuerySet True negatedArgs
    VQuantifyRecord args -> do
      PropertyMetaData {recordCtx = recordFields} <- ask
      compileQueries =<< runFreshNameBoundContextT (eraseRecordQuantifier recordFields args)
    ---------------------
    -- Recursive cases --
    ---------------------
    VNot args -> compileNot args
    VAnd args -> compileAnd args
    VOr args -> compileOr args
    VBoolIf args -> compileQueries =<< runFreshNameBoundContextT (unfoldIf args)
    VImplies args -> compileQueries $ elimImplies args
    -------------------------
    -- Blocked expressions --
    -------------------------
    VReduceAndTensor {} -> unblock forcedValue
    VReduceOrTensor {} -> unblock forcedValue
    VBoolTensorAt {} -> unblock forcedValue
    VBoolVectorAt {} -> unblock forcedValue
    VBoolFoldList {} -> unblock forcedValue
    VCompareIndex {} -> unblock forcedValue
    VCompareNat {} -> unblock forcedValue
    VBoolParameter {} -> unblock forcedValue
    VBoolBoundVar {} -> developerError "No bound variables should exist at top-level"
    -----------------
    -- Mixed cases --
    -----------------
    -- We can only fail to unblock these cases because we can't evaluate networks
    -- applied to constant arguments or because of if statements.
    --
    -- (if (forall x . f x > 0) then x else 0) > 0
    --
    -- When we have the ability to evaluate networks then this case can be turned to a
    -- call to purify.
    VCompareRatTensor {} -> compileUnquantifiedQuerySet expr
  where
    unblock value = compileQueries =<< runFreshNameBoundContextT (unblockBoolExpr topLevelUnblockingActions (Forced value))

compileAnd :: (MonadCompileQuery m) => TensorOp2Args (Thunk Builtin) -> m (GenericPropertyPlan WitnessPredicate)
compileAnd args@(TensorOp2Args _dims e1 e2) = do
  -- We need to evaluate here otherwise, we may end up compiling queries that are unnecessary
  maybeResult <- runFreshNameBoundContextT $ evalAnd args
  case maybeResult of
    Unevaluable -> andTrivial andBoolExpr <$> compileQueries e1 <*> compileQueries e2
    Evaluated result -> compileQueries result

compileOr :: (MonadCompileQuery m) => TensorOp2Args (Thunk Builtin) -> m (GenericPropertyPlan WitnessPredicate)
compileOr args@(TensorOp2Args _dims e1 e2) = do
  -- We need to evaluate here otherwise, we may end up compiling queries that are unnecessary
  maybeResult <- runFreshNameBoundContextT $ evalOr args
  case maybeResult of
    Unevaluable -> orTrivial orBoolExpr <$> compileQueries e1 <*> compileQueries e2
    Evaluated result -> compileQueries result

compileNot ::
  (MonadCompileQuery m) =>
  TensorOp1Args (Thunk Builtin) ->
  m (GenericPropertyPlan WitnessPredicate)
compileNot args = do
  compileQueries =<< runFreshNameBoundContextT (lowerNot (unblockBoolExpr topLevelUnblockingActions) args)

compileQuantifiedQuerySet ::
  (MonadCompileQuery m) =>
  Bool ->
  QuantifyRatTensorArgs (Thunk Builtin) (Closure Builtin) ->
  m (GenericPropertyPlan WitnessPredicate)
compileQuantifiedQuerySet isPropertyNegated args =
  querySetToProperty isPropertyNegated
    <$> runFreshTensorBoundContextT
      ( logCompilerSection2 MaxDetail "compilation of query set" $ do
          (compiledBody, globalCtx) <- runStateT (eliminateExists args) emptyGlobalCtx
          compileQuerySetPartitions globalCtx compiledBody
      )

-- | We only need this because we can't evaluate networks in the compiler.
compileUnquantifiedQuerySet ::
  (MonadCompileQuery m) =>
  Thunk Builtin ->
  m (GenericPropertyPlan WitnessPredicate)
compileUnquantifiedQuerySet value =
  querySetToProperty False
    <$> runFreshTensorBoundContextT
      ( do
          let subsectionDoc = "compilation of set of unquantified queries:" <+> prettyFriendlyEmptyCtx value
          logCompilerSection2 MaxDetail subsectionDoc $ do
            (compiledValue, globalCtx) <- runStateT (eliminateExistless value) emptyGlobalCtx
            compileQuerySetPartitions globalCtx compiledValue
      )

compileQuerySetPartitions ::
  (MonadPropertyStructure m, MonadSupply QueryID m, MonadTensorBoundContext m, MonadReadableNameContext m, MonadStdIO m, MonadError (NonEmpty BackendError) m) =>
  GlobalCtx ->
  CompiledBoolExpr ->
  m (MaybeTrivial (GenericQuerySetPlan WitnessPredicate))
compileQuerySetPartitions globalCtx CompiledBoolExpr {..} = do
  logDebugM MaxDetail $ do
    witnessConditionDoc <- prettyFriendlyInCtx witnessCondition
    return $ "witness-condition" <+> witnessConditionDoc
  case compiledPartitions of
    Trivial b -> return $ Trivial b
    NonTrivial partitions -> do
      propertyMetaData <- ask
      maybePartitionPlans <- runReaderT (compilePartitionsToQueries partitions) (propertyMetaData, globalCtx)
      case maybePartitionPlans of
        Trivial b -> return $ Trivial b
        NonTrivial partitionPlans -> do
          -- The witness condition only refers to the user variables, as it is
          -- built from the expression written by the user.
          nameCtx <- getNameContext
          let ctxLv = boundCtxLv nameCtx
          condition <- removeDiscardedQuantifiers ctxLv witnessCondition
          let userVariables = Map.toList (userTensorVariables globalCtx)
          let witnessVariables = [(toLv userVar, userVariableBinder nameCtx userVar info) | (userVar, info) <- userVariables]
          let witnessPredicate = mkWitnessPredicate ctxLv witnessVariables condition
          -- The variable context can no longer change at this point, so it can
          -- be shared between all queries in the set.
          vehicleVariableCtx <- getCompleteNamedCtx
          let querySetVariables =
                QuerySetVariables
                  { vehicleVariableCtx = vehicleVariableCtx,
                    userVariables = userTensorVariables globalCtx
                  }
          return $ NonTrivial $ QuerySetPlan querySetVariables partitionPlans witnessPredicate

-- | The binder for a user variable, whose type is the tensor that represents
-- it, as records have been erased.
userVariableBinder :: NamedBoundCtx -> UserSliceVariable -> UserVariableInfo -> Binder Builtin
userVariableBinder nameCtx userVar UserVariableInfo {..} = do
  let name = lookupLvInBoundCtx (toLv userVar) nameCtx
  mkExplicitBinder (tensorType userVariableRep) (fmap (mempty,) name)
  where
    tensorType :: TensorRepresentation () TensorShape -> Type Builtin
    tensorType rep = ITensorType IRatType (mkDims (shapeOf rep))

topLevelUnblockingActions :: (Monad m) => UnblockingActions m
topLevelUnblockingActions =
  UnblockingActions
    { unblockBoundVar = \_ _ -> developerError "No bound variables should exist at top-level",
      unblockNetworkApp = \_ _ ident args -> return $ IfLeaf $ Forced $ VFreeVar ident (mkExpr accessSpine args),
      unblockDatasetOrParameter = \_ _ -> developerError "Should not be unblocking datasets or parameters"
    }

handlePropertyCompileError ::
  (MonadIO m, MonadBackend m) =>
  CompilationSettings ->
  DeclProvenance ->
  NonEmpty BackendError ->
  m a
handlePropertyCompileError CompilationSettings {..} declProv err = do
  let formatID = queryFormatID queryFormat
  throwError =<< case err of
    UnsupportedNonLinearConstraint _ _ Undiagnosed :| [] -> diagnoseNonLinearity formatID originalProg declProv
    UnsupportedAlternatingQuantifiers _ _ Undiagnosed :| [] -> diagnoseAlternatingQuantifiers formatID originalProg declProv
    _ -> return err

showTopLevelEntry :: (MonadLogger m) => Thunk Builtin -> m ()
showTopLevelEntry v = do
  logDebugM MaxDetail $ do
    let vDoc = prettyFriendly (WithContext v emptyNamedCtx)
    return $ "top-elim-enter" <+> vDoc
  incrCallDepth

showTopLevelExit :: (MonadLogger m) => MaybeTrivial a -> m (MaybeTrivial a)
showTopLevelExit v = do
  decrCallDepth
  logDebugM MaxDetail $ do
    -- vDoc <- prettyExternalInCtx v
    return "top-elim-exit" -- vDoc
  return v
