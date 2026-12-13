module Vehicle.Backend.Loss.Domain
  ( findAndAttachQuantifierBounds,
    compileQuantifier,
  )
where

import Control.Monad (foldM, forM)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Reader (MonadReader (..), ReaderT (..))
import Control.Monad.Writer.Strict (MonadWriter (..), runWriterT)
import Data.Bifunctor (Bifunctor (..))
import Data.Foldable (foldrM)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Monoid (Any (..))
import Data.Proxy (Proxy (..))
import Vehicle.Backend.Loss.PurifyAssertion
import Vehicle.Backend.Solver.UserVariableElimination.ConstraintSearch (findAllBounds)
import Vehicle.Compile.Constants.TensorValue
import Vehicle.Compile.Constants.TensorValue.Core
import Vehicle.Compile.Erase.Records (eraseRecordQuantifier)
import Vehicle.Compile.Error
import Vehicle.Compile.LiftIf (unfoldIf)
import Vehicle.Compile.LowerNot (lowerNot, negateQuantifierBody)
import Vehicle.Compile.Normalise.Builtin (elimImplies, evalOrReconstructAnd, evalOrReconstructNot, evalOrReconstructOr)
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Quote (unnormaliseInTensorCtx)
import Vehicle.Compile.Normalise.RewriteRules (forceAndRewriteTensor)
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly)
import Vehicle.Compile.Unblock (unblockBoolExpr)
import Vehicle.Data.Assertion (Assertion, NormalisedRelation (..), Relation (..))
import Vehicle.Data.Bound
import Vehicle.Data.Bound.FourierMotzkinElimination (fourierMotzkinTensorBoundsElimination)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Loss
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.BooleanExpr (BooleanExpr (..), DisjunctAll (..), andBoolExpr, conjunctDisjunctsM, disjunctDisjuncts, disjunctsToList, elimIfTree, eliminateTrivialDisjunctions, flattenBoolExpr)
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Code.LinearExpr
import Vehicle.Data.MaybeTrivial
import Vehicle.Data.Real (ExtendedRational (..))
import Vehicle.Data.Variable.Bound.Context.Generic (toNamedBoundCtx)
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Bound.Context.Tensor
import Vehicle.Data.Variable.Bound.Level
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..), addDeclToContext, runFreshFreeContextT)
import Vehicle.Prelude.Warning (CompileWarning (..))

type UserVariableConstraint = Assertion TensorValueLinearExpr

type UserVariableConstraintTree = BooleanExpr UserVariableConstraint

findAndAttachQuantifierBounds :: (MonadBackend m) => Prog Builtin -> m (Prog Builtin)
findAndAttachQuantifierBounds (Main decls) =
  logCompilerPass LossBounds $
    runFreshFreeContextT (Proxy @Builtin) $ do
      prog <- Main <$> processDecls decls
      logDebug MidDetail $ prettyFriendly prog
      return prog

processDecls :: (MonadBackend m, MonadFreeContext Builtin m) => [Decl Builtin] -> m [Decl Builtin]
processDecls = \case
  [] -> return []
  d : ds -> do
    d' <- processDecl d
    ds' <- addDeclToContext d $ processDecls ds
    return $ d' : ds'

processDecl :: (MonadBackend m, MonadFreeContext Builtin m) => Decl Builtin -> m (Decl Builtin)
processDecl decl =
  logCompilerSection2 MaxDetail ("searching" <+> quotePretty (identifierOf decl)) $
    case decl of
      DefAbstract {} -> return decl
      DefRecord {} -> return decl
      DefEnum {} -> return decl
      DefFunction p n b t e -> do
        e' <- runFreshTensorBoundContextT $ runReaderT (processExpr e) (n, p)
        return $ DefFunction p n b t e'

type MonadDomain m =
  ( MonadBackend m,
    MonadReader DeclProvenance m,
    MonadFreeContext Builtin m,
    MonadTensorBoundContext m
  )

processExpr :: (MonadDomain m) => Expr Builtin -> m (Expr Builtin)
processExpr expr = case expr of
  Pi {} -> unexpectedExprError currentPass "Pi"
  Hole {} -> unexpectedExprError currentPass "Hole"
  Meta {} -> unexpectedExprError currentPass "Meta"
  Universe {} -> unexpectedExprError currentPass "Universe"
  (getExpr accessQuantifyRatTensor -> Just (q, args)) -> compileTopLevelQuantifier (provenanceOf expr) (q, args)
  (getExpr accessQuantifyRecord -> Just (q, args)) -> compileTopLevelRecordQuantifier (q, args)
  Builtin {} -> return expr
  FreeVar {} -> return expr
  BoundVar {} -> return expr
  App fun args -> App <$> processExpr fun <*> traverse (traverse processExpr) args
  Let p bound binder body ->
    Let p <$> processExpr bound <*> pure binder <*> addNonTensorBinderToContext binder (processExpr body)
  Lam p binder body -> Lam p binder <$> addNonTensorBinderToContext binder (processExpr body)
  Record p t fs -> Record p t <$> traverseRecordFields processExpr fs
  RecordProj p t r field -> RecordProj p t <$> processExpr r <*> pure field

compileTopLevelQuantifier ::
  (MonadDomain m) =>
  Provenance ->
  (Quantifier, QuantifyRatTensorArgs (Expr Builtin) (Expr Builtin)) ->
  m (Expr Builtin)
compileTopLevelQuantifier p (q, QuantifyRatTensorArgs pDims bDims binder body domain) = do
  boundEnv <- boundContextToEnv <$> getShrunkenContext
  let vArgs =
        QuantifyRatTensorArgs
          { quantifyPointwiseDims = Unforced boundEnv pDims,
            quantifyBaseDims = Unforced boundEnv bDims,
            quantifyBinder = fmap (Unforced boundEnv) binder,
            quantifyBody = Closure boundEnv body,
            quantifyDomain = domain
          }
  result <- compileQuantifier p (q, vArgs)
  let mkOr x y = mkExpr accessOrTensor $ TensorOp2Args pDims x y
  return $ foldr1 mkOr result

-- | Compiles a quantifier over a record by first splitting it into
-- quantifiers over each of the record's fields.
compileTopLevelRecordQuantifier ::
  (MonadDomain m) =>
  (Quantifier, QuantifyRecordArgs (Expr Builtin) (Expr Builtin)) ->
  m (Expr Builtin)
compileTopLevelRecordQuantifier (q, QuantifyRecordArgs recordType binder body) = do
  boundEnv <- boundContextToEnv <$> getShrunkenContext
  let vArgs =
        QuantifyRecordArgs
          { quantifyRecordType = Unforced boundEnv recordType,
            quantifyRecordBinder = fmap (Unforced boundEnv) binder,
            quantifyRecordBody = Closure boundEnv body
          }
  fieldQuantifiers <- eraseRecordQuantifier mempty (q, vArgs)
  processExpr =<< unnormaliseInTensorCtx fieldQuantifiers

compileQuantifier ::
  (MonadDomain m) =>
  Provenance ->
  (Quantifier, QuantifyRatTensorArgs (Thunk Builtin) (Closure Builtin)) ->
  m (DisjunctAll (Expr Builtin))
compileQuantifier p (q, args) = do
  maybePartitions <- compileQuantifierInternal p (q, args)
  case maybePartitions of
    Trivial b -> do
      -- TODO add a warning
      return $ DisjunctAll [IBoolLiteral b]
    NonTrivial partitions -> do
      let disjunctedPartitions = partitionsToDisjuncts partitions
      traverse checkFinalPartitionUnconstrained disjunctedPartitions

checkFinalPartitionUnconstrained ::
  (MonadDomain m) =>
  Partition ->
  m (Expr Builtin)
checkFinalPartitionUnconstrained = \case
  (Nothing, Just value) -> return value
  (Nothing, Nothing) -> developerError "Found unexpected trivial partition"
  (Just {}, _) -> developerError "Constraints still unexpected present after compiling top-level quantifier"

compileQuantifierInternal ::
  (MonadDomain m) =>
  Provenance ->
  (Quantifier, QuantifyRatTensorArgs (Thunk Builtin) (Closure Builtin)) ->
  m (MaybeTrivial Partitions)
compileQuantifierInternal p (q, args) = case q of
  Exists -> compileExists p args
  Forall -> compileForall p args

compileForall ::
  (MonadDomain m) =>
  Provenance ->
  QuantifyRatTensorArgs (Thunk Builtin) (Closure Builtin) ->
  m (MaybeTrivial Partitions)
compileForall p args = do
  let notArgs = negateQuantifierBody args
  maybePartitions <- compileExists p notArgs
  case maybePartitions of
    Trivial b -> return $ Trivial $ not b
    NonTrivial partitions -> NonTrivial <$> notPartitions IDimNil partitions

compileExists ::
  (MonadDomain m) =>
  Provenance ->
  QuantifyRatTensorArgs (Thunk Builtin) (Closure Builtin) ->
  m (MaybeTrivial Partitions)
compileExists p (QuantifyRatTensorArgs pDims bDims binder closure domain) =
  logCompilerSection2 MaxDetail "convert-exists" $ do
    -- Extract the domain for the search
    lv <- getBinderDepth
    knownShape@(shapePrefix, _) <- extractKnownShape bDims

    dims' <- unnormaliseInTensorCtx bDims
    binder' <- traverse unnormaliseInTensorCtx binder

    -- Compile the body recursively into partitions
    addTensorBinderToContextLocally shapePrefix binder $ do
      userTensorVar <- lookupNestedTensorVariable $ UserTensorVariable $ TensorVariable $ SliceVariable lv
      let body = extendClosureWithBound closure binder lv
      maybePartitions <- compileBool body

      -- Compile those partitios
      case maybePartitions of
        Trivial b -> do
          -- TODO throw warning
          return $ Trivial b
        NonTrivial partitions -> do
          logDebug MaxDetail $ "number-of-partitions:" <+> pretty (numberOfPartitions partitions)
          xs <- traverse (compileConstraints p domain dims' knownShape binder' userTensorVar) (partitionsToDisjuncts partitions)
          pDims' <- unnormaliseInTensorCtx pDims
          disjunctMaybeTrivialPartitions pDims' xs

compileConstraints ::
  (MonadDomain m) =>
  Provenance ->
  QuantifierDomain ->
  Expr Builtin ->
  (KnownPrefixOfTensorShape, Thunk Builtin) ->
  Binder Builtin ->
  NestedSliceVariable ->
  Partition ->
  m (MaybeTrivial Partitions)
compileConstraints p quantifyDomain dims knownShape binder var (maybeConstraints, maybeRemainder) = do
  let (varName, _) = getNamedBinderInfo binder
  logCompilerSection2 MidDetail ("extracting bounds for" <+> quotePretty varName <+> "from partition") $ do
    -- Extract the constraints we can use to bound the variable
    logDebugM MidDetail $ do
      boundsDoc <- prettyFriendlyInCtx maybeConstraints
      return $
        "all-constraints:"
          <> lineIndent boundsDoc

    -- Extract the remaining body of the quantifier
    remainingBody <- case maybeRemainder of
      Just remainder -> return remainder
      Nothing -> do
        (ident, _p) <- ask
        logWarning $ BoundsOnlyQuantifier (nameOf ident) varName
        return $ IBoolLiteral True

    logDebugM MidDetail $ do
      shrunkenCtx <- toNamedBoundCtx <$> getShrunkenContext
      let remainderDoc = prettyFriendly $ WithContext remainingBody shrunkenCtx
      return $
        "remaining-expression:"
          <> lineIndent remainderDoc

    -- Find the bounds on the quantified variable from the constraints
    disjunctedTensorBounds <- findTensorBounds var maybeConstraints
    logDebug MaxDetail $ "number-of-constraint-partitions:" <+> pretty (length disjunctedTensorBounds)

    -- For each set of disjuncted bounds create a search expression.
    newPartitions <- forM disjunctedTensorBounds $ \(tensorBounds, remainingTree) -> logCompilerSection2 MaxDetail "flattening of constraint partition" $ do
      logDebugM MaxDetail $ do
        boundsDoc <- prettyFriendlyInCtx (BoundedValue var tensorBounds)
        return $ "all-variable-bounds:" <> lineIndent boundsDoc

      domain <- fourierMotzkinTensorBoundsElimination knownShape tensorBounds

      logDebugM MaxDetail $ do
        boundsDoc <- prettyFriendlyInCtx (BoundedValue var domain)
        return $ "final-domain:" <> lineIndent boundsDoc

      logDebugM MaxDetail $ do
        remDoc <- maybe (return "") (fmap lineIndent . prettyFriendlyInCtx) remainingTree
        return $ "remaining-constraints:" <> remDoc

      searchExpr <- compileSearch p quantifyDomain dims binder remainingBody domain
      return $ singletonPartition (remainingTree, Just searchExpr)
    NonTrivial <$> disjunctPartitions IDimNil newPartitions

compileSearch ::
  (MonadDomain m) =>
  Provenance ->
  QuantifierDomain ->
  Expr Builtin ->
  Binder Builtin ->
  Expr Builtin ->
  Domain TensorConstantValue ->
  m (Expr Builtin)
compileSearch p quantifyDomain dims binder closure (Domain lowerBound upperBound) = do
  -- Create the final expression
  -- NOTE that this is unsound as we discard the strictness information.
  lowerBound' <- unnormaliseInTensorCtx =<< foldConstant (lowerBoundValue lowerBound)
  upperBound' <- unnormaliseInTensorCtx =<< foldConstant (upperBoundValue upperBound)

  let spine =
        mkExpr accessSpine $
          SearchRatTensorArgs
            { searchDims = dims,
              searchLowerBound = liftDBIndices (-1) lowerBound',
              searchUpperBound = liftDBIndices (-1) upperBound',
              searchPredicate = Lam p binder closure
            }
  return $ normAppList (Builtin p (BuiltinFunction $ QuantifyRatTensor Exists quantifyDomain)) spine

findTensorBounds ::
  forall m.
  (MonadDomain m) =>
  NestedSliceVariable ->
  Maybe UserVariableConstraintTree ->
  m (DisjunctAll (TensorBounds TensorConstantValue, Maybe UserVariableConstraintTree))
findTensorBounds parentVar constraints =
  go (DisjunctAll [(emptyBounds, constraints)]) parentVar
  where
    go ::
      DisjunctAll (TensorBounds TensorConstantValue, Maybe UserVariableConstraintTree) ->
      NestedSliceVariable ->
      m (DisjunctAll (TensorBounds TensorConstantValue, Maybe UserVariableConstraintTree))
    go allBounds var = do
      result <- forM allBounds $ \(bounds, maybeTree) ->
        case maybeTree of
          Nothing ->
            return $ DisjunctAll [(bounds, Nothing)]
          Just tree -> do
            let tensorVar = TensorVariable $ toSliceVar parentVar
            let path = findSlicePath parentVar var
            let varInfo = VariableInfo tensorVar path
            disjunctedBoundsAndRemainders <- findAllBounds (findVarBound var varInfo) tree
            let finalBoundsAndRemainders = fmap (first (andBounds bounds)) disjunctedBoundsAndRemainders
            case childVariablesOf var of
              Nothing -> return finalBoundsAndRemainders
              Just childVariables -> foldM go finalBoundsAndRemainders childVariables
      return $ disjunctDisjuncts result

findVarBound ::
  (MonadDomain m) =>
  NestedSliceVariable ->
  VariableInfo ->
  UserVariableConstraint ->
  m (Maybe (TensorBounds TensorConstantValue))
findVarBound var VariableInfo {..} (NormalisedRelation rel expr)
  | not (expr `containsVariable` toSliceVar var) = return Nothing
  | otherwise = do
      (coef, expr') <- rearrangeExprToSolveFor (toSliceVar var) expr
      boundExpr <- tensorValueLinearExprToValue expr'
      return $ Just $ convertToTensorBounds slicePath rel coef boundExpr

tensorValueLinearExprToValue ::
  (MonadNorm Builtin m) =>
  LinearExpr SliceVariable TensorConstantValue ->
  m TensorConstantValue
tensorValueLinearExprToValue linearExpr = do
  let dims = tensorValueDims $ constantValue linearExpr
  let mkTerm (v, coeff) = mkTensorConstantValue dims (Finite coeff) (Forced $ VBoundVar (toLv v) [])
  linearExprToExpr id mkTerm (addConstants 1 1) linearExpr

--------------------------------------------------------------------------------
-- Constraint search
--------------------------------------------------------------------------------
-- Definitions

-- | Note that the constraints live in the extended tensor context, where as the remaining value lives
-- in the original unextended context.
type Partition = (Maybe UserVariableConstraintTree, Maybe (Expr Builtin))

andPartition :: (MonadDomain m) => Expr Builtin -> Partition -> Partition -> m Partition
andPartition dims (c1, v1) (c2, v2) = do
  let c = unionMaybeWith andBoolExpr c1 c2
  v <- unionMaybeWithM (\x y -> evalOrReconstructAnd $ TensorOp2Args dims x y) v1 v2
  return (c, v)

-- | Note that the constraints live in the extended tensor context, where as the remaining value lives
-- in the original unextended context.
type Partitions = Map (Maybe UserVariableConstraintTree) (Maybe (Expr Builtin))

prettyPartitionsM :: (MonadDomain m) => MaybeTrivial Partitions -> m (Doc a)
prettyPartitionsM partitions = do
  shrunkenCtx <- toNamedBoundCtx <$> getShrunkenContext
  fullCtx <- getNameContext
  let prettyTree t = prettyFriendly (WithContext t fullCtx)
  let prettyRemainder t = prettyFriendly (WithContext t shrunkenCtx)
  return $ prettyMaybeTrivial (prettyMap prettyTree prettyRemainder) partitions

singletonUnconstrainedPartition :: (MonadDomain m) => Thunk Builtin -> m Partitions
singletonUnconstrainedPartition nonDomainConstraint = do
  logDebugM MaxDetail $ do
    doc <- prettyFriendlyInCtx nonDomainConstraint
    return $ "Found non-domain constraint:" <+> doc
  convertedNonDomainConstraint <- unnormaliseInTensorCtx nonDomainConstraint
  return $ Map.singleton Nothing (Just convertedNonDomainConstraint)

singletonPartition :: Partition -> Partitions
singletonPartition (tree, value) = Map.singleton tree value

numberOfPartitions :: Partitions -> Int
numberOfPartitions = length

containsConstraints :: Partitions -> Bool
containsConstraints partitions = case Map.toList partitions of
  [(Nothing, _)] -> False
  _ -> True

notPartitions :: forall m. (MonadDomain m) => Expr Builtin -> Partitions -> m Partitions
notPartitions dims partitions = do
  -- Negate each individual partition
  negPartitions <- traverse notPartition $ partitionsToDisjuncts partitions
  -- Conjunct the results together
  result <- foldrM1 (andPartition dims) $ unDisjunctAll negPartitions
  -- Store in a single partition
  return $ singletonPartition result
  where
    notPartition :: Partition -> m Partition
    notPartition (constraintTree, value) = do
      notConstraintTree <- traverse (traverse notConstraint) constraintTree
      notValue <- traverse (evalOrReconstructNot . TensorOp1Args dims) value
      return (fmap flattenBoolExpr notConstraintTree, notValue)

    notConstraint :: UserVariableConstraint -> m (BooleanExpr UserVariableConstraint)
    notConstraint (NormalisedRelation rel expr) = do
      negExpr <- scaleExpr (-1) expr
      return $ case rel of
        OLe -> Query $ NormalisedRelation OLt negExpr
        OLt -> Query $ NormalisedRelation OLe negExpr
        OEq -> do
          let less = NormalisedRelation OLe expr
          let greater = NormalisedRelation OLe negExpr
          Disjunct $ DisjunctAll [Query less, Query greater]

partitionsToDisjuncts :: Partitions -> DisjunctAll Partition
partitionsToDisjuncts ps = case Map.toList ps of
  [] -> developerError "Empty partition"
  x : xs -> DisjunctAll $ x :| xs

disjunctPartitions :: (MonadDomain m) => Expr Builtin -> DisjunctAll Partitions -> m Partitions
disjunctPartitions dims (DisjunctAll (p :| ps)) = foldrM (orPartitions dims) p ps

disjunctMaybeTrivialPartitions :: (MonadDomain m) => Expr Builtin -> DisjunctAll (MaybeTrivial Partitions) -> m (MaybeTrivial Partitions)
disjunctMaybeTrivialPartitions dims = traverse (disjunctPartitions dims) . eliminateTrivialDisjunctions

orPartitions :: (MonadDomain m) => Expr Builtin -> Partitions -> Partitions -> m Partitions
orPartitions dims = unionWithM (unionMaybeWithM (\x y -> evalOrReconstructOr $ TensorOp2Args dims x y))

andPartitions :: (MonadDomain m) => Expr Builtin -> Partitions -> Partitions -> m Partitions
andPartitions dims p1 p2 = do
  disjuncts <- conjunctDisjunctsM (andPartition dims) (partitionsToDisjuncts p1) (partitionsToDisjuncts p2)
  return $ Map.fromList $ disjunctsToList disjuncts

--------------------------------------------------------------------------------
-- Search algorithm

-- | Tracks whether the value being searched contained a quantifier in it, and
-- is used to ensure we keep the compiled version of it, even if no constraints
-- were found for quantifiers above this point.
type CompiledQuantifier = Any

compileBool :: (MonadDomain m) => Thunk Builtin -> m (MaybeTrivial Partitions)
compileBool value = fst <$> runWriterT (compileBoolValue value)

compileBoolValue ::
  (MonadDomain m, MonadWriter CompiledQuantifier m) =>
  Thunk Builtin ->
  m (MaybeTrivial Partitions)
compileBoolValue value = logEntryAndExit value $ do
  forcedValue <- forceAndRewriteTensor value
  (result, compiledQuantifier) <- listen $ case toBoolValue forcedValue of
    -----------------------
    -- Useful base cases --
    -----------------------
    VCompareRatTensor args -> compileComparison args
    --------------------------
    -- Un-useful base cases --
    --------------------------
    VBoolLiteral b -> return $ Trivial b
    VCompareNat args -> traverse singletonUnconstrainedPartition =<< purifyNatComparison args
    VCompareIndex args -> traverse singletonUnconstrainedPartition =<< purifyIndexComparison args
    VBoolBoundVar {} -> NonTrivial <$> singletonUnconstrainedPartition value
    ---------------------
    -- Recursive cases --
    ---------------------
    VImplies args -> compileBoolValue $ elimImplies args
    VAnd args -> compileAnd args
    VOr args -> compileOr args
    VQuantifyRatTensor args -> do
      tell $ Any True
      compileQuantifierInternal mempty args
    VQuantifyRecord args -> compileBoolValue =<< eraseRecordQuantifier mempty args
    -------------------
    -- Blocked cases --
    -------------------
    VReduceAndTensor {} -> unblock forcedValue
    VReduceOrTensor {} -> unblock forcedValue
    VBoolTensorAt {} -> unblock forcedValue
    VBoolVectorAt {} -> unblock forcedValue
    VBoolParameter {} -> unblock forcedValue
    VBoolFoldList {} -> unblock forcedValue
    VBoolIf args -> compileBoolValue =<< unfoldIf args
    VNot args -> unblockWith (lowerNot unblockingActions args) (Forced forcedValue)

  -- In the case where we only return one partition with no constraints then
  -- we can just return the unnormalised result.
  case result of
    NonTrivial (Map.toList -> [(Nothing, _)])
      | not (getAny compiledQuantifier) -> NonTrivial <$> singletonUnconstrainedPartition value
    _ -> return result
  where
    unblock forced = unblockWith (unblockBoolExpr unblockingActions (Forced forced)) (Forced forced)

compileAnd ::
  (MonadDomain m, MonadWriter CompiledQuantifier m) =>
  TensorOp2Args (Thunk Builtin) ->
  m (MaybeTrivial Partitions)
compileAnd (TensorOp2Args dims e1 e2) = do
  dims' <- unnormaliseInTensorCtx dims
  c1 <- compileBoolValue e1
  c2 <- compileBoolValue e2
  andTrivialM (andPartitions dims') c1 c2

compileOr ::
  (MonadDomain m, MonadWriter CompiledQuantifier m) =>
  TensorOp2Args (Thunk Builtin) ->
  m (MaybeTrivial Partitions)
compileOr (TensorOp2Args dims e1 e2) = do
  dims' <- unnormaliseInTensorCtx dims
  c1 <- compileBoolValue e1
  c2 <- compileBoolValue e2
  orTrivialM (orPartitions dims') c1 c2

-- | A comparison may be compiled to a potential bound as long as:
-- * It does not contain any network applications (e.g. f x < 0.5)
-- * It does not compare slices from the same user tensor (e.g. x ! 0 < x ! 1)
compileComparison ::
  forall m.
  (MonadDomain m) =>
  (ComparisonOp, TensorComparisonArgs (Thunk Builtin)) ->
  m (MaybeTrivial Partitions)
compileComparison (op, args) =
  logCompilerSection2 MaxDetail "assertion compilation" $
    if op == Ne
      then traverse singletonUnconstrainedPartition =<< purifyNotEqualRatTensorComparison args
      else do
        blockedValueOrResult <- tryPurifyRatTensorComparison op args
        elimIfTree (compileBranch (tensorPointwiseDims args)) compileLeaf blockedValueOrResult
  where
    compileBranch ::
      UnforcedDims Builtin ->
      Thunk Builtin ->
      MaybeTrivial Partitions ->
      MaybeTrivial Partitions ->
      m (MaybeTrivial Partitions)
    compileBranch dims c x y = do
      dims' <- unnormaliseInTensorCtx dims
      c' <- compileBool c
      notC' <- compileBool (Forced <$> mkExpr accessNotTensor $ TensorOp1Args (Forced IDimNil) c)
      cAndx <- andTrivialM (andPartitions dims') c' x
      notCAndy <- andTrivialM (andPartitions dims') notC' y
      orTrivialM (orPartitions dims') cAndx notCAndy

    compileLeaf ::
      MaybeTrivial (Thunk Builtin, Maybe (Assertion TensorValueLinearExpr)) ->
      m (MaybeTrivial Partitions)
    compileLeaf = \case
      Trivial b -> return $ Trivial b
      NonTrivial (value, maybeEquivAssertion) ->
        NonTrivial <$> case maybeEquivAssertion of
          Nothing -> singletonUnconstrainedPartition value
          Just assertion
            | Map.null $ coefficients $ expression assertion -> singletonUnconstrainedPartition value
            | otherwise -> do
                let partitions = Map.singleton (Just (Query assertion)) Nothing
                logDebugM MaxDetail $ do
                  doc <- prettyFriendlyInCtx assertion
                  return $ "Found domain constraint:" <+> doc
                return partitions

-- | Unblocking a boolean value is a little complicated.
unblockWith ::
  forall m.
  (MonadDomain m, MonadWriter CompiledQuantifier m) =>
  ExceptT BlockingReason m (Thunk Builtin) ->
  Thunk Builtin ->
  m (MaybeTrivial Partitions)
unblockWith action defaultValue = do
  callDepth <- getCallDepth
  blockedOrUnblockedExpr <- runExceptT action
  case blockedOrUnblockedExpr of
    -- If we cannot unblock it return an unconstrained partition
    Left _blockingExpr -> do
      setCallDepth callDepth
      NonTrivial <$> singletonUnconstrainedPartition defaultValue
    Right unblockedExpr -> do
      -- If we can unblock it then try to continue compilation
      (maybePartitions, compiledQuantifier) <- listen $ compileBoolValue unblockedExpr
      case maybePartitions of
        NonTrivial partitions
          | not (containsConstraints partitions),
            not (getAny compiledQuantifier) ->
              NonTrivial <$> singletonUnconstrainedPartition defaultValue
        _ -> return maybePartitions

--------------------------------------------------------------------------------
-- Utils

extractKnownShape ::
  forall m.
  (MonadDomain m) =>
  Thunk Builtin ->
  m (KnownPrefixOfTensorShape, Thunk Builtin)
extractKnownShape value = do
  forcedValue <- forceThunk value
  case forcedValue of
    IDimCons d ds -> do
      forcedDim <- forceThunk d
      case forcedDim of
        INatLiteral n -> first (n :) <$> extractKnownShape ds
        _ -> return ([], value)
    _ -> return ([], value)

logEntryAndExit ::
  (MonadDomain m) =>
  Thunk Builtin ->
  m (MaybeTrivial Partitions) ->
  m (MaybeTrivial Partitions)
logEntryAndExit start action = do
  logDebugM MaxDetail $ do
    doc <- prettyFriendlyInCtx start
    return $ "search-enter:" <+> doc
  incrCallDepth
  result <- action
  decrCallDepth
  logDebugM MaxDetail $ do
    doc <- prettyPartitionsM result
    return $ "search-exit:" <+> lineIndent doc
  return result

currentPass :: Doc a
currentPass = "quantifier bounds extraction"
