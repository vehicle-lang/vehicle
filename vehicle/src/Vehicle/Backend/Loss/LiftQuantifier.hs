module Vehicle.Backend.Loss.LiftQuantifier
  ( compileHardBooleanTree,
    LiftedData,
  )
where

import Control.Monad (void)
import Control.Monad.Except (MonadError (..), runExceptT)
import Control.Monad.RWS (MonadReader, ask)
import Vehicle.Compile.Error
import Vehicle.Compile.LiftIf (unfoldIf)
import Vehicle.Compile.LowerNot (lowerNot, negateQuantifierBody, negateRecordQuantifierBody)
import Vehicle.Compile.Normalise.Builtin (elimImplies)
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Unblock (noUnblocking, unblockBoolExpr)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard hiding (And)
import Vehicle.Data.Code.BooleanExpr
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface.Args
import Vehicle.Data.Code.Interface.Operations
import Vehicle.Data.MaybeTrivial
import Vehicle.Data.Variable.Bound.Context.Name (prettyFriendlyInCtx)
import Vehicle.Data.Variable.Bound.Context.Name.Class
import Vehicle.Data.Variable.Free.Context (MonadFreeContext)
import Vehicle.Verify.Specification (Property, QuerySet (..))

type QuantifierData = (Quantifier, Either (UnforcedDims Builtin, UnforcedDims Builtin) (UnforcedType Builtin), UnforcedBinder Builtin)

type LiftedData = ([QuantifierData], Thunk Builtin)

type LiftedBinders = [UnforcedBinder Builtin]

type LeafDisjunction = MaybeTrivial (DisjunctAll LiftedData)

type MonadLiftQuantifiers m =
  ( MonadBackend m,
    MonadFreeContext Builtin m,
    MonadNameContext m,
    MonadReader DeclProvenance m
  )

compileHardBooleanTree ::
  forall m.
  (MonadLiftQuantifiers m) =>
  Thunk Builtin ->
  m (Property LiftedData)
compileHardBooleanTree value = do
  forcedValue <- forceThunk value
  case toBoolValue forcedValue of
    VBoolLiteral bool -> return $ Trivial bool
    VAnd (TensorOp2Args _ arg1 arg2) -> andTrivial andBoolExpr <$> compileHardBooleanTree arg1 <*> compileHardBooleanTree arg2
    VOr (TensorOp2Args _ arg1 arg2) -> orTrivial orBoolExpr <$> compileHardBooleanTree arg1 <*> compileHardBooleanTree arg2
    VNot args -> compileHardBooleanTree =<< notResult args
    VQuantifyRatTensor (quantifier, args) -> do
      case quantifier of
        -- If a universal quantifier is encountered, convert it to `not exists not` ...
        -- then call liftQuantifiers on `exists not ...`
        Forall -> do
          let negatedBody = negateQuantifierBody args
          let existsExpr = Forced $ mkExpr accessQuantifyRatTensor (Exists, negatedBody)
          leafDisjunction <- liftQuantifiers (existsExpr, [])
          case leafDisjunction of
            NonTrivial disjuncts -> return $ NonTrivial $ Query $ QuerySet True disjuncts
            Trivial bool -> return $ Trivial $ not bool
        Exists -> do
          leafDisjunction <- liftQuantifiers (Forced forcedValue, [])
          case leafDisjunction of
            NonTrivial disjuncts -> return $ NonTrivial $ Query $ QuerySet False disjuncts
            Trivial bool -> return $ Trivial bool
    VQuantifyRecord (quantifier, args) -> do
      case quantifier of
        Forall -> do
          let negatedBody = negateRecordQuantifierBody args
          let existsExpr = Forced $ mkExpr accessQuantifyRecord (Exists, negatedBody)
          leafDisjunction <- liftQuantifiers (existsExpr, [])
          case leafDisjunction of
            NonTrivial disjuncts -> return $ NonTrivial $ Query $ QuerySet True disjuncts
            Trivial bool -> return $ Trivial $ not bool
        Exists -> do
          leafDisjunction <- liftQuantifiers (Forced forcedValue, [])
          case leafDisjunction of
            NonTrivial disjuncts -> return $ NonTrivial $ Query $ QuerySet False disjuncts
            Trivial bool -> return $ Trivial bool
    VBoolIf args -> compileHardBooleanTree =<< unfoldIf args
    VImplies args -> compileHardBooleanTree $ elimImplies args
    VCompareIndex _ -> unblock
    VCompareNat _ -> unblock
    VCompareRatTensor _ -> unblock
    VBoolVectorAt {} -> unblock
    VBoolFoldList {} -> unblock
    VReduceAndTensor {} -> unblock
    VReduceOrTensor {} -> unblock
    VBoolTensorAt {} -> unblock
    VBoolParameter {} -> unblock
  where
    unblock :: m (Property LiftedData)
    unblock = do
      errorOrResult <- runExceptT $ unblockBoolExpr noUnblocking value
      case errorOrResult of
        Left _ -> do
          declProv <- ask
          throwError $ UnableToLiftQuantifiersInProperty declProv
        Right result -> compileHardBooleanTree result

liftQuantifiers ::
  forall m.
  (MonadLiftQuantifiers m) =>
  (Thunk Builtin, LiftedBinders) ->
  m LeafDisjunction
liftQuantifiers (value, liftedBinders) = logEntryAndExit value $ do
  forcedValue <- forceThunk value
  case toBoolValue forcedValue of
    VBoolLiteral bool -> return $ Trivial bool
    VAnd args -> andResult args liftedBinders
    VOr args -> orResult args liftedBinders
    VNot args -> do
      result <- notResult args
      liftQuantifiers (result, liftedBinders)
    VQuantifyRatTensor (q, QuantifyRatTensorArgs pDims bDims binder closure) -> liftQuantifier q (Left (pDims, bDims)) binder closure liftedBinders
    VQuantifyRecord (q, QuantifyRecordArgs typ binder closure) -> liftQuantifier q (Right typ) binder closure liftedBinders
    VCompareIndex _ -> do
      newExpr <- updateVarLevels liftedBinders value
      return $ NonTrivial $ DisjunctAll [([], newExpr)]
    VCompareNat _ -> do
      newExpr <- updateVarLevels liftedBinders value
      return $ NonTrivial $ DisjunctAll [([], newExpr)]
    VCompareRatTensor _ -> do
      newExpr <- updateVarLevels liftedBinders value
      return $ NonTrivial $ DisjunctAll [([], newExpr)]
    VBoolIf args -> do
      unfolded <- unfoldIf args
      liftQuantifiers (unfolded, liftedBinders)
    VImplies args -> liftQuantifiers (elimImplies args, liftedBinders)
    VBoolVectorAt {} -> unblock
    VBoolFoldList {} -> unblock
    VReduceAndTensor {} -> unblock
    VReduceOrTensor {} -> unblock
    VBoolTensorAt {} -> unblock
    VBoolParameter {} -> unblock
  where
    unblock :: m LeafDisjunction
    unblock = do
      errorOrResult <- runExceptT $ unblockBoolExpr noUnblocking value
      case errorOrResult of
        Left _ -> do
          -- TODO: In order for this to be sound, we need to check that there are no quantifiers in value
          newExpr <- updateVarLevels liftedBinders value
          return $ NonTrivial $ DisjunctAll [([], newExpr)]
        Right result -> liftQuantifiers (result, liftedBinders)

notResult ::
  (MonadLiftQuantifiers m) =>
  TensorOp1Args (Thunk Builtin) ->
  m (Thunk Builtin)
notResult args = do
  errorOrResult <- runExceptT $ lowerNot noUnblocking args
  case errorOrResult of
    Left _ -> do
      declProv <- ask
      throwError $ UnableToLiftQuantifiersInProperty declProv
    Right result -> return result

andResult ::
  forall m.
  (MonadLiftQuantifiers m) =>
  TensorOp2Args (Thunk Builtin) ->
  LiftedBinders ->
  m LeafDisjunction
andResult (TensorOp2Args dims arg1 arg2) liftedBinders = do
  arg1' <- liftQuantifiers (arg1, liftedBinders)
  case arg1' of
    NonTrivial disjuncts -> do
      things <- traverse (`compileRHS` arg2) disjuncts
      let eliminateTrivial = eliminateTrivialDisjunctions things
      case eliminateTrivial of
        NonTrivial disjuncts' -> return $ NonTrivial $ disjunctDisjuncts disjuncts'
        Trivial True -> return arg1'
        Trivial False -> return $ Trivial False
    Trivial False -> return $ Trivial False
    Trivial True -> liftQuantifiers (arg2, liftedBinders)
  where
    compileRHS :: (MonadLiftQuantifiers m) => LiftedData -> Thunk Builtin -> m LeafDisjunction
    compileRHS leftLiftedData@(leftQuantifiers, _) arg = do
      leafDisjunctionRHS <- liftQuantifiers (arg, liftedBinders ++ fmap (\(_, _, binder) -> binder) leftQuantifiers)
      case leafDisjunctionRHS of
        NonTrivial disjuncts -> return $ NonTrivial $ fmap (constructAnd leftLiftedData) disjuncts
        Trivial True -> return $ NonTrivial $ DisjunctAll [leftLiftedData]
        Trivial False -> return $ Trivial False

    constructAnd :: LiftedData -> LiftedData -> LiftedData
    constructAnd (quantifiersLeft, leftExpr) (quantifiersRight, rightExpr) =
      ( quantifiersLeft ++ quantifiersRight,
        Forced $ mkExpr accessAndTensor (TensorOp2Args dims leftExpr rightExpr)
      )

orResult ::
  (MonadLiftQuantifiers m) =>
  TensorOp2Args (Thunk Builtin) ->
  LiftedBinders ->
  m LeafDisjunction
orResult (TensorOp2Args _ arg1 arg2) liftedBinders = do
  arg1' <- liftQuantifiers (arg1, liftedBinders)
  arg2' <- liftQuantifiers (arg2, liftedBinders)
  return $ orTrivial (<>) arg1' arg2'

lowerQuantifier ::
  QuantifierData ->
  LiftedData ->
  LiftedData
lowerQuantifier quantifierData (quantifiers, expr) = (quantifierData : quantifiers, expr)

liftQuantifier ::
  (MonadLiftQuantifiers m) =>
  Quantifier ->
  Either (Thunk Builtin, Thunk Builtin) (UnforcedType Builtin) ->
  UnforcedBinder Builtin ->
  Closure Builtin ->
  LiftedBinders ->
  m LeafDisjunction
liftQuantifier q quantifierType binder closure liftedBinders = case q of
  Forall -> do
    declProv <- ask
    throwError $ UnableToLiftQuantifiersInProperty declProv
  Exists -> do
    lv <- getBinderDepth
    let normBody = extendClosureWithBound closure binder lv
    let quantifierData = (q, quantifierType, binder)
    leafDisjunction <- addNameToContext binder $ liftQuantifiers (normBody, liftedBinders)
    case leafDisjunction of
      NonTrivial disjuncts -> return $ NonTrivial $ fmap (lowerQuantifier quantifierData) disjuncts
      Trivial bool -> return $ Trivial bool

updateVarLevels ::
  (MonadLiftQuantifiers m) =>
  LiftedBinders ->
  Thunk Builtin ->
  m (Thunk Builtin)
updateVarLevels liftedBinders value = do
  forcedValue <- forceThunk value
  Forced <$> case forcedValue of
    VFreeVar ident spine -> VFreeVar ident <$> traverseArgs (updateVarLevels liftedBinders) spine
    VBuiltin ident spine -> VBuiltin ident <$> traverseArgs (updateVarLevels liftedBinders) spine
    VUniverse args -> return $ VUniverse args
    VBoundVar lv spine -> do
      let lv' = lv + Lv (length liftedBinders)
      VBoundVar lv' <$> traverseArgs (updateVarLevels liftedBinders) spine
    VPi binder closure -> do
      binder' <- traverse (updateVarLevels liftedBinders) binder
      closure' <- updateVarLevelsInClosure liftedBinders closure
      return $ VLam binder' closure'
    VLam binder closure -> do
      binder' <- traverse (updateVarLevels liftedBinders) binder
      closure' <- updateVarLevelsInClosure liftedBinders closure
      return $ VLam binder' closure'
    VRecord i fs -> VRecord i <$> traverse (updateVarLevels liftedBinders) fs
    VRecordAcc typ record field spine -> do
      typ' <- updateVarLevels liftedBinders typ
      record' <- updateVarLevels liftedBinders record
      VRecordAcc typ' record' field <$> traverseArgs (updateVarLevels liftedBinders) spine

updateVarLevelsInClosure ::
  (MonadLiftQuantifiers m) =>
  LiftedBinders ->
  Closure Builtin ->
  m (Closure Builtin)
updateVarLevelsInClosure binders (Closure (BoundEnv env) body) = do
  let newEnv = env ++ fmap (\(binder, lv) -> (void binder, Forced $ VBoundVar lv [])) (reverse $ zip binders [0 ..])
  return $ Closure (BoundEnv newEnv) body

logEntryAndExit ::
  (MonadLiftQuantifiers m) =>
  Thunk Builtin ->
  m LeafDisjunction ->
  m LeafDisjunction
logEntryAndExit start action = do
  logDebugM MaxDetail $ do
    doc <- prettyFriendlyInCtx start
    return $ "lift-enter:" <+> doc
  incrCallDepth
  result <- action
  decrCallDepth
  logDebugM MaxDetail $ do
    -- doc <- prettyFriendlyInCtx result
    return "lift-exit:" -- <+> lineIndent doc
  return result
