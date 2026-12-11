module Vehicle.Compile.Type.Monad
  ( MonadTypeChecker (..),
    TypeCheckerState,
    -- Top-level interface
    runTypeCheckerTInitially,
    runTypeCheckerTHypothetically,
    adoptHypotheticalState,
    -- Meta variables
    freshMetaExpr,
    freshSolutionMeta,
    getMetaType,
    getMetaCtx,
    getMetaProvenance,
    getUnsolvedMetas,
    solveMeta,
    getMetasLinkedToMetasIn,
    prettyMeta,
    substMetaVariables,
    -- Constraints
    runConstraintSolver,
    copyContext,
    createFreshInstanceConstraint,
    createFreshApplicationConstraint,
    createFailedApplicationConstraint,
    createDerivedInstanceConstraint,
    getActiveConstraints,
    getActiveUnificationConstraints,
    getActiveInstanceConstraints,
    setInstanceConstraints,
    setUnificationConstraints,
    addUnificationConstraints,
    addInstanceToInstanceDatabase,
    TelescopeType (..),
    instantiateTelescope,
    -- Other
    resetDeclState,
    logUnsolvedUnknowns,
    findFirstConstraint,
    checkAllConstraintsSolved,
    forceThunkWithMetas,
    forceApplicationHeadType,
    forceApplicationWithMetas,
  )
where

import Control.Monad (filterM, unless, when)
import Control.Monad.Except (MonadError (..))
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Proxy (Proxy (..))
import Data.Sequence (Seq, (><), pattern Empty, pattern (:<|))
import Data.Sequence qualified as Seq
import Vehicle.Compile.Error (FrontendError (..), MonadFrontend)
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (PrettyExternal, prettyExternal, prettyVerbose)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta (MetaSet)
import Vehicle.Compile.Type.Meta.Substitution qualified as MetaSubstitution
import Vehicle.Compile.Type.Meta.Variable (MetaInfo (..), addMetaSolution, solvedMetaInfos, unsolvedMetaInfos)
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Compile.Type.Monad.Instance
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin (..))
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.ModuleInterface
import Vehicle.Data.Variable.Bound.Context.Generic

runTypeCheckerTInitially ::
  (MonadFrontend m, TypableBuiltin builtin, PrintableBuiltin builtin, Show builtin) =>
  InstanceDatabase builtin ->
  ImportedModuleContext builtin ->
  TypeCheckerT builtin m a ->
  m (a, ModuleTypingInterface builtin, FreeCtx builtin)
runTypeCheckerTInitially builtinInstances importedCtx e = do
  let initialState = emptyTypeCheckerState builtinInstances importedCtx
  (outcome, finalState) <- runTypeCheckerT initialState e
  case outcome of
    Left err -> throwError [TypeError err]
    Right result ->
      return (result, currentModuleInterface finalState, currentFreeCtx finalState)

-- | Runs a hypothetical computation in the type-checker,
-- returning either an error or the resulting state of the type-checker.
-- The computation counts as failing if it either throws an error or records
-- any new errors (see `recordTypingError`).
runTypeCheckerTHypothetically ::
  forall builtin m a.
  (MonadTypeChecker builtin m) =>
  TypeCheckerT builtin m a ->
  m (Either (TypingError builtin) (a, TypeCheckerState builtin))
runTypeCheckerTHypothetically e = do
  callDepth <- getCallDepth
  state <- getTypeCheckerState
  let numberOfExistingErrors = Seq.length (recordedErrors (currentDeclState state))
  (result, finalState) <- runTypeCheckerT state e
  let finalDeclState = currentDeclState finalState
  -- The hypothetical state is about to be discarded, so substitute the
  -- meta-variable solutions found within it into the error now. They
  -- would otherwise be lost and the user would be shown unsolved metas.
  let substError = MetaSubstitution.substMetas (metaVariableCtx finalDeclState)
  case result of
    Left err -> do
      -- If we errored then reset the call depth so logging is not disrupted.
      setCallDepth callDepth
      Left <$> substError err
    Right value -> case Seq.lookup numberOfExistingErrors (recordedErrors finalDeclState) of
      Nothing -> return $ Right (value, finalState)
      Just firstNewError -> Left <$> substError firstNewError

-- | Accepts the hypothetical outcome of the type-checker.
adoptHypotheticalState :: (MonadTypeChecker builtin m) => TypeCheckerState builtin -> m ()
adoptHypotheticalState = modifyTypeCheckerState . const

freshMetaExpr ::
  forall builtin m.
  (MonadTypeChecker builtin m, TypableBuiltin builtin) =>
  Provenance ->
  Type builtin ->
  Relevance ->
  BoundCtx (Type builtin) ->
  m (Expr builtin)
freshMetaExpr p t relevance boundCtx = do
  let ctx = if useDependentMetas (Proxy @builtin) then boundCtx else mempty
  snd <$> freshMeta p t relevance ctx

freshSolutionMeta ::
  (MonadTypeChecker builtin m) =>
  Provenance ->
  Type builtin ->
  Relevance ->
  BoundCtx (Type builtin) ->
  m (MetaID, Expr builtin)
freshSolutionMeta = freshMeta

createFreshApplicationConstraint ::
  forall builtin m.
  (MonadTypeChecker builtin m) =>
  BoundCtx (Type builtin) ->
  ArgInsertionProblem builtin ->
  MetaSet ->
  m (Expr builtin, Type builtin)
createFreshApplicationConstraint ctx problem blockingMetas = do
  (WithContext constraint context, result) <- newApplicationConstraint ctx problem
  let blockedConstraint = WithContext constraint (blockCtxOn blockingMetas context)
  addApplicationConstraint blockedConstraint
  return result

-- | Records that an argument insertion problem can never be solved. Returns
-- fresh meta-variables standing in for the application and its type, so that
-- type-checking can continue.
createFailedApplicationConstraint ::
  forall builtin m.
  (MonadTypeChecker builtin m) =>
  BoundCtx (Type builtin) ->
  ArgInsertionProblem builtin ->
  TypingError builtin ->
  m (Expr builtin, Type builtin)
createFailedApplicationConstraint ctx problem err = do
  (WithContext constraint context, result) <- newApplicationConstraint ctx problem
  recordFailedConstraint err (WithContext (ApplicationConstraint constraint) context)
  return result

-- | Creates an application constraint for the problem, along with the
-- meta-variables that stand for the solution and its type.
newApplicationConstraint ::
  forall builtin m.
  (MonadTypeChecker builtin m) =>
  BoundCtx (Type builtin) ->
  ArgInsertionProblem builtin ->
  m (WithContext (ApplicationConstraint builtin), (Expr builtin, Type builtin))
newApplicationConstraint ctx problem = do
  let p = provenanceOf $ originalFun problem
  (finalTypeID, finalType) <- freshSolutionMeta p (TypeUniverse p 0) Relevant ctx
  (finalExprID, finalExpr) <- freshSolutionMeta p finalType Relevant ctx

  let constraint =
        InferArgs
          { exprSolution = finalExprID,
            typeSolution = finalTypeID,
            argInsertionProblem = problem
          }

  context <- createFreshConstraintCtx p ctx
  return (WithContext constraint context, (finalExpr, finalType))

-- | Adds an entirely new instance constraint (as opposed to one
-- derived from another constraint).
createFreshInstanceConstraint ::
  forall builtin m.
  (MonadTypeChecker builtin m, NormalisableBuiltin builtin) =>
  Bool ->
  BoundCtx (Type builtin) ->
  Provenance ->
  InstanceConstraintOrigin builtin ->
  Relevance ->
  Type builtin ->
  m (Expr builtin)
createFreshInstanceConstraint auxiliaryConstraint boundCtx p origin relevance tcExpr = do
  let env = boundContextToEnv boundCtx
  (metaID, metaExpr) <- freshSolutionMeta p tcExpr relevance boundCtx

  context <- createFreshConstraintCtx p boundCtx
  let nTCExpr = Unforced env tcExpr
  goal <- parseInstanceGoal boundCtx nTCExpr
  let constraint = Resolve origin metaID relevance Nothing goal
  let constraintWithCtx = WithContext constraint context

  if auxiliaryConstraint
    then addAuxiliaryInstanceConstraints [constraintWithCtx]
    else addInstanceConstraints [constraintWithCtx]

  return metaExpr

-- | Creates an instance constraint as a subgoal of an existing instance constraint.
createDerivedInstanceConstraint ::
  (MonadTypeChecker builtin m) =>
  (ConstraintContext builtin, InstanceConstraintOrigin builtin) ->
  Relevance ->
  ThunkWithMetas builtin ->
  m (Expr builtin, WithContext (InstanceConstraint builtin))
createDerivedInstanceConstraint (ctx, origin) relevance t = do
  let p = provenanceOf ctx
  let dbLevel = contextDBLevel ctx
  let newTypeClassExpr = unnormalise dbLevel t
  (metaID, metaExpr) <- freshSolutionMeta p newTypeClassExpr relevance (boundContextOf ctx)
  goal <- parseInstanceGoal (boundContextOf ctx) t
  let newConstraint = Resolve origin metaID relevance Nothing goal

  newCtx <- copyContext ctx Nothing
  return (metaExpr, WithContext newConstraint newCtx)

parseInstanceGoal ::
  forall builtin m.
  (MonadTypeChecker builtin m, PrintableBuiltin builtin) =>
  BoundCtx (Type builtin) ->
  ThunkWithMetas builtin ->
  m (InstanceGoal builtin)
parseInstanceGoal ctx originalValue = go [] originalValue
  where
    go :: Telescope builtin -> ThunkWithMetas builtin -> m (InstanceGoal builtin)
    go telescope value = do
      (forcedValue, _) <- forceThunkWithMetas (toNamedBoundCtx ctx) value
      case forcedValue of
        VBuiltin b spine -> return $ InstanceGoal telescope (Right b) spine
        VFreeVar b spine -> return $ InstanceGoal telescope (Left b) spine
        VPi binder _body | not (isExplicit binder) -> developerError "Instance goals with telescopes not yet supported"
        _ -> developerError $ "Malformed instance goal" <+> prettyVerbose originalValue

addInstanceToInstanceDatabase ::
  forall builtin m.
  (MonadTypeChecker builtin m) =>
  Decl builtin ->
  Maybe InstancePriority ->
  m ()
addInstanceToInstanceDatabase decl priority =
  case decl of
    DefFunction p ident _ t _ -> do
      let candidate = InstanceCandidate t (FreeVar p ident) priority
      instanceHead <- findValidInstanceHead (identifierOf decl, provenanceOf decl) candidate
      modifyTypeCheckerState $ \state ->
        state
          { currentModuleInterface =
              (currentModuleInterface state)
                { instanceDatabase =
                    insertInstanceIntoDatabase
                      instanceHead
                      candidate
                      (instanceDatabase $ currentModuleInterface state)
                }
          }
    _ -> developerError "Malformed instance declaration"

findValidInstanceHead ::
  forall builtin m.
  (MonadTypeChecker builtin m) =>
  DeclProvenance ->
  InstanceCandidate builtin ->
  m (InstanceHead builtin)
findValidInstanceHead declProv candidate = do
  let expr = candidateExpr candidate
  case findInstanceGoalHead expr of
    Left _err -> throwError $ InvalidInstanceHead declProv expr
    Right instanceHead -> case instanceHead of
      Left typeClassIdent -> do
        typeClassDecl <- getDecl (Proxy @builtin) typeClassIdent
        unless (isTypeClassDecl typeClassDecl) $ do
          throwError $ NonTypeClassInstanceHead (Proxy @builtin) declProv typeClassIdent
        return instanceHead
      Right _builtin -> return instanceHead

solveMeta ::
  forall builtin m.
  (MonadTypeChecker builtin m, NormalisableBuiltin builtin) =>
  MetaID ->
  Expr builtin ->
  BoundCtx (Type builtin) ->
  m ()
solveMeta meta solution solutionCtx = do
  metaInfo <- getMetaInfo meta
  maybeExistingSolution <- getMetaSolution @builtin meta
  case maybeExistingSolution of
    Just existing ->
      developerError $
        "meta-variable"
          <+> pretty meta
          <+> "already solved as"
          <+> line
          <> indent 2 (squotes (prettyVerbose (unnormalised existing)))
          <> line
          <> "but is being re-solved as"
            <+> line
          <> indent 2 (squotes (prettyVerbose solution))
          <> line
          <> "in context" <+> pretty (toNamedBoundCtx solutionCtx)
    Nothing -> do
      let abstractedSolution = abstractOverCtx (metaCtx metaInfo) solution
      let env = boundContextToEnv solutionCtx
      let normAbstractedSolution = Unforced env abstractedSolution
      let gluedSolution = Glued abstractedSolution normAbstractedSolution

      logDebug MaxDetail $
        "solved"
          <+> pretty meta
          <+> "as"
          <+> prettyExternal (WithContext solution (toNamedBoundCtx solutionCtx))

      modifyTypeCheckerDeclState $ \state ->
        state
          { metaVariableCtx = addMetaSolution gluedSolution meta (metaVariableCtx state)
          }

-- | Attempts to solve as many constraints as possible. Takes in
-- the set of meta-variables solved since the solver was last run and outputs
-- the set of meta-variables solved during this run.
runConstraintSolver ::
  forall builtin m constraint.
  (MonadTypeChecker builtin m, TypableBuiltin builtin, PrettyExternal (Contextualised constraint (ConstraintContext builtin))) =>
  m (Seq (Contextualised constraint (ConstraintContext builtin))) ->
  (Seq (Contextualised constraint (ConstraintContext builtin)) -> m ()) ->
  (Contextualised constraint (ConstraintContext builtin) -> m ()) ->
  Bool ->
  Proxy builtin ->
  m ()
runConstraintSolver getConstraints setConstraints attemptToSolveConstraint topLevel proxy = do
  unsolvedConstraints <- getConstraints
  if null unsolvedConstraints
    then logDebug MaxDetail "No constraints found"
    else do
      when topLevel $ logUnsolvedUnknowns proxy
      loop 0
  where
    loop :: Int -> m ()
    loop loopNumber = do
      unsolvedConstraints <- getConstraints
      if null unsolvedConstraints
        then return mempty
        else do
          isUnblocked <- getIsUnblockedFn

          case findFirstConstraint isUnblocked unsolvedConstraints of
            Nothing -> return mempty
            Just (unblockedConstraint, remainingConstraints) -> do
              -- We have made useful progress so start a new pass
              setConstraints remainingConstraints

              logCompilerSection MaxDetail ("trying:" <+> prettyExternal unblockedConstraint) $
                attemptToSolveConstraint unblockedConstraint

              loop (loopNumber + 1)

logUnsolvedUnknowns :: forall builtin m. (MonadTypeChecker builtin m, NormalisableBuiltin builtin) => Proxy builtin -> m ()
logUnsolvedUnknowns _proxy = do
  logDebugM MaxDetail $ do
    maybeDecl <- getCurrentDecl @builtin
    metaVarCtx <- getMetaVariableCtx @builtin
    updatedMetaVarCtx <- substMetaVariables @builtin metaVarCtx

    unsolvedConstraints <- getActiveConstraints @builtin

    isUnblocked <- getIsUnblockedFn
    let (unblockedConstraints, blockedConstraints) = Seq.partition isUnblocked unsolvedConstraints
    let constraintsDoc =
          "unsolved-blocked-constraints:"
            <> line
            <> indent 2 (prettyConstraints blockedConstraints)
            <> line
            <> "unsolved-unblocked-constraints:"
            <> line
            <> indent 2 (prettyConstraints unblockedConstraints)
            <> line

    let declDoc = case maybeDecl of
          Nothing -> ""
          Just decl ->
            "current-decl:"
              <> line
              <> indent 2 (prettyExternal decl)
              <> line

    let solvedMetas = solvedMetaInfos updatedMetaVarCtx
    let unsolvedMetas = unsolvedMetaInfos updatedMetaVarCtx

    return $
      "solved-metas:"
        <> line
        <> indent 2 (prettyVerbose solvedMetas)
        <> line
        <> "unsolved-metas:"
        <> line
        <> indent 2 (prettyVerbose unsolvedMetas)
        <> line
        <> constraintsDoc
        <> declDoc

prettyConstraints :: (Foldable t, PrintableBuiltin builtin) => t (WithContext (Constraint builtin)) -> Doc a
prettyConstraints constraints = do
  let sortedConstraints = sortOn (constraintID . contextOf) (toList constraints)
  let pairs = fmap prettyExternal sortedConstraints
  prettySetLike pairs

-- | Find the first constraint satisfying `p` appending all the constraints that don't satisfy it to
-- the end of the list, so we don't search through them again immediately next time.
findFirstConstraint :: forall a. (a -> Bool) -> Seq a -> Maybe (a, Seq a)
findFirstConstraint p xs = do
  i <- Seq.findIndexL p xs
  let (seen, rest) = Seq.splitAt i xs
  case rest of
    found :<| unseen -> Just (found, unseen >< seen)
    Empty -> Nothing

checkAllConstraintsSolved ::
  (Foldable t, MonadTypeChecker builtin m, Eq builtin, NormalisableBuiltin builtin) =>
  Proxy builtin ->
  m (t (Contextualised constraint (ConstraintContext builtin))) ->
  (constraint -> Constraint builtin) ->
  m ()
checkAllConstraintsSolved proxy getConstraints toConstraint = do
  allConstraints <- getConstraints
  let constraints = mapObject toConstraint <$> toList allConstraints

  -- Constraints that are unsolved only because another constraint failed
  -- are not reported, as the failure itself has already been recorded.
  affectedMetas <- getMetasAffectedByFailedConstraints proxy
  unaffectedConstraints <- filterM (isUnaffectedBy proxy affectedMetas . objectIn) constraints

  case unaffectedConstraints of
    [] -> return ()
    (c : cs) -> throwError $ UnsolvedConstraints (c :| cs)

data TelescopeType
  = InstanceTelescope
  | RecordTelescope

instantiateTelescope ::
  (MonadTypeChecker builtin m, TypableBuiltin builtin) =>
  TelescopeType ->
  (Binder builtin -> m (Expr builtin)) ->
  BoundCtx (Type builtin) ->
  (Type builtin, Expr builtin) ->
  m (Type builtin, Expr builtin, [Arg builtin])
instantiateTelescope telescopeType createFreshInstance boundCtx = \case
  (Pi _ piBinder exprBody, solution) -> do
    let binderProvenance = provenanceOf piBinder
    let binderType = typeOf piBinder
    let binderRelevance = relevanceOf piBinder

    newArg <- case visibilityOf piBinder of
      Explicit {} -> case telescopeType of
        InstanceTelescope -> developerError "Should not have an explicit argument in instance goal telescope"
        RecordTelescope -> freshMetaExpr binderProvenance binderType binderRelevance boundCtx
      Implicit {} ->
        freshMetaExpr binderProvenance binderType binderRelevance boundCtx
      Instance {} -> do
        createFreshInstance piBinder

    let exprBodyResult = newArg `substDBInto` exprBody
    let solutionBodyResult = case solution of
          -- If the solution is a lambda then beta-reduce it directly...
          Lam _ _solutionBinder solutionBody -> newArg `substDBInto` solutionBody
          -- ...otherwise apply it to the new argument.
          _ -> normAppList solution [argFromBinder piBinder newArg]
    (typ', body', args) <- instantiateTelescope telescopeType createFreshInstance boundCtx (exprBodyResult, solutionBodyResult)
    return (typ', body', argFromBinder piBinder newArg : args)
  (typ, body) -> return (typ, body, [])

-- | Forces the type as far as possible using the current solutions to the
-- meta-variables, returning it along with the meta-variables that block it
-- from being forced any further.
forceApplicationHeadType ::
  (MonadTypeChecker builtin m) =>
  BoundCtx (Type builtin) ->
  Type builtin ->
  m (Type builtin, MetaSet)
forceApplicationHeadType ctx typ = do
  let normType = Unforced (boundContextToEnv ctx) typ
  (forcedType, blockingMetas) <- forceThunkWithMetas (toNamedBoundCtx ctx) normType
  return (unnormalise (boundCtxLv ctx) forcedType, blockingMetas)
