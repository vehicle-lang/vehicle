module Vehicle.Compile.Type.Constraint.ApplicationSolver
  ( runApplicationSolver,
    solveArgInsertionProblem,
    ArgInsertionProblemSolution (..),
    ExprChecker,
  )
where

import Data.Proxy (Proxy)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal, prettyVerbose)
import Vehicle.Compile.Type.Constraint.Core
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta (MetaSet)
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Compile.Type.System
import Vehicle.Data.Variable.Bound.Context.Generic

-- | Attempts to solve as many type-class constraints as possible.
runApplicationSolver :: (TCM builtin m) => ExprChecker builtin m -> Proxy builtin -> m ()
runApplicationSolver checkExpr proxy = do
  logCompilerSection2 MaxDetail "application solver run" $
    runConstraintSolver
      getActiveApplicationConstraints
      setApplicationConstraints
      (solveApplicationConstraint checkExpr)
      True
      proxy

solveApplicationConstraint ::
  (TCM builtin m) =>
  ExprChecker builtin m ->
  WithContext (ApplicationConstraint builtin) ->
  m ()
solveApplicationConstraint checkExpr (WithContext InferArgs {..} ctx) = do
  let boundCtx = boundContextOf ctx
  result <- solveArgInsertionProblem checkExpr boundCtx argInsertionProblem
  case result of
    ArgInsertionSolved finalExpr finalType -> do
      solveMeta exprSolution finalExpr boundCtx
      solveMeta typeSolution finalType boundCtx
    ArgInsertionBlocked blockedProblem blockingMetas -> do
      let newConstraint = InferArgs {argInsertionProblem = blockedProblem, ..}
      let finalConstraint = WithContext newConstraint (blockCtxOn blockingMetas ctx)
      addApplicationConstraint finalConstraint
    ArgInsertionFailed failedProblem err -> do
      -- Record the failure and discard the constraint, rather than halting,
      -- so that other independent errors in the declaration can be found.
      let failedConstraint = InferArgs {argInsertionProblem = failedProblem, ..}
      recordFailedConstraint err (WithContext (ApplicationConstraint failedConstraint) ctx)

-------------------------------------------------------------------------------
-- Arg insertion problem

-- | Checks that an expression has the provided type in the provided bound
-- context and relevance, returning the checked expression. This is passed in,
-- rather than being imported from the bidirectional type-checker, as the
-- type-checker itself solves argument insertion problems and would otherwise
-- cause an import cycle.
type ExprChecker builtin m =
  BoundCtx (Type builtin) ->
  Relevance ->
  Type builtin ->
  Expr builtin ->
  m (Expr builtin)

-- | The outcome of an attempt to solve an argument insertion problem.
data ArgInsertionProblemSolution builtin
  = -- | The fully applied expression and its type.
    ArgInsertionSolved (Expr builtin) (Type builtin)
  | -- | The remaining problem, blocked on the provided meta-variables.
    ArgInsertionBlocked (ArgInsertionProblem builtin) MetaSet
  | -- | The problem as it stood when it was found to be unsolvable.
    ArgInsertionFailed (ArgInsertionProblem builtin) (TypingError builtin)

-- | Deals with insertion of missing implicits and instance arguments
solveArgInsertionProblem ::
  (TCM builtin m) =>
  ExprChecker builtin m ->
  BoundCtx (Type builtin) ->
  ArgInsertionProblem builtin ->
  m (ArgInsertionProblemSolution builtin)
solveArgInsertionProblem checkExpr ctx problem@ArgInsertionProblem {..} = do
  -- First see if the unnormalised type is correct. Don't pre-emptively normalise as we want to keep as much
  -- type information as we can.
  case currentExpectedType of
    -- If a standard Pi type then proceed to check against it (need to do this first before we check if args
    -- are null, as it may be a non-explicit binder for which we do need to insert arguments even if the user
    -- hasn't provided any)
    Pi _ binder resultType -> checkArgsAgainstPiType checkExpr ctx problem binder resultType
    -- Otherwise if there are no unchecked arguments we have nothing to do.
    _
      | null uncheckedArgs -> argInsertionProblemSolved problem
      | otherwise -> do
          -- Force the current expected type to normalise
          (forcedExpectedType, blockingMetas) <- forceApplicationHeadType ctx currentExpectedType
          logDebug MaxDetail ("normalising type to" <+> prettyExternal (WithContext forcedExpectedType (toNamedBoundCtx ctx)))
          case forcedExpectedType of
            -- If the forced expression is a `Pi` then well we've lost the user's types but we can proceed
            Pi _ binder resultType -> checkArgsAgainstPiType checkExpr ctx problem binder resultType
            -- Otherwise if we are blocked on metas then we can postpone the problem until these metas are solved
            _
              | not (MetaSet.null blockingMetas) -> do
                  let newProblem = ArgInsertionProblem {currentExpectedType = forcedExpectedType, ..}
                  return $ ArgInsertionBlocked newProblem blockingMetas
              -- Otherwise we're truely stuck and we error.
              | otherwise -> do
                  let boundCtx = toNamedBoundCtx ctx
                  let err = FunctionTypeMismatch $ FunctionTypeMismatchError boundCtx originalFun currentExpectedType uncheckedArgs
                  return $ ArgInsertionFailed problem err

checkArgsAgainstPiType ::
  (TCM builtin m) =>
  ExprChecker builtin m ->
  BoundCtx (Type builtin) ->
  ArgInsertionProblem builtin ->
  Binder builtin ->
  Type builtin ->
  m (ArgInsertionProblemSolution builtin)
checkArgsAgainstPiType checkExpr ctx problem@ArgInsertionProblem {..} binder resultType
  | isExplicit binder && null uncheckedArgs = argInsertionProblemSolved problem
  | arg : _ <- uncheckedArgs,
    isExplicit binder,
    visibilityOf arg /= visibilityOf binder = do
      let err = MissingExplicitArg $ MissingExplicitArgError (toNamedBoundCtx ctx) binder arg
      return $ ArgInsertionFailed problem err
  | otherwise = do
      let nameCtx = toNamedBoundCtx ctx

      let checkedExprDoc = prettyExternal (WithContext (solutionSoFar problem) nameCtx)
      let uncheckedArgsDoc = prettyExternal (WithContext uncheckedArgs nameCtx)
      logDebug MaxDetail $ "checking-args-enter" <+> checkedExprDoc <+> "@" <+> uncheckedArgsDoc
      incrCallDepth
      logDebug MaxDetail $ "expected-type:" <+> prettyExternal (WithContext currentExpectedType nameCtx)

      -- Determine whether we have an arg that matches the binder
      let visibility = visibilityOf binder
      (matchedUncheckedArg, remainingUncheckedArgs) <- case uncheckedArgs of
        [] -> return (Nothing, uncheckedArgs)
        (arg : remainingArgs)
          | visibilityOf arg == visibility -> return (Just arg, remainingArgs)
          -- An explicit binder with a non-explicit arg is handled above.
          | otherwise -> return (Nothing, uncheckedArgs)

      -- Calculate what the new checked arg should be, create a fresh meta
      -- if no arg was matched above
      let p = provenanceOf originalFun
      checkedArg <- case matchedUncheckedArg of
        Just arg -> do
          logDebug MaxDetail $ "matching-arg-found" <+> prettyVerbose arg
          let relevance = relevanceOf binder
          let ctxRelevance = if contextRelevance == Irrelevant then Irrelevant else relevance
          checkedArgExpr <- checkExpr ctx ctxRelevance (typeOf binder) (argExpr arg)
          return $ Arg (visibilityOf arg) relevance checkedArgExpr
        Nothing -> do
          logDebug MaxDetail "no-matching-arg-found"
          let original = (originalFun, originalArgs, originalType)
          instantiateArgForNonExplicitBinder ctx p original binder

      let newCheckedArgs = checkedArg : checkedArgs
      let newExpectedType = argExpr checkedArg `substDBInto` resultType
      let newProblem =
            problem
              { checkedArgs = newCheckedArgs,
                currentExpectedType = newExpectedType,
                uncheckedArgs = remainingUncheckedArgs
              }

      logDebug MaxDetail $ "new-expected-type:" <+> prettyExternal (WithContext newExpectedType nameCtx)
      decrCallDepth
      -- let newCheckedExprDoc = prettyExternal (WithContext (solutionSoFar newProblem) nameCtx)
      -- let newUncheckedArgsDoc = prettyExternal (WithContext remainingUncheckedArgs nameCtx)
      logDebug MaxDetail "checking-args-exit" -- <+> newCheckedExprDoc <+> "@" <+> newUncheckedArgsDoc

      -- Recurse to check the remaining unchecked args
      solveArgInsertionProblem checkExpr ctx newProblem

argInsertionProblemSolved ::
  (MonadTypeChecker builtin m) =>
  ArgInsertionProblem builtin ->
  m (ArgInsertionProblemSolution builtin)
argInsertionProblemSolved problem@ArgInsertionProblem {..} =
  return $ ArgInsertionSolved (solutionSoFar problem) currentExpectedType

instantiateArgForNonExplicitBinder ::
  forall builtin m.
  (TCM builtin m) =>
  BoundCtx (Type builtin) ->
  Provenance ->
  (Expr builtin, [Arg builtin], Type builtin) ->
  Binder builtin ->
  m (Arg builtin)
instantiateArgForNonExplicitBinder boundCtx p (fun, funArgs, funType) binder = do
  let binderType = typeOf binder
  checkedExpr <- case visibilityOf binder of
    Explicit {} -> developerError "Should not be instantiating Arg for explicit Binder"
    Implicit {} -> freshMetaExpr p binderType (relevanceOf binder) boundCtx
    Instance {} -> do
      let origin =
            InstanceArgOrigin $
              ArgOrigin
                { checkedInstanceOp = fun,
                  checkedInstanceOpArgs = funArgs,
                  checkedInstanceOpType = funType,
                  checkedInstanceType = binderType,
                  checkedInstanceDerivation = []
                }
      let isAuxiliary = case auxiliaryConstraints @builtin of
            Just aux -> isAuxiliaryConstraint aux binderType
            Nothing -> False
      createFreshInstanceConstraint isAuxiliary boundCtx (provenanceOf fun) origin (relevanceOf binder) binderType
  return $ Arg (markInserted $ visibilityOf binder) (relevanceOf binder) checkedExpr
