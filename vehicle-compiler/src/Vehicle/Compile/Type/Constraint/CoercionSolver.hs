module Vehicle.Compile.Type.Constraint.CoercionSolver
  ( runCoercionSolver,
    checkCoercion,
    addNewConstraintUsingCoercionDefaults,
  )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Proxy (Proxy)
import Data.Sequence qualified as Seq
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyVerbose)
import Vehicle.Compile.Type.Constraint.UnificationSolver (createFreshUnificationConstraint)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Monad (forceApplicationHeadType, freshSolutionMeta, runConstraintSolver, solveMeta)
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Compile.Type.System
import Vehicle.Data.Variable.Bound.Context.Generic (BoundCtx, HasBoundCtx (..))

-- | Attempts to solve as many coercion constraints as possible.
runCoercionSolver :: forall builtin m. (TCM builtin m) => Proxy builtin -> m ()
runCoercionSolver proxy = case subtypingSystem @builtin of
  Nothing -> return ()
  Just sub ->
    logCompilerSection2 MaxDetail "coercion solver run" $
      runConstraintSolver
        getActiveCoercionConstraints
        setCoercionConstraints
        (solveCoercionConstraint sub)
        True
        proxy

solveCoercionConstraint ::
  (TCM builtin m) =>
  SubtypingSystem builtin ->
  WithContext (CoercionConstraint builtin) ->
  m ()
solveCoercionConstraint sub constraint@(WithContext Coerce {..} ctx) = do
  decision <- decideCoercionInCtx sub (boundContextOf ctx) coercionActualType coercionExpectedType
  case decision of
    CoercionBlocked blockingMetas ->
      addCoercionConstraint (WithContext Coerce {..} (blockCtxOn blockingMetas ctx))
    _ -> applyCoercionDecision constraint coercionExpectedType decision

-- | Solves the coercion constraint using the decision, where the provided type
-- is the type that the expression is to be coerced to.
applyCoercionDecision ::
  (TCM builtin m) =>
  WithContext (CoercionConstraint builtin) ->
  CheckingType builtin ->
  CoercionDecision builtin ->
  m ()
applyCoercionDecision (WithContext Coerce {..} ctx) targetType decision = do
  let boundCtx = boundContextOf ctx
  case decision of
    CoerceWith coerce -> do
      let coercedSolution = coerce coercedExpr
      logDebug MaxDetail $ "inserting-coercion" <+> prettyVerbose coercedSolution
      solveMeta coercionSolution coercedSolution boundCtx
    _ -> do
      unifyCoercionTypes (provenanceOf ctx) boundCtx coercionOriginalExpr targetType coercionActualType
      solveMeta coercionSolution coercedExpr boundCtx

--------------------------------------------------------------------------------
-- Checking

-- | Checks that the checked expression, which has the actual type, can be
-- used where a value of the expected type is required, inserting a coercion
-- around it if needed. If this cannot yet be decided then a coercion
-- constraint is created, and a meta-variable standing for the result is
-- returned in place of the expression.
checkCoercion ::
  (TCM builtin m) =>
  SubtypingSystem builtin ->
  BoundCtx (CheckingType builtin) ->
  Relevance ->
  Provenance ->
  UncheckedExpr builtin ->
  CheckingExpr builtin ->
  CheckingType builtin ->
  CheckingType builtin ->
  m (CheckingExpr builtin)
checkCoercion sub ctx relevance p originalExpr checkedExpr actualType expectedType = do
  decision <- decideCoercionInCtx sub ctx actualType expectedType
  case decision of
    NoCoercion -> do
      unifyCoercionTypes p ctx originalExpr expectedType actualType
      return checkedExpr
    CoerceWith coerce -> do
      logDebug MaxDetail $ "inserting-coercion" <+> prettyVerbose (coerce checkedExpr)
      return $ coerce checkedExpr
    CoercionBlocked blockingMetas -> do
      (solutionID, solution) <- freshSolutionMeta p expectedType relevance ctx
      context <- createFreshConstraintCtx p ctx
      let constraint =
            Coerce
              { coercionOriginalExpr = originalExpr,
                coercedExpr = checkedExpr,
                coercionActualType = actualType,
                coercionExpectedType = expectedType,
                coercionSolution = solutionID
              }
      addCoercionConstraint (WithContext constraint (blockCtxOn blockingMetas context))
      return solution

-- | Decides whether an expression of the actual type needs to be coerced to be
-- used where a value of the expected type is required. If the actual type is
-- not yet known then no coercion is inserted and the two types are unified,
-- so that subtyping is only ever between a known type and a (possibly
-- unknown) expected type. This avoids having to solve subtyping constraints
-- between two unknown types, and ensures that coercions are only inserted
-- where they are definitely needed. Types themselves are never coerced.
decideCoercionInCtx ::
  (TCM builtin m) =>
  SubtypingSystem builtin ->
  BoundCtx (CheckingType builtin) ->
  CheckingType builtin ->
  CheckingType builtin ->
  m (CoercionDecision builtin)
decideCoercionInCtx sub ctx actualType expectedType = case expectedType of
  Universe {} -> return NoCoercion
  _ -> do
    actual@(_, actualBlockingMetas) <- forceApplicationHeadType ctx actualType
    if not (MetaSet.null actualBlockingMetas)
      then return NoCoercion
      else do
        expected <- forceApplicationHeadType ctx expectedType
        decideCoercion sub ctx actual expected

-- | Unifies the type an expression is to be coerced to with its actual type.
unifyCoercionTypes ::
  (TCM builtin m) =>
  Provenance ->
  BoundCtx (CheckingType builtin) ->
  UncheckedExpr builtin ->
  CheckingType builtin ->
  CheckingType builtin ->
  m ()
unifyCoercionTypes p ctx originalExpr targetType actualType = do
  let origin =
        CheckingExprType $
          CheckingExpr
            { checkedExpr = Right originalExpr,
              checkedExprCtx = ctx,
              checkedExprExpectedType = targetType,
              checkedExprActualType = actualType
            }
  createFreshUnificationConstraint p ctx origin targetType actualType

--------------------------------------------------------------------------------
-- Defaulting

-- | When no further progress can be made, decides the expected type of the
-- first coercion constraint, which must still be unknown. The only remaining
-- information about it is the known types of the expressions that must be
-- coerced to it, i.e. its lower bounds, and so it is chosen to be their join
-- (see `joinTypes`). If the join does not exist, then no coercion is inserted
-- and the expected type is unified with the actual type.
--
-- The lower bounds are taken from all the coercion constraints that are blocked
-- on the same meta-variables, and whose contexts have the same size, as the
-- first one. This is an approximation of those whose expected types are the
-- same.
--
-- Returns whether a constraint was solved.
addNewConstraintUsingCoercionDefaults :: forall builtin m. (TCM builtin m) => Proxy builtin -> m Bool
addNewConstraintUsingCoercionDefaults _ = do
  constraints <- getActiveCoercionConstraints @builtin
  case (subtypingSystem @builtin, toList constraints) of
    (Nothing, _) -> return False
    (_, []) -> return False
    (Just sub, first@(WithContext Coerce {..} ctx) : others) -> do
      let sameUnknown (WithContext _ ctx') =
            blockingMetasOf ctx' == blockingMetasOf ctx
              && contextDBLevel ctx' == contextDBLevel ctx
      let lowerBounds = coercionActualType :| fmap (actualTypeOf . objectIn) (filter sameUnknown others)
      setCoercionConstraints (Seq.fromList others)

      case joinTypes sub lowerBounds of
        Nothing -> do
          logDebug MaxDetail "No join found, so not inserting a coercion"
          applyCoercionDecision first coercionExpectedType NoCoercion
        Just joinType -> do
          logDebug MaxDetail $ "Using join" <+> prettyVerbose joinType
          let boundCtx = boundContextOf ctx
          unifyCoercionTypes (provenanceOf ctx) boundCtx coercionOriginalExpr coercionExpectedType joinType
          -- The join is known, and so the coercion to it can now be decided.
          decision <- decideCoercionInCtx sub boundCtx coercionActualType joinType
          applyCoercionDecision first joinType $ case decision of
            CoercionBlocked {} -> NoCoercion
            _ -> decision
      return True
  where
    blockingMetasOf c = let BlockingStatus metas = blockedBy c in metas
    actualTypeOf Coerce {coercionActualType = t} = t
