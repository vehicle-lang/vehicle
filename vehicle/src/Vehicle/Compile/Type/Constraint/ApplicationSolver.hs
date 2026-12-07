module Vehicle.Compile.Type.Constraint.ApplicationSolver
  ( runApplicationSolver,
  )
where

import Data.Proxy (Proxy)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Bidirectional (ArgInsertionProblemSolution (..), solveArgInsertionProblem)
import Vehicle.Compile.Type.Constraint.Core
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Monad (solveMeta)
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Compile.Type.System
import Vehicle.Data.Variable.Bound.Context.Generic (HasBoundCtx (..))

-- | Attempts to solve as many type-class constraints as possible.
runApplicationSolver :: (TCM builtin m) => Proxy builtin -> m ()
runApplicationSolver proxy = do
  logCompilerSection2 MaxDetail "application solver run" $
    runConstraintSolver
      getActiveApplicationConstraints
      setApplicationConstraints
      solveApplicationConstraint
      True
      proxy

solveApplicationConstraint ::
  (TCM builtin m) =>
  WithContext (ApplicationConstraint builtin) ->
  m ()
solveApplicationConstraint (WithContext InferArgs {..} ctx) = do
  let boundCtx = boundContextOf ctx
  result <- solveArgInsertionProblem boundCtx argInsertionProblem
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
