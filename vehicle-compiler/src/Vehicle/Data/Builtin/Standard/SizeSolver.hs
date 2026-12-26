module Vehicle.Data.Builtin.Standard.SizeSolver
  ( sizeConstraintSystem,
  )
where

import Control.Monad (forM)
import Data.Foldable qualified as Foldable
import Data.Maybe (mapMaybe)
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Constraint.Core
import Vehicle.Compile.Type.Constraint.InstanceDefaultSolver (getDefaultableConstraints)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta (MetaSet)
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Compile.Type.System (AdditionalConstraintSystem (..))
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Builtin.Standard.Type ()
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Generic (namedBoundCtxOf)

--------------------------------------------------------------------------------
-- Size constraints
--------------------------------------------------------------------------------

sizeConstraintSystem :: AdditionalConstraintSystem Builtin
sizeConstraintSystem =
  AdditionalConstraintSystem
    { isAuxiliaryConstraint = \case
        App (Builtin _ NatInDomainConstraint) _ -> True
        _ -> False,
      solveAuxiliaryInstanceConstraint = solveIndexConstraint,
      generateDefaultAuxiliaryConstraint = addNewStandardAuxiliaryConstraintUsingDefaults Proxy,
      addAuxiliaryInputOutputConstraints = return
    }

-- | Tries to add new unification constraints using default values.
addNewStandardAuxiliaryConstraintUsingDefaults ::
  (MonadTypeChecker Builtin m) =>
  Proxy Builtin ->
  m Bool
addNewStandardAuxiliaryConstraintUsingDefaults proxy = do
  -- Calculate the set of candidate constraints
  activeConstraints <- getActiveAuxiliaryInstanceConstraints
  defaultableConstraints <- getDefaultableConstraints proxy (Foldable.toList activeConstraints)
  solveDefaultIndexConstraints defaultableConstraints

--------------------------------------------------------------------------------
-- Solve index constraints

solveIndexConstraint ::
  (MonadTypeChecker Builtin m) =>
  WithContext (InstanceConstraint Builtin) ->
  m ()
solveIndexConstraint constraint = do
  let args = mapMaybe getExplicitArg $ goalSpine $ instanceGoal $ objectIn constraint
  progress <- solveInDomain constraint args
  case progress of
    IndexSolved -> do
      let solution = Builtin mempty (BuiltinConstructor UnitLiteral)
      instantiateInstanceConstraintSolution constraint solution
    IndexBlocked metas -> do
      let blockedConstraint = blockConstraintOn constraint metas
      addAuxiliaryInstanceConstraints [blockedConstraint]
    IndexFailed err ->
      -- Record the failure and discard the constraint, rather than halting,
      -- so that other independent errors in the declaration can be found.
      recordTypingError err

-- | The outcome of an attempt to solve an index constraint.
data IndexProgress
  = IndexSolved
  | IndexBlocked MetaSet
  | IndexFailed (TypingError Builtin)

-- | Function signature for constraints solved by type class resolution.
-- This should eventually be refactored out so all are solved by instance
-- search.
solveInDomain ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  WithContext (InstanceConstraint Builtin) ->
  [ThunkWithMetas Builtin] ->
  m IndexProgress
solveInDomain c [value, typ] = do
  let nameCtx = namedBoundCtxOf $ contextOf c
  (forcedType, blockingMetas1) <- forceThunkWithMetas nameCtx typ
  case forcedType of
    INatType {} -> return IndexSolved
    ITensorType tElem dims -> do
      (forcedTElem, blockingMetas2) <- forceThunkWithMetas nameCtx tElem
      (forcedDims, blockingMetas3) <- forceThunkWithMetas nameCtx dims
      case (forcedTElem, forcedDims) of
        (IRatType, IDimNil) -> return IndexSolved
        (IIndexType size, IDimNil) -> do
          (forcedValue, blockingMetas4) <- forceThunkWithMetas nameCtx value
          case forcedValue of
            INatLiteral n -> do
              lowerBoundResult <- findLowerBound (contextOf c) (Forced forcedValue) size
              return $ case lowerBoundResult of
                Left err -> IndexFailed err
                Right (sizeLowerBound, sizeBlockingMetas)
                  | n < sizeLowerBound -> IndexSolved
                  | not (MetaSet.null sizeBlockingMetas) -> IndexBlocked sizeBlockingMetas
                  | otherwise -> IndexFailed $ FailedIndexConstraintTooBig ctx n sizeLowerBound
            _ -> return $ blockOnMetas blockingMetas4
        _ -> return $ blockOnMetas (blockingMetas2 <> blockingMetas3)
    _ -> return $ blockOnMetas blockingMetas1
  where
    ctx = contextOf c
solveInDomain c _ = malformedConstraintError c

blockOnMetas :: MetaSet -> IndexProgress
blockOnMetas metas = do
  if MetaSet.null metas
    then IndexSolved
    else IndexBlocked metas

findLowerBound ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  ConstraintContext Builtin ->
  ThunkWithMetas Builtin ->
  ThunkWithMetas Builtin ->
  m (Either (TypingError Builtin) (Int, MetaSet))
findLowerBound ctx value size = go size
  where
    go :: ThunkWithMetas Builtin -> m (Either (TypingError Builtin) (Int, MetaSet))
    go s = do
      (forcedSize, blockingMetas) <- forceThunkWithMetas (namedBoundCtxOf ctx) s
      case forcedSize of
        INatLiteral n ->
          return $ Right (n, mempty)
        VBuiltin (BuiltinFunction (Add AddNat)) [e1, e2] -> do
          result1 <- go $ argExpr e1
          case result1 of
            Left err -> return $ Left err
            Right (b1, m1) -> do
              result2 <- go $ argExpr e2
              return $ fmap (\(b2, m2) -> (b1 + b2, m1 <> m2)) result2
        VFreeVar {} -> do
          -- A parameter can be any value... so assume the worst.
          return $ Right (0, mempty)
        _
          | MetaSet.null blockingMetas ->
              return $ Left $ FailedIndexConstraintUnknown ctx value size
          | otherwise -> return $ Right (0, blockingMetas)

--------------------------------------------------------------------------------
-- Default index constraints

solveDefaultIndexConstraints ::
  (MonadTypeChecker Builtin m) =>
  [WithContext (InstanceConstraint Builtin)] ->
  m Bool
solveDefaultIndexConstraints defaultableConstraints = do
  results <- forM defaultableConstraints solveDefaultIndexConstraint
  return $ or results

solveDefaultIndexConstraint ::
  (MonadTypeChecker Builtin m) =>
  WithContext (InstanceConstraint Builtin) ->
  m Bool
solveDefaultIndexConstraint (WithContext constraint ctx) = do
  case instanceGoal constraint of
    (InstanceGoal [] (Right NatInDomainConstraint) [value, typ]) -> do
      (forcedValue, _) <- forceThunkWithMetas (namedBoundCtxOf ctx) $ argExpr value
      (forcedType, _) <- forceThunkWithMetas (namedBoundCtxOf ctx) $ argExpr typ
      forcedIndexSize <- case forcedType of
        ITensorType tElem dims -> do
          (forcedTElem, _) <- forceThunkWithMetas (namedBoundCtxOf ctx) tElem
          (forcedDims, _) <- forceThunkWithMetas (namedBoundCtxOf ctx) dims
          return $ case (forcedTElem, forcedDims) of
            (IIndexType size, IDimNil) -> Just size
            _ -> Nothing
        _ -> return Nothing
      case forcedIndexSize of
        Just size -> do
          let succN = Forced $ case forcedValue of
                INatLiteral x -> INatLiteral (x + 1)
                n' -> mkExpr accessAddNat (Op2Args (Forced n') (Forced $ INatLiteral 1))

          let constraintInfo = (ctx, instanceOrigin constraint)
          newSizeConstraint <- createInstanceUnification constraintInfo size succN
          addUnificationConstraints [newSizeConstraint]
          return True
        Nothing -> return False
    _ -> return False
