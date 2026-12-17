module Vehicle.Compile.Normalise.Evaluate.Core where

import GHC.Stack (HasCallStack)
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor

-----------------------------------------------------------------------------
-- Main method

type MonadNormBuiltin m =
  ( MonadLogger m
  )

-- | Evaluates the operation, reconstructing it if it is stuck.
evalOrRebuild ::
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m) =>
  Accessor (expr builtin) (args (thunk builtin)) ->
  EvalSimple expr thunk args builtin m ->
  args (thunk builtin) ->
  m (thunk builtin)
evalOrRebuild accessOp evalFn args = do
  evalResult <- evalFn args
  return $ case evalResult of
    Evaluated result -> result
    Unevaluable -> exprToThunk $ mkExpr accessOp args

-- | Evaluates the operation, erroring if it is stuck. Should only be used when
-- the arguments are known to have been sufficiently reduced.
evalOrError ::
  (MonadNormBuiltin m, HasBuiltinConstructor expr thunk, NormalisableExpr expr thunk builtin m, HasCallStack) =>
  EvalSimple expr thunk args builtin m ->
  args (thunk builtin) ->
  m (thunk builtin)
evalOrError evalFn args = do
  evalResult <- evalFn args
  case evalResult of
    Evaluated result -> return result
    Unevaluable -> developerError "Evaluation unexpectedly results in unevaluable result"

-- | Evaluates the builtin applied to the spine, reconstructing the application
-- if it is stuck or under-applied.
evalOrRebuildSpine ::
  (IsArgs args, MonadLogger m, Pretty builtin, PrintableBuiltin builtin) =>
  Provenance ->
  builtin ->
  EvalSimple Expr Expr args builtin m ->
  [GenericArg (Expr builtin)] ->
  m (Expr builtin)
evalOrRebuildSpine p b eval spine =
  case getExpr accessSpine spine of
    Just args -> do
      maybeResult <- eval args
      case maybeResult of
        Unevaluable -> return $ normAppList (Builtin p b) spine
        Evaluated result -> return result
    Nothing -> return $ normAppList (Builtin p b) spine

-----------------------------------------------------------------------------
-- Utils

getDim ::
  forall expr thunk builtin m.
  (NormalisableExpr expr thunk builtin m, HasNatExpr expr thunk builtin, Monad m) =>
  thunk builtin ->
  m (Maybe Int)
getDim value = do
  forcedValue <- force @expr value
  return $ case forcedValue of
    INatLiteral n -> Just n
    _ -> Nothing

getDimsExprs ::
  (NormalisableExpr expr thunk builtin m, HasNatType expr thunk builtin, HasNatExpr expr thunk builtin, HasListExpr expr thunk builtin, Monad m) =>
  thunk builtin ->
  m (Either (expr builtin) [thunk builtin])
getDimsExprs value = do
  forcedValue <- force value
  case forcedValue of
    IDimNil -> return $ Right []
    IDimCons d ds -> do
      r <- getDimsExprs ds
      return ((d :) <$> r)
    e -> return $ Left e

getDims ::
  (NormalisableExpr expr thunk builtin m, HasNatType expr thunk builtin, HasNatExpr expr thunk builtin, HasListExpr expr thunk builtin, Monad m) =>
  thunk builtin ->
  m (Maybe TensorShape)
getDims value = do
  dims <- getDimsExprs value
  case dims of
    Left {} -> return Nothing
    Right xs -> do
      rs <- traverse getDim xs
      return $ sequence rs

type EvalSimple expr thunk args builtin m =
  ( HasBuiltinConstructor expr thunk,
    NormalisableExpr expr thunk builtin m
  ) =>
  args (thunk builtin) ->
  m (BuiltinEvaluationResult thunk builtin)
