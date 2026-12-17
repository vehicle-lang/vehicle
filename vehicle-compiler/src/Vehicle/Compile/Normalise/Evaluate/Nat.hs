module Vehicle.Compile.Normalise.Evaluate.Nat where

import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Core.BasicOperations (ComparisonOp (..), comparisonOp)
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Code.Interface

-----------------------------------------------------------------------------
-- Index

evalCompareIndex ::
  forall m expr thunk builtin.
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin, BuiltinHasIndexLiterals builtin) =>
  ComparisonOp ->
  EvalSimple expr thunk IndexComparisonArgs builtin m
evalCompareIndex op (IndexComparisonArgs _ _ v1 v2) = do
  v1' <- force @expr v1
  v2' <- force @expr v2
  case (v1', v2') of
    (IIndexLiteral x _, IIndexLiteral y _) ->
      return $ Evaluated $ exprToThunk $ IBoolLiteral (comparisonOp op x y)
    _ -> return Unevaluable

-----------------------------------------------------------------------------
-- Nat

evalNatOp2 ::
  forall m expr thunk builtin.
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m, HasNatExpr expr thunk builtin) =>
  (Int -> Int -> Int) ->
  EvalSimple expr thunk Op2Args builtin m
evalNatOp2 f (Op2Args vx vy) = do
  fx <- force @expr @thunk vx
  fy <- force @expr @thunk vy
  case (fx, fy) of
    (INatLiteral x, INatLiteral y) -> return $ Evaluated $ exprToThunk $ INatLiteral (f x y)
    _ -> return Unevaluable

evalAddNat ::
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m, HasNatExpr expr thunk builtin) =>
  EvalSimple expr thunk Op2Args builtin m
evalAddNat = evalNatOp2 (+)

evalMulNat ::
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m, HasNatExpr expr thunk builtin) =>
  EvalSimple expr thunk Op2Args builtin m
evalMulNat = evalNatOp2 (*)

evalCompareNat ::
  forall m expr thunk builtin.
  (MonadNormBuiltin m, HasBuiltinConstructor expr thunk, NormalisableExpr expr thunk builtin m, HasBoolExpr expr thunk builtin, HasNatExpr expr thunk builtin) =>
  ComparisonOp ->
  EvalSimple expr thunk Op2Args builtin m
evalCompareNat op (Op2Args vx vy) = do
  fx <- force @expr vx
  fy <- force @expr vy
  case (fx, fy) of
    (INatLiteral x, INatLiteral y) -> return $ Evaluated $ exprToThunk $ IBoolLiteral (comparisonOp op x y)
    _ -> return Unevaluable

evalIterate ::
  forall m expr thunk builtin.
  (MonadLogger m, NormalisableExpr expr thunk builtin m, HasNatExpr expr thunk builtin, BuiltinHasIterate builtin) =>
  EvalSimple expr thunk IterateArgs builtin m
evalIterate (IterateArgs t f n e remainingArgs) = do
  iterateCount <- force @expr n
  case iterateCount of
    INatLiteral 0 -> Evaluated . exprToThunk <$> forceApp e remainingArgs
    INatLiteral v -> do
      let recFn = exprToThunk $ mkBuiltin accessIterateBuiltin () [t, explicit f, explicit (exprToThunk $ INatLiteral (v - 1))]
      Evaluated . exprToThunk <$> forceApp f (explicit recFn : explicit e : remainingArgs)
    _ -> return Unevaluable
