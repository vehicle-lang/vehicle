module Vehicle.Compile.Normalise.Evaluate.Bool where

import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate.Core
import Vehicle.Compile.Normalise.Evaluate.Tensor
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Code.Interface

-----------------------------------------------------------------------------
-- Not

evalNot ::
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin) =>
  EvalSimple expr thunk TensorOp1Args builtin m
evalNot = evalTensorOp1 accessNotTensor accessBoolTensorLiteral not

evalOrRebuildNot ::
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin, NormalisableExpr expr thunk builtin m) =>
  TensorOp1Args (thunk builtin) ->
  m (thunk builtin)
evalOrRebuildNot = evalOrRebuild accessNotTensor evalNot

-----------------------------------------------------------------------------
-- And

evalAnd ::
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin) =>
  EvalSimple expr thunk TensorOp2Args builtin m
evalAnd = evalTensorOp2 accessAndTensor accessBoolTensorLiteral (&&) (Just True) (Just True) (Just False) (Just False)

evalOrRebuildAnd ::
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin, NormalisableExpr expr thunk builtin m) =>
  TensorOp2Args (thunk builtin) ->
  m (thunk builtin)
evalOrRebuildAnd = evalOrRebuild accessAndTensor evalAnd

-----------------------------------------------------------------------------
-- Or

evalOr ::
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin) =>
  EvalSimple expr thunk TensorOp2Args builtin m
evalOr = evalTensorOp2 accessOrTensor accessBoolTensorLiteral (||) (Just False) (Just False) (Just True) (Just True)

evalOrRebuildOr ::
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin, NormalisableExpr expr thunk builtin m) =>
  TensorOp2Args (thunk builtin) ->
  m (thunk builtin)
evalOrRebuildOr = evalOrRebuild accessOrTensor evalOr

-----------------------------------------------------------------------------
-- Implies

elimImplies ::
  (HasBoolExpr expr thunk builtin) =>
  TensorOp2Args (thunk builtin) ->
  thunk builtin
elimImplies (TensorOp2Args ds xs ys) = do
  let notXs = exprToThunk $ mkExpr accessNotTensor (TensorOp1Args ds xs)
  let notXsOrYs = mkExpr accessOrTensor (TensorOp2Args ds notXs ys)
  exprToThunk notXsOrYs

evalImplies ::
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin) =>
  EvalSimple expr thunk TensorOp2Args builtin m
evalImplies args = return $ Evaluated $ elimImplies args

-----------------------------------------------------------------------------
-- ReduceAnd

evalReduceAndTensor :: (MonadNormBuiltin m, HasBoolExpr expr thunk builtin) => EvalSimple expr thunk TensorReductionArgs builtin m
evalReduceAndTensor = evalReduceTensor accessReduceAnd accessBoolTensorLiteral accessAndTensor (&&) True True

evalReduceOrTensor :: (MonadNormBuiltin m, HasBoolExpr expr thunk builtin) => EvalSimple expr thunk TensorReductionArgs builtin m
evalReduceOrTensor = evalReduceTensor accessReduceOr accessBoolTensorLiteral accessOrTensor (||) False True

-----------------------------------------------------------------------------
-- If

evalIf :: forall m expr thunk builtin. (MonadNormBuiltin m, HasBoolExpr expr thunk builtin) => EvalSimple expr thunk IfArgs builtin m
evalIf (IfArgs _t c e1 e2) = do
  fc <- force @expr c
  case fc of
    IBoolLiteral True -> return $ Evaluated e1
    IBoolLiteral False -> return $ Evaluated e2
    _ -> return Unevaluable
