module Vehicle.Compile.Normalise.Evaluate.Vector where

import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Code.Interface

evalAtVector ::
  forall expr thunk builtin m.
  (MonadNormBuiltin m, BuiltinHasIndexLiterals builtin, HasVectorExpr expr thunk builtin) =>
  EvalSimple expr thunk AtVectorArgs builtin m
evalAtVector (AtVectorArgs _t _d vector index) = do
  vector' <- force @expr vector
  index' <- force @expr index
  case (vector', index') of
    (IVecLiteral _t _d xs, IIndexLiteral i _) -> do
      return $ Evaluated (xs !! i)
    _ -> return Unevaluable

evalForeachVector ::
  forall m expr thunk builtin.
  (MonadLogger m, NormalisableExpr expr thunk builtin m, HasTensorLiterals expr builtin, HasVectorExpr expr thunk builtin, BuiltinHasNatLiterals builtin, BuiltinHasIndexLiterals builtin, BuiltinHasForeach builtin) =>
  EvalSimple expr thunk ForeachVectorArgs builtin m
evalForeachVector (ForeachVectorArgs t d f) = do
  fd <- force @expr d
  case fd of
    INatLiteral n -> do
      xs <- traverse (\i -> exprToThunk <$> forceApp f [explicit (exprToThunk $ IIndexLiteral i d)]) [0 .. (n - 1 :: Int)]
      return $ Evaluated $ exprToThunk $ IVecLiteral t d xs
    _ -> return Unevaluable
