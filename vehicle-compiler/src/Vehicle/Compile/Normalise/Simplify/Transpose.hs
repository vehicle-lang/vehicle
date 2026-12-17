module Vehicle.Compile.Normalise.Simplify.Transpose
  ( simplifyTransposeTensor,
  )
where

import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Simplify.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue as Forced
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Name

-----------------------------------------------------------------------------
-- Transpose

simplifyTransposeTensor ::
  forall m.
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  TransposeTensorArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyTransposeTensor simplify args@(TransposeTensorArgs _t _ds tensor) = do
  logCompilerSection2 MaxDetail "simplify-transpose" $ go tensor
  where
    go :: Thunk Builtin -> m (ForcedValue Builtin)
    go value = logSimplify getNameContext mkTranspose "transpose" value $ do
      simplifiedValue <- simplify value
      let maybeResult = goTranspose simplifiedValue
      case maybeResult of
        Just result -> result
        Nothing -> do
          evalResult <- evalOrRebuild accessTransposeTensor evalTransposeTensor $ args {transposeTensor = Forced simplifiedValue}
          forceThunk evalResult

    goTranspose :: ForcedValue Builtin -> Maybe (m (ForcedValue Builtin))
    goTranspose forcedTensor = case getExpr accessTransposeTensor forcedTensor of
      Just (TransposeTensorArgs _ _ t) -> Just $ forceThunk t
      _ -> Nothing

    mkTranspose :: Thunk Builtin -> Thunk Builtin
    mkTranspose t = Forced $ mkExpr accessTransposeTensor $ args {transposeTensor = t}
