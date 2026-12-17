module Vehicle.Compile.Normalise.Simplify.At
  ( simplifyAtTensor,
  )
where

import Control.Applicative ((<|>))
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Simplify.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Code.ForcedValue as Forced
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Name

-----------------------------------------------------------------------------
-- At

-- | An optimised evaluation procedure for `At` that attempts to minimise the
-- amount of work needed by deferring evaluation of operations until after indexing.
-- For example:
--    `(xs + ys) ! i` becomes `xs ! i + ys ! i`.
--    `(foreach j . f j) ! i` becomes `f i`
simplifyAtTensor ::
  forall builtin m.
  (MonadSimplify builtin m) =>
  SimplifyFn builtin m ->
  AtTensorArgs (Thunk builtin) ->
  m (ForcedValue builtin)
simplifyAtTensor simplify args@(AtTensorArgs _tElem _d ds t index) =
  logCompilerSection2 MaxDetail "simplify-at" $ go t
  where
    go :: Thunk builtin -> m (ForcedValue builtin)
    go value = logSimplify getNameContext mkAt "at" value $ do
      forcedValue <- forceThunk value
      maybeStackResult <- goStack forcedValue
      case maybeStackResult of
        Just result -> result
        Nothing -> do
          simplifiedValue <- simplify (Forced forcedValue)
          let maybeResult =
                goOp1 simplifiedValue liftableTensorOp1s
                  <|> goOp2 simplifiedValue liftableTensorOp2s
                  <|> goForeach simplifiedValue
          case maybeResult of
            Just result -> result
            Nothing -> do
              evalResult <- evalOrRebuild accessAtTensor evalAtTensor $ args {atTensor = Forced simplifiedValue}
              forceThunk evalResult

    -- If the tensor is already a stack and the index is a literal, then select
    -- the element before simplifying, so as to avoid simplifying the other elements
    -- of the stack.
    goStack :: ForcedValue builtin -> m (Maybe (m (ForcedValue builtin)))
    goStack forcedTensor = case getExpr accessStackTensor forcedTensor of
      Nothing -> return Nothing
      Just stackArgs -> do
        forcedIndex <- forceThunk index
        return $ case forcedIndex of
          IIndexLiteral i _ -> Just $ simplify (stackElements stackArgs !! i)
          _ -> Nothing

    goOp1 :: ForcedValue builtin -> [TensorOpEvalData ForcedValue Thunk TensorOp1Args builtin] -> Maybe (m (ForcedValue builtin))
    goOp1 forcedTensor = \case
      (accessOp1, _) : remainingOp1s -> case getExpr accessOp1 forcedTensor of
        Just (TensorOp1Args _ xs) -> Just $ do
          xsi <- Forced <$> go xs
          return $ mkExpr accessOp1 (TensorOp1Args ds xsi)
        _ -> goOp1 forcedTensor remainingOp1s
      [] -> Nothing

    goOp2 :: ForcedValue builtin -> [TensorOpEvalData ForcedValue Thunk TensorOp2Args builtin] -> Maybe (m (ForcedValue builtin))
    goOp2 forcedTensor = \case
      (accessOp2, _) : remainingOps2 -> case getExpr accessOp2 forcedTensor of
        Just (TensorOp2Args _ xs ys) -> Just $ do
          xsi <- Forced <$> go xs
          ysi <- Forced <$> go ys
          return $ mkExpr accessOp2 $ TensorOp2Args ds xsi ysi
        _ -> goOp2 forcedTensor remainingOps2
      _ -> Nothing

    goForeach :: ForcedValue builtin -> Maybe (m (ForcedValue builtin))
    goForeach forcedTensor = case getExpr accessForeachTensor forcedTensor of
      Just (ForeachTensorArgs _ _ _ fn) -> Just $ forceApp fn [explicit index]
      _ -> Nothing

    mkAt :: Thunk builtin -> Thunk builtin
    mkAt tensor = Forced $ mkExpr accessAtTensor $ args {atTensor = tensor}
