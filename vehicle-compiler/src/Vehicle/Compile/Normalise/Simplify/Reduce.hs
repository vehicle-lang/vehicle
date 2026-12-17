module Vehicle.Compile.Normalise.Simplify.Reduce
  ( simplifyReduceAndTensor,
    simplifyReduceOrTensor,
    simplifyReduceMinTensor,
    simplifyReduceMaxTensor,
    simplifyReduceAddTensor,
    simplifyReduceMulTensor,
  )
where

import Vehicle.Compile.Normalise.Core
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
-- Reductions

simplifyReduceTensor ::
  forall m b.
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  Doc b ->
  TensorOp2Accessor ForcedValue Thunk Builtin ->
  TensorReductionAccessor ForcedValue Thunk Builtin ->
  EvalSimple ForcedValue Thunk TensorReductionArgs Builtin m ->
  Maybe ((ComparisonOp, TensorComparisonArgs (Thunk Builtin)) -> m (Maybe (ForcedValue Builtin))) ->
  TensorReductionArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyReduceTensor simplify opName accessBop accessReductionOp evalReductionOp simplifyComparison (TensorReductionArgs dims t) =
  logCompilerSection2 MaxDetail ("simplify-" <> opName) $ go . Forced =<< simplify t
  where
    go :: Thunk Builtin -> m (ForcedValue Builtin)
    go tensor = logSimplify getNameContext mkReduceTensor opName tensor $ do
      forcedTensor <- force tensor
      maybeResult <- case forcedTensor of
        (getExpr accessBop -> Just (TensorOp2Args _ds xs ys)) -> do
          xs' <- Forced <$> go xs
          ys' <- Forced <$> go ys
          return $
            Just $
              mkExpr accessBop $
                TensorOp2Args
                  { tensorOp2Dims = Forced IDimNil,
                    tensorOp2Arg1 = xs',
                    tensorOp2Arg2 = ys'
                  }
        (getExpr accessCompareRatTensor -> Just args) ->
          case simplifyComparison of
            Nothing -> return Nothing
            Just simplifyComp -> simplifyComp args
        _ -> return Nothing

      case maybeResult of
        Just result -> return result
        Nothing -> do
          evalResult <-
            evalOrRebuild accessReductionOp evalReductionOp $
              TensorReductionArgs
                { tensorReductionDims = dims,
                  tensorReductionTensor = tensor
                }
          forceThunk evalResult

    mkReduceTensor :: Thunk Builtin -> Thunk Builtin
    mkReduceTensor tensor = Forced $ mkExpr accessReductionOp $ TensorReductionArgs dims tensor

simplifyReduceAndTensor ::
  forall m.
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  TensorReductionArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyReduceAndTensor simplify =
  simplifyReduceTensor simplify "reduceAnd" accessAndTensor accessReduceAnd evalReduceAndTensor (Just simplifyPointwiseComparison)
  where
    simplifyPointwiseComparison :: (ComparisonOp, TensorComparisonArgs (Thunk Builtin)) -> m (Maybe (ForcedValue Builtin))
    simplifyPointwiseComparison (op, TensorComparisonArgs pDims rDims xs ys)
      | op == Ne = return Nothing
      | otherwise = do
          rDims' <- evalOrRebuildAppendList $ AppendListArgs (Forced INatType) pDims rDims
          let args =
                TensorComparisonArgs
                  { tensorPointwiseDims = Forced IDimNil,
                    tensorReduceDims = rDims',
                    tensorOp2Arg1 = xs,
                    tensorOp2Arg2 = ys
                  }
          return $ Just $ mkExpr accessCompareRatTensor (op, args)

simplifyReduceOrTensor ::
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  TensorReductionArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyReduceOrTensor simplify = simplifyReduceTensor simplify "reduceOr" accessOrTensor accessReduceOr evalReduceOrTensor Nothing

simplifyReduceMinTensor ::
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  TensorReductionArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyReduceMinTensor simplify = simplifyReduceTensor simplify "reduceMin" accessMinRatTensor accessReduceMinRat evalReduceMinRatTensor Nothing

simplifyReduceMaxTensor ::
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  TensorReductionArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyReduceMaxTensor simplify = simplifyReduceTensor simplify "reduceMax" accessMaxRatTensor accessReduceMaxRat evalReduceMaxRatTensor Nothing

simplifyReduceAddTensor ::
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  TensorReductionArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyReduceAddTensor simplify = simplifyReduceTensor simplify "reduceAdd" accessAddRatTensor accessReduceAddRat evalReduceAddRatTensor Nothing

simplifyReduceMulTensor ::
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  TensorReductionArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyReduceMulTensor simplify = simplifyReduceTensor simplify "reduceMul" accessMulRatTensor accessReduceMulRat evalReduceMulRatTensor Nothing
