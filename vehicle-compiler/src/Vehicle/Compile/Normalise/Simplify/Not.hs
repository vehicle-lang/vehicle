module Vehicle.Compile.Normalise.Simplify.Not
  ( lowerNotStep,
    simplifyNotTensor,
    negateQuantifierBody,
  )
where

import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Force (MonadNorm, forceThunk)
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Normalise.Simplify.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor (mapTensor)
import Vehicle.Data.Variable.Bound.Context.Name

--------------------------------------------------------------------------------
-- Not elimination

-- | Pushes a `not` through the head of an expression. Returns `Nothing` if it is
-- stuck, i.e. the head is not an operation that a `not` can be pushed through.
lowerNotStep ::
  forall m.
  (MonadNorm Builtin m) =>
  -- | How to negate a sub-expression, given its dimensions and value.
  (Thunk Builtin -> Thunk Builtin -> m (Thunk Builtin)) ->
  -- | The dimensions of the expression.
  Thunk Builtin ->
  -- | The expression being negated.
  ForcedValue Builtin ->
  m (Maybe (Thunk Builtin))
lowerNotStep negateArg dims = \case
  -- Base cases
  (getExpr accessBoolTensorLiteral -> Just xs) ->
    done accessBoolTensorLiteral $ mapTensor not xs
  (getExpr accessNotTensor -> Just args) ->
    return $ Just $ tensorOp1Arg args
  (getExpr accessCompareIndex -> Just (op, args)) ->
    done accessCompareIndex (neg op, args)
  (getExpr accessCompareNat -> Just (op, args)) ->
    done accessCompareNat (neg op, args)
  (getExpr accessCompareRatTensor -> Just args) ->
    Just . Forced <$> negateCompareRatTensor args
  (getExpr accessQuantifyRatTensor -> Just (q, args)) ->
    done accessQuantifyRatTensor (neg q, negateQuantifierBody args)
  (getExpr accessQuantifyRecord -> Just (q, args)) ->
    done accessQuantifyRecord (neg q, negateRecordQuantifierBody args)
  (getExpr accessQuantifyFiniteTensor -> Just (q, args)) ->
    done accessQuantifyFiniteTensor (neg q, negateFiniteTensorPredicate args)
  (getExpr accessForeachTensor -> Just args) ->
    done accessForeachTensor =<< negateForeachArgs args
  -- Recursive cases
  (getExpr accessConstTensor -> Just args) ->
    done accessConstTensor =<< traverseConstTensorValue (negateArg (Forced IDimNil)) args
  (getExpr accessStackTensor -> Just args) ->
    done accessStackTensor =<< traverseStackTensorElements (negateArg (stackRemainingDims args)) args
  (getExpr accessOrTensor -> Just args) ->
    done accessAndTensor =<< traverseTensorOp2Args (negateArg dims) args
  (getExpr accessAndTensor -> Just args) ->
    done accessOrTensor =<< traverseTensorOp2Args (negateArg dims) args
  (getExpr accessImpliesTensor -> Just (TensorOp2Args _ xs ys)) ->
    done accessAndTensor . TensorOp2Args dims xs =<< negateArg dims ys
  (getExpr accessIf -> Just args) ->
    done accessIf =<< traverseIfArgBranches (negateArg dims) args
  (getExpr accessReduceOr -> Just args) ->
    done accessReduceAnd =<< traverseReductionArgs (negateArg (tensorReductionDims args)) args
  (getExpr accessReduceAnd -> Just args) ->
    done accessReduceOr =<< traverseReductionArgs (negateArg (tensorReductionDims args)) args
  (getExpr accessAtTensor -> Just args) ->
    done accessAtTensor =<< traverseAtTensorArg (negateArg $ Forced $ IDimCons (atFirstDim args) dims) args
  -- Stuck
  _ -> return Nothing
  where
    done :: Accessor (ForcedValue Builtin) args -> args -> m (Maybe (Thunk Builtin))
    done accessor args = return $ Just $ Forced $ mkExpr accessor args

-- | Negates a comparison. As the reduction dimensions are universally quantified
-- over, negating them results in an existential, e.g. `not (xs <= ys)` becomes
-- `reduceOr (xs .> ys)` where `.>` is the pointwise comparison.
negateCompareRatTensor ::
  forall m.
  (MonadNorm Builtin m) =>
  (ComparisonOp, TensorComparisonArgs (Thunk Builtin)) ->
  m (ForcedValue Builtin)
negateCompareRatTensor (op, TensorComparisonArgs pDims rDims xs ys) = do
  fpDims <- forceThunk pDims
  frDims <- forceThunk rDims
  case (fpDims, frDims) of
    (_, IDimNil) -> return $ mkExpr accessCompareRatTensor (neg op, TensorComparisonArgs pDims rDims xs ys)
    (IDimNil, _) -> do
      let pointwiseArgs =
            TensorComparisonArgs
              { tensorPointwiseDims = Forced frDims,
                tensorReduceDims = Forced IDimNil,
                tensorOp2Arg1 = xs,
                tensorOp2Arg2 = ys
              }
      let pointwiseComparison = Forced $ mkExpr accessCompareRatTensor (neg op, pointwiseArgs)
      return $ mkExpr accessReduceOr $ TensorReductionArgs (Forced frDims) pointwiseComparison
    _ -> developerError "negation of mixed comparisons not yet implemented"

negateQuantifierBody ::
  QuantifyRatTensorArgs (Thunk Builtin) (Closure Builtin) ->
  QuantifyRatTensorArgs (Thunk Builtin) (Closure Builtin)
negateQuantifierBody args = do
  let Closure env body = quantifyBody args
  let newBody = mkExpr accessNotTensor $ TensorOp1Args IDimNil body
  args {quantifyBody = Closure env newBody}

negateRecordQuantifierBody ::
  QuantifyRecordArgs (Thunk Builtin) (Closure Builtin) ->
  QuantifyRecordArgs (Thunk Builtin) (Closure Builtin)
negateRecordQuantifierBody (QuantifyRecordArgs typ binder (Closure env body)) = do
  let newBody = mkExpr accessNotTensor $ TensorOp1Args IDimNil body
  QuantifyRecordArgs
    { quantifyRecordType = typ,
      quantifyRecordBinder = binder,
      quantifyRecordBody = Closure env newBody
    }

-- | Negates the predicate, which need not be a lambda, i.e. `f` becomes
-- `\x -> not (f x)`.
negateFiniteTensorPredicate ::
  QuantifyFiniteTensorArgs (Thunk Builtin) ->
  QuantifyFiniteTensorArgs (Thunk Builtin)
negateFiniteTensorPredicate args = do
  let env = BoundEnv [(mkExplicitBinder () Nothing, quantifyFiniteTensorPredicate args)]
  let binderType = Forced $ ITensorType (quantifyFiniteTensorElemType args) (quantifyFiniteTensorDims args)
  let binder = mkExplicitBinder binderType (Just (mempty, "x"))
  let application = normAppList (BoundVar mempty (Ix 1)) [explicit (BoundVar mempty (Ix 0))]
  let body = mkExpr accessNotTensor $ TensorOp1Args IDimNil application
  args {quantifyFiniteTensorPredicate = Forced $ VLam binder (Closure env body)}

negateForeachArgs ::
  (MonadNorm Builtin m) =>
  ForeachTensorArgs (Thunk Builtin) ->
  m (ForeachTensorArgs (Thunk Builtin))
negateForeachArgs (ForeachTensorArgs t d ds fn) = do
  forcedFn <- forceThunk fn
  (binder, Closure env body) <- case forcedFn of
    VLam binder closure -> return (binder, closure)
    _ -> developerError "Malformed foreachTensor"
  lv <- getBinderDepth
  let ds' = unnormalise lv ds
  let newBody = mkExpr accessNotTensor $ TensorOp1Args ds' body
  let newFn = Forced $ VLam binder (Closure env newBody)
  return $ ForeachTensorArgs t d ds newFn

simplifyNotTensor ::
  forall m.
  (MonadNorm Builtin m) =>
  SimplifyFn m ->
  TensorOp1Args (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyNotTensor simplify (TensorOp1Args dimensions tensor) =
  logCompilerSection2 MaxDetail "simplify-not" $
    go dimensions tensor
  where
    go :: Thunk Builtin -> Thunk Builtin -> m (ForcedValue Builtin)
    go dims value = logSimplify getNameContext (mkNot dims) "not" value $ do
      simplifiedValue <- simplify value
      maybeResult <- lowerNotStep (\ds x -> return $ mkNot ds x) dims simplifiedValue
      forceThunk =<< case maybeResult of
        Just result -> return result
        Nothing -> evalOrRebuildNot $ TensorOp1Args dims value

    mkNot :: Thunk Builtin -> Thunk Builtin -> Thunk Builtin
    mkNot dims value = Forced $ mkExpr accessNotTensor $ TensorOp1Args dims value
