module Vehicle.Compile.LowerNot
  ( NegatableBuiltin,
    lowerNot,
    lowerNotStep,
    negateQuantifierBody,
  )
where

import Vehicle.Compile.Normalise.Core (NormalisableBuiltin)
import Vehicle.Compile.Normalise.Force (MonadNorm, forceThunk)
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly)
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor (mapTensor)
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Free.Context (MonadFreeContext)

--------------------------------------------------------------------------------
-- Not elimination

-- | Builtins with the operations needed to push a `not` through an expression.
type NegatableBuiltin builtin =
  ( NormalisableBuiltin builtin,
    BuiltinHasBoolLiterals builtin,
    BuiltinHasForeach builtin,
    BuiltinHasIndexLiterals builtin,
    BuiltinHasListLiterals builtin,
    BuiltinHasNatLiterals builtin,
    BuiltinHasNatType builtin,
    BuiltinHasRatLiterals builtin,
    BuiltinHasTensors builtin
  )

-- | Pushes a `not` inwards until it is eliminated, unblocking the expression
-- whenever it gets stuck. Negations in the bodies of binders are not eliminated,
-- and neither are those of bound variables as they cannot be reduced further.
lowerNot ::
  forall m.
  (MonadLogger m, MonadNameContext m, MonadFreeContext Builtin m) =>
  -- | How to unblock an expression that the `not` cannot be pushed through.
  (Thunk Builtin -> m (Thunk Builtin)) ->
  TensorOp1Args (Thunk Builtin) ->
  m (Thunk Builtin)
lowerNot unblock (TensorOp1Args dimensions tensor) = go dimensions tensor
  where
    go :: Thunk Builtin -> Thunk Builtin -> m (Thunk Builtin)
    go dims value = do
      forcedValue <- forceThunk value
      maybeResult <- lowerNotStep go dims forcedValue
      result <- case (maybeResult, forcedValue) of
        (Just result, _) -> return result
        (Nothing, VBoundVar {}) -> return $ Forced $ mkExpr accessNotTensor $ TensorOp1Args dims (Forced forcedValue)
        (Nothing, _) -> go dims =<< unblock (Forced forcedValue)

      logDebugM MaxDetail $ do
        ctx <- getNameContext
        return $ "push-not:" <+> prettyFriendly (WithContext result ctx)

      return result

-- | Pushes a `not` through the head of an expression. Returns `Nothing` if it is
-- stuck, i.e. the head is not an operation that a `not` can be pushed through.
lowerNotStep ::
  forall builtin m.
  (MonadNorm builtin m, NegatableBuiltin builtin) =>
  -- | How to negate a sub-expression, given its dimensions and value.
  (Thunk builtin -> Thunk builtin -> m (Thunk builtin)) ->
  -- | The dimensions of the expression.
  Thunk builtin ->
  -- | The expression being negated.
  ForcedValue builtin ->
  m (Maybe (Thunk builtin))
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
    done :: Accessor (ForcedValue builtin) args -> args -> m (Maybe (Thunk builtin))
    done accessor args = return $ Just $ Forced $ mkExpr accessor args

-- | Negates a comparison. As the reduction dimensions are universally quantified
-- over, negating them results in an existential, e.g. `not (xs <= ys)` becomes
-- `reduceOr (xs .> ys)` where `.>` is the pointwise comparison.
negateCompareRatTensor ::
  forall builtin m.
  (MonadNorm builtin m, NegatableBuiltin builtin) =>
  (ComparisonOp, TensorComparisonArgs (Thunk builtin)) ->
  m (ForcedValue builtin)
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
  (NegatableBuiltin builtin) =>
  QuantifyRatTensorArgs (Thunk builtin) (Closure builtin) ->
  QuantifyRatTensorArgs (Thunk builtin) (Closure builtin)
negateQuantifierBody args = do
  let Closure env body = quantifyBody args
  let newBody = mkExpr accessNotTensor $ TensorOp1Args IDimNil body
  args {quantifyBody = Closure env newBody}

negateRecordQuantifierBody ::
  (NegatableBuiltin builtin) =>
  QuantifyRecordArgs (Thunk builtin) (Closure builtin) ->
  QuantifyRecordArgs (Thunk builtin) (Closure builtin)
negateRecordQuantifierBody (QuantifyRecordArgs typ binder (Closure env body)) = do
  let newBody = mkExpr accessNotTensor $ TensorOp1Args IDimNil body
  QuantifyRecordArgs
    { quantifyRecordType = typ,
      quantifyRecordBinder = binder,
      quantifyRecordBody = Closure env newBody
    }

negateForeachArgs ::
  (MonadNorm builtin m, NegatableBuiltin builtin) =>
  ForeachTensorArgs (Thunk builtin) ->
  m (ForeachTensorArgs (Thunk builtin))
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
