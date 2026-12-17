module Vehicle.Compile.Normalise.Simplify.If
  ( simplifyIf,
    unfoldIf,
  )
where

import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Simplify.Core
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue as Forced
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Free.Context (MonadFreeContext)

-----------------------------------------------------------------------------
-- If

-- | If the condition of an `if` is closed (e.g. depends only on index literals)
-- then select the branch now, rather than leaving the `if` to be unblocked
-- (and the surrounding tensor expression to be split up element-wise) later.
simplifyIf ::
  (MonadSimplify builtin m) =>
  SimplifyFn builtin m ->
  IfArgs (Thunk builtin) ->
  m (ForcedValue builtin)
simplifyIf simplify (IfArgs t c e1 e2) = do
  fc <- simplifyCondition simplify c
  let args = IfArgs t (Forced fc) e1 e2
  evalResult <- evalIf args
  case evalResult of
    Evaluated branch -> simplify branch
    Unevaluable -> return $ mkExpr accessIf args

-- | Cheaply decides conditions built from comparisons of index/nat literals.
simplifyCondition ::
  forall builtin m.
  (MonadSimplify builtin m) =>
  SimplifyFn builtin m ->
  Thunk builtin ->
  m (ForcedValue builtin)
simplifyCondition simplify c = do
  fc <- simplify c
  case fc of
    (getExpr accessCompareIndex -> Just (op, args)) ->
      force =<< evalOrRebuild (accessArgsForOp accessCompareIndex op) (evalCompareIndex op) args
    (getExpr accessCompareNat -> Just (op, args)) ->
      force =<< evalOrRebuild (accessArgsForOp accessCompareNat op) (evalCompareNat op) args
    (getExpr accessCompareRatTensor -> Just (op, TensorComparisonArgs pDims rDims xs ys)) -> do
      xs' <- Forced <$> simplify xs
      ys' <- Forced <$> simplify ys
      let args = TensorComparisonArgs pDims rDims xs' ys'
      force =<< evalOrRebuild (accessArgsForOp accessCompareRatTensor op) (evalCompareRatTensor op) args
    (getExpr accessAndTensor -> Just (TensorOp2Args ds x y)) -> do
      x' <- Forced <$> simplifyCondition simplify x
      y' <- Forced <$> simplifyCondition simplify y
      force =<< evalOrRebuildAnd (TensorOp2Args ds x' y')
    (getExpr accessOrTensor -> Just (TensorOp2Args ds x y)) -> do
      x' <- Forced <$> simplifyCondition simplify x
      y' <- Forced <$> simplifyCondition simplify y
      force =<< evalOrRebuildOr (TensorOp2Args ds x' y')
    _ -> return fc

-- | Eliminates an `if` over booleans, i.e. `if c then x else y` becomes
-- `(c and x) or (not c and y)`.
unfoldIf ::
  (MonadLogger m, MonadNameContext m, MonadFreeContext Builtin m) =>
  IfArgs (Thunk Builtin) ->
  m (Thunk Builtin)
unfoldIf (IfArgs _ c x y) = do
  let dims = Forced $ mkDims []
  cAndX <- evalOrRebuildAnd $ TensorOp2Args dims c x
  notC <- evalOrRebuildNot (TensorOp1Args dims c)
  notCAndY <- evalOrRebuildAnd $ TensorOp2Args dims notC y
  result <- evalOrRebuildOr $ TensorOp2Args dims cAndX notCAndY
  logDebugM MaxDetail $ do
    nameCtx <- getNameContext
    return $ "unfold-if" <+> prettyFriendly (WithContext result nameCtx)
  return result
