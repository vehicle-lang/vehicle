module Vehicle.Compile.Normalise.Simplify.Foreach
  ( simplifyForeachTensor,
  )
where

import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.Foldable (asum)
import Data.Set qualified as Set
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Normalise.Simplify.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Core.BasicOperations (ComparisonOp (..))
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Code.ForcedValue as Forced
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor
import Vehicle.Data.Variable.Bound.Context.Name

-----------------------------------------------------------------------------
-- Foreach

-- | An optimised evaluation procedure for `Foreach` that attempts to minimise the
-- amount of work needed by lifting operations to higher-tensor levels.
-- For example `foreach i . xs ! i + ys ! i` becomes `xs + ys`.
simplifyForeachTensor ::
  forall builtin m.
  (MonadSimplify builtin m) =>
  SimplifyFn builtin m ->
  ForeachTensorArgs (Thunk builtin) ->
  m (ForcedValue builtin)
simplifyForeachTensor simplify (ForeachTensorArgs t d ds fn) =
  logCompilerSection2 MaxDetail "simplify-foreach" $
    case getExpr accessForcedLamC fn of
      Just (binder, closure) -> do
        ctx <- getNameContext
        let lv = boundCtxLv ctx
        let body = extendClosureWithBound closure binder lv

        let createForeachArgs tElem elemDims newBody = do
              let newBody' = unnormalise (lv + 1) newBody
              let newLam = mkExpr accessForcedLamC (binder, Closure (namedBoundContextToEnv ctx) newBody')
              ForeachTensorArgs tElem d elemDims newLam

        addNameToContext binder $ do
          simplifiedBody <- simplify body
          liftForeach simplify ctx createForeachArgs lv d ds t (Forced simplifiedBody)
      _ -> unexpectedExprError "NBE" "foreachIndex"

liftForeach ::
  forall builtin m.
  (MonadSimplify builtin m) =>
  SimplifyFn builtin m ->
  NamedBoundCtx ->
  (Thunk builtin -> Thunk builtin -> Thunk builtin -> ForeachTensorArgs (Thunk builtin)) ->
  Lv ->
  Thunk builtin ->
  Thunk builtin ->
  Thunk builtin ->
  Thunk builtin ->
  m (ForcedValue builtin)
liftForeach simplify outputCtx createForeachArgs lv dim = go
  where
    -- Note that `elemDims` are the dimensions of `body` which may differ from
    -- the dimensions of the original body of the `foreach` (e.g. when recursing
    -- into the arguments of a comparison which reduces over some dimensions).
    go ::
      Thunk builtin ->
      Thunk builtin ->
      Thunk builtin ->
      m (ForcedValue builtin)
    go elemDims typ body = logSimplify (return outputCtx) (mkForeach elemDims) "foreach" body $ do
      forcedBody <- force body
      -- Try each of the following in turn until it works.
      maybeResult <-
        runMaybeT $
          asum $
            map
              MaybeT
              [ goOp1 forcedBody liftableTensorOp1s,
                goOp2 forcedBody liftableTensorOp2s,
                goComparisons forcedBody liftableTensorComparisons,
                goConst forcedBody,
                goLiterals forcedBody tensorLiterals,
                goAt forcedBody
              ]
      case maybeResult of
        Just result -> return result
        Nothing -> do
          -- `ConstTensor` requires a scalar value so only use it if the body is zero-dimensional.
          forcedElemDims <- force elemDims
          case forcedElemDims of
            IDimNil
              | doesNotReferenceBoundVar body -> do
                  let dims = Forced $ IDimCons dim $ Forced IDimNil
                  let constArgs = ConstTensorArgs typ body dims
                  forceThunk =<< evalOrRebuildConst constArgs
            _ -> do
              let args = createForeachArgs typ elemDims body
              maybeEvalResult <- evalForeachTensor args
              case maybeEvalResult of
                Unevaluable -> return $ mkExpr accessForeachTensor args
                Evaluated xs -> simplify xs

    -- Distribute the `foreach` across a liftable operation (e.g. `not`).
    -- e.g. `foreach i . op (x(i))` -> `op (foreach i . x(i))`
    goOp1 ::
      ForcedValue builtin ->
      [TensorOpEvalData ForcedValue Thunk TensorOp1Args builtin] ->
      m (Maybe (ForcedValue builtin))
    goOp1 body = \case
      (accessOp1, typ) : remainingOp1s -> case getExpr accessOp1 body of
        Just (TensorOp1Args ds e) -> do
          e' <- Forced <$> go ds (Forced typ) e
          return $ Just $ mkExpr accessOp1 (TensorOp1Args (Forced $ IDimCons dim ds) e')
        _ -> goOp1 body remainingOp1s
      [] -> return Nothing

    -- Distribute the `foreach` across a liftable operation (e.g. `and`).
    -- e.g. `foreach i . x(i) op y(i)` -> `(foreach i . x(i)) op (forall i . y(i))`
    goOp2 ::
      ForcedValue builtin ->
      [TensorOpEvalData ForcedValue Thunk TensorOp2Args builtin] ->
      m (Maybe (ForcedValue builtin))
    goOp2 body = \case
      (accessOp2, typ) : remainingOps -> case getExpr accessOp2 body of
        Just (TensorOp2Args ds e1 e2) -> do
          e1' <- Forced <$> go ds (Forced typ) e1
          e2' <- Forced <$> go ds (Forced typ) e2
          let newSpine = TensorOp2Args (Forced $ IDimCons dim ds) e1' e2'
          return $ Just $ mkExpr accessOp2 newSpine
        _ -> goOp2 body remainingOps
      [] -> return Nothing

    -- Eliminate `forall i . e ! i` into `e` if `e` does not reference `i`
    goAt :: ForcedValue builtin -> m (Maybe (ForcedValue builtin))
    goAt value = case getExpr accessAtTensor value of
      Just (AtTensorArgs _ _ _ xs i) -> do
        i' <- force i
        case i' of
          VBoundVar lv1 []
            | lv1 == lv && doesNotReferenceBoundVar xs ->
                Just <$> force xs
          _ -> return Nothing
      _ -> return Nothing

    goLiterals :: ForcedValue builtin -> [TensorLiteralAccessor ForcedValue builtin] -> m (Maybe (ForcedValue builtin))
    goLiterals value literals = case literals of
      Wrapper Access {..} : remainingLiterals -> do
        forcedDim <- force dim
        case (getExpr value, forcedDim) of
          (Just xs, INatLiteral dim') -> return $ Just $ mkExpr $ extendTensor dim' xs
          _ -> goLiterals value remainingLiterals
      _ -> return Nothing

    -- Distribute the `foreach` across comparisons operation (e.g. `<=`).
    -- e.g. `foreach i . x(i) op y(i)` -> `(foreach i . x(i)) op (forall i . y(i))`
    goComparisons ::
      ForcedValue builtin ->
      [TensorComparisonOpEvalData ForcedValue Thunk builtin] ->
      m (Maybe (ForcedValue builtin))
    goComparisons body = \case
      (accessOp, typ) : remainingOps -> do
        case getExpr accessOp body of
          Just (op, TensorComparisonArgs pDims rDims e1 e2) | op /= Ne -> do
            argDims <- evalOrRebuildAppendList (AppendListArgs (Forced INatType) pDims rDims)
            e1' <- go argDims (exprToThunk typ) e1
            e2' <- go argDims (exprToThunk typ) e2
            let newSpine = TensorComparisonArgs (exprToThunk $ IDimCons dim pDims) rDims (exprToThunk e1') (exprToThunk e2')
            return $ Just $ mkExpr accessOp (op, newSpine)
          _ -> goComparisons body remainingOps
      [] -> return Nothing

    goConst :: ForcedValue builtin -> m (Maybe (ForcedValue builtin))
    goConst value = case getExpr accessConstTensor value of
      Just (ConstTensorArgs t x ds) | doesNotReferenceBoundVar x -> do
        return $
          Just $
            mkExpr accessConstTensor $
              ConstTensorArgs t x (Forced $ IDimCons dim ds)
      _ -> return Nothing

    mkForeach :: Thunk builtin -> Thunk builtin -> Thunk builtin
    mkForeach elemDims body = Forced $ mkExpr accessForeachTensor $ createForeachArgs (Forced IRatType) elemDims body

    doesNotReferenceBoundVar :: Thunk builtin -> Bool
    doesNotReferenceBoundVar value = lv `Set.notMember` Forced.boundVariablesIn (lv + 1) value
