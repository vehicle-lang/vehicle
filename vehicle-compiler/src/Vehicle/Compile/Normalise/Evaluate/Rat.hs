module Vehicle.Compile.Normalise.Evaluate.Rat where

import Control.Monad (foldM, zipWithM)
import Data.Maybe (isNothing)
import Data.Ratio
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate.Bool
import Vehicle.Compile.Normalise.Evaluate.Core
import Vehicle.Compile.Normalise.Evaluate.List
import Vehicle.Compile.Normalise.Evaluate.Tensor
import Vehicle.Data.Builtin.Core.BasicOperations (ComparisonOp (..), comparisonOp)
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Code.Interface
import Vehicle.Data.Real (ExtendedRational (..))
import Vehicle.Data.Tensor

-----------------------------------------------------------------------------
-- Rational tensors

evalNegRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin) => EvalSimple expr thunk TensorOp1Args builtin m
evalNegRatTensor = evalTensorOp1 accessNegRatTensor accessRatTensorLiteral (\x -> -x)

evalLogRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin, BuiltinHasRatType builtin) => EvalSimple expr thunk TensorOp1Args builtin m
evalLogRatTensor = evalIrrationalRatTensor accessLogRatTensor

evalExpRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin, BuiltinHasRatType builtin) => EvalSimple expr thunk TensorOp1Args builtin m
evalExpRatTensor = evalIrrationalRatTensor accessExpRatTensor

-- | Evaluates an operation whose result is not rational in general, and so which
-- cannot be evaluated on literals. It can only be distributed over the elements
-- of a tensor.
evalIrrationalRatTensor ::
  forall expr thunk builtin m.
  (MonadNormBuiltin m, HasRatExpr expr thunk builtin, BuiltinHasRatType builtin) =>
  Accessor (expr builtin) (TensorOp1Args (thunk builtin)) ->
  EvalSimple expr thunk TensorOp1Args builtin m
evalIrrationalRatTensor accessOp (TensorOp1Args dims xs) = do
  fdims <- force @expr dims
  fxs <- force @expr xs
  case (fdims, fxs) of
    (_, getExpr accessConstTensor -> Just args) ->
      return $ Evaluated $ exprToThunk $ mkExpr accessConstTensor $ mapConstTensorValue (applyOp $ exprToThunk IDimNil) args
    (IDimCons _ ds, getExpr accessStackTensor -> Just args) ->
      return $ Evaluated $ exprToThunk $ mkExpr accessStackTensor $ mapStackTensorElements (applyOp ds) args
    (IDimCons d ds, IRatTensor t) -> do
      let elements = applyOp ds . exprToThunk . IRatTensor <$> unstack t
      return $ Evaluated $ exprToThunk $ mkExpr accessStackTensor $ StackTensorArgs (exprToThunk IRatType) d ds elements
    _ -> return Unevaluable
  where
    applyOp :: thunk builtin -> thunk builtin -> thunk builtin
    applyOp ds x = exprToThunk $ mkExpr accessOp $ TensorOp1Args ds x

evalAddRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin) => EvalSimple expr thunk TensorOp2Args builtin m
evalAddRatTensor = evalTensorOp2 accessAddRatTensor accessRatTensorLiteral (+) (Just 0) (Just 0) Nothing Nothing

evalMulRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin) => EvalSimple expr thunk TensorOp2Args builtin m
evalMulRatTensor = evalTensorOp2 accessMulRatTensor accessRatTensorLiteral (*) (Just 1) (Just 1) (Just 0) (Just 0)

evalSubRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin) => EvalSimple expr thunk TensorOp2Args builtin m
evalSubRatTensor = evalTensorOp2 accessSubRatTensor accessRatTensorLiteral (-) Nothing (Just 0) Nothing Nothing

evalDivRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin) => EvalSimple expr thunk TensorOp2Args builtin m
evalDivRatTensor = evalTensorOp2 accessDivRatTensor accessRatTensorLiteral (/) Nothing (Just 1) Nothing Nothing

evalMinRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin) => EvalSimple expr thunk TensorOp2Args builtin m
evalMinRatTensor = evalTensorOp2 accessMinRatTensor accessRatTensorLiteral min Nothing Nothing Nothing Nothing

evalMaxRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin) => EvalSimple expr thunk TensorOp2Args builtin m
evalMaxRatTensor = evalTensorOp2 accessMaxRatTensor accessRatTensorLiteral max Nothing Nothing Nothing Nothing

evalPowRatTensor :: forall expr thunk builtin m. (MonadNormBuiltin m, HasRatExpr expr thunk builtin) => EvalSimple expr thunk TensorOp2Args builtin m
evalPowRatTensor (TensorOp2Args dims xs e) = do
  dims' <- force @expr dims
  xs' <- force @expr xs
  e' <- force @expr e
  case (xs', e') of
    (IRatTensor t, IRatLiteral (Finite n))
      -- We can only evaluate this if the exponent is an integer
      | denominator n == 1 -> return $ Evaluated $ exprToThunk $ IRatTensor (mapTensor (^^ numerator n) t)
    -- The exponent is a scalar that is shared between all the elements.
    (getExpr accessConstTensor -> Just args, _) -> do
      args' <- traverseConstTensorValue (evalElement (exprToThunk IDimNil)) args
      return $ Evaluated $ exprToThunk $ mkExpr accessConstTensor args'
    (getExpr accessStackTensor -> Just args, _) | IDimCons _ ds <- dims' -> do
      args' <- traverseStackTensorElements (evalElement ds) args
      return $ Evaluated $ exprToThunk $ mkExpr accessStackTensor args'
    _ -> return Unevaluable
  where
    evalElement :: thunk builtin -> thunk builtin -> m (thunk builtin)
    evalElement ds x = evalOrRebuild accessPowRatTensor evalPowRatTensor $ TensorOp2Args ds x e

evalReduceAddRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin, PrintableBuiltin builtin) => EvalSimple expr thunk TensorReductionArgs builtin m
evalReduceAddRatTensor = evalReduceTensor accessReduceAddRat accessRatTensorLiteral accessAddRatTensor (+) 0 False

evalReduceMulRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin, PrintableBuiltin builtin) => EvalSimple expr thunk TensorReductionArgs builtin m
evalReduceMulRatTensor = evalReduceTensor accessReduceMulRat accessRatTensorLiteral accessMulRatTensor (*) 1 False

evalReduceMinRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin, PrintableBuiltin builtin) => EvalSimple expr thunk TensorReductionArgs builtin m
evalReduceMinRatTensor = evalReduceTensor accessReduceMinRat accessRatTensorLiteral accessMinRatTensor min PosInfinity True

evalReduceMaxRatTensor :: (MonadNormBuiltin m, HasRatExpr expr thunk builtin, PrintableBuiltin builtin) => EvalSimple expr thunk TensorReductionArgs builtin m
evalReduceMaxRatTensor = evalReduceTensor accessReduceMaxRat accessRatTensorLiteral accessMaxRatTensor max NegInfinity True

-----------------------------------------------------------------------------
-- Comparisons

-- | Evaluates `compareRatTensor op {pDims} {rDims} xs ys` where `xs` and `ys`
-- have shape `pDims ++ rDims`. The result is a boolean tensor of shape `pDims`
-- whose elements are true iff the comparison holds for every element of the
-- corresponding sub-tensors of shape `rDims`.
evalCompareRatTensor ::
  forall expr thunk builtin m.
  (MonadNormBuiltin m, HasBoolExpr expr thunk builtin, BuiltinHasBoolType builtin, HasRatExpr expr thunk builtin, PrintableBuiltin builtin, HasTensorLiterals expr builtin) =>
  ComparisonOp ->
  EvalSimple expr thunk TensorComparisonArgs builtin m
evalCompareRatTensor op (TensorComparisonArgs pDims rDims xs ys) = do
  fpDims <- force pDims
  frDims <- force rDims
  fxs <- force xs
  fys <- force ys
  let unevaluable = return Unevaluable
  case (fpDims, frDims) of
    -- Base case: Literals can be compared directly once there are no pointwise dimensions left.
    (IDimNil, _)
      | Just vxs <- getExpr accessRatTensorLiteral fxs,
        Just vys <- getExpr accessRatTensorLiteral fys ->
          return $ Evaluated $ exprToThunk $ IBoolLiteral $ compareTensor (comparisonOp op) vxs vys
    -- Otherwise split off the outermost reduction dimension and conjoin the
    -- results of comparing the elements. This is not done if both arguments are
    -- constant, as otherwise we would needlessly blow up the size of the expression.
    (IDimNil, IDimCons d rDims') | isNothing (constantValue fxs) || isNothing (constantValue fys) -> do
      maybeElements <- splitTensors accessRatTensorLiteral d rDims' fxs fys
      case maybeElements of
        Nothing -> unevaluable
        Just (us, vs) -> do
          results <- zipWithM (compareElements nil rDims') us vs
          Evaluated <$> foldM conjoin (exprToThunk $ IBoolLiteral True) results
    -- Otherwise split off the outermost pointwise dimension and stack the
    -- results of comparing the elements.
    (IDimCons d pDims', _) -> do
      elemDims <- evalOrRebuildAppendList (AppendListArgs (exprToThunk INatType) pDims' rDims)
      maybeElements <- splitTensors accessRatTensorLiteral d elemDims fxs fys
      case maybeElements of
        Nothing -> unevaluable
        Just (us, vs) -> do
          results <- zipWithM (compareElements pDims' rDims) us vs
          let stackArgs = StackTensorArgs (exprToThunk IBoolType) d pDims' results
          Evaluated <$> evalOrRebuild accessStackTensor evalStackTensor stackArgs
    -- Constant tensors can be compared by comparing their values.
    _
      | Just x <- constantValue fxs,
        Just y <- constantValue fys -> do
          value <- compareElements nil nil x y
          return $ Evaluated $ case fpDims of
            IDimNil -> value
            _ -> exprToThunk $ mkExpr accessConstTensor $ ConstTensorArgs (exprToThunk IBoolType) value pDims
    _ -> unevaluable
  where
    nil :: thunk builtin
    nil = exprToThunk IDimNil

    compareElements :: thunk builtin -> thunk builtin -> thunk builtin -> thunk builtin -> m (thunk builtin)
    compareElements ps rs x y =
      evalOrRebuild (applyAccessor accessCompareRatTensor op) (evalCompareRatTensor op) (TensorComparisonArgs ps rs x y)

    conjoin :: thunk builtin -> thunk builtin -> m (thunk builtin)
    conjoin x y = evalOrRebuildAnd $ TensorOp2Args nil x y

    -- The scalar value of a tensor whose elements are all equal.
    constantValue :: expr builtin -> Maybe (thunk builtin)
    constantValue = \case
      (getExpr accessConstTensor -> Just c) -> Just $ constValue c
      (getExpr accessRatTensorLiteral -> Just (ConstantTensor _ v)) -> Just $ exprToThunk $ mkExpr accessRatTensorLiteral $ ZeroDimTensor v
      _ -> Nothing
