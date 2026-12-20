-- | Simplification of expressions, i.e. rewriting them to equal expressions that
-- are cheaper to compile. Unlike evaluation (see `Vehicle.Compile.Normalise.Evaluate`)
-- the rules apply even when the arguments are not canonical, e.g. are variables.
-- Unlike unblocking (see `Vehicle.Compile.Normalise.Unblock`) they need neither case
-- splits nor any information about what is blocking the expression.
module Vehicle.Compile.Normalise.Simplify
  ( simplifyTensor,
    simplifyDims,
  )
where

import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Simplify.At
import Vehicle.Compile.Normalise.Simplify.Foreach
import Vehicle.Compile.Normalise.Simplify.If
import Vehicle.Compile.Normalise.Simplify.Not (simplifyNotTensor)
import Vehicle.Compile.Normalise.Simplify.Reduce
import Vehicle.Compile.Normalise.Simplify.Transpose
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue as Forced
import Vehicle.Data.Code.Interface

-- | Forces the expression, and then simplifies its head.
simplifyTensor ::
  forall m.
  (MonadNorm Builtin m) =>
  Thunk Builtin ->
  m (ForcedValue Builtin)
simplifyTensor value = do
  forcedValue <- forceThunk value
  case forcedValue of
    (getExpr accessConstTensor -> Just args) -> simplifyConstTensor args
    (getExpr accessStackTensor -> Just args) -> simplifyStackTensor args
    (getExpr accessTransposeTensor -> Just args) -> simplifyTransposeTensor simplifyTensor args
    (getExpr accessAtTensor -> Just args) -> simplifyAtTensor simplifyTensor args
    (getExpr accessForeachTensor -> Just args) -> simplifyForeachTensor simplifyTensor args
    (getExpr accessMapTensor -> Just args) -> simplifyMapTensor args
    (getExpr accessQuantifyFiniteTensor -> Just (q, args)) -> simplifyQuantifyFiniteTensor q args
    (getExpr accessReduceAnd -> Just args) -> simplifyReduceAndTensor simplifyTensor args
    (getExpr accessReduceOr -> Just args) -> simplifyReduceOrTensor simplifyTensor args
    (getExpr accessReduceMinRat -> Just args) -> simplifyReduceMinTensor simplifyTensor args
    (getExpr accessReduceMaxRat -> Just args) -> simplifyReduceMaxTensor simplifyTensor args
    (getExpr accessReduceAddRat -> Just args) -> simplifyReduceAddTensor simplifyTensor args
    (getExpr accessReduceMulRat -> Just args) -> simplifyReduceMulTensor simplifyTensor args
    (getExpr accessNotTensor -> Just args) -> simplifyNotTensor simplifyTensor args
    (getExpr accessIf -> Just args) -> simplifyIf simplifyTensor args
    _ -> return forcedValue

simplifyDims ::
  forall m.
  (MonadNorm Builtin m) =>
  Thunk Builtin ->
  m (ForcedValue Builtin)
simplifyDims value = do
  forcedValue <- forceThunk value
  case forcedValue of
    (getExpr accessAppendList -> Just args) -> simplifyAppendList args
    _ -> return forcedValue

-----------------------------------------------------------------------------
-- AppendList

simplifyAppendList ::
  (MonadNorm Builtin m) =>
  AppendListArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyAppendList args = logCompilerSection2 MaxDetail "simplify-appendList" $ do
  args' <- traverseAppendListArgs (fmap Forced . simplifyDims) args
  force =<< evalOrRebuildAppendList args'

-----------------------------------------------------------------------------
-- Const

simplifyConstTensor ::
  (MonadNorm Builtin m) =>
  ConstTensorArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyConstTensor args = logCompilerSection2 MaxDetail "simplify-const" $ do
  args' <- traverseConstTensorValue (fmap Forced . simplifyTensor) args
  force =<< evalOrRebuildConst args'

-----------------------------------------------------------------------------
-- Map

simplifyMapTensor ::
  (MonadNorm Builtin m) =>
  MapTensorArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyMapTensor args = logCompilerSection2 MaxDetail "simplify-mapTensor" $ do
  result <- evalMapTensor args
  case result of
    Evaluated value -> simplifyTensor value
    Unevaluable -> return $ mkExpr accessMapTensor args

-----------------------------------------------------------------------------
-- Quantifiers over tensors of finite types

-- | Expands the quantifier if enough of the shape of the tensors is known.
simplifyQuantifyFiniteTensor ::
  (MonadNorm Builtin m) =>
  Quantifier ->
  QuantifyFiniteTensorArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyQuantifyFiniteTensor q args = logCompilerSection2 MaxDetail "simplify-quantifyFiniteTensor" $ do
  result <- evalQuantifyFiniteTensor q args
  case result of
    Evaluated value -> simplifyTensor value
    Unevaluable -> return $ mkExpr accessQuantifyFiniteTensor (q, args)

-----------------------------------------------------------------------------
-- Stack

simplifyStackTensor ::
  (MonadNorm Builtin m) =>
  StackTensorArgs (Thunk Builtin) ->
  m (ForcedValue Builtin)
simplifyStackTensor args = logCompilerSection2 MaxDetail "simplify-stack" $ do
  args' <- traverseStackTensorElements (fmap Forced . simplifyTensor) args
  force =<< evalOrRebuild accessStackTensor evalStackTensor args'
