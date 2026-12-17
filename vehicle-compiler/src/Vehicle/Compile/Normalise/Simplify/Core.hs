module Vehicle.Compile.Normalise.Simplify.Core where

import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue as Forced
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Name

-- | Simplifies an expression. The simplification rules are mutually recursive with
-- `Vehicle.Compile.Normalise.Simplify.simplifyTensor`, and so are passed it as an
-- argument in order to simplify sub-expressions.
type SimplifyFn m = Thunk Builtin -> m (ForcedValue Builtin)

logSimplify ::
  (MonadNormBuiltin m) =>
  m NamedBoundCtx ->
  (Thunk Builtin -> Thunk Builtin) ->
  Doc b ->
  Thunk Builtin ->
  m (ForcedValue Builtin) ->
  m (ForcedValue Builtin)
logSimplify getCtx createInputExpr op input outputFn = do
  logDebugM MaxDetail $ do
    ctx <- getCtx
    let expr = createInputExpr input
    let inputDoc = prettyFriendly (WithContext expr ctx)
    return $ "simplify-" <> op <> "-enter:" <+> inputDoc
  incrCallDepth

  output <- outputFn

  decrCallDepth
  logDebugM MaxDetail $ do
    ctx <- getCtx
    let outputDoc = prettyFriendly (WithContext output ctx)
    return $ "simplify-" <> op <> "-exit:" <+> outputDoc

  return output

--------------------------------------------------------------------------------
-- Liftable operations

-- | An operation that is applied pointwise to tensors, and the type of the
-- elements of its arguments.
type LiftableTensorOp args =
  ( Accessor (ForcedValue Builtin) (args (Thunk Builtin)),
    ForcedValue Builtin
  )

-- | A comparison that is applied pointwise to tensors, and the type of the
-- elements of its arguments.
type LiftableTensorComparison =
  ( RatTensorComparisonAccessor ForcedValue Thunk Builtin,
    ForcedValue Builtin
  )

liftableTensorOp1s :: [LiftableTensorOp TensorOp1Args]
liftableTensorOp1s =
  [ (accessNegRatTensor, IRatType),
    (accessNotTensor, IBoolType)
  ]

liftableTensorOp2s :: [LiftableTensorOp TensorOp2Args]
liftableTensorOp2s =
  [ (accessAddRatTensor, IRatType),
    (accessMulRatTensor, IRatType),
    (accessSubRatTensor, IRatType),
    (accessDivRatTensor, IRatType),
    (accessMinRatTensor, IRatType),
    (accessMaxRatTensor, IRatType),
    (accessImpliesTensor, IBoolType),
    (accessAndTensor, IBoolType),
    (accessOrTensor, IBoolType)
  ]

liftableTensorComparisons :: [LiftableTensorComparison]
liftableTensorComparisons =
  [ (accessCompareRatTensor, IRatType)
  ]
