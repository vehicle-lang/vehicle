module Vehicle.Compile.Normalise.Simplify.Core where

import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Code.ForcedValue as Forced
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Name

type SimplifiableBuiltin builtin =
  ( NormalisableBuiltin builtin,
    BuiltinHasNatType builtin,
    BuiltinHasIndexLiterals builtin,
    BuiltinHasRatLiterals builtin,
    BuiltinHasForeach builtin,
    BuiltinHasTensors builtin,
    BuiltinHasListLiterals builtin,
    BuiltinHasNatLiterals builtin,
    BuiltinHasBoolLiterals builtin,
    HasTensorLiterals ForcedValue builtin,
    HasLiftableTensorOperations ForcedValue Thunk builtin,
    BuiltinHasRatType builtin,
    BuiltinHasBoolType builtin
  )

type MonadSimplify builtin m =
  ( MonadNorm builtin m,
    MonadNameContext m,
    SimplifiableBuiltin builtin
  )

-- | Simplifies an expression. The simplification rules are mutually recursive with
-- `Vehicle.Compile.Normalise.Simplify.simplifyTensor`, and so are passed it as an
-- argument in order to simplify sub-expressions.
type SimplifyFn builtin m = Thunk builtin -> m (ForcedValue builtin)

logSimplify ::
  (MonadNormBuiltin m, HasRatType ForcedValue Thunk builtin, BuiltinHasForeach builtin, PrintableBuiltin builtin) =>
  m NamedBoundCtx ->
  (Thunk builtin -> Thunk builtin) ->
  Doc b ->
  Thunk builtin ->
  m (ForcedValue builtin) ->
  m (ForcedValue builtin)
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
