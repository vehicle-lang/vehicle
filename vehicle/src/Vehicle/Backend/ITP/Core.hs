module Vehicle.Backend.ITP.Core where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Stack (HasCallStack)
import Vehicle.Compile.Print (prettyVerbose)
import Vehicle.Data.AST.Expr.Scoped
import Vehicle.Data.Builtin.Core (BuiltinFunction (..))
import Vehicle.Data.Builtin.Decidability (DecidabilityBuiltin (..))
import Vehicle.Data.Builtin.Interface (BuiltinHasNatType)
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Code.Interface
import Vehicle.Prelude

-------------------------------------------------------------------------------
-- Utilities

data ComparisonType expr
  = Pointwise [GenericArg expr]
  | Reduced [GenericArg expr]

decideIfPointwiseOrReductionComparison ::
  ( HasListExpr Expr Expr builtin,
    BuiltinHasNatType builtin,
    PrintableBuiltin builtin,
    HasCallStack
  ) =>
  [GenericArg (Expr builtin)] ->
  ComparisonType (Expr builtin)
decideIfPointwiseOrReductionComparison = \case
  _ds : (argExpr -> IDimNil) : as -> Pointwise as
  (argExpr -> IDimNil) : _ds : as -> Reduced as
  args -> developerError $ "Unexpected comparison arguments:" <+> prettyVerbose args

-- | Whether the arguments of the tensor type are those of a scalar of
-- Booleans, i.e. `Tensor Bool []`, which the backends represent by their
-- native Boolean type.
isScalarBoolTensorType :: [GenericArg (Expr DecidabilityBuiltin)] -> Bool
isScalarBoolTensorType args = case argExpr <$> args of
  [IBoolType, IDimNil] -> True
  _ -> False

-- | This is a hack to avoid the arguments that the `decideIfPointwiseOrReductionComparison`
-- being prematurely removed. Will hopefully be removed once we have a unified
-- preprocessed datatype for all ITP targets.
builtinAppArgs :: DecidabilityBuiltin -> NonEmpty (Arg DecidabilityBuiltin) -> [Arg DecidabilityBuiltin]
builtinAppArgs b args = case b of
  StandardBuiltinFunction (CompareRatTensor _) -> NonEmpty.toList args
  _ -> NonEmpty.filter (not . wasInsertedByCompiler) args

-------------------------------------------------------------------------------
-- Error messages

-- | Description of a builtin whose compilation to the given ITP backend
-- is not yet implemented, for use with `UnimplementedFeature`.
unsupportedBuiltinFeature :: (Pretty b) => b -> Doc a -> Doc a
unsupportedBuiltinFeature b backend =
  "Compiling" <+> quotePretty b <+> "to" <+> backend

-- | Description of a quantifier whose body is not an explicit lambda, for use
-- with `UnimplementedFeature`.
unsupportedQuantifierArgsFeature :: (Pretty q) => q -> Doc a -> Doc a
unsupportedQuantifierArgsFeature q backend =
  "Compiling a" <+> quotePretty q <+> "whose body is not an explicit lambda to" <+> backend
