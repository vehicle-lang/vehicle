module Vehicle.Backend.ITP.Core where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Stack (HasCallStack)
import Vehicle.Compile.Print (prettyVerbose)
import Vehicle.Data.AST.Expr.Scoped
import Vehicle.Data.Builtin.Core (BuiltinFunction (..), BuiltinType (..), DerivedFunction (..), Enumeration)
import Vehicle.Data.Builtin.Decidability (DecidabilityBuiltin (..), DecidabilityBuiltinFunction (..))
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
  ( HasListExpr (GenericExpr hole meta) (GenericExpr hole meta) builtin,
    BuiltinHasNatType builtin,
    PrintableBuiltin builtin,
    Pretty hole,
    Pretty meta,
    HasCallStack
  ) =>
  [GenericArg (GenericExpr hole meta builtin)] ->
  ComparisonType (GenericExpr hole meta builtin)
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

-- | The argument giving the size `n` if the arguments of the tensor type are
-- those of an index, i.e. `Tensor (Index n) []`, which the backends represent
-- by their native index type.
scalarIndexTensorTypeSize :: [GenericArg (Expr DecidabilityBuiltin)] -> Maybe (Arg DecidabilityBuiltin)
scalarIndexTensorTypeSize args = case argExpr <$> args of
  [App (Builtin _ (StandardBuiltinType IndexType)) [size], IDimNil] -> Just size
  _ -> Nothing

-- | The enum if the arguments of the tensor type are those of the enum itself,
-- i.e. `Tensor <EnumType e> []`, which the backends represent by the enum.
scalarEnumTensorType :: [GenericArg (Expr DecidabilityBuiltin)] -> Maybe Enumeration
scalarEnumTensorType args = case argExpr <$> args of
  [Builtin _ (StandardBuiltinType (EnumType e)), IDimNil] -> Just e
  _ -> Nothing

-- | The record if the arguments of the tensor type are those of a `@tensor`
-- record itself, i.e. `Tensor <TensorRecordType r> []`, which the backends
-- represent by the record.
scalarTensorRecordType :: [GenericArg (Expr DecidabilityBuiltin)] -> Maybe Identifier
scalarTensorRecordType args = case argExpr <$> args of
  [Builtin _ (StandardBuiltinType (TensorRecordType r)), IDimNil] -> Just r
  _ -> Nothing

-- | The argument giving the size `n` if the type is `Index n`.
scalarIndexTypeSize :: Expr DecidabilityBuiltin -> Maybe (Arg DecidabilityBuiltin)
scalarIndexTypeSize = \case
  App (Builtin _ (StandardBuiltinType TensorType)) args -> scalarIndexTensorTypeSize (NonEmpty.toList args)
  _ -> Nothing

-- | The arguments of a quantifier over a finite type: the type that it
-- quantifies over and the predicate.
data FiniteQuantifierArgs = FiniteQuantifierArgs
  { finiteQuantifierDomain :: Type DecidabilityBuiltin,
    finiteQuantifierPredicate :: Arg DecidabilityBuiltin
  }

getFiniteQuantifierArgs :: (HasCallStack) => [Arg DecidabilityBuiltin] -> FiniteQuantifierArgs
getFiniteQuantifierArgs = \case
  [domain, predicate] -> FiniteQuantifierArgs (argExpr domain) predicate
  args -> developerError $ "Malformed quantifier over a finite type with arguments" <+> prettyVerbose args

-- | The size `n` of the domain of a quantifier over a finite type if the domain
-- is `Index n`. Such quantifiers are compiled using the library functions for
-- quantifying over indices, as the backends' native representation of indices
-- may be unbounded.
indexQuantifierSize :: FiniteQuantifierArgs -> Maybe (Expr DecidabilityBuiltin)
indexQuantifierSize args = argExpr <$> scalarIndexTypeSize (finiteQuantifierDomain args)

-- | The binder and body of the predicate of a quantifier over a finite type,
-- for compiling it to a native quantifier. If the predicate is not a lambda
-- then the binder is given the type of the domain.
finiteQuantifierBinderAndBody :: FiniteQuantifierArgs -> (Binder DecidabilityBuiltin, Expr DecidabilityBuiltin)
finiteQuantifierBinderAndBody (FiniteQuantifierArgs domain predicate) = case argExpr predicate of
  Lam _ binder body -> (binder, body)
  fn -> do
    let p = provenanceOf fn
    let binder = mkExplicitBinder domain Nothing
    (binder, App (liftDBIndices 1 fn) [explicit (BoundVar p 0)])

-- | This is a hack to avoid the arguments that the `decideIfPointwiseOrReductionComparison`
-- being prematurely removed. Will hopefully be removed once we have a unified
-- preprocessed datatype for all ITP targets.
builtinAppArgs :: DecidabilityBuiltin -> NonEmpty (Arg DecidabilityBuiltin) -> [Arg DecidabilityBuiltin]
builtinAppArgs b args = case b of
  StandardBuiltinFunction (CompareRatTensor _) -> NonEmpty.toList args
  -- The domain of a quantifier over a finite type is needed to compile it.
  StandardBuiltinDerivedFunction (QuantifyFinite _) -> NonEmpty.toList args
  DecidabilityBuiltinFunction (PropQuantifyFinite _) -> NonEmpty.toList args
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
