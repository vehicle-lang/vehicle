{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Polarity.TypeSystem () where

import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.System
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Builtin.Polarity
import Vehicle.Data.Builtin.Polarity.Solver (polarityConstraintSystem)
import Vehicle.Data.Builtin.Polarity.Type ()
import Vehicle.Data.Builtin.Standard (Builtin (..))
import Prelude hiding (iterate, pi)

--------------------------------------------------------------------------------
-- Type system
--------------------------------------------------------------------------------

instance TypeSystem PolarityBuiltin where
  convertExpr = traverseBuiltinsM convertToPolarityTypes . weakenMetas
  convertRecord = traverse convertExpr
  restrictPropertyType _ = return
  checkParameter = checkParameterDecl
  checkDataset = checkDatasetDecl
  checkNetwork = checkNetworkDecl
  restrictRecordAnnotatedAsTensor = restrictPolarityRecordAnnotatedAsTensor
  generaliseRecordDefinitions _ = False
  subtypingSystem = Nothing
  additionalChecksAfterTyping = return
  generateAdditionalDeclarations _ _ = []
  additionalConstraintSystem = Just polarityConstraintSystem

--------------------------------------------------------------------------------
-- Conversion
--------------------------------------------------------------------------------

convertToPolarityTypes ::
  forall m.
  (MonadTypeChecker PolarityBuiltin m) =>
  BuiltinUpdate m Name MetaID Builtin PolarityBuiltin
convertToPolarityTypes p b args = case b of
  BuiltinFunction f -> do
    let args' = case f of
          StackTensor -> implicit (Builtin p (PolarityConstructor (NatLiteral (length args)))) : args
          _ -> args
    return $ normAppList (Builtin p (PolarityFunction f)) args'
  BuiltinConstructor c -> return $ normAppList (Builtin p (PolarityConstructor c)) args
  BuiltinType s -> case s of
    UnitType -> return UnquantifiedPolarity
    RatType {} -> weakenHoles <$> freshPolarityMeta p
    BoolType {} -> weakenHoles <$> freshPolarityMeta p
    IndexType -> return UnquantifiedPolarity
    EnumType {} -> return UnquantifiedPolarity
    TensorRecordType r -> return $ FreeVar p r
    NatType -> return UnquantifiedPolarity
    ListType -> return $ extractElementType b args
    VectorType -> return $ extractElementType b args
    TensorType -> return $ extractElementType b args
  DerivedFunction {} -> developerError $ "Derived builtin" <+> quotePretty b <+> "should have been unfolded"
  TypeClass {} -> monomorphisationError b args
  BuiltinCast {} -> monomorphisationError b args
  TypeClassOp {} -> monomorphisationError b args
  NatInDomainConstraint -> monomorphisationError b args

--------------------------------------------------------------------------------
-- Resources
--------------------------------------------------------------------------------

-- | The value of a parameter is fixed, and so is unquantified whatever its type.
checkParameterDecl ::
  (MonadTypeChecker PolarityBuiltin m) =>
  DefParameterInfo (ScopedExpr Builtin) ->
  m (DefParameterInfo (CheckingExpr PolarityBuiltin))
checkParameterDecl info =
  return
    info
      { defParameterType = UnquantifiedPolarity
      }

-- | The value of a dataset is fixed, and so is unquantified whatever its type.
checkDatasetDecl ::
  (MonadTypeChecker PolarityBuiltin m) =>
  DefDatasetInfo (ScopedExpr Builtin) ->
  m (DefDatasetInfo (CheckingExpr PolarityBuiltin))
checkDatasetDecl info =
  return
    info
      { defDatasetType = UnquantifiedPolarity
      }

-- | The inputs and output of a network are unquantified whatever their types.
checkNetworkDecl ::
  (MonadTypeChecker PolarityBuiltin m) =>
  DefNetworkInfo (ScopedExpr Builtin) ->
  m (DefNetworkInfo (CheckingExpr PolarityBuiltin))
checkNetworkDecl info =
  checkNetworkWithoutCodings info $ \inputs _output -> do
    return ([], UnquantifiedPolarity <$ inputs, UnquantifiedPolarity)

restrictPolarityRecordAnnotatedAsTensor ::
  forall m.
  (MonadTypeChecker PolarityBuiltin m) =>
  DeclProvenance ->
  [GenericRecordField (CheckingType PolarityBuiltin)] ->
  m ()
restrictPolarityRecordAnnotatedAsTensor (_ident, _p) _fields =
  return ()

--------------------------------------------------------------------------------
-- Utilities
--------------------------------------------------------------------------------

freshPolarityMeta :: (MonadTypeChecker PolarityBuiltin m) => Provenance -> m (CheckingExpr PolarityBuiltin)
freshPolarityMeta p = freshMetaExpr p (TypeUniverse p 0) Relevant mempty
