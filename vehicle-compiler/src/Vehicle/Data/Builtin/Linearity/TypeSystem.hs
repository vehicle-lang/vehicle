{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Linearity.TypeSystem () where

import Data.List.NonEmpty (NonEmpty (..))
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.System
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Builtin.Linearity
import Vehicle.Data.Builtin.Linearity.Solver
import Vehicle.Data.Builtin.Linearity.Type ()
import Vehicle.Data.Builtin.Standard (Builtin (..))
import Vehicle.Data.DSL
import Prelude hiding (iterate)

--------------------------------------------------------------------------------
-- Type system
--------------------------------------------------------------------------------

instance TypeSystem LinearityBuiltin where
  convertExpr = traverseBuiltinsM convertToLinearityTypes . weakenMetas
  convertRecord = traverse convertExpr
  restrictPropertyType _ = return
  checkParameter = checkParameterDecl
  checkDataset = checkDatasetDecl
  checkNetwork = checkNetworkDecl
  restrictRecordAnnotatedAsTensor = restrictLinearityRecordAnnotatedAsTensor
  generaliseRecordDefinitions _ = False
  additionalConstraintSystem = Just linearityConstraintSystem
  subtypingSystem = Nothing
  additionalChecksAfterTyping = return
  generateAdditionalDeclarations _ _ = []

--------------------------------------------------------------------------------
-- Conversion
--------------------------------------------------------------------------------

convertToLinearityTypes ::
  forall m.
  (MonadTypeChecker LinearityBuiltin m) =>
  BuiltinUpdate m Name MetaID Builtin LinearityBuiltin
convertToLinearityTypes p b args = case b of
  BuiltinFunction f -> do
    let args' = case f of
          StackTensor -> implicit (Builtin p (LinearityConstructor (NatLiteral (length args)))) : args
          _ -> args
    return $ normAppList (Builtin p (LinearityFunction f)) args'
  BuiltinConstructor c ->
    return $ normAppList (Builtin p (LinearityConstructor c)) args
  BuiltinType s -> case s of
    UnitType -> return ConstantLinearity
    BoolType {} -> weakenHoles <$> freshLinearityMeta p
    RatType {} -> weakenHoles <$> freshLinearityMeta p
    IndexType -> weakenHoles <$> freshLinearityMeta p
    EnumType {} -> weakenHoles <$> freshLinearityMeta p
    TensorRecordType r -> return $ FreeVar p r
    NatType -> weakenHoles <$> freshLinearityMeta p
    ListType -> return $ extractElementType b args
    VectorType -> return $ extractElementType b args
    TensorType -> return $ extractElementType b args
  DerivedFunction {} -> developerError $ "Derived builtin" <+> quotePretty b <+> "should have been unfolded"
  TypeClass {} -> monomorphisationError b args
  TypeClassOp {} -> monomorphisationError b args
  NatInDomainConstraint -> monomorphisationError b args
  BuiltinCast {} -> monomorphisationError b args

--------------------------------------------------------------------------------
-- Resources
--------------------------------------------------------------------------------

-- | The value of a parameter is a constant, whatever its type.
checkParameterDecl ::
  (MonadTypeChecker LinearityBuiltin m) =>
  DefParameterInfo (ScopedExpr Builtin) ->
  m (DefParameterInfo (CheckingExpr LinearityBuiltin))
checkParameterDecl info =
  return
    info
      { defParameterType = ConstantLinearity
      }

-- | The value of a dataset is a constant, whatever its type.
checkDatasetDecl ::
  (MonadTypeChecker LinearityBuiltin m) =>
  DefDatasetInfo (ScopedExpr Builtin) ->
  m (DefDatasetInfo (CheckingExpr LinearityBuiltin))
checkDatasetDecl info =
  return
    info
      { defDatasetType = ConstantLinearity
      }

-- | The linearity of a network does not depend on its types.
checkNetworkDecl ::
  (MonadTypeChecker LinearityBuiltin m) =>
  DefNetworkInfo (ScopedExpr Builtin) ->
  m (DefNetworkInfo (CheckingExpr LinearityBuiltin))
checkNetworkDecl info =
  checkNetworkWithoutCodings info $ \_inputs _output ->
    return $ linearityNetworkTypes info

-- | The linearity types of a network.
-- The network is polymorphic in the linearity of its
-- input, and the linearity of its output is the max of 1) Linear (as outputs
-- are also variables) and 2) the linearity of its input.
linearityNetworkTypes ::
  DefNetworkInfo expr ->
  NetworkTypes (CheckingType LinearityBuiltin)
linearityNetworkTypes info =
  ( [ linearityBinder "l1" 0,
      linearityBinder "l2" 1,
      mkInstanceBinder (beneath 2 (maxLinearity (toDSL networkOutputLin) inputLin outputLin)) Nothing Irrelevant
    ],
    beneath 3 inputLin :| [],
    beneath 3 outputLin
  )
  where
    p = defNetworkProvenance info
    networkOutputLin = LinearityExpr p (Linear $ NetworkOutputProvenance p (nameOf (defNetworkIdentifier info)))

    linearityBinder name depth =
      Binder (BinderDisplayForm (OnlyName name mempty) True) (Implicit False) Relevant (beneath depth tLin)

    -- The linearities of the input and output are the first two type parameters.
    inputLin = boundVar 0
    outputLin = boundVar 1

    -- An expression beneath the provided number of the type parameters.
    beneath = fromDSLAt p

restrictLinearityRecordAnnotatedAsTensor ::
  forall m.
  (MonadTypeChecker LinearityBuiltin m) =>
  DeclProvenance ->
  [GenericRecordField (CheckingType LinearityBuiltin)] ->
  m ()
restrictLinearityRecordAnnotatedAsTensor (_ident, _p) _fields =
  return ()

--------------------------------------------------------------------------------
-- Utilities
--------------------------------------------------------------------------------

freshLinearityMeta ::
  (MonadTypeChecker LinearityBuiltin m) =>
  Provenance ->
  m (CheckingExpr LinearityBuiltin)
freshLinearityMeta p =
  freshMetaExpr p (TypeUniverse p 0) Relevant mempty
