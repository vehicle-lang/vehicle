{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Standard.TypeSystem () where

import Data.Foldable (traverse_)
import Data.Foldable qualified as Foldable
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Auxiliary.Enums (generateAuxiliaryEnumDeclarations)
import Vehicle.Compile.Type.Auxiliary.Records (generateAuxiliaryRecordDeclarations)
import Vehicle.Compile.Type.Bidirectional (checkDeclType, checkNetworkTypes)
import Vehicle.Compile.Type.Case (checkCaseExpressions)
import Vehicle.Compile.Type.Constraint.UnificationSolver (createFreshUnificationConstraint)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.System
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Builtin.Standard.SizeSolver
import Vehicle.Data.Builtin.Standard.Type ()
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..), getRecordFields)
import Vehicle.Libraries.Stdlib
import Prelude hiding (pi)

--------------------------------------------------------------------------------
-- Type system
--------------------------------------------------------------------------------

instance TypeSystem Builtin where
  convertExpr = return . weakenMetas
  convertRecord = return . fmap weakenMetas
  restrictPropertyType = restrictStandardDeclType validPropertyTypeIdent RestrictedProperty
  checkParameter = checkParameterDecl
  checkDataset = checkDatasetDecl
  checkNetwork = checkNetworkDecl
  restrictRecordAnnotatedAsTensor = restrictStandardRecordAnnotatedAsTensorType
  generaliseRecordDefinitions _ = False
  subtypingSystem = Nothing
  additionalConstraintSystem = Just sizeConstraintSystem
  additionalChecksAfterTyping = checkCaseExpressions
  generateAdditionalDeclarations _ = generateRecordAndEnumDeclarations

--------------------------------------------------------------------------------
-- Resources
--------------------------------------------------------------------------------

-- | Checks the type of a parameter, and that it is valid for a parameter.
checkParameterDecl ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  DefParameterInfo (ScopedExpr Builtin) ->
  m (DefParameterInfo (CheckingExpr Builtin))
checkParameterDecl info = do
  let sort = defParameterSort info
  let declProv = (defParameterIdentifier info, defParameterProvenance info)
  let validType = case sort of
        Inferable -> validInferableParameterTypeIdent
        NonInferable -> validNonInferableParameterTypeIdent
  checkedType <- checkStandardResourceType validType (RestrictedParameter sort) declProv (defParameterType info)
  return info {defParameterType = checkedType}

-- | Checks the type of a dataset, and that it is valid for a dataset.
checkDatasetDecl ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  DefDatasetInfo (ScopedExpr Builtin) ->
  m (DefDatasetInfo (CheckingExpr Builtin))
checkDatasetDecl info = do
  let declProv = (defDatasetIdentifier info, defDatasetProvenance info)
  checkedType <- checkStandardResourceType validDatasetTypeIdent RestrictedDataset declProv (defDatasetType info)
  return info {defDatasetType = checkedType}

-- | Checks the type of a parameter or dataset, and that it satisfies the
-- provided type class.
checkStandardResourceType ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  Identifier ->
  RestrictedDecl ->
  DeclProvenance ->
  ScopedExpr Builtin ->
  m (CheckingType Builtin)
checkStandardResourceType validType declSort declProv@(ident, _) uncheckedType = do
  checkedType <- checkDeclType ident (weakenMetas uncheckedType)
  let resourceDoc = pretty declSort <+> quotePretty ident
  logCompilerSection2 MaxDetail ("checking suitability of the type of" <+> resourceDoc) $
    restrictStandardDeclType validType declSort declProv checkedType

-- | Checks the types of the inputs and output of a network, and that each of
-- those that the user declared is valid for a network.
checkNetworkDecl ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  DefNetworkInfo (ScopedExpr Builtin) ->
  m (DefNetworkInfo (CheckingExpr Builtin))
checkNetworkDecl info = do
  let ident = defNetworkIdentifier info
  let declProv = (ident, defNetworkProvenance info)
  checkedInfo <- checkNetworkWithoutCodings info $ \inputs output ->
    checkNetworkTypes ident [] (fmap weakenMetas inputs) (weakenMetas output)
  logCompilerSection2 MaxDetail ("checking suitability of the types of the inputs and outputs of" <+> pretty Network <+> quotePretty ident) $ do
    ports <- declaredPortTypes checkedInfo
    traverse_ (\(port, typ) -> restrictStandardDeclType validNetworkFieldTypeIdent (RestrictedNetwork port) declProv typ) ports
  return checkedInfo

-- | The types of the inputs and outputs of the network as the user declared
-- them, i.e. if there are several then the types of the fields of the record
-- generated for them, rather than the type of the record itself.
declaredPortTypes ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  DefNetworkInfo (CheckingExpr Builtin) ->
  m [(RestrictedNetworkPort, CheckingType Builtin)]
declaredPortTypes info = do
  inputs <- traverse (declaredTypes Input) (Foldable.toList (defNetworkInputs info))
  outputs <- declaredTypes Output (defNetworkOutput info)
  return $ concat inputs <> outputs
  where
    declaredTypes :: InputOrOutput -> NetworkPort (CheckingExpr Builtin) -> m [(RestrictedNetworkPort, CheckingType Builtin)]
    declaredTypes io port = case portType port of
      FreeVar _ ident | ident == networkPortIdentifier (defNetworkIdentifier info) io -> do
        fields <- getRecordFields (Proxy @Builtin) ident
        return [(RestrictedNetworkPort io (Just (nameOf field)), weakenMetas typ) | (field, typ) <- fields]
      typ -> return [(RestrictedNetworkPort io Nothing, typ)]

-- | Requires the type of a declaration to satisfy the provided type class, which
-- determines the types that are valid for that sort of declaration.
restrictStandardDeclType ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  Identifier ->
  RestrictedDecl ->
  DeclProvenance ->
  CheckingType Builtin ->
  m (CheckingType Builtin)
restrictStandardDeclType validType declSort (ident, p) typ = do
  env <- getFreeCtx (Proxy @Builtin)
  let expr = App (FreeVar p validType) [explicit typ]
  let origin = freshInstanceOrigin $ InstanceTypeRestrictionOrigin $ TypeRestrictionOrigin env (ident, provenanceOf typ) (Left declSort) typ
  _ <- createFreshInstanceConstraint False mempty p origin Irrelevant expr
  return typ

restrictStandardRecordAnnotatedAsTensorType ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  DeclProvenance ->
  [CheckingRecordField Builtin] ->
  m ()
restrictStandardRecordAnnotatedAsTensorType (ident, p) fields = case fields of
  [] -> return ()
  (firstFieldName, firstFieldType) : restFields -> do
    env <- getFreeCtx (Proxy @Builtin)
    let expr = App (FreeVar p validTensorLikeTypeIdent) [explicit firstFieldType]
    let restrictionDetails = Right (FieldTypeIsAllowed firstFieldName)
    let origin = freshInstanceOrigin $ InstanceTypeRestrictionOrigin $ TypeRestrictionOrigin env (ident, p) restrictionDetails firstFieldType
    _ <- createFreshInstanceConstraint False mempty p origin Irrelevant expr

    traverse_ (checkRecordFieldTypesMatch (ident, p) (firstFieldName, firstFieldType)) restFields
    return ()

checkRecordFieldTypesMatch ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  DeclProvenance ->
  CheckingRecordField Builtin ->
  CheckingRecordField Builtin ->
  m ()
checkRecordFieldTypesMatch (ident, p) (firstFieldName, firstFieldType) (currFieldName, currFieldType) = do
  env <- getFreeCtx (Proxy @Builtin)
  let restrictionDetails = Right (FieldTypesMatch firstFieldName currFieldName)
  let origin = freshInstanceOrigin $ InstanceTypeRestrictionOrigin $ TypeRestrictionOrigin env (ident, p) restrictionDetails firstFieldType
  _ <- createFreshUnificationConstraint p mempty (CheckingInstanceType origin) firstFieldType currFieldType
  return ()

--------------------------------------------------------------------------------
-- Declaration generation
--------------------------------------------------------------------------------

-- | The auxiliary declarations of a record or enum. They are generated from the
-- declaration as it was before it was type-checked, as the output of the
-- type-checker can't necessarily be type-checked again (e.g. the instance
-- argument of the `Tensor` type is the type itself).
generateRecordAndEnumDeclarations :: ScopedDecl Builtin -> [ScopedDecl Builtin]
generateRecordAndEnumDeclarations = \case
  DefRecord info -> generateAuxiliaryRecordDeclarations info
  DefEnum info -> generateAuxiliaryEnumDeclarations info
  DefPostulate {} -> []
  DefNetwork {} -> []
  DefDataset {} -> []
  DefParameter {} -> []
  DefFunction {} -> []
