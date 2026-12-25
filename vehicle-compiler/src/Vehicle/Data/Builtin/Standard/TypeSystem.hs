{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Standard.TypeSystem () where

import Control.Monad (forM)
import Control.Monad.Except (MonadError (..))
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Normalise.Evaluate (getDimsExprs)
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type (solveConstraintsWithoutDefaults)
import Vehicle.Compile.Type.Auxiliary.Enums (generateAuxiliaryEnumDeclarations)
import Vehicle.Compile.Type.Auxiliary.Records (generateAuxiliaryRecordDeclarations)
import Vehicle.Compile.Type.Bidirectional (checkDeclType, checkExprType, checkNetworkTypes, inferImplicitApplication)
import Vehicle.Compile.Type.Case (checkCaseExpressions)
import Vehicle.Compile.Type.Constraint.UnificationSolver (createFreshUnificationConstraint)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class (haltIfTypingErrorsRecorded)
import Vehicle.Compile.Type.Monad.Instance (runTypeCheckerT)
import Vehicle.Compile.Type.System
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Builtin.Standard.SizeSolver
import Vehicle.Data.Builtin.Standard.Type ()
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Name (NamedBoundCtx)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..), getRecordFields, recordOfType)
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

-- | Checks the types of the inputs and outputs of a network, along with their
-- codings, and that the network operates on types that are valid for a network.
checkNetworkDecl ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  DefNetworkInfo (ScopedExpr Builtin) ->
  m (DefNetworkInfo (CheckingExpr Builtin))
checkNetworkDecl info = do
  let inputs = defNetworkInputs info
  let outputs = defNetworkOutputs info
  (parameters, inputType, outputType) <-
    checkNetworkTypes ident [] (weakenMetas (portsType inputs)) (weakenMetas (portsType outputs))
  logCompilerSection2 MaxDetail ("checking the inputs and outputs of" <+> pretty Network <+> quotePretty ident) $ do
    inputPorts <- checkPorts Input inputType (declaredPorts inputs)
    outputPorts <- checkPorts Output outputType (declaredPorts outputs)
    return
      info
        { defNetworkTypeParameters = parameters,
          defNetworkInputs = NetworkPorts inputType inputPorts,
          defNetworkOutputs = NetworkPorts outputType outputPorts
        }
  where
    ident = defNetworkIdentifier info

    checkPorts ::
      InputOrOutput ->
      CheckingType Builtin ->
      NonEmpty (NetworkPort (ScopedExpr Builtin)) ->
      m (NonEmpty (NetworkPort (CheckingExpr Builtin)))
    checkPorts io typ = \case
      port :| [] -> (:| []) <$> checkPort io Nothing typ port
      ports -> do
        fields <- case recordOfType typ of
          Just (recordIdent, _) -> getRecordFields (Proxy @Builtin) recordIdent
          Nothing -> developerError $ "The type of the several" <+> pretty io <> "s of" <+> quotePretty ident <+> "is unexpectedly not a record"
        let fieldTypes = [(nameOf field, weakenMetas fieldType) | (field, fieldType) <- fields]
        forM ports $ \port -> case lookup (portName port) fieldTypes of
          Just fieldType -> checkPort io (Just (portName port)) fieldType port
          Nothing -> developerError $ "No field for the" <+> pretty io <+> quotePretty (portName port) <+> "of" <+> quotePretty ident

    -- The name of the port is only provided if there are several of them.
    checkPort ::
      InputOrOutput ->
      Maybe Name ->
      CheckingType Builtin ->
      NetworkPort (ScopedExpr Builtin) ->
      m (NetworkPort (CheckingExpr Builtin))
    checkPort io maybeName typ NetworkPort {..} = case portCoding of
      Nothing -> do
        let declSort = RestrictedNetwork (RestrictedNetworkPort io maybeName)
        _ <- restrictStandardDeclType validNetworkFieldTypeIdent declSort (ident, defNetworkProvenance info) typ
        return NetworkPort {portName = portName, portCoding = Nothing}
      Just coding -> do
        checkedCoding <- checkNetworkPortCoding ident io portName typ coding
        return NetworkPort {portName = portName, portCoding = Just checkedCoding}

-- | Checks the coding of an input or output of a network, given its name and
-- type (see `NetworkCoding`).
--
-- The coding is applied to as many of the trailing dimensions of the port as it
-- has itself, and is mapped over the remaining leading dimensions.
checkNetworkPortCoding ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  Identifier ->
  InputOrOutput ->
  Name ->
  CheckingType Builtin ->
  NetworkCoding (ScopedExpr Builtin) ->
  m (NetworkCoding (CheckingExpr Builtin))
checkNetworkPortCoding ident io name typ coding = do
  let p = provenanceOf (codingFunction coding)

  -- Find the type of the elements and the dimensions of the port. Its type must
  -- be solved first, as otherwise it might not evaluate to a tensor yet.
  solveConstraintsWithoutDefaults (Proxy @Builtin)
  haltIfTypingErrorsRecorded @Builtin
  (forcedType, _) <- forceThunkWithMetas mempty (Unforced emptyBoundEnv typ)
  (tElem, portDims) <- case forcedType of
    ITensorType tElem dims -> return (unnormalise 0 tElem, dims)
    _ -> codingError (provenanceOf typ) CodedPortNotTensor

  -- Split the dimensions of the port into the leading ones that the coding is
  -- mapped over, and the trailing ones that it is applied to.
  maybeRank <- inferCodingRank io (codingFunction coding)
  (mappedDims, codedDims) <- case maybeRank of
    Nothing -> codingError p CodingOfUnknownDimensions
    -- The coding is applied to each element, and so there is no need to know how
    -- many dimensions the port has.
    Just 0 -> return (unnormalise 0 portDims, INil INatType)
    Just rank -> do
      (dimsResult, _) <- forceWithMetas mempty (getDimsExprs portDims)
      case dimsResult of
        Left _ -> codingError p PortOfUnknownDimensions
        Right dims
          | rank > length dims -> codingError p $ CodingOfTooManyDimensions rank (length dims)
          | otherwise -> do
              let (mapped, coded) = splitAt (length dims - rank) (fmap (unnormalise 0) dims)
              return (mkListExpr INatType mapped, mkListExpr INatType coded)

  -- Check the coding against the type that this split requires. The dimensions of
  -- the tensor of reals for each value are unknown, and are solved by the check.
  codeDims <- freshMetaExpr p (IListType INatType) Relevant mempty
  let valueType = ITensorType tElem codedDims
  let codeType = ITensorType IRatType codeDims
  let functionType domain codomain = Pi p (mkExplicitBinder domain Nothing) (liftDBIndices 1 codomain)
  let expectedType = case io of
        Input -> functionType valueType codeType
        Output -> functionType codeType valueType
  function <- checkExprType mempty Relevant expectedType (weakenMetas (codingFunction coding))

  -- The network operates on one such tensor of reals for each index into the
  -- dimensions that the coding is mapped over.
  return
    NetworkCoding
      { codingFunction = function,
        codedType = ITensorType IRatType (mkExpr accessAppendList (AppendListArgs INatType mappedDims codeDims))
      }
  where
    codingError :: Provenance -> NetworkCodingError -> m a
    codingError p = throwError . InvalidNetworkCoding p (CodedPort ident io name typ)

-- | Finds the number of dimensions of the values that a coding converts, i.e.
-- those that an encoding takes and that a decoding returns. Returns `Nothing` if
-- it accepts tensors with any number of dimensions, as then the result of the
-- coding may depend on which dimensions it is applied to.
--
-- Codings apply to single elements if there is nothing to suggest otherwise,
-- i.e. if they are generic in the type of the value (e.g. `oneHot`), or are
-- lambdas without a type annotation whose bodies do not determine it.
--
-- The coding is only inferred hypothetically, and any errors in it are ignored,
-- as it is subsequently checked against the type that is found using the result.
inferCodingRank ::
  forall m.
  (MonadTypeChecker Builtin m) =>
  InputOrOutput ->
  ScopedExpr Builtin ->
  m (Maybe Int)
inferCodingRank io function = do
  callDepth <- getCallDepth
  state <- getTypeCheckerState
  (result, _) <- runTypeCheckerT state $ do
    (_, functionType) <- inferImplicitApplication (weakenMetas function)
    solveConstraintsWithoutDefaults (Proxy @Builtin)
    (forcedType, _) <- forceThunkWithMetas mempty (Unforced emptyBoundEnv functionType)
    case forcedType of
      VPi binder closure -> case io of
        Input -> valueRank mempty (typeOf binder)
        Output -> valueRank [nameOf binder] (extendClosureWithBound closure binder 0)
      _ -> return elementRank
  case result of
    Right rank -> return rank
    Left _ -> do
      -- The logging call depth is not restored when an error is thrown.
      setCallDepth callDepth
      return elementRank
  where
    elementRank :: Maybe Int
    elementRank = Just 0

    valueRank :: (MonadTypeChecker Builtin n) => NamedBoundCtx -> ThunkWithMetas Builtin -> n (Maybe Int)
    valueRank ctx valueType = do
      (forcedType, _) <- forceThunkWithMetas ctx valueType
      case forcedType of
        ITensorType _ dims -> do
          (dimsResult, _) <- forceWithMetas ctx (getDimsExprs dims)
          return $ case dimsResult of
            Right ds -> Just (length ds)
            Left _
              | isUnannotatedLambda -> elementRank
              | otherwise -> Nothing
        _ -> return elementRank

    isUnannotatedLambda :: Bool
    isUnannotatedLambda = case function of
      Lam _ binder _ | Hole {} <- typeOf binder -> True
      _ -> False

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
