module Vehicle.Compile.Print.Error
  ( FormattableError (..),
    prettyCompileErrors,
    logCompileErrors,
    multipleNetworkErrorMessages,
    errorInSubsystemMessage,
  )
where

import Control.Monad (forM, forM_)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.Identity (Identity (..))
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map qualified as Map
import Data.Map.Ordered qualified as OMap
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.These (These (..))
import Prettyprinter (brackets, fill, punctuate, surround)
import System.FilePath
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Network.ONNX (ONNXDimension (..), ONNXShape)
import Vehicle.Compile.Normalise.Evaluate (getDimsExprs)
import Vehicle.Compile.Normalise.Force (forceThunk)
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Normalise.TypedValue (TypeValue (..), toTypeValue)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Compile.Print.Error.Property (propertyTraversalErrorDetails)
import Vehicle.Compile.Print.Error.Typing
import Vehicle.Compile.Resource (IOModality (..), NetworkBaseType, NetworkName, TensorRepresentation (..), TensorSlicePath (..))
import Vehicle.Compile.Sugar.Core (pattern BatchDimsOption, pattern EncodeOption)
import Vehicle.Compile.Type.Core (RestrictedDecl (..))
import Vehicle.Data.Builtin.Linearity
import Vehicle.Data.Builtin.Polarity
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Code.ForcedValue (Thunk, UnforcedType)
import Vehicle.Data.Code.ForcedValue qualified as Forced
import Vehicle.Data.DifferentiableLogic (TensorDifferentiableLogicField (..))
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Bound.Level.Core (dbIndexToLevel)
import Vehicle.Data.Variable.Free.Context (FreeContextT, runFreshFreeContextT)
import Vehicle.Verify.QueryFormat.Core (QueryFormatID (..))

--------------------------------------------------------------------------------
-- User errors

logCompileErrors ::
  (MonadLogger m, FormattableError e) =>
  ExceptT (NonEmpty e) m a ->
  m (Either (NonEmpty e) a)
logCompileErrors x = do
  e' <- runExceptT x
  case e' of
    Left errs ->
      forM_ errs $ \err ->
        logDebug MinDetail (pretty (formatError err))
    Right _ -> return ()
  return e'

prettyCompileErrors :: (FormattableError e) => Bool -> NonEmpty e -> Doc a
prettyCompileErrors outputAsJSON errs = do
  let vehicleUserErrors = fmap formatError errs
  if outputAsJSON
    then prettyAsJSON $ NonEmpty.toList vehicleUserErrors
    else vsep $ fmap pretty vehicleUserErrors

--------------------------------------------------------------------------------
-- Meaningful error classes

-- | Errors that can be formatted into a user-facing error message.
class FormattableError e where
  formatError :: e -> VehicleError

instance FormattableError FrontendError where
  formatError = frontendErrorDetails

instance FormattableError BackendError where
  formatError = backendErrorDetails

instance FormattableError ResourceError where
  formatError = resourceErrorDetails

resourceErrorDetails :: ResourceError -> VehicleError
resourceErrorDetails = \case
  ResourcesNotProvided ((resourceType, (ident, p)) :| _) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "No"
            <+> entity
            <+> "was provided for the"
            <+> prettyResource resourceType ident
            <> ".",
        fix =
          Just $
            "provide it via the command line using"
              <+> squotes
                ( "--"
                    <> pretty resourceType
                      <+> pretty (nameOf ident :: Name)
                    <> ":"
                    <> var
                )
      }
    where
      (entity, var) = case resourceType of
        Parameter -> ("value", "VALUE")
        _ -> ("file", "FILEPATH")
  UnsupportedResourceFormat (ident, p) resourceType fileExtension ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The"
            <+> quotePretty fileExtension
            <+> "format of the file provided"
            <+> "for the"
            <+> prettyResource resourceType ident
            <+> "is not currently supported by Vehicle.",
        fix =
          Just $
            "use one of the supported formats"
              <+> pretty (supportedFileFormats resourceType)
              <+> ", or open an issue on Github ("
              <> githubIssues
              <> ") to discuss adding support."
      }
  ResourceIOError (ident, p) resourceType ioException ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The following exception occured when trying to read the file"
            <+> "provided for"
            <+> prettyResource resourceType ident
            <> ":"
            <> line
            <> indent 2 (pretty (show ioException)),
        fix = Nothing
      }
  UnableToParseResource (ident, p) resourceType value ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Unable to parse the"
            <+> entity
            <+> squotes (pretty value)
            <+> "provided for the"
            <+> prettyResource resourceType ident,
        fix = Nothing
      }
    where
      entity = if resourceType == Parameter then "value" else "file"
  -- Network errors
  NetworkTypeHasVariableSizeTensor (ident, _p) networkType tDim io ->
    VehicleUserError
      { provenance = Just $ provenanceOf networkType,
        problem =
          unsupportedAnnotationTypeDescription (pretty RestrictedNetwork) ident networkType
            <+> "as the size of the"
            <+> pretty io
            <+> "tensor"
            <+> squotes (pretty tDim)
            <+> "is not a constant at compile time.",
        fix =
          Just $
            "ensure that the size of the"
              <+> pretty io
              <+> "tensor is a constant at compile time."
      }
  NetworkTypeHasImplicitSizeTensor (ident, p) networkType implIdent io failure ->
    VehicleUserError
      { provenance = Just p,
        problem =
          unsupportedAnnotationTypeDescription (pretty RestrictedNetwork) ident networkType
            <+> "as the size of the"
            <+> pretty io
            <+> "tensor depends on the inferable parameter"
            <+> prettyIdentName implIdent
            <+> "whose value could not be inferred from the network, as"
            <+> inferenceFailure
            <> ".",
        fix =
          Just $
            "either provide a network or dataset whose dimensions determine the value of"
              <+> prettyIdentName implIdent
              <> ", or make"
                <+> prettyIdentName implIdent
                <+> "an explicit parameter."
      }
    where
      inferenceFailure = case failure of
        NetworkShapeNotFound ->
          "its file does not contain the shape of the tensor"
        NetworkFileMismatch mismatch -> prettyNetworkMismatch mismatch
        NetworkDimensionNotFixed tensorIO shape ->
          "the shape"
            <+> prettyONNXShape shape
            <+> "of the"
            <+> pretty tensorIO
            <+> "tensor in the file does not fix the size of that dimension"
        NetworkSizeNotADimension ->
          "the parameter is not itself the size of one of the network's dimensions"
  NetworkTypeDoesNotMatchFile (ident, p) networkType file mismatch ->
    VehicleUserError
      { provenance = Just p,
        problem =
          annotationTypeDescription (pretty RestrictedNetwork) ident networkType
            <> "does not match the file"
              <+> quotePretty file
            <> ", as"
              <+> prettyNetworkMismatch mismatch
            <> ".",
        fix = Just $ case mismatch of
          NetworkTensorCountMismatch io _ _ ->
            "provide a different file, or change the"
              <+> pretty io
              <+> "type of the network so that it has the same number of tensors as the file."
              <+> "The type of several tensors is a record with one field for each of them."
          NetworkShapeMismatch io shape shapeMismatch -> case shapeMismatch of
            UnexpectedDimensionCount batchDims typeDims -> do
              let actualBatchDims = length shape - typeDims
              let unexpectedDims = take (actualBatchDims - batchDims) (drop batchDims shape)
              if actualBatchDims < 0
                then
                  "remove the additional dimensions from the"
                    <+> pretty io
                    <+> "type of the network, or provide a different file."
                else
                  if not (null unexpectedDims) && all (== FixedDimension 1) unexpectedDims
                    then
                      "if the network has"
                        <+> prettyCount actualBatchDims "batch dimension"
                        <> ", then set"
                          <+> quotePretty BatchDimsOption
                          <+> "to"
                          <+> pretty actualBatchDims
                        <> ". Otherwise add"
                          <+> prettyCount (length unexpectedDims) "dimension"
                          <+> "of size 1 to the start of the"
                          <+> pretty io
                          <+> "type of the network, e.g. for the colour channel of a greyscale image."
                    else
                      "if the"
                        <+> pretty io
                        <+> "type of the network is correct, then set"
                        <+> quotePretty BatchDimsOption
                        <+> "to"
                        <+> pretty actualBatchDims
                        <> ". Otherwise change the type to match the file."
            UnsupportedBatchSize {} ->
              "if this is a batch dimension, then export the network again with a batch size that is either 1 or not fixed."
                <+> "Otherwise reduce"
                <+> quotePretty BatchDimsOption
                <+> "and add the dimension to the"
                <+> pretty io
                <+> "type of the network."
            UnexpectedDimensionSize {} -> changeTypeToMatch io
            IncompatibleShape -> changeTypeToMatch io
      }
    where
      changeTypeToMatch io =
        "change the" <+> pretty io <+> "type of the network to match the file, or provide a different file."
  -- Dataset errors
  DatasetVariableSizeTensor (ident, p) datasetType variableDim ->
    VehicleUserError
      { provenance = Just p,
        problem =
          unsupportedAnnotationTypeDescription (pretty RestrictedDataset) ident datasetType
            <+> "as the dimension size"
            <> line
            <> indent 2 (prettyFriendlyEmptyCtx variableDim)
            <> line
            <> "is not a constant.",
        fix = Just "make sure the dimensions of the dataset are all constants."
      }
  DatasetDimensionsMismatch (ident, p) file expectedType actualDims ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Mismatch in the dimensions of"
            <+> prettyResource Dataset ident
            <> "."
            <> line
            <> "According to the specification it should be"
              <+> maybe "?" pretty (dimensionsOf (Forced.normalised expectedType))
            <> "-dimensional"
              <+> "but was actually found to be"
              <+> pretty (length actualDims)
            <> "-dimensional"
              <+> "when reading"
              <+> quotePretty file
            <> ".",
        fix = Just $ datasetDimensionsFix "dimensions" ident file
      }
    where
      run :: NameBoundContextT (FreeContextT Builtin Identity) a -> a
      run = runIdentity . runFreshFreeContextT (Proxy @Builtin) . runFreshNameBoundContextT

      dimensionsOf :: UnforcedType Builtin -> Maybe Int
      dimensionsOf typ = do
        let forcedTyp = run $ forceThunk typ
        case toTypeValue forcedTyp of
          VTensorType _ dims -> dimLength dims
          VListType tElem -> (+ 1) <$> dimensionsOf tElem
          VVectorType tElem _dims -> (+ 1) <$> dimensionsOf tElem
          _ -> Just 0

      dimLength :: Thunk Builtin -> Maybe Int
      dimLength dims = do
        let result = run $ getDimsExprs dims
        either (const Nothing) (Just . length) result
  DatasetDimensionSizeMismatch (ident, p) file expectedSize actualSize wrongDimensionIndex ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Mismatch in the size of"
            <+> prettyOrdinal "dimension" (wrongDimensionIndex + 1) Nothing
            <+> "of"
            <+> prettyResource Dataset ident
            <> "."
            <> line
            <> "According to the specification it should be"
              <+> quotePretty expectedSize
              <+> "but was actually found to be"
              <+> quotePretty actualSize
              <+> "when reading"
              <+> quotePretty file
            <> ".",
        fix = Just $ datasetDimensionsFix "dimensions" ident file
      }
  DatasetInvalidNat (ident, p) file v ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Mismatch in the type of elements of"
            <+> prettyResource Dataset ident
            <> "."
            <> line
            <> "Expected elements of type"
              <+> quotePretty NatType
              <+> "but found value"
              <+> quotePretty v
              <+> "when reading"
              <+> quotePretty file
            <> ".",
        fix = Just $ datasetDimensionsFix "type" ident file
      }
  DatasetInvalidIndex (ident, p) file v n ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Mismatch in the type of elements of"
            <+> prettyResource Dataset ident
            <> "."
            <> line
            <> "Expected elements of type"
              <+> squotes (pretty IndexType <+> pretty n)
              <+> parens ("i.e. values between 0 and" <+> pretty (n - 1) <+> "inclusive")
              <+> "but found value"
              <+> quotePretty v
              <+> "when reading"
              <+> quotePretty file
            <> ".",
        fix = Just $ datasetDimensionsFix "type" ident file
      }
  DatasetTypeMismatch (ident, p) file _datasetType expectedType actualType ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Mismatch in the type of elements of"
            <+> prettyResource Dataset ident
            <> "."
            <> line
            <> "Expected elements of type"
              <+> squotes (prettyFriendlyEmptyCtx expectedType)
              <+> "but found elements of type"
              <+> squotes actualType
              <+> "when reading"
              <+> quotePretty file
            <> ".",
        fix = Just $ datasetDimensionsFix "type" ident file
      }
  DatasetTypeVariableSizeIndex (ident, p) datasetType size ->
    VehicleUserError
      { provenance = Just p,
        problem =
          unsupportedAnnotationTypeDescription (pretty Dataset) ident datasetType
            <+> "as the size"
            <+> squotes (prettyFriendlyEmptyCtx size)
            <+> "for the"
            <+> pretty IndexType
            <+> "type is not a constant.",
        fix = Just "make sure the dimensions of the indices are all constants."
      }
  -- Parameter errors
  ParameterValueUnparsable (ident, p) value expectedType ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The value"
            <+> squotes (pretty value)
            <+> "provided for"
            <+> prettyResource Parameter ident
            <+> "could not be parsed as"
            <+> prettyBuiltinType expectedType
            <> "."
              <+> "Expected"
              <+> expectedParameterValueFormat expectedType
            <> ".",
        fix =
          Just $
            "either change the type of"
              <+> prettyIdentName ident
              <+> "in the specification or change the value provided."
      }
  ParameterTypeVariableSizeIndex (ident, p) parameterType size ->
    VehicleUserError
      { provenance = Just p,
        problem =
          unsupportedAnnotationTypeDescription (pretty (RestrictedParameter NonInferable)) ident parameterType
            <+> "as the size"
            <+> squotes (prettyFriendlyEmptyCtx size)
            <+> "for the"
            <+> pretty IndexType
            <+> "type is not a constant.",
        fix = Just "make sure the dimensions of the indices are all constants."
      }
  ParameterValueInvalidIndex (ident, p) value n ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Mismatch in the type of"
            <+> prettyResource Parameter ident
            <> "."
            <> line
            <> "Expected something of type"
              <+> squotes (pretty IndexType <+> pretty n)
              <+> "but was provided the value"
              <+> quotePretty value
            <> ".",
        fix =
          Just $
            "either change the size of the index or ensure the value"
              <+> "provided is in the range"
              <+> squotes ("0..." <> pretty (n - 1))
              <+> "(inclusive)."
      }
  ParameterValueInvalidNat (ident, p) value ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Mismatch in the type of"
            <+> prettyResource Parameter ident
            <> "."
            <> line
            <> "Expected something of type"
              <+> quotePretty NatType
              <+> "but was provided the value"
              <+> quotePretty value
            <> ".",
        fix =
          Just $
            "either change the type of"
              <+> prettyIdentName ident
              <+> "or ensure the value provided is non-negative."
      }
  ParameterValueTooLarge (ident, p) value ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The value"
            <+> quotePretty value
            <+> "provided for"
            <+> prettyResource Parameter ident
            <+> "is too large. The largest supported value is"
            <+> pretty (maxBound :: Int)
            <> ".",
        fix = Just "provide a smaller value."
      }
  InferableParameterContradictory ident ((ident1, _p1), r1, v1) ((ident2, p2), r2, v2) ->
    VehicleUserError
      { provenance = Just p2,
        problem =
          "Found contradictory values for inferable parameter"
            <+> prettyIdentName ident
            <> "."
              <+> "Inferred the value"
              <+> squotes (pretty v1)
              <+> "from"
              <+> prettyResource r1 ident1
              <+> "but inferred the value"
              <+> squotes (pretty v2)
              <+> "from"
              <+> prettyResource r2 ident2
            <> ".",
        fix = Just "make sure the provided resources are consistent with each other."
      }
  DuplicateResourceNames ((ident1, p1), r1) ((ident2, p2), r2) ->
    VehicleUserError
      { provenance = Just p2,
        problem =
          "The"
            <+> prettyResource r2 ident2
            <+> "has the same name as the"
            <+> prettyResource r1 ident1
            <+> describeLocation ident1 p1
            <> ","
              <+> "and so their values cannot be provided separately.",
        fix =
          Just $
            if isStdlibIdent ident1
              then "rename the" <+> prettyResource r2 ident2 <+> "in the specification."
              else "rename one of them."
      }
    where
      describeLocation ident p
        | isStdlibIdent ident = "in the standard library"
        | otherwise = "declared at" <+> pretty p
  InferableParametersUninferrable ((ident, p) :| _) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Unable to infer the value of"
            <+> prettyResource Parameter ident
            <> ".",
        fix =
          Just $
            "For a parameter's value to be inferable, it must"
              <+> "be used as the dimension of a dataset or"
              <+> "of an input or output of a network."
      }

backendErrorDetails :: BackendError -> VehicleError
backendErrorDetails = \case
  ResourceError err -> resourceErrorDetails err
  MultiPropertyTraveralError prov err -> propertyTraversalErrorDetails prov err
  VariableSizeTensorQuantification (ident, _p) ctx binder dims -> do
    let (name, p) = getNamedBinderInfo binder
    VehicleUserError
      { provenance = Just p,
        problem =
          "whilst compiling property"
            <+> quotePretty ident
            <+> "found the quantified variable"
            <+> quotePretty name
            <+> "with dimensions"
            <+> prettyFriendly (WithContext dims ctx)
            <> "."
              <+> "This is not supported during verification as the dimensions are not constant.",
        fix =
          Just $
            "ensure that the dimensions of variable"
              <+> quotePretty (nameOf binder)
              <+> "are known at compile time."
      }
  UnsupportedAlternatingQuantifiers queryFormat (ident, p) cause ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The property"
            <+> prettyIdentName ident
            <+> "contains"
            <+> "alternating"
            <+> quotePretty Forall
            <+> "and"
            <+> quotePretty Exists
            <+> "quantifiers which is not supported by the"
            <+> pretty queryFormat
            <> "."
            <> line
            <> causeDoc,
        fix = Just "try simplifying the specification to avoid the alternating quantifiers."
      }
    where
      causeDoc :: Doc a
      causeDoc = case cause of
        Undiagnosed -> mempty
        DiagnosisFailed err -> line <> errorInSubsystemMessage "locate the original source of the alternating quantifiers" err
        Diagnosed (q, pq, pp) ->
          "In particular:"
            <> line
            <> indent 2 (prettyPolarityProvenance pq q pp)
  UnsupportedNonLinearConstraint queryFormat (ident, p) cause ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The property"
            <+> prettyIdentName ident
            <+> "contains"
            <+> "a non-linear constraint which is not supported by the"
            <+> pretty queryFormat
            <> "."
            <> line
            <> causeDoc,
        fix =
          Just "try rewriting the specification to avoid the non-linearity."
      }
    where
      causeDoc :: Doc a
      causeDoc = case cause of
        Undiagnosed -> mempty
        DiagnosisFailed err -> line <> errorInSubsystemMessage "locate the original source of the non-linearity" err
        Diagnosed source -> case source of
          LinearTimesLinear opProv lhs rhs ->
            "In particular the multiplication in"
              <+> pretty opProv
              <+> "involves"
              <> prettyLinearityProvenance lhs "left hand side of the multiplication"
              <> "and"
              <> prettyLinearityProvenance rhs "right hand side of the multiplication"
          DivideByLinear opProv rhs ->
            "In particular the division in"
              <+> pretty opProv
              <+> "involves"
              <> prettyLinearityProvenance rhs "denominator of the division"
          PowLinearBase opProv lhs ->
            "In particular the power in"
              <+> pretty opProv
              <+> "involves"
              <> prettyLinearityProvenance lhs "base of the power"
          PowLinearExponent opProv lhs ->
            "In particular the power in"
              <+> pretty opProv
              <+> "involves"
              <> prettyLinearityProvenance lhs "exponent of the power"
  UnsupportedInequality queryFormat (identifier, p) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "After compilation, property"
            <+> prettyIdentName identifier
            <+> "contains a `!=` which is not current supported by the"
            <+> pretty queryFormat
            <> ". ",
        fix = Just (implementationLimitation (Just 74))
      }
  UnimplementedFeature p feature ->
    VehicleUserError
      { provenance = Just p,
        problem =
          feature
            <+> "is not currently implemented",
        fix =
          Just $
            "please open an issue on the"
              <+> "Vehicle issue tracker to discuss adding support."
      }
  NoPropertiesFound ->
    VehicleUserError
      { provenance = Nothing,
        problem = "No properties found in file.",
        fix = Just $ "an expression is labelled as a property by giving it type" <+> squotes (pretty BoolType) <+> "."
      }
  OutputFolderNotAVerificationCache folder ->
    VehicleUserError
      { provenance = Nothing,
        problem =
          "The output folder"
            <+> quotePretty folder
            <+> "already exists but is not a verification cache. Vehicle"
            <+> "deletes the contents of the output folder before writing the"
            <+> "cache to it, and so will not overwrite a folder it did not create.",
        fix = Just "either choose a different output folder, or delete or empty this one."
      }
  UnsupportedLossOperation (_, p) maybeLocalProvenance op ->
    VehicleUserError
      { provenance = Just (fromMaybe p maybeLocalProvenance),
        problem =
          "Loss functions do not yet support compilation of"
            <+> squotes op
            <+> ".",
        fix = Nothing
      }
  UnsupportedIfLossOperation p ->
    VehicleUserError
      { provenance = Just p,
        problem = "Cannot compile `if` statements whose condition contains useful gradient information",
        fix = Just "rewrite the specification to avoid using an `if` or move it to a location where it can be be lifted automatically to the Boolean level and eliminated."
      }
  UnsupportedLossMultiOutputNetwork (ident, p) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Cannot compile the network"
            <+> quotePretty (nameOf ident)
            <+> "to a loss function, as it has multiple outputs (i.e. its output type"
            <+> "is a record that is not annotated with @tensor), and loss functions do"
            <+> "not yet support such networks.",
        fix = Just "if the outputs can be combined into a single tensor, change the output type to that tensor or to a record annotated with @tensor."
      }
  DuplicateQuantifierNames (identifier, p) name ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The property"
            <+> quotePretty identifier
            <+> "contains multiple quantified variables with the name"
            <+> quotePretty name
            <> ".",
        fix = Just "change the specification so that all quantified variables have unique names"
      }
  UnableToLiftQuantifiersInProperty (ident, p) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Unable to lift quantifiers in property"
            <+> quotePretty ident
            <> ".",
        fix = Nothing
      }
  UnsupportedMultipleNetworkApplications queryFormat (_, p) ctx apps ->
    VehicleUserError
      { provenance = Just p,
        problem = multipleNetworkErrorMessages (pretty queryFormat) ctx apps,
        fix = Just "this is on our road map to fix with VNNLib 2.0, but please open an issue on the Issue tracker with your use-case."
      }
  UnsupportedMultiModalNetwork queryFormat (ident, p) networkName ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Cannot compile property"
            <+> quotePretty (nameOf ident)
            <+> "to"
            <+> pretty queryFormat
            <+> "because it uses the network"
            <+> quotePretty networkName
            <+> "which has multiple inputs or outputs (i.e. its input or output type is a record"
            <+> "that is not annotated with @tensor), and"
            <+> pretty queryFormat
            <+> "does not support such networks.",
        fix = Just $ "use a verifier that accepts queries in the" <+> pretty VNNLibQueries <+> "format."
      }
  UnboundedNetworkInputVariables (ident, p) ctx networks unboundedInputs ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Cannot compile property"
            <+> quotePretty (nameOf ident)
            <+> "because some of the network inputs are unbounded."
            <> line
            <> line
            <> "Verifiers require every network input to have both a lower and an upper bound,"
              <+> "but Vehicle could not find bounds for the following:"
            <> line
            <> indent 2 (prettyUnboundedNetworkInputs ctx unboundedInputs)
            <> unboundedNetworkInputsNotes ctx networks unboundedInputs,
        fix = unboundedNetworkInputsFix ctx networks unboundedInputs
      }
  UnreducableDifferentiableLogic (ident, p) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Unable to compile differentiable logic"
            <+> quotePretty (nameOf ident)
            <> "."
            <> line
            <> "Its definition does not compute to a record literal.",
        fix =
          Just
            "declare the logic directly as a record literal."
      }
  UnorderableDifferentiableLogic (ident, p) expr reason ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Unable to compile differentiable logic"
            <+> quotePretty (nameOf ident)
            <> "."
            <> line
            <> "Internally Vehicle computes the result of:" <+> lineIndent comp
            <> line
            <> "in order to check that the logic orders true and false correctly."
            <> line
            <> "However, Vehicle was unable to establish the truth value of"
            <> lineIndent (prettyFriendlyEmptyCtx expr)
            <> line
            <> "because it could not evaluate" <+> case reason of
              Right value ->
                ":"
                  <+> lineIndent (prettyFriendlyEmptyCtx value)
              Left (BlockingDatasetOrParameter blockingIdent) -> quotePretty (nameOf blockingIdent)
              Left (BlockingNetwork blockingIdent) -> quotePretty (nameOf blockingIdent)
              Left (BlockingVar lv) -> quotePretty lv,
        fix =
          Just $
            "ensure that the expression" <+> squotes comp <+> "evaluates to either `true` or `false`."
      }
    where
      comp = pretty TruthityElement <+> "<" <+> pretty FalsityElement
  BackwardsDifferentiableLogic (ident, p) expr ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Unable to compile differentiable logic"
            <+> quotePretty (nameOf ident)
            <> "."
            <> line
            <> "The logic must produce a loss value, i.e. false values must result in a higher value than true values."
            <> line
            <> "However, the following expression:" <+> lineIndent comp
            <> line
            <> "i.e."
            <> lineIndent (prettyFriendlyEmptyCtx expr)
            <> line
            <> "evaluated to:"
            <> lineIndent "False",
        fix =
          Just
            "please reverse the direction of your logic."
      }
    where
      comp = pretty TruthityElement <+> "<" <+> pretty FalsityElement
  QuantifierWithNoGradients p binder ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The body of the quantification over variable"
            <+> quotePretty (nameOf binder)
            <+> "has no constraints that will generate useful gradients.",
        fix = Nothing
      }

datasetDimensionsFix :: Doc a -> Identifier -> FilePath -> Doc a
datasetDimensionsFix feature ident file =
  "change the"
    <+> feature
    <+> "of"
    <+> prettyIdentName ident
    <+> "in the specification"
    <+> "or check that"
    <+> quotePretty (takeFileName file)
    <+> "is in the format you were expecting."

frontendErrorDetails :: FrontendError -> VehicleError
frontendErrorDetails = \case
  ParseError _module parseError -> parseErrorDetails parseError
  ScopeError scopeError -> scopeErrorDetails scopeError
  TypeError typeError -> typingErrorDetails typeError
  --------------------
  -- Module loading --
  --------------------
  MissingModule p modulePath expectedFile ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Unable to find the module"
            <+> quotePretty modulePath
            <> ".",
        fix =
          Just $
            "check the spelling of the module name, or create the module at"
              <+> quotePretty expectedFile
              <> ". Modules are found relative to the directory containing the specification,"
                <+> "e.g. the module"
                <+> quotePretty @String "A.B"
                <+> "is the file"
                <+> quotePretty ("A" </> "B" <.> specificationFileExtension)
              <> "."
      }
  CyclicModuleImports p modules ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The module"
            <+> quotePretty (NonEmpty.head modules)
            <+> "imports itself:"
            <> lineIndent (concatWith (\a b -> a <+> "imports" <+> b) (fmap quotePretty (NonEmpty.toList modules))),
        fix = Just "remove one of the imports in the cycle, e.g. by moving the declarations they share into a separate module."
      }
  ---------------------------
  -- Declaration filtering --
  ---------------------------
  MissingRequestedDeclarations names ->
    VehicleUserError
      { provenance = Nothing,
        -- TODO can use Levenschtein distance to search contexts/builtins
        problem =
          "Requested to compile the declaration"
            <+> quotePretty (NonEmpty.head names)
            <+> "but no declarations exist with that name in the specification.",
        fix =
          Just
            "check the spelling of the names and that the correct specification is being used."
      }
  RequestedPolymorphicDeclaration p name ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "Requested to compile the declaration"
            <+> quotePretty name
            <+> "but it is polymorphic and isn't used by any of the other declarations being compiled,"
            <+> "and so the values of its implicit and instance arguments can't be determined.",
        fix =
          Just $
            "also compile a declaration that uses"
              <+> quotePretty name
              <> ", or give"
                <+> quotePretty name
                <+> "a type without implicit or instance arguments."
      }
  UnknownDifferentiableLogic name possibleNames ->
    VehicleUserError
      { provenance = Nothing,
        problem =
          "Unable to find a differentiable logic named"
            <+> quotePretty name,
        fix =
          Just $
            "use one of the following available logics:"
              <> lineIndent (starredList (fmap pretty possibleNames))
              <> line
              <> "or declare your own logic called" <+> quotePretty name
              <> "."
      }

parseErrorDetails :: ParseError -> VehicleError
parseErrorDetails = \case
  RawParseError maybeProv text ->
    VehicleUserError
      { provenance = maybeProv,
        problem = pretty text,
        fix = Nothing
      }
  UnannotatedAbstractDef p name ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "no definition provided for the declaration"
            <+> prettyIdentName name
            <> ".",
        fix =
          Just $
            "either provide a definition for"
              <+> prettyIdentName name
              <+> "or mark it as an external resource by adding an appropriate annotation, i.e."
              <+> pretty RestrictedNetwork
              <> ","
                <+> pretty RestrictedDataset
                <+> "or"
                <+> pretty (RestrictedParameter NonInferable)
              <> "."
      }
  MultiplyAnnotatedDef p name ann1 ann2 ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "declaration"
            <+> prettyIdentName name
            <+> "cannot simultaneously be annotated with both"
            <+> squotes ann1
            <+> "and"
            <+> squotes ann2
            <> ".",
        fix =
          Just "remove one of annotations."
      }
  AbstractDefWithNonAbstractAnnotation p name ann ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "missing definition for"
            <+> ann
            <+> prettyIdentName name
            <> ".",
        fix =
          Just $
            "add a definition for"
              <+> prettyIdentName name
              <> "."
      }
  EnumDefWithAnnotation p name ann ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "cannot add a"
            <+> ann
            <+> "annotation to enum definition"
            <+> prettyIdentName name
            <> ".",
        fix =
          Just $
            "remove the"
              <+> ann
              <+> "annotation"
              <> "."
      }
  TypeDefWithAnnotation p name ann ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "cannot add a"
            <+> ann
            <+> "annotation to type definition"
            <+> prettyIdentName name
            <> ".",
        fix =
          Just $
            "remove the"
              <+> ann
              <+> "annotation"
              <> "."
      }
  FunctionDefWithRecordAnnotation p name ann ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "cannot add a"
            <+> ann
            <+> "annotation to function definition"
            <+> prettyIdentName name
            <> ".",
        fix =
          Just $
            "either remove the"
              <+> ann
              <+> "annotation or convert"
              <+> pretty name
              <+> "into a record definition."
      }
  RecordDefWithFunctionAnnotation p name ann ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "cannot add a"
            <+> ann
            <+> "annotation to record definition"
            <+> prettyIdentName name
            <> ".",
        fix =
          Just $
            "either remove the"
              <+> ann
              <+> "annotation or convert"
              <+> prettyIdentName name
              <+> "into a function definition."
      }
  NonAbstractDefWithAbstractAnnotation p name ann ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "The declaration"
            <+> prettyIdentName name
            <+> "should not have a definition"
            <+> "as it has been marked with a"
            <+> ann
            <+> "annotation.",
        fix =
          Just $
            "either remove the definition for"
              <+> prettyIdentName name
              <+> "or remove the"
              <+> ann
              <+> "annotation."
      }
  AnnotationWithNoDef p ann ->
    VehicleUserError
      { provenance = Just p,
        problem = "unattached annotation" <+> quotePretty ann,
        fix = Just "either attach the annotation to a declaration or remove it entirely"
      }
  FunctionWithMismatchedNames p name1 name2 ->
    VehicleUserError
      { provenance = Just p,
        problem = "mismatch in function declaration names:" <+> prettyIdentName name1 <+> "and" <+> prettyIdentName name2 <> ".",
        fix = Just "ensure the function definition has the same name as the declaration it follows."
      }
  MissingVariables p symbol ->
    VehicleUserError
      { provenance = Just p,
        problem = "expected at least one variable name after" <+> quotePretty symbol,
        fix = Just $ "add one or more names after" <+> quotePretty symbol
      }
  NonExplicitQuantifiedVariable p symbol mName visibility isType ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "the"
            <+> variableDoc
            <+> "bound by"
            <+> quotePretty symbol
            <+> "is"
            <+> visibilityDoc
            <+> "but quantified variables must be explicit.",
        fix =
          Just $
            if isType
              then
                quotePretty symbol
                  <+> "quantifies over values rather than types."
                  <+> "If you meant to write a polymorphic type then use"
                  <+> squotes ("{" <> name <+> ": Type} -> ...")
                  <+> "rather than"
                  <+> squotes (pretty symbol <+> "{" <> name <+> ": Type} . ...")
                  <> "."
              else
                "remove the"
                  <+> bracketsDoc
                  <+> "around the variable, e.g."
                  <+> squotes (pretty symbol <+> name <+> ". ...")
                  <+> "or"
                  <+> squotes (pretty symbol <+> "(" <> name <+> ": ...) . ...")
                  <> "."
      }
    where
      name = maybe "x" pretty mName
      variableDoc = maybe "variable" (\v -> "variable" <+> quotePretty v) mName
      (visibilityDoc, bracketsDoc) = case visibility of
        Instance {} -> ("an instance argument", "double braces '{{ }}'")
        _ -> ("implicit", "braces '{ }'")
  MultipleVariablesInSingleBinder p ->
    VehicleUserError
      { provenance = Just p,
        problem = "only a single variable may be bound here",
        fix = Just "split the binder into separate declarations"
      }
  UnchainableComparisons p prevOrder currentOrder ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "cannot chain"
            <+> quotePretty prevOrder
            <+> "and"
            <+> quotePretty currentOrder,
        fix = Just "split chained orders into a conjunction"
      }
  InvalidAnnotationOption p annotationName parameterName allowedOptions ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "unknown option"
            <+> quotePretty parameterName
            <+> "for"
            <+> quotePretty annotationName
            <+> "annotation.",
        fix =
          case allowedOptions of
            [] -> Nothing
            [option] -> Just $ "the only supported option is" <+> quotePretty option <> "."
            options -> Just $ "the supported options are" <+> commaSep (fmap quotePretty options) <> "."
      }
  InvalidAnnotationOptionValue p parameterName parameterValue ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "unable to parse the value"
            <+> squotes (pretty parameterValue)
            <+> "for option"
            <+> quotePretty parameterName,
        fix = Nothing
      }
  DuplicateAnnotationOption p annotation name ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "the annotation"
            <+> quotePretty annotation
            <+> "has multiple copies of the option"
            <+> quotePretty name
            <> ".",
        fix = Just $ "remove all but one of the instances of" <+> quotePretty name <> "."
      }
  EmptyFieldEncodings p ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "the option"
            <+> quotePretty EncodeOption
            <+> "of the"
            <+> quotePretty RestrictedNetwork
            <+> "annotation gives no encodings of the fields of the input.",
        fix = Just $ "remove the option" <+> quotePretty EncodeOption <+> "or give the encoding of at least one field."
      }
  DuplicateFieldEncoding p field ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "the option"
            <+> quotePretty EncodeOption
            <+> "of the"
            <+> quotePretty RestrictedNetwork
            <+> "annotation gives multiple encodings of the field"
            <+> quotePretty field
            <> ".",
        fix = Just $ "remove all but one of the encodings of" <+> quotePretty field <> "."
      }
  MissingAnnotationOption p annotation name ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "the annotation"
            <+> quotePretty annotation
            <+> "is missing the option"
            <+> quotePretty name,
        fix = Just $ "add a value for the option" <+> quotePretty name
      }
  UnknownBuiltin p symbol ->
    VehicleUserError
      { provenance = Just p,
        problem = "Unknown symbol" <+> quotePretty symbol,
        fix =
          Just $
            "Please consult the documentation for a description"
              <+> "of Vehicle syntax"
      }
  UnknownSupportsOperation p name ->
    VehicleUserError
      { provenance = Just p,
        problem = "unknown record operation" <+> quotePretty name,
        fix = Just $ do
          let supportedOperations = fmap pretty (enumerate @DerivableRecordOperation)
          "Please use one of the supported operations:" <> line <> prettyMultiLineList supportedOperations
      }

scopeErrorDetails :: ScopeError -> VehicleError
scopeErrorDetails = \case
  UnboundName p name suggestions ->
    VehicleUserError
      { provenance = Just p,
        problem = "the name" <+> quotePretty name <+> "is not in scope.",
        fix = prettySuggestions suggestions
      }
  UnboundRecordAccessor p name suggestions ->
    VehicleUserError
      { provenance = Just p,
        problem = "there is no record with the field" <+> quotePretty name <+> "in scope.",
        fix = prettySuggestions suggestions
      }
  DeclarationDeclarationShadowing p name existingDecl@(existingIdent, _) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "multiple"
            <+> typDoc
            <+> "with the name"
            <+> either quotePretty quotePretty name
            <> "."
              <+> "It was previously declared"
            <> recordDoc
            <> prettyDeclarationLocation p existingDecl
            <> ".",
        fix = Just "remove or rename one of the duplicate definitions."
      }
    where
      typDoc = either (const "record fields") (const "declarations") name
      recordDoc = case name of
        Left {} -> " in the record" <+> quotePretty (nameOf existingIdent :: Name)
        Right {} -> ""
  DeclarationBoundShadowing p name existingDecl@(_, existingProv) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "cannot use the name"
            <+> quotePretty name
            <+> "for a local variable as it is already the name of a declaration"
            <> prettyDeclarationLocation p existingDecl
            <> "."
              <+> "Local variables are not allowed to shadow declarations.",
        fix =
          Just $
            if isInSameFile p existingProv
              then "rename either this variable or the declaration."
              else "rename this variable."
      }
  AmbiguousName p name candidates ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "the name"
            <+> quotePretty name
            <+> "is ambiguous, as it is declared in more than one imported module:"
            <> lineIndent (starredList (fmap (\candidate -> quotePretty name <> prettyDeclarationLocation p candidate) candidates)),
        fix = Just "rename the declarations so that they have different names."
      }
  AmbiguousRecord p fields candidates ->
    VehicleUserError
      { provenance = Just p,
        problem =
          fieldsDoc
            <+> "ambiguous, as more than one imported module declares a record with"
            <+> (if length fields == 1 then "that field:" else "those fields:")
            <> lineIndent (starredList (fmap (\ident -> quotePretty (nameOf ident :: Name) <+> "in module" <+> quotePretty (modulePath ident)) candidates)),
        fix = Just "rename the fields so that the records have different fields."
      }
    where
      fieldsDoc = case fields of
        [field] -> "the record field" <+> quotePretty field <+> "is"
        _ -> "the record with the fields" <+> prettyFlatList (fmap pretty fields) <+> "is"
  UnmatchedRecord p fields maybeBestMatch -> case maybeBestMatch of
    Nothing ->
      VehicleUserError
        { provenance = Just p,
          problem = "unable to find a record declaration with matching fields.",
          fix = Just $ "declare a record with the fields:" <> lineIndent (vsep $ fmap pretty fields)
        }
    Just (ident, RecordMatch {..}) -> do
      VehicleUserError
        { provenance = Just p,
          problem = "unable to find a record declaration with matching fields.",
          fix =
            Just $
              "it seems likely that the intention is to construct a"
                <+> quotePretty (nameOf ident)
                <+> "record."
                <+> "If so, then"
                <+> suggestionDoc
        }
      where
        misspellingDoc = (["fix the misspellings:" <> lineIndent (vsep (fmap (\(actual, expected) -> pretty actual <+> "->" <+> pretty expected) misspellings)) | not (null misspellings)])
        missingDoc = (["add the missing fields:" <> lineIndent (vsep $ fmap pretty missingFields) | not (null missingFields)])
        extraDoc = (["remove the unneeded fields:" <> lineIndent (vsep $ fmap pretty extraFields) | not (null extraFields)])
        suggestionDocs = misspellingDoc <> missingDoc <> extraDoc
        suggestionDoc = concatWith (\a b -> a <> line <> "and" <+> b) suggestionDocs
  ZeroFieldTensorLike (ident, p) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "annotating the record"
            <+> quotePretty (nameOf ident :: Name)
            <+> "with @tensor is not currently supported as it has no fields.",
        fix = Just "remove the @tensor annotation or add fields to the record."
      }
  ParameterisedTensorLike (ident, p) ->
    VehicleUserError
      { provenance = Just p,
        problem =
          "annotating the record"
            <+> quotePretty (nameOf ident :: Name)
            <+> "with"
            <+> pretty AnnTensor
            <+> "is not currently supported as it has parameters.",
        fix =
          Just $
            "remove the"
              <+> pretty AnnTensor
              <+> "annotation, or open an issue at"
              <+> githubIssues
              <+> "to discuss adding support."
      }

errorInSubsystemMessage :: Doc a -> NonEmpty FrontendError -> Doc a
errorInSubsystemMessage task (err :| _errs) =
  "Unfortunately while trying to"
    <+> task
    <> ","
      <+> "the following error was encountered:"
    <> line
    <> indent 2 (pretty (formatError err))
    <> line
    <> "Please report this as an issue on Github"
      <+> parens githubIssues
    <> line

prettyResource :: ExternalResource -> Identifier -> Doc a
prettyResource resourceType ident =
  pretty resourceType <+> prettyIdentName ident

prettyBuiltinType :: BuiltinType -> Doc a
prettyBuiltinType t = article <+> squotes (pretty t)
  where
    article :: Doc a
    article = case t of
      IndexType -> "an"
      _ -> "a"

-- | A description of the format accepted for a parameter value of the given type.
expectedParameterValueFormat :: BuiltinType -> Doc a
expectedParameterValueFormat = \case
  BoolType -> "either" <+> squotes "true" <+> "or" <+> squotes "false"
  NatType -> "a non-negative whole number, e.g." <+> squotes "3"
  IndexType -> "a non-negative whole number, e.g." <+> squotes "3"
  RatType -> "a number, e.g." <+> squotes "-1.5" <> "," <+> squotes "2e-3" <+> "or" <+> squotes "8/255"
  t -> "a value of type" <+> squotes (pretty t)

prettyQuantifierArticle :: Quantifier -> Doc a
prettyQuantifierArticle q =
  (if q == Forall then "a" else "an") <+> squotes (pretty q)

prettyPolarityProvenance :: Provenance -> Quantifier -> PolarityProvenance -> Doc a
prettyPolarityProvenance topQuantifierProv topQuantifier bottomQuantifierProvenance = do
  let bottomQuantifier = neg topQuantifier
  numberedList $ reverse (finalLine : go bottomQuantifier bottomQuantifierProvenance)
  where
    go :: Quantifier -> PolarityProvenance -> [Doc a]
    go q = \case
      QuantifierProvenance p ->
        ["the inner quantifier is the" <+> quotePretty q <+> "located in" <+> pretty p]
      NegateProvenance p pp ->
        transform p ("the" <+> quotePretty Not) : go (neg q) pp
      LHSImpliesProvenance p pp ->
        transform p ("being on the LHS of the" <+> quotePretty Implies) : go (neg q) pp
      PolFunctionProvenance p pp position ->
        wrap p (prettyAuxiliaryFunctionProvenance position) : go q pp
      where
        wrap p x =
          "which is" <+> x <+> "in" <+> pretty p

        transform p x =
          wrap p ("turned into" <+> prettyQuantifierArticle q <+> "by" <+> x)

    finalLine :: Doc a
    finalLine =
      "which alternates with the outer"
        <+> quotePretty topQuantifier
        <+> "in"
        <+> pretty topQuantifierProv

prettyLinearityProvenance :: forall a. LinearityProof -> Doc a -> Doc a
prettyLinearityProvenance lp location =
  lineIndent (numberedList $ reverse (finalLine : go lp)) <> line
  where
    go :: LinearityProof -> [Doc a]
    go = \case
      QuantifiedVariableProvenance p v ->
        ["the quantified variable" <+> quotePretty v <+> "introduced in" <+> pretty p]
      NetworkOutputProvenance p networkName ->
        ["the output of network" <+> squotes (pretty networkName) <+> "in" <+> pretty p]
      LinFunctionProvenance p pp position ->
        (prettyAuxiliaryFunctionProvenance position <+> "in" <+> pretty p) : go pp

    finalLine :: Doc a
    finalLine = "which is used in the" <+> location

prettyAuxiliaryFunctionProvenance :: FunctionPosition -> Doc a
prettyAuxiliaryFunctionProvenance = \case
  FunctionInput n _ -> "which is used as an input to the function" <+> quotePretty n
  FunctionOutput n -> "which is returned as an output of the function" <+> quotePretty n

prettyOrdinal :: Doc b -> Int -> Maybe Int -> Doc b
prettyOrdinal object argNo argTotal
  | argTotal == Just 1 = "the" <+> object
  | argNo > 9 = object <+> pretty argNo
  | otherwise = "the" <+> prettyOrd argNo <+> object
  where
    prettyOrd :: Int -> Doc b
    prettyOrd = \case
      1 -> "first"
      2 -> "second"
      3 -> "third"
      4 -> "fourth"
      5 -> "fifth"
      6 -> "sixth"
      7 -> "seventh"
      8 -> "eighth"
      9 -> "ninth"
      _ -> developerError "Cannot convert ordinal"

-- | Explains a mismatch, phrased so that it can follow "as".
prettyNetworkMismatch :: NetworkMismatch -> Doc a
prettyNetworkMismatch = \case
  NetworkTensorCountMismatch io expected actual ->
    "the specification has"
      <+> prettyCount expected (pretty io <+> "tensor")
      <+> "but the file has"
      <+> pretty actual
  NetworkShapeMismatch io shape mismatch -> case mismatch of
    IncompatibleShape ->
      "its type is not compatible with the shape"
        <+> prettyONNXShape shape
        <+> "of the"
        <+> pretty io
        <+> "tensor in the file"
    UnexpectedDimensionCount batchDims typeDims ->
      shapeInFile
        <> ", which has"
          <+> prettyCount (length shape) "dimension"
          <+> "instead of the expected"
          <+> pretty (batchDims + typeDims)
          <+> parens
            ( prettyCount batchDims "batch dimension"
                <+> "plus the"
                <+> prettyCount typeDims "dimension"
                <+> "in the type"
            )
    UnsupportedBatchSize size ->
      shapeInFile
        <> ", where one of the batch dimensions has size"
          <+> pretty size
        <> ". Batch dimensions must either have size 1 or not have a fixed size"
    UnexpectedDimensionSize expected actual ->
      shapeInFile
        <> ", where one of the dimensions has size"
          <+> pretty actual
          <+> "instead of the expected"
          <+> pretty expected
    where
      shapeInFile = "the" <+> pretty io <+> "tensor in the file has shape" <+> prettyONNXShape shape

-- | Assumes that the plural is formed by adding an "s".
prettyCount :: Int -> Doc a -> Doc a
prettyCount n object = pretty n <+> object <> (if n == 1 then "" else "s")

-- | Unlike the instance for lists, never splits the shape over several lines.
prettyONNXShape :: ONNXShape -> Doc a
prettyONNXShape shape = brackets $ hcat $ punctuate ", " $ fmap pretty shape

multipleNetworkErrorMessages :: Doc a -> CompleteNamedBoundCtx -> [(Name, IOModality (Thunk Builtin))] -> Doc a
multipleNetworkErrorMessages solver ctx networkNames = do
  let prettyApp (n, v) = pretty n <+> prettyFriendly (WithContext (networkArgValue v) ctx)
  "The"
    <+> solver
    <+> "currently doesn't support properties that involve"
    <+> "multiple network applications."
    <> line
    <> "This property involves the following network applications:"
    <> line
    <> indent 2 (vsep $ fmap prettyApp networkNames)

--------------------------------------------------------------------------------
-- Unbounded network inputs

-- | The part of the input to a network application that is unbounded, along
-- with its representation. This is the whole input unless the network is
-- multi-modal, in which case it is the unbounded field of the input.
unboundedInputComponent :: UnboundedNetworkInput -> (TensorRepresentation NetworkBaseType TensorShape, Thunk Builtin)
unboundedInputComponent UnboundedNetworkInput {..} = case (unboundedInput, unboundedInputField) of
  (UniModal component, Nothing) -> component
  (MultiModal _ fields, Just field)
    | Just component <- lookup field fields -> component
  _ -> developerError "The unbounded field does not match the modality of the network input"

-- | The value a network is applied to, given the value of each of its inputs.
-- For a multi-modal network this is the record of the values of its inputs.
networkArgValue :: IOModality (Thunk Builtin) -> Thunk Builtin
networkArgValue = \case
  UniModal value -> value
  MultiModal recordIdent fields -> do
    let recordType = Forced.Forced $ Forced.VFreeVar recordIdent []
    let fieldValues = OMap.fromList [(FieldName mempty field, value) | (field, value) <- fields]
    Forced.Forced $ Forced.VRecord recordType fieldValues

-- | If the value is a record whose fields are the variables that a quantifier
-- over a record was eliminated into (e.g. `{a = x.a, b = x.b}`), the name of
-- the user's original variable (e.g. `x`).
eliminatedRecordVariableName ::
  CompleteNamedBoundCtx ->
  Thunk Builtin ->
  Maybe Name
eliminatedRecordVariableName ctx value = case unnormalise lv value :: Expr Builtin of
  Record _ _ fields@(_ : _) -> do
    prefixes <- forM fields $ \(FieldName _ field, fieldExpr) -> do
      ix <- case fieldExpr of
        BoundVar _ ix -> Just ix
        _ -> Nothing
      name <- lookupLv ctx (dbIndexToLevel lv ix)
      Text.stripSuffix ("." <> field) name
    case nubOrd prefixes of
      [prefix] -> Just prefix
      _ -> Nothing
  _ -> Nothing
  where
    lv = boundCtxLv ctx

-- | The quantified variables that the unbounded part of the input to a
-- network application is computed from.
inputUserVariables :: CompleteNamedBoundCtx -> UnboundedNetworkInput -> [Lv]
inputUserVariables ctx input = do
  let lv = boundCtxLv ctx
  -- TODO we actually need to do this recursively on any network variables that
  -- live in this set.
  Set.toList $ boundVariablesIn lv (unnormalise lv (snd $ unboundedInputComponent input) :: Expr Builtin)

-- | Finds the networks whose outputs the unbounded part of the input to a
-- network application is computed from. Vehicle cannot currently bound such
-- inputs.
inputFeedingNetworks :: CompleteNamedBoundCtx -> Set NetworkName -> UnboundedNetworkInput -> [NetworkName]
inputFeedingNetworks ctx networks input = do
  let inputExpr = unnormalise (boundCtxLv ctx) (snd $ unboundedInputComponent input) :: Expr Builtin
  filter (`Set.member` networks) $ fmap nameOf $ Set.toList $ freeVarsIn inputExpr

-- | How an unbounded network input should be described to the user.
data UnboundedInputDescription a = UnboundedInputDescription
  { -- | The network application, e.g. @f x@.
    applicationDoc :: Doc a,
    -- | The input to the network, e.g. @x@.
    inputDoc :: Doc a,
    -- | Whether the input is just a variable rather than a computed value.
    inputIsVariable :: Bool,
    -- | Each part of the input that is missing a bound, along with which
    -- bounds are missing.
    missingBoundRows :: [(Doc a, Doc a)]
  }

describeUnboundedInput :: CompleteNamedBoundCtx -> UnboundedNetworkInput -> UnboundedInputDescription a
describeUnboundedInput ctx input@UnboundedNetworkInput {..} = do
  let (rep, value) = unboundedInputComponent input
  let valueDoc = prettyFriendly (WithContext value ctx)
  let valueIsVariable = case unnormalise (boundCtxLv ctx) value :: Expr Builtin of
        BoundVar {} -> True
        _ -> False

  let (inputDoc, isVariable) = case rep of
        -- Internally record inputs are reconstructed from a tensor variable, so
        -- where possible refer to the record by the user's quantified variable.
        RecordTensor {}
          | [v] <- inputUserVariables ctx input,
            Just name <- lookupLv ctx v ->
              (pretty name, True)
        _ -> (valueDoc, valueIsVariable)

  let networkIdent = Identifier userModulePath unboundedNetworkName
  let argValue = networkArgValue (fmap snd unboundedInput)
  let prettyApplication = prettyFriendly (WithContext (Forced.VFreeVar networkIdent [explicit argValue]) ctx)
  let applicationDoc = case unboundedInput of
        UniModal (RecordTensor {}, _) -> pretty unboundedNetworkName <+> parensUnless isVariable inputDoc
        UniModal (PlainTensor {}, _) -> prettyApplication
        UniModal (TensorOfRecords {}, _) -> prettyApplication
        -- Where possible refer to the record by the user's quantified variable.
        MultiModal {} -> case eliminatedRecordVariableName ctx argValue of
          Just name -> pretty unboundedNetworkName <+> pretty name
          Nothing -> prettyApplication

  UnboundedInputDescription
    { applicationDoc = applicationDoc,
      inputDoc = inputDoc,
      inputIsVariable = isVariable,
      missingBoundRows = rowsWith (subinputDoc inputDoc isVariable) unboundedIndices
    }
  where
    subinputDoc :: Doc a -> Bool -> TensorSlicePath -> Doc a
    subinputDoc inputDoc isVariable = \case
      TensorSlicePath [] -> inputDoc
      slicePath -> parensUnless isVariable inputDoc <> pretty slicePath

    rowsWith :: (TensorSlicePath -> Doc a) -> UnboundedIndices -> [(Doc a, Doc a)]
    rowsWith describeIndices indices =
      [ (describeIndices slicePath, missingBoundStatus missing)
        | (slicePath, missing) <-
            Map.toList $
              Map.fromListWith
                combineMissingBounds
                [ (slicePath, if isLower then This () else That ())
                  | (slicePath, isLower) <- NonEmpty.toList indices
                ]
      ]

    combineMissingBounds (This ()) (That ()) = These () ()
    combineMissingBounds (That ()) (This ()) = These () ()
    combineMissingBounds (These () ()) _ = These () ()
    combineMissingBounds _ (These () ()) = These () ()
    combineMissingBounds lowerMissing@This {} _ = lowerMissing
    combineMissingBounds _ upperMissing@That {} = upperMissing

missingBoundStatus :: These () () -> Doc a
missingBoundStatus = \case
  These {} -> "no lower or upper bound"
  This {} -> "no lower bound"
  That {} -> "no upper bound"

-- | The maximum number of missing bounds to display per network application.
maxMissingBoundRows :: Int
maxMissingBoundRows = 5

-- | Prints the unbounded network inputs, grouping together those that belong
-- to the same network application (e.g. the different inputs of a
-- multi-modal network) so that each application is only listed once.
prettyUnboundedNetworkInputs :: CompleteNamedBoundCtx -> NonEmpty UnboundedNetworkInput -> Doc a
prettyUnboundedNetworkInputs ctx inputs = do
  let descriptions = fmap (describeUnboundedInput ctx) (NonEmpty.toList inputs)
  let addToGroup groups d = do
        let key = show (applicationDoc d)
        case break ((== key) . fst) groups of
          (before, (_, (app, rows)) : after) -> before <> ((key, (app, rows <> missingBoundRows d)) : after)
          _ -> groups <> [(key, (applicationDoc d, missingBoundRows d))]
  let groups = fmap snd (foldl addToGroup [] descriptions)
  vsep (fmap (uncurry prettyUnboundedApplication) groups)

prettyUnboundedApplication :: Doc a -> [(Doc a, Doc a)] -> Doc a
prettyUnboundedApplication applicationDoc missingBoundRows = do
  let (shownRows, hiddenRows) = splitAt maxMissingBoundRows missingBoundRows
  let width = maximum (0 : fmap (length . show . fst) shownRows)
  let rowDocs = [fill (width + 2) element <+> status | (element, status) <- shownRows]
  let hiddenDoc = ["... and" <+> pretty (length hiddenRows) <+> "more" | not (null hiddenRows)]
  "in" <+> squotes applicationDoc <> ":" <> line <> indent 2 (vsep (rowDocs <> hiddenDoc))

-- | Explains any network inputs that cannot currently be bounded because they
-- are computed from the outputs of other networks.
unboundedNetworkInputsNotes :: CompleteNamedBoundCtx -> Set NetworkName -> NonEmpty UnboundedNetworkInput -> Doc a
unboundedNetworkInputsNotes ctx networks inputs = case filter (not . null . inputFeedingNetworks ctx networks) (NonEmpty.toList inputs) of
  [] -> ""
  unboundable -> do
    let note input =
          "Note that"
            <+> squotes (inputDoc (describeUnboundedInput ctx input))
            <+> "is computed from the output of"
            <+> prettyQuotedList (fmap pretty (inputFeedingNetworks ctx networks input))
            <> "."
    line
      <> line
      <> vsep (fmap note unboundable)
      <> line
      <> "Vehicle does not currently support bounding network inputs that are computed from the outputs of other networks."

prettyQuotedList :: [Doc a] -> Doc a
prettyQuotedList = \case
  [d] -> squotes d
  ds -> concatWith (surround ", ") (fmap squotes (init ds)) <+> "and" <+> squotes (last ds)

unboundedNetworkInputsFix :: CompleteNamedBoundCtx -> Set NetworkName -> NonEmpty UnboundedNetworkInput -> Maybe (Doc a)
unboundedNetworkInputsFix ctx networks inputs = do
  let boundable = NonEmpty.filter (null . inputFeedingNetworks ctx networks) inputs
  let prettyVar v = pretty (fromMaybe "_" (lookupLv ctx v))
  -- Quantifiers over records are eliminated into a variable per field, named
  -- after the field (e.g. `x.a`), so bind the user's original variable (`x`).
  let prettyBinder v = pretty (maybe "_" (Text.takeWhile (/= '.')) (lookupLv ctx v))

  let boundableFix = case [(input, describeUnboundedInput ctx input) | input <- boundable] of
        [] -> []
        described@((_, firstDescription) : _) -> do
          let quantifiedVars = nubOrd (concatMap (inputUserVariables ctx . fst) described)
          let binders = case nubOrd (fmap (show . prettyBinder) quantifiedVars) of
                [] -> ""
                vs -> "forall" <+> hsep (fmap pretty vs) <+> ". "
          let element = maybe "x" fst (listToMaybe (missingBoundRows firstDescription))
          let example = binders <> "... and l <=" <+> element <+> "<= u => ..."
          let computedHint (input, description)
                | inputIsVariable description || null (inputUserVariables ctx input) = Nothing
                | otherwise =
                    Just $
                      "Bounding"
                        <+> prettyQuotedList (fmap prettyVar (inputUserVariables ctx input))
                        <+> "is sufficient to bound"
                        <+> squotes (inputDoc description)
                        <> "."
          let mainFix =
                "add assumptions to the property that bound these values, for example:"
                  <> line
                  <> indent 2 example
                  <> line
                  <> "where 'l' and 'u' are suitable constants."
          mainFix : mapMaybe computedHint described

  case boundableFix of
    [] -> Nothing
    docs -> Just (vsep docs)

-- | The maximum number of suggestions to display for a misspelt name.
maxSuggestions :: Int
maxSuggestions = 3

-- | Formats a list of possible corrections for a misspelt name, which is
-- assumed to be sorted from most to least likely.
prettySuggestions :: [Name] -> Maybe (Doc a)
prettySuggestions suggestions = case take maxSuggestions (nubOrd suggestions) of
  [] -> Nothing
  [suggestion] -> Just $ "did you mean" <+> quotePretty suggestion <> "?"
  topSuggestions -> Just $ "did you mean one of the following?" <> lineIndent (vsep (fmap quotePretty topSuggestions))

-- | Describes the location of an existing declaration relative to the location
-- of the error. Returns an empty document if the location is unknown.
prettyDeclarationLocation :: Provenance -> DeclProvenance -> Doc a
prettyDeclarationLocation errorProv (ident, declProv)
  | file declProv == file noProvenance = moduleDoc
  | isInSameFile errorProv declProv = " at" <+> pretty (range declProv)
  | otherwise = moduleDoc <+> "(" <> pretty declProv <> ")"
  where
    moduleDoc
      | isInSameFile errorProv declProv = ""
      | otherwise = " in module" <+> quotePretty (modulePath ident)
