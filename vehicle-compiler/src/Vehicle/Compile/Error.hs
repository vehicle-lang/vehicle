{-# LANGUAGE StandaloneDeriving #-}

module Vehicle.Compile.Error
  ( VehicleUserError (..),
    VehicleError,
    FrontendError (..),
    BackendError (..),
    ResourceError (..),
    UnboundedNetworkInput (..),
    ParseError (..),
    ScopeError (..),
    TypingError (..),
    MultiPropertyTraveralError (..),
    RecordMatch (..),
    MissingExplicitArgError (..),
    RelevantUseOfIrrelevantVariableError (..),
    FunctionTypeMismatchError (..),
    FailedInstanceConstraintError (..),
    FailedUnificationConstraintsError (..),
    MissingResource (..),
    InvalidResource,
    UninferableParameter,
    NetworkSizeInferenceFailure (..),
    NetworkMismatch (..),
    ShapeMismatch (..),
    UnboundedIndices,
    ParseLocation,
    MonadFrontend,
    MonadBackend,
    BlockingReason (..),
    Diagnosis (..),
  )
where

import Control.Exception (IOException)
import Control.Monad.Except (MonadError)
import Data.Aeson (ToJSON, genericToJSON)
import Data.Aeson.Types (ToJSON (..))
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.Text (Text)
import Data.Void (Void)
import GHC.Generics (Generic)
import Vehicle.Compile.ExpandResources.Network.ONNX (ONNXShape)
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (IOModality, NetworkBaseType, NetworkName, TensorRepresentation)
import Vehicle.Compile.Type.Core
import Vehicle.Data.Bound (UnboundedIndices)
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Builtin.Linearity
import Vehicle.Data.Builtin.Polarity
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Code.ForcedValue (ForcedValue, Thunk, UnforcedBinder, UnforcedType)
import Vehicle.Data.Code.ForcedValue qualified as Forced
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Variable.Bound.Context.Name.Core

--------------------------------------------------------------------------------
-- Compilation monads

-- | The monad in which the front end of the compiler (parsing, scope-checking
-- and type-checking) is run.
type MonadFrontend m =
  ( MonadLogger m,
    MonadError (NonEmpty FrontendError) m
  )

-- | The monad in which the back end of the compiler is run.
type MonadBackend m =
  ( MonadLogger m,
    MonadError (NonEmpty BackendError) m
  )

--------------------------------------------------------------------------------
-- Parsing error

-- | Errors thrown during parsing
data ParseError
  = -- | The error message, and a suggestion for how to fix it.
    RawParseError (Maybe Provenance) String (Maybe String)
  | FunctionWithMismatchedNames Provenance Identifier Identifier
  | FunctionWithoutDefinition Provenance Identifier
  | AnnotationWithNoFunction Provenance Name
  | -- | The keywords of the block and its name.
    UnknownBlockKind Provenance Text Name
  | -- | The kind of the block and its name.
    BlockWithParameters Provenance Text Name
  | -- | The kind of the block, its name, and the keyword of the nested block.
    UnexpectedNestedBlock Provenance Text Name Name
  | -- | The name of the network, and whether it is the input or output that is missing.
    MissingNetworkPort Provenance Name Name
  | -- | The kind of the block, and the name of the option.
    FieldInsteadOfOption Provenance Text Name
  | -- | The kind of the block, the name of the option, and the allowed options.
    UnknownBlockOption Provenance Text Name [Name]
  | -- | The kind of the block, and the name of the option.
    DuplicateBlockOption Provenance Text Name
  | -- | The kind of the block, its name, and the name of the option.
    MissingBlockOption Provenance Text Name Name
  | -- | The name of the option, and a description of the values it can have.
    InvalidBlockOptionValue Provenance Name Text
  | -- Other
    UnknownBuiltin Provenance Text
  | MissingVariables Provenance Name
  | MultipleVariablesInSingleBinder Provenance
  | NonExplicitQuantifiedVariable Provenance Name (Maybe Name) Visibility Bool
  | UnchainableComparisons Provenance ComparisonOp ComparisonOp
  | UnknownSupportsOperation Provenance String
  | DuplicateSupportsOperation Provenance DerivableRecordOperation
  deriving stock (Show)

--------------------------------------------------------------------------------
-- Scoping errors

data RecordMatch = RecordMatch
  { sharedFields :: [FieldName],
    misspellings :: [(FieldName, FieldName)],
    missingFields :: [FieldName],
    extraFields :: [FieldName]
  }
  deriving stock (Show)

instance Pretty RecordMatch where
  pretty = pretty . show

-- | Errors thrown during scope checking
data ScopeError
  = UnboundName Provenance Name [Name]
  | UnboundRecordAccessor Provenance Name [Name]
  | -- | The provenance of the new declaration, its name, and the existing
    -- declaration it clashes with.
    DeclarationDeclarationShadowing Provenance (Either FieldName Name) DeclProvenance
  | -- | The provenance of the bound variable, its name, and the existing
    -- declaration it clashes with.
    DeclarationBoundShadowing Provenance Name DeclProvenance
  | -- | The provenance of the reference, its name, and the declarations in
    -- different imported modules that it could refer to.
    AmbiguousName Provenance Name [DeclProvenance]
  | -- | The provenance of the reference, the fields used to find the record,
    -- and the records in different imported modules that it could refer to.
    AmbiguousRecord Provenance [FieldName] [Identifier]
  | UnmatchedRecord Provenance [FieldName] (Maybe (Identifier, RecordMatch))
  | -- Unsupported tensor records
    ZeroFieldTensorLike DeclProvenance
  | ParameterisedTensorLike DeclProvenance
  deriving stock (Show)

--------------------------------------------------------------------------------
-- MultiPropertyTraveralError

data MultiPropertyTraveralError
  = UnsupportedVectorDimension (Thunk Builtin)
  | UnsupportedVectorValue (ForcedValue Builtin)
  | UnsupportedListValue (ForcedValue Builtin)
  | UnsupportedTensorDimensions (Thunk Builtin)
  | UnreducableTensorValue (ForcedValue Builtin)
  | UnreducableType (Thunk Builtin)
  deriving stock (Show)

data MissingResource = MissingResource
  { missingResourceType :: ExternalResource,
    missingDeclaration :: DeclProvenance,
    -- | The names that values need to be provided under. There may only be
    -- several for a dataset, if its fields are provided separately.
    missingNames :: NonEmpty Name
  }
  deriving stock (Show)

type UninferableParameter = DeclProvenance

-- | A resource whose provided value was found to be invalid, along with the
-- reasons why.
type InvalidResource = (ExternalResource, DeclProvenance, NonEmpty ResourceError)

--------------------------------------------------------------------------------
-- Compilation errors

type ParseLocation = (ModulePath, FilePath)

-- | Errors thrown by the front end of the compiler, i.e. parsing,
-- scope-checking and type-checking.
data FrontendError
  = -- Parse errors
    ParseError ParseLocation ParseError
  | -- Scoping errors
    ScopeError ScopeError
  | -- Type checking errors. The type-checker can report multiple errors at
    -- once, and so this carries a non-empty list of them.
    forall builtin.
    (Eq builtin, PrintableBuiltin builtin, NormalisableBuiltin builtin, Show builtin) =>
    TypeError (TypingError builtin)
  | -- Module loading errors

    -- | The provenance of the import statement, the module it imports, and
    -- the file in which the module was expected to be found.
    MissingModule Provenance ModulePath FilePath
  | -- | The provenance of the import statement that completes the cycle, and
    -- the modules in the cycle, starting and ending with the imported module.
    CyclicModuleImports Provenance (NonEmpty ModulePath)
  | -- Declaration filtering errors
    MissingRequestedDeclarations (NonEmpty Name)
  | RequestedPolymorphicDeclaration Provenance Name
  | UnknownDifferentiableLogic Name [Name]

deriving stock instance Show FrontendError

-- | Information about a network application whose input could not be bounded.
data UnboundedNetworkInput = UnboundedNetworkInput
  { -- | The network being applied.
    unboundedNetworkName :: NetworkName,
    -- | The representation and value of each of the inputs of the network.
    unboundedInput :: IOModality (TensorRepresentation NetworkBaseType TensorShape, Thunk Builtin),
    -- | If the network is multi-modal, the field of the input that is
    -- unbounded. The unbounded indices are relative to this field.
    unboundedInputField :: Maybe Name,
    -- | The parts of the input that are missing lower and/or upper bounds.
    unboundedIndices :: UnboundedIndices
  }
  deriving stock (Show)

-- | The ways in which the type of a network may not match the network's file.
data NetworkMismatch
  = -- | The numbers of inputs (or outputs) in the specification and the file.
    NetworkTensorCountMismatch InputOrOutput Int Int
  | -- | The shape in the file is not compatible with that in the specification.
    NetworkShapeMismatch InputOrOutput ONNXShape ShapeMismatch
  deriving stock (Show)

-- | The ways in which the shape of a tensor in a network's file may not be
-- compatible with the dimensions of the tensor in the specification.
data ShapeMismatch
  = -- | The shape is not that of the tensor with some redundant dimensions added
    -- to the start. Only occurs if the number of batch dimensions was not declared.
    IncompatibleShape
  | -- | The shape does not have the right number of dimensions, given the
    -- declared number of batch dimensions and the number in the type.
    UnexpectedDimensionCount Int Int
  | -- | One of the batch dimensions has a fixed size other than 1.
    UnsupportedBatchSize Int
  | -- | The sizes of a dimension in the specification and the file.
    UnexpectedDimensionSize Int Int
  deriving stock (Show)

-- | The reasons why the value of an inferable parameter that is used in the type
-- of a network could not be inferred from the network's file.
data NetworkSizeInferenceFailure
  = -- | The file is not valid, or does not contain the shape of the tensor.
    NetworkShapeNotFound
  | -- | The type in the specification does not match the file.
    NetworkFileMismatch NetworkMismatch
  | -- | The size of the dimension is not fixed by the shape in the file.
    NetworkDimensionNotFixed InputOrOutput ONNXShape
  | -- | The parameter is only used as part of a larger expression.
    NetworkSizeNotADimension
  deriving stock (Show)

-- | Errors thrown whilst reading in and checking the external resources
-- (networks, datasets and parameters) provided for a specification.
data ResourceError
  = -- Resource loading errors
    ResourcesNotProvided (NonEmpty MissingResource)
  | ResourceIOError DeclProvenance ExternalResource IOException
  | UnsupportedResourceFormat DeclProvenance ExternalResource String
  | UnableToParseResource DeclProvenance ExternalResource String
  | -- Unsupported networks
    NetworkTypeHasVariableSizeTensor DeclProvenance (Forced.GluedType Builtin) Text InputOrOutput
  | NetworkTypeHasImplicitSizeTensor DeclProvenance (Forced.GluedType Builtin) Identifier InputOrOutput NetworkSizeInferenceFailure
  | NetworkTypeDoesNotMatchFile DeclProvenance (Forced.GluedType Builtin) FilePath NetworkMismatch
  | -- Unsupported datasets
    DatasetVariableSizeTensor DeclProvenance (Forced.GluedType Builtin) (Thunk Builtin)
  | DatasetDimensionSizeMismatch DeclProvenance FilePath Int Int Int
  | DatasetDimensionsMismatch DeclProvenance FilePath (Forced.GluedType Builtin) TensorShape
  | DatasetTypeVariableSizeIndex DeclProvenance (Forced.GluedType Builtin) (ForcedValue Builtin)
  | DatasetTypeMismatch DeclProvenance FilePath (Forced.GluedType Builtin) (Thunk Builtin) (Doc Void)
  | -- | Only some of the files for the fields of the dataset's records were
    -- provided. The names are those that the missing files are provided under.
    DatasetFieldsNotProvided DeclProvenance (NonEmpty Name)
  | -- | A single file was provided for a dataset whose fields must be provided
    -- separately, under the given names.
    DatasetNeedsFilePerField DeclProvenance FilePath (NonEmpty Name)
  | -- | The files for two of the fields contain different numbers of values. The
    -- number is the index of the dimension.
    DatasetFieldSizesMismatch DeclProvenance Int (Name, Int) (Name, Int)
  | DatasetInvalidIndex DeclProvenance FilePath Int Int
  | DatasetInvalidNat DeclProvenance FilePath Int
  | -- Unsupported parameters
    ParameterTypeVariableSizeIndex DeclProvenance (Forced.GluedType Builtin) (ForcedValue Builtin)
  | ParameterValueUnparsable DeclProvenance String BuiltinType
  | ParameterValueInvalidIndex DeclProvenance Integer Int
  | ParameterValueInvalidNat DeclProvenance Integer
  | ParameterValueTooLarge DeclProvenance Integer
  | InferableParameterContradictory Identifier (DeclProvenance, ExternalResource, Int) (DeclProvenance, ExternalResource, Int)
  | InferableParametersUninferrable (NonEmpty UninferableParameter)
  | DuplicateResourceNames (DeclProvenance, ExternalResource) (DeclProvenance, ExternalResource)
  deriving stock (Show)

-- | Errors thrown by the back end of the compiler.
data BackendError
  = -- Resource errors
    ResourceError ResourceError
  | -- Query backend
    NoPropertiesFound
  | OutputFolderNotAVerificationCache FilePath
  | UnsupportedAlternatingQuantifiers DeclProvenance (Diagnosis (Quantifier, Provenance, PolarityProvenance))
  | DuplicateQuantifierNames DeclProvenance Name
  | UnsupportedNonLinearConstraint DeclProvenance (Diagnosis NonLinearityProof)
  | VariableSizeTensorQuantification DeclProvenance NamedBoundCtx (UnforcedBinder Builtin) (UnforcedType Builtin)
  | MultiPropertyTraveralError DeclProvenance MultiPropertyTraveralError
  | -- | The set of networks is all the networks applied in the query.
    UnboundedNetworkInputVariables DeclProvenance CompleteNamedBoundCtx (Set NetworkName) (NonEmpty UnboundedNetworkInput)
  | -- Loss backend errors
    UnreducableDifferentiableLogic DeclProvenance
  | UnsupportedLossOperation DeclProvenance (Maybe Provenance) (Doc Void)
  | UnsupportedIfLossOperation Provenance
  | UnsupportedLossMultiOutputNetwork DeclProvenance
  | -- | The network, and which of its inputs or outputs has a coding.
    UnsupportedNetworkCoding DeclProvenance InputOrOutput Name
  | UnorderableDifferentiableLogic DeclProvenance (Thunk Builtin) (Either BlockingReason (ForcedValue Builtin))
  | BackwardsDifferentiableLogic DeclProvenance (Thunk Builtin)
  | UnableToLiftQuantifiersInProperty DeclProvenance
  | QuantifierWithNoGradients Provenance (Binder Builtin)
  | -- ITP backend errors
    UnimplementedFeature Provenance (Doc Void)
  deriving stock (Show)

-- | The result of attempting to locate the original source of an error that
-- was detected during compilation, but whose root cause can only be found by
-- re-analysing the original program (e.g. with a type-checking subsystem).
data Diagnosis a
  = -- | No diagnosis has been attempted yet.
    Undiagnosed
  | -- | Diagnosis was attempted but itself failed with the given error.
    DiagnosisFailed (NonEmpty FrontendError)
  | -- | Diagnosis succeeded and found the original source.
    Diagnosed a
  deriving stock (Show)

data BlockingReason
  = BlockingNetwork Identifier
  | BlockingDatasetOrParameter Identifier
  | BlockingVar Lv
  deriving stock (Show)

--------------------------------------------------------------------------------
-- The final error type

-- | Errors that are the user's responsibility to fix.
data VehicleUserError a = VehicleUserError
  { provenance :: Maybe Provenance,
    problem :: a,
    fix :: Maybe a
  }
  deriving stock (Generic)

type VehicleError = VehicleUserError UnAnnDoc

instance Pretty (VehicleUserError UnAnnDoc) where
  pretty VehicleUserError {..} =
    unAnnotate $
      "Error"
        <> maybe "" (\p -> " in" <+> pretty p) provenance
        <> ":"
          <+> problem
        <> maybe "" (\f -> line <> "Fix:" <+> f) fix

instance ToJSON (VehicleUserError UnAnnDoc) where
  toJSON VehicleUserError {..} =
    genericToJSON jsonOptions $
      VehicleUserError
        { provenance = provenance,
          problem = layoutAsText problem,
          fix = fmap layoutAsText fix
        }
