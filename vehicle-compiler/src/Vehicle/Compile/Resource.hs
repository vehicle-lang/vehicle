module Vehicle.Compile.Resource
  ( module Vehicle.Compile.Resource,
    module Vehicle.Data.Tensor.Representation,
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (ToJSON (..), genericToJSON)
import Data.Aeson.Types (FromJSON)
import Data.Bifunctor (Bifunctor (..))
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import GHC.Generics
import Prettyprinter
import Vehicle.Data.Builtin.Core (BuiltinType (..))
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Tensor.Representation
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Sizes

-- | A summary of the size of a dimension of a resource's type, for when the
-- size may not be known, e.g. because it depends on a parameter whose value
-- has not been provided.
data SizeSummary
  = -- | The size is a known natural number.
    KnownSize Int
  | -- | The size is some other expression, given in its printed form, along
    -- with the names of the parameters whose values it depends on.
    OpaqueSize Text [Name]
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, FromJSON)

instance ToJSON SizeSummary where
  toJSON = genericToJSON jsonOptions

instance Pretty SizeSummary where
  pretty = \case
    KnownSize n -> pretty n
    OpaqueSize text _ -> pretty text

-- | A summary of the dimensions of a tensor in a resource's type.
data DimsSummary
  = -- | The number of dimensions is known.
    KnownDims [SizeSummary]
  | -- | The dimensions are some other expression, given in its printed form,
    -- along with the names of the parameters whose values it depends on.
    OpaqueDims Text [Name]
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, FromJSON)

instance ToJSON DimsSummary where
  toJSON = genericToJSON jsonOptions

--------------------------------------------------------------------------------
-- Parameters

-- | The types that a parameter may have, where `nat` is the representation of
-- the size of an index type.
data ParameterType nat
  = ParameterBoolType
  | ParameterRealType
  | ParameterNatType
  | ParameterIndexType nat
  deriving stock (Show, Generic, Functor, Foldable, Traversable)

instance (ToJSON nat) => ToJSON (ParameterType nat) where
  toJSON = genericToJSON jsonOptions

--------------------------------------------------------------------------------
-- Dataset

-- | The types of the individual values stored in the files of a dataset, i.e.
-- without any containers that they are nested within, where `nat` is the
-- representation of the size of a single dimension and `dims` the
-- representation of the dimensions of a tensor. The only records are tensor
-- records, as the fields of the others may have different types.
data DatasetType nat dims
  = DatasetTensorType (DatasetElementType nat) dims
  | DatasetRecordType Identifier [(Name, DatasetType nat dims)]
  | DatasetElementType (DatasetElementType nat)
  deriving stock (Show, Generic)

instance (ToJSON nat, ToJSON dims) => ToJSON (DatasetType nat dims) where
  toJSON = genericToJSON jsonOptions

traverseDatasetType ::
  (Applicative f) =>
  (nat1 -> f nat2) ->
  (dims1 -> f dims2) ->
  DatasetType nat1 dims1 ->
  f (DatasetType nat2 dims2)
traverseDatasetType f g = \case
  DatasetTensorType tElem dims -> DatasetTensorType <$> traverse f tElem <*> g dims
  DatasetRecordType ident fields -> DatasetRecordType ident <$> traverse (traverse (traverseDatasetType f g)) fields
  DatasetElementType tElem -> DatasetElementType <$> traverse f tElem

-- | How the values of a dataset are divided between files. This follows the
-- structure of the dataset's type, with a file at each of the leaves, where
-- `file` is the representation of each of the files. Each file contains the
-- values at that leaf for every element of the containers above it.
data DatasetLayout nat file
  = DatasetVectorType (DatasetLayout nat file) nat
  | DatasetListType (DatasetLayout nat file)
  | -- | A record that is not a tensor record. As the fields may have different
    -- types, each is provided separately.
    DatasetFilePerField Identifier (NonEmpty (Name, DatasetLayout nat file))
  | DatasetSingleFile file
  deriving stock (Show, Generic, Functor, Foldable, Traversable)

-- | The leaves are represented by the files themselves.
instance (ToJSON nat, ToJSON file) => ToJSON (DatasetLayout nat file) where
  toJSON layout = case layout of
    DatasetVectorType {} -> genericToJSON jsonOptions layout
    DatasetListType {} -> genericToJSON jsonOptions layout
    DatasetFilePerField {} -> genericToJSON jsonOptions layout
    DatasetSingleFile file -> toJSON file

traverseDatasetLayout ::
  (Applicative f) =>
  (nat1 -> f nat2) ->
  (file1 -> f file2) ->
  DatasetLayout nat1 file1 ->
  f (DatasetLayout nat2 file2)
traverseDatasetLayout f g = \case
  DatasetVectorType elements size -> DatasetVectorType <$> traverseDatasetLayout f g elements <*> f size
  DatasetListType elements -> DatasetListType <$> traverseDatasetLayout f g elements
  DatasetFilePerField ident fields -> DatasetFilePerField ident <$> traverse (traverse (traverseDatasetLayout f g)) fields
  DatasetSingleFile file -> DatasetSingleFile <$> g file

-- | One of the files that a dataset is divided between.
data DatasetFile nat dims = DatasetFile
  { -- | The name that the file is provided under, e.g. `trainingData.image` for
    -- the field `image` of the records in the dataset `trainingData`.
    fileName :: Name,
    -- | The sizes of the containers that the values are nested within, outermost
    -- first, which are `Nothing` for lists. These are the first dimensions of
    -- the file.
    containerSizes :: [Maybe nat],
    -- | The type of each of the values.
    valueType :: DatasetType nat dims
  }

-- | The layout of the files that need to be provided for the dataset with the
-- provided name.
datasetFileLayout ::
  Name ->
  DatasetLayout nat (DatasetType nat dims) ->
  DatasetLayout nat (DatasetFile nat dims)
datasetFileLayout = go []
  where
    go sizes name = \case
      DatasetVectorType elements size -> DatasetVectorType (go (sizes <> [Just size]) name elements) size
      DatasetListType elements -> DatasetListType (go (sizes <> [Nothing]) name elements)
      DatasetFilePerField ident fields -> do
        let goField (field, layout) = (field, go sizes (name <> "." <> field) layout)
        DatasetFilePerField ident (fmap goField fields)
      DatasetSingleFile typ -> DatasetSingleFile (DatasetFile name sizes typ)

data DatasetElementType nat
  = DatasetRealType
  | DatasetNatType
  | DatasetIndexType nat
  deriving stock (Show, Generic, Functor, Foldable, Traversable)

instance (ToJSON nat) => ToJSON (DatasetElementType nat) where
  toJSON = genericToJSON jsonOptions

--------------------------------------------------------------------------------
-- Networks

type NetworkName = Name

-- | The type of a network, where `dims` is the representation of the shapes
-- of its input and output tensors.
data NetworkType dims = NetworkType
  { networkInputType :: NetworkIOType dims,
    networkOutputType :: NetworkIOType dims
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

instance (FromJSON dims) => FromJSON (NetworkType dims)

instance (ToJSON dims) => ToJSON (NetworkType dims) where
  toJSON = genericToJSON jsonOptions

instance (Pretty dims) => Pretty (NetworkType dims) where
  pretty (NetworkType input output) =
    pretty input <+> "->" <+> pretty output

type NetworkIOType dims = IOModality (TensorRepresentation NetworkBaseType dims)

-- | The inputs or outputs of a network. A uni-modal network has a single
-- input or output tensor, whereas a multi-modal network has several named
-- input or output tensors, given in the order of the network's inputs.
-- The inputs (or outputs) of a multi-modal network are represented in the
-- specification by a record, whose identifier is stored, with a field for each
-- of the tensors.
data IOModality a
  = UniModal a
  | MultiModal Identifier [(Name, a)]
  deriving stock (Eq, Ord, Show, Generic, Functor, Foldable, Traversable)
  deriving anyclass (NFData, ToJSON, FromJSON)

instance (Pretty a) => Pretty (IOModality a) where
  pretty (UniModal e) = pretty e
  pretty (MultiModal ident es) =
    "Record"
      <+> pretty ident
      <+> ":"
      <> line
      <> prettyMapEntries (bimap pretty pretty <$> es)

isMultiModal :: IOModality a -> Bool
isMultiModal = \case
  UniModal {} -> False
  MultiModal {} -> True

-- | The components of the inputs (or outputs) of a network, in order, along
-- with the name of the corresponding field if the network is multi-modal.
modalityComponents :: IOModality a -> [(Maybe Name, a)]
modalityComponents = \case
  UniModal a -> [(Nothing, a)]
  MultiModal _ as -> [(Just field, a) | (field, a) <- as]

-- | Pairs up the corresponding components of two values with the same modality.
zipModalities :: IOModality a -> IOModality b -> IOModality (a, b)
zipModalities x y = case (x, y) of
  (UniModal a, UniModal b) -> UniModal (a, b)
  (MultiModal ident1 as, MultiModal ident2 bs)
    | ident1 == ident2 && fmap fst as == fmap fst bs ->
        MultiModal ident1 (zipWith (\(n, a) (_, b) -> (n, (a, b))) as bs)
  _ -> developerError "Attempted to zip values with different modalities"

data NetworkTensorType = NetworkTensorType
  { baseType :: NetworkBaseType,
    dimensions :: TensorShape
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, ToJSON, FromJSON)

data NetworkRecordType = NetworkRecordType
  { baseRecordType :: NetworkBaseType,
    recordTypeIdent :: Identifier,
    recordDims :: TensorShape, -- The dimensions of the tensor equivalent of the record
    recordFields :: [Name]
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, ToJSON, FromJSON)

data NetworkIOBase
  = TensorIOType NetworkTensorType
  | RecordIOType NetworkRecordType
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, ToJSON, FromJSON)

data NetworkBaseType
  = NetworkRatType
  deriving stock (Eq, Ord, Enum, Show, Generic)
  deriving anyclass (NFData, ToJSON, FromJSON)

instance Pretty NetworkBaseType where
  pretty = \case
    NetworkRatType -> pretty RatType
