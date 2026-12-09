module Vehicle.Compile.Resource
  ( module Vehicle.Compile.Resource,
    module Vehicle.Data.Tensor.Representation,
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (ToJSON (..), genericToJSON)
import Data.Aeson.Types (FromJSON)
import Data.Bifunctor (Bifunctor (..))
import GHC.Generics
import Prettyprinter
import Vehicle.Data.Builtin.Core (BuiltinType (..))
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Tensor.Representation
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Parameters

data ParameterType sizeType
  = ParameterBoolType
  | ParameterRealType
  | ParameterNatType
  | ParameterIndexType sizeType

--------------------------------------------------------------------------------
-- Dataset

data DatasetType sizeType
  = DatasetVectorType (DatasetType sizeType) sizeType
  | DatasetListType (DatasetType sizeType)
  | DatasetTensorType (DatasetElementType sizeType) sizeType
  | DatasetRecordType Identifier (GenericRecordFields (DatasetType sizeType))
  | DatasetElementType (DatasetElementType sizeType)

data DatasetElementType sizeType
  = DatasetRealType
  | DatasetNatType
  | DatasetIndexType sizeType
  deriving stock (Show)

--------------------------------------------------------------------------------
-- Networks

type NetworkName = Name

data NetworkType = NetworkType
  { networkInputType :: NetworkIOType,
    networkOutputType :: NetworkIOType
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, FromJSON)

instance ToJSON NetworkType where
  toJSON = genericToJSON jsonOptions

instance Pretty NetworkType where
  pretty (NetworkType input output) =
    pretty input <+> "->" <+> pretty output

type NetworkIOType = IOModality (TensorRepresentation NetworkBaseType)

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
