module Vehicle.Compile.Resource where

import Control.DeepSeq (NFData)
import Data.Aeson (ToJSON)
import Data.Aeson.Types (FromJSON)
import Data.Bifunctor (Bifunctor (..))
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Generics
import Prettyprinter
import Vehicle.Data.Builtin.Core (BuiltinType (..))
import Vehicle.Data.Tensor (HasShape (..), TensorShape)
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Tensor representation

data TensorRepresentation elementType
  = PlainTensor elementType TensorShape
  | RecordTensor Identifier (NonEmpty (Name, TensorRepresentation elementType))
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, ToJSON, FromJSON)

instance HasShape (TensorRepresentation elementType) where
  shapeOf = \case
    PlainTensor _ shape -> shape
    RecordTensor _ fields -> length fields : shapeOf (snd $ NonEmpty.head fields)

instance (Pretty elementType) => Pretty (TensorRepresentation elementType) where
  pretty = \case
    PlainTensor t shape -> "Tensor" <+> pretty t <+> pretty shape
    RecordTensor ident fields ->
      "Record"
        <+> pretty ident
        <+> ":"
        <> line
        <> prettyMapEntries (bimap pretty pretty <$> NonEmpty.toList fields)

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
  deriving anyclass (NFData, ToJSON, FromJSON)

instance Pretty NetworkType where
  pretty (NetworkType input output) =
    pretty input <+> "->" <+> pretty output

type NetworkIOType = NetworkModality (TensorRepresentation NetworkBaseType)

data NetworkModality a
  = UniModal a
  | MultiModal [(Name, a)]
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, ToJSON, FromJSON)

instance (Pretty a) => Pretty (NetworkModality a) where
  pretty (UniModal e) = pretty e
  pretty (MultiModal es) = pretty es

instance Functor NetworkModality where
  fmap f (UniModal a) = UniModal (f a)
  fmap f (MultiModal as) = MultiModal (fmap applyRight as)
    where
      applyRight (a, b) = (a, f b)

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
