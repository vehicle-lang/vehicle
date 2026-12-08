module Vehicle.Compile.Resource where

import Control.DeepSeq (NFData)
import Data.Aeson (ToJSON (..), genericToJSON)
import Data.Aeson.Types (FromJSON)
import Data.Bifunctor (Bifunctor (..))
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Generics
import Prettyprinter
import Vehicle.Data.Builtin.Core (BuiltinType (..))
import Vehicle.Data.Tensor (HasShape (..), TensorIndex, TensorIndices, TensorShape)
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Tensor representation

data TensorRepresentation elementType
  = PlainTensor elementType TensorShape
  | RecordTensor Identifier (NonEmpty (Name, TensorRepresentation elementType))
  deriving stock (Eq, Ord, Show, Generic, Functor)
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

data TensorSliceOp
  = TensorLookup Int
  | RecordLookup Name
  deriving stock (Eq, Ord, Show)

instance Pretty TensorSliceOp where
  pretty = \case
    TensorLookup index -> " !" <+> pretty index
    RecordLookup name -> "." <> pretty name

-- | A path into a tensor, with the outermost slice operation first.
newtype TensorSlicePath = TensorSlicePath [TensorSliceOp]
  deriving stock (Eq, Ord, Show)

instance Pretty TensorSlicePath where
  pretty (TensorSlicePath ops) = mconcat (fmap pretty ops)

-- | Extends a slice path with a further slice operation.
extendSlicePath :: TensorSlicePath -> TensorSliceOp -> TensorSlicePath
extendSlicePath (TensorSlicePath ops) op = TensorSlicePath (ops <> [op])

-- | The immediate sub-slices of a value with the given representation, each
-- paired with the slice operation that selects it, in the order in which they
-- are stacked in the underlying tensor. Returns `Nothing` for a scalar.
sliceChildren :: TensorRepresentation a -> Maybe [(TensorSliceOp, TensorRepresentation a)]
sliceChildren = \case
  PlainTensor _ [] -> Nothing
  PlainTensor t (d : ds) -> Just [(TensorLookup i, PlainTensor t ds) | i <- [0 .. d - 1]]
  RecordTensor _ fields -> Just [(RecordLookup name, rep) | (name, rep) <- NonEmpty.toList fields]

-- | Applies a single slice operation to a value with the given representation,
-- returning the index of the slice in the underlying tensor and the
-- representation of the slice.
lookupSliceOp :: TensorRepresentation a -> TensorSliceOp -> (TensorIndex, TensorRepresentation a)
lookupSliceOp rep op = case (rep, op) of
  (PlainTensor t (d : ds), TensorLookup i)
    | 0 <= i && i < d -> (i, PlainTensor t ds)
  (RecordTensor _ fields, RecordLookup name)
    | (i, (_, fieldRep)) : _ <- filter ((== name) . fst . snd) (zip [0 ..] (NonEmpty.toList fields)) -> (i, fieldRep)
  _ -> developerError $ "Slice operation" <+> quotePretty op <+> "is not valid for a value of shape" <+> pretty (shapeOf rep)

-- | Converts a slice path into the indices into the underlying tensor.
slicePathToIndices :: TensorRepresentation a -> TensorSlicePath -> TensorIndices
slicePathToIndices rep0 (TensorSlicePath ops0) = go rep0 ops0
  where
    go _ [] = []
    go rep (op : ops) = do
      let (i, childRep) = lookupSliceOp rep op
      i : go childRep ops

-- | The representation of the slice of a value at the given path.
sliceRepresentation :: TensorRepresentation a -> TensorSlicePath -> TensorRepresentation a
sliceRepresentation rep (TensorSlicePath ops) = foldl (\r op -> snd (lookupSliceOp r op)) rep ops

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
