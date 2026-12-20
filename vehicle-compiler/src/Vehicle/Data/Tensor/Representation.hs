-- | The representation of values of tensor-like types (tensors and `@tensor`
-- records) as tensors, along with operations for describing slices of them.
--
-- This lives below `Vehicle.Data.Builtin.Core` in the module hierarchy so that
-- the representation can be stored in builtins (see `QuantifierDomain`).
module Vehicle.Data.Tensor.Representation
  ( TensorRepresentation (..),
    tensorOfRecords,
    TensorSliceOp (..),
    TensorSlicePath (..),
    extendSlicePath,
    sliceChildren,
    lookupSliceOp,
    slicePathToIndices,
    sliceRepresentation,
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON, ToJSON)
import Data.Bifunctor (Bifunctor (..))
import Data.Hashable (Hashable)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Serialize (Serialize)
import GHC.Generics (Generic)
import Vehicle.Data.AST.Name (Identifier, Name)
import Vehicle.Data.Tensor (HasShape (..), TensorIndex, TensorIndices, TensorShape)
import Vehicle.Prelude.Error (developerError)
import Vehicle.Prelude.Prettyprinter

--------------------------------------------------------------------------------
-- Tensor representation

-- | The representation of a tensor, or of a `@tensor` record, as a tensor whose
-- elements have type `elemType` and whose shape is described by `dims`.
-- The dimensions and elemType are type parameters to allow us to generalise
-- to scenarious where we may or may not know their value (e.g. from inferable
-- parameters). Once the shape is known then `dims` is `TensorShape`.
--
-- TODO: can the elemType just be `TensorElementType`?
data TensorRepresentation elemType dims
  = PlainTensor elemType dims
  | -- | A record that is annoated with `@tensor`
    RecordTensor Identifier (NonEmpty (Name, TensorRepresentation elemType dims))
  | -- | A tensor whose elements are `@tensor`records with the provided representation.
    TensorOfRecords dims (TensorRepresentation elemType dims)
  deriving stock (Eq, Ord, Show, Generic, Functor)
  deriving anyclass (NFData, Hashable, Serialize, ToJSON, FromJSON)

-- | The representation of a tensor of `@tensor` records with the provided
-- dimensions, which is the record itself if there are no dimensions.
tensorOfRecords :: TensorShape -> TensorRepresentation a TensorShape -> TensorRepresentation a TensorShape
tensorOfRecords dims rep
  | null dims = rep
  | otherwise = TensorOfRecords dims rep

instance Bifunctor TensorRepresentation where
  bimap f g = \case
    PlainTensor t shape -> PlainTensor (f t) (g shape)
    RecordTensor ident fields -> RecordTensor ident (fmap (fmap (bimap f g)) fields)
    TensorOfRecords dims rep -> TensorOfRecords (g dims) (bimap f g rep)

instance HasShape (TensorRepresentation elemType TensorShape) where
  shapeOf = \case
    PlainTensor _ shape -> shape
    RecordTensor _ fields -> length fields : shapeOf (snd $ NonEmpty.head fields)
    TensorOfRecords dims rep -> dims <> shapeOf rep

instance (Pretty elemType, Pretty dims) => Pretty (TensorRepresentation elemType dims) where
  pretty = \case
    PlainTensor t shape -> "Tensor" <+> pretty t <+> pretty shape
    RecordTensor ident fields ->
      "Record"
        <+> pretty ident
        <+> ":"
        <> line
        <> prettyMapEntries (bimap pretty pretty <$> NonEmpty.toList fields)
    TensorOfRecords dims rep ->
      "Tensor" <+> pretty dims <+> "of" <> line <> indent 2 (pretty rep)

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
sliceChildren :: TensorRepresentation a TensorShape -> Maybe [(TensorSliceOp, TensorRepresentation a TensorShape)]
sliceChildren = \case
  PlainTensor _ [] -> Nothing
  PlainTensor t (d : ds) -> Just [(TensorLookup i, PlainTensor t ds) | i <- [0 .. d - 1]]
  RecordTensor _ fields -> Just [(RecordLookup name, rep) | (name, rep) <- NonEmpty.toList fields]
  TensorOfRecords [] rep -> sliceChildren rep
  TensorOfRecords (d : ds) rep -> Just [(TensorLookup i, tensorOfRecords ds rep) | i <- [0 .. d - 1]]

-- | Applies a single slice operation to a value with the given representation,
-- returning the index of the slice in the underlying tensor and the
-- representation of the slice.
lookupSliceOp :: TensorRepresentation a TensorShape -> TensorSliceOp -> (TensorIndex, TensorRepresentation a TensorShape)
lookupSliceOp rep op = case (rep, op) of
  (PlainTensor t (d : ds), TensorLookup i)
    | 0 <= i && i < d -> (i, PlainTensor t ds)
  (RecordTensor _ fields, RecordLookup name)
    | (i, (_, fieldRep)) : _ <- filter ((== name) . fst . snd) (zip [0 ..] (NonEmpty.toList fields)) -> (i, fieldRep)
  (TensorOfRecords (d : ds) recordRep, TensorLookup i)
    | 0 <= i && i < d -> (i, tensorOfRecords ds recordRep)
  (TensorOfRecords [] recordRep, _) -> lookupSliceOp recordRep op
  _ -> developerError $ "Slice operation" <+> quotePretty op <+> "is not valid for a value of shape" <+> pretty (shapeOf rep)

-- | Converts a slice path into the indices into the underlying tensor.
slicePathToIndices :: TensorRepresentation a TensorShape -> TensorSlicePath -> TensorIndices
slicePathToIndices rep0 (TensorSlicePath ops0) = go rep0 ops0
  where
    go _ [] = []
    go rep (op : ops) = do
      let (i, childRep) = lookupSliceOp rep op
      i : go childRep ops

-- | The representation of the slice of a value at the given path.
sliceRepresentation :: TensorRepresentation a TensorShape -> TensorSlicePath -> TensorRepresentation a TensorShape
sliceRepresentation rep (TensorSlicePath ops) = foldl (\r op -> snd (lookupSliceOp r op)) rep ops
