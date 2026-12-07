{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Vehicle.Data.Variable.Bound.Level
  ( module Core,
    TensorVariableLike (..),
    TensorVariable (..),
    UserTensorVariable (..),
    NetworkInputTensorVariable (..),
    NetworkOutputTensorVariable (..),
    SliceVariable (..),
    UserSliceVariable (..),
    NetworkIOVariable (..),
    NetworkIOElementVariable (..),
    SliceVariableLike (..),
    -- Nested variables
    NestedSliceVariable (..),
    childVariablesOf,
    childVariablesOfNonZeroRank,
    elementVariablesOf,
    numberOfSliceVariablesIn,
    uniModalRep,
    childSlicesOf,
    findSliceRepresentation,
    findSlicePath,
  )
where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON, FromJSONKey, ToJSON (..), ToJSONKey, genericToJSON)
import Data.Coerce
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Generics (Generic)
import Vehicle.Compile.Resource (NetworkModality (..), TensorRepresentation (..), TensorSliceOp (..), TensorSlicePath (..), sliceChildren)
import Vehicle.Data.Tensor
import Vehicle.Data.Variable.Bound.Level.Core as Core
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Slice variables

-- | Variables that represent a particular row-wise slice of a tensor.
-- e.g. given a 2x2 tensor = [[a,b],[c,d]] then there are seven possible
-- slice variables:
--
--   * v1 = [[a,b],[c,d]]
--   * v2 = [a,b]
--   * v3 = a
--   * v4 = b
--   * v5 = [c,d]
--   * v6 = c
--   * v7 = d
newtype SliceVariable = SliceVariable Lv
  deriving stock (Show, Eq, Ord, Generic)
  deriving newtype (Enum)
  deriving anyclass (NFData, ToJSON, ToJSONKey, FromJSON, FromJSONKey)

class (VariableLike variable) => SliceVariableLike variable where
  toSliceVar :: variable -> SliceVariable

instance SliceVariableLike SliceVariable where
  toSliceVar = coerce

instance VariableLike SliceVariable where
  toLv = coerce

--------------------------------------------------------------------------------
-- Tensor variables

-- | Variables that represent a whole tensor, rather than an individual slice.
newtype TensorVariable = TensorVariable SliceVariable
  deriving stock (Eq, Ord, Show)

instance VariableLike TensorVariable where
  toLv = coerce

instance SliceVariableLike TensorVariable where
  toSliceVar = coerce

class (SliceVariableLike variable) => TensorVariableLike variable where
  toTensorVar :: variable -> TensorVariable

instance TensorVariableLike TensorVariable where
  toTensorVar = id

--------------------------------------------------------------------------------
-- User Variables

-- | SliceVariables introduced by the user via a quantifier.
newtype UserSliceVariable = UserSliceVariable Lv
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (NFData, ToJSON, ToJSONKey, FromJSON, FromJSONKey)

instance VariableLike UserSliceVariable where
  toLv = coerce

instance SliceVariableLike UserSliceVariable where
  toSliceVar = coerce

--------------------------------------------------------------------------------
-- UserTensorVariables

-- | TensorVariables introduced by the user via a quantifier.
newtype UserTensorVariable = UserTensorVariable TensorVariable
  deriving stock (Eq, Ord)

instance VariableLike UserTensorVariable where
  toLv = coerce

instance SliceVariableLike UserTensorVariable where
  toSliceVar = coerce

instance TensorVariableLike UserTensorVariable where
  toTensorVar = coerce

--------------------------------------------------------------------------------
-- NetworkInputTensorVariable

-- | Variables introduced by the compiler that represent a tensor which is used
-- to represent the input to a neural network.
newtype NetworkInputTensorVariable = NetworkInputTensorVariable TensorVariable
  deriving stock (Eq, Ord, Show)

instance VariableLike NetworkInputTensorVariable where
  toLv = coerce

instance TensorVariableLike NetworkInputTensorVariable where
  toTensorVar = coerce

instance SliceVariableLike NetworkInputTensorVariable where
  toSliceVar = coerce

--------------------------------------------------------------------------------
-- NetworkOutputTensorVariable

-- | Variables introduced by the compiler that represent a tensor which is used
-- to represent the output of a neural network.
newtype NetworkOutputTensorVariable = NetworkOutputTensorVariable Lv
  deriving stock (Eq, Ord)

instance VariableLike NetworkOutputTensorVariable where
  toLv = coerce

instance TensorVariableLike NetworkOutputTensorVariable where
  toTensorVar = coerce

instance SliceVariableLike NetworkOutputTensorVariable where
  toSliceVar = coerce

-- | Tensor variables that represent quantities used as the direct
-- inputs and outputs of a network application.
-- They are introduced by the compiler.
-- For example,
--
--   @network f : Tensor Rat [1] -> Tensor Rat [2]
--
--   ... f <e> ...
--
-- gets mapped to the five variables
--
--   x = [x_0]
--   y = [y_0, y_1]
newtype NetworkIOVariable = NetworkIOVariable Lv
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (NFData, ToJSON, FromJSON)

instance VariableLike NetworkIOVariable where
  toLv = coerce

instance SliceVariableLike NetworkIOVariable where
  toSliceVar = coerce

--------------------------------------------------------------------------------
-- Element variables

newtype NetworkIOElementVariable = NetworkIOElementVariable Lv
  deriving stock (Ord, Eq, Generic)
  deriving anyclass (NFData, ToJSON, FromJSON)

instance VariableLike NetworkIOElementVariable where
  toLv = coerce

instance SliceVariableLike NetworkIOElementVariable where
  toSliceVar = coerce

--------------------------------------------------------------------------------
-- NestedSliceVariable

-- | This represents a pyramid, e.g. for a tensor shape of [2,2,3] the pyramid
-- will represent 19 variables:
--  - 1 variable x representing the tensor
--  - 2 variables x!0 and x!1 representing the first dimensions
--  - 4 variables x!0!0, x!0!1, x!1!0, x!1!1 represnting the second dimensions
--  - 12 variables ... representing the element dimensions
--
-- The representation also records whether the tensor is really a record (or
-- has records nested within it), so that slices can be described in terms
-- of record fields (see `findSlicePath`). Note that this does not change the
-- variables in the pyramid, as a record is stored as a tensor whose first
-- dimension is its fields.
--
-- We store it like this in order to maximise space efficiency.
data NestedSliceVariable = NestedSliceVariable
  { nestedTensorRep :: NetworkModality (TensorRepresentation ()),
    nestedStartingVariable :: SliceVariable
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (NFData, FromJSON)

instance ToJSON NestedSliceVariable where
  toJSON = genericToJSON jsonOptions

instance Pretty NestedSliceVariable where
  pretty var@(NestedSliceVariable _ l) = pretty (toLv l) <> ":" <+> pretty (shapeOf var)

instance HasShape NestedSliceVariable where
  shapeOf = shapeOf . uniModalRep

instance VariableLike NestedSliceVariable where
  toLv = toLv . nestedStartingVariable

instance SliceVariableLike NestedSliceVariable where
  toSliceVar = nestedStartingVariable

-- | The representation of a variable that is known to be uni-modal.
uniModalRep :: NestedSliceVariable -> TensorRepresentation ()
uniModalRep (NestedSliceVariable repOrReps _) = case repOrReps of
  UniModal rep -> rep
  MultiModal _reps -> error "MultiModal IO is not implemented yet"

numberOfSliceVariablesIn :: TensorShape -> Int
numberOfSliceVariablesIn shape = sum $ NonEmpty.scanl (*) 1 shape

-- | The immediate children of a variable, each along with the slice
-- operation that selects it.
childSlicesOf :: NestedSliceVariable -> Maybe [(TensorSliceOp, NestedSliceVariable)]
childSlicesOf var = do
  children <- sliceChildren (uniModalRep var)
  let childStartingVars = scanl (+) (toLv var + 1) [Lv (numberOfSliceVariablesIn (shapeOf rep)) | (_, rep) <- children]
  return [(op, NestedSliceVariable (UniModal rep) (SliceVariable lv)) | ((op, rep), lv) <- zip children childStartingVars]

childVariablesOf :: NestedSliceVariable -> Maybe [NestedSliceVariable]
childVariablesOf = fmap (fmap snd) . childSlicesOf

-- | Returns the child variables of a variable that is known to have a
-- non-zero rank.
childVariablesOfNonZeroRank :: NestedSliceVariable -> [NestedSliceVariable]
childVariablesOfNonZeroRank var = case childVariablesOf var of
  Just childVars -> childVars
  Nothing -> developerError "Expected a variable with non-zero rank"

elementVariablesOf :: NestedSliceVariable -> [(NetworkIOElementVariable, TensorIndices)]
elementVariablesOf = go mempty
  where
    go :: TensorIndices -> NestedSliceVariable -> [(NetworkIOElementVariable, TensorIndices)]
    go indices var = case childVariablesOf var of
      Nothing -> [(coerce (nestedStartingVariable var), reverse indices)]
      Just childVars -> concatMap (\(v, index) -> go (index : indices) v) $ zip childVars [0 ..]

-- | Walks down from the provided parent variable to the provided slice
-- variable, returning the variable for the slice along with the slice
-- operations taken.
findSlice ::
  (SliceVariableLike variable) =>
  NestedSliceVariable ->
  variable ->
  (NestedSliceVariable, [TensorSliceOp])
findSlice parentVar var = go [] (uniModalRep parentVar) (toLv parentVar)
  where
    target = toLv var

    go steps rep start
      | start == target = (NestedSliceVariable (UniModal rep) (SliceVariable start), reverse steps)
      | otherwise = case rep of
          PlainTensor t (_d : ds) -> do
            let subSize = numberOfSliceVariablesIn ds
            let index = (unLv (target - start) - 1) `div` subSize
            go (TensorLookup index : steps) (PlainTensor t ds) (start + 1 + Lv (subSize * index))
          RecordTensor _ fields -> do
            -- The field whose pyramid contains the target is the last one
            -- that starts at or before it.
            let fieldSizes = [Lv (numberOfSliceVariablesIn (shapeOf fieldRep)) | (_, fieldRep) <- NonEmpty.toList fields]
            let fieldStarts = scanl (+) (start + 1) fieldSizes
            let candidates = takeWhile (\(_, fieldStart) -> fieldStart <= target) (zip (NonEmpty.toList fields) fieldStarts)
            case reverse candidates of
              ((name, fieldRep), fieldStart) : _ -> go (RecordLookup name : steps) fieldRep fieldStart
              [] -> developerError "Malformed slice variable"
          PlainTensor _ [] -> developerError "Malformed slice variable"

-- | Returns the representation of the provided slice variable
findSliceRepresentation :: NestedSliceVariable -> SliceVariable -> NetworkModality (TensorRepresentation ())
findSliceRepresentation parentVar var = nestedTensorRep $ fst $ findSlice parentVar var

-- | Returns the path from the provided parent variable to the provided slice variable
findSlicePath :: (SliceVariableLike variable) => NestedSliceVariable -> variable -> TensorSlicePath
findSlicePath parentVar var = TensorSlicePath $ snd $ findSlice parentVar var
