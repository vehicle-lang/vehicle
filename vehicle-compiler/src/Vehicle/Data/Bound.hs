module Vehicle.Data.Bound where

import Control.DeepSeq (NFData)
import Control.Monad (mapAndUnzipM)
import Data.Aeson (FromJSON, ToJSON (..), genericToJSON)
import Data.Bifunctor (Bifunctor (..))
import Data.Foldable (foldrM)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.These (These (..))
import GHC.Generics
import Vehicle.Compile.Resource (TensorSliceOp, TensorSlicePath (..))
import Vehicle.Data.Assertion
import Vehicle.Data.Code.LinearExpr
import Vehicle.Data.Hashing ()
import Vehicle.Data.Tensor (HasShape (..), RatTensor, allTensor, zipWithTensor)
import Vehicle.Data.Variable.Bound.Context.Name.Class
import Vehicle.Data.Variable.Bound.Level
import Vehicle.Prelude.Misc (jsonOptions)

--------------------------------------------------------------------------------
-- BoundedValue

-- | A value paired with some bounds.
-- Frequently used with `printFriendly` and `printVerbose`
data BoundedValue value bounds = BoundedValue
  { boundedValue :: value,
    valueBounds :: bounds
  }
  deriving stock (Show)

instance Functor (BoundedValue value) where
  fmap f (BoundedValue var bounds) = BoundedValue var (f bounds)

instance Bifunctor BoundedValue where
  bimap f g (BoundedValue var bounds) = BoundedValue (f var) (g bounds)

type UnboundedIndices = NonEmpty (TensorSlicePath, Bool)

wholeTensorUnbounded :: UnboundedIndices
wholeTensorUnbounded = [(TensorSlicePath [], True), (TensorSlicePath [], False)]

--------------------------------------------------------------------------------
-- IsBound

class (Monad m, ConstantLike constant m) => IsBound bound constant m where
  andBound :: bound constant -> bound constant -> m (bound constant)
  boundToValue :: bound constant -> m (InequalityRelation, constant)
  valueToBound :: (InequalityRelation, constant) -> m (bound constant)

stackBounds ::
  (IsBound bound constant m) =>
  [bound constant] ->
  m (bound constant)
stackBounds bounds = do
  (rels, values) <- mapAndUnzipM boundToValue bounds
  stackedValue <- stackConstants values
  let stackedRel = foldr combineInequalityRelations NonStrict rels
  valueToBound (stackedRel, stackedValue)

unstackBounds ::
  (IsBound bound constant m) =>
  bound constant ->
  m [bound constant]
unstackBounds bound = do
  (rel, constant) <- boundToValue bound
  stackedValues <- unstackConstants constant
  traverse (\val -> valueToBound (rel, val)) stackedValues

andBoundList ::
  (IsBound bound constant m) =>
  [bound constant] ->
  m (Maybe (bound constant))
andBoundList = \case
  [] -> return Nothing
  x : xs -> Just <$> foldrM andBound x xs

--------------------------------------------------------------------------------
-- Lower bounds

-- | A single lower bound on some value
data LowerBound expr = LowerBound
  { lowerBoundRel :: InequalityRelation,
    lowerBoundValue :: expr
  }
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, FromJSON)

instance (ToJSON expr) => ToJSON (LowerBound expr) where
  toJSON = genericToJSON jsonOptions

instance (HasShape expr) => HasShape (LowerBound expr) where
  shapeOf = shapeOf . lowerBoundValue

instance (ConstantLike expr m) => IsBound LowerBound expr m where
  andBound (LowerBound r1 v1) (LowerBound r2 v2) = do
    newValue <- maxConstants v1 v2
    let newRelation = combineInequalityRelations r1 r2
    return $ LowerBound newRelation newValue

  boundToValue (LowerBound rel value) = return (rel, value)

  valueToBound = return . uncurry LowerBound

--------------------------------------------------------------------------------
-- UpperBound

-- | A single upper bound on some value
data UpperBound expr = UpperBound
  { upperBoundRel :: InequalityRelation,
    upperBoundValue :: expr
  }
  deriving stock (Show, Eq, Ord, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, FromJSON)

instance (ToJSON expr) => ToJSON (UpperBound expr) where
  toJSON = genericToJSON jsonOptions

instance (ConstantLike expr m) => IsBound UpperBound expr m where
  andBound (UpperBound r1 v1) (UpperBound r2 v2) = do
    newValue <- minConstants v1 v2
    let newRelation = combineInequalityRelations r1 r2
    return $ UpperBound newRelation newValue

  boundToValue (UpperBound rel value) = return (rel, value)

  valueToBound = return . uncurry UpperBound

--------------------------------------------------------------------------------
-- Bounds

class IsBounds bounds constant where
  emptyBounds :: bounds constant
  andBounds :: bounds constant -> bounds constant -> bounds constant

isEmptyBounds :: (Eq (bounds constant)) => (IsBounds bounds constant) => bounds constant -> Bool
isEmptyBounds bounds = bounds == emptyBounds

--------------------------------------------------------------------------------
-- SliceBounds

-- | A collection of lower and upper bounds on some particular slice of a tensor
data SliceBounds expr = SliceBounds
  { lowerBounds :: [LowerBound expr],
    upperBounds :: [UpperBound expr]
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (NFData, FromJSON)

instance (ToJSON expr) => ToJSON (SliceBounds expr) where
  toJSON = genericToJSON jsonOptions

instance IsBounds SliceBounds constant where
  emptyBounds = SliceBounds mempty mempty

  andBounds (SliceBounds lower1 upper1) (SliceBounds lower2 upper2) =
    SliceBounds (lower1 <> lower2) (upper1 <> upper2)

-------------------------------------------------------------------------------
-- Tensor bounds

-- | Partial bounds on a tensor-like value (i.e. a tensor or a record of
-- tensors), stored as the bounds on each slice of the value keyed by the path
-- to that slice. Bounds are only combined when two of them are on exactly the
-- same slice, and the structure of the value is only consulted when the bounds
-- are eliminated (see `Vehicle.Data.Bound.FourierMotzkinElimination`).
--
-- Note that as paths are ordered lexicographically, the bounds on a slice
-- immediately precede the bounds on each of its sub-slices.
newtype TensorBounds expr = TensorBounds
  { tensorSliceBounds :: Map TensorSlicePath (SliceBounds expr)
  }
  deriving stock (Show, Eq, Ord)

instance IsBounds TensorBounds expr where
  emptyBounds = TensorBounds Map.empty

  andBounds (TensorBounds bounds1) (TensorBounds bounds2) =
    TensorBounds (Map.unionWith andBounds bounds1 bounds2)

-- | Bounds on the single slice at the given path.
singletonTensorBounds :: TensorSlicePath -> SliceBounds expr -> TensorBounds expr
singletonTensorBounds path bounds = TensorBounds (Map.singleton path bounds)

-- | Splits tensor bounds into the bounds on the whole value and the bounds
-- on each of its immediate sub-slices, keyed by the slice operation that
-- selects that sub-slice.
splitTensorBounds :: TensorBounds expr -> (SliceBounds expr, Map TensorSliceOp (TensorBounds expr))
splitTensorBounds (TensorBounds bounds) = do
  let boundsOnThisSlice = Map.findWithDefault emptyBounds (TensorSlicePath []) bounds
  let boundsOnChildren =
        Map.fromListWith
          (flip (<>))
          [(op, [(TensorSlicePath ops, b)]) | (TensorSlicePath (op : ops), b) <- Map.toAscList bounds]
  (boundsOnThisSlice, TensorBounds . Map.fromAscList <$> boundsOnChildren)

--------------------------------------------------------------------------------
-- Instantiating bounds

data VariableInfo = VariableInfo
  { parentVariable :: TensorVariable,
    slicePath :: TensorSlicePath
  }

type MaybeBounds expr =
  Maybe
    ( These
        (LowerBound expr)
        (UpperBound expr)
    )

maybeBoundsToSliceBounds :: These (LowerBound expr) (UpperBound expr) -> SliceBounds expr
maybeBoundsToSliceBounds = \case
  This lower -> SliceBounds [lower] mempty
  That upper -> SliceBounds mempty [upper]
  These lower upper -> SliceBounds [lower] [upper]

tryConvertAssertionToBound ::
  (ConstantLike constant m) =>
  SliceVariable ->
  Assertion (LinearExpr SliceVariable constant) ->
  m (MaybeBounds (LinearExpr SliceVariable constant))
tryConvertAssertionToBound targetVariable (NormalisedRelation rel expr)
  | targetVariable `Set.notMember` variablesOf expr = return Nothing
  | otherwise = do
      (coeff, valueExpr) <- rearrangeExprToSolveFor targetVariable expr
      let strictness = case rel of
            OEq -> These NonStrict NonStrict
            OLt
              | coeff < 0 -> This Strict
              | otherwise -> That Strict
            OLe
              | coeff < 0 -> This NonStrict
              | otherwise -> That NonStrict

      return $ Just $ bimap (`LowerBound` valueExpr) (`UpperBound` valueExpr) strictness

tryToConvertToTensorBounds ::
  (Monad m, MonadReadableNameContext m, ConstantLike constant m, Show constant) =>
  (SliceVariable -> m (Maybe VariableInfo)) ->
  Assertion (LinearExpr SliceVariable constant) ->
  m (Maybe (TensorVariable, TensorBounds constant))
tryToConvertToTensorBounds lookupTensorVar (NormalisedRelation rel expr) = do
  case Map.toList (coefficients expr) of
    [(var, coef)] -> do
      maybeVar <- lookupTensorVar var
      case maybeVar of
        Just VariableInfo {..} -> do
          scaledBound <- scaleConstant (-(1 / coef)) (constantValue expr)
          return $ Just (parentVariable, convertToTensorBounds slicePath rel coef scaledBound)
        _ -> return Nothing
    _ -> return Nothing

convertToTensorBounds ::
  TensorSlicePath ->
  Relation ->
  Coefficient ->
  constant ->
  TensorBounds constant
convertToTensorBounds path rel coeff bound =
  singletonTensorBounds path (convertToSliceBounds rel coeff bound)

-- | Converts `c*x + b REL 0` where `bound = (-1/c)*b` into the bounds `x REL bound`.
convertToSliceBounds ::
  Relation ->
  Coefficient ->
  constant ->
  SliceBounds constant
convertToSliceBounds rel coeff bound = do
  let strictness = case rel of
        OEq -> These NonStrict NonStrict
        OLt
          | coeff < 0 -> This Strict
          | otherwise -> That Strict
        OLe
          | coeff < 0 -> This NonStrict
          | otherwise -> That NonStrict

  let maybeBounds = bimap (`LowerBound` bound) (`UpperBound` bound) strictness
  maybeBoundsToSliceBounds maybeBounds

mapSliceBounds :: (a -> b) -> SliceBounds a -> SliceBounds b
mapSliceBounds f (SliceBounds lower upper) =
  SliceBounds (fmap (fmap f) lower) (fmap (fmap f) upper)

--------------------------------------------------------------------------------
-- Domains

data Domain expr = Domain
  { lowerBound :: LowerBound expr,
    upperBound :: UpperBound expr
  }
  deriving stock (Show, Functor)

-- | Returns `False` only if the domain is definitely empty, i.e. there exists
-- some element of the tensor whose lower bound is strictly greater than its
-- upper bound.
--
-- Note that the strictness of the bounds is deliberately ignored, as the
-- strictness stored in a `Domain` is an over-approximation that is shared
-- across all elements of the tensor (see `stackBounds`). Using it here could
-- therefore cause satisfiable domains to be incorrectly marked as
-- unsatisfiable. See https://github.com/vehicle-lang/vehicle/issues/1061.
--
-- In the long run we should fix `Domain`.
isSatisfiable :: Domain RatTensor -> Bool
isSatisfiable (Domain LowerBound {..} UpperBound {..}) =
  allTensor id $ zipWithTensor (<=) lowerBoundValue upperBoundValue

isEquality :: Domain RatTensor -> Bool
isEquality (Domain LowerBound {..} UpperBound {..}) = do
  let relation = combineInequalityRelations lowerBoundRel upperBoundRel
  case relation of
    Strict -> False
    NonStrict -> allTensor id $ zipWithTensor (==) lowerBoundValue upperBoundValue
