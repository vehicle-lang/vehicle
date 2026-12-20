{-# LANGUAGE DefaultSignatures #-}

module Vehicle.Data.AST.Provenance.Traversable
  ( ProvenanceTraversable (..),
    mapProvenances,
  )
where

import Data.Functor.Identity (Identity (..))
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Void (Void, absurd)
import GHC.Generics (Generic (..), K1 (..), M1 (..), U1 (..), V1, (:*:) (..), (:+:) (..))
import Vehicle.Data.AST.Name (Identifier, ModulePath)
import Vehicle.Data.AST.Provenance

--------------------------------------------------------------------------------
-- Traversing all provenances

-- | Type class for types which contain provenance information that can be
-- traversed, e.g. to change the file of every provenance in a module.
-- For most types, derive an instance with `deriving anyclass`.
class ProvenanceTraversable a where
  traverseProvenances :: (Applicative f) => (Provenance -> f Provenance) -> a -> f a
  default traverseProvenances ::
    (Generic a, GHasProvenances (Rep a), Applicative f) =>
    (Provenance -> f Provenance) ->
    a ->
    f a
  traverseProvenances f x = to <$> gtraverseProvenances f (from x)

mapProvenances :: (ProvenanceTraversable a) => (Provenance -> Provenance) -> a -> a
mapProvenances f = runIdentity . traverseProvenances (Identity . f)

instance ProvenanceTraversable Provenance where
  traverseProvenances f = f

-- Types that never contain provenance

instance ProvenanceTraversable Bool where
  traverseProvenances _ = pure

instance ProvenanceTraversable Int where
  traverseProvenances _ = pure

instance ProvenanceTraversable Text where
  traverseProvenances _ = pure

instance ProvenanceTraversable ModulePath where
  traverseProvenances _ = pure

instance ProvenanceTraversable Identifier where
  traverseProvenances _ = pure

instance ProvenanceTraversable Void where
  traverseProvenances _ = absurd

instance ProvenanceTraversable () where
  traverseProvenances _ = pure

-- Containers

instance (ProvenanceTraversable a) => ProvenanceTraversable (Maybe a) where
  traverseProvenances f = traverse (traverseProvenances f)

instance (ProvenanceTraversable a) => ProvenanceTraversable [a] where
  traverseProvenances f = traverse (traverseProvenances f)

instance (ProvenanceTraversable a) => ProvenanceTraversable (NonEmpty a) where
  traverseProvenances f = traverse (traverseProvenances f)

instance (ProvenanceTraversable a, ProvenanceTraversable b) => ProvenanceTraversable (Either a b) where
  traverseProvenances f = either (fmap Left . traverseProvenances f) (fmap Right . traverseProvenances f)

instance (ProvenanceTraversable a, ProvenanceTraversable b) => ProvenanceTraversable (a, b) where
  traverseProvenances f (a, b) = (,) <$> traverseProvenances f a <*> traverseProvenances f b

-- The `Map` and `Set` instances also traverse the keys and elements. They
-- assume that the traversal does not change their order. This is true for
-- all keys at the moment, because the `Ord` instance of `Provenance` ignores
-- its contents.

instance (ProvenanceTraversable k, ProvenanceTraversable v) => ProvenanceTraversable (Map k v) where
  traverseProvenances f m =
    Map.fromDistinctAscList <$> traverse (traverseProvenances f) (Map.toAscList m)

instance (ProvenanceTraversable a) => ProvenanceTraversable (Set a) where
  traverseProvenances f s =
    Set.fromDistinctAscList <$> traverse (traverseProvenances f) (Set.toAscList s)

-- | Generic implementation of `ProvenanceTraversable`.
class GHasProvenances rep where
  gtraverseProvenances :: (Applicative f) => (Provenance -> f Provenance) -> rep x -> f (rep x)

instance GHasProvenances V1 where
  gtraverseProvenances _ = pure

instance GHasProvenances U1 where
  gtraverseProvenances _ = pure

instance (GHasProvenances a, GHasProvenances b) => GHasProvenances (a :*: b) where
  gtraverseProvenances f (a :*: b) = (:*:) <$> gtraverseProvenances f a <*> gtraverseProvenances f b

instance (GHasProvenances a, GHasProvenances b) => GHasProvenances (a :+: b) where
  gtraverseProvenances f = \case
    L1 a -> L1 <$> gtraverseProvenances f a
    R1 b -> R1 <$> gtraverseProvenances f b

instance (GHasProvenances a) => GHasProvenances (M1 i c a) where
  gtraverseProvenances f (M1 a) = M1 <$> gtraverseProvenances f a

instance (ProvenanceTraversable c) => GHasProvenances (K1 i c) where
  gtraverseProvenances f (K1 c) = K1 <$> traverseProvenances f c
