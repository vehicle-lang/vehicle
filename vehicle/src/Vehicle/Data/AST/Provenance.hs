{-# LANGUAGE DefaultSignatures #-}

module Vehicle.Data.AST.Provenance
  ( Provenance (..),
    tkProvenance,
    noProvenance,
    HasProvenance (..),
    ProvenanceTraversable (..),
    GHasProvenances (..),
    mapProvenances,
    expandProvenance,
    fillInProvenance,
    Position (..),
    Range (..),
    isInSameFile,
    zeroBasedToOneBased,
    oneBasedToZeroBased,
  )
where

import Control.DeepSeq (NFData (..))
import Data.Aeson.Types (KeyValue ((.=)), Options (..), ToJSON (..), defaultOptions, genericToJSON, object)
import Data.Functor.Identity (Identity (..))
import Data.Hashable (Hashable (..))
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Serialize (Serialize)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import GHC.Generics (Generic (..), K1 (..), M1 (..), U1 (..), V1, (:*:) (..), (:+:) (..))
import Prettyprinter (Pretty (..), squotes, (<+>))
import System.FilePath (takeFileName)
import Vehicle.Data.AST.Name (Identifier, ModulePath)
import Vehicle.Prelude.Misc (unzipF)
import Vehicle.Syntax.Token

--------------------------------------------------------------------------------
-- Position

-- | A position in the source file is represented by a line number and a column
--  number.
--
--  Note we don't use the names `line` and `column` as they clash with the
--  `Prettyprinter` library.
data Position = Position
  { posLine :: Int,
    posColumn :: Int
  }
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (Serialize)

instance ToJSON Position where
  toJSON =
    genericToJSON $
      defaultOptions
        { tagSingleConstructors = True
        }

instance Show Position where
  show (Position l c) = show (l, c)

instance Pretty Position where
  pretty (Position l c) = "Line" <+> pretty l <+> "Column" <+> pretty c

-- | Get the starting position of a token.
tkPosition :: (IsToken a) => a -> Position
tkPosition t = let (l, c) = tkLocation t in Position l c

alterColumn :: (Int -> Int) -> Position -> Position
alterColumn f (Position l c) = Position l (f c)

zeroBasedToOneBased :: Position -> Position
zeroBasedToOneBased (Position l c) = Position (l + 1) (c + 1)

oneBasedToZeroBased :: Position -> Position
oneBasedToZeroBased (Position l c) = Position (l - 1) (c - 1)

--------------------------------------------------------------------------------
-- Position ranges

-- All the code in this section relies on the assumption that we only use
-- inclusive span ranges in our code.

data Range = Range
  { start :: Position,
    end :: Position
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (Serialize)

instance Ord Range where
  Range s1 e1 <= Range s2 e2 = s1 < s2 || (s1 == s2 && e1 <= e2)

instance Semigroup Range where
  Range b1 _ <> Range _ b2 = Range b1 b2

instance Monoid Range where
  mempty = Range (Position 0 0) (Position 0 0)

instance Pretty Range where
  pretty (Range p1 p2) =
    if posLine p1 == posLine p2
      then
        "Line"
          <+> pretty (posLine p1)
          <> ","
          <+> "Columns"
          <+> pretty (posColumn p1)
          <> "-"
          <> pretty (posColumn p2)
      else pretty p1 <+> "-" <+> pretty p2

expandRange :: (Int, Int) -> Range -> Range
expandRange (l, r) (Range {..}) =
  Range (alterColumn (\x -> x - l) start) (alterColumn (+ r) end)

--------------------------------------------------------------------------------
-- Provenance

data Provenance = Provenance
  { range :: Range,
    file :: FilePath
  }
  deriving stock (Generic)
  deriving anyclass (Serialize)

instance ToJSON Provenance where
  toJSON (Provenance (Range start end) _) =
    object
      [ "tag" .= toJSON @String "Provenance",
        "contents" .= toJSON @[Int] [posLine start, posColumn start, posLine end, posColumn end]
      ]

noProvenance :: Provenance
noProvenance = Provenance mempty "unknown"

instance Show Provenance where
  show = const ""

instance NFData Provenance where
  rnf _ = ()

instance Eq Provenance where
  _x == _y = True

instance Ord Provenance where
  _x <= _y = True

instance Hashable Provenance where
  hashWithSalt s _p = s

instance Pretty Provenance where
  pretty (Provenance origin file) = "file" <+> squotes (pretty (takeFileName file)) <+> "at" <+> pretty origin

instance Semigroup Provenance where
  Provenance origin1 owner1 <> Provenance origin2 _owner2 =
    Provenance (origin1 <> origin2) owner1

instance Monoid Provenance where
  mempty = noProvenance

-- | Get the provenance for a single token.
tkProvenance :: (IsToken a) => a -> FilePath -> Provenance
tkProvenance tk = Provenance (Range start end)
  where
    start = tkPosition tk
    end = Position (posLine start) (posColumn start + tkLength tk)

fillInProvenance :: NonEmpty Provenance -> Provenance
fillInProvenance provenances = do
  let (starts, ends) = unzipF (fmap getPositions provenances)
  let start = minimum starts
  let end = maximum ends
  Provenance (Range start end) (file $ NonEmpty.head provenances)
  where
    getPositions :: Provenance -> (Position, Position)
    getPositions (Provenance (Range start end) _) = (start, end)

expandProvenance :: (Int, Int) -> Provenance -> Provenance
expandProvenance w (Provenance range o) = Provenance (expandRange w range) o

isInSameFile :: Provenance -> Provenance -> Bool
isInSameFile p1 p2 = file p1 == file p2

--------------------------------------------------------------------------------
-- Type-classes

-- | Type class for types which have provenance information
class HasProvenance a where
  provenanceOf :: a -> Provenance

instance HasProvenance Provenance where
  provenanceOf = id

instance (HasProvenance a) => HasProvenance [a] where
  provenanceOf = foldMap provenanceOf

instance (HasProvenance a) => HasProvenance (NonEmpty a) where
  provenanceOf = foldMap provenanceOf

instance (HasProvenance a) => HasProvenance (a, b) where
  provenanceOf = provenanceOf . fst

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
  gtraverseProvenances _ v = pure v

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
