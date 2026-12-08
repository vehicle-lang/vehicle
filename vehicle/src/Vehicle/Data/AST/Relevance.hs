module Vehicle.Data.AST.Relevance where

import Control.DeepSeq (NFData)
import Data.Aeson (ToJSON)
import Data.Hashable (Hashable)
import Data.Serialize (Serialize)
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..))
import Vehicle.Data.AST.Provenance.Traversable (ProvenanceTraversable)

--------------------------------------------------------------------------------
-- Data

data Relevance
  = Relevant
  | Irrelevant
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, ToJSON, Serialize, ProvenanceTraversable)

instance Semigroup Relevance where
  Relevant <> Relevant = Relevant
  _ <> _ = Irrelevant

instance Monoid Relevance where
  mempty = Relevant

instance Pretty Relevance where
  pretty = \case
    Relevant -> "relevant"
    Irrelevant -> "irrelevant"

--------------------------------------------------------------------------------
-- Type class

class HasRelevance a where
  relevanceOf :: a -> Relevance
  setRelevance :: Relevance -> a -> a

isRelevant :: (HasRelevance a) => a -> Bool
isRelevant x = relevanceOf x == Relevant

isIrrelevant :: (HasRelevance a) => a -> Bool
isIrrelevant x = relevanceOf x == Irrelevant
