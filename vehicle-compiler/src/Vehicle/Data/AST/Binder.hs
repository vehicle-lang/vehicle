{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE RecordWildCards #-}

module Vehicle.Data.AST.Binder where

import Control.DeepSeq (NFData)
import Data.Hashable (Hashable (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Serialize (Serialize)
import Data.Serialize.Text ()
import GHC.Generics (Generic)
import Vehicle.Data.AST.Name (HasName (..), Name)
import Vehicle.Data.AST.Provenance (HasProvenance (..), Provenance, fillInProvenance)
import Vehicle.Data.AST.Provenance.Traversable (ProvenanceTraversable)
import Vehicle.Data.AST.Relevance (HasRelevance (..), Relevance (..))
import Vehicle.Data.AST.Type
import Vehicle.Data.AST.Visibility (HasVisibility (..), Visibility (..), expandByArgVisibility)

--------------------------------------------------------------------------------
-- Binder naming forms

-- | What form the binder's name appears in the user expression
data BinderNamingForm
  = -- | Both name and type appear (e.g. {x : A})
    NameAndType Name Provenance
  | -- | Only name appears (e.g. {x})
    OnlyName Name Provenance
  | -- | Only type appears (e.g. {{HasEq A}})
    OnlyType
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance Hashable BinderNamingForm where
  -- We deliberately ignore the binder naming form when hashing
  -- in order to be agnostic to the name the user provides.
  hashWithSalt d _ = d

instance HasName BinderNamingForm (Maybe Name) where
  nameOf = \case
    NameAndType name _ -> Just name
    OnlyName name _ -> Just name
    OnlyType -> Nothing

instance HasProvenance BinderNamingForm where
  provenanceOf = \case
    NameAndType _ p -> p
    OnlyName _ p -> p
    OnlyType -> mempty

mapBindingNamingFormName :: (Name -> Name) -> BinderNamingForm -> BinderNamingForm
mapBindingNamingFormName f = \case
  NameAndType name p -> NameAndType (f name) p
  OnlyName name p -> OnlyName (f name) p
  OnlyType -> OnlyType

--------------------------------------------------------------------------------
-- Binder folding form

-- | Indicates whether the binder should be folded into the previous binder
-- (if possible).
type BinderFoldingForm = Bool

--------------------------------------------------------------------------------
-- Binder form

data BinderDisplayForm = BinderDisplayForm
  { namingForm :: BinderNamingForm,
    foldingForm :: BinderFoldingForm
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, Serialize, ProvenanceTraversable)

instance HasName BinderDisplayForm (Maybe Name) where
  nameOf = nameOf . namingForm

--------------------------------------------------------------------------------
-- Binders

-- | Binder for introducing new variables in lambda and let expressions
--
-- The binder stores the optional type annotation in order to ensure
-- reversibility during delaboration, and that as the type annotation was
-- manually provided by the user it never needs to be updated after unification
-- and type-class resolution.
data GenericBinder expr = Binder
  { -- | What form the binder should take when displayed
    binderDisplayForm :: BinderDisplayForm,
    -- | The visibility of the binder
    binderVisibility :: Visibility,
    -- | The relevancy of the binder
    binderRelevance :: Relevance,
    -- | The value associated with the bound variable.
    -- Usually (but not always) its type.
    binderValue :: expr
  }
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance (HasProvenance expr) => HasProvenance (GenericBinder expr) where
  provenanceOf Binder {..} = do
    let typeProv = provenanceOf binderValue
    let nameAndTypeProv = case namingForm binderDisplayForm of
          NameAndType _n p -> fillInProvenance (p :| [typeProv])
          OnlyName _n p -> fillInProvenance (p :| [typeProv])
          OnlyType -> typeProv
    expandByArgVisibility binderVisibility nameAndTypeProv

instance HasVisibility (GenericBinder expr) where
  visibilityOf = binderVisibility
  setVisibility r Binder {..} = Binder {binderVisibility = r, ..}

instance HasRelevance (GenericBinder expr) where
  relevanceOf = binderRelevance
  setRelevance r Binder {..} = Binder {binderRelevance = r, ..}

instance HasName (GenericBinder expr) (Maybe Name) where
  nameOf = nameOf . binderNamingForm

instance HasType (GenericBinder expr) expr where
  typeOf = binderValue

--------------------------------------------------------------------------------
-- Pattern synonyms for binders

pattern ExplicitBinder :: expr -> GenericBinder expr
pattern ExplicitBinder t <- Binder _ Explicit Relevant t

pattern ImplicitBinder :: expr -> GenericBinder expr
pattern ImplicitBinder t <- Binder _ Implicit {} Relevant t

pattern InstanceBinder :: expr -> GenericBinder expr
pattern InstanceBinder t <- Binder _ Instance {} Relevant t

pattern IrrelevantInstanceBinder :: expr -> GenericBinder expr
pattern IrrelevantInstanceBinder t <- Binder _ Instance {} Irrelevant t

--------------------------------------------------------------------------------
-- Helper functions

pairBinder :: (GenericBinder a, b) -> GenericBinder (a, b)
pairBinder (Binder u v r x, y) = Binder u v r (x, y)

unpairBinder :: GenericBinder (a, b) -> (GenericBinder a, b)
unpairBinder (Binder u v r (x, y)) = (Binder u v r x, y)

replaceBinderType ::
  expr1 ->
  GenericBinder expr2 ->
  GenericBinder expr1
replaceBinderType e = fmap (const e)

wantsToFold :: GenericBinder expr -> Bool
wantsToFold = foldingForm . binderDisplayForm

binderNamingForm :: GenericBinder expr -> BinderNamingForm
binderNamingForm = namingForm . binderDisplayForm

setBinderRelevance :: GenericBinder expr -> Relevance -> GenericBinder expr
setBinderRelevance (Binder u v _r x) r = Binder u v r x

setBinderVisibility :: GenericBinder expr -> Visibility -> GenericBinder expr
setBinderVisibility (Binder u _v r x) v = Binder u v r x

mapBinderNamingForm :: (BinderNamingForm -> BinderNamingForm) -> GenericBinder expr -> GenericBinder expr
mapBinderNamingForm f Binder {..} =
  Binder
    { binderDisplayForm =
        BinderDisplayForm
          { namingForm = f $ namingForm binderDisplayForm,
            foldingForm = foldingForm binderDisplayForm
          },
      ..
    }

mkExplicitBinder :: expr -> Maybe (Provenance, Name) -> GenericBinder expr
mkExplicitBinder typ maybeName = do
  let displayForm = case maybeName of
        Just (p, name) -> BinderDisplayForm (OnlyName name p) True
        Nothing -> BinderDisplayForm OnlyType True

  Binder displayForm Explicit Relevant typ

{-
mkImplicitBinder :: expr -> Maybe (Provenance, Name) -> GenericBinder expr
mkImplicitBinder typ name = Binder (mkDefaultBinderDisplayForm name) (Implicit True) Relevant typ
-}

mkInstanceBinder ::
  expr ->
  Maybe (Provenance, Name) ->
  Relevance ->
  GenericBinder expr
mkInstanceBinder typ maybeName relevance = do
  let displayForm = case maybeName of
        Just (p, name) -> BinderDisplayForm (NameAndType name p) False
        Nothing -> BinderDisplayForm OnlyType False

  Binder displayForm (Instance True) relevance typ

--------------------------------------------------------------------------------
-- Telescope

type GenericTelescope expr = [GenericBinder expr]

-- | Traverses a telescope and whatever lies beneath it. The first argument goes
-- beneath a binder, e.g. by adding it to the context.
traverseTelescope ::
  (Monad m) =>
  (GenericBinder expr2 -> m (GenericTelescope expr2, body) -> m (GenericTelescope expr2, body)) ->
  (expr1 -> m expr2) ->
  GenericTelescope expr1 ->
  m body ->
  m (GenericTelescope expr2, body)
traverseTelescope underBinder f telescope traverseBody = go telescope
  where
    go = \case
      [] -> ([],) <$> traverseBody
      binder : binders -> do
        binder' <- traverse f binder
        (binders', body) <- underBinder binder' $ go binders
        return (binder' : binders', body)
