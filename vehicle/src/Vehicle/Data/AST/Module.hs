module Vehicle.Data.AST.Module where

import Control.DeepSeq (NFData)
import Data.Foldable (traverse_)
import Data.Serialize (Serialize)
import GHC.Generics (Generic)
import Vehicle.Data.AST.Decl (GenericDecl)
import Vehicle.Data.AST.Name (ModulePath)
import Vehicle.Data.AST.Provenance (Provenance)
import Vehicle.Data.AST.Provenance.Traversable (ProvenanceTraversable)

--------------------------------------------------------------------------------
-- Module

data ImportStatement = ImportStatement
  { importProvenance :: Provenance,
    importPath :: ModulePath
  }
  deriving stock (Show, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

--------------------------------------------------------------------------------
-- Module

-- | A module is a list of declarations in a given namespace.
data GenericModule expr = Module
  { -- | Import statements
    moduleImports :: [ImportStatement],
    -- | List of declarations.
    moduleDeclarations :: [GenericDecl expr]
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

mapModuleDecls ::
  (GenericDecl expr1 -> GenericDecl expr2) ->
  GenericModule expr1 ->
  GenericModule expr2
mapModuleDecls f (Module imports ds) =
  Module imports $ fmap f ds

traverseModuleDecls ::
  (Monad m) =>
  (GenericDecl expr1 -> m (GenericDecl expr2)) ->
  GenericModule expr1 ->
  m (GenericModule expr2)
traverseModuleDecls f (Module imports ds) =
  Module imports <$> traverse f ds

traverseDecls_ ::
  (Monad m) =>
  (GenericDecl expr1 -> m b) ->
  GenericModule expr1 ->
  m ()
traverseDecls_ f (Module _imports ds) =
  traverse_ f ds

filterDecls ::
  (GenericDecl expr -> Bool) ->
  GenericModule expr ->
  GenericModule expr
filterDecls f (Module imports ds) =
  Module imports (filter f ds)
