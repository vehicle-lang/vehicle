module Vehicle.Compile.Erase.TypeSynonyms
  ( eraseTypeSynonyms,
  )
where

import Control.Monad.State (MonadState (..), StateT (..), modify)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Void (Void)
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue (isVTypeUniverse)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, addDeclToContext, getDeclEntry, isFunctionWhoseReturnType, runFreshFreeContextT)

-- | Substitutes the definitions of the type synonyms through the program and
-- removes their declarations.
eraseTypeSynonyms ::
  (MonadLogger m) =>
  Prog Builtin ->
  m (Prog Builtin)
eraseTypeSynonyms (Main decls) = do
  (decls', identsRemoved) <-
    runFreshFreeContextT (Proxy @Builtin) $
      runStateT (goDecls decls) mempty
  logDebug MidDetail $ "Removed type synonyms:" <> lineIndent (pretty $ Set.toList identsRemoved)
  return $ Main decls'
  where
    goDecls ::
      (MonadState (Set Identifier) m, MonadFreeContext Builtin m) =>
      [Decl Builtin] ->
      m [Decl Builtin]
    goDecls = \case
      [] -> return []
      d : ds -> do
        d' <- goDecl d
        ds' <- addDeclToContext d $ goDecls ds
        return $ maybe ds' (: ds') d'

    goDecl ::
      (MonadState (Set Identifier) m, MonadFreeContext Builtin m) =>
      Decl Builtin ->
      m (Maybe (Decl Builtin))
    goDecl decl = do
      isTypeDecl <- isFunctionWhoseReturnType isVTypeUniverse decl
      if isTypeDecl
        then do
          modify (Set.insert (identifierOf decl))
          return Nothing
        else Just <$> traverse (traverseFreeVarsM (const id) go) decl

    go ::
      (MonadState (Set Identifier) m, MonadFreeContext Builtin m) =>
      FreeVarUpdate m Void Void Builtin
    go f p ident args = do
      args' <- traverseArgs f args
      identifiersToRemove <- get
      if ident `Set.member` identifiersToRemove
        then do
          result <- getDeclEntry (Proxy @_) ident
          case result of
            DefFunction _ _ _ _ e -> return $ substArgs e args'
            _ -> developerError $ "Unexpected form of type synonym" <+> pretty ident
        else return $ normAppList (FreeVar p ident) args'
