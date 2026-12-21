module Vehicle.Compile.Erase.TypeSynonyms
  ( eraseTypeSynonyms,
    eraseTypeSynonymsInExpr,
  )
where

import Control.Monad.Writer.Strict (MonadWriter (..), runWriterT)
import Data.Proxy (Proxy (..))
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
      runWriterT (goDecls decls)
  logDebug MidDetail $ "Removed type synonyms:" <> lineIndent (pretty identsRemoved)
  return $ Main decls'
  where
    goDecls ::
      (MonadWriter [Identifier] m, MonadFreeContext Builtin m) =>
      [Decl Builtin] ->
      m [Decl Builtin]
    goDecls = \case
      [] -> return []
      d : ds -> do
        d' <- goDecl d
        ds' <- addDeclToContext d $ goDecls ds
        return $ maybe ds' (: ds') d'

    goDecl ::
      (MonadWriter [Identifier] m, MonadFreeContext Builtin m) =>
      Decl Builtin ->
      m (Maybe (Decl Builtin))
    goDecl decl = do
      isTypeDecl <- isTypeSynonymDecl decl
      if isTypeDecl
        then do
          tell [identifierOf decl]
          return Nothing
        else Just <$> traverse eraseTypeSynonymsInExpr decl

-- | Substitutes the definitions of the type synonyms through the expression.
-- The declarations of the type synonyms must be in the free context.
eraseTypeSynonymsInExpr ::
  (MonadFreeContext Builtin m) =>
  Expr Builtin ->
  m (Expr Builtin)
eraseTypeSynonymsInExpr = traverseFreeVarsM (const id) go
  where
    go :: (MonadFreeContext Builtin m) => FreeVarUpdate m Void Void Builtin
    go f p ident args = do
      args' <- traverseArgs f args
      decl <- getDeclEntry (Proxy @Builtin) ident
      isTypeDecl <- isTypeSynonymDecl decl
      if isTypeDecl
        then case decl of
          -- The definition may itself refer to other type synonyms.
          DefFunction info -> eraseTypeSynonymsInExpr (substArgs (defFunctionBody info) args')
          _ -> developerError $ "Unexpected form of type synonym" <+> pretty ident
        else return $ normAppList (FreeVar p ident) args'

isTypeSynonymDecl :: (MonadFreeContext Builtin m) => Decl Builtin -> m Bool
isTypeSynonymDecl = isFunctionWhoseReturnType isVTypeUniverse
