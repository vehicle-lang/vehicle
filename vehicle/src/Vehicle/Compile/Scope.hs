{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use tuple-section" #-}
module Vehicle.Compile.Scope
  ( scopeModuleDecls,
  )
where

import Control.Monad (forM)
import Control.Monad.Writer.Strict (MonadWriter (..), WriterT (..))
import Data.Foldable (traverse_)
import Data.List.NonEmpty qualified as NonEmpty
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Compile.Scope.Core
import Vehicle.Compile.Scope.Generalise
import Vehicle.Data.AST.Expr.Desugared qualified as S
import Vehicle.Data.Code.ModuleInterface
import Vehicle.Data.Universe (UniverseLevel (..))

--------------------------------------------------------------------------------
-- Decl scoping

scopeModuleDecls ::
  (MonadLogger m, ScopableBuiltin builtin) =>
  ModulePath ->
  ImportedModuleContext builtin ->
  [S.Decl builtin] ->
  m (([Decl builtin], ModuleScopingInterface builtin), [ScopeError])
scopeModuleDecls modulePath initialState decls = do
  logCompilerPass Scoping $ do
    runMonadScopeT modulePath initialState $ do
      concat <$> traverse scopeDecl decls

scopeDecl :: (MonadScope builtin m) => S.Decl builtin -> m [Decl builtin]
scopeDecl decl =
  logCompileDecl "scoping" decl $ do
    scopedDecls <- case decl of
      DefAbstract p ident r t -> do
        t' <- runMonadScopeExprT $ scopeExpr t
        return [DefAbstract p ident r t']
      DefFunction p ident anns t e -> do
        t' <-
          if isAnnotatedAsProperty anns
            then return t
            else runMonadScopeExprT $ generaliseType t
        t'' <- runMonadScopeExprT $ scopeExpr =<< generaliseType t'
        e' <- runMonadScopeExprT $ scopeExpr e
        return [DefFunction p ident anns t'' e']
      DefRecord p ident sort telescope fields supports -> do
        ((telescope', fields'), errs) <- runWriterT $ runMonadScopeExprT $ scopeRecordDefinition ident telescope fields
        auxiliaryDeclarations <- case errs of
          [] -> do
            -- Only generate auxiliary definitions if there are no errors.
            generateAuxiliaryRecordDefinitions p ident sort telescope' fields' supports
          _ : _ -> do tell errs; return []
        let defFun = DefRecord p ident sort telescope' fields' supports
        return $ defFun : auxiliaryDeclarations
      DefEnum p ident constructors -> do
        auxiliaryDeclarations <- generateAuxiliaryEnumDefinitions p ident constructors
        return $ DefEnum p ident constructors : auxiliaryDeclarations

    traverse_ addNewDecl scopedDecls
    traverse_ (logCompilerPassOutput . prettyExternal) scopedDecls
    return scopedDecls

--------------------------------------------------------------------------------
-- Expr scoping

scopeRecordDefinition ::
  forall m builtin.
  (MonadScopeExpr builtin m) =>
  Identifier ->
  S.Telescope builtin ->
  S.RecordFields builtin ->
  m (Telescope builtin, RecordFields builtin)
scopeRecordDefinition ident telescope fields = go [] telescope
  where
    go :: Telescope builtin -> S.Telescope builtin -> m (Telescope builtin, RecordFields builtin)
    go revScopedTelescope = \case
      binder : binders -> do
        scopeBinder binder $ \binder' ->
          go (binder' : revScopedTelescope) binders
      [] -> do
        let scopedTelescope = reverse revScopedTelescope
        scopedFields <- forM fields $ \(field, fieldType) -> do
          fieldType' <- scopeExpr =<< generaliseType fieldType
          addNewRecordDefField ident scopedTelescope field
          return (field, fieldType')
        addNewRecordDef ident scopedTelescope scopedFields
        return (scopedTelescope, scopedFields)

scopeExpr ::
  (MonadScopeExpr builtin m) =>
  S.Expr builtin ->
  m (Expr builtin)
scopeExpr e = case e of
  S.Var p v -> scopeVar p v
  S.Universe p -> return $ Universe p (UniverseLevel 0)
  S.Hole p n -> return $ Hole p n
  S.Builtin p op -> scopeBuiltin p op mempty
  S.App fun args -> case fun of
    S.Builtin p op -> scopeBuiltin p op $ NonEmpty.toList args
    _ -> App <$> scopeExpr fun <*> traverse (traverse scopeExpr) args
  S.Pi p binder res ->
    scopeBinder binder $ \binder' ->
      Pi p binder' <$> scopeExpr res
  S.Lam p binder body -> do
    scopeBinder binder $ \binder' ->
      Lam p binder' <$> scopeExpr body
  S.Let p bound binder body -> do
    bound' <- scopeExpr bound
    scopeBinder binder $ \binder' ->
      Let p bound' binder' <$> scopeExpr body
  S.Record p fields -> do
    fields' <- traverseRecordFields scopeExpr fields
    identAndTelescope <- lookupRecordDefinitionByFields p (fmap fst fields')
    let recordType = calculateConcreteRecordType p identAndTelescope
    return $ Record p recordType fields'
  S.RecordAcc p record field -> do
    record' <- scopeExpr record
    (ident, _) <- lookupRecordDefinitionByField field
    let projFn = FreeVar p (Identifier (modulePath ident) (nameOf field))
    return $ normAppList projFn [explicit record']

scopeBuiltin ::
  (MonadScopeExpr builtin m) =>
  Provenance ->
  builtin ->
  [S.Arg builtin] ->
  m (Expr builtin)
scopeBuiltin p builtin args = do
  args' <- traverse (traverse scopeExpr) args
  let defaultResult = normAppList (Builtin p builtin) args'
  return defaultResult

-- If we are not scoping a builtin module then insert coercions.
-- builtinModule <- isScopingBuiltinModule
-- if builtinModule
--   then return defaultResult
--   else case insertCoercions p builtin args' of
--     Nothing -> return defaultResult
--     Just coercedResult -> return coercedResult

scopeBinder ::
  (MonadScopeExpr builtin m) =>
  S.Binder builtin ->
  (Binder builtin -> m a) ->
  m a
scopeBinder binder update = do
  binder' <- traverse scopeExpr binder
  checkShadowing binder
  addBinder binder (update binder')

-- | Find the index for a given name of a given sort.
scopeVar :: (MonadScopeExpr builtin m) => Provenance -> Name -> m (Expr builtin)
scopeVar p symbol = do
  maybeVariable <- lookupVariable p symbol
  case maybeVariable of
    Left ident -> return $ case builtinForDeclaration ident of
      Just b -> Builtin p b
      Nothing -> FreeVar p ident
    Right ix -> return $ BoundVar p ix

calculateConcreteRecordType ::
  Provenance ->
  (Identifier, Telescope builtin) ->
  Type builtin
calculateConcreteRecordType p (ident, telescope) = do
  let mkHoleArg binder = argFromBinder binder (Hole (provenanceOf binder) (fst $ getNamedBinderInfo binder))
  normAppList (FreeVar p ident) $ fmap mkHoleArg telescope

{-
logScopeEntry :: MonadTraverse m => S.Expr -> m ()
logScopeEntry e = do
  incrCallDepth
  logDebug MaxDetail $ "scope-entry" <+> prettyVerbose e -- <+> "in" <+> pretty ctx

logScopeExit :: MonadTraverse m => S.Expr -> m ()
logScopeExit e = do
  logDebug MaxDetail $ "scope-exit " <+> prettyVerbose e
  decrCallDepth
-}
