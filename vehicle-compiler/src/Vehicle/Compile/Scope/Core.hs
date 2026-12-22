module Vehicle.Compile.Scope.Core
  ( ScopableBuiltin (..),
    MonadScope,
    ScopeT,
    ModuleInterface,
    runMonadScopeT,
    addNewDecl,
    addNewRecordDef,
    addNewRecordDefField,
    isScopingBuiltinModule,
    MonadScopeExpr,
    LocalCtx,
    runMonadScopeExprT,
    addBinder,
    checkShadowing,
    lookupRecordDefinitionByField,
    lookupRecordDefinitionByFields,
    lookupVariable,
    lookupMaybeVariable,
    misspellingsSortedByLikelihood,
  )
where

import Control.Monad (unless, void)
import Control.Monad.Reader (MonadReader (..), ReaderT, asks, runReaderT)
import Control.Monad.State (MonadState (..), StateT (..))
import Control.Monad.Writer.Strict (MonadWriter (..), WriterT (..))
import Data.Bifunctor (Bifunctor (..))
import Data.Foldable (maximumBy)
import Data.List (elemIndex)
import Data.List qualified as List
import Data.Map qualified as Map
import Data.Maybe (catMaybes)
import Data.Ord (comparing)
import Data.Set (Set)
import Data.Set qualified as Set
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Code.ModuleInterface
import Vehicle.Libraries.Stdlib (isBuiltinModule)

--------------------------------------------------------------------------------
-- Builtin interface

class (PrintableBuiltin builtin, Ord builtin) => ScopableBuiltin builtin where
  -- | What references to the declaration are scoped as, if not as a free
  -- variable, e.g.
  --   * references to stdlib declarations for derived builtins get
  --     scoped as DerivedBuiltin
  --   * enum types get scoped `EnumType r`.
  scopedReferenceTo :: Provenance -> GenericDecl () -> Maybe (ScopedExpr builtin)

--------------------------------------------------------------------------------
-- Scope checking over declarations

type MonadScope builtin m =
  ( MonadLogger m,
    MonadWriter [ScopeError] m,
    ScopableBuiltin builtin,
    MonadReader (ModulePath, ImportedModuleContext builtin) m,
    MonadState ModuleScopingInterface m
  )

-- | The concrete monad used for scope checking declarations.
type ScopeT builtin m =
  ReaderT
    (ModulePath, ImportedModuleContext builtin)
    (StateT ModuleScopingInterface (WriterT [ScopeError] m))

runMonadScopeT ::
  (Monad m) =>
  ModulePath ->
  ImportedModuleContext builtin ->
  ScopeT builtin m a ->
  m ((a, ModuleScopingInterface), [ScopeError])
runMonadScopeT modulePath importedCtx action =
  runWriterT $ runStateT (runReaderT action (modulePath, importedCtx)) emptyModuleScopingInterface

-- | Called when parsing a record definition field-by-field so that
-- earlier fields are in scope for later fields. A field may not have the same
-- name as a field of another record in either the current module or the modules
-- it imports.
addNewRecordDefField ::
  (MonadScopeExpr builtin m) =>
  Identifier ->
  ScopedTelescope builtin ->
  FieldName ->
  m ()
addNewRecordDefField ident parameters newField = do
  currentCtx <- get
  imports <- asks importedCtx
  case lookupAllInCombinedContext scopingInterface (lookupFieldDeclaration newField) currentCtx imports of
    [] -> return ()
    existingField : _ ->
      tell [DeclarationDeclarationShadowing (provenanceOf newField) (Left newField) existingField]

  ModuleScopingInterface {..} <- get
  put $
    ModuleScopingInterface
      { recordIdentifiersByField = Map.insert newField (ident, fmap void parameters) recordIdentifiersByField,
        ..
      }

-- | Called when finishing parsing a record definition so that we can add
-- the information necessary to do efficient parsing of instances of that
-- record.
addNewRecordDef ::
  (MonadState ModuleScopingInterface m) =>
  Identifier ->
  ScopedTelescope builtin ->
  [FieldName] ->
  m ()
addNewRecordDef ident parameters fields = do
  ModuleScopingInterface {..} <- get
  let fieldSet = Set.fromList fields
  put $
    ModuleScopingInterface
      { recordIdentifiersByFields = Map.insert fieldSet (ident, fmap void parameters) recordIdentifiersByFields,
        fieldsByRecordIdentifier = Map.insert ident fieldSet fieldsByRecordIdentifier,
        ..
      }

-- | The record with the field, along with the location at which the field was
-- declared, if there is one in the interface.
lookupFieldDeclaration :: FieldName -> ModuleScopingInterface -> Maybe DeclProvenance
lookupFieldDeclaration field ModuleScopingInterface {..} = do
  index <- Map.lookupIndex field recordIdentifiersByField
  -- Note that we retrieve the key stored in the map, rather than using
  -- `field`, as the former contains the provenance of the original field.
  let (existingField, (existingIdentifier, _)) = Map.elemAt index recordIdentifiersByField
  return (existingIdentifier, provenanceOf existingField)

-- | Adds a declaration with the given identifier, declared at the given
-- location, to the current module.
addNewDecl :: (MonadScope builtin m) => GenericDecl () -> m ()
addNewDecl decl = do
  currentCtx <- get
  (_, imports) <- ask
  let name = nameOf decl
  case lookupAllInCombinedContext scopingInterface (Map.lookup name . scopedDeclsByName) currentCtx imports of
    [] -> return ()
    existingDecl : _ ->
      tell [DeclarationDeclarationShadowing (provenanceOf decl) (Right name) (declProvenanceOf existingDecl)]

  ModuleScopingInterface {..} <- get
  put $
    ModuleScopingInterface
      { scopedDeclsByName = Map.insert name decl scopedDeclsByName,
        ..
      }

--------------------------------------------------------------------------------
-- Scope checking over expressions

data LocalCtx builtin = LocalCtx
  { currentModulePath :: ModulePath,
    importedCtx :: ImportedModuleContext builtin,
    currentModuleCtx :: ModuleScopingInterface,
    boundCtx :: [Maybe Name]
  }

type MonadScopeExpr builtin m =
  ( MonadLogger m,
    MonadWriter [ScopeError] m,
    ScopableBuiltin builtin,
    MonadState ModuleScopingInterface m,
    MonadReader (LocalCtx builtin) m
  )

-- | Every match in the current module and the modules it imports. See
-- `lookupAllInCombinedContext`.
lookupAllInNonLocalCtx :: (MonadScopeExpr builtin m) => (ModuleScopingInterface -> Maybe a) -> m [a]
lookupAllInNonLocalCtx lookupValue = do
  LocalCtx {..} <- ask
  return $ lookupAllInCombinedContext scopingInterface lookupValue currentModuleCtx importedCtx

concatInNonLocalCtx :: (MonadScopeExpr builtin m, Monoid a) => (ModuleScopingInterface -> a) -> m a
concatInNonLocalCtx lookupValue = do
  LocalCtx {..} <- ask
  return $ concatInCombinedContext scopingInterface lookupValue currentModuleCtx importedCtx

runMonadScopeExprT :: (MonadScope builtin m) => ReaderT (LocalCtx builtin) m a -> m a
runMonadScopeExprT action = do
  (modulePath, importedCtx) <- ask
  currentCtx <- get
  runReaderT action $
    LocalCtx
      { currentModulePath = modulePath,
        importedCtx = importedCtx,
        currentModuleCtx = currentCtx,
        boundCtx = mempty
      }

checkShadowing :: (MonadScopeExpr builtin m) => GenericBinder expr -> m ()
checkShadowing binder = case getMaybeNamedBinderInfo binder of
  Nothing -> return ()
  Just (name, p) -> do
    freeVars <- lookupFreeVariables name
    case freeVars of
      existingDecl : _ -> do
        -- This restriction is needed so that
        -- `Vehicle.Compile.ResourceFunctionalisation`
        -- doesn't accidentally capture variables.
        tell [DeclarationBoundShadowing p name (declProvenanceOf existingDecl)]
        return ()
      [] -> return ()

addBinder :: (MonadReader (LocalCtx builtin) m) => GenericBinder expr -> m a -> m a
addBinder binder continuation =
  flip local continuation $ \LocalCtx {..} ->
    LocalCtx
      { boundCtx = nameOf binder : boundCtx,
        ..
      }

-- | Finds the variable that the name refers to. Bound variables take precedence
-- over declarations, as they are in an inner scope. Note that a bound variable
-- with the same name as a declaration is an error (see `checkShadowing`), and so
-- this only affects which variable is used after that error has been reported.
lookupVariable :: (MonadScopeExpr builtin m) => Provenance -> Name -> m (Either (GenericDecl ()) Ix)
lookupVariable p name = do
  maybeIx <- lookupBoundVariable name
  freeVars <- lookupFreeVariables name
  case (maybeIx, freeVars) of
    (Just ix, _) -> return $ Right ix
    (Nothing, decl : otherDecla) -> do
      -- The name is declared in more than one of the imported modules.
      unless (null otherDecla) $
        tell [AmbiguousName p name (fmap declProvenanceOf freeVars)]
      return $ Left decl
    (Nothing, []) -> do
      nonLocalNames <- concatInNonLocalCtx (Map.keys . scopedDeclsByName)
      localNames <- asks (catMaybes . boundCtx)
      let closestMatches = misspellingsSortedByLikelihood name (localNames <> nonLocalNames)
      tell [UnboundName p name closestMatches]
      -- Return it as a fake declaration for now, the `UnboundName` error will be picked up later.
      return $
        Left $
          DefPostulate (DefPostulateInfo mempty (internalIdentifier "Unknown") ())

lookupMaybeVariable ::
  (MonadReader (LocalCtx builtin) m) =>
  Name ->
  m (Maybe (Either (GenericDecl ()) Ix))
lookupMaybeVariable name = do
  maybeIx <- lookupBoundVariable name
  case maybeIx of
    Just ix -> return $ Just $ Right ix
    Nothing -> do
      freeVars <- lookupFreeVariables name
      case freeVars of
        decl : _ -> return $ Just $ Left decl
        [] -> return Nothing

-- | The declarations with the name. There is more than one only if the name is
-- declared in more than one of the imported modules.
lookupFreeVariables ::
  (MonadReader (LocalCtx builtin) m) =>
  Name ->
  m [GenericDecl ()]
lookupFreeVariables name = do
  LocalCtx {..} <- ask
  return $ lookupAllInCombinedContext scopingInterface (Map.lookup name . scopedDeclsByName) currentModuleCtx importedCtx

lookupBoundVariable :: (MonadReader (LocalCtx builtin) m) => Name -> m (Maybe Ix)
lookupBoundVariable name = do
  boundCtx <- asks boundCtx
  return (Ix <$> elemIndex (Just name) boundCtx)

lookupRecordDefinitionByField ::
  (MonadScopeExpr builtin m) =>
  FieldName ->
  m (GenericDecl (), GenericTelescope ())
lookupRecordDefinitionByField field = do
  results <- lookupAllInNonLocalCtx (Map.lookup field . recordIdentifiersByField)
  case results of
    (ident, telescope) : otherResults -> do
      unless (null otherResults) $
        tell [AmbiguousRecord (provenanceOf field) [field] (fmap fst results)]
      decls <- lookupFreeVariables (nameOf ident)
      case decls of
        [] -> developerError "Missing record"
        (decl : _) -> return (decl, telescope)
    [] -> do
      allFieldsInScope <- concatInNonLocalCtx (Map.keys . recordIdentifiersByField)
      let fieldName = nameOf field
      let suggestions = misspellingsSortedByLikelihood fieldName (fmap nameOf allFieldsInScope)
      tell [UnboundRecordAccessor (provenanceOf field) fieldName suggestions]
      return (fakeRecord, mempty)

lookupRecordDefinitionByFields ::
  (MonadScopeExpr builtin m) =>
  Provenance ->
  [FieldName] ->
  m (GenericDecl (), GenericTelescope ())
lookupRecordDefinitionByFields p fields = do
  let fieldSet = Set.fromList fields
  results <- lookupAllInNonLocalCtx (Map.lookup fieldSet . recordIdentifiersByFields)
  case results of
    (ident, telescope) : otherResults -> do
      unless (null otherResults) $
        tell [AmbiguousRecord p fields (fmap fst results)]
      decls <- lookupFreeVariables (nameOf ident)
      case decls of
        [] -> developerError "Missing record"
        (decl : _) -> return (decl, telescope)
    [] -> do
      allFieldsByIdentifier <- concatInNonLocalCtx (Map.toList . fieldsByRecordIdentifier)
      let bestMatch = findBestRecordMatch fields allFieldsByIdentifier
      tell [UnmatchedRecord p fields bestMatch]
      return (fakeRecord, mempty)

isScopingBuiltinModule :: (MonadScopeExpr builtin m) => m Bool
isScopingBuiltinModule = asks $ isBuiltinModule . currentModulePath

fakeRecord :: GenericDecl ()
fakeRecord =
  DefRecord (DefRecordInfo mempty (internalIdentifier "unknownRecord") Nothing mempty mempty mempty)

--------------------------------------------------------------------------------
-- Utility functions

findBestRecordMatch ::
  [FieldName] ->
  [(Identifier, Set FieldName)] ->
  Maybe (Identifier, RecordMatch)
findBestRecordMatch givenFields possibleFields
  | null possibleFields = Nothing
  | otherwise = do
      let givenFieldsSet = Set.fromList givenFields
      let matches = fmap (second (calculateMatch givenFieldsSet)) possibleFields
      let (ident, bestMatch) = maximumBy (\(_, m1) (_, m2) -> compareMatches m1 m2) matches
      if not (null (sharedFields bestMatch) && null (misspellings bestMatch))
        then Just (ident, bestMatch)
        else Nothing

-- Orders by best match (i.e. GT == better ordering)
compareMatches :: RecordMatch -> RecordMatch -> Ordering
compareMatches m1 m2 =
  -- Prioritise matches with the highest number of shared fields
  comparing (length . sharedFields) m1 m2
    <>
    -- Otherwise prioritise matches with the highest number of potential misspellings
    comparing (length . misspellings) m1 m2
    <>
    -- Otherwise prioritise matches with the lowest number of total and missing fields
    comparing (\m -> -length (missingFields m) - length (extraFields m)) m1 m2

calculateMatch :: Set FieldName -> Set FieldName -> RecordMatch
calculateMatch recordFields actualFields = do
  let match =
        RecordMatch
          { sharedFields = Set.toList $ Set.intersection recordFields actualFields,
            missingFields = Set.toList $ Set.difference actualFields recordFields,
            extraFields = mempty,
            misspellings = mempty
          }
  let extraNames = Set.toList $ Set.difference recordFields actualFields
  foldr matchMisspellings match extraNames
  where
    matchMisspellings :: FieldName -> RecordMatch -> RecordMatch
    matchMisspellings field RecordMatch {..} = case misspellingsSortedByLikelihood field missingFields of
      [] ->
        RecordMatch
          { missingFields = missingFields,
            misspellings = misspellings,
            extraFields = field : extraFields,
            ..
          }
      matchedField : _ ->
        RecordMatch
          { missingFields = List.delete matchedField missingFields,
            misspellings = (field, matchedField) : misspellings,
            extraFields = extraFields,
            ..
          }
