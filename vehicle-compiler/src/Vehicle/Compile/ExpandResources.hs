module Vehicle.Compile.ExpandResources
  ( ExpandedResourcesResult (..),
    expandResources,
    resourceErrors,
  )
where

import Control.Monad
import Control.Monad.Except (MonadError (..), runExceptT)
import Control.Monad.IO.Class
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.ExpandResources.Dataset
import Vehicle.Compile.ExpandResources.Network
import Vehicle.Compile.ExpandResources.Parameter
import Vehicle.Compile.Normalise.Quote
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print.Warning ()
import Vehicle.Compile.Resource (SizeSummary (..))
import Vehicle.Compile.Resource.Extract (summariseSize)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue (GenericThunk (..), Thunk)
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Free.Context
import Vehicle.Prelude.Warning (CompileWarning (..))

-- | The result of expanding the resources provided for a specification.
data ExpandedResourcesResult = ExpandedResourcesResult
  { -- | The program, with the declarations of the resources whose values were
    -- provided (or inferred) replaced by ordinary definitions.
    expandedProg :: Prog Builtin,
    networkContext :: NetworkContext,
    integrityInfo :: ResourcesIntegrityInfo,
    -- | The resources whose values were not provided.
    missingResources :: [MissingResource],
    -- | The values of the inferable parameters that were inferred.
    inferredParameters :: Map Identifier Int,
    -- | The inferable parameters whose values could not be inferred.
    uninferableParameters :: [UninferableParameter],
    -- | The resources whose provided values were found to be invalid, in order
    -- of declaration. Their declarations are left as they were in the program,
    -- as if their values had not been provided.
    invalidResources :: [InvalidResource],
    -- | The resources whose provided values could not be checked, as their types
    -- depend on inferable parameters whose values could not be inferred, in
    -- order of declaration. Their declarations are also left as they were.
    uncheckedResources :: [InvalidResource],
    -- | The provided resources that do not correspond to any declaration.
    unusedResources :: Resources
  }

-- | Calculates the context for external resources, reading them from disk and
-- inferring the values of inferable parameters. Rather than failing at the
-- first resource whose value is invalid, the errors are collected per resource
-- so that the caller can decide what to do with them.
expandResources ::
  forall m.
  (MonadStdIO m, MonadBackend m) =>
  Resources ->
  Prog Builtin ->
  m ExpandedResourcesResult
expandResources resources (Main decls) =
  logCompilerSection2 MinDetail "expansion of external resources" $ do
    logDebug MidDetail $ "Provided resources:" <> lineIndent (pretty resources)

    errorOrResult <-
      runExceptT $
        runExpandResourcesT resources $ do
          -- Expands the resources in two passes over the program. The first infers the
          -- values of the inferable parameters, which only requires the shapes of the
          -- networks and datasets. The second then checks the resources against their
          -- types. This ensures it does not matter in what order the resources are declared.
          loadedDecls <- loadResourcesInDecls decls
          expandResourcesInDecls loadedDecls

    (finalDecls, ExpandResourcesState {..}) <- case errorOrResult of
      Left errs -> throwError $ fmap ResourceError errs
      Right result -> return result

    warnIfUnusedResource unusedResources

    integrityInfo <-
      generateResourcesIntegrityInfo
        (specification resources)
        (Map.elems networkIntegrityInfo)
        (Map.elems datasetIntegrityInfo)
        (parameters resources)

    return $
      ExpandedResourcesResult
        { expandedProg = Main finalDecls,
          networkContext = networkCtx,
          integrityInfo = integrityInfo,
          missingResources = missingResources,
          inferredParameters = Map.mapMaybe inferredValue inferableParamCtx,
          uninferableParameters = uninferredParameters finalDecls,
          invalidResources = inDeclarationOrder decls invalidResources,
          uncheckedResources = inDeclarationOrder decls uncheckedResources,
          unusedResources = unusedResources
        }

-- | The errors for all the resources whose provided values are invalid, or whose
-- types are not fully known. Parameters are an exception to the latter, as the
-- backends that need their values also need those of the inferable parameters.
resourceErrors :: ExpandedResourcesResult -> [ResourceError]
resourceErrors ExpandedResourcesResult {..} =
  concatMap (\(_, _, errs) -> NonEmpty.toList errs) (invalidResources <> unchecked)
  where
    unchecked = filter (\(resourceType, _, _) -> resourceType /= Parameter) uncheckedResources

--------------------------------------------------------------------------------
-- Pass 1 - loading the resources and inferring the values of parameters

-- | The value of a resource that has been loaded by the first pass, but not yet
-- checked against the type of the resource.
data LoadedValue
  = -- | The string value of the parameter.
    LoadedParameter String
  | LoadedDatasetFiles LoadedDataset
  | LoadedNetworkFile LoadedNetwork

-- | A resource that has been loaded, along with its declared type.
type LoadedResource = (DeclProvenance, Type Builtin, LoadedValue)

-- | A declaration, along with the resource to be checked, if it is one.
type LoadedDecl = (Decl Builtin, Maybe LoadedResource)

loadResourcesInDecls :: (MonadIO m, MonadExpandResources m) => [Decl Builtin] -> m [LoadedDecl]
loadResourcesInDecls = \case
  [] -> return []
  decl : decls -> do
    loadedDecl@(newDecl, _) <- loadResourceInDecl decl
    (loadedDecl :) <$> addDeclToContext newDecl (loadResourcesInDecls decls)

loadResourceInDecl :: (MonadIO m, MonadExpandResources m) => Decl Builtin -> m LoadedDecl
loadResourceInDecl decl = case decl of
  DefPostulate {} -> return (decl, Nothing)
  DefParameter (DefParameterInfo p ident sort typ) -> case sort of
    Inferable -> do
      noteInferableParameter p ident typ
      return (decl, Nothing)
    NonInferable -> do
      isIndex <- isIndexParameter typ
      if isIndex
        then load Parameter (ident, p) typ $ return . LoadedParameter
        else -- The types of the networks and datasets may depend on the values of
        -- these parameters, and so they must be substituted in immediately.
          loadAndExpandParameter decl typ
  DefDataset (DefDatasetInfo p ident typ) -> do
    maybeFiles <- findDatasetFiles (ident, p) typ
    loadValue Dataset (ident, p) typ maybeFiles $ fmap LoadedDatasetFiles . loadDataset (ident, p) typ
  DefNetwork info -> do
    let declProv = declProvenanceOf decl
    load Network declProv (networkFunctionType info) $ \file -> do
      contents <- readResourceFile declProv Network (nameOf declProv) file
      LoadedNetworkFile <$> loadNetwork info file contents
  DefFunction {} -> return (decl, Nothing)
  DefRecord {} -> return (decl, Nothing)
  DefEnum {} -> return (decl, Nothing)
  where
    load resourceType declProv typ loadFn = do
      maybeValue <- findResourceValue resourceType declProv
      loadValue resourceType declProv typ maybeValue loadFn

    loadValue ::
      (MonadExpandResources m) =>
      ExternalResource ->
      DeclProvenance ->
      Type Builtin ->
      Maybe value ->
      (value -> m LoadedValue) ->
      m LoadedDecl
    loadValue resourceType declProv typ maybeValue loadFn = do
      maybeLoadedValue <- recoverFromErrors resourceType declProv $ traverse loadFn maybeValue
      return (decl, (declProv,typ,) <$> maybeLoadedValue)

loadAndExpandParameter ::
  (MonadExpandResources m) =>
  Decl Builtin ->
  Type Builtin ->
  m LoadedDecl
loadAndExpandParameter decl typ = do
  let declProv = (identifierOf decl, provenanceOf decl)
  maybeString <- findResourceValue Parameter declProv
  maybeNewDecl <-
    recoverFromErrors Parameter declProv $
      traverse (expandParameter declProv typ) maybeString
  return (fromMaybe decl maybeNewDecl, Nothing)

expandParameter ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  String ->
  m (Decl Builtin)
expandParameter decl@(ident, p) typ string =
  mkFunctionDefFromResource p ident typ
    <$> parseParameterValue decl typ string

--------------------------------------------------------------------------------
-- Pass 2 - checking the resources and expanding their declarations

-- | Replaces the declarations of the resources with their definitions. If a
-- resource does not have one, e.g. because its value is invalid, then its
-- declaration is left as it is.
expandResourcesInDecls ::
  (MonadExpandResources m) =>
  [LoadedDecl] ->
  m [Decl Builtin]
expandResourcesInDecls = \case
  [] -> return []
  (decl, maybeResource) : decls -> do
    maybeNewDecl <- case maybeResource of
      Just resource -> expandLoadedResource resource
      Nothing -> getInferredDefinition (identifierOf decl)
    let newDecl = fromMaybe decl maybeNewDecl
    (newDecl :) <$> addDeclToContext newDecl (expandResourcesInDecls decls)

-- | Checks the value of the resource against its type, returning its definition.
-- Networks do not have one, so they are only noted in the state.
expandLoadedResource :: (MonadExpandResources m) => LoadedResource -> m (Maybe (Decl Builtin))
expandLoadedResource (decl@(ident, p), typ, value) = case value of
  LoadedParameter string ->
    recoverFromErrors Parameter decl $
      Just <$> expandParameter decl typ string
  LoadedDatasetFiles files ->
    recoverFromErrors Dataset decl $
      Just . mkFunctionDefFromResource p ident typ <$> parseDataset decl typ files
  LoadedNetworkFile network ->
    recoverFromErrors Network decl $ do
      noteNetwork ident =<< checkNetwork network
      return Nothing

-- | The definition of an inferable parameter, if its value has been inferred.
getInferredDefinition :: (MonadExpandResources m) => Identifier -> m (Maybe (Decl Builtin))
getInferredDefinition ident = do
  inferableParams <- getInferableParameterContext
  case Map.lookup ident inferableParams of
    Just (_, declType, Just ((_, inferProv), _, value)) -> do
      logDebug MaxDetail $ "Inferred the value of" <+> quotePretty ident
      return $ Just $ mkFunctionDefFromResource inferProv ident declType (Forced $ INatLiteral value)
    _ -> return Nothing

--------------------------------------------------------------------------------
-- Utils

mkFunctionDefFromResource ::
  Provenance ->
  Identifier ->
  Type Builtin ->
  Thunk Builtin ->
  Decl Builtin
mkFunctionDefFromResource p ident typ normValue = do
  let body = unnormalise 0 normValue
  DefFunction (DefFunctionInfo p ident (FunctionDecl Nothing) 0 typ body)

-- | If processing the resource fails, then records the errors and returns `Nothing`.
-- Any changes to the state made whilst processing it are discarded.
recoverFromErrors ::
  (MonadExpandResources m) =>
  ExternalResource ->
  DeclProvenance ->
  m (Maybe a) ->
  m (Maybe a)
recoverFromErrors resourceType decl action =
  action `catchError` \errs -> do
    unchecked <- and <$> traverse isUnknownInferableSize errs
    if unchecked
      then noteUncheckedResource resourceType decl errs
      else noteInvalidResource resourceType decl errs
    return Nothing

-- | Whether the error is due to a size that depends on an inferable parameter
-- whose value has not been inferred.
isUnknownInferableSize :: (MonadExpandResources m) => ResourceError -> m Bool
isUnknownInferableSize = \case
  NetworkTypeHasImplicitSizeTensor {} -> return True
  DatasetVariableSizeTensor _ _ size -> dependsOnInferable size
  DatasetTypeVariableSizeIndex _ _ size -> dependsOnInferable (Forced size)
  ParameterTypeVariableSizeIndex _ _ size -> dependsOnInferable (Forced size)
  _ -> return False
  where
    dependsOnInferable size = do
      summary <- summariseSize size
      inferableParams <- getInferableParameterContext
      return $ case summary of
        KnownSize {} -> False
        OpaqueSize _ params -> any ((`elem` params) . nameOf) (Map.keys inferableParams)

warnIfUnusedResource ::
  (MonadLogger m) =>
  Resources ->
  m ()
warnIfUnusedResource Resources {..} = do
  warnIfUnusedResourceType Parameter parameters
  warnIfUnusedResourceType Dataset datasets
  warnIfUnusedResourceType Network networks

warnIfUnusedResourceType ::
  (MonadLogger m) =>
  ExternalResource ->
  Map Name b ->
  m ()
warnIfUnusedResourceType resourceType notFound = do
  let unusedNames = Map.keysSet notFound
  when (Set.size unusedNames > 0) $
    logWarning $
      UnusedResources resourceType unusedNames

-- | The value of an inferable parameter, if it was inferred.
inferredValue :: (Provenance, Type Builtin, Maybe InferableParameterEntry) -> Maybe Int
inferredValue (_, _, entry) = (\(_, _, value) -> value) <$> entry

-- | The inferable parameters that have not been replaced by a definition.
uninferredParameters :: [Decl Builtin] -> [UninferableParameter]
uninferredParameters decls =
  [(ident, p) | DefParameter (DefParameterInfo p ident Inferable _) <- decls]

inDeclarationOrder :: [Decl Builtin] -> [InvalidResource] -> [InvalidResource]
inDeclarationOrder decls resources = do
  let resourcesByIdent = Map.fromList [(ident, resource) | resource@(_, (ident, _), _) <- resources]
  mapMaybe ((`Map.lookup` resourcesByIdent) . identifierOf) decls
