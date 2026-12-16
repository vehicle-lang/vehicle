module Vehicle.Compile.ExpandResources
  ( ExpandedResourcesResult (..),
    expandResources,
    resourceErrors,
  )
where

import Control.Monad
import Control.Monad.Except (MonadError (..), runExceptT)
import Control.Monad.IO.Class
import Control.Monad.State (gets)
import Control.Monad.Writer.Strict (MonadWriter (..), WriterT (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set qualified as Set
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.ExpandResources.Dataset
import Vehicle.Compile.ExpandResources.Network
import Vehicle.Compile.ExpandResources.Parameter
import Vehicle.Compile.Normalise.Quote
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print.Warning ()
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
    -- | The inferable parameters whose values could not be inferred.
    uninferableParameters :: [UninferableParameter],
    -- | The resources whose provided values were found to be invalid, in order
    -- of declaration. Their declarations are left as they were in the program,
    -- as if their values had not been provided.
    invalidResources :: [InvalidResource],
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
expandResources resources prog =
  logCompilerSection2 MinDetail "expansion of external resources" $ do
    logDebug MidDetail $ "Provided resources:" <> lineIndent (pretty resources)

    errorOrResult <- runExceptT $ runExpandResourcesT resources (readResourcesInProg prog)
    (progWithoutResources, ExpandResourcesState {..}) <- case errorOrResult of
      Left errs -> throwError $ fmap ResourceError errs
      Right result -> return result

    checkForUnusedResources unusedResources

    (finalProg, uninferableParameters) <- fillInInferableParametersInProg inferableParamCtx progWithoutResources
    integrityInfo <-
      generateResourcesIntegrityInfo
        (specification resources)
        (Map.elems networkIntegrityInfo)
        (Map.elems datasetIntegrityInfo)
        (parameters resources)
    return $
      ExpandedResourcesResult
        { expandedProg = finalProg,
          networkContext = networkCtx,
          integrityInfo = integrityInfo,
          missingResources = missingResources,
          uninferableParameters = uninferableParameters,
          invalidResources = reverse invalidResources,
          unusedResources = unusedResources
        }

-- | The errors for all the resources whose provided values are invalid.
resourceErrors :: ExpandedResourcesResult -> [ResourceError]
resourceErrors ExpandedResourcesResult {..} =
  concatMap (\(_, _, errs) -> NonEmpty.toList errs) invalidResources

mkFunctionDefFromResource ::
  Provenance ->
  Identifier ->
  Type Builtin ->
  Thunk Builtin ->
  Decl Builtin
mkFunctionDefFromResource p ident typ normValue = do
  let sort = FunctionDecl 0 Nothing
  let body = unnormalise 0 normValue
  DefFunction p ident sort typ body

-- | The definitions of the inferable parameters whose values have been
-- inferred so far.
solvedInferableParameters :: InferableParameterContext -> Map Identifier (Decl Builtin)
solvedInferableParameters = Map.mapMaybeWithKey $ \ident -> \case
  (_, declType, Just ((_, inferProv), _, v)) ->
    Just $ mkFunctionDefFromResource inferProv ident declType (Forced $ INatLiteral v)
  _ -> Nothing

--------------------------------------------------------------------------------
-- 1st pass - reading in resources

-- | Goes through the program finding all
-- the resources, comparing the data against the type in the spec, and making
-- note of the values for implicit parameters.
readResourcesInProg :: (MonadIO m, MonadExpandResources m) => Prog Builtin -> m (Prog Builtin)
readResourcesInProg (Main ds) = do
  decls <- readResourcesInDecls ds
  -- Now that all the resources have been read, the values of all the inferable
  -- parameters that can be inferred are known, and so the parameters whose
  -- types depend on them can be checked.
  deferredParams <- gets deferredParameters
  maybeCheckedParams <- traverse readDeferredParameter (reverse deferredParams)
  let checkedParamDecls = Map.fromList (catMaybes maybeCheckedParams)
  -- Replace the declarations of the deferred parameters whose values were
  -- successfully checked with their definitions.
  let replaceIfChecked decl = Map.findWithDefault decl (identifierOf decl) checkedParamDecls
  return $ Main $ fmap replaceIfChecked decls

readDeferredParameter ::
  (MonadExpandResources m) =>
  DeferredParameter ->
  m (Maybe (Identifier, Decl Builtin))
readDeferredParameter (decl@(ident, p), typ, sizeIdent, value) =
  recoverFromInvalidResource Parameter decl $ do
    maybeValue <- parseDeferredIndexValue decl sizeIdent value
    forM maybeValue $ \parameterValue -> do
      noteNonInferableParameter ident parameterValue
      return (ident, mkFunctionDefFromResource p ident typ parameterValue)

-- | If the value provided for the resource is invalid then the errors are
-- recorded, and `Nothing` is returned as if no value were provided. Any changes
-- to the state made whilst reading it are discarded.
recoverFromInvalidResource ::
  (MonadExpandResources m) =>
  ExternalResource ->
  DeclProvenance ->
  m (Maybe a) ->
  m (Maybe a)
recoverFromInvalidResource resourceType decl action =
  action `catchError` \errs -> do
    noteInvalidResource resourceType decl errs
    return Nothing

readResourcesInDecls :: (MonadIO m, MonadExpandResources m) => [Decl Builtin] -> m [Decl Builtin]
readResourcesInDecls = \case
  [] -> return []
  decl : decls -> do
    solvedBefore <- solvedInferableParameters <$> getInferableParameterContext
    newDecl <- readResourceInDecl decl
    solvedAfter <- solvedInferableParameters <$> getInferableParameterContext
    -- Any inferable parameters whose values were inferred while reading this
    -- declaration are added to the context as definitions, so that they are
    -- reduced when normalising the types of subsequent declarations.
    let newlySolved = Map.elems $ Map.difference solvedAfter solvedBefore
    decls' <-
      addDeclToContext newDecl $
        foldr addDeclToContext (readResourcesInDecls decls) newlySolved
    return $ newDecl : decls'

readResourceInDecl :: (MonadIO m, MonadExpandResources m) => Decl Builtin -> m (Decl Builtin)
readResourceInDecl decl = case decl of
  DefAbstract p ident defType declType -> do
    maybeNewDecl <- case defType of
      BuiltinDef {} -> return Nothing
      ParameterDef sort -> recoverFromInvalidResource Parameter (ident, p) $ readParameter p ident declType sort
      DatasetDef -> recoverFromInvalidResource Dataset (ident, p) $ readDataset p ident declType
      NetworkDef -> recoverFromInvalidResource Network (ident, p) $ readNetwork p ident declType
    -- If the resource was invalid, then the declaration is left as it is.
    return $ fromMaybe decl maybeNewDecl
  _ -> return decl

readParameter ::
  (MonadIO m, MonadExpandResources m) =>
  Provenance ->
  Identifier ->
  Type Builtin ->
  ParameterSort ->
  m (Maybe (Decl Builtin))
readParameter p ident typ = \case
  Inferable -> do
    noteInferableParameter p ident typ
    return Nothing
  NonInferable -> do
    maybeParameterString <- findNonInferableParameterValue p ident
    case maybeParameterString of
      Nothing -> return Nothing
      Just parameterString -> do
        parsedValue <- parseParameterValue (ident, p) typ parameterString
        case parsedValue of
          ParsedValue parameterValue -> do
            noteNonInferableParameter ident parameterValue
            return $ Just $ mkFunctionDefFromResource p ident typ parameterValue
          DeferredIndexValue sizeIdent -> do
            -- The declaration is replaced once its value has been checked.
            noteDeferredParameter ((ident, p), typ, sizeIdent, parameterString)
            return Nothing

readDataset ::
  (MonadIO m, MonadExpandResources m) =>
  Provenance ->
  Identifier ->
  Type Builtin ->
  m (Maybe (Decl Builtin))
readDataset p ident typ = do
  maybeFile <- findDatasetValue p ident
  forM maybeFile $ \file -> do
    datasetExpr <- parseDataset (ident, p) typ file
    return $ mkFunctionDefFromResource p ident typ datasetExpr

readNetwork ::
  (MonadIO m, MonadExpandResources m) =>
  Provenance ->
  Identifier ->
  Type Builtin ->
  m (Maybe (Decl Builtin))
readNetwork p ident typ = do
  maybeFile <- findNetworkValue p ident
  case maybeFile of
    Nothing -> return Nothing
    Just file -> do
      -- We doen't currently use the contents of the network itself, but reading it
      -- here both checks that it exists and generates its integrity hash.
      _ <- readResourceFile (ident, p) Network file
      networkType <- checkNetwork (ident, p) typ file
      noteNetwork ident networkType
      return Nothing

--------------------------------------------------------------------------------
-- 2nd pass - reading in resources

fillInInferableParametersInProg ::
  (MonadLogger m) =>
  InferableParameterContext ->
  Prog Builtin ->
  m (Prog Builtin, [UninferableParameter])
fillInInferableParametersInProg ctx prog =
  runWriterT (traverseDecls (fillInInferableParametersInDecl ctx) prog)

fillInInferableParametersInDecl ::
  (MonadLogger m, MonadWriter [UninferableParameter] m) =>
  InferableParameterContext ->
  Decl Builtin ->
  m (Decl Builtin)
fillInInferableParametersInDecl ctx decl = case decl of
  DefAbstract p ident (ParameterDef Inferable) _declType -> do
    case Map.lookup ident (solvedInferableParameters ctx) of
      Just inferredDecl -> do
        logDebug MaxDetail $ "Inferred the value of" <+> quotePretty ident
        return inferredDecl
      _ -> do
        tell [(ident, p)]
        return decl
  _ -> return decl

--------------------------------------------------------------------------------
-- Warnings

checkForUnusedResources ::
  (MonadLogger m) =>
  Resources ->
  m ()
checkForUnusedResources Resources {..} = do
  warnIfUnusedResources Parameter parameters
  warnIfUnusedResources Dataset datasets
  warnIfUnusedResources Network networks

warnIfUnusedResources ::
  (MonadLogger m) =>
  ExternalResource ->
  Map Name b ->
  m ()
warnIfUnusedResources resourceType notFound = do
  let unusedNames = Map.keysSet notFound
  when (Set.size unusedNames > 0) $
    logWarning $
      UnusedResources resourceType unusedNames
