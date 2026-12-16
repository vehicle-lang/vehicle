module Vehicle.Compile.ExpandResources.Core where

import Control.Exception (IOException, try)
import Control.Monad.Except (MonadError (..))
import Control.Monad.State
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (DatasetElementType (..), DatasetType (..), NetworkName, ParameterType (..))
import Vehicle.Data.Builtin.Standard (Builtin)
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface.Patterns
import Vehicle.Data.Variable.Free.Context (FreeContextT, MonadFreeContext, runFreshFreeContextT)
import Vehicle.Verify.Core

--------------------------------------------------------------------------------
-- Context

type NetworkContext = Map NetworkName NetworkContextInfo

lookupNetworkInfo :: NetworkName -> NetworkContext -> NetworkContextInfo
lookupNetworkInfo name ctx = do
  case Map.lookup name ctx of
    Nothing -> developerError $ "Expecting" <+> quotePretty name <+> "to be a @network"
    Just info -> info

--------------------------------------------------------------------------------
-- Resource contexts

type InferableParameterEntry = (DeclProvenance, ExternalResource, Int)

type InferableParameterContext = Map Identifier (Provenance, Type Builtin, Maybe InferableParameterEntry)

type ExplicitParameterContext = Map Identifier (Thunk Builtin)

--------------------------------------------------------------------------------
-- The resource monad

data ExpandResourcesState = ExpandResourcesState
  { networkCtx :: NetworkContext,
    inferableParamCtx :: InferableParameterContext,
    nonInferableParamCtx :: ExplicitParameterContext,
    missingResources :: [MissingResource],
    -- | The resources that were provided but found to be invalid, along with
    -- the reasons why, in reverse order of declaration.
    invalidResources :: [InvalidResource],
    -- | The parameters whose values cannot be checked until all the resources
    -- have been read, in reverse order of declaration.
    deferredParameters :: [DeferredParameter],
    unusedResources :: Resources,
    -- | Integrity information for the network files read so far.
    networkIntegrityInfo :: Map Name ResourceIntegrityInfo,
    -- | Integrity information for the dataset files read so far.
    datasetIntegrityInfo :: Map Name ResourceIntegrityInfo
  }

initialExpandResourcesState :: Resources -> ExpandResourcesState
initialExpandResourcesState resources =
  ExpandResourcesState
    { networkCtx = mempty,
      inferableParamCtx = mempty,
      nonInferableParamCtx = mempty,
      missingResources = mempty,
      invalidResources = mempty,
      deferredParameters = mempty,
      unusedResources = resources,
      networkIntegrityInfo = mempty,
      datasetIntegrityInfo = mempty
    }

-- | The monad in which the resources are read in and checked.
type MonadResource m =
  ( MonadLogger m,
    MonadError (NonEmpty ResourceError) m
  )

type MonadExpandResources m =
  ( MonadResource m,
    MonadState ExpandResourcesState m,
    MonadFreeContext Builtin m
  )

runExpandResourcesT ::
  (Monad m) =>
  Resources ->
  StateT ExpandResourcesState (FreeContextT Builtin m) a ->
  m (a, ExpandResourcesState)
runExpandResourcesT resources action =
  runFreshFreeContextT (Proxy @Builtin) $
    runStateT action (initialExpandResourcesState resources)

getExplicitParameterContext ::
  (MonadExpandResources m) =>
  m ExplicitParameterContext
getExplicitParameterContext = gets nonInferableParamCtx

getInferableParameterContext ::
  (MonadExpandResources m) =>
  m InferableParameterContext
getInferableParameterContext = gets inferableParamCtx

isInferableParameter ::
  (MonadExpandResources m) =>
  Identifier ->
  m Bool
isInferableParameter ident =
  Map.member ident <$> getInferableParameterContext

noteInferableParameter ::
  (MonadExpandResources m) =>
  Provenance ->
  Identifier ->
  Type Builtin ->
  m ()
noteInferableParameter p ident paramType =
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState
      { inferableParamCtx = Map.insert ident (p, paramType, Nothing) inferableParamCtx,
        ..
      }

findNonInferableParameterValue ::
  (MonadExpandResources m) =>
  Provenance ->
  Identifier ->
  m (Maybe String)
findNonInferableParameterValue p ident = do
  ExpandResourcesState {unusedResources = Resources {..}, ..} <- get
  let (maybeResult, unusedParameters) = deleteAndGet (nameOf ident) parameters
  case maybeResult of
    Nothing -> do
      put $
        ExpandResourcesState
          { unusedResources = Resources {..},
            missingResources = (Parameter, (ident, p)) : missingResources,
            ..
          }
      return Nothing
    Just result -> do
      put $
        ExpandResourcesState
          { unusedResources = Resources {parameters = unusedParameters, ..},
            ..
          }
      return $ Just result

noteNonInferableParameter ::
  (MonadExpandResources m) =>
  Identifier ->
  Thunk Builtin ->
  m ()
noteNonInferableParameter ident value =
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState
      { nonInferableParamCtx = Map.insert ident value nonInferableParamCtx,
        ..
      }

findDatasetValue ::
  (MonadExpandResources m) =>
  Provenance ->
  Identifier ->
  m (Maybe FilePath)
findDatasetValue p ident = do
  ExpandResourcesState {unusedResources = Resources {..}, ..} <- get
  let (maybeResult, unusedDatasets) = deleteAndGet (nameOf ident) datasets
  case maybeResult of
    Nothing -> do
      put $
        ExpandResourcesState
          { unusedResources = Resources {..},
            missingResources = (Dataset, (ident, p)) : missingResources,
            ..
          }
      return Nothing
    Just result -> do
      put $
        ExpandResourcesState
          { unusedResources = Resources {datasets = unusedDatasets, ..},
            ..
          }
      return $ Just result

findNetworkValue ::
  (MonadExpandResources m) =>
  Provenance ->
  Identifier ->
  m (Maybe FilePath)
findNetworkValue p ident = do
  ExpandResourcesState {unusedResources = Resources {..}, ..} <- get
  let (maybeResult, unusedNetworks) = deleteAndGet (nameOf ident) networks
  case maybeResult of
    Nothing -> do
      put $
        ExpandResourcesState
          { unusedResources = Resources {..},
            missingResources = (Network, (ident, p)) : missingResources,
            ..
          }
      return Nothing
    Just result -> do
      put $
        ExpandResourcesState
          { unusedResources = Resources {networks = unusedNetworks, ..},
            ..
          }
      return $ Just result

-- | An index parameter whose size is an inferable parameter that was not
-- known when the parameter was read, along with the value provided for it.
type DeferredParameter = (DeclProvenance, Type Builtin, Identifier, String)

noteDeferredParameter ::
  (MonadExpandResources m) =>
  DeferredParameter ->
  m ()
noteDeferredParameter param =
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState
      { deferredParameters = param : deferredParameters,
        ..
      }

-- | Records that the value provided for the resource is invalid. Note that the
-- value was provided, and so is not recorded as an unused resource.
noteInvalidResource ::
  (MonadExpandResources m) =>
  ExternalResource ->
  DeclProvenance ->
  NonEmpty ResourceError ->
  m ()
noteInvalidResource resourceType decl@(ident, _) errs =
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState
      { invalidResources = (resourceType, decl, errs) : invalidResources,
        unusedResources = deleteResource resourceType (nameOf ident) unusedResources,
        ..
      }

addPossibleInferableParameterSolution ::
  (MonadExpandResources m) =>
  Identifier ->
  Provenance ->
  Type Builtin ->
  InferableParameterEntry ->
  m ()
addPossibleInferableParameterSolution ident p declType entry =
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState
      { inferableParamCtx = Map.insert ident (p, declType, Just entry) inferableParamCtx,
        ..
      }

noteNetwork ::
  (MonadExpandResources m) =>
  Identifier ->
  NetworkContextInfo ->
  m ()
noteNetwork ident details =
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState
      { networkCtx = Map.insert (nameOf ident) details networkCtx,
        ..
      }

-- | Reads the contents of the file provided for a network or dataset,
-- recording the resulting integrity information so that the file does not
-- need to be read a second time in order to generate its hash.
readResourceFile ::
  (MonadExpandResources m, MonadIO m) =>
  DeclProvenance ->
  ExternalResource ->
  FilePath ->
  m ByteString
readResourceFile decl@(ident, _) resourceType file = do
  result <- liftIO $ try @IOException (ByteString.readFile file)
  case result of
    Left ioExcept -> throwError [ResourceIOError decl resourceType ioExcept]
    Right contents -> do
      info <- mkResourceIntegrityInfo (nameOf ident) file contents
      let record = Map.insert (nameOf ident) info
      modify $ \ExpandResourcesState {..} -> case resourceType of
        Network -> ExpandResourcesState {networkIntegrityInfo = record networkIntegrityInfo, ..}
        Dataset -> ExpandResourcesState {datasetIntegrityInfo = record datasetIntegrityInfo, ..}
        Parameter -> ExpandResourcesState {..}
      return contents

fromParameterType :: ParameterType (Thunk Builtin) -> Thunk Builtin
fromParameterType typ = Forced $ case typ of
  ParameterBoolType -> IBoolType
  ParameterIndexType size -> IIndexType size
  ParameterRealType -> IRatType
  ParameterNatType -> INatType

fromDatasetType :: DatasetType (Thunk Builtin) (Thunk Builtin) -> Thunk Builtin
fromDatasetType typ = case typ of
  DatasetVectorType tElem n -> Forced $ IVectorType (fromDatasetType tElem) n
  DatasetListType tElem -> Forced $ IListType (fromDatasetType tElem)
  DatasetTensorType tElem sizeType -> Forced $ ITensorType (fromDatasetElementType tElem) sizeType
  DatasetRecordType ident _fields -> Forced $ VFreeVar ident []
  DatasetElementType t -> fromDatasetElementType t

fromDatasetElementType :: DatasetElementType (Thunk Builtin) -> Thunk Builtin
fromDatasetElementType typ = Forced $ case typ of
  DatasetRealType -> IRatType
  DatasetNatType -> INatType
  DatasetIndexType size -> IIndexType size
