module Vehicle.Compile.ExpandResources.Core where

import Control.Exception (IOException, try)
import Control.Monad.Except (MonadError (..))
import Control.Monad.State
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Error
import Vehicle.Compile.Normalise.Force (forceThunk)
import Vehicle.Compile.Normalise.TypedValue (DimensionsValue (..), NatValue (..), toDimensionsValue, toNatValue)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (DatasetElementType (..), DatasetType (..), NetworkName)
import Vehicle.Data.Builtin.Standard (Builtin)
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface.Patterns
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)
import Vehicle.Data.Variable.Free.Context (FreeContextT, MonadFreeContext, runFreshFreeContextT)
import Vehicle.Verify.Core

--------------------------------------------------------------------------------
-- Context

type NetworkContext = Map NetworkName NetworkContextInfo

lookupNetworkInfo :: NetworkName -> NetworkContext -> NetworkContextInfo
lookupNetworkInfo name ctx = do
  case Map.lookup name ctx of
    Nothing -> developerError $ "Expecting" <+> quotePretty name <+> "to be a network"
    Just info -> info

--------------------------------------------------------------------------------
-- Resource contexts

type InferableParameterEntry = (DeclProvenance, ExternalResource, Int)

type InferableParameterContext = Map Identifier (Provenance, Type Builtin, Maybe InferableParameterEntry)

--------------------------------------------------------------------------------
-- The resource monad

data ExpandResourcesState = ExpandResourcesState
  { networkCtx :: NetworkContext,
    inferableParamCtx :: InferableParameterContext,
    missingResources :: [MissingResource],
    -- | The resources that were provided but found to be invalid, along with
    -- the reasons why.
    invalidResources :: [InvalidResource],
    -- | The resources that were provided but could not be checked, as their types
    -- depend on inferable parameters whose values could not be inferred.
    uncheckedResources :: [InvalidResource],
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
      missingResources = mempty,
      invalidResources = mempty,
      uncheckedResources = mempty,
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

-- | Finds the value provided for the resource, if any. This is the path of the
-- file for networks and datasets.
findResourceValue ::
  (MonadExpandResources m) =>
  ExternalResource ->
  DeclProvenance ->
  m (Maybe String)
findResourceValue resourceType decl@(ident, _) = do
  let name = nameOf ident
  maybeValue <- takeProvidedValue resourceType name
  unless (isJust maybeValue) $
    noteMissingResource (MissingResource resourceType decl (name :| []))
  return maybeValue

-- | Finds the value provided under the given name, if any, and records that it
-- has been used.
takeProvidedValue ::
  (MonadExpandResources m) =>
  ExternalResource ->
  Name ->
  m (Maybe String)
takeProvidedValue resourceType name = do
  maybeValue <- gets (lookupResource resourceType name . unusedResources)
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState {unusedResources = deleteResource resourceType name unusedResources, ..}
  return maybeValue

noteMissingResource :: (MonadExpandResources m) => MissingResource -> m ()
noteMissingResource resource =
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState {missingResources = resource : missingResources, ..}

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

-- | Records that the value provided for the resource could not be checked.
noteUncheckedResource ::
  (MonadExpandResources m) =>
  ExternalResource ->
  DeclProvenance ->
  NonEmpty ResourceError ->
  m ()
noteUncheckedResource resourceType decl errs =
  modify $ \ExpandResourcesState {..} ->
    ExpandResourcesState
      { uncheckedResources = (resourceType, decl, errs) : uncheckedResources,
        ..
      }

-- | Records the value of an inferable parameter that was found when reading a
-- resource, throwing an error if it contradicts the value that was inferred
-- from an earlier one. Does nothing if it is not an inferable parameter.
noteInferredValue ::
  (MonadExpandResources m) =>
  Identifier ->
  InferableParameterEntry ->
  m ()
noteInferredValue ident newEntry@(_, _, newValue) = do
  inferableParams <- getInferableParameterContext
  case Map.lookup ident inferableParams of
    Nothing -> return ()
    Just (p, declType, Nothing) ->
      modify $ \ExpandResourcesState {..} ->
        ExpandResourcesState
          { inferableParamCtx = Map.insert ident (p, declType, Just newEntry) inferableParamCtx,
            ..
          }
    Just (_, _, Just existingEntry@(_, _, existingValue))
      | existingValue == newValue -> return ()
      | otherwise -> throwError [InferableParameterContradictory ident existingEntry newEntry]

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
-- need to be read a second time in order to generate its hash. The name is the
-- one that the file was provided under.
readResourceFile ::
  (MonadExpandResources m, MonadIO m) =>
  DeclProvenance ->
  ExternalResource ->
  Name ->
  FilePath ->
  m ByteString
readResourceFile decl resourceType name file = do
  result <- liftIO $ try @IOException (ByteString.readFile file)
  case result of
    Left ioExcept -> throwError [ResourceIOError decl resourceType ioExcept]
    Right contents -> do
      info <- mkResourceIntegrityInfo name file contents
      let record = Map.insert name info
      modify $ \ExpandResourcesState {..} -> case resourceType of
        Network -> ExpandResourcesState {networkIntegrityInfo = record networkIntegrityInfo, ..}
        Dataset -> ExpandResourcesState {datasetIntegrityInfo = record datasetIntegrityInfo, ..}
        Parameter -> ExpandResourcesState {..}
      return contents

fromDatasetType :: DatasetType (Thunk Builtin) (Thunk Builtin) -> Thunk Builtin
fromDatasetType typ = case typ of
  DatasetTensorType tElem sizeType -> Forced $ ITensorType (fromDatasetElementType tElem) sizeType
  DatasetRecordType ident _fields -> Forced $ VFreeVar ident []
  DatasetElementType t -> fromDatasetElementType t

fromDatasetElementType :: DatasetElementType (Thunk Builtin) -> Thunk Builtin
fromDatasetElementType typ = Forced $ case typ of
  DatasetRealType -> IRatType
  DatasetNatType -> INatType
  DatasetIndexType size -> IIndexType size

--------------------------------------------------------------------------------
-- Dimensions

-- | The size of a dimension in the type of a network or dataset, before the
-- values of the inferable parameters are known.
data ResourceDim
  = KnownDim Int
  | InferableDim Identifier
  | -- | Any other expression that cannot be reduced to a number.
    OpaqueDim

-- | The dimensions of a tensor, or `Nothing` if their number is not known.
type ResourceDims = Maybe [ResourceDim]

getResourceDim :: (MonadExpandResources m) => Thunk Builtin -> m ResourceDim
getResourceDim dim = do
  forcedDim <- runFreshNameBoundContextT $ forceThunk dim
  case toNatValue forcedDim of
    VNatLiteral n -> return $ KnownDim n
    VNatParameter ident -> do
      inferable <- isInferableParameter ident
      return $ if inferable then InferableDim ident else OpaqueDim
    _ -> return OpaqueDim

getResourceDims :: (MonadExpandResources m) => UnforcedDims Builtin -> m ResourceDims
getResourceDims dims = do
  forcedDims <- runFreshNameBoundContextT $ forceThunk dims
  case toDimensionsValue forcedDims of
    VDimsNil -> return $ Just []
    VDimsCons dim rest -> do
      size <- getResourceDim dim
      fmap (size :) <$> getResourceDims rest
    _ -> return Nothing
