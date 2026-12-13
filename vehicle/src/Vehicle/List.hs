module Vehicle.List
  ( ListOptions (..),
    list,
  )
where

import Control.Monad (unless)
import Control.Monad.Except (MonadError (..), runExceptT)
import Control.Monad.Reader (MonadReader, asks, runReaderT)
import Control.Monad.State (MonadState, execStateT, modify)
import Data.Aeson (ToJSON (..), genericToJSON)
import Data.List (partition)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text, pack)
import Data.Text qualified as Text
import GHC.Generics
import Vehicle.Backend.Loss.LogicCompilation (findAvailableLogics)
import Vehicle.Compile.Error (BackendError (MultiPropertyTraveralError), MultiPropertyTraveralError (..), ResourceError (NetworkTypeHasImplicitSizeTensor), VehicleError)
import Vehicle.Compile.ExpandResources (ExpandedResourcesResult (..), expandResources)
import Vehicle.Compile.Normalise.Builtin
import Vehicle.Compile.Normalise.Force (forceThunk)
import Vehicle.Compile.Normalise.TypedValue (TypeValue (..), toTypeValue)
import Vehicle.Compile.Prelude hiding (Dataset, Network, Parameter, datasets, name, networks, parameters)
import Vehicle.Compile.Print
import Vehicle.Compile.Print.Error (FormattableError (..), prettyCompileErrors)
import Vehicle.Compile.Resource (DatasetType, DimsSummary, NetworkType, ParameterType, SizeSummary, traverseDatasetType)
import Vehicle.Compile.Resource.Extract (getDatasetType, getNetworkType, getParameterType, summariseDims, summariseSize)
import Vehicle.Data.Builtin.Standard (Builtin (..))
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, addDeclEntryToContext, runFreshFreeContextT)
import Vehicle.Prelude.Logging.Instance
import Vehicle.Resource qualified as Resource (ExternalResource (..))
import Vehicle.TypeCheck (TypeCheckOptions (..), runCompileMonad, typeCheckUserProg)

--------------------------------------------------------------------------------
-- List mode

data ListOptions = ListOptions
  { specification :: FilePath,
    networkLocations :: NetworkLocations,
    datasetLocations :: DatasetLocations,
    parameterValues :: ParameterValues
  }
  deriving stock (Eq, Show)

list :: (MonadStdIO IO) => LoggingSettings -> OutputAsJSON -> ListOptions -> IO ()
list loggingSettings outputAsJSON ListOptions {..} = do
  -- Type check the program
  typedProg <-
    runCompileMonad loggingSettings outputAsJSON $
      fmap snd $
        -- The differentiable logics are roots of the program, so that those in
        -- the standard library are not removed and can therefore be listed.
        typeCheckUserProg findLogicDeclarations $
          TypeCheckOptions
            { specification = specification,
              secondaryTypeSystem = Nothing,
              declarationsToCompile = mempty
            }

  runCompileMonad loggingSettings outputAsJSON $ do
    -- Expand any of the provided resources as the set of properties may be
    -- dependent on e.g. dataset size. Note that not all resources have
    -- to be provided, so we don't check the list of missing resources.
    -- Any resources whose values are invalid are reported in the output,
    -- rather than causing the command to fail.
    let resources = Resources specification networkLocations datasetLocations parameterValues
    expandedResources@ExpandedResourcesResult {..} <- expandResources resources typedProg

    -- Search for entities. The declarations of the original program are used to
    -- find the entities, as any provided or inferred resources are replaced by
    -- ordinary definitions in the expanded program. The expanded declarations
    -- are used to evaluate the types of entities so the sizes in them are known
    -- wherever possible.
    let statuses = resourceStatuses expandedResources
    let unknown = unknownResourceSummaries unusedResources
    entities <- searchProg statuses unknown typedProg expandedProg
    logics <- logicSummaries typedProg

    -- Produce the output (at the moment only support JSON)
    programOutput $ prettyAsJSON $ entities {logics = logics}

--------------------------------------------------------------------------------
-- Output format
--------------------------------------------------------------------------------

data SpecificationSummary = SpecificationSummary
  { types :: [TypeSummary],
    networks :: [NetworkSummary],
    datasets :: [DatasetSummary],
    parameters :: [ParameterSummary],
    properties :: [PropertySummary],
    -- | The differentiable logics that can be used when compiling the
    -- specification to a loss function.
    logics :: [LogicSummary],
    -- | The provided resources that do not correspond to any declaration in
    -- the specification.
    unknownResources :: [UnknownResourceSummary]
  }
  deriving stock (Generic)

data NetworkSummary = NetworkSummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    networkType :: NetworkType DimsSummary,
    status :: ResourceStatus
  }
  deriving stock (Generic)

data DatasetSummary = DatasetSummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    datasetType :: DatasetType SizeSummary DimsSummary,
    status :: ResourceStatus
  }
  deriving stock (Generic)

data ParameterSummary = ParameterSummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    parameterType :: ParameterType SizeSummary,
    inferable :: Bool,
    status :: ResourceStatus
  }
  deriving stock (Generic)

data UnknownResourceSummary = UnknownResourceSummary
  { resourceType :: ExternalResource,
    name :: Text
  }
  deriving stock (Generic)

data PropertySummary = PropertySummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    dimensions :: Maybe TensorShape
  }
  deriving stock (Generic)

data LogicSummary = LogicSummary
  { -- | The name used to refer to the logic on the command line.
    name :: Text,
    -- | Whether the logic is built in to Vehicle, rather than defined in the
    -- specification.
    builtin :: Bool,
    -- | The location of the logic's declaration, if it is defined in the
    -- specification.
    provenance :: Maybe Provenance
  }
  deriving stock (Generic)

data TypeSummary = TypeSummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text
  }
  deriving stock (Generic)

instance ToJSON SpecificationSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON ResourceStatus where
  toJSON = genericToJSON jsonOptions

instance ToJSON UnknownResourceSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON NetworkSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON DatasetSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON ParameterSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON PropertySummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON LogicSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON TypeSummary where
  toJSON = genericToJSON jsonOptions

--------------------------------------------------------------------------------
-- Resource statuses

-- | The status of the value of a resource.
data ResourceStatus
  = -- | No value was provided for the resource (or, for an inferable
    -- parameter, its value could not be inferred).
    NotProvided
  | -- | The value provided for the resource is valid. Note that the contents
    -- of network files are not currently checked against their types.
    Provided
  | -- | The value of the inferable parameter was inferred from the values of
    -- other resources.
    Inferred
  | -- | The value provided for the resource is invalid.
    Invalid [VehicleError]
  deriving stock (Generic)

-- | The statuses of the resources whose values were not provided, or were found
-- to be invalid. Any other resource was either provided with a valid value or,
-- if it is an inferable parameter, had its value inferred.
type ResourceStatuses = Map Identifier ResourceStatus

resourceStatuses :: ExpandedResourcesResult -> ResourceStatuses
resourceStatuses ExpandedResourcesResult {..} = do
  let missingStatuses = [(ident, NotProvided) | (_, (ident, _)) <- missingResources]
  let uninferableStatuses = [(ident, NotProvided) | (ident, _) <- uninferableParameters]
  let invalidStatuses =
        [ (ident, Invalid (formatError <$> NonEmpty.toList errs))
          | (_, (ident, _), errs) <- invalidResources,
            not (all isUninferredNetworkSize errs)
        ]
  Map.fromList $ missingStatuses <> uninferableStatuses <> invalidStatuses
  where
    -- TODO the sizes of networks cannot yet be inferred, and so a network whose
    -- type depends on an inferable parameter whose value is not known is
    -- reported as provided, as the file itself cannot be checked anyway.
    isUninferredNetworkSize = \case
      NetworkTypeHasImplicitSizeTensor {} -> True
      _ -> False

lookupResourceStatus :: ResourceStatuses -> Identifier -> ResourceStatus -> ResourceStatus
lookupResourceStatus statuses ident defaultStatus =
  Map.findWithDefault defaultStatus ident statuses

unknownResourceSummaries :: Resources -> [UnknownResourceSummary]
unknownResourceSummaries (Resources _ unknownNetworks unknownDatasets unknownParameters) = do
  let networkSummaries = [UnknownResourceSummary Resource.Network n | n <- Map.keys unknownNetworks]
  let datasetSummaries = [UnknownResourceSummary Resource.Dataset n | n <- Map.keys unknownDatasets]
  let parameterSummaries = [UnknownResourceSummary Resource.Parameter n | n <- Map.keys unknownParameters]
  networkSummaries <> datasetSummaries <> parameterSummaries

--------------------------------------------------------------------------------
-- Differentiable logics

-- | The declarations of all the differentiable logics in the program.
findLogicDeclarations :: (MonadLogger m) => Prog Builtin -> m (Set Identifier)
findLogicDeclarations prog = Set.fromList . fmap fst <$> findAvailableLogics prog

-- | Summarises the differentiable logics that can be selected when compiling
-- the specification to a loss function: those built in to Vehicle (i.e.
-- declared in the standard library), followed by those declared in the
-- specification itself.
logicSummaries :: (MonadLogger m) => Prog Builtin -> m [LogicSummary]
logicSummaries prog = do
  logics <- findAvailableLogics prog
  let (builtinLogics, customLogics) = partition (isStdlibIdent . fst) logics
  let builtinSummaries = [LogicSummary (nameOf ident) True Nothing | (ident, _) <- builtinLogics]
  let customSummaries = [LogicSummary (nameOf ident) False (Just p) | (ident, p) <- customLogics]
  return $ builtinSummaries <> customSummaries

--------------------------------------------------------------------------------
-- Utility methods

type MonadList m =
  ( MonadLogger m,
    MonadStdIO m,
    MonadReader ResourceStatuses m,
    MonadState SpecificationSummary m,
    MonadFreeContext Builtin m
  )

-- | Print all the listable entities in the program, given the program before
-- and after the expansion of resources.
searchProg ::
  (MonadLogger m, MonadStdIO m) =>
  ResourceStatuses ->
  [UnknownResourceSummary] ->
  Prog Builtin ->
  Prog Builtin ->
  m SpecificationSummary
searchProg statuses unknown (Main decls) (Main expandedDecls) = do
  let initialSummary = SpecificationSummary mempty mempty mempty mempty mempty mempty unknown
  unless (length decls == length expandedDecls) $
    developerError "Expected the expansion of resources to preserve the number of declarations"
  let declPairs = zip decls expandedDecls
  summary <-
    runFreshFreeContextT (Proxy @Builtin) $
      flip runReaderT statuses $
        execStateT (searchDecls declPairs) initialSummary
  return $
    SpecificationSummary
      { types = reverse $ types summary,
        networks = reverse $ networks summary,
        datasets = reverse $ datasets summary,
        parameters = reverse $ parameters summary,
        properties = reverse $ properties summary,
        logics = logics summary,
        unknownResources = unknownResources summary
      }

-- | Searches each declaration of the original program, adding the
-- corresponding expanded declaration to the context afterwards.
searchDecls :: (MonadList m) => [(Decl Builtin, Decl Builtin)] -> m ()
searchDecls = \case
  [] -> return ()
  (d, expandedD) : ds -> do
    searchDecl d
    addDeclEntryToContext expandedD $ searchDecls ds

searchDecl :: (MonadList m) => Decl Builtin -> m ()
searchDecl decl = do
  case decl of
    DefAbstract p ident sort typ -> do
      let normType = Unforced emptyBoundEnv typ
      case sort of
        NetworkDef -> addNetwork p ident typ
        DatasetDef -> addDataset p ident normType
        ParameterDef s -> addParameter p ident normType s
        BuiltinDef -> return ()
    DefFunction p ident sort typ body
      | isAnnotatedAsProperty sort -> addProperty p ident (Unforced emptyBoundEnv typ)
      | isTypeDeclSort sort -> addType p ident (Unforced emptyBoundEnv body)
      | otherwise -> return ()
    DefRecord {} -> return ()
    DefEnum p ident constructors -> addEnum p ident (fmap snd constructors)

addEnum :: (MonadList m) => Provenance -> Identifier -> [Name] -> m ()
addEnum p ident constructors = do
  let summary =
        TypeSummary
          { provenance = p,
            name = nameOf ident,
            typeText = Text.intercalate " | " constructors
          }
  modify $ \s -> s {types = summary : types s}

addType :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> m ()
addType p ident body = do
  let summary =
        TypeSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText body
          }
  modify $ \s -> s {types = summary : types s}

addNetwork :: (MonadList m) => Provenance -> Identifier -> Type Builtin -> m ()
addNetwork p ident typ = do
  structuredType <- summariseNetworkType typ
  status <- asks $ \statuses -> lookupResourceStatus statuses ident Provided
  let summary =
        NetworkSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText (Unforced emptyBoundEnv typ),
            networkType = structuredType,
            status = status
          }
  modify $ \s -> s {networks = summary : networks s}

addDataset :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> m ()
addDataset p ident typ = do
  structuredType <- traverseDatasetType summariseSize summariseDims =<< getDatasetType typ
  status <- asks $ \statuses -> lookupResourceStatus statuses ident Provided
  let summary =
        DatasetSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText typ,
            datasetType = structuredType,
            status = status
          }
  modify $ \s -> s {datasets = summary : datasets s}

addParameter :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> ParameterSort -> m ()
addParameter p ident typ sort = do
  structuredType <- traverse summariseSize =<< getParameterType typ
  let defaultStatus = if isInferable sort then Inferred else Provided
  status <- asks $ \statuses -> lookupResourceStatus statuses ident defaultStatus
  let summary =
        ParameterSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText typ,
            parameterType = structuredType,
            inferable = isInferable sort,
            status = status
          }
  modify $ \s -> s {parameters = summary : parameters s}

addProperty :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> m ()
addProperty p ident typ = do
  dimensions <- searchPropertyDecl (ident, p) typ
  let summary =
        PropertySummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText typ,
            dimensions = dimensions
          }
  modify $ \s -> s {properties = summary : properties s}

searchPropertyDecl :: (MonadList m) => DeclProvenance -> UnforcedType Builtin -> m (Maybe TensorShape)
searchPropertyDecl prov declType = do
  traversalErrorOrResult <- runFreshNameBoundContextT $ runExceptT $ go declType

  case traversalErrorOrResult of
    Right result -> return $ Just result
    Left err -> do
      let mkActualError = fatalError $ prettyCompileErrors True [MultiPropertyTraveralError prov err]
      case err of
        UnsupportedVectorDimension {} -> return Nothing
        UnsupportedTensorDimensions {} -> return Nothing
        UnsupportedVectorValue {} -> mkActualError
        UnreducableTensorValue {} -> mkActualError
        UnreducableType {} -> mkActualError
  where
    go :: (MonadNameContext m, MonadError MultiPropertyTraveralError m, MonadFreeContext Builtin m) => UnforcedType Builtin -> m [Int]
    go typ = do
      forcedType <- forceThunk typ
      case toTypeValue forcedType of
        VVectorType elemType dimValue -> do
          maybeDim <- getDim dimValue
          case maybeDim of
            Nothing -> throwError $ UnsupportedVectorDimension dimValue
            Just dim -> (dim :) <$> go elemType
        VTensorType _elemType dimsValue -> do
          maybeDims <- getDims dimsValue
          case maybeDims of
            Nothing -> throwError $ UnsupportedTensorDimensions dimsValue
            Just dims -> return dims
        _ -> throwError $ UnreducableType typ

-- | Calculates the structured type of a network.
summariseNetworkType :: (MonadList m) => Type Builtin -> m (NetworkType DimsSummary)
summariseNetworkType typ =
  runFreshNameBoundContextT $ getNetworkType (const summariseDims) typ

entityTypeText :: UnforcedType Builtin -> Text
entityTypeText entityType = pack $ show $ prettyFriendlyEmptyCtx entityType
