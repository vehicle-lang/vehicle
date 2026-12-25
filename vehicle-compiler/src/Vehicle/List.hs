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
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text, pack)
import Data.Text qualified as Text
import GHC.Generics
import Vehicle.Backend.Loss.LogicCompilation (findAvailableLogics)
import Vehicle.Compile.Dependency (createAdjacencyGraph, topologicalSort)
import Vehicle.Compile.Error (BackendError (MultiPropertyTraveralError), MultiPropertyTraveralError (..), VehicleError)
import Vehicle.Compile.ExpandResources (ExpandedResourcesResult (..), expandResources)
import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Force (forceThunk)
import Vehicle.Compile.Normalise.TypedValue (TypeValue (..), toTypeValue)
import Vehicle.Compile.Prelude hiding (Dataset, Network, Parameter, datasets, name, networks, parameters)
import Vehicle.Compile.Print
import Vehicle.Compile.Print.Error (FormattableError (..), prettyCompileErrors)
import Vehicle.Compile.Resource (DatasetType, DimsSummary, NetworkType, ParameterType, SizeSummary, TensorRepresentation, traverseDatasetType)
import Vehicle.Compile.Resource.Extract (getDatasetType, getNetworkType, getParameterType, getTensorRepresentation, summariseDims, summariseSize)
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
    let env = ListEnv statuses (resourceDependencies typedProg)
    (entities, parameterSummaries) <- searchProg env unknown typedProg expandedProg
    logics <- logicSummaries env parameterSummaries typedProg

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
    batchDimensions :: Int,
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
    dimensions :: Maybe TensorShape,
    -- | The names of the resources that the declaration depends on, directly
    -- or via the declarations that it refers to.
    dependencies :: [Text]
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
    provenance :: Maybe Provenance,
    -- | The parameters that the logic depends on, directly or via the
    -- declarations that it refers to, in the order in which they are declared.
    parameters :: [LogicParameterSummary]
  }
  deriving stock (Generic)

-- | A parameter that a differentiable logic depends on.
data LogicParameterSummary = LogicParameterSummary
  { name :: Text,
    typeText :: Text,
    parameterType :: ParameterType SizeSummary,
    -- | Whether the parameter is declared in the standard library, rather
    -- than in the specification. Only the parameters declared in the
    -- specification are also listed in its `parameters`.
    builtin :: Bool
  }
  deriving stock (Generic)

data TypeSummary = TypeSummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    -- | The representation of the type as a tensor, if it is tensor-like
    -- (i.e. a tensor, a tensor record or a tensor of them).
    tensorRepresentation :: Maybe (TensorRepresentation () DimsSummary)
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

instance ToJSON LogicParameterSummary where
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
  | -- | The value provided for the resource is valid.
    Provided
  | -- | The value of the inferable parameter, inferred from the values of
    -- other resources.
    Inferred Int
  | -- | The value provided for the resource is invalid.
    Invalid [VehicleError]
  deriving stock (Generic)

-- | The statuses of the resources whose values were not provided, were found
-- to be invalid, or were inferred. Any other resource was provided with a
-- valid value.
type ResourceStatuses = Map Identifier ResourceStatus

resourceStatuses :: ExpandedResourcesResult -> ResourceStatuses
resourceStatuses ExpandedResourcesResult {..} = do
  let missingStatuses = [(ident, NotProvided) | (_, (ident, _)) <- missingResources]
  let inferredStatuses = [(ident, Inferred value) | (ident, value) <- Map.toList inferredParameters]
  let uninferableStatuses = [(ident, NotProvided) | (ident, _) <- uninferableParameters]
  let invalidStatuses =
        [ (ident, Invalid (formatError <$> NonEmpty.toList errs))
          | (_, (ident, _), errs) <- invalidResources
        ]
  -- The unchecked resources are reported as provided, as the missing values of
  -- the inferable parameters may come from another resource.
  Map.fromList $ missingStatuses <> inferredStatuses <> uninferableStatuses <> invalidStatuses

lookupResourceStatus :: ResourceStatuses -> Identifier -> ResourceStatus
lookupResourceStatus statuses ident =
  Map.findWithDefault Provided ident statuses

unknownResourceSummaries :: Resources -> [UnknownResourceSummary]
unknownResourceSummaries (Resources _ unknownNetworks unknownDatasets unknownParameters) = do
  let networkSummaries = [UnknownResourceSummary Resource.Network n | n <- Map.keys unknownNetworks]
  let datasetSummaries = [UnknownResourceSummary Resource.Dataset n | n <- Map.keys unknownDatasets]
  let parameterSummaries = [UnknownResourceSummary Resource.Parameter n | n <- Map.keys unknownParameters]
  networkSummaries <> datasetSummaries <> parameterSummaries

--------------------------------------------------------------------------------
-- Resource dependencies

-- | Computes the resources that a declaration in the program depends on,
-- directly or indirectly, in the order in which they are declared. The program
-- must be closed, i.e. contain every declaration that its declarations refer to.
resourceDependencies :: Prog Builtin -> Identifier -> [Identifier]
resourceDependencies (Main decls) ident = do
  let reachable = Set.fromList $ topologicalSort ident graph
  [i | i <- resources, i `Set.member` reachable]
  where
    graph = createAdjacencyGraph decls
    resources = [identifierOf decl | decl <- decls, isJust (resourceTypeOf decl)]

--------------------------------------------------------------------------------
-- Differentiable logics

-- | The declarations of all the differentiable logics in the program.
findLogicDeclarations :: (MonadLogger m) => Prog Builtin -> m (Set Identifier)
findLogicDeclarations prog = Set.fromList . fmap fst <$> findAvailableLogics prog

-- | Summarises the differentiable logics that can be selected when compiling
-- the specification to a loss function: those built in to Vehicle (i.e.
-- declared in the standard library), followed by those declared in the
-- specification itself.
logicSummaries ::
  (MonadLogger m) =>
  ListEnv ->
  Map Identifier LogicParameterSummary ->
  Prog Builtin ->
  m [LogicSummary]
logicSummaries ListEnv {..} parameterSummaries prog = do
  logics <- findAvailableLogics prog
  let (builtinLogics, customLogics) = partition (isStdlibIdent . fst) logics
  let builtinSummaries = [LogicSummary (nameOf ident) True Nothing (parametersOf ident) | (ident, _) <- builtinLogics]
  let customSummaries = [LogicSummary (nameOf ident) False (Just p) (parametersOf ident) | (ident, p) <- customLogics]
  return $ builtinSummaries <> customSummaries
  where
    -- Only parameters have summaries, so any other resources are omitted.
    parametersOf ident = mapMaybe (`Map.lookup` parameterSummaries) (dependenciesOf ident)

--------------------------------------------------------------------------------
-- Utility methods

-- | The information about the program needed to summarise its entities.
data ListEnv = ListEnv
  { statuses :: ResourceStatuses,
    dependenciesOf :: Identifier -> [Identifier]
  }

-- | The entities found so far.
data ListState = ListState
  { listSummary :: SpecificationSummary,
    -- | The summaries of all the parameters in the program, including those
    -- in the standard library, for listing the parameters of the logics.
    listParameterSummaries :: Map Identifier LogicParameterSummary
  }

type MonadList m =
  ( MonadLogger m,
    MonadStdIO m,
    MonadReader ListEnv m,
    MonadState ListState m,
    MonadFreeContext Builtin m
  )

modifySummary :: (MonadList m) => (SpecificationSummary -> SpecificationSummary) -> m ()
modifySummary f = modify $ \s -> s {listSummary = f (listSummary s)}

-- | Finds all the listable entities in the program, given the program before
-- and after the expansion of resources, along with the summaries of all the
-- parameters in the program.
searchProg ::
  (MonadLogger m, MonadStdIO m) =>
  ListEnv ->
  [UnknownResourceSummary] ->
  Prog Builtin ->
  Prog Builtin ->
  m (SpecificationSummary, Map Identifier LogicParameterSummary)
searchProg env unknown (Main decls) (Main expandedDecls) = do
  let initialSummary = SpecificationSummary mempty mempty mempty mempty mempty mempty unknown
  unless (length decls == length expandedDecls) $
    developerError "Expected the expansion of resources to preserve the number of declarations"
  let declPairs = zip decls expandedDecls
  ListState summary parameterSummaries <-
    runFreshFreeContextT (Proxy @Builtin) $
      flip runReaderT env $
        execStateT (searchDecls declPairs) (ListState initialSummary mempty)
  -- The entities are found in reverse order.
  let SpecificationSummary ts ns ds ps prs ls us = summary
  let orderedSummary = SpecificationSummary (reverse ts) (reverse ns) (reverse ds) (reverse ps) (reverse prs) ls us
  return (orderedSummary, parameterSummaries)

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
    DefPostulate {} -> return ()
    DefNetwork info -> addNetwork info
    DefDataset (DefDatasetInfo p ident typ) -> addDataset p ident (Unforced emptyBoundEnv typ)
    DefParameter (DefParameterInfo p ident sort typ) -> addParameter p ident (Unforced emptyBoundEnv typ) sort
    DefFunction (DefFunctionInfo p ident sort _ typ body)
      | isPropertySort sort -> addProperty p ident (Unforced emptyBoundEnv typ)
      | isTypeSynonymSort sort -> addType p ident typ (Unforced emptyBoundEnv body)
      | otherwise -> return ()
    DefRecord {} -> return ()
    DefEnum (DefEnumInfo p ident constructors) -> addEnum p ident (fmap snd constructors)

addEnum :: (MonadList m) => Provenance -> Identifier -> [Name] -> m ()
addEnum p ident constructors = do
  let summary =
        TypeSummary
          { provenance = p,
            name = nameOf ident,
            typeText = Text.intercalate " | " constructors,
            tensorRepresentation = Nothing
          }
  modifySummary $ \s -> s {types = summary : types s}

addType :: (MonadList m) => Provenance -> Identifier -> Type Builtin -> UnforcedType Builtin -> m ()
addType p ident typ body = do
  -- Only a type synonym without parameters defines a type, rather than a
  -- function from its parameters to a type.
  representation <- case typ of
    Universe {} -> runFreshNameBoundContextT $ getTensorRepresentation summariseDims body
    _ -> return Nothing
  let summary =
        TypeSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText body,
            tensorRepresentation = representation
          }
  modifySummary $ \s -> s {types = summary : types s}

addNetwork :: (MonadList m) => DefNetworkInfo (Type Builtin) -> m ()
addNetwork info = do
  let ident = defNetworkIdentifier info
  structuredType <- summariseNetworkType info
  status <- asks $ \ListEnv {..} -> lookupResourceStatus statuses ident
  let summary =
        NetworkSummary
          { provenance = defNetworkProvenance info,
            name = nameOf ident,
            typeText = entityTypeText (Unforced emptyBoundEnv (networkFunctionType info)),
            networkType = structuredType,
            batchDimensions = fromMaybe 0 (defNetworkBatchDimensions info),
            status = status
          }
  modifySummary $ \s -> s {networks = summary : networks s}

addDataset :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> m ()
addDataset p ident typ = do
  structuredType <- traverseDatasetType summariseSize summariseDims =<< getDatasetType typ
  status <- asks $ \ListEnv {..} -> lookupResourceStatus statuses ident
  let summary =
        DatasetSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText typ,
            datasetType = structuredType,
            status = status
          }
  modifySummary $ \s -> s {datasets = summary : datasets s}

addParameter :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> ParameterSort -> m ()
addParameter p ident typ sort = do
  structuredType <- traverse summariseSize =<< getParameterType typ
  status <- asks $ \ListEnv {..} -> lookupResourceStatus statuses ident
  let builtin = isStdlibIdent ident
  let logicParameterSummary =
        LogicParameterSummary
          { name = nameOf ident,
            typeText = entityTypeText typ,
            parameterType = structuredType,
            builtin = builtin
          }
  modify $ \s -> s {listParameterSummaries = Map.insert ident logicParameterSummary (listParameterSummaries s)}

  -- The parameters in the standard library are not part of the specification,
  -- and so are only listed as parameters of the logics that depend on them.
  unless builtin $ do
    let summary =
          ParameterSummary
            { provenance = p,
              name = nameOf ident,
              typeText = entityTypeText typ,
              parameterType = structuredType,
              inferable = isInferable sort,
              status = status
            }
    modifySummary $ \(SpecificationSummary ts ns ds ps prs ls us) ->
      SpecificationSummary ts ns ds (summary : ps) prs ls us

addProperty :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> m ()
addProperty p ident typ = do
  dimensions <- searchPropertyDecl (ident, p) typ
  dependencies <- asks $ \ListEnv {..} -> nameOf <$> dependenciesOf ident
  let summary =
        PropertySummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText typ,
            dimensions = dimensions,
            dependencies = dependencies
          }
  modifySummary $ \s -> s {properties = summary : properties s}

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
summariseNetworkType :: (MonadList m) => DefNetworkInfo (Type Builtin) -> m (NetworkType DimsSummary)
summariseNetworkType info =
  runFreshNameBoundContextT $ getNetworkType (const summariseDims) info

entityTypeText :: UnforcedType Builtin -> Text
entityTypeText entityType = pack $ show $ prettyFriendlyEmptyCtx entityType
