module Vehicle.List
  ( ListOptions (..),
    list,
  )
where

import Control.Monad (unless)
import Control.Monad.Except (MonadError (..), runExceptT)
import Control.Monad.State (MonadState, execStateT, modify)
import Data.Aeson (ToJSON (..), genericToJSON)
import Data.Proxy (Proxy (..))
import Data.Text (Text, pack)
import GHC.Generics
import Vehicle.Compile.Error (BackendError (MultiPropertyTraveralError), MultiPropertyTraveralError (..))
import Vehicle.Compile.ExpandResources (expandResources)
import Vehicle.Compile.Normalise.Builtin
import Vehicle.Compile.Normalise.Force (forceThunk)
import Vehicle.Compile.Normalise.TypedValue (TypeValue (..), toTypeValue)
import Vehicle.Compile.Prelude hiding (Dataset, Network, Parameter, datasets, name, networks, parameters)
import Vehicle.Compile.Print
import Vehicle.Compile.Print.Error (prettyCompileErrors)
import Vehicle.Compile.Resource (DatasetType, DimsSummary, NetworkType, ParameterType, SizeSummary, traverseDatasetType)
import Vehicle.Compile.Resource.Extract (getDatasetType, getNetworkType, getParameterType, summariseDims, summariseSize)
import Vehicle.Data.Builtin.Standard (Builtin (..))
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, addDeclEntryToContext, runFreshFreeContextT)
import Vehicle.Prelude.Logging.Instance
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
      typeCheckUserProg $
        TypeCheckOptions
          { specification = specification,
            secondaryTypeSystem = Nothing,
            declarationsToCompile = mempty
          }

  runCompileMonad loggingSettings outputAsJSON $ do
    -- Expand any of the provided resources as the set of properties may be
    -- dependent on e.g. dataset size. Note that not all resources have
    -- to be provided, so we don't check the list of missing resources.
    let resources = Resources specification networkLocations datasetLocations parameterValues
    (expandedProg, _, _, _, _) <- expandResources resources typedProg

    -- Search for entities. The declarations of the original program are used to
    -- find the entities, as any provided or inferred resources are replaced by
    -- ordinary definitions in the expanded program. The expanded declarations
    -- are used to evaluate the types of entities so the sizes in them are known
    -- wherever possible.
    entities <- searchProg typedProg expandedProg

    -- Produce the output (at the moment only support JSON)
    programOutput $ prettyAsJSON entities

--------------------------------------------------------------------------------
-- Output format
--------------------------------------------------------------------------------

data SpecificationSummary = SpecificationSummary
  { types :: [TypeSummary],
    networks :: [NetworkSummary],
    datasets :: [DatasetSummary],
    parameters :: [ParameterSummary],
    properties :: [PropertySummary]
  }
  deriving stock (Generic)

data NetworkSummary = NetworkSummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    networkType :: NetworkType DimsSummary
  }
  deriving stock (Generic)

data DatasetSummary = DatasetSummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    datasetType :: DatasetType SizeSummary DimsSummary
  }
  deriving stock (Generic)

data ParameterSummary = ParameterSummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    parameterType :: ParameterType SizeSummary,
    inferable :: Bool
  }
  deriving stock (Generic)

data PropertySummary = PropertySummary
  { provenance :: Provenance,
    name :: Text,
    typeText :: Text,
    dimensions :: Maybe TensorShape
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

instance ToJSON NetworkSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON DatasetSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON ParameterSummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON PropertySummary where
  toJSON = genericToJSON jsonOptions

instance ToJSON TypeSummary where
  toJSON = genericToJSON jsonOptions

--------------------------------------------------------------------------------
-- Utility methods

type MonadList m =
  ( MonadLogger m,
    MonadStdIO m,
    MonadState SpecificationSummary m,
    MonadFreeContext Builtin m
  )

-- | Print all the listable entities in the program, given the program before
-- and after the expansion of resources.
searchProg :: (MonadLogger m, MonadStdIO m) => Prog Builtin -> Prog Builtin -> m SpecificationSummary
searchProg (Main decls) (Main expandedDecls) = do
  let initialSummary = SpecificationSummary mempty mempty mempty mempty mempty
  unless (length decls == length expandedDecls) $
    developerError "Expected the expansion of resources to preserve the number of declarations"
  let declPairs = zip decls expandedDecls
  summary <- runFreshFreeContextT (Proxy @Builtin) $ execStateT (searchDecls declPairs) initialSummary
  return $
    SpecificationSummary
      { types = reverse $ types summary,
        networks = reverse $ networks summary,
        datasets = reverse $ datasets summary,
        parameters = reverse $ parameters summary,
        properties = reverse $ properties summary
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
  let summary =
        NetworkSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText (Unforced emptyBoundEnv typ),
            networkType = structuredType
          }
  modify $ \s -> s {networks = summary : networks s}

addDataset :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> m ()
addDataset p ident typ = do
  structuredType <- traverseDatasetType summariseSize summariseDims =<< getDatasetType typ
  let summary =
        DatasetSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText typ,
            datasetType = structuredType
          }
  modify $ \s -> s {datasets = summary : datasets s}

addParameter :: (MonadList m) => Provenance -> Identifier -> UnforcedType Builtin -> ParameterSort -> m ()
addParameter p ident typ sort = do
  structuredType <- traverse summariseSize =<< getParameterType typ
  let summary =
        ParameterSummary
          { provenance = p,
            name = nameOf ident,
            typeText = entityTypeText typ,
            parameterType = structuredType,
            inferable = isInferable sort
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
