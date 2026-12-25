module Vehicle.Compile
  ( CompileOptions (..),
    TrainOptions (..),
    SearchOptions (..),
    QueryOptions (..),
    ITPOptions (..),
    compile,
  )
where

import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Writer.Strict (MonadWriter (..), WriterT (..))
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import System.Directory (makeAbsolute)
import Vehicle.Backend.ITP.Agda
import Vehicle.Backend.ITP.Core (unsupportedBuiltinFeature)
import Vehicle.Backend.ITP.Imandra
import Vehicle.Backend.ITP.Isabelle
import Vehicle.Backend.ITP.Rocq
import Vehicle.Backend.Loss.JSON (JSearchProg (..), convertToJSONSearchProg)
import Vehicle.Backend.Loss.LogicCompilation (findLogicDeclaration)
import Vehicle.Backend.Loss.NetworkCalls (dropNetworkCodings, makeNetworkCallsExplicit, rejectNetworkCodings)
import Vehicle.Backend.LossSearch (BooleanTree (..), convertToSearchTree)
import Vehicle.Backend.LossTraining (convertToLossTensors)
import Vehicle.Backend.Prelude
import Vehicle.Backend.Solver
import Vehicle.Compile.Dependency (ProgramRoots)
import Vehicle.Compile.Erase.TensorRecords (eraseEnumsAndTensorRecordsAndRecordQuantifiers)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources (ExpandedResourcesResult (..), expandResources, resourceErrors)
import Vehicle.Compile.FunctionaliseResources (functionaliseResources)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly)
import Vehicle.Compile.Type.Subsystem
import Vehicle.Data.Builtin.Decidability.TypeSystem ()
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.JSON (convertToJSONProg)
import Vehicle.Prelude.Logging
import Vehicle.TypeCheck (TypeCheckOptions (..), runCompileMonad, typeCheckUserProg)
import Vehicle.Verify.Cache (CacheBackend (..), prepareCacheFolder)
import Vehicle.Verify.Specification (SearchCacheIndex (..))
import Vehicle.Verify.Specification.IO (writeSearchCacheIndex, writeSearchProgram, writeSearchTree)

--------------------------------------------------------------------------------
-- Interface

data CompileOptions
  = ITPTarget ITPOptions
  | QueryTarget QueryOptions
  | TrainTarget TrainOptions
  | SearchTarget SearchOptions
  deriving stock (Show, Eq)

-- | Compiling the loss functions of a specification, to train with.
data TrainOptions = TrainOptions
  { differentiableLogicID :: DifferentiableLogicID,
    specification :: FilePath,
    declarationsToCompile :: DeclarationNames,
    parameterValues :: ParameterValues,
    outputFile :: Maybe FilePath
  }
  deriving stock (Show, Eq)

-- | Compiling a specification to search for counterexamples and witnesses.
data SearchOptions = SearchOptions
  { differentiableLogicID :: DifferentiableLogicID,
    specification :: FilePath,
    declarationsToCompile :: DeclarationNames,
    parameterValues :: ParameterValues,
    cache :: Maybe FilePath
  }
  deriving stock (Show, Eq)

data QueryOptions = QueryOptions
  { specification :: FilePath,
    declarationsToCompile :: DeclarationNames,
    networkLocations :: NetworkLocations,
    datasetLocations :: DatasetLocations,
    parameterValues :: ParameterValues,
    cache :: Maybe FilePath
  }
  deriving stock (Show, Eq)

data ITPOptions = ITPOptions
  { itp :: InteractiveTheoremProverID,
    specification :: FilePath,
    declarationsToCompile :: DeclarationNames,
    networkLocations :: NetworkLocations,
    datasetLocations :: DatasetLocations,
    parameterValues :: ParameterValues,
    outputFile :: Maybe FilePath,
    moduleName :: Maybe String,
    verificationCache :: Maybe FilePath,
    constructiveReals :: Bool
  }
  deriving stock (Show, Eq)

specificationOf :: CompileOptions -> FilePath
specificationOf = \case
  TrainTarget TrainOptions {..} -> specification
  SearchTarget SearchOptions {..} -> specification
  QueryTarget QueryOptions {..} -> specification
  ITPTarget ITPOptions {..} -> specification

declarationsOf :: CompileOptions -> DeclarationNames
declarationsOf = \case
  TrainTarget TrainOptions {..} -> declarationsToCompile
  SearchTarget SearchOptions {..} -> declarationsToCompile
  QueryTarget QueryOptions {..} -> declarationsToCompile
  ITPTarget ITPOptions {..} -> declarationsToCompile

compile :: (MonadStdIO IO) => LoggingSettings -> OutputAsJSON -> CompileOptions -> IO ()
compile loggingSettings outputAsJSON options = do
  (roots, prog) <-
    runCompileMonad loggingSettings outputAsJSON $
      typeCheckUserProg (backendDeclarationsOf options) $
        TypeCheckOptions
          { specification = specificationOf options,
            secondaryTypeSystem = Nothing,
            declarationsToCompile = declarationsOf options
          }

  runCompileMonad loggingSettings outputAsJSON $ do
    checkResourceNamesAreUnique prog
    case options of
      TrainTarget trainOptions -> compileToTrainingLoss roots trainOptions prog outputAsJSON
      SearchTarget searchOptions -> compileToSearch roots searchOptions prog outputAsJSON
      QueryTarget queryOptions -> compileToVNNLIB queryOptions prog
      ITPTarget itpOptions -> compileToITP roots itpOptions prog

-- | The declarations that the backend refers to by name, which are therefore
-- roots of the program.
backendDeclarationsOf :: (MonadFrontend m) => CompileOptions -> Prog Builtin -> m (Set Identifier)
backendDeclarationsOf options prog = case options of
  TrainTarget TrainOptions {..} -> Set.singleton <$> findLogicDeclaration differentiableLogicID prog
  SearchTarget SearchOptions {..} -> Set.singleton <$> findLogicDeclaration differentiableLogicID prog
  QueryTarget {} -> return mempty
  ITPTarget {} -> return mempty

-- | The values of resources are provided by name, so no two resources that
-- remain in the specialised program may share a name. As the stdlib resources
-- that are not used are removed during specialisation, this only fails if a
-- resource in the specification has the same name as one used by the selected
-- differentiable logic.
checkResourceNamesAreUnique :: (MonadBackend m) => Prog Builtin -> m ()
checkResourceNamesAreUnique (Main decls) = go mempty decls
  where
    go :: (MonadBackend m) => Map Name (DeclProvenance, ExternalResource) -> [Decl Builtin] -> m ()
    go seen = \case
      [] -> return ()
      decl : ds
        | Just resourceType <- resourceTypeOf decl -> do
            let ident = identifierOf decl
            let resource = ((ident, provenanceOf decl), resourceType)
            case Map.lookup (nameOf ident) seen of
              Just existing -> throwError [ResourceError $ DuplicateResourceNames existing resource]
              Nothing -> go (Map.insert (nameOf ident) resource seen) ds
      _ : ds -> go seen ds

--------------------------------------------------------------------------------
-- Backend-specific compilation functions

compileToTrainingLoss ::
  forall m.
  (MonadBackend m, MonadStdIO m) =>
  ProgramRoots ->
  TrainOptions ->
  Prog Builtin ->
  OutputAsJSON ->
  m ()
compileToTrainingLoss roots TrainOptions {..} typedProg outputAsJSON = do
  rejectNetworkCodings typedProg
  (_, expandedProg) <- expandLossResources specification parameterValues typedProg
  lossTensorProg <- convertToLossTensors roots differentiableLogicID expandedProg
  batchedProg <- makeNetworkCallsExplicit lossTensorProg
  hoistedProg <- hoistInferableParameters batchedProg
  functionalisedProg <- functionaliseResources hoistedProg
  jsonProg <- convertToJSONProg functionalisedProg
  let outputText
        | outputAsJSON = prettyAsJSON jsonProg
        | otherwise = pretty jsonProg
  writeResultToFile Nothing outputFile outputText

-- | Compiles the specification for search. If a cache is given then the
-- output is written to it, and otherwise the compiled program is printed.
compileToSearch ::
  forall m.
  (MonadBackend m, MonadStdIO m) =>
  ProgramRoots ->
  SearchOptions ->
  Prog Builtin ->
  OutputAsJSON ->
  m ()
compileToSearch roots SearchOptions {..} typedProg outputAsJSON = do
  rejectNetworkCodings typedProg
  -- Prepare the cache before compiling, so that a cache that cannot be
  -- written to is reported straight away, as for verification.
  traverse_ (prepareCacheFolder SearchBackend) cache
  (integrity, expandedProg) <- expandLossResources specification parameterValues typedProg
  (properties, boolDecls, domainExtractedProg) <- convertToSearchTree expandedProg
  -- boolDecls are not converted into loss
  lossTensorProg <- convertToLossTensors roots differentiableLogicID domainExtractedProg
  searchProg <- makeNetworkCallsExplicit $ Main (programDeclarations lossTensorProg ++ boolDecls)
  jsonSearchProg <- convertToJSONSearchProg (properties, searchProg)
  case cache of
    Nothing -> do
      let outputText
            | outputAsJSON = prettyAsJSON jsonSearchProg
            | otherwise = pretty jsonSearchProg
      writeResultToFile Nothing Nothing outputText
    Just folder -> do
      -- The index is written last, so that the cache is only complete once
      -- all of the files that it refers to have been written.
      writeSearchProgram folder (program jsonSearchProg)
      traverse_ (traverse_ (writeSearchTree folder) . snd) properties
      let addresses = [(name, fmap address tree) | (name, tree) <- properties]
      writeSearchCacheIndex folder (SearchCacheIndex integrity (nameOf differentiableLogicID) addresses)

compileToVNNLIB ::
  (MonadBackend m, MonadStdIO m) =>
  QueryOptions ->
  Prog Builtin ->
  m ()
compileToVNNLIB QueryOptions {..} typedProg = do
  rejectNetworkCodings typedProg
  logCompilerPass Solver $ do
    let resources = Resources specification networkLocations datasetLocations parameterValues
    compileToQueries typedProg resources cache

compileToITP ::
  (MonadBackend m, MonadStdIO m) =>
  ProgramRoots ->
  ITPOptions ->
  Prog Builtin ->
  m ()
compileToITP roots ITPOptions {..} typedProg = do
  resources <- mkExternalResources specification networkLocations datasetLocations parameterValues
  expandedResources@ExpandedResourcesResult {expandedProg = codedProg} <- expandResources resources typedProg

  -- The ITP backends do not require all the resources to be provided, but any
  -- resources that are provided must have valid values.
  case resourceErrors expandedResources of
    err : errs -> throwError $ fmap ResourceError (err :| errs)
    [] -> return ()

  -- The networks are exported with the types that the specification sees. This is
  -- done after the resources are expanded, as the codings are needed to check the
  -- types of the networks against their files.
  let expandedProg = dropNetworkCodings codedProg

  checkNoCaseExpressions itp expandedProg

  -- Analyse the program to find out which `Bool`s are decidable and which aren't.
  decProg <- decidabilityTypeCheck roots expandedProg

  -- Make the cache path absolute so that `compile` can be invoked
  -- from any working directory.
  absCache <- liftIO $ traverse makeAbsolute verificationCache

  -- Compile depending on the ITP
  logCompilerPass ITP $
    case itp of
      Agda -> do
        let agdaOptions = AgdaOptions absCache outputFile moduleName
        agdaCode <- compileProgToAgda decProg agdaOptions
        writeAgdaFile outputFile agdaCode
      Rocq -> do
        let rocqOptions = RocqOptions absCache outputFile moduleName constructiveReals
        rocqCode <- compileProgToRocq decProg rocqOptions
        writeRocqFile outputFile rocqCode
      Isabelle -> do
        let isabelleOptions = IsabelleOptions outputFile moduleName
        isabelleCode <- compileProgToIsabelle decProg isabelleOptions
        writeIsabelleFile outputFile isabelleCode
      Imandra -> do
        let imandraOptions = ImandraOptions outputFile moduleName
        imandraCode <- compileProgToImandra decProg imandraOptions
        writeImandraFile outputFile imandraCode

-- | The ITP backends do not yet support case expressions. They are rejected
-- before compilation, as otherwise the first error would be about the
-- `IsFinite` record in the standard library that the case expression refers
-- to, rather than about the case expression itself.
checkNoCaseExpressions :: (MonadBackend m) => InteractiveTheoremProverID -> Prog Builtin -> m ()
checkNoCaseExpressions itp = traverse_ (traverseBuiltinsM checkBuiltin)
  where
    checkBuiltin p b args = case b of
      BuiltinFunction Case {} -> throwError (UnimplementedFeature p (unsupportedBuiltinFeature b (pretty itp)) :| [])
      _ -> return $ normAppList (Builtin p b) args

-- | Expands the resources of a specification that is compiled to loss
-- functions, and erases the constructs that the loss backends do not support.
-- Returns the integrity information of the resources and the expanded program.
--
-- The values of any parameters that were provided are inlined. Unlike the
-- solver backend, the loss backends do not require all the resources to be
-- provided, as the remaining ones become arguments of the loss functions, but
-- any parameters that are provided must have valid values.
expandLossResources ::
  (MonadBackend m, MonadStdIO m) =>
  FilePath ->
  ParameterValues ->
  Prog Builtin ->
  m (ResourcesIntegrityInfo, Prog Builtin)
expandLossResources specification parameterValues typedProg = do
  resources <- mkExternalResources specification mempty mempty parameterValues
  expandedResources@ExpandedResourcesResult {expandedProg = expandedProg} <- expandResources resources typedProg
  case resourceErrors expandedResources of
    err : errs -> throwError $ fmap ResourceError (err :| errs)
    [] -> return ()
  tensorRecordFreeProg <- eraseEnumsAndTensorRecordsAndRecordQuantifiers expandedProg
  return (integrityInfo expandedResources, tensorRecordFreeProg)

hoistInferableParameters ::
  (MonadBackend m, PrintableBuiltin builtin) =>
  Prog builtin ->
  m (Prog builtin)
hoistInferableParameters (Main ds) =
  logCompilerSection2 MinDetail "hoisting inferable parameters" $ do
    (otherDecls, inferableParameters) <- runWriterT (goDecls ds)
    logDebug MidDetail $ "Hoisted parameters:" <+> if null inferableParameters then "none" else lineIndent (vsep $ fmap prettyFriendly inferableParameters)
    return $ Main (inferableParameters <> otherDecls)
  where
    goDecls :: (MonadWriter [Decl builtin] m) => [Decl builtin] -> m [Decl builtin]
    goDecls [] = return []
    goDecls (decl : decls) = do
      decls' <- goDecls decls
      case decl of
        DefParameter DefParameterInfo {defParameterSort = Inferable} -> do
          tell [decl]
          return decls'
        _ -> return $ decl : decls'

mkExternalResources ::
  (MonadIO m) =>
  FilePath ->
  NetworkLocations ->
  DatasetLocations ->
  ParameterValues ->
  m Resources
mkExternalResources specification networkLocations datasetLocations parameterValues = do
  absSpecificationLocation <- liftIO $ makeAbsolute specification
  absNetworkLocations <- liftIO $ traverse makeAbsolute networkLocations
  absDatasetLocations <- liftIO $ traverse makeAbsolute datasetLocations
  return $ Resources absSpecificationLocation absNetworkLocations absDatasetLocations parameterValues
