module Vehicle.Compile
  ( CompileOptions (..),
    LossOptions (..),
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
import Vehicle.Backend.Loss.BatchDimensions (makeBatchDimensionsExplicit)
import Vehicle.Backend.Loss.JSON (convertFromJSONSearchProg, convertToJSONSearchProg)
import Vehicle.Backend.Loss.LogicCompilation (findLogicDeclaration)
import Vehicle.Backend.LossSearch (convertToSearchTree)
import Vehicle.Backend.LossTraining (convertToLossTensors)
import Vehicle.Backend.Prelude
import Vehicle.Backend.Solver
import Vehicle.Compile.Dependency (ProgramRoots)
import Vehicle.Compile.Erase.Enums (eraseEnums)
import Vehicle.Compile.Erase.Records (eraseTensorRecords)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources (ExpandedResourcesResult (..), expandResources, resourceErrors)
import Vehicle.Compile.FunctionaliseResources (functionaliseResources)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly)
import Vehicle.Compile.Type.Subsystem
import Vehicle.Data.Builtin.Decidability.Type ()
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.JSON (convertFromJSONProg, convertToJSONProg)
import Vehicle.Prelude.Logging
import Vehicle.TypeCheck (TypeCheckOptions (..), runCompileMonad, typeCheckUserProg)
import Vehicle.Verify.QueryFormat

--------------------------------------------------------------------------------
-- Interface

data CompileOptions
  = ITPTarget ITPOptions
  | QueryTarget QueryOptions
  | LossTarget LossOptions
  deriving stock (Show, Eq)

data LossOptions = LossOptions
  { lossFunctionMode :: LossFunctionMode,
    differentiableLogicID :: DifferentiableLogicID,
    specification :: FilePath,
    declarationsToCompile :: DeclarationNames,
    parameterValues :: ParameterValues,
    outputFile :: Maybe FilePath
  }
  deriving stock (Show, Eq)

data QueryOptions = QueryOptions
  { queryFormatID :: QueryFormatID,
    specification :: FilePath,
    declarationsToCompile :: DeclarationNames,
    networkLocations :: NetworkLocations,
    datasetLocations :: DatasetLocations,
    parameterValues :: ParameterValues,
    outputFolder :: Maybe FilePath,
    verificationCache :: Maybe FilePath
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
  LossTarget LossOptions {..} -> specification
  QueryTarget QueryOptions {..} -> specification
  ITPTarget ITPOptions {..} -> specification

declarationsOf :: CompileOptions -> DeclarationNames
declarationsOf = \case
  LossTarget LossOptions {..} -> declarationsToCompile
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
      LossTarget lossOptions -> compileToLossFunction roots lossOptions prog outputAsJSON
      QueryTarget queryOptions -> compileToQueryFormat queryOptions prog
      ITPTarget itpOptions -> compileToITP roots itpOptions prog

-- | The declarations that the backend refers to by name, which are therefore
-- roots of the program.
backendDeclarationsOf :: (MonadFrontend m) => CompileOptions -> Prog Builtin -> m (Set Identifier)
backendDeclarationsOf options prog = case options of
  LossTarget LossOptions {..} -> Set.singleton <$> findLogicDeclaration differentiableLogicID prog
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
      DefAbstract p ident sort _ : ds
        | Just resourceType <- resourceTypeOf sort -> do
            let resource = ((ident, p), resourceType)
            case Map.lookup (nameOf ident) seen of
              Just existing -> throwError [ResourceError $ DuplicateResourceNames existing resource]
              Nothing -> go (Map.insert (nameOf ident) resource seen) ds
      _ : ds -> go seen ds

--------------------------------------------------------------------------------
-- Backend-specific compilation functions

compileToQueryFormat ::
  (MonadBackend m, MonadStdIO m) =>
  QueryOptions ->
  Prog Builtin ->
  m ()
compileToQueryFormat QueryOptions {..} typedProg = do
  logCompilerPass Solver $ do
    let solver = queryFormats queryFormatID
    let resources = Resources specification networkLocations datasetLocations parameterValues
    compileToQueries solver typedProg resources outputFolder

compileToITP ::
  (MonadBackend m, MonadStdIO m) =>
  ProgramRoots ->
  ITPOptions ->
  Prog Builtin ->
  m ()
compileToITP roots ITPOptions {..} typedProg = do
  resources <- mkExternalResources specification networkLocations datasetLocations parameterValues
  expandedResources@ExpandedResourcesResult {expandedProg = expandedProg} <- expandResources resources typedProg

  -- The ITP backends do not require all the resources to be provided, but any
  -- resources that are provided must have valid values.
  case resourceErrors expandedResources of
    err : errs -> throwError $ fmap ResourceError (err :| errs)
    [] -> return ()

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

compileToLossFunction ::
  forall m.
  (MonadBackend m, MonadStdIO m) =>
  ProgramRoots ->
  LossOptions ->
  Prog Builtin ->
  OutputAsJSON ->
  m ()
compileToLossFunction roots LossOptions {..} typedProg outputAsJSON = do
  -- Inline the values of any parameters that were provided. Unlike the solver
  -- backend, the loss backend does not require all the resources to be
  -- provided, as the remaining ones become arguments of the loss functions,
  -- but any parameters that are provided must have valid values.
  resources <- mkExternalResources specification mempty mempty parameterValues
  expandedResources@ExpandedResourcesResult {expandedProg = expandedProg} <- expandResources resources typedProg
  case resourceErrors expandedResources of
    err : errs -> throwError $ fmap ResourceError (err :| errs)
    [] -> return ()

  -- Replace the `@tensor` records in the specification with their underlying
  -- tensors. The loss functions do not need to describe the quantified
  -- variables in terms of the original records, so the information about the
  -- fields of the remaining records is not needed.
  enumFreeProg <- eraseEnums expandedProg
  (tensorRecordFreeProg, _) <- eraseTensorRecords enumFreeProg
  if lossFunctionMode == Training
    then compileToTrainingLoss roots differentiableLogicID outputFile tensorRecordFreeProg outputAsJSON
    else compileToSearchLoss roots differentiableLogicID outputFile tensorRecordFreeProg outputAsJSON

compileToTrainingLoss ::
  forall m.
  (MonadBackend m, MonadStdIO m) =>
  ProgramRoots ->
  DifferentiableLogicID ->
  Maybe FilePath ->
  Prog Builtin ->
  OutputAsJSON ->
  m ()
compileToTrainingLoss roots differentiableLogicID outputFile typedProg outputAsJSON = do
  lossTensorProg <- convertToLossTensors roots differentiableLogicID typedProg
  batchedProg <- makeBatchDimensionsExplicit lossTensorProg
  hoistedProg <- hoistInferableParameters batchedProg
  functionalisedProg <- functionaliseResources hoistedProg
  jsonProg <- convertToJSONProg functionalisedProg
  let outputText
        | outputAsJSON = prettyAsJSON jsonProg
        | otherwise = prettyFriendly (convertFromJSONProg jsonProg)
  writeResultToFile Nothing outputFile outputText

compileToSearchLoss ::
  forall m.
  (MonadBackend m, MonadStdIO m) =>
  ProgramRoots ->
  DifferentiableLogicID ->
  Maybe FilePath ->
  Prog Builtin ->
  OutputAsJSON ->
  m ()
compileToSearchLoss roots differentiableLogicID outputFile typedProg outputAsJSON = do
  (booleanTrees, boolDecls, domainExtractedProg) <- convertToSearchTree typedProg
  -- boolDecls are not converted into loss
  lossTensorProg <- convertToLossTensors roots differentiableLogicID domainExtractedProg
  searchProg <- makeBatchDimensionsExplicit $ Main (programDeclarations lossTensorProg ++ boolDecls)
  jsonSearchProg <- convertToJSONSearchProg (booleanTrees, searchProg)
  let outputText
        | outputAsJSON = prettyAsJSON jsonSearchProg
        | otherwise = prettyFriendly (snd (convertFromJSONSearchProg jsonSearchProg))
  writeResultToFile Nothing outputFile outputText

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
        DefAbstract _ _ (ParameterDef Inferable) _ -> do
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
