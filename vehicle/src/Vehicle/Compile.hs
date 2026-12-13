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
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Set qualified as Set
import System.Directory (makeAbsolute)
import Vehicle.Backend.ITP.Agda
import Vehicle.Backend.ITP.Imandra
import Vehicle.Backend.ITP.Isabelle
import Vehicle.Backend.ITP.Rocq
import Vehicle.Backend.Loss.JSON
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

  runCompileMonad loggingSettings outputAsJSON $
    case options of
      LossTarget lossOptions -> compileToLossFunction roots lossOptions prog outputAsJSON
      QueryTarget queryOptions -> compileToQueryFormat queryOptions prog
      ITPTarget itpOptions -> compileToITP roots itpOptions prog

-- | The declarations that the backend refers to by name, rather than via the
-- user's declarations.
-- | The declarations that the backend refers to by name, which are therefore
-- roots of the program.
backendDeclarationsOf :: (MonadFrontend m) => CompileOptions -> Prog Builtin -> m (Set Identifier)
backendDeclarationsOf options prog = case options of
  LossTarget LossOptions {..} -> Set.singleton <$> findLogicDeclaration differentiableLogicID prog
  QueryTarget {} -> return mempty
  ITPTarget {} -> return mempty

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

compileToLossFunction ::
  forall m.
  (MonadBackend m, MonadStdIO m) =>
  ProgramRoots ->
  LossOptions ->
  Prog Builtin ->
  OutputAsJSON ->
  m ()
compileToLossFunction roots LossOptions {..} typedProg outputAsJSON = do
  -- Replace the `@tensor` records in the specification with their underlying
  -- tensors. The loss functions do not need to describe the quantified
  -- variables in terms of the original records, so the information about the
  -- fields of the remaining records is not needed.
  enumFreeProg <- eraseEnums typedProg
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
  hoistedProg <- hoistInferableParameters lossTensorProg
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
  let searchProg = Main (programDeclarations lossTensorProg ++ boolDecls)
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
