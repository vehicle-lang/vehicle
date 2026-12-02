{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Vehicle.TypeCheck
  ( TypeCheckOptions (..),
    ProgramContext (..),
    initialProgramContext,
    typeCheck,
    typeCheckUserProg,
    runCompileMonad,
    loadUserSpecification,
  )
where

import Control.Monad (forM, when)
import Control.Monad.Except (ExceptT, MonadError (..))
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Reader (MonadReader (..), ReaderT (..), asks)
import Control.Monad.State.Strict (MonadState, StateT (..), gets, modify')
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Vehicle.Backend.Prelude
import Vehicle.Compile.Dependency (AdjacencyGraph, emptyAdjacencyGraph, insertEdge, insertNode, topologicalSort)
import Vehicle.Compile.Error
import Vehicle.Compile.Monomorphisation (DeclarationFilter, monomorphise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Compile.Print.Error
import Vehicle.Compile.Scope (scopeModuleDecls)
import Vehicle.Compile.Serialise (CachedModule (..), decodeCachedModuleInterface, readObjectFile, writeObjectFile)
import Vehicle.Compile.Type
import Vehicle.Compile.Type.Core (emptyInstanceDatabase)
import Vehicle.Compile.Type.Subsystem
import Vehicle.Data.Builtin.Decidability.Type ()
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Builtin.Linearity.Type ()
import Vehicle.Data.Builtin.Loss (LossMode (..))
import Vehicle.Data.Builtin.Polarity.Type ()
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Builtin.Standard.Instances (standardBuiltinInstances)
import Vehicle.Data.Builtin.Standard.Type ()
import Vehicle.Data.Code.ModuleInterface (ImportedModuleContext, ModuleInterface (..), mergeImportedFreeCtxs, typedModule)
import Vehicle.Libraries (ensureLatestVersionOfLibraryInstalled, resolveLibrary)
import Vehicle.Libraries.Core (ResolvedLibrary (..))
import Vehicle.Libraries.Stdlib (getStdlib, stdlibContent, stdlibName)
import Vehicle.Prelude.Logging.Instance
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification, readSpecification)

data TypeCheckOptions = TypeCheckOptions
  { specification :: FilePath,
    secondaryTypeSystem :: Maybe SecondaryTypeSystem,
    declarationsToCompile :: DeclarationNames
  }
  deriving stock (Eq, Show)

typeCheck :: (MonadStdIO IO) => LoggingSettings -> OutputAsJSON -> TypeCheckOptions -> IO ()
typeCheck loggingSettings outputAsJSON options@TypeCheckOptions {..} =
  runCompileMonad loggingSettings outputAsJSON $ do
    prog <- typeCheckUserProg options
    case secondaryTypeSystem of
      Nothing -> return ()
      Just typeSystem -> case typeSystem of
        LinearityTypes -> printPropertyTypes =<< linearityTypeCheck prog mempty
        PolarityTypes -> printPropertyTypes =<< polarityTypeCheck prog mempty
        DecidabilityTypes -> printPropertyTypes . Right =<< decidabilityTypeCheck prog
        GradientCarryingTypes -> printPropertyTypes . Right =<< gradientTypeCheck @_ @'Train Train (stdlibIdentifier (nameOf $ BuiltinLogic VehicleLoss)) prog

--------------------------------------------------------------------------------
-- Useful functions that apply to multiple compiler passes

typeCheckUserProg ::
  (MonadReadSpecification m, MonadStdIO m, MonadFrontend m) =>
  TypeCheckOptions ->
  m (Prog Builtin)
typeCheckUserProg TypeCheckOptions {..} = do
  stdlib <- getStdlib
  ensureLatestVersionOfLibraryInstalled stdlib stdlibContent

  -- Load builtins and definitions
  (userProg, importedModules, moduleGraph) <- loadUserSpecification specification

  -- Post-process the program to simplify it
  keepUnusedDeclarationFn <- checkDeclarationNamesPresent userProg declarationsToCompile
  monomorphisedProg <- monomorphise userProg keepUnusedDeclarationFn

  prog <- flattenProgram monomorphisedProg importedModules moduleGraph
  castFreeProg <- resolveInstanceArgumentsAndCasts prog
  return castFreeProg

checkDeclarationNamesPresent ::
  (MonadFrontend m) =>
  Prog Builtin ->
  DeclarationNames ->
  m (DeclarationFilter Builtin)
checkDeclarationNamesPresent (Main decls) requestedDeclNames = do
  let actualDeclNames = Set.fromList $ fmap nameOf decls
  let missingNames = Set.toList $ Set.fromList requestedDeclNames `Set.difference` actualDeclNames
  case missingNames of
    [] -> return ()
    n : ns -> throwError [MissingRequestedDeclarations (n :| ns)]

  let isRootDecl :: Decl Builtin -> Bool
      isRootDecl
        | null requestedDeclNames = \d -> isUserCode d
        | otherwise = do
            let declsToCompile = Set.fromList requestedDeclNames
            \d -> Set.member (nameOf $ identifierOf d) declsToCompile

  return $ \d ->
    -- Keep the declarations the users requested
    isRootDecl d
      ||
      -- Keep tensor coercions as they may be inserted by Loss or Solver backends.
      isTensorCoercionDecl d

printPropertyTypes ::
  (MonadStdIO m, MonadFrontend m, PrintableBuiltin builtin) =>
  Either (NonEmpty FrontendError) (Prog builtin) ->
  m ()
printPropertyTypes = \case
  Left errs -> throwError errs
  Right (Main decls) -> do
    let propertyDocs = mapMaybe toPropertySummary decls
    let outputDoc = concatWith (\a b -> a <> line <> b) propertyDocs
    programOutput outputDoc
    where
      toPropertySummary :: (PrintableBuiltin builtin) => Decl builtin -> Maybe (Doc a)
      toPropertySummary = \case
        DefFunction _ ident sort typ _ | isAnnotatedAsProperty sort -> do
          let propertyName = pretty $ identifierName ident
          let propertyType = prettyFriendlyEmptyCtx typ
          Just $ propertyName <+> ":" <+> propertyType
        _ -> Nothing

-- | Runs a compilation phase, exiting with the formatted error if it fails.
runCompileMonad ::
  (MonadStdIO IO, FormattableError e) =>
  LoggingSettings ->
  OutputAsJSON ->
  ExceptT (NonEmpty e) (LoggerT IO) a ->
  IO a
runCompileMonad loggingSettings outputAsJSON x = do
  errorOrResult <- runLoggerT loggingSettings (logCompileErrors x)
  case errorOrResult of
    Left err -> fatalError $ prettyCompileErrors outputAsJSON err
    Right val -> return val

--------------------------------------------------------------------------------
-- Monad

data ModuleStatus
  = Unchanged
  | Changed

instance Semigroup ModuleStatus where
  Changed <> _ = Changed
  _ <> Changed = Changed
  Unchanged <> Unchanged = Unchanged

data ModuleInfo = ModuleInfo
  { moduleInterface :: ModuleInterface Builtin,
    moduleFreeCtx :: FreeCtx Builtin,
    moduleStatus :: ModuleStatus
  }

-- | The full state of the Vehicle program
data ProgramContext = ProgramContext
  { moduleGraph :: !(AdjacencyGraph ModulePath),
    loadedModules :: !(Map ModulePath ModuleInfo)
  }

initialProgramContext :: ProgramContext
initialProgramContext = do
  ProgramContext
    { moduleGraph = emptyAdjacencyGraph,
      loadedModules = mempty
    }

lookupModuleCertain ::
  Prog Builtin ->
  Map ModulePath [Decl Builtin] ->
  ModulePath ->
  [Decl Builtin]
lookupModuleCertain userProg importedModules modulePath
  | modulePath == userModulePath = programDeclarations userProg
  | otherwise = do
      case Map.lookup modulePath importedModules of
        Nothing -> developerError $ "Missing module" <+> quotePretty modulePath
        Just result -> result

flattenProgram ::
  (MonadFrontend m) =>
  Prog Builtin ->
  Map ModulePath [Decl Builtin] ->
  AdjacencyGraph ModulePath ->
  m (Prog Builtin)
flattenProgram userProg importedModules moduleGraph = do
  let sortedModulePaths = topologicalSort userModulePath moduleGraph
  let moduleDecls = fmap (lookupModuleCertain userProg importedModules) sortedModulePaths
  return $ Main $ concat moduleDecls

data ModuleStack = ModuleStack
  { stackCurrentModule :: ModulePath,
    stackRemainingModules :: [ModulePath],
    availableModules :: Map ModulePath FilePath
  }

-- | The monad in which modules are loaded.
--
-- The expensive passes (parsing, scoping and type-checking) should be run
-- directly in the underlying monad `m` via `lift`, rather than in this monad,
-- as otherwise every operation they perform pays for the extra `ReaderT` and
-- `StateT` layers. To enforce this, `ModuleLoaderT` deliberately has no
-- `MonadError FrontendError` instance, so passes that require `MonadFrontend`
-- cannot be run in it without lifting them first.
newtype ModuleLoaderT m a = ModuleLoaderT
  { unModuleLoaderT :: ReaderT ModuleStack (StateT ProgramContext m) a
  }
  deriving newtype (Functor, Applicative, Monad, MonadReader ModuleStack, MonadState ProgramContext, MonadLogger)

instance (MonadError e m) => MonadError e (ModuleLoaderT m) where
  throwError = lift . throwError
  catchError m f = ModuleLoaderT (catchError (unModuleLoaderT m) (unModuleLoaderT . f))

instance MonadTrans ModuleLoaderT where
  lift = ModuleLoaderT . lift . lift

runModuleLoaderT :: (Monad m) => ModuleStack -> ProgramContext -> ModuleLoaderT m a -> m (a, ProgramContext)
runModuleLoaderT moduleStack programCtx action =
  runStateT (runReaderT (unModuleLoaderT action) moduleStack) programCtx

getCurrentModulePath :: (Monad m) => ModuleLoaderT m ModulePath
getCurrentModulePath = asks stackCurrentModule

lookupModule :: (Monad m) => ModulePath -> ModuleLoaderT m (Maybe ModuleInfo)
lookupModule modulePath = gets (Map.lookup modulePath . loadedModules)

lookupModuleFilePath :: (Monad m) => ModulePath -> ModuleLoaderT m FilePath
lookupModuleFilePath modulePath = do
  maybeFilePath <- asks (Map.lookup modulePath . availableModules)
  case maybeFilePath of
    Nothing -> missingImportError modulePath
    Just moduleFile -> return moduleFile

enterModule :: (Monad m) => ModulePath -> ModuleLoaderT m a -> ModuleLoaderT m a
enterModule newModule action = do
  currentStack@ModuleStack {..} <- ask

  -- Add an edge to the dependency graph
  modify' $ \ProgramContext {..} ->
    ProgramContext
      { moduleGraph = insertEdge (stackCurrentModule, newModule) $ insertNode newModule moduleGraph,
        ..
      }

  -- Check for import loops
  let previousStack = stackCurrentModule : stackRemainingModules
  when (newModule `elem` previousStack) $ do
    cyclicImportsError newModule previousStack

  -- Run the action under the updated
  let newStack =
        currentStack
          { stackCurrentModule = newModule,
            stackRemainingModules = previousStack
          }
  local (const newStack) action

storeModule :: (Monad m) => ModulePath -> ModuleInfo -> ModuleLoaderT m ()
storeModule modulePath moduleInfo =
  modify' $ \ProgramContext {..} ->
    ProgramContext
      { loadedModules = Map.insert modulePath moduleInfo loadedModules,
        ..
      }

--------------------------------------------------------------------------------
-- Algorithm

loadUserSpecification ::
  (MonadReadSpecification m, MonadFrontend m, MonadIO m) =>
  FilePath ->
  m (Prog Builtin, Map ModulePath [Decl Builtin], AdjacencyGraph ModulePath)
loadUserSpecification specificationFile = do
  let initialContext = initialProgramContext
  availableModules <- loadLibraries specificationFile
  let initialStack =
        ModuleStack
          { stackCurrentModule = userModulePath,
            stackRemainingModules = [],
            availableModules = availableModules
          }
  let implicitImports = ImportStatement <$> [stdlibDefinitionsModulePath]
  let action = loadUnloadedModule implicitImports userModulePath
  (_status, programCtx) <- runModuleLoaderT initialStack initialContext action

  let declsMap = fmap (moduleDeclarations . typedModule . moduleInterface) (loadedModules programCtx)
  let (maybeUserModule, builtinModules) = Map.updateLookupWithKey (\_ _ -> Nothing) userModulePath declsMap
  let userModule = maybe (developerError "missing user module") Main maybeUserModule
  return (userModule, builtinModules, moduleGraph programCtx)

loadLibraries ::
  (MonadFrontend m, MonadIO m) =>
  FilePath ->
  m (Map ModulePath FilePath)
loadLibraries specificationFile = do
  let resolvedUserLibrary =
        ResolvedLibrary
          { resolvedModules = [(userModulePath, specificationFile)]
          }
  resolvedStdlib <- resolveLibrary stdlibName
  let libraries = [resolvedStdlib, resolvedUserLibrary] :: [ResolvedLibrary]
  let availableModules = concatMap resolvedModules libraries
  return $ Map.fromListWithKey duplicateModuleError availableModules

-- | Loads a module into the program state and returning `True` if
-- the module .
loadModule ::
  (MonadFrontend m, MonadIO m, MonadReadSpecification m) =>
  ModulePath ->
  ModuleLoaderT m ModuleInfo
loadModule modulePath =
  enterModule modulePath $ do
    alreadyLoadedModuleInfo <- lookupModule modulePath
    case alreadyLoadedModuleInfo of
      Just info -> return info
      Nothing -> loadUnloadedModule mempty modulePath

loadUnloadedModule ::
  (MonadFrontend m, MonadIO m, MonadReadSpecification m) =>
  [ImportStatement] ->
  ModulePath ->
  ModuleLoaderT m ModuleInfo
loadUnloadedModule implicitImports modulePath = do
  logCompilerSection2 MidDetail ("loading module" <+> quotePretty modulePath) $ do
    moduleFile <- lookupModuleFilePath modulePath
    moduleText <- lift $ readSpecification moduleFile
    cachedModuleResult <- lift $ readObjectFile moduleFile moduleText
    moduleInfo <- case cachedModuleResult of
      Just cachedModule -> loadCachedModule moduleFile implicitImports moduleText cachedModule
      Nothing -> parseAndTypeCheckModule moduleFile implicitImports moduleText
    storeModule modulePath moduleInfo
    return moduleInfo

loadCachedModule ::
  (MonadFrontend m, MonadIO m, MonadReadSpecification m) =>
  FilePath ->
  [ImportStatement] ->
  ModuleText ->
  CachedModule ->
  ModuleLoaderT m ModuleInfo
loadCachedModule moduleFile implicitImports moduleText cachedModule = do
  -- Check the imports before decoding the (expensive) cached interface, as if
  -- any of them have changed then the cached interface is useless.
  (status, importedCtx) <- loadImports (cachedImports cachedModule)
  case status of
    Changed -> parseAndTypeCheckModule moduleFile implicitImports moduleText
    Unchanged -> do
      maybeInterface <- lift $ decodeCachedModuleInterface moduleFile cachedModule
      case maybeInterface of
        Nothing -> parseAndTypeCheckModule moduleFile implicitImports moduleText
        Just moduleInterface -> do
          let Module _ decls = typedModule moduleInterface
          freeCtx <- lift $ calculateModuleCtx importedCtx decls
          return $
            ModuleInfo
              { moduleInterface = moduleInterface,
                moduleFreeCtx = freeCtx,
                moduleStatus = Unchanged
              }

loadImports ::
  (MonadFrontend m, MonadIO m, MonadReadSpecification m) =>
  [ImportStatement] ->
  ModuleLoaderT m (ModuleStatus, ImportedModuleContext Builtin)
loadImports imports = do
  results <- forM imports $ \importStatement -> do
    let modulePath = importPath importStatement
    ModuleInfo {..} <- loadModule modulePath
    return (moduleStatus, (modulePath, moduleInterface, moduleFreeCtx))

  let (statuses, importedCtx) = unzipF results
  let finalStatus = foldr (<>) Unchanged statuses
  return (finalStatus, importedCtx)

parseAndTypeCheckModule ::
  (MonadFrontend m, MonadIO m, MonadReadSpecification m) =>
  FilePath ->
  [ImportStatement] ->
  ModuleText ->
  ModuleLoaderT m ModuleInfo
parseAndTypeCheckModule moduleFile implicitImports moduleText = do
  modulePath <- getCurrentModulePath

  Module imports decls <- lift $ parseModuleText (modulePath, moduleFile) moduleText
  let finalImports = implicitImports <> imports
  (_status, importedCtx) <- loadImports finalImports

  let instances =
        if modulePath == stdlibDefinitionsModulePath
          then standardBuiltinInstances
          else emptyInstanceDatabase

  ((scopedDecls, scopingInterface), scopingErrors) <- lift $ scopeModuleDecls modulePath importedCtx decls
  case scopingErrors of
    [] -> return ()
    e : es -> throwError $ fmap ScopeError (e :| es)

  (typedDecls, typingInterface, moduleEnv) <- lift $ typeCheckModuleDecls modulePath instances importedCtx scopedDecls
  let typedModule = Module finalImports typedDecls

  let moduleInterface =
        ModuleInterface
          { scopingInterface = scopingInterface,
            typingInterface = typingInterface,
            typedModule = typedModule
          }

  lift $ writeObjectFile moduleFile moduleText moduleInterface

  return $
    ModuleInfo
      { moduleInterface = moduleInterface,
        moduleFreeCtx = moduleEnv,
        moduleStatus = Changed
      }

calculateModuleCtx ::
  forall m.
  (MonadFrontend m) =>
  ImportedModuleContext Builtin ->
  [Decl Builtin] ->
  m (FreeCtx Builtin)
calculateModuleCtx importedCtx = go (mergeImportedFreeCtxs importedCtx)
  where
    go :: FreeCtx Builtin -> [Decl Builtin] -> m (FreeCtx Builtin)
    go env = \case
      [] -> return env
      d : ds -> go (Map.insert (identifierOf d) d env) ds

cyclicImportsError :: (Monad m) => ModulePath -> [ModulePath] -> ModuleLoaderT m a
cyclicImportsError newModule previousModules =
  developerError $
    "cyclic module imports not yet handled correctly:"
      <> lineIndent (pretty $ newModule : previousModules)

missingImportError :: (Monad m) => ModulePath -> ModuleLoaderT m a
missingImportError modulePath = do
  allModules <- asks availableModules
  developerError $
    "unable to find module" <+> quotePretty modulePath <+> "in imported modules:"
      <> lineIndent (prettyMap pretty pretty allModules)

duplicateModuleError :: ModulePath -> FilePath -> FilePath -> a
duplicateModuleError modulePath filePath1 filePath2 =
  developerError $
    "duplicate files found for module" <+> quotePretty modulePath
      <> ":"
      <> lineIndent (prettyMultiLineList (fmap pretty [filePath1, filePath2]))
