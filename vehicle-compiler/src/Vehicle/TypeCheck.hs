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
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader (..), ReaderT (..), asks)
import Control.Monad.State.Strict (MonadState, StateT (..), gets, modify')
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import System.Directory (doesFileExist)
import System.FilePath (normalise, takeDirectory)
import Vehicle.Backend.Loss.NetworkCalls (dropNetworkCodings, rejectNetworkCodings)
import Vehicle.Backend.Prelude
import Vehicle.Compile.Dependency (AdjacencyGraph, ProgramRoots, allUserDeclarations, builtinDependencies, emptyAdjacencyGraph, insertEdge, insertNode, isRequestedDecl, isRoot, pruneUnusedDeclarations, requestedUserDeclarations, requestsAllUserDeclarations, topologicalSort, withBackendDeclarations)
import Vehicle.Compile.Erase.Instances (eraseInstancesAndCasts)
import Vehicle.Compile.Erase.TensorRecords (eraseEnumsAndTensorRecordsAndRecordQuantifiers)
import Vehicle.Compile.Error
import Vehicle.Compile.Monomorphisation (monomorphiseKeepingOpaque)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Compile.Print.Error
import Vehicle.Compile.Scope (scopeModuleDecls)
import Vehicle.Compile.Serialise (CachedModule (..), decodeCachedModuleInterface, readObjectFile, writeObjectFile)
import Vehicle.Compile.Type
import Vehicle.Compile.Type.Subsystem
import Vehicle.Data.Builtin.Decidability.TypeSystem ()
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Builtin.Linearity.TypeSystem ()
import Vehicle.Data.Builtin.Loss (LossMode (..))
import Vehicle.Data.Builtin.Polarity.TypeSystem ()
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Builtin.Standard.Instances (standardBuiltinInstances)
import Vehicle.Data.Builtin.Standard.TypeSystem ()
import Vehicle.Data.Code.ModuleInterface (ImportedModuleContext, ModuleInterface (..), mergeImportedFreeCtxs, typedModule)
import Vehicle.Libraries (ensureLatestVersionOfLibraryInstalled, resolveLibrary)
import Vehicle.Libraries.Core (ResolvedLibrary (..), calculateModuleFilePath)
import Vehicle.Libraries.Stdlib (getStdlib, isCompilerReferenced, stdlibContent, stdlibName)
import Vehicle.Prelude.Logging.Instance
import Vehicle.Prelude.Warning (CompileWarning (..))
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification, readSpecification)

data TypeCheckOptions = TypeCheckOptions
  { specification :: FilePath,
    secondaryTypeSystem :: Maybe SecondaryTypeSystem,
    declarationsToCompile :: DeclarationNames
  }
  deriving stock (Eq, Show)

typeCheck :: (MonadStdIO IO) => LoggingSettings -> OutputAsJSON -> TypeCheckOptions -> IO ()
typeCheck loggingSettings outputAsJSON options@TypeCheckOptions {..} = do
  (roots, prog) <- runCompileMonad loggingSettings outputAsJSON $ typeCheckUserProg (const $ return mempty) options
  case secondaryTypeSystem of
    Nothing -> return ()
    Just typeSystem -> case typeSystem of
      LinearityTypes -> do
        rejectCodings prog
        runFrontend $ printPropertyTypes =<< linearityTypeCheck roots prog
      PolarityTypes -> do
        rejectCodings prog
        runFrontend $ printPropertyTypes =<< polarityTypeCheck roots prog
      -- As in the ITP backend, the codings are irrelevant to decidability.
      DecidabilityTypes -> runFrontend $ printPropertyTypes . Right =<< decidabilityTypeCheck roots (dropNetworkCodings prog)
      GradientCarryingTypes -> do
        rejectCodings prog
        -- As in the loss backend, the gradient type-system is applied once the
        -- tensor records have been replaced by their underlying tensors.
        erasedProg <- runCompileMonad loggingSettings outputAsJSON $ eraseEnumsAndTensorRecordsAndRecordQuantifiers prog
        runFrontend $ printPropertyTypes . Right =<< gradientTypeCheck @_ @'Train roots (logicIdentifier (BuiltinLogic VehicleLoss)) erasedProg
  where
    runFrontend :: ExceptT (NonEmpty FrontendError) (LoggerT IO) a -> IO a
    runFrontend = runCompileMonad loggingSettings outputAsJSON

    -- As in the backends that use the other type systems.
    rejectCodings :: Prog Builtin -> IO ()
    rejectCodings = runCompileMonad loggingSettings outputAsJSON . rejectNetworkCodings

--------------------------------------------------------------------------------
-- Useful functions that apply to multiple compiler passes

-- | Type-checks the user's specification, returning the roots of the program
-- along with the specialised program (see `specialiseProgram`). The provided
-- function finds the declarations that the backend refers to by name in the
-- whole program before it is specialised, as these are also roots.
typeCheckUserProg ::
  (MonadReadSpecification m, MonadStdIO m, MonadFrontend m) =>
  (Prog Builtin -> m (Set Identifier)) ->
  TypeCheckOptions ->
  m (ProgramRoots, Prog Builtin)
typeCheckUserProg findBackendDecls TypeCheckOptions {..} = do
  stdlib <- getStdlib
  ensureLatestVersionOfLibraryInstalled stdlib stdlibContent

  -- Load builtins and definitions
  (userProg, importedModules, moduleGraph, programCtx) <- loadUserSpecification specification

  -- Find the roots and specialise the whole program
  requestedRoots <- checkDeclarationNamesPresent userProg declarationsToCompile
  prog <- flattenProgram userProg importedModules moduleGraph
  backendDecls <- findBackendDecls prog
  let roots = withBackendDeclarations backendDecls requestedRoots
  specialisedProg <- specialiseProgram programCtx roots prog
  return (roots, specialisedProg)

checkDeclarationNamesPresent ::
  (MonadFrontend m) =>
  Prog Builtin ->
  DeclarationNames ->
  m ProgramRoots
checkDeclarationNamesPresent (Main decls) requestedDeclNames = do
  let actualDeclNames = Set.fromList $ fmap nameOf decls
  let missingNames = Set.toList $ Set.fromList requestedDeclNames `Set.difference` actualDeclNames
  case missingNames of
    [] -> return ()
    n : ns -> throwError [MissingRequestedDeclarations (n :| ns)]

  if null requestedDeclNames
    then return allUserDeclarations
    else do
      let declsToCompile = Set.fromList requestedDeclNames
      let requestedIdents = [identifierOf d | d <- decls, nameOf d `Set.member` declsToCompile]
      return $ requestedUserDeclarations (Set.fromList requestedIdents)

-- | Specialises the whole program, i.e. the user's specification along with
-- the modules it imports, so that it only contains the declarations reachable
-- from the roots, none of which take type or instance arguments.
--
-- This is done by monomorphising the program, and then erasing the instance
-- arguments by inlining the instances' methods. A single round of each is
-- enough, as monomorphisation replaces each instance argument by a reference
-- to a specialised copy of the instance, and so the inlined methods only refer
-- to declarations that have already been specialised. Erasing the instance
-- arguments leaves the instances unused, and so the program is pruned again
-- afterwards.
--
-- The declarations of the standard library that the compiler itself refers to
-- by name (see `stdlibCompilerReferencedDecls`) are never specialised. They are
-- kept if they are used, including by builtins (see `builtinDependencies`).
--
-- A polymorphic root that isn't used by any other declaration being compiled
-- has no applications from which to work out the values of its implicit and
-- instance arguments, and so they are given default values instead (see
-- `defaultArguments`). If that isn't possible then the root can't be
-- specialised: if the user requested it explicitly then an error is thrown,
-- and otherwise it is omitted with a warning.
specialiseProgram :: (MonadFrontend m) => ImportedModuleContext Builtin -> ProgramRoots -> Prog Builtin -> m (Prog Builtin)
specialiseProgram programCtx roots prog =
  logCompilerSection2 MinDetail "specialisation of the program" $ do
    (monoProg, unspecialisable) <- monomorphiseKeepingOpaque prog builtinDependencies (defaultArguments standardBuiltinInstances programCtx) (isCompilerReferenced . identifierOf) (isRoot roots)
    handleUnspecialisableRoots roots unspecialisable
    resolvedProg <- eraseInstancesAndCasts monoProg
    pruneUnusedDeclarations (isRoot roots) resolvedProg

handleUnspecialisableRoots :: (MonadFrontend m) => ProgramRoots -> [Decl Builtin] -> m ()
handleUnspecialisableRoots roots decls = do
  let (requestedDecls, backendDecls) = partition (isRequestedDecl roots) decls
  case backendDecls of
    [] -> return ()
    _ ->
      developerError $
        "Unable to specialise the polymorphic declarations referred to by the backend:"
          <+> prettyList (fmap (pretty . identifierOf) backendDecls)
  case requestedDecls of
    [] -> return ()
    d : ds
      | requestsAllUserDeclarations roots -> logWarning $ UnusedPolymorphicDeclarations (nameOf <$> d :| ds)
      | otherwise -> throwError $ fmap (\d' -> RequestedPolymorphicDeclaration (provenanceOf d') (nameOf d')) (d :| ds)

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
        DefFunction (DefFunctionInfo _ ident sort _ typ _) | isPropertySort sort -> do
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
    -- | The modules in the libraries, i.e. the standard library, along with
    -- the specification itself.
    availableModules :: Map ModulePath FilePath,
    -- | The directory relative to which the user's own modules are found.
    userModulesDirectory :: FilePath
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

-- | The modules that each of the user's modules implicitly imports. As a
-- module can only refer to the declarations of the modules that it imports
-- directly, this must be every module of the stdlib.
userModuleImplicitImports :: [ImportStatement]
userModuleImplicitImports = fmap (ImportStatement mempty . stdlibModulePath) stdlibModules

-- | Finds the file containing the imported module, along with the modules that
-- it implicitly imports. Modules in the libraries take precedence, and
-- otherwise the module is one of the user's own, which are found relative to
-- the directory containing the specification, e.g. the module `A.B` is in the
-- file `A/B.vcl`.
lookupModuleFilePath ::
  (MonadFrontend m, MonadIO m) =>
  ImportStatement ->
  ModuleLoaderT m (FilePath, [ImportStatement])
lookupModuleFilePath ImportStatement {..} = do
  ModuleStack {..} <- ask
  case Map.lookup importPath availableModules of
    Just moduleFile -> return (moduleFile, mempty)
    Nothing -> do
      let moduleFile = normalise $ calculateModuleFilePath userModulesDirectory importPath
      fileExists <- lift $ liftIO $ doesFileExist moduleFile
      if fileExists
        then return (moduleFile, userModuleImplicitImports)
        else throwError [MissingModule importProvenance importPath moduleFile]

enterModule :: (MonadFrontend m) => ImportStatement -> ModuleLoaderT m a -> ModuleLoaderT m a
enterModule ImportStatement {..} action = do
  let newModule = importPath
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
    let cycleStart = dropWhile (/= newModule) (reverse previousStack)
    throwError [CyclicModuleImports importProvenance (newModule :| drop 1 cycleStart <> [newModule])]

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

-- | Loads the user's specification, returning the user's program, the
-- declarations of each module it imports, the graph of the imports between
-- the modules, and the context in which a declaration can refer to any
-- declaration of the program.
loadUserSpecification ::
  (MonadReadSpecification m, MonadFrontend m, MonadIO m) =>
  FilePath ->
  m (Prog Builtin, Map ModulePath [Decl Builtin], AdjacencyGraph ModulePath, ImportedModuleContext Builtin)
loadUserSpecification specificationFile = do
  let initialContext = initialProgramContext
  availableModules <- loadLibraries specificationFile
  let initialStack =
        ModuleStack
          { stackCurrentModule = userModulePath,
            stackRemainingModules = [],
            availableModules = availableModules,
            userModulesDirectory = takeDirectory specificationFile
          }
  let action = loadUnloadedModule userModuleImplicitImports userModulePath specificationFile
  (_status, programCtx) <- runModuleLoaderT initialStack initialContext action

  let declsMap = fmap (moduleDeclarations . typedModule . moduleInterface) (loadedModules programCtx)
  let (maybeUserModule, builtinModules) = Map.updateLookupWithKey (\_ _ -> Nothing) userModulePath declsMap
  let userModule = maybe (developerError "missing user module") Main maybeUserModule
  let wholeProgramCtx = [(path, moduleInterface, moduleFreeCtx) | (path, ModuleInfo {..}) <- Map.toList (loadedModules programCtx)]
  return (userModule, builtinModules, moduleGraph programCtx, wholeProgramCtx)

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

-- | Loads the imported module into the program state, if it hasn't been
-- loaded already, and returns it.
loadModule ::
  (MonadFrontend m, MonadIO m, MonadReadSpecification m) =>
  ImportStatement ->
  ModuleLoaderT m ModuleInfo
loadModule importStatement@ImportStatement {..} =
  enterModule importStatement $ do
    alreadyLoadedModuleInfo <- lookupModule importPath
    case alreadyLoadedModuleInfo of
      Just info -> return info
      Nothing -> do
        (moduleFile, implicitImports) <- lookupModuleFilePath importStatement
        loadUnloadedModule implicitImports importPath moduleFile

loadUnloadedModule ::
  (MonadFrontend m, MonadIO m, MonadReadSpecification m) =>
  [ImportStatement] ->
  ModulePath ->
  FilePath ->
  ModuleLoaderT m ModuleInfo
loadUnloadedModule implicitImports modulePath moduleFile = do
  logCompilerSection2 MidDetail ("loading module" <+> quotePretty modulePath) $ do
    moduleText <- lift $ readSpecification moduleFile
    cachedModuleResult <- lift $ readObjectFile modulePath moduleFile moduleText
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
    ModuleInfo {..} <- loadModule importStatement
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

  ((scopedDecls, scopingInterface), scopingErrors) <- lift $ scopeModuleDecls modulePath importedCtx decls
  case scopingErrors of
    [] -> return ()
    e : es -> throwError $ fmap ScopeError (e :| es)

  (typedDecls, typingInterface, moduleEnv) <- lift $ typeCheckModuleDecls standardBuiltinInstances importedCtx scopedDecls
  let typedModule = Module finalImports typedDecls

  let moduleInterface =
        ModuleInterface
          { scopingInterface = scopingInterface,
            typingInterface = typingInterface,
            typedModule = typedModule
          }

  lift $ writeObjectFile modulePath moduleFile moduleText moduleInterface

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

duplicateModuleError :: ModulePath -> FilePath -> FilePath -> a
duplicateModuleError modulePath filePath1 filePath2 =
  developerError $
    "duplicate files found for module" <+> quotePretty modulePath
      <> ":"
      <> lineIndent (prettyMultiLineList (fmap pretty [filePath1, filePath2]))
