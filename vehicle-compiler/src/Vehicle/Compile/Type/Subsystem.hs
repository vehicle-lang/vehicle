module Vehicle.Compile.Type.Subsystem
  ( polarityTypeCheck,
    linearityTypeCheck,
    decidabilityTypeCheck,
    gradientTypeCheck,
    parseModuleText,
  )
where

import Control.Monad.Except (MonadError (..), runExceptT)
import Control.Monad.IO.Class (MonadIO)
import Data.Hashable (Hashable)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Vehicle.Backend.Prelude
import Vehicle.Compile.Dependency (ProgramRoots, isRequestedDecl, pruneUnusedDeclarations)
import Vehicle.Compile.Erase.DerivedBuiltins (eraseDerivedBuiltins, removeDerivedBuiltinDecls)
import Vehicle.Compile.Erase.Enums (eraseEnums)
import Vehicle.Compile.Erase.FiniteQuantifiers (expandFiniteQuantifiers)
import Vehicle.Compile.Erase.ImplicitArgs (eraseImplicitArgs)
import Vehicle.Compile.Erase.Instances (eraseInstancesAndCasts)
import Vehicle.Compile.Erase.Irrelevance (eraseIrrelevantCode)
import Vehicle.Compile.Error
import Vehicle.Compile.Monomorphisation (DeclarationFilter, monomorphiseKeepingOpaque)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print.Error (errorInSubsystemMessage)
import Vehicle.Compile.Sugar.Desugar (elabModule)
import Vehicle.Compile.Type (defaultArguments, typeCheckModuleDecls)
import Vehicle.Compile.Type.Core (InstanceDatabase, emptyInstanceDatabase)
import Vehicle.Compile.Type.System
import Vehicle.Data.AST.Expr.Desugared qualified as S
import Vehicle.Data.Builtin.Decidability (DecidabilityBuiltin (..))
import Vehicle.Data.Builtin.Decidability.Instances (decidabilityBuiltinInstances)
import Vehicle.Data.Builtin.Decidability.TypeSystem ()
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin)
import Vehicle.Data.Builtin.Linearity (LinearityBuiltin)
import Vehicle.Data.Builtin.Linearity.TypeSystem ()
import Vehicle.Data.Builtin.Loss (KnownLossMode, LossBuiltin (..), LossBuiltinConstructor (WithGradients, WithoutGradients), LossBuiltinType (GradientType), LossBuiltinTypeClass (..))
import Vehicle.Data.Builtin.Loss qualified as Loss
import Vehicle.Data.Builtin.Loss.Instances (lossBuiltinInstances)
import Vehicle.Data.Builtin.Loss.TypeSystem ()
import Vehicle.Data.Builtin.Polarity (PolarityBuiltin)
import Vehicle.Data.Builtin.Polarity.TypeSystem ()
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ModuleInterface (ImportedModuleContext, ModuleInterface (..), emptyModuleScopingInterface, emptyModuleTypingInterface)
import Vehicle.Libraries.Stdlib (stdlibBuiltinModulePath)
import Vehicle.Syntax.Parse (ExternalParseError (..), parseExternalModule)

polarityTypeCheck ::
  (MonadIO m, MonadLogger m) =>
  ProgramRoots ->
  Prog Builtin ->
  m (Either (NonEmpty FrontendError) (Prog PolarityBuiltin))
polarityTypeCheck roots prog = do
  enumFreeProg <- eraseEnums prog
  unfoldedProg <- eraseDerivedBuiltins enumFreeProg
  prunedProg <- pruneUnusedDeclarations (isRequestedDecl roots) unfoldedProg
  irrelevantFreeProg <- eraseIrrelevantCode (const True, const True) prunedProg
  implicitFreeProg <- eraseImplicitArgs irrelevantFreeProg
  typeCheckWithSubsystem PolarityTypes emptyInstanceDatabase implicitFreeProg

linearityTypeCheck ::
  (MonadIO m, MonadLogger m) =>
  ProgramRoots ->
  Prog Builtin ->
  m (Either (NonEmpty FrontendError) (Prog LinearityBuiltin))
linearityTypeCheck roots prog = do
  enumFreeProg <- eraseEnums prog
  unfoldedProg <- eraseDerivedBuiltins enumFreeProg
  prunedProg <- pruneUnusedDeclarations (isRequestedDecl roots) unfoldedProg
  irrelevantFreeProg <- eraseIrrelevantCode (const True, const True) prunedProg
  implicitFreeProg <- eraseImplicitArgs irrelevantFreeProg
  typeCheckWithSubsystem LinearityTypes emptyInstanceDatabase implicitFreeProg

decidabilityTypeCheck ::
  (MonadIO m, MonadLogger m) =>
  ProgramRoots ->
  Prog Builtin ->
  m (Prog DecidabilityBuiltin)
decidabilityTypeCheck roots prog = do
  -- The derived builtins are compiled natively, so their definitions aren't needed.
  let progWithoutDerived = removeDerivedBuiltinDecls prog
  decProg <-
    typeCheckAndSpecialiseWithSubsystem
      DecidabilityTypes
      decidabilityBuiltinInstances
      "determine the decidability of the program for export to ITP"
      (isRequestedDecl roots)
      progWithoutDerived
  eraseInstancesAndCasts decProg

gradientTypeCheck ::
  (MonadLogger m, TypableBuiltin (LossBuiltin mode), KnownLossMode mode) =>
  ProgramRoots ->
  Identifier ->
  Prog Builtin ->
  m (Prog (LossBuiltin mode))
gradientTypeCheck roots differentiableLogic prog = do
  enumFreeProg <- eraseEnums prog
  unfoldedProg <- eraseDerivedBuiltins enumFreeProg
  -- The loss type system cannot type quantifiers over finite types, so they
  -- are expanded into reductions.
  expandedProg <- expandFiniteQuantifiers unfoldedProg
  -- The loss backends generate new properties (e.g. the domain-extracted
  -- properties of the search backend) that the user cannot have requested,
  -- and so every property is kept.
  let keepDecl d = isRequestedDecl roots d || isPropertyDecl d
  gradProg <-
    typeCheckAndSpecialiseWithSubsystem
      GradientCarryingTypes
      (lossBuiltinInstances differentiableLogic)
      "determining the parts of the program with gradients for export to a loss function"
      keepDecl
      expandedProg

  let isGradientType = \case
        Builtin _ b -> b == LossBuiltinType GradientType
        App (Builtin _ b) _ -> b == LossBuiltinTypeClass MaxGradients
        _ -> False
  let isGradientArg = \case
        Builtin _ (LossBuiltinConstructor c) -> c == WithGradients || c == WithoutGradients
        Builtin _ (Loss.StandardBuiltinConstructor c) -> c == UnitLiteral
        _ -> False

  relevantGradProg <- eraseIrrelevantCode (isGradientType, isGradientArg) gradProg
  eraseInstancesAndCasts relevantGradProg

-- | Type-checks the program in the type subsystem, and then specialises it
-- again, as typing in the subsystem may generalise declarations over the
-- type-classes of the subsystem. The program has already been type-checked
-- and specialised in the standard type system, and so any error is a bug.
typeCheckAndSpecialiseWithSubsystem ::
  (MonadLogger m, TypeSystem builtin, Hashable builtin) =>
  SecondaryTypeSystem ->
  InstanceDatabase builtin ->
  -- | A description of what the subsystem is being used to do.
  Doc () ->
  -- | The roots of the program.
  DeclarationFilter builtin ->
  Prog Builtin ->
  m (Prog builtin)
typeCheckAndSpecialiseWithSubsystem typingSystem instanceCandidates task isRootDecl prog = do
  errorOrResult <- typeCheckWithSubsystemInContext typingSystem instanceCandidates prog
  (typedProg, programCtx) <- case errorOrResult of
    Left errs -> developerError $ errorInSubsystemMessage task errs
    Right result -> return result
  (monoProg, unspecialisableRoots) <- monomorphiseKeepingOpaque typedProg (const []) (defaultArguments instanceCandidates programCtx) (const False) isRootDecl
  case unspecialisableRoots of
    [] -> return monoProg
    decls ->
      developerError $
        "Unable to specialise the declarations in the"
          <+> quotePretty typingSystem
          <+> "type subsystem:"
          <+> prettyList (fmap (pretty . identifierOf) decls)

typeCheckWithSubsystem ::
  (MonadLogger m, TypeSystem builtin) =>
  SecondaryTypeSystem ->
  InstanceDatabase builtin ->
  Prog Builtin ->
  m (Either (NonEmpty FrontendError) (Prog builtin))
typeCheckWithSubsystem typingSystem instanceCandidates prog =
  fmap fst <$> typeCheckWithSubsystemInContext typingSystem instanceCandidates prog

-- | Type-checks the program in the type subsystem, also returning the context
-- in which the program was checked.
typeCheckWithSubsystemInContext ::
  (MonadLogger m, TypeSystem builtin) =>
  SecondaryTypeSystem ->
  InstanceDatabase builtin ->
  Prog Builtin ->
  m (Either (NonEmpty FrontendError) (Prog builtin, ImportedModuleContext builtin))
typeCheckWithSubsystemInContext typingSystem instanceCandidates prog = do
  callDepth <- getCallDepth
  logCompilerSection2 MinDetail ("typing using" <+> quotePretty typingSystem <+> "type subsystem") $ do
    logCompilerPass TypingSubsystem $ do
      builtinModuleCtx <- loadTypeSystemBuiltins typingSystem instanceCandidates
      -- The program has already been type-checked, and so contains no holes.
      let scopedDecls = fmap (fmap weakenHoles) (programDeclarations prog)
      errorsOrResult <- runExceptT $ typeCheckModuleDecls instanceCandidates builtinModuleCtx scopedDecls
      -- Need to reset the call depth explicitly as type-checking may have errored.
      setCallDepth (callDepth + 1)
      return $ case errorsOrResult of
        Left err -> Left err
        Right (decls, typingInterface, freeCtx) -> do
          let programInterface =
                ModuleInterface
                  { scopingInterface = emptyModuleScopingInterface,
                    typingInterface = typingInterface,
                    typedModule = Module mempty decls
                  }
          let programCtx = builtinModuleCtx <> [(userModulePath, programInterface, freeCtx)]
          Right (Main decls, programCtx)

loadTypeSystemBuiltins ::
  (MonadLogger m, TypeSystem builtin) =>
  SecondaryTypeSystem ->
  InstanceDatabase builtin ->
  m (ImportedModuleContext builtin)
loadTypeSystemBuiltins typeSystem _instanceCandidates = do
  -- Locate the builtin module file
  let builtinModulePath = stdlibBuiltinModulePath (Just typeSystem)
  -- stdlibPath <- getLibraryPath stdlibName
  -- let builtinModuleFile = calculateModuleFilePath stdlibPath builtinModulePath

  -- Parse the builtin file
  -- builtinModuleText <- readSpecification builtinModuleFile
  -- builtinModule <- parseModuleText (builtinModulePath, builtinModuleFile) builtinModuleText
  -- let builtinModuleDecls = moduleDeclarations builtinModule

  -- Scope and type the builtin file
  -- (scopedDecls, scopingInterface) <- scopeModuleDecls builtinModulePath mempty builtinModuleDecls
  -- (typedDecls, typingInterface, freeEnv) <- typeCheckModuleDecls builtinModulePath instanceCandidates mempty scopedDecls
  let freeEnv = mempty
  let typedDecls = mempty

  -- Add in the builtins
  let finalInterface =
        ModuleInterface
          { scopingInterface = emptyModuleScopingInterface,
            typingInterface = emptyModuleTypingInterface,
            typedModule = Module mempty typedDecls
          }
  return [(builtinModulePath, finalInterface, freeEnv)]

parseModuleText :: (MonadIO m, MonadFrontend m) => ParseLocation -> Text -> m (S.Module Builtin)
parseModuleText location txt = do
  result <- runExceptT (readAndParseModule location txt)
  case result of
    Left err -> throwError [ParseError location err]
    Right modul -> return modul

readAndParseModule :: (MonadIO m, MonadError ParseError m) => ParseLocation -> Text -> m (S.Module Builtin)
readAndParseModule modul txt = do
  parsedModule <- parseExternalModule txt
  castBNFCError modul (elabModule modul) parsedModule

castBNFCError :: (MonadError ParseError m) => ParseLocation -> (a -> m b) -> Either ExternalParseError a -> m b
castBNFCError (_, moduleFile) f = \case
  Left ExternalParseError {..} -> throwError $ RawParseError (fromPositions parseErrorPositions) parseErrorMessage parseErrorFix
  Right value -> f value
  where
    fromPositions :: [(Int, Int)] -> Maybe Provenance
    fromPositions [] = Nothing
    fromPositions ((l, c) : _) = do
      let pos = Position l c
      Just $ Provenance (expandRange (0, 1) $ Range pos pos) moduleFile
