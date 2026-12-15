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
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Vehicle.Backend.Prelude
import Vehicle.Compile.Dependency (ProgramRoots, isRequestedDecl, pruneUnusedDeclarations)
import Vehicle.Compile.Erase.DerivedBuiltins (eraseDerivedBuiltins, removeDerivedBuiltinDecls)
import Vehicle.Compile.Erase.Enums (eraseEnums)
import Vehicle.Compile.Erase.ImplicitArgs (eraseImplicitArgs)
import Vehicle.Compile.Erase.Instances (eraseInstancesAndCasts)
import Vehicle.Compile.Erase.Irrelevance (eraseIrrelevantCode)
import Vehicle.Compile.Error
import Vehicle.Compile.Monomorphisation (monomorphise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print.Error (errorInSubsystemMessage)
import Vehicle.Compile.Sugar.Desugar (elabModule)
import Vehicle.Compile.Type (typeCheckModuleDecls)
import Vehicle.Compile.Type.Core (InstanceDatabase, emptyInstanceDatabase)
import Vehicle.Compile.Type.System
import Vehicle.Data.AST.Expr.Desugared qualified as S
import Vehicle.Data.Builtin.Decidability (DecidabilityBuiltin (..))
import Vehicle.Data.Builtin.Decidability.Instances (decidabilityBuiltinInstances)
import Vehicle.Data.Builtin.Decidability.Type ()
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin)
import Vehicle.Data.Builtin.Linearity (LinearityBuiltin)
import Vehicle.Data.Builtin.Linearity.Type ()
import Vehicle.Data.Builtin.Loss (LossBuiltin (..), LossBuiltinConstructor (WithGradients, WithoutGradients), LossBuiltinType (GradientType), LossBuiltinTypeClass (..), LossMode)
import Vehicle.Data.Builtin.Loss qualified as Loss
import Vehicle.Data.Builtin.Loss.Instances (lossBuiltinInstances)
import Vehicle.Data.Builtin.Loss.Type ()
import Vehicle.Data.Builtin.Polarity (PolarityBuiltin)
import Vehicle.Data.Builtin.Polarity.Type ()
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ModuleInterface (ImportedModuleContext, ModuleInterface (..), emptyModuleScopingInterface, emptyModuleTypingInterface)
import Vehicle.Libraries.Stdlib (stdlibBuiltinModulePath)
import Vehicle.Syntax.Parse (ExternalParseError, parseExternalModule)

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
  errorOrDecProg <- typeCheckWithSubsystem DecidabilityTypes decidabilityBuiltinInstances progWithoutDerived
  decProg <- case errorOrDecProg of
    Left errs -> do
      developerError $
        errorInSubsystemMessage
          "determine the decidability of the program for export to ITP"
          errs
    Right decProg -> return decProg

  -- Typing in the decidability system may generalise declarations over the
  -- type-classes of the decidability system, so they are specialised again.
  monoDecProg <- monomorphise decProg (isRequestedDecl roots)
  eraseInstancesAndCasts monoDecProg

gradientTypeCheck ::
  (MonadLogger m, TypableBuiltin (LossBuiltin mode)) =>
  ProgramRoots ->
  LossMode ->
  Identifier ->
  Prog Builtin ->
  m (Prog (LossBuiltin mode))
gradientTypeCheck roots lossMode differentiableLogic prog = do
  enumFreeProg <- eraseEnums prog
  unfoldedProg <- eraseDerivedBuiltins enumFreeProg
  errorOrGradProg <- typeCheckWithSubsystem GradientCarryingTypes (lossBuiltinInstances lossMode differentiableLogic) unfoldedProg
  gradProg <- case errorOrGradProg of
    Left errs ->
      developerError $
        errorInSubsystemMessage
          "determining the parts of the program with gradients for export to a loss function"
          errs
    Right gradProg -> return gradProg

  let isGradientType = \case
        Builtin _ b -> b == LossBuiltinType GradientType
        App (Builtin _ b) _ -> b == LossBuiltinTypeClass MaxGradients
        _ -> False
  let isGradientArg = \case
        Builtin _ (LossBuiltinConstructor c) -> c == WithGradients || c == WithoutGradients
        Builtin _ (Loss.StandardBuiltinConstructor c) -> c == UnitLiteral
        _ -> False

  relevantGradProg <- eraseIrrelevantCode (isGradientType, isGradientArg) gradProg
  -- The loss backends generate new properties (e.g. the domain-extracted
  -- properties of the search backend) that the user cannot have requested,
  -- and so every property is kept.
  let keepDecl d = isRequestedDecl roots d || isPropertyDecl d
  monoDecProg <- monomorphise relevantGradProg keepDecl
  eraseInstancesAndCasts monoDecProg

typeCheckWithSubsystem ::
  (MonadLogger m, HasTypeSystem builtin) =>
  SecondaryTypeSystem ->
  InstanceDatabase builtin ->
  Prog Builtin ->
  m (Either (NonEmpty FrontendError) (Prog builtin))
typeCheckWithSubsystem typingSystem instanceCandidates prog = do
  callDepth <- getCallDepth
  logCompilerSection2 MinDetail ("typing using" <+> quotePretty typingSystem <+> "type subsystem") $ do
    logCompilerPass TypingSubsystem $ do
      builtinModuleCtx <- loadTypeSystemBuiltins typingSystem instanceCandidates
      -- The program has already been type-checked, and so contains no holes.
      let scopedDecls = fmap (fmap weakenHoles) (programDeclarations prog)
      errorsOrResult <- runExceptT $ typeCheckModuleDecls userModulePath instanceCandidates builtinModuleCtx scopedDecls
      -- Need to reset the call depth explicitly as type-checking may have errored.
      setCallDepth (callDepth + 1)
      return $ case errorsOrResult of
        Left err -> Left err
        Right (decls, _, _) -> Right $ Main decls

loadTypeSystemBuiltins ::
  (MonadLogger m, HasTypeSystem builtin) =>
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
  Left (err, posns) -> throwError $ RawParseError (fromPositions posns) err
  Right value -> f value
  where
    fromPositions :: [(Int, Int)] -> Maybe Provenance
    fromPositions [] = Nothing
    fromPositions ((l, c) : _) = do
      let pos = Position l c
      Just $ Provenance (expandRange (0, 1) $ Range pos pos) moduleFile
