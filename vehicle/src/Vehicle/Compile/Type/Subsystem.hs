module Vehicle.Compile.Type.Subsystem
  ( polarityTypeCheck,
    linearityTypeCheck,
    decidabilityTypeCheck,
    gradientTypeCheck,
    resolveInstanceArgumentsAndCasts,
    parseModuleText,
  )
where

import Control.Monad.Except (MonadError (..), runExceptT)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Trans (lift)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Vehicle.Backend.Prelude
import Vehicle.Compile.Dependency (pruneUnusedDeclarations)
import Vehicle.Compile.Error
import Vehicle.Compile.Monomorphisation (monomorphise)
import Vehicle.Compile.Normalise.Core qualified as Forced
import Vehicle.Compile.Normalise.Force (findInstanceArg)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal)
import Vehicle.Compile.Print.Error (errorInSubsystemMessage)
import Vehicle.Compile.Sugar.Desugar (elabModule)
import Vehicle.Compile.Type (typeCheckModuleDecls)
import Vehicle.Compile.Type.Core (InstanceDatabase, emptyInstanceDatabase)
import Vehicle.Compile.Type.Irrelevance
import Vehicle.Compile.Type.System
import Vehicle.Data.AST.Expr.Desugared qualified as S
import Vehicle.Data.Builtin.Decidability (DecidabilityBuiltin (..))
import Vehicle.Data.Builtin.Decidability.Instances (decidabilityBuiltinInstances)
import Vehicle.Data.Builtin.Decidability.Type ()
import Vehicle.Data.Builtin.Interface (BuiltinHasListLiterals)
import Vehicle.Data.Builtin.Interface.Print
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
import Vehicle.Data.Variable.Free.Context (FreeContextT, MonadFreeContext (..), addDeclToContext, runFreshFreeContextT)
import Vehicle.Libraries.Stdlib (hasQuantifierIdent, stdlibBuiltinModulePath, stdlibInstanceOps)
import Vehicle.Syntax.Parse (ExternalParseError, parseExternalModule)

polarityTypeCheck ::
  (MonadIO m, MonadLogger m) =>
  Prog Builtin ->
  Set Identifier ->
  m (Either (NonEmpty FrontendError) (Prog PolarityBuiltin))
polarityTypeCheck prog declarationsToCompile = do
  let keepUnused = if Set.null declarationsToCompile then isUserCode else (\d -> identifierOf d `Set.member` declarationsToCompile)
  monomorphisedProg <- monomorphise prog keepUnused
  irrelevantFreeProg <- removeIrrelevantCodeFromProg (const True, const True) monomorphisedProg
  implicitFreeProg <- removeImplicitArgs irrelevantFreeProg
  instanceFreeProg <- resolveInstanceArgumentsAndCasts implicitFreeProg
  typeCheckWithSubsystem PolarityTypes emptyInstanceDatabase instanceFreeProg

linearityTypeCheck ::
  (MonadIO m, MonadLogger m) =>
  Prog Builtin ->
  Set Identifier ->
  m (Either (NonEmpty FrontendError) (Prog LinearityBuiltin))
linearityTypeCheck prog declarationsToCompile = do
  let keepUnused = if Set.null declarationsToCompile then isUserCode else (\d -> identifierOf d `Set.member` declarationsToCompile)
  monomorphisedProg <- monomorphise prog keepUnused
  irrelevantFreeProg <- removeIrrelevantCodeFromProg (const True, const True) monomorphisedProg
  implicitFreeProg <- removeImplicitArgs irrelevantFreeProg
  instanceFreeProg <- resolveInstanceArgumentsAndCasts implicitFreeProg
  typeCheckWithSubsystem LinearityTypes emptyInstanceDatabase instanceFreeProg

decidabilityTypeCheck ::
  (MonadIO m, MonadLogger m) =>
  Prog Builtin ->
  m (Prog DecidabilityBuiltin)
decidabilityTypeCheck prog = do
  -- Quantifier instances (e.g. those generated for records) are
  -- not used as roots: by this point they have been inlined, and they cannot be
  -- typed in the decidability system as `HasQuantifier` fixes their result type
  -- to `Bool` whereas quantifiers over infinite domains are typed as `Prop`.
  -- See #1418.
  --
  -- Tensor coercions (generated for `@tensor` records) are also not used as
  -- roots, as they are only ever inserted by the loss and solver backends and
  -- so are never needed in the output of the ITP backends.
  let isRoot d = isUserCode d && not (isQuantifierInstance d) && not (isTensorCoercionDecl d)
  prunedProg <- pruneUnusedDeclarations isRoot prog
  errorOrDecProg <- typeCheckWithSubsystem DecidabilityTypes decidabilityBuiltinInstances prunedProg
  decProg <- case errorOrDecProg of
    Left errs -> do
      developerError $
        errorInSubsystemMessage
          "determine the decidability of the program for export to ITP"
          errs
    Right decProg -> return decProg

  monoDecProg <- monomorphise decProg isUserCode
  resolveInstanceArgumentsAndCasts monoDecProg

-- | Whether the declaration is an instance of the `HasQuantifier` type-class.
isQuantifierInstance :: Decl Builtin -> Bool
isQuantifierInstance = \case
  DefFunction _ _ _ (App (FreeVar _ ident) _) _ -> ident == hasQuantifierIdent
  _ -> False

gradientTypeCheck ::
  (MonadLogger m, TypableBuiltin (LossBuiltin mode)) =>
  LossMode ->
  Identifier ->
  Prog Builtin ->
  m (Prog (LossBuiltin mode))
gradientTypeCheck lossMode differentiableLogic prog = do
  errorOrGradProg <- typeCheckWithSubsystem GradientCarryingTypes (lossBuiltinInstances lossMode differentiableLogic) prog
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

  relevantGradProg <- removeIrrelevantCodeFromProg (isGradientType, isGradientArg) gradProg
  monoDecProg <- monomorphise relevantGradProg isUserCode
  resolveInstanceArgumentsAndCasts monoDecProg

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
      errorsOrResult <- runExceptT $ typeCheckModuleDecls userModulePath instanceCandidates builtinModuleCtx (programDeclarations prog)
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

resolveInstanceArgumentsAndCasts ::
  forall m builtin.
  (MonadLogger m, Forced.NormalisableBuiltin builtin, BuiltinHasListLiterals builtin, Show builtin) =>
  Prog builtin ->
  m (Prog builtin)
resolveInstanceArgumentsAndCasts (Main decls) =
  logCompilerSection2 MidDetail "resolution of instance arguments and casts" $ do
    resolvedDecls <- runFreshFreeContextT (Proxy @builtin) (resolveDecls decls)
    let prog' = Main resolvedDecls
    logDebug MidDetail $ "Result:" <> lineIndent (prettyExternal prog')
    return prog'
  where
    -- Declarations are processed in dependency order, and each resolved
    -- declaration is added to the free context so that references to
    -- instance declarations in later declarations can be unfolded.
    resolveDecls :: [Decl builtin] -> FreeContextT builtin m [Decl builtin]
    resolveDecls = \case
      [] -> return []
      decl : ds -> do
        decl1 <- lift $ traverse (traverseBuiltinsM removeBuiltinInstances) decl
        decl2 <- lift $ traverse (traverseBuiltinsM removeCasts) decl1
        decl3 <- traverse (traverseFreeVarsM (\_b r -> r) removeExternalInstances) decl2
        decl4 <- traverse removeInstanceProjections decl3
        ds' <- addDeclToContext decl4 $ resolveDecls ds
        return (decl4 : ds')

    removeBuiltinInstances :: BuiltinUpdate m builtin builtin
    removeBuiltinInstances p b args
      | Forced.isTypeClassOp b = do
          (inst, remainingArgs) <- findInstanceArg b args
          -- Replace the provenance of the final solution with the provenance of where the
          -- constraint was generated. This is needed to get the information to propagate
          -- properly for the polarity and linearity types, otherwise the provenance ends
          -- up empty as the candidates are constructed independently.
          let newInst = replaceProvenance p inst
          let result = substArgs newInst remainingArgs
          return result
      | otherwise = case Forced.isCast p b of
          Just f -> f args
          Nothing -> return $ normAppList (Builtin p b) args

    removeCasts :: BuiltinUpdate m builtin builtin
    removeCasts p b args = case Forced.isCast p b of
      Just f -> f args
      Nothing -> return $ normAppList (Builtin p b) args

    removeExternalInstances :: FreeVarUpdate (FreeContextT builtin m) builtin
    removeExternalInstances recGo p ident args
      | Set.member ident stdlibInstanceOps = do
          args' <- traverseArgs recGo args
          (inst, remainingArgs) <- findInstanceArg ident args'
          unfoldedInst <- unfoldInstance inst
          case unfoldedInst of
            Record _ _ fields -> do
              let solution = lookupRecordField fields (FieldName p (nameOf ident))
              -- Replace the provenance of the final solution with the provenance of where the
              -- constraint was generated. This is needed to get the information to propagate
              -- properly for the polarity and linearity types, otherwise the provenance ends
              -- up empty as the candidates are constructed independently.
              let newSolution = replaceProvenance p solution
              -- Beta-reduce the solution, as otherwise methods of generated instances
              -- (e.g. record comparisons) leave lambda redexes that the type subsystems
              -- cannot infer the type of.
              let finalValue = substArgs newSolution remainingArgs
              return finalValue
            _ -> developerError "Malformed standard instance argument"
      | otherwise = do
          args' <- traverseArgs recGo args
          return $ normAppList (FreeVar p ident) args'

-- | Reduces projections out of instance declarations, e.g. `inst.leTC x y`.
-- These arise when an instance that is parameterised by other instances (e.g.
-- the generated comparison instances for records) is inlined, as its body
-- projects the methods out of its instance arguments.
removeInstanceProjections ::
  forall builtin m.
  (MonadFreeContext builtin m) =>
  Expr builtin ->
  m (Expr builtin)
removeInstanceProjections = go
  where
    go :: Expr builtin -> m (Expr builtin)
    go expr = case expr of
      RecordProj p t r field -> do
        t' <- go t
        r' <- go r
        reduceProjection p t' r' field []
      App (RecordProj p t r field) args -> do
        t' <- go t
        r' <- go r
        args' <- traverse (traverse go) args
        reduceProjection p t' r' field (NonEmpty.toList args')
      App fun args -> App <$> go fun <*> traverse (traverse go) args
      Pi p binder res -> Pi p <$> traverse go binder <*> go res
      Lam p binder body -> Lam p <$> traverse go binder <*> go body
      Let p bound binder body -> Let p <$> go bound <*> traverse go binder <*> go body
      Record p t fs -> Record p <$> go t <*> traverseRecordFields go fs
      BoundVar {} -> return expr
      FreeVar {} -> return expr
      Universe {} -> return expr
      Meta {} -> return expr
      Hole {} -> return expr
      Builtin {} -> return expr

    reduceProjection p t r field args = do
      let unreduced = normAppList (RecordProj p t r field) args
      isInstanceRef <- isInstanceReference r
      if not isInstanceRef
        then return unreduced
        else do
          unfoldedInst <- unfoldInstance r
          case unfoldedInst of
            Record _ _ fields -> do
              let solution = replaceProvenance p (lookupRecordField fields field)
              return $ substArgs solution args
            _ -> return unreduced

    isInstanceReference :: Expr builtin -> m Bool
    isInstanceReference e = case toHead e of
      (FreeVar _ ident, _) -> do
        -- Not every free variable is guaranteed to be in the context
        -- (e.g. in the loss backend), so we can't use `getDeclEntry` here.
        freeCtx <- getFreeCtx (Proxy @builtin)
        return $ maybe False isInstanceDecl (lookupInFreeCtxMaybe ident freeCtx)
      _ -> return False

-- | Solved instance arguments are references to instance declarations.
-- This unfolds such a reference to the definition of the instance.
unfoldInstance ::
  forall builtin m.
  (MonadFreeContext builtin m) =>
  Expr builtin ->
  m (Expr builtin)
unfoldInstance inst = case toHead inst of
  (FreeVar _ instIdent, instArgs) -> do
    decl <- getDeclEntry (Proxy @builtin) instIdent
    case decl of
      DefFunction _ _ _ _ definition ->
        unfoldInstance (substArgs definition instArgs)
      _ -> return inst
  _ -> return inst

removeImplicitArgs ::
  forall m builtin.
  (MonadLogger m, PrintableBuiltin builtin) =>
  Prog builtin ->
  m (Prog builtin)
removeImplicitArgs prog =
  logCompilerSection2 MidDetail "removal of implicit arguments" $ do
    result <- traverse go prog
    logCompilerPassOutput $ prettyExternal result
    return result
  where
    go :: Expr builtin -> m (Expr builtin)
    go expr = case expr of
      App fun args -> do
        fun' <- go fun
        let nonImplicitArgs = NonEmpty.filter (not . isImplicit) args
        nonImplicitArgs' <- traverse (traverse go) nonImplicitArgs
        return $ normAppList fun' nonImplicitArgs'
      BoundVar {} -> return expr
      FreeVar {} -> return expr
      Universe {} -> return expr
      Meta {} -> return expr
      Hole {} -> return expr
      Builtin {} -> return expr
      Pi p binder res -> Pi p <$> traverse go binder <*> go res
      Lam p binder body -> Lam p <$> traverse go binder <*> go body
      Let p bound binder body -> Let p <$> go bound <*> traverse go binder <*> go body
      Record p ident fields -> Record p ident <$> traverseRecordFields go fields
      RecordProj p recordType record field -> RecordProj p <$> go recordType <*> go record <*> pure field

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
