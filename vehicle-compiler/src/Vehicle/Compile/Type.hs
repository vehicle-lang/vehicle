module Vehicle.Compile.Type
  ( typeCheckModuleDecls,
    defaultArguments,
    solveConstraintsWithoutDefaults,
  )
where

import Control.Monad (forM, when)
import Control.Monad.Except (MonadError (..), runExceptT)
import Data.Foldable (toList)
import Data.IntSet qualified as IntSet
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Proxy (Proxy (..))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Vehicle.Compile.Dependency (declDependencies)
import Vehicle.Compile.Error
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Compile.Type.Bidirectional
import Vehicle.Compile.Type.Constraint.ApplicationSolver (runApplicationSolver)
import Vehicle.Compile.Type.Constraint.AuxiliarySolver (runAuxiliarySolver)
import Vehicle.Compile.Type.Constraint.CoercionSolver (addNewConstraintUsingCoercionDefaults, runCoercionSolver)
import Vehicle.Compile.Type.Constraint.InstanceDefaultSolver (addNewInstanceConstraintUsingDefaults)
import Vehicle.Compile.Type.Constraint.InstanceSolver (runInstanceSolver)
import Vehicle.Compile.Type.Constraint.UnificationSolver
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Generalise
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Compile.Type.System (AdditionalConstraintSystem (..), TCM, TypeSystem (..))
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ModuleInterface

-------------------------------------------------------------------------------
-- Interface

-- | Type-checks the declarations of a module.
typeCheckModuleDecls ::
  (MonadFrontend m, TypeSystem builtin) =>
  InstanceDatabase builtin ->
  ImportedModuleContext builtin ->
  [ScopedDecl Builtin] ->
  m ([Decl builtin], ModuleTypingInterface builtin, FreeCtx builtin)
typeCheckModuleDecls instances importedCtx decls = do
  logCompilerPass Typing $ do
    ((typedDecls, errs), typingInterface, freeCtx) <-
      runTypeCheckerTInitially instances importedCtx $
        typeCheckDecls mempty decls

    case errs of
      [] -> return (typedDecls, typingInterface, freeCtx)
      e : es -> throwError $ fmap TypeError (e :| es)

-- | Type-checks the declarations in order. If a declaration fails to
-- type-check then the error is recorded and checking continues with the
-- remaining declarations. Any declaration that refers to a declaration that
-- failed (or was itself skipped) is skipped, as it cannot be meaningfully
-- checked and would otherwise only produce spurious follow-on errors.
typeCheckDecls ::
  forall builtin m.
  (TCM builtin m) =>
  -- | Declarations that failed to type-check or were skipped.
  Set Identifier ->
  [ScopedDecl Builtin] ->
  m ([Decl builtin], [TypingError builtin])
typeCheckDecls failedDecls = \case
  [] -> return ([], [])
  d : ds -> do
    let ident = identifierOf d
    let failedDependencies = declDependencies d `Set.intersection` failedDecls
    let skipAndCheckRemainder = typeCheckDecls (Set.insert ident failedDecls) ds
    if not (Set.null failedDependencies)
      then do
        logDebug MinDetail $
          "Skipping type-checking of"
            <+> quotePretty ident
            <+> "as it depends on declarations that failed to type-check:"
            <+> prettySet quotePretty failedDependencies
            <> line
        skipAndCheckRemainder
      else do
        result <- recoverDecl (typeCheckDecl d)
        case result of
          Left declErrs -> do
            (checkedDecls, errs) <- skipAndCheckRemainder
            return (checkedDecls, NonEmpty.toList declErrs <> errs)
          Right typedDecl -> do
            -- The auxiliary declarations (e.g. the projection functions of a
            -- record) are checked next, as later declarations may refer to them.
            let remainingDecls = generateAdditionalDeclarations (Proxy @builtin) d <> ds
            (checkedDecls, errs) <-
              addTypedDeclToContext typedDecl $
                typeCheckDecls failedDecls remainingDecls
            return (typedDecl : checkedDecls, errs)

-------------------------------------------------------------------------------
-- Type-class for things that can be type-checked

typeCheckDecl :: forall builtin m. (TCM builtin m) => ScopedDecl Builtin -> m (Decl builtin)
typeCheckDecl uncheckedDecl =
  logCompileDecl "typing" uncheckedDecl $ do
    logDebug MidDetail $ prettyExternal uncheckedDecl <> line

    decl <- case uncheckedDecl of
      -- The builtins of resources are converted by the type system itself, as
      -- part of checking them.
      DefNetwork info -> typeCheckResourceDef DefNetwork (checkNetwork info)
      DefDataset info -> typeCheckResourceDef DefDataset (checkDataset info)
      DefParameter info -> typeCheckResourceDef DefParameter (checkParameter info)
      DefPostulate info -> typeCheckPostulateDef =<< convertBuiltins DefPostulate (traverse convertExpr info)
      DefFunction info -> typeCheckFunctionDef =<< convertBuiltins DefFunction (traverse convertExpr info)
      DefRecord info -> typeCheckRecordDef =<< convertBuiltins DefRecord (convertRecord info)
      DefEnum info -> return $ DefEnum info
    checkAllUnknownsSolved (Proxy @builtin)
    substDecl <- substMetaVariables decl
    checkedDecl <- additionalChecksAfterTyping substDecl
    let finalDecl = removeDeclMetas checkedDecl
    case finalDecl of
      DefFunction DefFunctionInfo {defFunctionSort = FunctionDecl (Just (AnnInstance isDefault))} ->
        addInstanceToInstanceDatabase finalDecl isDefault
      _ -> return ()
    logCompilerPassOutput $ prettyExternal finalDecl

    return finalDecl

-- | Converts the builtins of a declaration to those of the type system, using
-- the provided conversion of its contents.
convertBuiltins ::
  (TCM builtin m) =>
  (info (UncheckedExpr builtin) -> UncheckedDecl builtin) ->
  m (info (UncheckedExpr builtin)) ->
  m (info (UncheckedExpr builtin))
convertBuiltins mkDecl convert =
  logCompilerSection2 MidDetail "conversion of builtins" $ do
    result <- convert
    logDebug MidDetail $ "Result:" <> lineIndent (prettyExternal (mkDecl result))
    return result

-- | Type-checks a resource using the provided hook of the type system.
--
-- Resources are never generalised, as their types must match the resources
-- supplied from outside the specification, and so any meta-variables left
-- unsolved are reported as errors.
typeCheckResourceDef ::
  forall builtin m info.
  (TCM builtin m) =>
  (info (CheckingType builtin) -> CheckingDecl builtin) ->
  m (info (CheckingType builtin)) ->
  m (CheckingDecl builtin)
typeCheckResourceDef mkDecl checkInfo = do
  checkedDecl <- mkDecl <$> checkInfo
  solveDeclConstraints checkedDecl
  logUnsolvedUnknowns (Proxy @builtin)
  return checkedDecl

-- | Type-checks a postulate, whose only expression is its type.
typeCheckPostulateDef ::
  forall builtin m.
  (TCM builtin m) =>
  DefPostulateInfo (UncheckedType builtin) ->
  m (CheckingDecl builtin)
typeCheckPostulateDef info = do
  checkedDecl <- DefPostulate <$> traverse (checkDeclType (defPostulateIdentifier info)) info
  solveDeclConstraints checkedDecl
  logUnsolvedUnknowns (Proxy @builtin)
  generaliseOverUnsolvedMetasAndConstraints checkedDecl

-- | Records the declaration as the one being checked, and solves the
-- constraints generated while checking it.
solveDeclConstraints :: forall builtin m. (TCM builtin m) => CheckingDecl builtin -> m ()
solveDeclConstraints checkedDecl = do
  setCurrentDecl $ Just checkedDecl
  solveConstraints (Proxy @builtin)

typeCheckFunctionDef ::
  forall builtin m.
  (TCM builtin m) =>
  DefFunctionInfo (UncheckedExpr builtin) ->
  m (CheckingDecl builtin)
typeCheckFunctionDef info@(DefFunctionInfo p ident anns _ typ body) = do
  checkedType <- checkDeclType ident typ
  finalCheckedType <-
    if isPropertySort anns
      then logCompilerSection2 MaxDetail "checking suitability of type as a property" $ do
        restrictPropertyType (ident, p) checkedType
      else return checkedType

  -- Type check the body.
  let pass = bidirectionalPassDoc <+> "body of" <+> quotePretty ident
  checkedBody <-
    logCompilerSection2 MaxDetail pass $
      checkExprType mempty Relevant finalCheckedType body

  -- Reconstruct the function.
  let checkedDecl = DefFunction info {defFunctionType = finalCheckedType, defFunctionBody = checkedBody}

  -- Solve constraints and substitute through.
  solveDeclConstraints checkedDecl
  substDecl <- substMetaVariables checkedDecl

  if isPropertySort anns || isInstanceSort anns
    then return substDecl
    else do
      checkedDecl1 <-
        if isUserCode ident
          then case additionalConstraintSystem @builtin of
            Just aux -> addAuxiliaryInputOutputConstraints aux substDecl
            Nothing -> return substDecl
          else return substDecl

      logUnsolvedUnknowns (Proxy @builtin)
      generaliseOverUnsolvedMetasAndConstraints checkedDecl1

typeCheckRecordDef ::
  forall builtin m.
  (TCM builtin m) =>
  DefRecordInfo (UncheckedExpr builtin) ->
  m (CheckingDecl builtin)
typeCheckRecordDef info@(DefRecordInfo p ident _ uncheckedTelescope uncheckedFields _) = do
  -- Type check the body.
  let pass = bidirectionalPassDoc <+> "fields of" <+> quotePretty ident
  (checkedTelescope, checkedFields) <-
    logCompilerSection2 MaxDetail pass $
      checkRecordDefinition uncheckedTelescope uncheckedFields

  when (isTensorRecord info) $
    logCompilerSection2 MaxDetail "checking suitability of type as a tensor record" $ do
      restrictRecordAnnotatedAsTensor (ident, p) checkedFields

  -- Reconstruct the function.
  let checkedDecl = DefRecord info {defRecordParameters = checkedTelescope, defRecordFields = checkedFields}

  -- Solve constraints and substitute through.
  solveDeclConstraints checkedDecl
  substDecl <- substMetaVariables checkedDecl

  -- Some type subsystems insert holes into the field types that can only be
  -- resolved at the use sites of the record, so turn them into parameters.
  if generaliseRecordDefinitions (Proxy @builtin)
    then do
      logUnsolvedUnknowns (Proxy @builtin)
      generaliseOverUnsolvedMetasAndConstraints substDecl
    else return substDecl

-- | Runs the type-checking of a single declaration, collecting any typing
-- errors, both those recorded during checking and any error thrown. If there
-- are any errors then the type-checker's state (including the free context and
-- the instance database) is restored to what it was before the declaration was
-- checked, and the errors are returned. In all cases the declaration state is
-- reset afterwards.
recoverDecl ::
  forall builtin m a.
  (MonadTypeChecker builtin m) =>
  m a ->
  m (Either (NonEmpty (TypingError builtin)) a)
recoverDecl action = do
  callDepth <- getCallDepth
  state <- getTypeCheckerState @builtin
  result <-
    (Right <$> action) `catchError` \err -> do
      -- The logging call depth is not restored when an error is thrown.
      setCallDepth callDepth
      return $ Left err

  -- Both branches run in the state at the point checking stopped, so
  -- substitute any meta-variables solved by then into the errors before
  -- resetting the declaration state.
  recordedErrs <- toList <$> getRecordedTypingErrors @builtin
  allErrs <- traverse substMetaVariables $ case result of
    Left thrownErr -> recordedErrs <> [thrownErr]
    Right _ -> recordedErrs

  case (result, allErrs) of
    (Right decl, []) -> do
      resetDeclState (Proxy @builtin)
      return $ Right decl
    (_, e : es) -> do
      modifyTypeCheckerState (const state)
      resetDeclState (Proxy @builtin)
      return $ Left (e :| es)
    (Left _, []) -> developerError "Unreachable: a thrown error is always collected"

-- | Finds default values for the implicit and instance arguments of a
-- polymorphic declaration, as the type-checker would for a use of the
-- declaration that doesn't determine them, e.g. the arguments of
-- `x : {{HasNatLits t}} -> t` default to `Nat` and its instance. This is
-- used to specialise the declarations that nothing uses, as there are no
-- applications of them from which to work out these arguments.
--
-- The declaration is applied to fresh meta-variables for its implicit and
-- instance arguments, which are then solved. This is done outside of any
-- declaration, and so every constraint may be solved using defaults. Returns
-- `Nothing` if the arguments can't all be determined (e.g. `f x = 0`, where
-- nothing determines the type of `x`).
defaultArguments ::
  forall builtin m.
  (MonadLogger m, TypeSystem builtin) =>
  -- | The instances of the builtin type-classes.
  InstanceDatabase builtin ->
  -- | The context of the declaration, including the declaration itself.
  ImportedModuleContext builtin ->
  Decl builtin ->
  m (Maybe [Arg builtin])
defaultArguments builtinInstances ctx decl = do
  let ident = identifierOf decl
  logCompilerSection2 MaxDetail ("finding the default arguments of" <+> quotePretty ident) $ do
    result <- runExceptT $ runTypeCheckerTInitially builtinInstances ctx $ do
      (application, _) <- inferImplicitApplication (FreeVar (provenanceOf decl) ident)
      solveConstraints (Proxy @builtin)
      checkAllUnknownsSolved (Proxy @builtin)
      haltIfTypingErrorsRecorded @builtin
      substMetaVariablesAt mempty application
    case result of
      Left _ -> do
        logDebug MaxDetail "Unable to find default arguments"
        return Nothing
      Right (application, _, _) -> case removeMetas application of
        Left meta -> developerError $ "Unsolved meta-variable" <+> pretty meta <+> "remains after defaulting the arguments of" <+> quotePretty ident
        Right (App _ args) -> return $ Just (NonEmpty.toList args)
        Right _ -> return $ Just []

-- | Removes the meta-variables from a declaration that has been fully
-- type-checked. This should never fail, as `checkAllUnknownsSolved` reports
-- an error if any meta-variable is left unsolved.
removeDeclMetas :: CheckingDecl builtin -> Decl builtin
removeDeclMetas decl = case traverse removeMetas decl of
  Right result -> result
  Left meta -> developerError $ "Unsolved meta-variable" <+> pretty meta <+> "remains after type-checking" <+> quotePretty (identifierOf decl)

-------------------------------------------------------------------------------
-- Constraint solving

-- | Tries to solve constraints. Passes in the type of the current declaration
-- being checked, as metas are handled different according to whether they
-- occur in the type or not. Halts checking of the declaration if any errors
-- have been recorded, so the checks for unsolved constraints and metas that
-- follow never report problems that are only consequences of those errors.
solveConstraints :: forall builtin m. (TCM builtin m) => Proxy builtin -> m ()
solveConstraints proxy = do
  logCompilerSection2 MaxDetail "constraint solving" $ do
    sortConstraints
    loopOverConstraints
  haltIfTypingErrorsRecorded @builtin
  where
    sortConstraints :: m ()
    sortConstraints = do
      -- We try and priortise resolving the cast constraints first (e.g. HasTensor, IsNatLiteral)
      -- as it produces far better error messages for the user.
      instanceConstraints <- getActiveInstanceConstraints @builtin
      let sortedInstanceConstraints = Seq.sortOn (not . isCastConstraint . goalHead . instanceGoal . objectIn) instanceConstraints
      setInstanceConstraints sortedInstanceConstraints

    loopOverConstraints :: (TCM builtin m) => m ()
    loopOverConstraints = do
      solveConstraintsWithoutDefaults proxy
      constraintIDs <- getActiveConstraintIDs proxy
      if IntSet.null constraintIDs
        then return ()
        else do
          -- If no constraints are unblocked then try generating new constraints using defaults.
          logDebug MaxDetail $ "Temporarily stuck" <> line
          success <- tryToUnstick
          -- If new constraints generated then continue solving.
          when success loopOverConstraints

    tryToUnstick :: (TCM builtin m) => m Bool
    tryToUnstick =
      firstSuccess
        [ -- First try to use default instances. These are tried before the coercion
          -- defaults as the expected type of a coercion is often blocked on the
          -- solution to an instance (e.g. `?sol Bool []` where `?sol` is the solution
          -- to `TensorTypeTC`), which unification alone could never solve.
          logCompilerSection2 MaxDetail "trying to generate a new constraint using instance defaults" $
            addNewInstanceConstraintUsingDefaults proxy,
          -- Then try to decide any coercions whose expected types are still unknown
          logCompilerSection2 MaxDetail "trying to solve a coercion constraint using the join of its lower bounds" $
            addNewConstraintUsingCoercionDefaults proxy,
          -- Then if that fails try to use default auxiliary instances
          logCompilerSection2 MaxDetail "trying to generate a new constraint using auxiliary instance defaults" $
            case additionalConstraintSystem @builtin of
              Just aux -> generateDefaultAuxiliaryConstraint aux
              Nothing -> return False
        ]

-- | Runs the solvers until they make no further progress, without resorting to
-- defaults. Any errors found are recorded.
solveConstraintsWithoutDefaults :: forall builtin m. (TCM builtin m) => Proxy builtin -> m ()
solveConstraintsWithoutDefaults proxy = loop 1
  where
    loop :: Int -> m ()
    loop loopNumber = do
      logUnsolvedUnknowns proxy
      oldConstraintIDs <- getActiveConstraintIDs proxy
      logCompilerSection2 MaxDetail ("constraint solving pass" <+> pretty loopNumber) runSolvers
      newConstraintIDs <- getActiveConstraintIDs proxy
      if IntSet.null newConstraintIDs || newConstraintIDs == oldConstraintIDs
        then return ()
        else loop (loopNumber + 1)

    runSolvers :: m ()
    runSolvers = do
      runApplicationSolver checkExprType proxy
      runUnificationSolver proxy True
      runCoercionSolver proxy
      runInstanceSolver proxy
      runAuxiliarySolver proxy

-------------------------------------------------------------------------------
-- Unsolved constraint checks

checkAllUnknownsSolved :: forall builtin m. (MonadTypeChecker builtin m, NormalisableBuiltin builtin) => Proxy builtin -> m ()
checkAllUnknownsSolved proxy = do
  -- First check all user constraints (i.e. unification and type-class
  -- constraints) are solved.
  checkAllConstraintsSolved getActiveConstraints id
  -- Then check all meta-variables have been solved.
  checkAllMetasSolved proxy

-- | Checks that all meta-variables have been solved.
checkAllMetasSolved :: forall builtin m. (MonadTypeChecker builtin m, Eq builtin, NormalisableBuiltin builtin) => Proxy builtin -> m ()
checkAllMetasSolved proxy = do
  unsolvedMetas <- getUnsolvedMetas proxy
  case MetaSet.toList unsolvedMetas of
    [] -> return ()
    m : ms -> do
      metasAndOrigins <-
        forM
          (m :| ms)
          ( \meta -> do
              origin <- getMetaProvenance proxy meta
              return (meta, origin)
          )
      logUnsolvedUnknowns proxy
      throwError $ UnsolvedMetas proxy metasAndOrigins
