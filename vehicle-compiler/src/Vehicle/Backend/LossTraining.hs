module Vehicle.Backend.LossTraining
  ( convertToLossTensors,
  )
where

import Control.Monad (void, when)
import Control.Monad.Except (MonadError (..))
import Vehicle.Backend.Loss.Domain (findAndAttachQuantifierBounds)
import Vehicle.Backend.Loss.LogicCompilation (findAndLiftLogic)
import Vehicle.Backend.Prelude (DifferentiableLogicID (..), logicIdentifier)
import Vehicle.Compile.Dependency (ProgramRoots, isBackendDecl, pruneUnusedDeclarations)
import Vehicle.Compile.Erase.TypeSynonyms (eraseTypeSynonyms)
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (NetworkType (..), isMultiModal)
import Vehicle.Compile.Resource.Extract (getNetworkType)
import Vehicle.Compile.Type.Subsystem (gradientTypeCheck)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Loss
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Code.Interface (IsArgs (..), SearchRatTensorArgs (..), accessLambda)
import Vehicle.Data.Code.Interface.Patterns
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)
import Vehicle.Data.Variable.Free.Context (traverseProgDecls)

convertToLossTensors ::
  (MonadBackend m) =>
  ProgramRoots ->
  DifferentiableLogicID ->
  Prog Builtin ->
  m (Prog Builtin)
convertToLossTensors roots logicID prog = do
  -- We first prune the program to remove any unnecessary code in the standard library.
  let keepDecl d = isPropertyDecl d || isBackendDecl roots d
  prunedProg <- pruneUnusedDeclarations keepDecl prog

  -- The loss backends do not yet support networks with multiple outputs.
  checkNoMultiOutputNetworks prunedProg

  -- Next find and compile the logic
  logicResult <- findAndLiftLogic logicID prunedProg
  (logicDecl, rearrangedProg) <- case logicResult of
    Nothing -> developerError $ "No logic record found for" <+> quotePretty (logicIdentifier logicID)
    Just result -> return result

  -- Next we go through the program adding the bounds to all the quantifiers
  progWithQuantBounds <- findAndAttachQuantifierBounds rearrangedProg

  -- We then need to prune the program again as some declarations that were used to
  -- declare bounds for the program may be no longer needed. These are removed both
  -- for efficiency and because they may not be monomorphisable after type-checking.
  reprunedProg <- pruneUnusedDeclarations keepDecl progWithQuantBounds

  -- Next we use the gradient type-system to decide which parts of the program should
  -- be translated to loss functions.
  lossProg <- gradientTypeCheck @_ @'Train roots Train (identifierOf logicDecl) reprunedProg

  -- We then convert back to the original builtins for further processing.
  convertedProg <- convertBackFromLossBuiltins lossProg

  -- Finally we substitute through any type synonyms.
  eraseTypeSynonyms convertedProg

checkNoMultiOutputNetworks :: (MonadBackend m) => Prog Builtin -> m ()
checkNoMultiOutputNetworks prog =
  void $ traverseProgDecls prog $ \decl -> do
    case decl of
      DefNetwork (DefNetworkInfo p ident _ typ) -> do
        NetworkType _ outputType <-
          runFreshNameBoundContextT $ getNetworkType (\_ _ -> return ()) typ
        when (isMultiModal outputType) $
          throwError [UnsupportedLossMultiOutputNetwork (ident, p)]
      DefPostulate {} -> return ()
      DefDataset {} -> return ()
      DefParameter {} -> return ()
      DefFunction {} -> return ()
      DefRecord {} -> return ()
      DefEnum {} -> return ()
    return (Nothing :: Maybe (Decl Builtin))

convertBackFromLossBuiltins ::
  (MonadBackend m) =>
  Prog (LossBuiltin mode) ->
  m (Prog Builtin)
convertBackFromLossBuiltins = traverse $ traverseBuiltinsM $ \p b args -> do
  let gradientOpErr = developerError $ quotePretty b <+> "should not still exist"
  case b of
    -- Should all have been removed by monomorphisation
    LossBuiltinTypeClass {} -> gradientOpErr
    LossBuiltinTypeClassOp {} -> gradientOpErr
    LossBuiltinType {} -> gradientOpErr
    LossBuiltinConstructor {} -> gradientOpErr
    LossBuiltinCast {} -> gradientOpErr
    LossBuiltinFunction f -> case f of
      IfWhoseConditionHasGradients -> throwError [UnsupportedIfLossOperation p]
      StackRatTensor -> case args of
        _arity : d : ds : xs ->
          return $
            normAppList (Builtin p (BuiltinFunction StackTensor)) $
              implicit IRatType : d : ds : xs
        _ -> developerError "Malformed type-checked StackRatTensor"
      IfRatTensor -> case args of
        dims : c : x : y ->
          return $
            normAppList (Builtin p (BuiltinFunction If)) $
              implicit (ITensorType IRatType (argExpr dims)) : c : x : y
        _ -> developerError "Malformed type-checked IfRatTensor"
    -- Remaining candidates
    StandardBuiltinConstructor c -> return $ normAppList (Builtin p $ BuiltinConstructor c) args
    StandardBuiltinType t -> return $ normAppList (Builtin p $ BuiltinType t) args
    StandardBuiltinFunction f -> case f of
      QuantifyRatTensor Exists _ -> handleExistsWithoutGradients p args
      _ -> return $ normAppList (Builtin p $ BuiltinFunction f) args
  where
    handleExistsWithoutGradients ::
      (MonadBackend m) =>
      Provenance ->
      [Arg Builtin] ->
      m (Expr Builtin)
    handleExistsWithoutGradients p args =
      case getExpr accessSpine args of
        Just SearchRatTensorArgs {..} -> do
          let (binder, _) = accessLambda searchPredicate
          throwError [QuantifierWithNoGradients p binder]
        Nothing -> developerError "Malformed quantifier produced by loss backend"
