module Vehicle.Compile.Type.Bidirectional
  ( checkExprType,
    checkDeclType,
    checkNetworkTypes,
    bidirectionalPassDoc,
    checkTelescope,
    checkRecordDefinition,
    inferExprType,
    inferImplicitApplication,
  )
where

import Control.Monad (when)
import Control.Monad.Reader (MonadReader (..), ReaderT (..))
import Data.Data (Proxy (..))
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty (toList)
import Data.Maybe (fromMaybe)
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Compile.Type.Constraint.ApplicationSolver (ArgInsertionProblemSolution (..), solveArgInsertionProblem)
import Vehicle.Compile.Type.Constraint.CoercionSolver (checkCoercion)
import Vehicle.Compile.Type.Constraint.UnificationSolver (createFreshUnificationConstraint)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class (getDeclType, getRecordDefinition, haltIfTypingErrorsRecorded, metasIn, recordTypingError)
import Vehicle.Compile.Type.System (NetworkTypes, TCM, TypeSystem (..))
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin (..))
import Vehicle.Data.Universe (UniverseLevel (..))
import Vehicle.Data.Variable.Bound.Context.Generic
import Vehicle.Data.Variable.Bound.Context.Name (MonadReadableNameContext (..))
import Vehicle.Data.Variable.Free.Context (recordOfType)
import Prelude hiding (pi)

--------------------------------------------------------------------------------
-- Bidirectional type-checking

-- Recurses through the expression, switching between check and infer modes.
-- Inserts meta-variables for missing implicit and instance arguments and
-- gathers the constraints over those meta-variables.

-- | Type checking monad with additional bound context for the bidirectional
-- type-checking pass.
type MonadBidirectional builtin m =
  ( TCM builtin m,
    MonadBoundContext (CheckingType builtin) m,
    MonadReader Relevance m
  )

runMonadBidirectional ::
  forall m builtin a.
  (MonadTypeChecker builtin m) =>
  BoundCtx (CheckingType builtin) ->
  Relevance ->
  BoundContextT (CheckingType builtin) (ReaderT Relevance m) a ->
  m a
runMonadBidirectional ctx relevance x =
  runReaderT (runBoundContextT ctx x) relevance

--------------------------------------------------------------------------------
-- Checking

checkDeclType :: forall builtin m name. (TCM builtin m, HasName name Name) => name -> UncheckedType builtin -> m (CheckingType builtin)
checkDeclType ident declType = do
  let pass = bidirectionalPassDoc <+> "type of" <+> quotePretty (nameOf ident)
  logDebug MaxDetail ""
  checkedType <-
    logCompilerSection2 MaxDetail pass $
      checkExprType mempty Relevant (TypeUniverse mempty 0) declType
  -- There is no point checking anything else about the declaration (e.g. its
  -- body or whether its type is valid for its annotation) against an
  -- ill-typed type, as doing so only produces spurious follow-on errors.
  haltIfTypingErrorsRecorded @builtin
  return checkedType

-- | Checks the type parameters of a network, and the types of its inputs and
-- output, which lie beneath them.
checkNetworkTypes ::
  forall builtin m.
  (TCM builtin m) =>
  Identifier ->
  UncheckedTelescope builtin ->
  NonEmpty (UncheckedType builtin) ->
  UncheckedType builtin ->
  m (NetworkTypes (CheckingType builtin))
checkNetworkTypes ident parameters inputTypes outputType = do
  let pass = bidirectionalPassDoc <+> "inputs and output of" <+> quotePretty ident
  (checkedParameters, (checkedInputTypes, checkedOutputType)) <-
    logCompilerSection2 MaxDetail pass $
      runMonadBidirectional @m @builtin emptyBoundCtx Relevant $
        checkTelescope parameters $
          (,) <$> traverse checkType inputTypes <*> checkType outputType
  -- As in `checkDeclType`, don't check anything else against ill-formed types.
  haltIfTypingErrorsRecorded @builtin
  return (checkedParameters, checkedInputTypes, checkedOutputType)
  where
    checkType typ = checkExpr (TypeUniverse mempty 0) typ

-- | Checks that the given expression is of the provided type while
-- generating the necessary constraints along the way, returning a well-typed
-- version of the expression with the necessary implicit and instance arguments
-- inserted.
checkExprType ::
  (TCM builtin m) =>
  BoundCtx (CheckingType builtin) ->
  Relevance ->
  CheckingType builtin ->
  UncheckedExpr builtin ->
  m (CheckingExpr builtin)
checkExprType boundCtx relevance expectedType expr = do
  runMonadBidirectional boundCtx relevance $ checkExpr expectedType expr

-- | Checks that the given expression is of the provided type while
-- generating the necessary constraints along the way, returning a well-typed
-- version of the expression with the necessary implicit and instance arguments
-- inserted.
checkExpr ::
  forall builtin m.
  (MonadBidirectional builtin m) =>
  CheckingType builtin ->
  UncheckedExpr builtin ->
  m (CheckingExpr builtin)
checkExpr expectedType expr = do
  showCheckEntry expectedType expr
  res <- case (expectedType, expr) of
    -- In the case where we have a matching pi binder and lam binder use the pi-binder to
    -- aid inference of lambda binder.
    (Pi _ piBinder resultType, Lam p lamBinder body)
      | visibilityOf piBinder == visibilityOf lamBinder -> do
          -- Check the lambda binder
          checkedLamBinder <- checkBinder lamBinder

          -- Check that the lambda and pi binders have the same type.
          checkPiBinderMatchesLamBinder piBinder checkedLamBinder

          let finalLamBinder = setBinderRelevance checkedLamBinder (relevanceOf piBinder)

          -- Add bound variable to context and check if the type of the expression
          -- matches the expected result type. If the type of the lambda binder still
          -- contains metas then the variable is instead given the type of the pi
          -- binder. The two have been unified, but that unification may be pending
          -- (e.g. if the type of the lambda binder is blocked on an instance), and
          -- the coercion solver unifies, rather than coerces, any expression whose
          -- type is not yet known. Without this, a use of the variable that needs a
          -- coercion (e.g. `\c -> c or p` checked against `Bool -> Bool` in the
          -- decidability system, where `p` is a `Prop`) would instead fix the type
          -- of the variable, contradicting the type of the pi binder. Otherwise the
          -- type of the lambda binder is used, so that any errors refer to the type
          -- the user wrote.
          --
          -- This should eventually be fixed by allowing the CoercionSolver to defer
          -- constraints but I can't get that to work currently so we have this
          -- hack instead.
          lamBinderMetas <- metasIn (Proxy @builtin) (typeOf finalLamBinder)
          let contextBinder
                | MetaSet.null lamBinderMetas = finalLamBinder
                | otherwise = replaceBinderType (typeOf piBinder) finalLamBinder
          checkedBody <- addBinderToContext contextBinder $ checkExpr resultType body

          return $ Lam p finalLamBinder checkedBody

    -- In the case where we have an implicit or instance pi binder then insert a new
    -- lambda expression.
    (Pi _ piBinder resultType, e)
      | isImplicit piBinder || isInstance piBinder -> do
          logDebug MaxDetail $ "inserting-binder" <+> prettyVerbose piBinder

          -- Create a suitable binder
          lamBinderName <- getBinderNameOrFreshName (nameOf piBinder) (typeOf piBinder)
          let lamBinderForm = BinderDisplayForm (OnlyName lamBinderName mempty) False
          let lamBinder =
                piBinder
                  { binderDisplayForm = lamBinderForm
                  }

          -- Re-check the expression
          checkedExpr <- addBinderToContext lamBinder $ checkExpr resultType (liftDBIndices 1 e)

          -- No provenance because compiler-generated lambda does not exist in the user's source code
          return $ Lam mempty lamBinder checkedExpr

    -- Otherwise switch to inference mode
    (_, _) -> viaInfer expectedType expr

  showCheckExit res
  return res

-- | Infers the type of the expression, applied to any implicit and instance
-- arguments that its type starts with, e.g. a declaration `f` becomes
-- `f {?1} {{?2}}`.
inferImplicitApplication ::
  (TCM builtin m) =>
  UncheckedExpr builtin ->
  m (CheckingExpr builtin, CheckingType builtin)
inferImplicitApplication expr =
  runMonadBidirectional mempty Relevant $ do
    (checkedExpr, actualType) <- inferExpr expr
    inferApp checkedExpr actualType []

viaInfer ::
  forall builtin m.
  (MonadBidirectional builtin m) =>
  CheckingType builtin ->
  UncheckedExpr builtin ->
  m (CheckingExpr builtin)
viaInfer expectedType expr = do
  let p = provenanceOf expr
  -- Switch to inference mode
  (checkedExpr, actualType) <- inferExpr expr
  -- Insert any needed implicit or instance arguments
  (appliedCheckedExpr, resultType) <- inferApp checkedExpr actualType []
  case subtypingSystem @builtin of
    -- Check the actual type is a subtype of the expected type
    Just sub -> do
      ctx <- getBoundCtx (Proxy @(CheckingType builtin))
      relevance <- getCurrentRelevance (Proxy @builtin)
      checkCoercion sub ctx relevance p expr appliedCheckedExpr resultType expectedType
    -- Check the expected and the actual types are equal
    Nothing -> do
      checkExprTypesEqual p expr expectedType resultType
      return appliedCheckedExpr

checkBinder ::
  (MonadBidirectional builtin m) =>
  UncheckedBinder builtin ->
  m (CheckingBinder builtin)
checkBinder binder = do
  let p = provenanceOf binder
  checkedBinderType <- checkExpr (TypeUniverse p 0) (typeOf binder)
  let checkedBinder = replaceBinderType checkedBinderType binder
  return checkedBinder

checkTelescope ::
  (MonadBidirectional builtin m) =>
  UncheckedTelescope builtin ->
  m a ->
  m (CheckingTelescope builtin, a)
checkTelescope telescope checkBody = case telescope of
  [] -> ([],) <$> checkBody
  binder : binders -> do
    checkedBinder <- checkBinder binder
    (checkedBinders, checkedFields) <-
      addBinderToContext checkedBinder $
        checkTelescope binders checkBody
    return (checkedBinder : checkedBinders, checkedFields)

--------------------------------------------------------------------------------
-- Inference

inferExprType ::
  (TCM builtin m) =>
  BoundCtx (CheckingType builtin) ->
  Relevance ->
  UncheckedExpr builtin ->
  m (CheckingExpr builtin, CheckingType builtin)
inferExprType boundCtx relevance expr = do
  runMonadBidirectional boundCtx relevance $ inferExpr expr

-- | Takes in an unchecked expression and attempts to infer it's type.
-- Returns the expression annotated with its type as well as the type itself.
inferExpr ::
  forall builtin m.
  (MonadBidirectional builtin m) =>
  UncheckedExpr builtin ->
  m (CheckingExpr builtin, CheckingType builtin)
inferExpr e = do
  showInferEntry e
  res <- case e of
    -- TODO fix once we have a universe solver up and running.
    Universe p (UniverseLevel l) -> return (Universe p (UniverseLevel l), TypeUniverse p l)
    Meta p m -> do
      metaType <- getMetaType m
      return (Meta p m, metaType)
    Hole p _name -> do
      -- Replace the hole with meta-variable.
      -- NOTE, different uses of the same hole name will be interpreted
      -- as different meta-variables.
      relevance <- ask
      boundCtx <- getBoundCtx (Proxy @(CheckingType builtin))
      metaType <- freshMetaExpr p (TypeUniverse p 0) relevance boundCtx
      metaExpr <- freshMetaExpr p metaType relevance boundCtx
      return (metaExpr, metaType)
    Pi p binder body -> do
      checkedBinder <- checkBinder binder
      checkedBody <- addBinderToContext checkedBinder $ checkExpr (TypeUniverse p 0) body
      return (Pi p checkedBinder checkedBody, TypeUniverse p 0)
    App fun args -> do
      (checkedFun, checkedFunType) <- inferExpr fun
      inferApp checkedFun checkedFunType (NonEmpty.toList args)
    BoundVar p i -> do
      ctx <- getBoundCtx (Proxy @(CheckingType builtin))
      let binder = lookupIxInBoundCtx i ctx
      currentRelevance <- getCurrentRelevance (Proxy @builtin)
      when (currentRelevance == Relevant && relevanceOf binder == Irrelevant) $ do
        let varName = fromMaybe "<unknown>" $ nameOf binder
        -- The type of the variable is still known, so record the error
        -- and carry on checking as normal.
        recordTypingError $ RelevantUseOfIrrelevantVariable $ RelevantUseOfIrrelevantVariableError (Proxy @builtin) p varName
      let liftedCheckedType = liftDBIndices (Lv $ unIx i + 1) (typeOf binder)
      return (BoundVar p i, liftedCheckedType)
    FreeVar p ident -> do
      originalType <- getDeclType (Proxy @builtin) ident
      return (FreeVar p ident, originalType)
    Let p boundExpr binder body -> do
      -- Check the binder is correct
      checkedBinder <- checkBinder binder

      -- Check that the expression being bound is correct.
      let typeOfBoundExpr = typeOf checkedBinder
      checkedBoundExpr <- checkExpr typeOfBoundExpr boundExpr

      -- Check the type of the body, with the bound variable added to the context.
      (checkedBody, typeOfBody) <-
        addBinderToContext checkedBinder $ inferExpr body

      -- Substitute through the type of the bound expression to preserve well-typedness
      -- TODO there is a bug here. The generated meta-variables will have the binder
      -- in scope, but in reality the binder value is known. To fix this we should alter
      -- the context to store the values.
      let finalType = checkedBoundExpr `substDBInto` typeOfBody
      return (Let p checkedBoundExpr checkedBinder checkedBody, finalType)
    Lam p binder body -> do
      checkedBinder <- checkBinder binder
      (checkedBody, typeOfBody) <- addBinderToContext checkedBinder $ inferExpr body
      return (Lam p checkedBinder checkedBody, Pi p checkedBinder typeOfBody)
    Builtin p op -> do
      typ <- typeBuiltin p op
      return (Builtin p op, typ)
    Record p uncheckedRecordType uncheckedFields -> do
      (checkedRecordType, expectedFieldTypes) <- checkRecordTypeAndCalculateRecordFieldTypes p uncheckedRecordType
      checkedFields <- traverse (checkRecordField expectedFieldTypes) uncheckedFields
      return (Record p checkedRecordType checkedFields, checkedRecordType)
    RecordProj p uncheckedRecordType uncheckedRecord field -> do
      (checkedRecordType, expectedFieldTypes) <- checkRecordTypeAndCalculateRecordFieldTypes p uncheckedRecordType
      checkedRecord <- checkExpr checkedRecordType uncheckedRecord
      let fieldType = lookupRecordField expectedFieldTypes field
      return (RecordProj p checkedRecordType checkedRecord field, fieldType)

  showInferExit res
  return res

checkRecordTypeAndCalculateRecordFieldTypes ::
  forall builtin m.
  (MonadBidirectional builtin m) =>
  Provenance ->
  UncheckedType builtin ->
  m (CheckingType builtin, CheckingRecordFields builtin)
checkRecordTypeAndCalculateRecordFieldTypes p uncheckedRecordType = do
  checkedRecordType <- checkExpr (Universe p 0) uncheckedRecordType

  (recordIdent, recordParameters) <- case recordOfType checkedRecordType of
    Just result -> return result
    Nothing ->
      developerError $
        "Ill-formed record type found during type-checking:"
          <> lineIndent (prettyVerbose checkedRecordType)

  (telescope, fields) <- getRecordDefinition (Proxy @builtin) recordIdent
  let substField = calculateRarameterisedRecordFieldType telescope recordParameters
  let finalFields = mapRecordFields substField fields

  return (checkedRecordType, finalFields)

checkRecordDefinition ::
  forall builtin m.
  (MonadTypeChecker builtin m, TypeSystem builtin) =>
  UncheckedTelescope builtin ->
  UncheckedRecordFields builtin ->
  m (CheckingTelescope builtin, CheckingRecordFields builtin)
checkRecordDefinition t f =
  runMonadBidirectional @m @builtin emptyBoundCtx Relevant $ checkRecordFieldsDef f t

checkRecordFieldsDef ::
  forall builtin m.
  (MonadBidirectional builtin m) =>
  UncheckedRecordFields builtin ->
  UncheckedTelescope builtin ->
  m (CheckingTelescope builtin, CheckingRecordFields builtin)
checkRecordFieldsDef fields = \case
  [] -> do
    checkedFields <- traverseRecordFields (checkExpr (Universe mempty 0)) fields
    return ([], checkedFields)
  binder : binders -> do
    checkedBinder <- checkBinder binder
    (checkedBinders, checkedFields) <-
      addBinderToContext checkedBinder $ checkRecordFieldsDef fields binders
    return (checkedBinder : checkedBinders, checkedFields)

-- | Takes a function and its arguments, inserts any needed implicits
-- or instance arguments and then returns the function applied to the full
-- list of arguments as well as the result type.
inferApp ::
  forall builtin m.
  (MonadBidirectional builtin m) =>
  CheckingExpr builtin ->
  CheckingType builtin ->
  [UncheckedArg builtin] ->
  m (CheckingExpr builtin, CheckingType builtin)
inferApp fun funType args = do
  relevance <- getCurrentRelevance (Proxy @builtin)
  ctx <- getBoundCtx (Proxy @(CheckingType builtin))
  let insertionProblem =
        ArgInsertionProblem
          { originalFun = fun,
            originalArgs = args,
            originalType = funType,
            checkedArgs = mempty,
            currentExpectedType = funType,
            uncheckedArgs = args,
            contextRelevance = relevance
          }
  result <- solveArgInsertionProblem checkExprType ctx insertionProblem
  case result of
    ArgInsertionSolved expr typ -> return (expr, typ)
    ArgInsertionBlocked problem blockingMetas -> createFreshApplicationConstraint ctx problem blockingMetas
    ArgInsertionFailed problem err -> createFailedApplicationConstraint ctx problem err

-------------------------------------------------------------------------------
-- Utility functions

checkExprTypesEqual ::
  forall builtin m.
  (MonadBidirectional builtin m) =>
  Provenance ->
  UncheckedExpr builtin ->
  CheckingType builtin ->
  CheckingType builtin ->
  m ()
checkExprTypesEqual p expr expectedType actualType = do
  ctx <- getBoundCtx (Proxy @(CheckingType builtin))
  let origin =
        CheckingExprType $
          CheckingExpr
            { checkedExpr = Right expr,
              checkedExprCtx = ctx,
              checkedExprExpectedType = expectedType,
              checkedExprActualType = actualType
            }
  createFreshUnificationConstraint p ctx origin expectedType actualType

checkPiBinderMatchesLamBinder ::
  forall builtin m.
  (MonadBidirectional builtin m) =>
  CheckingBinder builtin ->
  CheckingBinder builtin ->
  m ()
checkPiBinderMatchesLamBinder piBinder lamBinder = do
  ctx <- getBoundCtx (Proxy @(CheckingType builtin))
  let expectedType = typeOf piBinder
  let actualType = typeOf lamBinder
  let origin =
        CheckingExprType $
          CheckingExpr
            { checkedExpr = Left (nameOf lamBinder),
              checkedExprCtx = ctx,
              checkedExprExpectedType = expectedType,
              checkedExprActualType = actualType
            }
  createFreshUnificationConstraint (provenanceOf lamBinder) ctx origin expectedType actualType

checkRecordField ::
  (MonadBidirectional builtin m) =>
  GenericRecordFields (CheckingType builtin) ->
  UncheckedRecordField builtin ->
  m (CheckingRecordField builtin)
checkRecordField declaredFields (field, value) = do
  let fieldType = lookupRecordField declaredFields field
  checkedValue <- checkExpr fieldType value
  return (field, checkedValue)

getCurrentRelevance :: (MonadBidirectional builtin m) => Proxy builtin -> m Relevance
getCurrentRelevance _ = ask

--------------------------------------------------------------------------------
-- Debug functions

bidirectionalPassDoc :: Doc a
bidirectionalPassDoc = "bidirectional pass over"

showCheckEntry :: forall builtin m. (MonadBidirectional builtin m) => CheckingType builtin -> UncheckedExpr builtin -> m ()
showCheckEntry t e = do
  ctx <- getNameContext
  logDebug MaxDetail $ "check-entry" <+> prettyExternal (WithContext e ctx) <+> ":" <+> prettyExternal (WithContext t ctx) -- <+> "::::" <+> pretty (length ctx)
  incrCallDepth

showCheckExit :: forall builtin m. (MonadBidirectional builtin m) => CheckingExpr builtin -> m ()
showCheckExit e = do
  decrCallDepth
  ctx <- getNameContext
  logDebug MaxDetail $ "check-exit " <+> prettyExternal (WithContext e ctx)

showInferEntry :: forall builtin m. (MonadBidirectional builtin m) => UncheckedExpr builtin -> m ()
showInferEntry e = do
  ctx <- getNameContext
  logDebug MaxDetail $ "infer-entry" <+> prettyExternal (WithContext e ctx)
  incrCallDepth

showInferExit :: forall builtin m. (MonadBidirectional builtin m) => (CheckingExpr builtin, CheckingType builtin) -> m ()
showInferExit (e, t) = do
  decrCallDepth
  ctx <- getNameContext
  -- logDebug MaxDetail $ "infer-exit " <+> prettyVerbose e <+> ":" <+> prettyVerbose t <+> pretty (length ctx)
  logDebug MaxDetail $ "infer-exit " <+> prettyExternal (WithContext e ctx) <+> ":" <+> prettyExternal (WithContext t ctx)
