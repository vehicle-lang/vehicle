module Vehicle.Compile.Type.Monad.Class where

import Control.Monad (unless)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (ReaderT (..))
import Control.Monad.State (StateT (..))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT)
import Control.Monad.Writer.Strict (WriterT (..))
import Data.Foldable (toList)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (partition)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Sequence (Seq, ViewR (..), (><), (|>))
import Data.Sequence qualified as Seq
import GHC.Stack (HasCallStack)
import Prettyprinter (fill)
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal, prettyFriendly, prettyVerbose)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta.Map qualified as MetaMap
import Vehicle.Compile.Type.Meta.Set (MetaSet)
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Meta.Substitution (HasMetas, MetaSubstitutable (..), RawMetaSubstitutable (..))
import Vehicle.Compile.Type.Meta.Substitution qualified as MetaSubstitution
import Vehicle.Compile.Type.Meta.Variable
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Code.ForcedValue (ForcedValueWithMetas, GluedExprWithMetas, ThunkWithMetas, UnforcedSpineWithMetas)
import Vehicle.Data.Code.ModuleInterface
import Vehicle.Data.Variable.Bound.Context.Generic
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Free.Context (addDeclToContext)
import Vehicle.Data.Variable.Free.Context.Class (MonadFreeContext)

--------------------------------------------------------------------------------
-- The overall meta variable context

-- | State for generating fresh names.
type FreshNameState = Int

data TypeCheckerDeclState builtin = TypeCheckerDeclState
  { -- | The declaration being checked, if any. Outside of a declaration
    -- (e.g. when finding the default arguments of a declaration) there is
    -- none, and every constraint may be solved using defaults.
    currentDecl :: !(Maybe (CheckingDecl builtin)),
    -- | The origin and type of each meta variable.
    -- NB: these are stored in *reverse* order from which they were created.
    metaVariableCtx :: !(MetaVariableContext builtin),
    applicationConstraints :: !(Seq (WithContext (ApplicationConstraint builtin))),
    coercionConstraints :: !(Seq (WithContext (CoercionConstraint builtin))),
    unificationConstraints :: !(Seq (WithContext (UnificationConstraint builtin))),
    instanceConstraints :: !(Seq (WithContext (InstanceConstraint builtin))),
    -- | Instance constraints not solvable by instance class resolution
    auxiliaryInstanceConstraints :: !(Seq (WithContext (InstanceConstraint builtin))),
    freshNameState :: !FreshNameState,
    nextConstraintID :: !ConstraintID,
    -- | Errors found in the current declaration that did not prevent
    -- type-checking from continuing. Stored in the order they were found.
    recordedErrors :: !(Seq (TypingError builtin))
  }

emptyTypeCheckerDeclState ::
  (Ord builtin) =>
  TypeCheckerDeclState builtin
emptyTypeCheckerDeclState =
  TypeCheckerDeclState
    { currentDecl = Nothing,
      metaVariableCtx = emptyMetaVariableContext,
      applicationConstraints = mempty,
      coercionConstraints = mempty,
      unificationConstraints = mempty,
      instanceConstraints = mempty,
      auxiliaryInstanceConstraints = mempty,
      freshNameState = 0,
      nextConstraintID = 0,
      recordedErrors = mempty
    }

-- | The meta-variables and constraints relating the variables currently in scope.
data TypeCheckerState builtin = TypeCheckerState
  { -- | The instances of the builtin type-classes, which are available in every
    -- module rather than being exported by any one of them.
    builtinInstances :: !(InstanceDatabase builtin),
    importedModules :: !(ImportedModuleContext builtin),
    currentModuleInterface :: !(ModuleTypingInterface builtin),
    declsByName :: !(Map Identifier (Decl builtin)),
    currentFreeCtx :: !(FreeCtx builtin),
    currentDeclState :: !(TypeCheckerDeclState builtin)
  }

emptyTypeCheckerState ::
  (Ord builtin) =>
  InstanceDatabase builtin ->
  ImportedModuleContext builtin ->
  TypeCheckerState builtin
emptyTypeCheckerState builtinInstances importedModules = do
  let typedModules = fmap (\(_, interface, _) -> moduleDeclarations $ typedModule interface) importedModules
  let importedDeclsByName = mconcat $ fmap (fromMappedValueList identifierOf) typedModules
  TypeCheckerState
    { builtinInstances = builtinInstances,
      importedModules = importedModules,
      currentModuleInterface = emptyModuleTypingInterface,
      currentFreeCtx = mergeImportedFreeCtxs importedModules,
      declsByName = importedDeclsByName,
      currentDeclState = emptyTypeCheckerDeclState
    }

--------------------------------------------------------------------------------
-- The type-checking monad class

-- | The type-checking monad.
class (MonadLogger m, MonadError (TypingError builtin) m, MonadFreeContext builtin m, NormalisableBuiltin builtin, Ord builtin) => MonadTypeChecker builtin m where
  getTypeCheckerState :: m (TypeCheckerState builtin)
  modifyTypeCheckerState :: (TypeCheckerState builtin -> TypeCheckerState builtin) -> m ()

instance (Monoid w, MonadTypeChecker builtin m) => MonadTypeChecker builtin (WriterT w m) where
  getTypeCheckerState = lift getTypeCheckerState
  modifyTypeCheckerState = lift . modifyTypeCheckerState

instance (Monoid w, MonadTypeChecker builtin m) => MonadTypeChecker builtin (ReaderT w m) where
  getTypeCheckerState = lift getTypeCheckerState
  modifyTypeCheckerState = lift . modifyTypeCheckerState

instance (MonadTypeChecker builtin m) => MonadTypeChecker builtin (StateT s m) where
  getTypeCheckerState = lift getTypeCheckerState
  modifyTypeCheckerState = lift . modifyTypeCheckerState

instance (MonadTypeChecker builtin m) => MonadTypeChecker builtin (BoundContextT (CheckingType builtin) m) where
  getTypeCheckerState = lift getTypeCheckerState
  modifyTypeCheckerState = lift . modifyTypeCheckerState

instance (MonadTypeChecker builtin m) => MonadTypeChecker builtin (SupplyT a m) where
  getTypeCheckerState = lift getTypeCheckerState
  modifyTypeCheckerState = lift . modifyTypeCheckerState

instance (MonadTypeChecker builtin m) => MonadTypeChecker builtin (MaybeT m) where
  getTypeCheckerState = lift getTypeCheckerState
  modifyTypeCheckerState = lift . modifyTypeCheckerState

instance (MonadTypeChecker builtin m) => MonadTypeChecker builtin (NameBoundContextT m) where
  getTypeCheckerState = lift getTypeCheckerState
  modifyTypeCheckerState = lift . modifyTypeCheckerState

getsTypeCheckerState :: (MonadTypeChecker builtin m) => (TypeCheckerState builtin -> a) -> m a
getsTypeCheckerState f = f <$> getTypeCheckerState

getTypeCheckerDeclState :: (MonadTypeChecker builtin m) => m (TypeCheckerDeclState builtin)
getTypeCheckerDeclState = getsTypeCheckerState currentDeclState

getsTypeCheckerDeclState :: (MonadTypeChecker builtin m) => (TypeCheckerDeclState builtin -> a) -> m a
getsTypeCheckerDeclState f = getsTypeCheckerState (f . currentDeclState)

modifyTypeCheckerDeclState :: (MonadTypeChecker builtin m) => (TypeCheckerDeclState builtin -> TypeCheckerDeclState builtin) -> m ()
modifyTypeCheckerDeclState f = modifyTypeCheckerState $ \state ->
  state {currentDeclState = f (currentDeclState state)}

--------------------------------------------------------------------------------
-- Operations

getFreshName :: forall builtin m. (MonadTypeChecker builtin m) => CheckingType builtin -> m Name
getFreshName _typ = do
  nameID <- getsTypeCheckerDeclState @builtin freshNameState
  modifyTypeCheckerDeclState @builtin (\state -> state {freshNameState = nameID + 1})
  return $ layoutAsText $ "_x" <> pretty nameID

getMetaVariableCtx :: (MonadTypeChecker builtin m) => m (MetaVariableContext builtin)
getMetaVariableCtx = getsTypeCheckerDeclState metaVariableCtx

getNumberOfMetasCreated :: forall builtin m. (MonadTypeChecker builtin m) => Proxy builtin -> m Int
getNumberOfMetasCreated _ = getsTypeCheckerDeclState @builtin (numberOfMetas . metaVariableCtx)

getInstanceCandidatesFromFreeCtx ::
  (MonadTypeChecker builtin m) =>
  InstanceGoal builtin ->
  m [InstanceCandidate MetaID builtin]
getInstanceCandidatesFromFreeCtx goal = do
  builtins <- getsTypeCheckerState builtinInstances
  imports <- getsTypeCheckerState importedModules
  current <- getsTypeCheckerState currentModuleInterface
  let declared = concatInCombinedContext typingInterface (lookupInstances goal . instanceDatabase) current imports
  return $ lookupInstances goal builtins <> declared

-- | Gets the type from the database
getBuiltinTypeFromDatabase ::
  (MonadTypeChecker builtin m) =>
  builtin ->
  m (CheckingType builtin)
getBuiltinTypeFromDatabase builtin = do
  imports <- getsTypeCheckerState importedModules
  current <- getsTypeCheckerState currentModuleInterface
  let maybeType = lookupInCombinedContext typingInterface (Map.lookup builtin . builtinDatabase) current imports
  case maybeType of
    Nothing -> developerError $ "unexpectedly no type found for builtin" <+> quotePretty builtin
    Just typ -> return $ weaken typ

addBuiltinTypeToDatabase ::
  (MonadTypeChecker builtin m) =>
  builtin ->
  Type builtin ->
  m ()
addBuiltinTypeToDatabase builtin builtinType = do
  let err = developerError $ "Unexpected duplicate types for builtin" <+> quotePretty builtin
  modifyTypeCheckerState $ \state ->
    state
      { currentModuleInterface =
          (currentModuleInterface state)
            { builtinDatabase = Map.insertWithKey err builtin builtinType (builtinDatabase $ currentModuleInterface state)
            }
      }

getIsUnblockedFn ::
  forall builtin m constraint.
  (MonadTypeChecker builtin m) =>
  m (Contextualised constraint (ConstraintContext builtin) -> Bool)
getIsUnblockedFn = do
  metaCtx <- getMetaVariableCtx @builtin
  let isUnblocked = not . constraintIsBlocked (isMetaSolved metaCtx)
  return isUnblocked

metasIn ::
  forall builtin m a.
  (MonadTypeChecker builtin m, HasMetas a) =>
  Proxy builtin ->
  a ->
  m MetaSet
metasIn _ x = do
  s <- getMetaVariableCtx @builtin
  return $ MetaSubstitution.metasIn s x

substMetaVariables ::
  forall builtin m a.
  (MonadTypeChecker builtin m, NormalisableBuiltin builtin, RawMetaSubstitutable m builtin a) =>
  a ->
  m a
substMetaVariables x = do
  s <- getMetaVariableCtx
  MetaSubstitution.substMetas s x

substMetaVariablesAt ::
  forall builtin m a.
  (MonadTypeChecker builtin m, NormalisableBuiltin builtin, MetaSubstitutable m builtin a) =>
  NamedBoundCtx ->
  a ->
  m a
substMetaVariablesAt ctx x = do
  s <- getMetaVariableCtx
  MetaSubstitution.substMetasAt ctx s x

-- | The set of unsolved metas. Note this is O(n).
getUnsolvedMetas :: forall builtin m. (MonadTypeChecker builtin m) => Proxy builtin -> m MetaSet
getUnsolvedMetas _proxy = MetaMap.keys . unsolvedMetaInfos <$> getMetaVariableCtx @builtin

-- | Runs a computation that forces values, using the current solutions to the
-- meta-variables. Also returns the unsolved meta-variables that blocked it.
forceWithMetas ::
  (MonadTypeChecker builtin m) =>
  NamedBoundCtx ->
  MetaSubstitution.ForceT builtin m a ->
  m (a, MetaSet)
forceWithMetas ctx action = do
  metaCtx <- getMetaVariableCtx
  MetaSubstitution.runForceT ctx metaCtx action

forceThunkWithMetas ::
  (MonadTypeChecker builtin m) =>
  NamedBoundCtx ->
  ThunkWithMetas builtin ->
  m (ForcedValueWithMetas builtin, MetaSet)
forceThunkWithMetas ctx value = do
  metaCtx <- getMetaVariableCtx
  MetaSubstitution.forceThunkWithMetas ctx metaCtx value

forceApplicationWithMetas ::
  (MonadTypeChecker builtin m) =>
  NamedBoundCtx ->
  ThunkWithMetas builtin ->
  UnforcedSpineWithMetas builtin ->
  m (ForcedValueWithMetas builtin)
forceApplicationWithMetas ctx value spine = do
  metaCtx <- getMetaVariableCtx
  MetaSubstitution.forceApplicationWithMetas ctx metaCtx value spine

--------------------------------------------------------------------------------
-- Meta-variable creation

-- | Creates a fresh meta variable. Meta variables need to remember what was
-- in the current context when they were created. We do this by creating a
-- meta-variable that takes everything in the current context as an argument
-- and then which is immediately applied to everything in the current context.
-- Post unification, any unneeded context arguments will be normalised away.
-- It returns the name of the meta and the expression of it applied to every
-- variable in the context.
freshMeta ::
  (MonadTypeChecker builtin m) =>
  Provenance ->
  CheckingType builtin ->
  Relevance ->
  BoundCtx (CheckingType builtin) ->
  m (MetaID, CheckingExpr builtin)
freshMeta p metaType relevance boundCtx = do
  -- Construct the information about the meta-variable
  let info = MetaInfo p metaType relevance boundCtx

  -- Add it to the meta context, generating a fresh id
  TypeCheckerDeclState {..} <- getTypeCheckerDeclState
  let (metaID, newMetaVariableCtx) = addFreshMeta info metaVariableCtx
  modifyTypeCheckerDeclState $
    const $
      TypeCheckerDeclState
        { metaVariableCtx = newMetaVariableCtx,
          ..
        }

  -- Create the expression
  metaExpr <- makeMetaExpr p metaID boundCtx
  logDebug MaxDetail $
    "fresh-meta"
      <+> prettyFriendly (WithContext metaExpr (toNamedBoundCtx boundCtx))
      <+> ":"
      <+> prettyFriendly (WithContext metaType (toNamedBoundCtx boundCtx))
  return (metaID, metaExpr)

--------------------------------------------------------------------------------
-- Meta information retrieval

getMetaInfo :: (MonadTypeChecker builtin m) => MetaID -> m (MetaInfo builtin)
getMetaInfo meta = do
  state <- getTypeCheckerDeclState
  return $ lookupMetaInfo (metaVariableCtx state) meta

-- | Get the solution to the meta-variable, returning `Nothing` if it is unsolved.
getMetaSolution :: (MonadTypeChecker builtin m) => MetaID -> m (Maybe (GluedExprWithMetas builtin))
getMetaSolution meta = do
  state <- getTypeCheckerDeclState
  return $ lookupMetaSolution (metaVariableCtx state) meta

getMetaIndex :: [MetaInfo builtin] -> MetaID -> Int
getMetaIndex metaInfo (MetaID m) = length metaInfo - m - 1

getMetaProvenance :: forall builtin m. (MonadTypeChecker builtin m) => Proxy builtin -> MetaID -> m Provenance
getMetaProvenance _ m = metaProvenance <$> getMetaInfo @builtin m

getMetaType :: (MonadTypeChecker builtin m) => MetaID -> m (CheckingType builtin)
getMetaType m = metaType <$> getMetaInfo m

-- | Get the bound context the meta-variable was created in.
getMetaCtx :: (MonadTypeChecker builtin m) => Proxy builtin -> MetaID -> m (BoundCtx (CheckingType builtin))
getMetaCtx _ m = metaCtx <$> getMetaInfo m

getDecl ::
  forall builtin m.
  (MonadTypeChecker builtin m, HasCallStack) =>
  Proxy builtin ->
  Identifier ->
  m (Decl builtin)
getDecl _proxy ident = do
  declsByName <- getsTypeCheckerState @builtin declsByName
  return $ lookupInFreeCtx ident declsByName

getRecordDefinition ::
  (MonadTypeChecker builtin m) =>
  Proxy builtin ->
  Identifier ->
  m (GenericTelescope (GenericExpr hole meta builtin), GenericRecordFields (GenericExpr hole meta builtin))
getRecordDefinition proxy ident = do
  decl <- getDecl proxy ident
  case decl of
    DefRecord (DefRecordInfo _ _ _ params fields _) ->
      return (fmap (fmap weaken) params, mapRecordFields weaken fields)
    _ ->
      developerError $
        pretty ident <+> "is unexpectedly not a record"

getDeclType ::
  (MonadTypeChecker builtin m, HasCallStack) =>
  Proxy builtin ->
  Identifier ->
  m (GenericExpr hole meta builtin)
getDeclType proxy ident = do
  decl <- getDecl proxy ident
  return $ weaken $ case decl of
    DefPostulate info -> defPostulateType info
    DefNetwork info -> networkFunctionType info
    DefDataset info -> defDatasetType info
    DefParameter info -> defParameterType info
    DefFunction info -> defFunctionType info
    DefRecord (DefRecordInfo p _ _ params _ _) -> foldr (Pi p) (Universe p 0) params
    DefEnum info -> Universe (defEnumProvenance info) 0

addTypedDeclToContext ::
  (MonadTypeChecker builtin m) =>
  Decl builtin ->
  m a ->
  m a
addTypedDeclToContext decl cont = do
  modifyTypeCheckerState $ \state ->
    state
      { declsByName = Map.insert (identifierOf decl) decl (declsByName state)
      }
  addDeclToContext decl cont

-- | Computes the set of all metas that are related via constraints to the
-- metas in the provided expression as long as the types of those metas
-- satisfy the provided predicate.
getMetasLinkedToMetasIn ::
  forall builtin m.
  (MonadTypeChecker builtin m) =>
  Seq (WithContext (Constraint builtin)) ->
  CheckingType builtin ->
  m MetaSet
getMetasLinkedToMetasIn allConstraints typeOfInterest = do
  metasInType <- metasIn (Proxy @builtin) typeOfInterest
  constraintMetas <- traverse (metasIn (Proxy @builtin) . objectIn) (toList allConstraints)
  return $ linkedMetas constraintMetas metasInType

-- | Given a collection of groups of linked meta-variables, computes the set
-- of all meta-variables that are transitively linked to the initial set.
linkedMetas :: [MetaSet] -> MetaSet -> MetaSet
linkedMetas groups metas = do
  let (linkedGroups, unlinkedGroups) = partition (not . MetaSet.disjoint metas) groups
  let newMetas = MetaSet.unions (metas : linkedGroups)
  if newMetas == metas
    then metas
    else linkedMetas unlinkedGroups newMetas

-- calculateMetaSolutions :: MetaVariableContext builtin -> MetaMap MetaSet
-- calculateMetaSolutions ctx = MetaMap.filter _ $ _

-- | Creates an expression that abstracts over all bound variables
makeMetaExpr ::
  (Monad m) =>
  Provenance ->
  MetaID ->
  BoundCtx (CheckingType builtin) ->
  m (CheckingExpr builtin)
makeMetaExpr p metaID boundCtx = do
  -- Create bound variables for everything in the context
  let dependencyLevels = [0 .. (length boundCtx - 1)]
  let unnormBoundEnv = [Arg Explicit Relevant (BoundVar p $ Ix i) | i <- reverse dependencyLevels]

  -- Returns a meta applied to every bound variable in the context
  return $ normAppList (Meta p metaID) unnormBoundEnv

abstractOverCtx :: BoundCtx (CheckingType builtin) -> CheckingExpr builtin -> CheckingExpr builtin
abstractOverCtx ctx body = do
  let p = mempty
  let lamBinderForm n = BinderDisplayForm (OnlyName (fromMaybe "_" n) p) True
  -- WARNING: in theory the type of this binder should be `typeOf binder` but because these binders
  -- have temporary mutually recursive dependencies that are eliminated upon substitution
  -- then actualy using `t` here results in meta-substitution looping.
  let lam binder = Lam p (Binder (lamBinderForm (nameOf binder)) Explicit (relevanceOf binder) (TypeUniverse p 0))
  foldr lam body (reverse ctx)

prettyMetas :: forall builtin m a. (MonadTypeChecker builtin m, NormalisableBuiltin builtin, PrintableBuiltin builtin) => Proxy builtin -> MetaSet -> m (Doc a)
prettyMetas _ metas = do
  typedMetaList <- traverse (\m -> (m,) <$> getSubstMetaType @builtin m) (MetaSet.toList metas)
  let docs = fmap (uncurry prettyMetaInternal) typedMetaList
  return $ prettySetLike docs

prettyMeta :: forall builtin m a. (MonadTypeChecker builtin m) => Proxy builtin -> MetaID -> m (Doc a)
prettyMeta _ meta = fill 3 . prettyMetaInternal meta <$> getMetaType @builtin meta

prettyMetaInternal :: (PrintableBuiltin builtin) => MetaID -> CheckingType builtin -> Doc a
prettyMetaInternal m t = pretty m <+> ":" <+> prettyVerbose t

-- | Records an error in the current declaration without halting
-- type-checking. All recorded errors are reported when checking of the
-- declaration finishes.
recordTypingError :: forall builtin m. (MonadTypeChecker builtin m) => TypingError builtin -> m ()
recordTypingError err =
  modifyTypeCheckerDeclState @builtin $ \state ->
    state {recordedErrors = recordedErrors state |> err}

-- | The errors recorded so far in the current declaration.
getRecordedTypingErrors :: forall builtin m. (MonadTypeChecker builtin m) => m (Seq (TypingError builtin))
getRecordedTypingErrors = recordedErrors <$> getTypeCheckerDeclState @builtin

-- | Halts type-checking of the current declaration if any errors have been
-- recorded so far. Used when further checking would only produce spurious
-- follow-on errors, e.g. checking a body against an ill-typed type. The most
-- recent recorded error is thrown rather than recorded, so that the errors are
-- still reported once each and in the order they were found.
haltIfTypingErrorsRecorded :: forall builtin m. (MonadTypeChecker builtin m) => m ()
haltIfTypingErrorsRecorded = do
  errs <- getRecordedTypingErrors @builtin
  case Seq.viewr errs of
    EmptyR -> return ()
    rest :> lastErr -> do
      modifyTypeCheckerDeclState @builtin $ \state -> state {recordedErrors = rest}
      throwError lastErr

-- | Resets all the state associated with the declaration currently being
-- checked, i.e. the current declaration, the meta-variable context, the
-- constraints and the fresh name supply.
resetDeclState :: forall builtin m. (MonadTypeChecker builtin m) => Proxy builtin -> m ()
resetDeclState _ = do
  logDebug MaxDetail "Resetting declaration state"
  modifyTypeCheckerState @builtin $ \state -> do
    state
      { currentDeclState = emptyTypeCheckerDeclState
      }

getSubstMetaType :: forall builtin m. (MonadTypeChecker builtin m, NormalisableBuiltin builtin) => MetaID -> m (CheckingType builtin)
getSubstMetaType m = do
  MetaInfo {..} <- getMetaInfo m
  substMetaVariablesAt (toNamedBoundCtx metaCtx) metaType

updateMetaType :: forall builtin m. (MonadTypeChecker builtin m) => MetaID -> CheckingType builtin -> m ()
updateMetaType m typ = do
  modifyTypeCheckerDeclState $ \state ->
    state
      { metaVariableCtx = setMetaType m typ (metaVariableCtx state)
      }

--------------------------------------------------------------------------------
-- Constraints

generateFreshConstraintID :: forall builtin m. (MonadTypeChecker builtin m) => Proxy builtin -> m ConstraintID
generateFreshConstraintID _ = do
  freshID <- getsTypeCheckerDeclState @builtin nextConstraintID
  modifyTypeCheckerDeclState @builtin $ \state ->
    state {nextConstraintID = nextConstraintID state + 1}
  return freshID

createFreshConstraintCtx ::
  forall builtin m.
  (MonadTypeChecker builtin m) =>
  Provenance ->
  BoundCtx (CheckingType builtin) ->
  m (ConstraintContext builtin)
createFreshConstraintCtx creationProvenance ctx = do
  cid <- generateFreshConstraintID (Proxy @builtin)
  return $ ConstraintContext cid creationProvenance unknownBlockingStatus ctx

getActiveConstraints :: (MonadTypeChecker builtin m) => m (Seq (WithContext (Constraint builtin)))
getActiveConstraints = do
  us <- fmap (mapObject UnificationConstraint) <$> getActiveUnificationConstraints
  as <- fmap (mapObject ApplicationConstraint) <$> getActiveApplicationConstraints
  ts <- fmap (mapObject InstanceConstraint) <$> getActiveInstanceConstraints
  xs <- fmap (mapObject InstanceConstraint) <$> getActiveAuxiliaryInstanceConstraints
  cs <- fmap (mapObject CoercionConstraint) <$> getActiveCoercionConstraints
  return $ us <> ts <> as <> xs <> cs

getActiveConstraintIDs :: forall builtin m. (MonadTypeChecker builtin m) => Proxy builtin -> m IntSet
getActiveConstraintIDs _ = do
  activeConstraints <- getActiveConstraints @builtin
  return $ foldr (IntSet.insert . unConstraintID . constraintID . contextOf) mempty activeConstraints

getActiveUnificationConstraints :: (MonadTypeChecker builtin m) => m (Seq (WithContext (UnificationConstraint builtin)))
getActiveUnificationConstraints = getsTypeCheckerDeclState unificationConstraints

getActiveApplicationConstraints :: (MonadTypeChecker builtin m) => m (Seq (WithContext (ApplicationConstraint builtin)))
getActiveApplicationConstraints = getsTypeCheckerDeclState applicationConstraints

getActiveCoercionConstraints :: (MonadTypeChecker builtin m) => m (Seq (WithContext (CoercionConstraint builtin)))
getActiveCoercionConstraints = getsTypeCheckerDeclState coercionConstraints

getActiveInstanceConstraints :: (MonadTypeChecker builtin m) => m (Seq (WithContext (InstanceConstraint builtin)))
getActiveInstanceConstraints = getsTypeCheckerDeclState instanceConstraints

getActiveAuxiliaryInstanceConstraints :: (MonadTypeChecker builtin m) => m (Seq (WithContext (InstanceConstraint builtin)))
getActiveAuxiliaryInstanceConstraints = getsTypeCheckerDeclState auxiliaryInstanceConstraints

setInstanceConstraints :: (MonadTypeChecker builtin m) => Seq (WithContext (InstanceConstraint builtin)) -> m ()
setInstanceConstraints newConstraints = modifyTypeCheckerDeclState $ \state ->
  state {instanceConstraints = newConstraints}

setApplicationConstraints :: (MonadTypeChecker builtin m) => Seq (WithContext (ApplicationConstraint builtin)) -> m ()
setApplicationConstraints newConstraints = modifyTypeCheckerDeclState $ \state ->
  state {applicationConstraints = newConstraints}

setCoercionConstraints :: (MonadTypeChecker builtin m) => Seq (WithContext (CoercionConstraint builtin)) -> m ()
setCoercionConstraints newConstraints = modifyTypeCheckerDeclState $ \state ->
  state {coercionConstraints = newConstraints}

setUnificationConstraints :: (MonadTypeChecker builtin m) => Seq (WithContext (UnificationConstraint builtin)) -> m ()
setUnificationConstraints newConstraints = modifyTypeCheckerDeclState $ \state ->
  state {unificationConstraints = newConstraints}

setAuxiliaryInstanceConstraints :: (MonadTypeChecker builtin m) => Seq (WithContext (InstanceConstraint builtin)) -> m ()
setAuxiliaryInstanceConstraints newConstraints = modifyTypeCheckerDeclState $ \state ->
  state {auxiliaryInstanceConstraints = newConstraints}

addUnificationConstraints :: (MonadTypeChecker builtin m) => [WithContext (UnificationConstraint builtin)] -> m ()
addUnificationConstraints constraints = do
  unless (null constraints) $ do
    logDebug MaxDetail ("add-constraints:" <> lineIndent (vcat (fmap prettyExternal constraints)))

  modifyTypeCheckerDeclState $ \state ->
    state {unificationConstraints = unificationConstraints state >< Seq.fromList constraints}

addInstanceConstraints :: (MonadTypeChecker builtin m) => [WithContext (InstanceConstraint builtin)] -> m ()
addInstanceConstraints constraints = do
  unless (null constraints) $ do
    logDebug MaxDetail ("add-constraints:" <> lineIndent (vcat (fmap prettyExternal constraints)))

  modifyTypeCheckerDeclState $ \state ->
    state {instanceConstraints = instanceConstraints state >< Seq.fromList constraints}

addApplicationConstraint :: (MonadTypeChecker builtin m) => WithContext (ApplicationConstraint builtin) -> m ()
addApplicationConstraint constraint = do
  logDebug MaxDetail ("add-constraints:" <> lineIndent (prettyExternal constraint))

  modifyTypeCheckerDeclState $ \state ->
    state {applicationConstraints = applicationConstraints state |> constraint}

addCoercionConstraint :: (MonadTypeChecker builtin m) => WithContext (CoercionConstraint builtin) -> m ()
addCoercionConstraint constraint = do
  logDebug MaxDetail ("add-constraints:" <> lineIndent (prettyExternal constraint))

  modifyTypeCheckerDeclState $ \state ->
    state {coercionConstraints = coercionConstraints state |> constraint}

addAuxiliaryInstanceConstraints :: (MonadTypeChecker builtin m) => [WithContext (InstanceConstraint builtin)] -> m ()
addAuxiliaryInstanceConstraints constraints = do
  logDebug MaxDetail ("add-constraints:" <> lineIndent (vcat (fmap prettyExternal constraints)))

  modifyTypeCheckerDeclState $ \state ->
    state {auxiliaryInstanceConstraints = auxiliaryInstanceConstraints state >< Seq.fromList constraints}

removeInstanceConstraint ::
  (MonadTypeChecker builtin m) =>
  Proxy builtin ->
  ConstraintID ->
  m (WithContext (InstanceConstraint builtin))
removeInstanceConstraint _ idToFind = do
  TypeCheckerDeclState {..} <- getTypeCheckerDeclState
  let idOf = constraintID . contextOf
  let result1 = findAndDeleteSeqElem (\c -> idOf c == idToFind) instanceConstraints
  case result1 of
    Just (constraint, remainder) -> do
      modifyTypeCheckerDeclState (const $ TypeCheckerDeclState {instanceConstraints = remainder, ..})
      return constraint
    Nothing -> do
      let result2 = findAndDeleteSeqElem (\c -> idOf c == idToFind) auxiliaryInstanceConstraints
      case result2 of
        Just (constraint, remainder) -> do
          modifyTypeCheckerDeclState (const $ TypeCheckerDeclState {auxiliaryInstanceConstraints = remainder, ..})
          return constraint
        Nothing -> do
          developerError $ "Could not find instance constraint with ID" <+> pretty idToFind <+> "to delete"

-- | Create a new fresh copy of the context for a new constraint
copyContext ::
  forall builtin m.
  (MonadTypeChecker builtin m) =>
  ConstraintContext builtin ->
  Maybe (BoundCtx (CheckingType builtin)) ->
  m (ConstraintContext builtin)
copyContext (ConstraintContext _ creationProv _ ctx) maybeNewCtx = do
  newID <- generateFreshConstraintID (Proxy @builtin)
  let newCtx = fromMaybe ctx maybeNewCtx
  return $ ConstraintContext newID creationProv unknownBlockingStatus newCtx

--------------------------------------------------------------------------------
-- Constraints
--------------------------------------------------------------------------------

setCurrentDecl :: forall builtin m. (MonadTypeChecker builtin m) => Maybe (CheckingDecl builtin) -> m ()
setCurrentDecl maybeDecl = modifyTypeCheckerDeclState $ \state ->
  state {currentDecl = maybeDecl}

getCurrentDecl :: forall builtin m. (MonadTypeChecker builtin m, NormalisableBuiltin builtin) => m (Maybe (CheckingDecl builtin))
getCurrentDecl = do
  maybeDecl <- currentDecl <$> getTypeCheckerDeclState @builtin
  case maybeDecl of
    Nothing -> return Nothing
    Just decl -> do
      substDecl <- substMetaVariables decl
      setCurrentDecl (Just substDecl)
      return (Just substDecl)

--------------------------------------------------------------------------------
-- Other
--------------------------------------------------------------------------------

-- | Every free variable in the expression which is missing implicit arguments
-- gets them inserted automatically.
prependMissingFreeVarImplicitArgs ::
  forall m builtin.
  (MonadTypeChecker builtin m) =>
  UncheckedExpr builtin ->
  m (UncheckedExpr builtin)
prependMissingFreeVarImplicitArgs = traverseFreeVarsM (const id) processFreeVar
  where
    processFreeVar :: FreeVarUpdate m Name MetaID builtin
    processFreeVar f p ident args = do
      declType <- getDeclType (Proxy @builtin) ident
      args' <- traverseArgs f args
      finalArgs <- insertNewArgs args' declType
      return $ normAppList (FreeVar p ident) finalArgs

    -- For each leading auto-generalised implicit Pi binder, consume the
    -- matching implicit from the spine.
    insertNewArgs :: [UncheckedArg builtin] -> CheckingType builtin -> m [UncheckedArg builtin]
    insertNewArgs as = \case
      Pi _ binder result | wasInsertedByCompiler binder && isImplicit binder ->
        case as of
          a : rest -> (a :) <$> insertNewArgs rest result
          [] -> return as
      _ -> return as
