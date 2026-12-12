{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Vehicle.Compile.Type.Constraint.UnificationSolver
  ( runUnificationSolver,
    createFreshUnificationConstraint,
    solveUnificationConstraint,
    unify,
    UnificationResult (..),
  )
where

import Control.Monad (forM, join, when)
import Control.Monad.Except (ExceptT, MonadError (..), runExceptT)
import Control.Monad.Trans (lift)
import Data.Either (isRight, rights)
import Data.IntMap (IntMap)
import Data.IntMap qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty (toList)
import Data.Map.Ordered.Strict qualified as OMap
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Error
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet (null, singleton)
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin (..))
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Variable.Bound.Context.Generic
import Vehicle.Data.Variable.Bound.Context.Name.Core (NamedBoundCtx)
import Vehicle.Data.Variable.Bound.Level
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))

--------------------------------------------------------------------------------
-- Unification solver

-- See https://github.com/AndrasKovacs/elaboration-zoo/
-- for an excellent tutorial on the algorithm.

-- | Attempts to solve as many unification constraints as possible.
runUnificationSolver :: (MonadUnify builtin m) => Proxy builtin -> Bool -> m ()
runUnificationSolver proxy topLevel =
  logCompilerSection2 MaxDetail "unification solver run" $
    runConstraintSolver
      getActiveUnificationConstraints
      setUnificationConstraints
      solveUnificationConstraint
      topLevel
      proxy

--------------------------------------------------------------------------------
-- Unification algorithm

type MonadUnify builtin m =
  ( MonadTypeChecker builtin m,
    TypableBuiltin builtin
  )

type UnificationProblem builtin =
  ( BoundCtx (Type builtin),
    ThunkWithMetas builtin,
    ThunkWithMetas builtin
  )

type ConstraintInfo builtin =
  ( UnificationProblem builtin,
    MetaSet
  )

infoBoundCtx :: ConstraintInfo builtin -> BoundCtx (Type builtin)
infoBoundCtx ((ctx, _, _), _) = ctx

data UnificationResult builtin
  = Success
  | -- | Always an error
    HardFailure (NonEmpty (UnificationProblem builtin))
  | -- | Only an error when further reduction will never occur.
    Blocked (NonEmpty (ConstraintInfo builtin))

-- | Adds an entirely new unification constraint (as opposed to one
-- derived from another constraint).
createFreshUnificationConstraint ::
  forall builtin m.
  (MonadTypeChecker builtin m, TypableBuiltin builtin) =>
  Provenance ->
  BoundCtx (Type builtin) ->
  UnificationConstraintOrigin builtin ->
  Type builtin ->
  Type builtin ->
  m ()
createFreshUnificationConstraint p ctx origin expectedType actualType = do
  let env = boundContextToEnv ctx
  let normExpectedType = Unforced env expectedType
  let normActualType = Unforced env actualType
  context <- createFreshConstraintCtx p ctx
  let constraint = Unify origin normExpectedType normActualType
  solveUnificationConstraint (WithContext constraint context)

solveUnificationConstraint ::
  forall builtin m.
  (MonadUnify builtin m) =>
  WithContext (UnificationConstraint builtin) ->
  m ()
solveUnificationConstraint (WithContext (Unify origin e1 e2) ctx) = do
  result <- unify (boundContextOf ctx) e1 e2
  case result of
    Success -> return ()
    Blocked blockedProblems -> do
      newConstraints <- forM blockedProblems $ createNewConstraint ctx origin
      addUnificationConstraints $ NonEmpty.toList newConstraints
    HardFailure failedProblems -> do
      finalFailedConstraints <- forM failedProblems $ \problem ->
        createNewConstraint ctx origin (problem, mempty)
      freeCtx <- getFreeCtx (Proxy @builtin)
      let err = FailedUnificationConstraints $ FailedUnificationConstraintsError freeCtx finalFailedConstraints
      -- Record the failure and discard the constraint, rather than halting,
      -- so that other independent errors in the declaration can be found.
      recordTypingError err

createNewConstraint ::
  (MonadUnify builtin m) =>
  ConstraintContext builtin ->
  UnificationConstraintOrigin builtin ->
  (UnificationProblem builtin, MetaSet) ->
  m (WithContext (UnificationConstraint builtin))
createNewConstraint constraintCtx origin ((boundCtx, e1, e2), blockingMetas) = do
  newConstraint <- WithContext (Unify origin e1 e2) <$> copyContext constraintCtx (Just boundCtx)
  return $ blockConstraintOn newConstraint blockingMetas

unify ::
  forall builtin m.
  (MonadUnify builtin m) =>
  BoundCtx (Type builtin) ->
  ThunkWithMetas builtin ->
  ThunkWithMetas builtin ->
  m (UnificationResult builtin)
unify ctx e1 e2 = do
  -- Force the heads of both expressions
  let namedCtx = toNamedBoundCtx ctx
  let prettyExpr e = prettyExternal (WithContext e namedCtx)
  let passDoc = "unifying" <+> prettyExpr e1 <+> "~" <+> prettyExpr e2 -- <+> "in context" <+> prettyVerbose ctx
  logIndent MaxDetail passDoc $ do
    (ne1, e1BlockingMetas) <- forceThunkWithMetas namedCtx e1
    (ne2, e2BlockingMetas) <- forceThunkWithMetas namedCtx e2
    logDebug MaxDetail $ "forced-lhs:" <+> prettyExpr (Forced ne1)
    logDebug MaxDetail $ "forced-rhs:" <+> prettyExpr (Forced ne2)
    -- Construct the new constraint information
    let blockingMetas = e1BlockingMetas <> e2BlockingMetas
    let constraintInfo = ((ctx, Forced ne1, Forced ne2), blockingMetas)

    -- Perform the unification
    unification constraintInfo (ne1, ne2)

instance Semigroup (UnificationResult builtin) where
  HardFailure r1 <> HardFailure r2 = HardFailure (r1 <> r2)
  r1@HardFailure {} <> _ = r1
  _ <> r2@HardFailure {} = r2
  Blocked m1 <> Blocked m2 = Blocked (m1 <> m2)
  r1@Blocked {} <> _ = r1
  _ <> r2@Blocked {} = r2
  Success <> Success = Success

instance Monoid (UnificationResult builtin) where
  mempty = Success

-- | Create a new unification constraint, copying the context as appropriate.
subUnify ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  ThunkWithMetas builtin ->
  ThunkWithMetas builtin ->
  m (UnificationResult builtin)
subUnify info = unify (infoBoundCtx info)

block ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  Maybe MetaSet ->
  m (UnificationResult builtin)
block (problem, originalBlockingMetas) maybeRefinedBlockingMetas = do
  let blockingMetas = fromMaybe originalBlockingMetas maybeRefinedBlockingMetas
  if MetaSet.null blockingMetas
    then return $ HardFailure [problem]
    else return $ Blocked [(problem, blockingMetas)]

pattern (:~:) :: a -> b -> (a, b)
pattern x :~: y = (x, y)

unification ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  (ForcedValueWithMetas builtin, ForcedValueWithMetas builtin) ->
  m (UnificationResult builtin)
unification info = \case
  -----------------------
  -- Rigid-rigid cases --
  -----------------------
  VUniverse l1 :~: VUniverse l2
    | l1 == l2 -> solveTrivially
  VBoundVar v1 spine1 :~: VBoundVar v2 spine2
    | v1 == v2 -> solveSpine info spine1 spine2
  VFreeVar v1 spine1 :~: VFreeVar v2 spine2
    | v1 == v2 -> solveSpine info spine1 spine2
  VBuiltin b1 spine1 :~: VBuiltin b2 spine2
    | b1 == b2 -> solveSpine info spine1 spine2
    | isConstructor b1 && isConstructor b2 -> hardFail info
  VPi binder1 closure1 :~: VPi binder2 closure2
    | visibilityMatches binder1 binder2 -> solveClosure info (binder1, closure1) (binder2, closure2)
  VLam binder1 closure1 :~: VLam binder2 closure2 ->
    solveClosure info (binder1, closure1) (binder2, closure2)
  VRecord ident1 fields1 :~: VRecord ident2 fields2
    | ident1 == ident2 -> solveRecords info fields1 fields2
  VRecordAcc _recordType1 record1 field1 spine1 :~: VRecordAcc _recordType2 record2 field2 spine2
    | field1 == field2 -> do
        recordResult <- subUnify info record1 record2
        spineResult <- solveSpine info spine1 spine2
        return $ recordResult <> spineResult
  ---------------------
  -- Flex-flex cases --
  ---------------------
  VMeta meta1 spine1 :~: VMeta meta2 spine2
    | meta1 == meta2 -> solveSpine info spine1 spine2
    -- The longer spine normally means its in a deeper scope. This minor
    -- optimisation tries to solve the deeper meta first.
    | length spine1 < length spine2 -> solveFlexFlex info (meta2, spine2) (meta1, spine1)
    | otherwise -> solveFlexFlex info (meta1, spine1) (meta2, spine2)
  ----------------------
  -- Flex-rigid cases --
  ----------------------
  VMeta meta spine :~: e -> solveFlexRigid info (meta, spine) e
  e :~: VMeta meta spine -> solveFlexRigid info (meta, spine) e
  ------------------
  -- Blocked case --
  ------------------
  _ -> block info Nothing

solveTrivially :: (MonadUnify builtin m) => m (UnificationResult builtin)
solveTrivially = do
  logDebug MaxDetail "solved-trivially"
  return Success

solveArg ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  (UnforcedArgWithMetas builtin, UnforcedArgWithMetas builtin) ->
  m (UnificationResult builtin)
solveArg info (arg1, arg2)
  | not (visibilityMatches arg1 arg2) = hardFail info
  -- Don't unify instances, they should be uniquely determined by the type.
  | isInstance arg1 = return Success
  | otherwise = subUnify info (argExpr arg1) (argExpr arg2)

solveSpine ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  UnforcedSpineWithMetas builtin ->
  UnforcedSpineWithMetas builtin ->
  m (UnificationResult builtin)
solveSpine info args1 args2
  | length args1 /= length args2 = hardFail info
  | otherwise = mconcat <$> traverse (solveArg info) (zip args1 args2)

solveRecords ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  SearchableRecordFields (ThunkWithMetas builtin) ->
  SearchableRecordFields (ThunkWithMetas builtin) ->
  m (UnificationResult builtin)
solveRecords info fields1 fields2 = do
  -- Note we don't need to check that the fields align as scope checking should have
  -- already done this for us.
  let sharedFields = OMap.assocs $ OMap.intersectionWith (const (,)) fields1 fields2
  let solveField (_name, (v1, v2)) = subUnify info v1 v2
  mconcat <$> traverse solveField sharedFields

solveClosure ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  (UnforcedBinderWithMetas builtin, ClosureWithMetas builtin) ->
  (UnforcedBinderWithMetas builtin, ClosureWithMetas builtin) ->
  m (UnificationResult builtin)
solveClosure info (binder1, closure1) (binder2, closure2) = do
  -- Unify binder constraints
  binderConstraint <- subUnify info (typeOf binder1) (typeOf binder2)

  -- Evaluate the normalised bodies of the lambdas
  let lv = boundCtxLv $ infoBoundCtx info
  let nbody1 = extendClosureWithBound closure1 binder1 lv
  let nbody2 = extendClosureWithBound closure2 binder2 lv

  -- Update the context.
  let updatedInfo = updateInfoUnderBinder info (binder1, binder2)

  -- Unify the two bodies
  bodyConstraint <- subUnify updatedInfo nbody1 nbody2

  -- Return the result
  return $ binderConstraint <> bodyConstraint

solveFlexFlex ::
  forall builtin m.
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  (MetaID, UnforcedSpineWithMetas builtin) ->
  (MetaID, UnforcedSpineWithMetas builtin) ->
  m (UnificationResult builtin)
solveFlexFlex info (meta1, spine1) (meta2, spine2) = do
  let proxy = Proxy @builtin
  c1 <- length <$> getMetaCtx proxy meta1
  c2 <- length <$> getMetaCtx proxy meta2
  let (ctx1Args, extraArgs1) = splitAt c1 spine1
  let (ctx2Args, extraArgs2) = splitAt c2 spine2

  if not (null extraArgs1) && length extraArgs1 == length extraArgs2
    then do
      -- This is a massive hack assuming that the meta is always an injective function.
      -- This is to allow the instance unification to work in the `Decidable` typing
      -- subsystem when inferring if `(Tensor Bool) ds` -> `(\_ds -> Type)` or `Tensor Bool`)
      metaResult <- subUnify info (Forced $ VMeta meta1 ctx1Args) (Forced $ VMeta meta2 ctx2Args)
      spineResults <- solveSpine info extraArgs1 extraArgs2
      return $ metaResult <> spineResults
    else do
      -- It may be that only one of the two spines is invertible
      maybeRenaming <- invert (infoBoundCtx info) (meta1, spine1)
      case maybeRenaming of
        Nothing -> solveFlexRigid info (meta2, spine2) (VMeta meta1 spine1)
        Just renaming -> solveWithRenaming info meta1 renaming (Forced $ VMeta meta2 spine2)

solveFlexRigid ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  (MetaID, UnforcedSpineWithMetas builtin) ->
  ForcedValueWithMetas builtin ->
  m (UnificationResult builtin)
solveFlexRigid info (metaID, spine) solution = do
  -- Check that 'spine' is a pattern and try to calculate a renaming
  -- of the variables in `solution` to ones available to `meta`
  maybeRenaming <- invert (infoBoundCtx info) (metaID, spine)
  case maybeRenaming of
    Just renaming -> solveWithRenaming info metaID renaming (Forced solution)
    -- This constraint is stuck because it is not pattern; shelve
    -- it for now and hope that another constraint allows us to
    -- progress.
    Nothing -> block info (Just (MetaSet.singleton metaID))

-- | Solves the meta-variable as the solution moved into its own context via the
-- partial renaming produced by `invert`.
solveWithRenaming ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  MetaID ->
  PartialRenaming ->
  ThunkWithMetas builtin ->
  m (UnificationResult builtin)
solveWithRenaming info metaID renaming solution = do
  result <- runExceptT $ renameThunk AllowPruning renaming solution
  case result of
    Right renamedSolution -> do
      solveMeta metaID renamedSolution (infoBoundCtx info)
      return Success
    Left failure -> do
      logDebug MaxDetail $ "unable to solve" <+> pretty metaID <> ":" <+> prettyRenameFailure (codCtx renaming) failure
      case failure of
        -- The constraint may become solvable once other meta-variables are
        -- solved and the ambiguous variable is eliminated.
        AmbiguousVar {} -> block info (Just (MetaSet.singleton metaID))
        _ -> hardFail info

-- | Checks whether the spine of the meta-variable is a pattern, i.e. a list of
-- variables, and if so calculates the partial renaming from the context of the
-- constraint to the context of the meta-variable, e.g.
--
--   ?m 𝓵2 𝓵4 𝓵1  -->  [2 -> 0, 4 -> 1, 1 -> 2]
--
-- A variable that occurs more than once in the spine (e.g. `?m 𝓵2 𝓵2`) is
-- ambiguous: it is left out of the renaming, so a solution exists only if it
-- does not depend on that variable.
invert ::
  forall builtin m.
  (MonadUnify builtin m) =>
  BoundCtx (Type builtin) ->
  (MetaID, UnforcedSpineWithMetas builtin) ->
  m (Maybe PartialRenaming)
invert ctx (metaID, spine) = do
  metaCtxSize <- length <$> getMetaCtx (Proxy @builtin) metaID
  if metaCtxSize < length spine
    then return Nothing
    else
      if useDependentMetas (Proxy @builtin)
        then fmap (mkRenaming (Lv metaCtxSize)) <$> go 0 (mempty, mempty) spine
        else do
          -- Meta-variables do not have dependencies, so the solution lives
          -- in the context of the constraint.
          let identity = IntMap.fromList [(lv, Lv lv) | lv <- [0 .. length ctx - 1]]
          return $ Just $ mkRenaming (boundCtxLv ctx) (identity, mempty)
  where
    mkRenaming size (varMap, ambiguous) =
      PartialRenaming
        { codCtx = toNamedBoundCtx ctx,
          domSize = size,
          varMap = varMap,
          ambiguous = ambiguous,
          occurs = Just metaID
        }

    go :: Int -> (IntMap Lv, IntSet) -> UnforcedSpineWithMetas builtin -> m (Maybe (IntMap Lv, IntSet))
    go i (varMap, ambiguous) = \case
      [] -> return $ Just (varMap, ambiguous)
      (ExplicitArg _ arg : restArgs) -> do
        (fArg, _) <- forceThunkWithMetas (toNamedBoundCtx ctx) arg
        case fArg of
          VBoundVar j []
            | IntMap.member (unLv j) varMap || IntSet.member (unLv j) ambiguous ->
                go (i + 1) (IntMap.delete (unLv j) varMap, IntSet.insert (unLv j) ambiguous) restArgs
            | otherwise ->
                go (i + 1) (IntMap.insert (unLv j) (Lv i) varMap, ambiguous) restArgs
          -- Arguments that are eta-expanded variables could be
          -- eta-reduced, but nothing currently produces them.
          _ -> return Nothing
      -- Not a pattern so return nothing.
      _ -> return Nothing

updateInfoUnderBinder ::
  ConstraintInfo builtin ->
  (UnforcedBinderWithMetas builtin, UnforcedBinderWithMetas builtin) ->
  ConstraintInfo builtin
updateInfoUnderBinder ((ctx, e1, e2), blockingMetas) (binder1, _binder2) = do
  -- Update the context.
  -- NOTE: that we have to unnormalise here indicates something is wrong.
  let unnormBinder = fmap (unnormalise (boundCtxLv ctx)) binder1
  ((unnormBinder : ctx, e1, e2), blockingMetas)

hardFail ::
  (MonadUnify builtin m) =>
  ConstraintInfo builtin ->
  m (UnificationResult builtin)
hardFail (problem, _) = do
  logDebug MaxDetail "failed"
  return $ HardFailure [problem]

--------------------------------------------------------------------------------
-- Partial renamings

-- | A partial renaming moves an expression from the context it currently lives
-- in (the codomain) into another context (the domain), e.g. from the context
-- of a unification constraint into the context of the meta-variable being
-- solved, or from the context of a meta-variable into a restriction of that
-- context. Variables in the codomain that are not in the renaming are out of
-- scope in the domain.
data PartialRenaming = PartialRenaming
  { -- | The names of the variables in the context being renamed from.
    codCtx :: NamedBoundCtx,
    -- | The size of the context being renamed into.
    domSize :: Lv,
    -- | The map from the levels of the codomain to the levels of the domain.
    varMap :: IntMap Lv,
    -- | Variables in the codomain that occur more than once in the spine of the
    -- meta-variable being solved, and therefore cannot be mapped to a unique
    -- variable in the domain. Unlike other variables missing from `varMap`, an
    -- occurrence of one of these does not mean that there is no solution, as
    -- it may be eliminated once other meta-variables are solved.
    ambiguous :: IntSet,
    -- | The meta-variable being solved, if any, which may not occur in the
    -- renamed expression.
    occurs :: Maybe MetaID
  }

-- | Extends the renaming to go underneath a binder.
liftRenaming :: Maybe Name -> PartialRenaming -> PartialRenaming
liftRenaming name PartialRenaming {..} =
  PartialRenaming
    { codCtx = name : codCtx,
      domSize = domSize + 1,
      varMap = IntMap.insert (unLv (boundCtxLv codCtx)) domSize varMap,
      ambiguous = ambiguous,
      occurs = occurs
    }

-- | Whether the dependencies of unsolved meta-variables that are out of
-- scope may be pruned while renaming.
data PruneMode
  = AllowPruning
  | NoPruning

data RenameFailure
  = ScopeEscape Lv
  | AmbiguousVar Lv
  | OccursCheck MetaID

prettyRenameFailure :: NamedBoundCtx -> RenameFailure -> Doc a
prettyRenameFailure ctx = \case
  ScopeEscape lv -> "variable" <+> prettyLv lv <+> "escapes its scope"
  AmbiguousVar lv -> "variable" <+> prettyLv lv <+> "occurs more than once in the spine"
  OccursCheck m -> pretty m <+> "occurs in its own solution"
  where
    prettyLv lv = maybe (pretty lv) pretty (join (lookupLv ctx lv))

type RenameT m = ExceptT RenameFailure m

-- | Renames the thunk. The renaming is always performed on the forced value,
-- for two reasons. Firstly, the decision of whether to prune a dependency of a
-- meta-variable must be made after normalisation, as otherwise a dependency
-- could be pruned on the basis of an occurrence that normalisation would
-- eliminate. Secondly, the solutions of meta-variables are expected to be in
-- normal form by later passes (e.g. monomorphisation compares the implicit
-- arguments of applications syntactically).
renameThunk ::
  (MonadUnify builtin m) =>
  PruneMode ->
  PartialRenaming ->
  ThunkWithMetas builtin ->
  RenameT m (Expr builtin)
renameThunk mode renaming thunk = case thunk of
  -- Applications of free variables are kept as they are rather than unfolded,
  -- so that the solution refers to the declaration (e.g. `inputSize`) rather
  -- than its definition. Declarations are closed so this doesn't affect scoping.
  --
  -- This only works for thunks that haven't yet been forced, as forcing a free
  -- variable unfolds its definition. The more principled fix would be glued
  -- evaluation, where forcing a free variable produces a value that remembers
  -- the unfolded application alongside its definition. Unification would then
  -- compare the unfolded definitions, but solutions (and quoting in general)
  -- would use the application.
  Unforced env expr
    | (FreeVar p ident, args) <- toHead expr -> do
        args' <- traverse (traverse (renameThunk mode renaming . Unforced env)) args
        return $ normAppList (FreeVar p ident) args'
  _ -> do
    (value, _) <- lift $ forceThunkWithMetas (codCtx renaming) thunk
    renameValue mode renaming value

renameValue ::
  forall builtin m.
  (MonadUnify builtin m) =>
  PruneMode ->
  PartialRenaming ->
  ForcedValueWithMetas builtin ->
  RenameT m (Expr builtin)
renameValue mode renaming = \case
  VUniverse u -> return $ Universe p u
  VMeta m spine -> renameMetaApp mode renaming m spine
  VFreeVar v spine -> normAppList (FreeVar p v) <$> goSpine spine
  VBuiltin b spine -> normAppList (Builtin p b) <$> goSpine spine
  VBoundVar v spine -> case IntMap.lookup (unLv v) (varMap renaming) of
    Nothing
      | IntSet.member (unLv v) (ambiguous renaming) -> throwError $ AmbiguousVar v
      | otherwise -> throwError $ ScopeEscape v
    Just v' -> normAppList (BoundVar p (dbLevelToIndex (domSize renaming) v')) <$> goSpine spine
  VRecord recordType fields ->
    Record p <$> go recordType <*> traverseRecordFields go (OMap.assocs fields)
  VRecordAcc recordType record field spine -> do
    proj <- RecordProj p <$> go recordType <*> go record <*> pure field
    normAppList proj <$> goSpine spine
  VPi binder closure -> Pi p <$> traverse go binder <*> renameClosure mode renaming binder closure
  VLam binder closure -> Lam p <$> traverse go binder <*> renameClosure mode renaming binder closure
  where
    p = mempty
    go = renameThunk mode renaming
    goSpine = traverse (traverse go)

-- | Renames the body of a closure underneath its binder.
renameClosure ::
  (MonadUnify builtin m) =>
  PruneMode ->
  PartialRenaming ->
  UnforcedBinderWithMetas builtin ->
  ClosureWithMetas builtin ->
  RenameT m (Expr builtin)
renameClosure mode renaming binder closure = do
  let newRenaming = liftRenaming (nameOf binder) renaming
  let body = extendClosureWithBound closure binder (boundCtxLv (codCtx renaming))
  renameThunk mode newRenaming body

-- | Renames the application of a meta-variable. If it is unsolved then any
-- dependency that is out of scope is pruned (if allowed).
renameMetaApp ::
  forall builtin m.
  (MonadUnify builtin m) =>
  PruneMode ->
  PartialRenaming ->
  MetaID ->
  UnforcedSpineWithMetas builtin ->
  RenameT m (Expr builtin)
renameMetaApp mode renaming m spine = do
  checkOccurs renaming m
  maybeSolution <- lift $ getMetaSolution m
  case maybeSolution of
    Just solution -> do
      value <- lift $ forceApplicationWithMetas (codCtx renaming) (normalised solution) spine
      renameValue mode renaming value
    Nothing -> do
      metaInfo <- lift $ getMetaInfo @builtin m
      let ctxSize = length (metaCtx metaInfo)
      let (depArgs, remainingSpine) = splitAt ctxSize spine
      renamedRemainingSpine <- traverse (traverse (renameThunk mode renaming)) remainingSpine
      -- Note that the dependencies need not be variables, e.g. if `m` was
      -- created under the binder of a function type and the function was then
      -- applied to an arbitrary expression. The dependencies are renamed
      -- without pruning, so that no meta-variable is pruned on the basis of a
      -- dependency that is then itself discarded.
      renamedDepArgs <- traverse (lift . runExceptT . traverse (renameThunk NoPruning renaming)) depArgs
      -- A dependency that mentions an ambiguous variable is never pruned, as
      -- the variable might be the one that the dependency must refer to.
      let ambiguousFailures = [failure | Left failure@AmbiguousVar {} <- renamedDepArgs]
      case (sequence renamedDepArgs, ambiguousFailures, mode) of
        (Right keptDepArgs, _, _) ->
          return $ normAppList (Meta p m) (keptDepArgs <> renamedRemainingSpine)
        (Left _, failure : _, _) ->
          throwError failure
        (Left failure, [], NoPruning) ->
          throwError failure
        (Left _, [], AllowPruning) -> do
          let keep = fmap isRight renamedDepArgs <> replicate (ctxSize - length depArgs) True
          newMeta <- lift $ pruneMeta m keep
          let keptDepArgs = rights renamedDepArgs
          return $ normAppList (Meta p newMeta) (keptDepArgs <> renamedRemainingSpine)
  where
    p = mempty

checkOccurs :: (Monad m) => PartialRenaming -> MetaID -> RenameT m ()
checkOccurs renaming m = when (occurs renaming == Just m) $ throwError (OccursCheck m)

-- | Creates a new meta-variable which only depends on the dependencies of the
-- provided meta-variable at the positions marked `True`, and solves the
-- original meta-variable in terms of it.
pruneMeta ::
  forall builtin m.
  (MonadUnify builtin m) =>
  MetaID ->
  [Bool] ->
  m MetaID
pruneMeta meta keep = do
  metaInfo <- getMetaInfo @builtin meta
  let p = metaProvenance metaInfo
  let ctx = metaCtx metaInfo
  let ctxSize = length ctx
  -- The levels (in the context of `meta`) of the dependencies to keep.
  let keptLevels = [lv | (lv, True) <- zip [0 ..] keep] :: [Int]

  logCompilerSection MaxDetail ("pruning dependencies of" <+> pretty meta <+> "to positions" <+> pretty keptLevels) $ do
    -- Moves an expression living in the first `size` variables of the context
    -- of `meta` into the restricted context.
    let restrictTo size expr = do
          let sizeCtx = drop (ctxSize - size) ctx
          let renaming =
                PartialRenaming
                  { codCtx = toNamedBoundCtx sizeCtx,
                    domSize = Lv (length (filter (< size) keptLevels)),
                    varMap = IntMap.fromList [(lv, Lv i) | (i, lv) <- zip [0 ..] keptLevels, lv < size],
                    ambiguous = mempty,
                    occurs = Nothing
                  }
          result <- runExceptT $ renameThunk AllowPruning renaming (Unforced (boundContextToEnv sizeCtx) expr)
          case result of
            Right restrictedExpr -> return restrictedExpr
            Left failure ->
              developerError $
                "Unable to prune the dependencies of"
                  <+> pretty meta
                  <+> "as"
                  <+> prettyRenameFailure (toNamedBoundCtx sizeCtx) failure

    -- The context is stored with the innermost binder first, and the type of
    -- each binder lives in the context of the binders before it.
    restrictedCtx <-
      sequence
        [ traverse (restrictTo lv) binder
          | (lv, binder) <- zip (reverse [0 .. ctxSize - 1]) ctx,
            lv `elem` keptLevels
        ]
    newMetaType <- restrictTo ctxSize (metaType metaInfo)

    (newMeta, _) <- freshMeta p newMetaType (metaRelevance metaInfo) restrictedCtx
    -- Solve `meta` as the new meta-variable applied to the kept dependencies.
    let keptVars = [Arg Explicit Relevant (BoundVar p (Ix (ctxSize - 1 - lv))) | lv <- keptLevels]
    solveMeta meta (normAppList (Meta p newMeta) keptVars) ctx
    return newMeta
