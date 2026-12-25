{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.AST.Expr.Scoped
  ( GenericExpr (Universe, Pi, Builtin, BoundVar, FreeVar, Hole, Meta, Let, Lam, Record, RecordProj, App),
    ScopedExpr,
    ScopedType,
    ScopedBinder,
    ScopedArg,
    ScopedTelescope,
    ScopedRecordField,
    ScopedRecordFields,
    ScopedDecl,
    ScopedModule,
    UncheckedExpr,
    UncheckedType,
    UncheckedBinder,
    UncheckedArg,
    UncheckedTelescope,
    UncheckedRecordField,
    UncheckedRecordFields,
    UncheckedDecl,
    Expr,
    Type,
    CheckingExpr,
    CheckingType,
    CheckingBinder,
    CheckingArg,
    CheckingTelescope,
    CheckingRecordField,
    CheckingRecordFields,
    CheckingDecl,
    weakenMetas,
    weakenHoles,
    weaken,
    removeMetas,
    removeHoles,
    traverseMetas,
    Binder,
    Arg,
    Telescope,
    RecordField,
    RecordFields,
    Decl,
    Module,
    normAppList,
    normApp,
    isTypeSynonym,
    mkHole,
    pattern TypeUniverse,
    BuiltinUpdate,
    traverseBuiltinsM,
    traverseBuiltinsUnderBindersM,
    mapBuiltins,
    FreeVarUpdate,
    traverseFreeVarsM,
    freeVarsIn,
    substDBAll,
    substDBInto,
    substArgs,
    liftDBIndices,
    Substitution,
    substituteDB,
    getBuiltinApp,
    boundVariablesIn,
    replaceProvenance,
    traverseBoundVariables_,
    calculateRarameterisedRecordFieldType,
    networkFunctionType,
    substTelescope,
  )
where

import Control.DeepSeq (NFData)
import Control.Monad (when)
import Control.Monad.Identity (Identity (..))
import Control.Monad.Reader (MonadReader (..), runReader)
import Control.Monad.Writer.Strict (MonadWriter (..), execWriter)
import Data.Bifunctor (Bifunctor (..))
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Serialize (Serialize (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Void (Void, absurd)
import GHC.Generics (Generic)
import Unsafe.Coerce (unsafeCoerce)
import Vehicle.Compile.Sugar.Binders (HasBasicBinders (..), HasBuiltinBinders (..))
import Vehicle.Data.AST.Provenance.Traversable
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Code.Interface (HasBuiltinConstructor (..), HasLambdaConstructor)
import Vehicle.Data.Code.Interface.Args (HasLambdaConstructor (..))
import Vehicle.Data.Universe (UniverseLevel (..))
import Vehicle.Data.Variable.Bound.Index (Ix (..))
import Vehicle.Data.Variable.Bound.Level.Core (Lv (..), dbIndexToLevel, dbLevelToIndex)
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Expressions

-- | Type of Vehicle internal expressions, in which variables are represented
-- by de Bruijn indices (if bound locally) or identifiers (if they refer to
-- other declarations).
--
-- The expression is parameterised by the contents of its holes and of its
-- meta-variables, so that each phase of the compiler can rule out those that
-- cannot occur in it by instantiating them with `Void`.
data GenericExpr hole meta builtin
  = -- | A universe, used to type types.
    Universe
      Provenance
      UniverseLevel
  | -- | Application of one term to another. Doesn't have provenance as it has no syntax in the grammar.
    UnsafeApp
      (GenericExpr hole meta builtin) -- Function.
      (NonEmpty (GenericArg (GenericExpr hole meta builtin))) -- Arguments.
  | -- | Dependent product (subsumes both functions and universal quantification).
    Pi
      Provenance
      (GenericBinder (GenericExpr hole meta builtin)) -- The bound name
      (GenericExpr hole meta builtin) -- (Dependent) result type.
  | -- | Terms consisting of constants that are built into the language.
    Builtin
      Provenance
      builtin -- Builtin name.
  | -- | Variables that are bound locally by other expressions
    BoundVar
      Provenance
      Ix -- Variable name.
  | -- | Variables that refer to other declarations
    FreeVar
      Provenance
      Identifier -- Declaration name
  | -- | A hole in the program.
    Hole
      Provenance
      !hole -- Hole name.
  | -- | Unsolved meta variables.
    Meta
      Provenance
      !meta -- Meta variable number.
  | -- | Let expressions. We have these in the core syntax because we want to
    -- cross compile them to various backends.
    --
    -- NOTE: that the order of the bound expression and the binder is reversed
    -- to better mimic the flow of the context, which makes writing monadic
    -- operations concisely much easier.
    Let
      Provenance
      (GenericExpr hole meta builtin) -- Bound expression body.
      (GenericBinder (GenericExpr hole meta builtin)) -- Bound expression name.
      (GenericExpr hole meta builtin) -- Expression body.
  | -- | Lambda expressions (i.e. anonymous functions).
    Lam
      Provenance
      (GenericBinder (GenericExpr hole meta builtin)) -- Bound expression name.
      (GenericExpr hole meta builtin) -- Expression body.
  | -- | Records
    Record
      Provenance
      (GenericExpr hole meta builtin) -- Type of the record, e.g. `Pair Int Int`
      (GenericRecordFields (GenericExpr hole meta builtin))
  | -- | Records accessors
    RecordProj
      Provenance
      (GenericExpr hole meta builtin) -- Type of the record, e.g. `Pair Int Int`
      (GenericExpr hole meta builtin) -- The actual record, e.g. `{a = 1, b = 1}`
      FieldName -- The field to access, e.g. `a`
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

--------------------------------------------------------------------------------
-- Safe applications

-- | Smart constructor for applications.
normApp :: GenericExpr hole meta builtin -> NonEmpty (GenericArg (GenericExpr hole meta builtin)) -> GenericExpr hole meta builtin
normApp (UnsafeApp f xs) ys = UnsafeApp f (xs <> ys)
normApp f xs = UnsafeApp f xs

-- | Safe pattern synonym for applications.
pattern App :: GenericExpr hole meta builtin -> NonEmpty (GenericArg (GenericExpr hole meta builtin)) -> GenericExpr hole meta builtin
pattern App f xs <- UnsafeApp f xs
  where
    App f xs = normApp f xs

{-# COMPLETE Universe, App, Pi, Builtin, BoundVar, FreeVar, Hole, Meta, Let, Lam, Record, RecordProj #-}

-- | Smart constructor for applications with possibly no arguments.
normAppList :: GenericExpr hole meta builtin -> [GenericArg (GenericExpr hole meta builtin)] -> GenericExpr hole meta builtin
normAppList f [] = f
normAppList f (x : xs) = App f (x :| xs)

--------------------------------------------------------------------------------
-- Phase-specific expressions
--
-- An expression's `hole` and `meta` parameters record which phase of the
-- compiler it belongs to. Setting either to `Void` means that the
-- corresponding constructor can't occur.
--
--   Phase                           | hole | meta
--   --------------------------------+------+-------
--   Output of the scope-checker     | Name | Void
--   Input to the type-checker       | Name | MetaID
--   Elaborated during type-checking | Void | MetaID
--   Output of the type-checker      | Void | Void

--------------------------------------------------------------------------------
-- Scoped expressions

-- | Expressions output by the scope-checker. They may contain holes, but not
-- meta-variables.
type ScopedExpr = GenericExpr Name Void

type ScopedType builtin = ScopedExpr builtin

type ScopedBinder builtin = GenericBinder (ScopedExpr builtin)

type ScopedArg builtin = GenericArg (ScopedExpr builtin)

type ScopedTelescope builtin = GenericTelescope (ScopedExpr builtin)

type ScopedRecordField builtin = GenericRecordField (ScopedExpr builtin)

type ScopedRecordFields builtin = GenericRecordFields (ScopedExpr builtin)

type ScopedDecl builtin = GenericDecl (ScopedExpr builtin)

type ScopedModule builtin = GenericModule (ScopedExpr builtin)

--------------------------------------------------------------------------------
-- Unchecked expressions

-- | Expressions input to the type-checker. They may contain holes and, as
-- type-checkers for the alternative type systems insert some themselves,
-- meta-variables.
type UncheckedExpr = GenericExpr Name MetaID

type UncheckedType builtin = UncheckedExpr builtin

type UncheckedBinder builtin = GenericBinder (UncheckedExpr builtin)

type UncheckedArg builtin = GenericArg (UncheckedExpr builtin)

type UncheckedTelescope builtin = GenericTelescope (UncheckedExpr builtin)

type UncheckedRecordField builtin = GenericRecordField (UncheckedExpr builtin)

type UncheckedRecordFields builtin = GenericRecordFields (UncheckedExpr builtin)

type UncheckedDecl builtin = GenericDecl (UncheckedExpr builtin)

--------------------------------------------------------------------------------
-- Checking expressions

-- | Expressions that have been elaborated by the type-checker, in which all
-- holes have been replaced by meta-variables.
type CheckingExpr = GenericExpr Void MetaID

type CheckingType builtin = CheckingExpr builtin

type CheckingBinder builtin = GenericBinder (CheckingExpr builtin)

type CheckingArg builtin = GenericArg (CheckingExpr builtin)

type CheckingTelescope builtin = GenericTelescope (CheckingExpr builtin)

type CheckingRecordField builtin = GenericRecordField (CheckingExpr builtin)

type CheckingRecordFields builtin = GenericRecordFields (CheckingExpr builtin)

type CheckingDecl builtin = GenericDecl (CheckingExpr builtin)

--------------------------------------------------------------------------------
-- Checked expressions

-- | Expressions output by the type-checker, which contain neither holes nor
-- meta-variables.
type Expr = GenericExpr Void Void

type Type builtin = Expr builtin

type Binder builtin = GenericBinder (Expr builtin)

type Arg builtin = GenericArg (Expr builtin)

type Telescope builtin = GenericTelescope (Expr builtin)

type RecordField builtin = GenericRecordField (Expr builtin)

type RecordFields builtin = GenericRecordFields (Expr builtin)

type Decl builtin = GenericDecl (Expr builtin)

type Module builtin = GenericModule (Expr builtin)

--------------------------------------------------------------------------------
-- Moving between phases

-- The following functions take constant time, as the representation of an
-- expression doesn't depend on the types of its holes and meta-variables, and
-- an expression contains no values of type `Void`.

-- | Allows an expression without meta-variables to be used where one that may
-- contain them is expected.
weakenMetas :: GenericExpr hole Void builtin -> GenericExpr hole meta builtin
weakenMetas = unsafeCoerce

-- | Allows an expression without holes to be used where one that may contain
-- them is expected.
weakenHoles :: GenericExpr Void meta builtin -> GenericExpr hole meta builtin
weakenHoles = unsafeCoerce

-- | Allows an expression without holes or meta-variables to be used where one
-- that may contain them is expected.
weaken :: GenericExpr Void Void builtin -> GenericExpr hole meta builtin
weaken = unsafeCoerce

-- | Removes the meta-variables from an expression, returning the first one
-- found if the expression contains any.
removeMetas :: GenericExpr hole meta builtin -> Either meta (GenericExpr hole Void builtin)
removeMetas = traverseMetas Left

-- | Removes the holes from an expression, returning the first one found if
-- the expression contains any.
removeHoles :: GenericExpr hole meta builtin -> Either hole (GenericExpr Void meta builtin)
removeHoles = traverseHoles Left

-- | Replaces each hole in the expression with the result of the provided
-- function.
traverseHoles ::
  forall f hole1 hole2 meta builtin.
  (Monad f) =>
  (hole1 -> f hole2) ->
  GenericExpr hole1 meta builtin ->
  f (GenericExpr hole2 meta builtin)
traverseHoles f = go
  where
    go :: GenericExpr hole1 meta builtin -> f (GenericExpr hole2 meta builtin)
    go = \case
      Hole p h -> Hole p <$> f h
      Meta p m -> pure $ Meta p m
      Universe p u -> pure $ Universe p u
      Builtin p b -> pure $ Builtin p b
      FreeVar p v -> pure $ FreeVar p v
      BoundVar p v -> pure $ BoundVar p v
      App fun args -> App <$> go fun <*> traverse (traverse go) args
      Pi p binder res -> Pi p <$> traverse go binder <*> go res
      Lam p binder body -> Lam p <$> traverse go binder <*> go body
      Let p bound binder body -> Let p <$> go bound <*> traverse go binder <*> go body
      Record p t fs -> Record p <$> go t <*> traverseRecordFields go fs
      RecordProj p t r field -> RecordProj p <$> go t <*> go r <*> pure field

-- | Replaces each meta-variable in the expression with the result of the
-- provided function.
traverseMetas ::
  forall f hole meta1 meta2 builtin.
  (Monad f) =>
  (meta1 -> f meta2) ->
  GenericExpr hole meta1 builtin ->
  f (GenericExpr hole meta2 builtin)
traverseMetas f = go
  where
    go :: GenericExpr hole meta1 builtin -> f (GenericExpr hole meta2 builtin)
    go = \case
      Meta p m -> Meta p <$> f m
      Universe p u -> pure $ Universe p u
      Hole p h -> pure $ Hole p h
      Builtin p b -> pure $ Builtin p b
      FreeVar p v -> pure $ FreeVar p v
      BoundVar p v -> pure $ BoundVar p v
      App fun args -> App <$> go fun <*> traverse (traverse go) args
      Pi p binder res -> Pi p <$> traverse go binder <*> go res
      Lam p binder body -> Lam p <$> traverse go binder <*> go body
      Let p bound binder body -> Let p <$> go bound <*> traverse go binder <*> go body
      Record p t fs -> Record p <$> go t <*> traverseRecordFields go fs
      RecordProj p t r field -> RecordProj p <$> go t <*> go r <*> pure field

--------------------------------------------------------------------------------
-- Instances

-- | Needed so that expressions without holes or meta-variables can be
-- serialised. There are no values of type `Void`, so no value is ever written
-- and reading one always fails.
instance Serialize Void where
  put = absurd
  get = fail "Cannot deserialise a value of type Void"

instance HasProvenance (GenericExpr hole meta builtin) where
  provenanceOf = \case
    Universe p _ -> p
    Hole p _ -> p
    Meta p _ -> p
    App e xs -> fillInProvenance [provenanceOf e, provenanceOf xs]
    Pi p _ _ -> p
    Builtin p _ -> p
    BoundVar p _ -> p
    FreeVar p _ -> p
    Let p _ _ _ -> p
    Lam p _ _ -> p
    Record p _ _ -> p
    RecordProj p _ _ _ -> p

--------------------------------------------------------------------------------
-- Utilities

mkHole :: Provenance -> Name -> GenericExpr Name meta builtin
mkHole p name = Hole p ("_" <> name)

-- | Tests if a definition's type indicates that the definition is a type
-- synonym.
isTypeSynonym :: GenericExpr hole meta builtin -> Bool
isTypeSynonym = \case
  Universe {} -> True
  Pi _ _ res -> isTypeSynonym res
  _ -> False

pattern TypeUniverse :: Provenance -> Int -> GenericExpr hole meta builtin
pattern TypeUniverse p l = Universe p (UniverseLevel l)

getBuiltinApp :: GenericExpr hole meta builtin -> Maybe (builtin, [GenericArg (GenericExpr hole meta builtin)])
getBuiltinApp = \case
  Builtin _ b -> Just (b, [])
  App (Builtin _ b) args -> Just (b, NonEmpty.toList args)
  _ -> Nothing

-----------------------------------------------------------------------------
-- Traversing builtins

-- | Function for updating a builtin application
type BuiltinUpdate m hole meta builtin1 builtin2 =
  Provenance -> builtin1 -> [GenericArg (GenericExpr hole meta builtin2)] -> m (GenericExpr hole meta builtin2)

-- | Traverses all the auxiliary type arguments in the provided element,
-- applying the provided update function when it finds them (or a space
-- where they should be).
traverseBuiltinsM ::
  (Monad m) =>
  BuiltinUpdate m hole meta builtin1 builtin2 ->
  GenericExpr hole meta builtin1 ->
  m (GenericExpr hole meta builtin2)
traverseBuiltinsM = traverseBuiltinsUnderBindersM (const id)

-- | As `traverseBuiltinsM`, but the traversal of the scope of each binder
-- (which is given after it has been traversed) is wrapped in the provided
-- function, e.g. so that the update function can be run in the context of
-- the bound variables.
traverseBuiltinsUnderBindersM ::
  forall m hole meta builtin1 builtin2.
  (Monad m) =>
  (forall a. GenericBinder (GenericExpr hole meta builtin2) -> m a -> m a) ->
  BuiltinUpdate m hole meta builtin1 builtin2 ->
  GenericExpr hole meta builtin1 ->
  m (GenericExpr hole meta builtin2)
traverseBuiltinsUnderBindersM underBinder f = go
  where
    go :: GenericExpr hole meta builtin1 -> m (GenericExpr hole meta builtin2)
    go expr = case expr of
      Builtin p b -> f p b []
      App (Builtin p b) args -> do
        args' <- traverse (traverse go) args
        f p b (NonEmpty.toList args')
      App fun args -> App <$> go fun <*> traverse (traverse go) args
      Pi p binder res -> do
        binder' <- traverse go binder
        Pi p binder' <$> underBinder binder' (go res)
      Let p bound binder body -> do
        bound' <- go bound
        binder' <- traverse go binder
        Let p bound' binder' <$> underBinder binder' (go body)
      Lam p binder body -> do
        binder' <- traverse go binder
        Lam p binder' <$> underBinder binder' (go body)
      Record p t fs -> Record p <$> go t <*> traverseRecordFields go fs
      RecordProj p t r field -> RecordProj p <$> go t <*> go r <*> pure field
      Universe p u -> return $ Universe p u
      FreeVar p v -> return $ FreeVar p v
      BoundVar p v -> return $ BoundVar p v
      Hole p n -> return $ Hole p n
      Meta p m -> return $ Meta p m

mapBuiltins ::
  (Provenance -> builtin1 -> [GenericArg (GenericExpr hole meta builtin2)] -> GenericExpr hole meta builtin2) ->
  GenericExpr hole meta builtin1 ->
  GenericExpr hole meta builtin2
mapBuiltins f e = runIdentity (traverseBuiltinsM (\p b args -> return $ f p b args) e)

-----------------------------------------------------------------------------
-- Traversing free variables

-- | Function for updating a free variable application
type FreeVarUpdate m hole meta builtin =
  (GenericExpr hole meta builtin -> m (GenericExpr hole meta builtin)) ->
  Provenance ->
  Identifier ->
  [GenericArg (GenericExpr hole meta builtin)] ->
  m (GenericExpr hole meta builtin)

-- | Traverses all the free variables in the provided element,
-- applying the provided update function when it finds them (or a space
-- where they should be).
traverseFreeVarsM ::
  forall m hole meta builtin.
  (Monad m) =>
  (GenericBinder (GenericExpr hole meta builtin) -> m (GenericExpr hole meta builtin) -> m (GenericExpr hole meta builtin)) ->
  FreeVarUpdate m hole meta builtin ->
  GenericExpr hole meta builtin ->
  m (GenericExpr hole meta builtin)
traverseFreeVarsM underBinder processFreeVar = go
  where
    go :: GenericExpr hole meta builtin -> m (GenericExpr hole meta builtin)
    go expr = case expr of
      FreeVar p ident -> do
        processFreeVar go p ident mempty
      App (FreeVar p ident) args -> do
        processFreeVar go p ident (NonEmpty.toList args)
      App fun args -> do
        fun' <- go fun
        args' <- traverse (traverse go) args
        return $ App fun' args'
      BoundVar {} -> return expr
      Universe {} -> return expr
      Meta {} -> return expr
      Hole {} -> return expr
      Builtin {} -> return expr
      Pi p binder res -> do
        binder' <- traverse go binder
        res' <- underBinder binder' (go res)
        return $ Pi p binder' res'
      Lam p binder body -> do
        binder' <- traverse go binder
        body' <- underBinder binder' (go body)
        return $ Lam p binder' body'
      Let p bound binder body -> do
        bound' <- go bound
        binder' <- traverse go binder
        body' <- underBinder binder' (go body)
        return $ Let p bound' binder' body'
      Record p t fs -> Record p <$> go t <*> traverseRecordFields go fs
      RecordProj p t r field -> RecordProj p <$> go t <*> go r <*> pure field

freeVarsIn :: GenericExpr hole meta builtin -> Set Identifier
freeVarsIn =
  execWriter
    . traverseFreeVarsM
      (const id)
      ( \recGo p i args -> do
          args' <- traverse (traverse recGo) args
          tell $ Set.singleton i
          return $ normAppList (FreeVar p i) args'
      )

boundVariablesIn :: Lv -> GenericExpr hole meta builtin -> Set Lv
boundVariablesIn ctxSize value = do
  let noteVar depth ix = tell $ Set.singleton (dbIndexToLevel depth ix)
  execWriter (traverseBoundVariables_ noteVar ctxSize value)

traverseBoundVariables_ :: forall hole meta builtin m. (Monad m) => (Lv -> Ix -> m ()) -> Lv -> GenericExpr hole meta builtin -> m ()
traverseBoundVariables_ f ctxSize = go ctxSize
  where
    go :: Lv -> GenericExpr hole meta builtin -> m ()
    go depth = \case
      FreeVar {} -> return ()
      Meta {} -> return ()
      Hole {} -> return ()
      Builtin {} -> return ()
      Universe {} -> return ()
      App fun args -> do go depth fun; traverse_ (traverse (go depth)) args
      BoundVar _ ix -> do
        -- `ix` is relative to the local `depth`, but `f` operates on the
        -- outer `ctxSize` frame, so re-express it as a level and back.
        let lvl = dbIndexToLevel depth ix
        when (lvl < ctxSize) $
          f ctxSize (dbLevelToIndex ctxSize lvl)
      Pi _ binder body -> do
        traverse_ (go depth) binder
        go (depth + 1) body
      Lam _ binder body -> do
        traverse_ (go depth) binder
        go (depth + 1) body
      Let _ bound binder body -> do
        go depth bound
        traverse_ (go depth) binder
        go (depth + 1) body
      Record _ i fs -> do go depth i; traverseRecordFields_ (go depth) fs
      RecordProj _ t r _field -> do go depth t; go depth r

replaceProvenance :: Provenance -> GenericExpr hole meta builtin -> GenericExpr hole meta builtin
replaceProvenance p = go
  where
    go :: GenericExpr hole meta builtin -> GenericExpr hole meta builtin
    go = \case
      Meta _p m -> Meta p m
      App fun args -> App (go fun) (fmap (fmap go) args)
      Universe _ u -> Universe p u
      Hole _ h -> Hole p h
      Builtin _ b -> Builtin p b
      FreeVar _ v -> FreeVar p v
      BoundVar _ v -> BoundVar p v
      Pi _ binder res -> Pi p (fmap go binder) (go res)
      Let _ e1 binder e2 -> Let p (go e1) (fmap go binder) (go e2)
      Lam _ binder e -> Lam p (fmap go binder) (go e)
      Record _ ident fields -> Record p ident (mapRecordFields go fields)
      RecordProj _ recordType record field -> RecordProj p (go recordType) (go record) field

-----------------------------------------------------------------------------
-- Instances

instance HasBasicBinders (GenericExpr hole meta builtin) where
  getPiBinder = \case
    Pi _ binder body -> Just (binder, body)
    _ -> Nothing

  getLamBinder = \case
    Lam _ binder body -> Just (binder, body)
    _ -> Nothing

  getLetBinder = \case
    Let _ value binder body -> Just (value, binder, body)
    _ -> Nothing

instance (BuiltinHasBoolLiterals builtin, BuiltinHasForeach builtin) => HasBuiltinBinders (GenericExpr hole meta builtin) where
  getQuantifierBinder q expr =
    case getLastArgLambda expr of
      Just (b, binder, body) ->
        case getExpr accessQuantifyRatTensorBuiltin b of
          (Just (q', _)) | q == q' -> Just (binder, body)
          _ -> Nothing
      _ -> Nothing

  getForeachBinder expr = case getLastArgLambda expr of
    Just (b, binder, body) ->
      case getExpr accessForeachTensorBuiltin b of
        Just () -> Just (binder, body)
        _ -> case getExpr accessForeachVectorBuiltin b of
          Just () -> Just (binder, body)
          _ -> Nothing
    _ -> Nothing

getLastArgLambda :: GenericExpr hole meta builtin -> Maybe (builtin, GenericBinder (GenericExpr hole meta builtin), GenericExpr hole meta builtin)
getLastArgLambda = \case
  (getBuiltinApp -> Just (builtin, a : as)) ->
    case argExpr $ NonEmpty.last (a :| as) of
      Lam _ binder body -> Just (builtin, binder, body)
      _ -> Nothing
  _ -> Nothing

instance HasBuiltinConstructor (GenericExpr hole meta) (GenericExpr hole meta) where
  accessBuiltinC =
    Access
      { getExpr = getBuiltinApp,
        mkExpr = \(b, args) -> normAppList (Builtin mempty b) args
      }
  exprToThunk = id

instance HasLambdaConstructor (GenericExpr hole meta) (GenericExpr hole meta) (GenericExpr hole meta) where
  accessForcedLamC =
    Access
      { getExpr = \case
          Lam _ binder body -> Just (binder, body)
          _ -> Nothing,
        mkExpr = uncurry (Lam mempty)
      }

--------------------------------------------------------------------------------
-- DeBruijin substitution

type Substitution value = Ix -> Either Ix value

class Substitutable value target | target -> value where
  subst :: (MonadReader (Lv, Substitution value) m) => target -> m target

instance (Substitutable expr expr) => Substitutable expr (GenericArg expr) where
  subst = traverse subst

instance (Substitutable expr expr) => Substitutable expr (GenericBinder expr) where
  subst = traverse subst

instance Substitutable (GenericExpr hole meta builtin) (GenericExpr hole meta builtin) where
  subst expr = case expr of
    BoundVar p i -> do
      (d, s) <- ask
      return $
        if unIx i < unLv d
          then BoundVar p i
          else case s (shiftDBIndex i (-d)) of
            Left i' -> BoundVar p (shiftDBIndex i' d)
            Right v -> if d > 0 then liftDBIndices d v else v
    Universe {} -> return expr
    Meta {} -> return expr
    Hole {} -> return expr
    Builtin {} -> return expr
    FreeVar {} -> return expr
    App fun args -> App <$> subst fun <*> traverse subst args
    Pi p binder res -> Pi p <$> traverse subst binder <*> underDBBinder (subst res)
    Let p e1 binder e2 -> Let p <$> subst e1 <*> traverse subst binder <*> underDBBinder (subst e2)
    Lam p binder e -> Lam p <$> traverse subst binder <*> underDBBinder (subst e)
    Record p t fs -> Record p <$> subst t <*> traverseRecordFields subst fs
    RecordProj p t r field -> RecordProj p <$> subst t <*> subst r <*> pure field

shiftDBIndex :: Ix -> Lv -> Ix
shiftDBIndex i l = Ix (unIx i + unLv l)

-- Temporarily go under a binder, increasing the binding depth by one
-- and shifting the current state.
underDBBinder :: (MonadReader (Lv, c) m) => m a -> m a
underDBBinder = local (first (+ 1))

substituteDB :: Lv -> Substitution (GenericExpr hole meta builtin) -> GenericExpr hole meta builtin -> GenericExpr hole meta builtin
substituteDB depth sub e = runReader (subst e) (depth, sub)

-- | Lift all DeBruijn indices that refer to environment variables by the
-- provided depth.
liftDBIndices ::
  -- | number of levels to lift by
  Lv ->
  -- | target term to lift
  GenericExpr hole meta builtin ->
  -- | lifted term
  GenericExpr hole meta builtin
liftDBIndices l = substituteDB 0 (\i -> Left (shiftDBIndex i l))

-- | De Bruijn aware substitution of one expression into another
substDBIntoAtLevel ::
  forall hole meta builtin.
  -- | The index of the variable of which to substitute
  Ix ->
  -- | expression to substitute
  GenericExpr hole meta builtin ->
  -- | term to substitute into
  GenericExpr hole meta builtin ->
  -- | the result of the substitution
  GenericExpr hole meta builtin
substDBIntoAtLevel level value = substituteDB 0 substVar
  where
    substVar :: Ix -> Either Ix (GenericExpr hole meta builtin)
    substVar v
      | v == level = Right value
      | v > level = Left (v - 1)
      | otherwise = Left v

-- | De Bruijn aware substitution of one expression into another
substDBInto ::
  -- | expression to substitute
  GenericExpr hole meta builtin ->
  -- | term to substitute into
  GenericExpr hole meta builtin ->
  -- | the result of the substitution
  GenericExpr hole meta builtin
substDBInto = substDBIntoAtLevel 0

substDBAll ::
  Lv ->
  (Ix -> Maybe Ix) ->
  GenericExpr hole meta builtin ->
  GenericExpr hole meta builtin
substDBAll depth sub = substituteDB depth (\v -> maybe (Left v) Left (sub v))

substArgs :: GenericExpr hole meta builtin -> [GenericArg (GenericExpr hole meta builtin)] -> GenericExpr hole meta builtin
substArgs (Lam _ _ body) (arg : args) = do
  substArgs (argExpr arg `substDBInto` body) args
substArgs e args = normAppList e args

-- | The type of a network as a function from its inputs to its output.
networkFunctionType :: DefNetworkInfo (GenericExpr hole meta builtin) -> GenericExpr hole meta builtin
networkFunctionType = buildNetworkType Pi (liftDBIndices . Lv)

-- | Substitutes the value for the binder that a telescope lies directly beneath.
-- Also returns the function that does so for an expression beneath the
-- telescope.
substTelescope ::
  GenericExpr hole meta builtin ->
  GenericTelescope (GenericExpr hole meta builtin) ->
  (GenericTelescope (GenericExpr hole meta builtin), GenericExpr hole meta builtin -> GenericExpr hole meta builtin)
substTelescope value telescope =
  (zipWith (\depth -> fmap (substAt depth)) [0 ..] telescope, substAt (length telescope))
  where
    substAt depth = substDBIntoAtLevel (Ix depth) (liftDBIndices (Lv depth) value)

calculateRarameterisedRecordFieldType :: GenericTelescope (GenericExpr hole meta builtin) -> [GenericArg (GenericExpr hole meta builtin)] -> GenericExpr hole meta builtin -> GenericExpr hole meta builtin
calculateRarameterisedRecordFieldType telescope args fieldType = substArgs (foldr (Lam mempty) fieldType telescope) args
