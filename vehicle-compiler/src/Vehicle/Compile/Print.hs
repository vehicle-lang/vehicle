{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Compile.Print
  ( PrettyUsing (..),
    PrettyWith,
    PrettyFriendly,
    PrettyVerbose,
    PrettyExternal,
    Tags (..),
    In,
    prettyVerbose,
    prettyFriendly,
    prettyExternal,
    prettyFriendlyEmptyCtx,
    prettyExternalEmptyCtx,
  )
where

import Data.Bifunctor (Bifunctor (..))
import Data.Foldable qualified as NonEmpty
import Data.IntMap (IntMap)
import Data.IntMap qualified as IntMap (assocs)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.TypeLits
import Prettyprinter (fill)
import Vehicle.Compile.Constants.Rational
import Vehicle.Compile.Constants.TensorValue.Core
import Vehicle.Compile.Descope
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (TensorSlicePath (..))
import Vehicle.Compile.Simplify
import Vehicle.Compile.Sugar.Resugar.External as External (delab)
import Vehicle.Compile.Sugar.Resugar.Internal as Internal (delab)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta (MetaInfo (..), SolvedMetaInfo (..))
import Vehicle.Compile.Type.Meta.Map (MetaMap (..))
import Vehicle.Data.AST.Expr.Desugared qualified as D
import Vehicle.Data.Assertion (NormalisedRelation (..), prettyFlip)
import Vehicle.Data.Bound
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Code.BooleanExpr
import Vehicle.Data.Code.ForcedValue (ForcedValue, ForcedValueWithMetas, GenericBoundEnv (..), GenericForcedValue (..), GenericThunk, GenericUnforcedArg, GenericUnforcedBinder, GluedExprWithMetas, Thunk, ThunkWithMetas, UnevaluatedExpr, unnormalised)
import Vehicle.Data.Code.LinearExpr
import Vehicle.Data.MaybeTrivial
import Vehicle.Data.Real (ExtendedRational (..))
import Vehicle.Data.Tensor (Tensor, prettyTensor, pattern ZeroDimTensor)
import Vehicle.Data.Variable.Bound.Context.Generic.Core
import Vehicle.Data.Variable.Bound.Context.Name.Core
import Vehicle.Data.Variable.Bound.Level
import Vehicle.Syntax.External.Abs qualified as BNFC
import Vehicle.Syntax.External.Print as External (Print, printTree)
import Vehicle.Syntax.Internal.Print as Internal (Print, printTree)
import Vehicle.Verify.Query (QueryAssertion (..))
import Vehicle.Verify.Specification (CompilationStep (..), QuerySet (..))

--------------------------------------------------------------------------------
-- Public methods
--------------------------------------------------------------------------------

-- | Prints to the internal language in all it's gory detail. Useful for debugging.
prettyVerbose :: (PrettyVerbose a) => a -> Doc b
prettyVerbose x = prettyWith @VerboseTags (x, ())

-- | Prints to the internal language in all it's gory detail. Useful for debugging.
prettyExternal :: (PrettyExternal a) => a -> Doc b
prettyExternal = prettyWith @ExternalTags

-- | Prints to the external language for things that need to be displayed to
-- the user. Must provide the context of the thing being printed.
prettyFriendly :: (PrettyFriendly a) => a -> Doc b
prettyFriendly = prettyWith @FriendlyTags

-- | Prints to the external language for things that need to be displayed to
--  the user. Should only be used when the bound context is guaranteed to
-- be empty.
prettyFriendlyEmptyCtx ::
  forall f builtin b.
  (PrettyFriendly (f builtin `In` NamedBoundCtx)) =>
  f builtin ->
  Doc b
prettyFriendlyEmptyCtx x = prettyFriendly (x, emptyNamedCtx)

-- | Prints to the external language for things that need to be displayed to
--  the user. Should only be used when the bound context is guaranteed to
-- be empty.
prettyExternalEmptyCtx ::
  forall f builtin b.
  (PrettyExternal (f builtin `In` NamedBoundCtx)) =>
  f builtin ->
  Doc b
prettyExternalEmptyCtx x = prettyExternal (x, emptyNamedCtx)

--------------------------------------------------------------------------------
-- Printing strategies
--------------------------------------------------------------------------------
-- Utilities

type In a b = (a, b)

type NoCtx = ()

--------------------------------------------------------------------------------
-- Tags

-- Tags denote at a high-level how you want the term to be printed.
data Tags
  = -- | The final tag denotes which output grammar should be used
    As VehicleLang
  | -- | The `Named` tag ensures that the term is converted back to using named binders
    Named Tags
  | -- | The `Unnamed` tag denotes that the term should not be converted back to using named binders
    Unnamed Tags
  | -- | The `Cleaned` tag ensures that automatically inserted annotations, binders and modalities are removed.
    Cleaned Tags
  | -- | The `ShortVectors` tag ensures that long vectors are printed out concisely.
    ShortVectors Tags

--------------------------------------------------------------------------------
-- Strategies

-- | A strategy is an abstract representation of the sequence of operations that
-- are needed in order to convert something into a printable form. It should not
-- be confused with the actual operations needed to do so.
data Strategy
  = SetupContext Strategy
  | AlterContext Strategy
  | DescopeNaively Strategy
  | DescopeWithNames Strategy
  | Functor Strategy
  | PrintAs VehicleLang
  | UnnormaliseValue Strategy
  | Clean Strategy
  | ShortenVectors Strategy
  | Branch Strategy Strategy
  | Branch3 Strategy Strategy Strategy
  | Pretty

{-
-- Testing code, do not delete!
-- Fill in `TestType` and inspect the hole to see what it reduces to.
--  e.g. type TestType = LinearExpression `In` NamedBoundCtx

type TestType = Prog Builtin `In` NamedBoundCtx

data MyProxy (a :: Strategy) = MyProxy

test :: MyProxy (StrategyFor FriendlyTags TestType)
test = _
-}

-- A type-class for printing out strategies to type-level strings
type family ShowStrategy (s :: Strategy) :: Symbol where
  ShowStrategy ('SetupContext s) = AppendSymbol "SetupContext → " (ShowStrategy s)
  ShowStrategy ('AlterContext s) = AppendSymbol "AlterContext → " (ShowStrategy s)
  ShowStrategy ('DescopeNaively s) = AppendSymbol "DescopeNaively → " (ShowStrategy s)
  ShowStrategy ('DescopeWithNames s) = AppendSymbol "DescopeWithNames → " (ShowStrategy s)
  ShowStrategy ('Functor s) = AppendSymbol "Functor → " (ShowStrategy s)
  ShowStrategy ('PrintAs lang) = "PrintAs"
  ShowStrategy ('UnnormaliseValue s) = AppendSymbol "UnnormaliseValue → " (ShowStrategy s)
  ShowStrategy ('Clean s) = AppendSymbol "Clean → " (ShowStrategy s)
  ShowStrategy ('ShortenVectors s) = AppendSymbol "ShortenVectors → " (ShowStrategy s)
  ShowStrategy ('Branch s1 s2) =
    AppendSymbol
      "Branch("
      ( AppendSymbol
          (ShowStrategy s1)
          (AppendSymbol ") (" (AppendSymbol (ShowStrategy s2) ")"))
      )
  ShowStrategy 'Pretty = "Pretty"

-- | A type family you can attach to the instances below to get
-- a trace of instance resolution printed out.

{-
type family Debug (strat :: Strategy) (msg :: Symbol) where
  Debug strat msg = TypeError ('Text "Debug: " ':<>: 'Text (ShowStrategy strat) ':<>: 'Text msg)
-}

-- | This type family computes the correct printing strategy given the tags
-- and the type of the expression.
type family StrategyFor (tags :: Tags) a :: Strategy where
  ------------
  -- Pretty --
  ------------
  -- Things that we just pretty print.
  StrategyFor tags (() `In` ctx) = 'Pretty
  StrategyFor tags (Int `In` ctx) = 'Pretty
  StrategyFor tags (Text `In` ctx) = 'Pretty
  StrategyFor tags (Bool `In` ctx) = 'Pretty
  StrategyFor tags (Rational `In` ctx) = 'Pretty
  StrategyFor tags (ExtendedRational `In` ctx) = 'Pretty
  StrategyFor tags (String `In` ctx) = 'Pretty
  StrategyFor tags (Identifier `In` ctx) = 'Pretty
  StrategyFor tags (ModulePath `In` ctx) = 'Pretty
  StrategyFor tags (FieldName `In` ctx) = 'Pretty
  -------------------
  -- Unscoped expr --
  -------------------
  -- To convert any named representation to the target language, simply convert it.
  StrategyFor ('As lang) (D.Expr Builtin) = 'PrintAs lang
  StrategyFor ('As lang) (D.Decl Builtin) = 'PrintAs lang
  StrategyFor ('Named tags) (D.Expr Builtin) = StrategyFor tags (D.Expr Builtin)
  StrategyFor ('Unnamed tags) (D.Expr Builtin) = StrategyFor tags (D.Expr Builtin)
  -----------------
  -- Scoped expr --
  -----------------
  -- Converting an `Expr` with DeBruijn indices to a named representation requires a named bound context to descope.
  -- Otherwise converting it to an unnamed representation we descope naively by just converting the variables directly
  StrategyFor ('Named tags) (GenericExpr hole meta builtin `In` NamedBoundCtx) = 'DescopeWithNames (StrategyFor tags (D.Expr Builtin))
  StrategyFor ('Unnamed tags) (GenericExpr hole meta builtin `In` ctx) = 'DescopeNaively (StrategyFor tags (D.Expr Builtin))
  StrategyFor ('Named tags) (GenericDecl (GenericExpr hole meta builtin) `In` NoCtx) = 'DescopeWithNames (StrategyFor tags (D.Decl Builtin))
  StrategyFor ('Unnamed tags) (GenericDecl (GenericExpr hole meta builtin) `In` ctx) = 'DescopeNaively (StrategyFor tags (D.Decl Builtin))
  ------------
  -- Values --
  ------------
  -- To print a `Value` we need to unnormalise it first. Note that we convert it to a `Builtin` representation immediately
  StrategyFor ('Named tags) (GenericForcedValue meta builtin `In` NamedBoundCtx) = 'UnnormaliseValue (StrategyFor ('Named tags) (UnevaluatedExpr meta Builtin `In` NamedBoundCtx))
  StrategyFor ('Unnamed tags) (GenericForcedValue meta builtin `In` ctx) = 'DescopeNaively (StrategyFor tags (D.Expr Builtin))
  StrategyFor ('Named tags) (GenericThunk meta builtin `In` NamedBoundCtx) = 'UnnormaliseValue (StrategyFor ('Named tags) (UnevaluatedExpr meta Builtin `In` NamedBoundCtx))
  StrategyFor ('Unnamed tags) (GenericThunk meta builtin `In` ctx) = 'DescopeNaively (StrategyFor tags (D.Expr Builtin))
  StrategyFor tags (GenericBoundEnv meta builtin `In` ctx) = StrategyFor tags (ForcedValue builtin `In` ctx)
  StrategyFor tags (TensorConstantValue `In` ctx) = StrategyFor tags (Thunk Builtin `In` ctx)
  -------------------
  -- Context setup --
  -------------------
  StrategyFor tags (GenericProg expr) = 'SetupContext (StrategyFor tags (GenericModule expr))
  StrategyFor tags (GenericModule (GenericExpr hole meta builtin)) = StrategyFor tags (GenericDecl (GenericExpr hole meta builtin))
  StrategyFor tags (GenericDecl (GenericExpr hole meta builtin)) = 'SetupContext (StrategyFor tags (GenericDecl (GenericExpr hole meta builtin) `In` NoCtx))
  StrategyFor tags (Contextualised object CompleteNamedBoundCtx) = 'AlterContext (StrategyFor tags (Contextualised object NamedBoundCtx))
  StrategyFor tags (Contextualised object ctx) = 'SetupContext (StrategyFor tags (object `In` ctx))
  StrategyFor tags (Contextualised object ctx `In` NoCtx) = 'SetupContext (StrategyFor tags (object `In` ctx))
  StrategyFor tags (D.Expr Builtin `In` NoCtx) = 'SetupContext (StrategyFor tags (D.Expr Builtin))
  StrategyFor tags (D.Arg Builtin `In` NoCtx) = 'SetupContext (StrategyFor tags (D.Expr Builtin))
  StrategyFor tags (D.Binder Builtin `In` NoCtx) = 'SetupContext (StrategyFor tags (D.Expr Builtin))
  --------------------------------
  -- Distributing over functors --
  --------------------------------
  StrategyFor tags ([a] `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (NonEmpty a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (Maybe a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (ConjunctAll a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (DisjunctAll a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (BooleanExpr a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (MaybeTrivial a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (IntMap a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (MetaMap a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (GenericArg expr `In` ctx) = (StrategyFor tags (expr `In` ctx))
  StrategyFor tags (GenericBinder expr `In` ctx) = (StrategyFor tags (expr `In` ctx))
  StrategyFor tags (Tensor a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  StrategyFor tags (IfTree a b `In` ctx) = 'Branch (StrategyFor tags (a `In` ctx)) (StrategyFor tags (b `In` ctx))
  StrategyFor tags ((a, b) `In` ctx) = 'Branch (StrategyFor tags (a `In` ctx)) (StrategyFor tags (b `In` ctx))
  StrategyFor tags (Either a b `In` ctx) = 'Branch (StrategyFor tags (a `In` ctx)) (StrategyFor tags (b `In` ctx))
  StrategyFor tags (Map a b `In` ctx) = 'Branch (StrategyFor tags (a `In` ctx)) (StrategyFor tags (b `In` ctx))
  StrategyFor tags (QuerySet a `In` ctx) = 'Functor (StrategyFor tags (a `In` ctx))
  -------------------------------
  -- Type-checking constraints --
  -------------------------------
  StrategyFor tags (ArgInsertionProblem builtin `In` NamedBoundCtx) = StrategyFor tags (CheckingExpr builtin `In` NamedBoundCtx)
  StrategyFor tags (InstanceConstraint builtin `In` ConstraintContext builtin) = StrategyFor tags (ThunkWithMetas builtin `In` NamedBoundCtx)
  StrategyFor tags (UnificationConstraint builtin `In` ConstraintContext builtin) = StrategyFor tags (ThunkWithMetas builtin `In` NamedBoundCtx)
  StrategyFor tags (ApplicationConstraint builtin `In` ConstraintContext builtin) = StrategyFor tags (ThunkWithMetas builtin `In` NamedBoundCtx)
  StrategyFor tags (CoercionConstraint builtin `In` ConstraintContext builtin) = StrategyFor tags (ThunkWithMetas builtin `In` NamedBoundCtx)
  StrategyFor tags (Constraint builtin `In` ConstraintContext builtin) = StrategyFor tags (ThunkWithMetas builtin `In` NamedBoundCtx)
  StrategyFor tags (InstanceCandidate MetaID builtin `In` BoundCtx (CheckingType builtin)) = StrategyFor tags (CheckingExpr builtin `In` NamedBoundCtx)
  StrategyFor tags (MetaInfo builtin `In` NoCtx) = StrategyFor tags (ThunkWithMetas builtin `In` NamedBoundCtx)
  StrategyFor tags (SolvedMetaInfo builtin `In` NoCtx) = StrategyFor tags (ThunkWithMetas builtin `In` NamedBoundCtx)
  --------------------------
  -- Variable constraints --
  --------------------------
  StrategyFor tags (QueryAssertion variable `In` ctx) = StrategyFor tags (variable `In` ctx)
  StrategyFor tags (NormalisedRelation rel expr `In` ctx) = StrategyFor tags (expr `In` ctx)
  StrategyFor tags (BoundedValue value (LowerBound expr) `In` ctx) =
    'Branch
      (StrategyFor tags (value `In` ctx))
      (StrategyFor tags (expr `In` ctx))
  StrategyFor tags (BoundedValue value (UpperBound expr) `In` ctx) =
    'Branch
      (StrategyFor tags (value `In` ctx))
      (StrategyFor tags (expr `In` ctx))
  StrategyFor tags (BoundedValue value (SliceBounds expr) `In` ctx) =
    'Branch
      (StrategyFor tags (BoundedValue value (LowerBound expr) `In` ctx))
      (StrategyFor tags (BoundedValue value (UpperBound expr) `In` ctx))
  StrategyFor tags (BoundedValue value (TensorBounds expr) `In` ctx) =
    'Branch
      (StrategyFor tags (BoundedValue value (LowerBound expr) `In` ctx))
      (StrategyFor tags (BoundedValue value (UpperBound expr) `In` ctx))
  StrategyFor tags (BoundedValue value (Domain expr) `In` ctx) =
    'Branch
      (StrategyFor tags (value `In` ctx))
      (StrategyFor tags (expr `In` ctx))
  StrategyFor tags (LinearExpr variable constant `In` ctx) =
    'Branch
      (StrategyFor tags (variable `In` NamedBoundCtx))
      (StrategyFor tags (constant `In` NamedBoundCtx))
  StrategyFor tags (CompilationStep `In` ctx) =
    'Branch3
      (StrategyFor tags (SliceVariable `In` ctx))
      (StrategyFor tags (LinearExpression `In` ctx))
      (StrategyFor tags (BoundedValue SliceVariable LinearBounds `In` ctx))
  ---------------------
  -- Query variables --
  ---------------------
  StrategyFor tags (SliceVariable `In` ctx) =
    StrategyFor tags (ForcedValue Builtin `In` ctx)
  StrategyFor tags (NestedSliceVariable `In` ctx) =
    StrategyFor tags (SliceVariable `In` ctx)
  StrategyFor tags (UserSliceVariable `In` ctx) =
    StrategyFor tags (SliceVariable `In` ctx)
  StrategyFor tags (NetworkIOElementVariable `In` ctx) =
    StrategyFor tags (SliceVariable `In` ctx)
  StrategyFor tags (TensorVariable `In` ctx) =
    StrategyFor tags (SliceVariable `In` ctx)
  StrategyFor tags (UserTensorVariable `In` ctx) =
    StrategyFor tags (SliceVariable `In` ctx)
  StrategyFor tags (NetworkInputTensorVariable `In` ctx) =
    StrategyFor tags (SliceVariable `In` ctx)
  StrategyFor tags (NetworkOutputTensorVariable `In` ctx) =
    StrategyFor tags (SliceVariable `In` ctx)
  --------------------
  -- Simplification --
  --------------------
  StrategyFor ('Cleaned tags) a = 'Clean (StrategyFor tags a)
  StrategyFor ('ShortVectors tags) a = 'ShortenVectors (StrategyFor tags a)
  ----------------
  -- Error case --
  ----------------
  -- Otherwise if we cannot compute an error then throw an informative error
  -- at type-checking time.

  StrategyFor tags (LowerBound expr `In` ctx) =
    TypeError (BoundsErrorFunction tags (LowerBound expr))
  StrategyFor tags (UpperBound expr `In` ctx) =
    TypeError (BoundsErrorFunction tags (UpperBound expr))
  StrategyFor tags (SliceBounds expr `In` ctx) =
    TypeError (BoundsErrorFunction tags (SliceBounds expr))
  StrategyFor tags (Domain expr `In` ctx) =
    TypeError (BoundsErrorFunction tags (SliceBounds expr))
  StrategyFor tags (TensorBounds expr `In` ctx) =
    TypeError (BoundsErrorFunction tags (SliceBounds expr))
  StrategyFor tags a =
    TypeError
      ( 'Text "Cannot print value of type \""
          ':<>: 'ShowType a
          ':<>: 'Text "\" with tags \""
          ':<>: 'ShowType tags
          ':<>: 'Text "\"."
          ':$$: 'Text "Perhaps you could add support to Vehicle.Compile.Print.StrategyFor?"
      )

type family BoundsErrorFunction tags (a :: k) :: ErrorMessage where
  BoundsErrorFunction tags a =
    ( 'Text "Deliberately cannot print value of type \""
        ':<>: 'ShowType a
        ':<>: 'Text "\" with tags \""
        ':<>: 'ShowType tags
        ':<>: 'Text "\"."
    )
      ':$$: 'Text "Use the `BoundedValue` type to wrap the bounds objects."

--------------------------------------------------------------------------------
-- Executing printing strategies
--------------------------------------------------------------------------------

-- | A type synonym that takes the tags and the type and computes the strategy
-- for the combination to guide type-class resolution.
type PrettyWith tags a = PrettyUsing (StrategyFor tags a) a

type VerboseTags = 'Unnamed ('ShortVectors ('As 'Internal))

type ExternalTags = 'Named ('ShortVectors ('As 'External))

type FriendlyTags = 'Named ('Cleaned ('As 'External))

type PrettyVerbose a = PrettyWith VerboseTags (a `In` NoCtx)

type PrettyExternal a = PrettyWith ExternalTags a

type PrettyFriendly a = PrettyWith FriendlyTags a

class PrettyUsing (strategy :: Strategy) a where
  prettyUsing :: a -> Doc b

prettyWith :: forall tags a b. (PrettyWith tags a) => a -> Doc b
prettyWith = prettyUsing @(StrategyFor tags a) @a @b

--------------------------------------------------------------------------------
-- SetupContext

instance
  (PrettyUsing rest (object `In` ctx)) =>
  PrettyUsing ('SetupContext rest) (Contextualised object ctx)
  where
  prettyUsing (WithContext e ctx) = prettyUsing @rest (e, ctx)

instance
  (PrettyUsing rest (object `In` ctx)) =>
  PrettyUsing ('SetupContext rest) (Contextualised object ctx `In` NoCtx)
  where
  prettyUsing (WithContext e ctx, _) = prettyUsing @rest (e, ctx)

instance
  (PrettyUsing rest (GenericModule expr)) =>
  PrettyUsing ('SetupContext rest) (GenericProg expr)
  where
  prettyUsing (Main decls) = prettyUsing @rest (Module mempty decls)

instance
  (PrettyUsing rest (GenericModule (GenericExpr hole meta builtin) `In` NoCtx)) =>
  PrettyUsing ('SetupContext rest) (GenericModule (GenericExpr hole meta builtin))
  where
  prettyUsing decl = prettyUsing @rest (decl, ())

instance
  (PrettyUsing rest (GenericDecl (GenericExpr hole meta builtin) `In` NoCtx)) =>
  PrettyUsing ('SetupContext rest) (GenericDecl (GenericExpr hole meta builtin))
  where
  prettyUsing decl = prettyUsing @rest (decl, ())

instance
  (PrettyUsing rest (D.Expr Builtin)) =>
  PrettyUsing ('SetupContext rest) (D.Expr Builtin `In` NoCtx)
  where
  prettyUsing (e, ()) = prettyUsing @rest e

instance
  (PrettyUsing rest (D.Arg Builtin)) =>
  PrettyUsing ('SetupContext rest) (D.Arg Builtin `In` NoCtx)
  where
  prettyUsing (e, ()) = prettyUsing @rest e

instance
  (PrettyUsing rest (D.Binder Builtin)) =>
  PrettyUsing ('SetupContext rest) (D.Binder Builtin `In` NoCtx)
  where
  prettyUsing (e, ()) = prettyUsing @rest e

instance
  (PrettyUsing rest (Contextualised object NamedBoundCtx)) =>
  PrettyUsing ('AlterContext rest) (Contextualised object CompleteNamedBoundCtx)
  where
  prettyUsing (WithContext e ctx) = prettyUsing @rest (WithContext e $ fmap Just ctx)

--------------------------------------------------------------------------------
-- DescopeNaively

-- Convert closed terms from DeBruijn representation to named representation naively
-- (It would be nice if we could `Functor` instances going, but I can't get it to work
-- with the type-classes without getting ambiguties)

-- Expr

instance (PrettyUsing rest (D.Expr Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) => PrettyUsing ('DescopeNaively rest) (GenericExpr hole meta builtin `In` ctx) where
  prettyUsing (e, _ctx) = prettyUsing @rest $ descopeExprNaively e

instance
  (PrettyUsing rest (D.Arg Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeNaively rest) (GenericArg (GenericExpr hole meta builtin) `In` ctx)
  where
  prettyUsing (e, _ctx) = prettyUsing @rest $ fmap descopeExprNaively e

instance
  (PrettyUsing rest (D.Binder Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeNaively rest) (GenericBinder (GenericExpr hole meta builtin) `In` ctx)
  where
  prettyUsing (e, _ctx) = prettyUsing @rest $ fmap descopeExprNaively e

instance
  (PrettyUsing rest (D.Decl Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeNaively rest) (GenericDecl (GenericExpr hole meta builtin) `In` ctx)
  where
  prettyUsing (e, _ctx) = prettyUsing @rest $ fmap descopeExprNaively e

instance
  (PrettyUsing rest (D.Module Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeNaively rest) (GenericModule (GenericExpr hole meta builtin) `In` ctx)
  where
  prettyUsing (e, _ctx) = prettyUsing @rest $ fmap descopeExprNaively e

-----------
-- Value --
-----------

instance
  (PrettyUsing rest (D.Expr Builtin), Pretty meta, PrintableBuiltin builtin) =>
  PrettyUsing ('DescopeNaively rest) (GenericThunk meta builtin `In` ctx)
  where
  prettyUsing (e, _ctx) = prettyUsing @rest $ descopeThunkNaively @builtin e

instance
  (PrettyUsing rest (D.Expr Builtin), Pretty meta, PrintableBuiltin builtin) =>
  PrettyUsing ('DescopeNaively rest) (GenericForcedValue meta builtin `In` ctx)
  where
  prettyUsing (e, _ctx) = prettyUsing @rest $ descopeForcedValueNaively @builtin e

instance
  (PrettyUsing rest (D.Arg Builtin), Pretty meta, PrintableBuiltin builtin) =>
  PrettyUsing ('DescopeNaively rest) (GenericUnforcedArg meta builtin `In` ctx)
  where
  prettyUsing (e, _ctx) = prettyUsing @rest $ fmap descopeThunkNaively e

instance
  (PrettyUsing rest (D.Binder Builtin), Pretty meta, PrintableBuiltin builtin) =>
  PrettyUsing ('DescopeNaively rest) (GenericUnforcedBinder meta builtin `In` ctx)
  where
  prettyUsing (e, _ctx) = prettyUsing @rest $ fmap descopeThunkNaively e

instance
  ( PrettyUsing rest (GenericThunk meta builtin `In` ctx),
    PrintableBuiltin builtin
  ) =>
  PrettyUsing rest (GenericBoundEnv meta builtin `In` ctx)
  where
  prettyUsing (BoundEnv env, ctx) = prettyFlatList $ go env
    where
      go :: GenericBoundCtx (GenericBinder (), GenericThunk meta builtin) -> [Doc a]
      go = \case
        [] -> []
        (binder, value) : rs -> do
          let valueDoc = goEntry value
          (pretty (nameOf binder) <+> "=" <+> valueDoc) : go rs

      goEntry :: GenericThunk meta builtin -> Doc a
      goEntry v = prettyUsing @rest (v, ctx)

instance
  ( PrettyUsing rest (Thunk Builtin `In` ctx)
  ) =>
  PrettyUsing rest (TensorConstantValue `In` ctx)
  where
  prettyUsing (TensorConstantValue _dims coefficient maybeValue, ctx) =
    pretty coefficient <> case maybeValue of
      Nothing -> ""
      Just value -> "*" <> prettyUsing @rest (value, ctx)

--------------------------------------------------------------------------------
-- Linear expression

instance
  ( PrettyUsing restVariable (variable `In` ctx),
    PrettyUsing restConstant (constant `In` ctx)
  ) =>
  PrettyUsing ('Branch restVariable restConstant) (LinearExpr variable constant `In` ctx)
  where
  prettyUsing (lexp, ctx) = do
    let prettyVar var = prettyUsing @restVariable (var, ctx)
    let prettyConst constant = prettyUsing @restConstant (constant, ctx)
    prettyLinearExpr prettyVar prettyConst lexp

--------------------------------------------------------------------------------
-- Query variables

variableValue :: (VariableLike variable) => variable -> ForcedValue Builtin
variableValue var = VBoundVar (toLv var) []

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (SliceVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (NestedSliceVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (UserSliceVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (NetworkIOVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (NetworkIOElementVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (TensorVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (UserTensorVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (NetworkInputTensorVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  (PrettyUsing rest (ForcedValue Builtin `In` ctx)) =>
  PrettyUsing rest (NetworkOutputTensorVariable `In` ctx)
  where
  prettyUsing (var, ctx) = prettyUsing @rest (variableValue var, ctx)

instance
  ( PrettyUsing restVar (SliceVariable `In` ctx),
    PrettyUsing restExp (LinearExpression `In` ctx),
    PrettyUsing restBound (BoundedValue SliceVariable LinearBounds `In` ctx)
  ) =>
  PrettyUsing ('Branch3 restVar restExp restBound) (CompilationStep `In` ctx)
  where
  prettyUsing (step, ctx) = case step of
    SolveEquality var expr ->
      prettyUsing @restVar (toSliceVar var, ctx)
        <+> "=="
        <+> prettyUsing @restExp (expr, ctx)
    SolveInequalities var bounds ->
      prettyUsing @restBound (BoundedValue var bounds, ctx)
    ReconstructTensorVariable var d ->
      prettyUsing @restVar (toSliceVar var, ctx)
        <+> "->"
        <+> pretty d

instance
  (PrettyUsing restVar (variable `In` ctx)) =>
  PrettyUsing restVar (QueryAssertion variable `In` ctx)
  where
  prettyUsing (QueryAssertion {..}, ctx) = do
    let prettyVar u = prettyUsing @restVar (u, ctx)
    let varCoeffs = NonEmpty.toList (fmap (\(c, v) -> (v, c)) lhs)
    prettyLinearExprLike prettyVar pretty varCoeffs (ZeroDimTensor rhs) <> pretty rel <+> "0"

--------------------------------------------------------------------------------
-- 'DescopeWithNames

-- Convert open terms from DeBruijn representation to named representation
-- (It would be nice if we could `Functor` instances going, but I can't get it to work
-- with the type-classes without getting ambiguties)

-- Expr

instance
  (PrettyUsing rest (D.Expr Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeWithNames rest) (GenericExpr hole meta builtin `In` NamedBoundCtx)
  where
  prettyUsing (e, ctx) = prettyUsing @rest $ descopeExpr ctx e

instance
  (PrettyUsing rest (D.Arg Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeWithNames rest) (GenericArg (GenericExpr hole meta builtin) `In` NamedBoundCtx)
  where
  prettyUsing (e, ctx) = prettyUsing @rest $ fmap (descopeExpr ctx) e

instance
  (PrettyUsing rest (D.Binder Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeWithNames rest) (GenericBinder (GenericExpr hole meta builtin) `In` NamedBoundCtx)
  where
  prettyUsing (e, ctx) = prettyUsing @rest $ fmap (descopeExpr ctx) e

instance
  (PrettyUsing rest (D.Decl Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeWithNames rest) (GenericDecl (GenericExpr hole meta builtin) `In` NoCtx)
  where
  prettyUsing (e, ()) = prettyUsing @rest $ descopeDecl e

instance
  (PrettyUsing rest (D.Module Builtin), PrintableBuiltin builtin, Pretty hole, Pretty meta) =>
  PrettyUsing ('DescopeWithNames rest) (GenericModule (GenericExpr hole meta builtin) `In` NoCtx)
  where
  prettyUsing (e, ()) = prettyUsing @rest $ mapModuleDecls descopeDecl e

-- LinearExpr

instance
  (VariableLike variable, PrettyUsing rest (constant `In` NamedBoundCtx)) =>
  PrettyUsing ('DescopeWithNames rest) (LinearExpr variable constant `In` NamedBoundCtx)
  where
  prettyUsing (lexp, ctx) = prettyLinearExpr prettyVar prettyConst lexp
    where
      prettyConst c = prettyUsing @rest (c, ctx)
      prettyVar var = do
        let lv = toLv var
        case lookupLvInBoundCtx lv ctx of
          Nothing -> developerError $ "Missing name for variable" <+> pretty lv
          Just n -> pretty n

--------------------------------------------------------------------------------
-- 'PrintAs

-- Internal

instance PrettyUsing ('PrintAs 'Internal) (D.Module Builtin) where
  prettyUsing (Module _ decls) =
    -- BNFC doesn't add empty lines so add them manually here.
    vsep2 $ fmap (prettyUsing @('PrintAs 'Internal)) decls

instance PrettyUsing ('PrintAs 'Internal) (D.Decl Builtin) where
  prettyUsing = printInternal

instance PrettyUsing ('PrintAs 'Internal) (D.Expr Builtin) where
  prettyUsing = printInternal

instance PrettyUsing ('PrintAs 'Internal) (D.Arg Builtin) where
  prettyUsing = printInternal

instance PrettyUsing ('PrintAs 'Internal) (D.Binder Builtin) where
  prettyUsing = printInternal

-- External

instance PrettyUsing ('PrintAs 'External) (D.Module Builtin) where
  prettyUsing (Module _imports decls) =
    -- BNFC doesn't add empty lines so add them manually here.
    vsep2 $ fmap (prettyUsing @('PrintAs 'External)) decls

instance PrettyUsing ('PrintAs 'External) (D.Decl Builtin) where
  prettyUsing = printExternal

instance PrettyUsing ('PrintAs 'External) (D.Expr Builtin) where
  prettyUsing = printExternal

instance PrettyUsing ('PrintAs 'External) (D.Arg Builtin) where
  prettyUsing = printExternal

instance PrettyUsing ('PrintAs 'External) (D.Binder Builtin) where
  prettyUsing = printExternal

--------------------------------------------------------------------------------
-- Simplification

instance
  (Simplify a, PrettyUsing rest a) =>
  PrettyUsing ('Clean rest) a
  where
  prettyUsing e = prettyUsing @rest (clean e)

instance
  (Simplify a, PrettyUsing rest a) =>
  PrettyUsing ('ShortenVectors rest) a
  where
  prettyUsing e = prettyUsing @rest (shortenVec e)

instance (Pretty a) => PrettyUsing 'Pretty (a `In` ctx) where
  prettyUsing (x, _) = pretty x

--------------------------------------------------------------------------------
-- Instances for normalised types

instance
  (PrettyUsing rest (GenericArg (UnevaluatedExpr meta Builtin)), ConvertableBuiltin builtin Builtin) =>
  PrettyUsing ('UnnormaliseValue rest) (GenericUnforcedArg meta builtin)
  where
  prettyUsing e =
    prettyUsing @rest $
      fmap (convertExprBuiltins @builtin @Builtin . unnormalise 0) e

instance
  (PrettyUsing rest (GenericBinder (UnevaluatedExpr meta Builtin)), ConvertableBuiltin builtin Builtin) =>
  PrettyUsing ('UnnormaliseValue rest) (GenericUnforcedBinder meta builtin)
  where
  prettyUsing e =
    prettyUsing @rest $
      fmap (convertExprBuiltins @builtin @Builtin . unnormalise 0) e

instance
  (PrettyUsing rest (UnevaluatedExpr meta Builtin `In` NamedBoundCtx), ConvertableBuiltin builtin Builtin) =>
  PrettyUsing ('UnnormaliseValue rest) (GenericForcedValue meta builtin `In` NamedBoundCtx)
  where
  prettyUsing (e, ctx) = do
    let e' = convertExprBuiltins @builtin @Builtin $ unnormalise (Lv $ length ctx) e
    prettyUsing @rest (e', ctx)

instance
  (PrettyUsing rest (UnevaluatedExpr meta Builtin `In` NamedBoundCtx), ConvertableBuiltin builtin Builtin) =>
  PrettyUsing ('UnnormaliseValue rest) (GenericThunk meta builtin `In` NamedBoundCtx)
  where
  prettyUsing (e, ctx) = do
    let e' = convertExprBuiltins @builtin @Builtin $ unnormalise (Lv $ length ctx) e
    prettyUsing @rest (e', ctx)

instance
  (PrettyUsing rest (GenericArg (GenericExpr hole meta builtin) `In` NamedBoundCtx), ConvertableBuiltin builtin Builtin) =>
  PrettyUsing ('UnnormaliseValue rest) (GenericArg (GenericExpr hole meta builtin) `In` NamedBoundCtx)
  where
  prettyUsing (e, ctx) = prettyUsing @rest (e, ctx)

instance
  (PrettyUsing rest (GenericExpr hole meta builtin `In` NamedBoundCtx), ConvertableBuiltin builtin Builtin) =>
  PrettyUsing ('UnnormaliseValue rest) (GenericExpr hole meta builtin `In` NamedBoundCtx)
  where
  prettyUsing (e, ctx) = prettyUsing @rest (e, ctx)

instance PrettyUsing rest (GenericBinder ()) where
  prettyUsing b = maybe "_" pretty (nameOf b)

--------------------------------------------------------------------------------
-- Instances for constraints

instance
  ( PrettyUsing rest (CheckingExpr builtin `In` NamedBoundCtx),
    PrettyUsing rest (UncheckedArg builtin `In` NamedBoundCtx)
  ) =>
  PrettyUsing rest (ArgInsertionProblem builtin `In` NamedBoundCtx)
  where
  prettyUsing (problem, ctx) = do
    let checkedExpr = solutionSoFar problem
    let checkedExprDoc = prettyUsing @rest (checkedExpr, ctx)
    let expectedTypeDoc = prettyUsing @rest (currentExpectedType problem, ctx)
    let uncheckedArgsDoc = prettyUsing @('Functor rest) (uncheckedArgs problem, ctx)
    parens (checkedExprDoc <+> ":" <+> expectedTypeDoc) <+> "@" <+> uncheckedArgsDoc

prettyConstraint :: ConstraintContext builtin -> Doc a -> Doc a
prettyConstraint ctx constraint =
  align $
    prettyMapEntries
      [ ("id      ", pretty (constraintID ctx)),
        ("goal    ", constraint),
        ("context ", prettyNamedBoundCtx (namedBoundCtxOf ctx)),
        ("blockers", pretty (blockedBy ctx))
      ]

instance
  (PrettyUsing rest (ThunkWithMetas builtin `In` NamedBoundCtx)) =>
  PrettyUsing rest (UnificationConstraint builtin `In` ConstraintContext builtin)
  where
  prettyUsing (Unify _ e1 e2, ctx) = do
    let e1' = prettyUsing @rest (e1, namedBoundCtxOf ctx)
    let e2' = prettyUsing @rest (e2, namedBoundCtxOf ctx)
    prettyConstraint ctx (e1' <+> "~" <+> e2')

instance
  ( PrettyUsing rest (ForcedValueWithMetas builtin `In` NamedBoundCtx),
    PrettyUsing rest (CheckingExpr builtin `In` NamedBoundCtx)
  ) =>
  PrettyUsing rest (InstanceConstraint builtin `In` ConstraintContext builtin)
  where
  prettyUsing (Resolve _ solution _ _ goal, ctx) = do
    let nameCtx = namedBoundCtxOf ctx
    let solution' = pretty solution
    let expr' = prettyUsing @rest (goalExpr goal, nameCtx)
    prettyConstraint ctx (solution' <+> "<=" <+> expr')

instance
  ( PrettyUsing rest (CheckingExpr builtin `In` NamedBoundCtx),
    PrettyUsing rest (ArgInsertionProblem builtin `In` NamedBoundCtx)
  ) =>
  PrettyUsing rest (ApplicationConstraint builtin `In` ConstraintContext builtin)
  where
  prettyUsing (InferArgs {..}, ctx) = do
    let nameCtx = namedBoundCtxOf ctx
    let problemDoc = prettyUsing @rest (argInsertionProblem, nameCtx)
    let exprDoc = pretty exprSolution
    let typeDoc = pretty typeSolution
    prettyConstraint ctx (parens (exprDoc <+> "=" <+> problemDoc) <+> ":" <+> typeDoc)

instance
  (PrettyUsing rest (CheckingExpr builtin `In` NamedBoundCtx)) =>
  PrettyUsing rest (CoercionConstraint builtin `In` ConstraintContext builtin)
  where
  prettyUsing (Coerce {..}, ctx) = do
    let nameCtx = namedBoundCtxOf ctx
    let exprDoc = prettyUsing @rest (coercedExpr, nameCtx)
    let actualDoc = prettyUsing @rest (coercionActualType, nameCtx)
    let expectedDoc = prettyUsing @rest (coercionExpectedType, nameCtx)
    let solutionDoc = pretty coercionSolution
    prettyConstraint ctx (solutionDoc <+> "=" <+> "coerce" <+> parens (exprDoc <+> ":" <+> actualDoc) <+> ":" <+> expectedDoc)

instance
  ( PrettyUsing rest (UnificationConstraint builtin `In` ctx),
    PrettyUsing rest (InstanceConstraint builtin `In` ctx),
    PrettyUsing rest (ApplicationConstraint builtin `In` ctx),
    PrettyUsing rest (CoercionConstraint builtin `In` ctx)
  ) =>
  PrettyUsing rest (Constraint builtin `In` ctx)
  where
  prettyUsing (c, ctx) = case c of
    UnificationConstraint uc -> prettyUsing @rest (uc, ctx)
    InstanceConstraint tc -> prettyUsing @rest (tc, ctx)
    ApplicationConstraint tc -> prettyUsing @rest (tc, ctx)
    CoercionConstraint cc -> prettyUsing @rest (cc, ctx)

instance
  (PrettyUsing rest (CheckingExpr builtin `In` NamedBoundCtx)) =>
  PrettyUsing rest (InstanceCandidate MetaID builtin `In` BoundCtx (CheckingType builtin))
  where
  prettyUsing (candidate, ctx) = prettyUsing @rest (candidateExpr candidate, toNamedBoundCtx ctx)

instance
  (PrettyUsing rest (CheckingType builtin `In` NamedBoundCtx)) =>
  PrettyUsing rest (MetaInfo builtin `In` NoCtx)
  where
  prettyUsing (info, ()) = prettyMetaInfoWithSolution @rest info Nothing

instance
  (PrettyUsing rest (CheckingType builtin `In` NamedBoundCtx)) =>
  PrettyUsing rest (SolvedMetaInfo builtin `In` NoCtx)
  where
  prettyUsing (SolvedMetaInfo {..}, ()) = prettyMetaInfoWithSolution @rest solvedMetaInfo (Just metaSolution)

prettyMetaInfoWithSolution ::
  forall rest builtin a.
  (PrettyUsing rest (CheckingType builtin `In` NamedBoundCtx)) =>
  MetaInfo builtin ->
  Maybe (GluedExprWithMetas builtin) ->
  Doc a
prettyMetaInfoWithSolution MetaInfo {..} maybeSolution = do
  let nameCtx = toNamedBoundCtx metaCtx
  let typeDoc = prettyUsing @rest (metaType, nameCtx)
  let solutionDoc = case maybeSolution of
        Nothing -> "?"
        Just solution -> prettyUsing @rest (unnormalised solution, nameCtx)
  align $
    prettyMapEntries
      [ ("solution", solutionDoc),
        ("type    ", typeDoc),
        ("context ", prettyNamedBoundCtx nameCtx)
      ]

--------------------------------------------------------------------------------
-- Assertions

instance
  (Pretty rel, PrettyUsing rest (expr `In` ctx)) =>
  PrettyUsing rest (NormalisedRelation rel expr `In` ctx)
  where
  prettyUsing (e, ctx) = prettyUsing @rest (expression e, ctx) <+> pretty (relation e) <+> "0"

--------------------------------------------------------------------------------
-- Bounds

instance
  ( PrettyUsing rest1 (value `In` ctx),
    PrettyUsing rest2 (expr `In` ctx)
  ) =>
  PrettyUsing ('Branch rest1 rest2) (BoundedValue value (LowerBound expr) `In` ctx)
  where
  prettyUsing (BoundedValue value (LowerBound rel bound), ctx) =
    prettyUsing @rest1 (value, ctx) <+> prettyFlip rel <+> prettyUsing @rest2 (bound, ctx)

instance
  ( PrettyUsing rest1 (value `In` ctx),
    PrettyUsing rest2 (expr `In` ctx)
  ) =>
  PrettyUsing ('Branch rest1 rest2) (BoundedValue value (UpperBound expr) `In` ctx)
  where
  prettyUsing (BoundedValue value (UpperBound rel bound), ctx) =
    prettyUsing @rest1 (value, ctx) <+> pretty rel <+> prettyUsing @rest2 (bound, ctx)

instance
  ( PrettyUsing rest1 (BoundedValue value (LowerBound expr) `In` ctx),
    PrettyUsing rest2 (BoundedValue value (UpperBound expr) `In` ctx)
  ) =>
  PrettyUsing ('Branch rest1 rest2) (BoundedValue value (SliceBounds expr) `In` ctx)
  where
  prettyUsing (BoundedValue value SliceBounds {..}, ctx) =
    "lower bounds:"
      <> boundsDoc (prettyUsing @rest1) lowerBounds
      <> line
      <> "upper bounds:"
      <> boundsDoc (prettyUsing @rest2) upperBounds
    where
      boundsDoc :: (BoundedValue value bound `In` ctx -> Doc a) -> [bound] -> Doc a
      boundsDoc prettyBound bounds = lineIndent $ case bounds of
        [] -> "none"
        _ -> vsep (fmap (\b -> prettyBound (BoundedValue value b, ctx)) bounds)

-- | Prints the bounds on each slice of a tensor, prefixing each bound with
-- the path to the slice that it bounds (if it is not the whole tensor).
prettyTensorSliceBounds ::
  (SliceBounds expr -> [bound expr]) ->
  (bound expr -> Doc a) ->
  TensorBounds expr ->
  [Doc a]
prettyTensorSliceBounds toBounds prettyBound (TensorBounds bounds) = do
  (path, sliceBounds) <- Map.toAscList bounds
  bound <- toBounds sliceBounds
  let boundDoc = prettyBound bound
  return $ case path of
    TensorSlicePath [] -> boundDoc
    _ -> pretty path <> ":" <+> boundDoc

instance
  ( PrettyUsing rest1 (BoundedValue value (LowerBound expr) `In` ctx),
    PrettyUsing rest2 (BoundedValue value (UpperBound expr) `In` ctx)
  ) =>
  PrettyUsing ('Branch rest1 rest2) (BoundedValue value (TensorBounds expr) `In` ctx)
  where
  prettyUsing (BoundedValue value tensorBounds, ctx) = do
    let printLowerBound bound = prettyUsing @rest1 (BoundedValue value bound, ctx)
    let printUpperBound bound = prettyUsing @rest2 (BoundedValue value bound, ctx)
    let lowerDocs = prettyTensorSliceBounds lowerBounds printLowerBound tensorBounds
    let upperDocs = prettyTensorSliceBounds upperBounds printUpperBound tensorBounds
    case (lowerDocs, upperDocs) of
      ([], []) -> "unbounded"
      (l : ls, []) -> prettyDocs True (l :| ls)
      ([], u : us) -> prettyDocs False (u :| us)
      (l : ls, u : us) -> prettyDocs True (l :| ls) <> line <> prettyDocs False (u :| us)
    where
      prettyDocs :: Bool -> NonEmpty (Doc b) -> Doc b
      prettyDocs isLowerBound (b :| bs) =
        (if isLowerBound then "lower" else "upper") <> ":" <> case bs of
          [] -> " " <> b
          _ -> indent 2 (vsep (b :| bs))

instance
  ( PrettyUsing rest1 (value `In` ctx),
    PrettyUsing rest2 (expr `In` ctx)
  ) =>
  PrettyUsing ('Branch rest1 rest2) (BoundedValue value (Domain expr) `In` ctx)
  where
  prettyUsing (BoundedValue value (Domain LowerBound {..} UpperBound {..}), ctx) = do
    let valueDoc = prettyUsing @rest1 (value, ctx)
    let lowerDoc = prettyUsing @rest2 (lowerBoundValue, ctx)
    let upperDoc = prettyUsing @rest2 (upperBoundValue, ctx)
    lowerDoc <+> pretty lowerBoundRel <+> valueDoc <+> pretty upperBoundRel <+> upperDoc

--------------------------------------------------------------------------------
-- Instances for functors types

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) ([a] `In` ctx)
  where
  prettyUsing (es, ctx) = prettyFlatList (prettyUsing @rest . (,ctx) <$> es)

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (NonEmpty a `In` ctx)
  where
  prettyUsing (es, ctx) = prettyUsing @('Functor rest) (NonEmpty.toList es, ctx)

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (MetaMap a `In` ctx)
  where
  prettyUsing (MetaMap m, ctx) = prettyMapEntries entries
    where
      entries = fmap (bimap (fill 3 . pretty . MetaID) (prettyUsing @rest . (,ctx))) (IntMap.assocs m)

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (MaybeTrivial a `In` ctx)
  where
  prettyUsing (e, ctx) = case e of
    Trivial True -> "True"
    Trivial False -> "False"
    NonTrivial x -> prettyUsing @rest (x, ctx)

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (ConjunctAll a `In` ctx)
  where
  prettyUsing (ConjunctAll cs, ctx) = "and" <> lineIndent (vsep docs)
    where
      docs = NonEmpty.toList (fmap (prettyUsing @rest . (,ctx)) cs)

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (DisjunctAll a `In` ctx)
  where
  prettyUsing (DisjunctAll cs, ctx) = "or" <> lineIndent (vsep docs)
    where
      docs = NonEmpty.toList (fmap (prettyUsing @rest . (,ctx)) cs)

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (BooleanExpr a `In` ctx)
  where
  prettyUsing (e, ctx) = case e of
    Query x -> prettyUsing @rest (x, ctx)
    Disjunct xs -> prettyUsing @('Functor ('Functor rest)) (xs, ctx)
    Conjunct xs -> prettyUsing @('Functor ('Functor rest)) (xs, ctx)

instance
  (PrettyUsing rest1 (a `In` ctx), PrettyUsing rest2 (b `In` ctx)) =>
  PrettyUsing ('Branch rest1 rest2) (IfTree a b `In` ctx)
  where
  prettyUsing (e, ctx) = case e of
    IfLeaf x -> prettyUsing @rest2 (x, ctx)
    IfTree c x y -> do
      let c' = prettyUsing @rest1 (c, ctx)
      let x' = prettyUsing @('Branch rest1 rest2) (x, ctx)
      let y' = prettyUsing @('Branch rest1 rest2) (y, ctx)
      "If" <+> c' <+> "Then" <+> parens x' <> "Else" <+> parens y'

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (QuerySet a `In` ctx)
  where
  prettyUsing (qs, ctx) = case qs of
    QuerySet negated xs -> do
      "Negated:" <+> pretty negated <+> prettyUsing @rest (xs, ctx)

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (Tensor a `In` ctx)
  where
  prettyUsing (t, ctx) = prettyTensor (\e -> prettyUsing @rest (e, ctx)) t

instance
  ( PrettyUsing restKey (a `In` ctx),
    PrettyUsing restValue (b `In` ctx)
  ) =>
  PrettyUsing ('Branch restKey restValue) (Map a b `In` ctx)
  where
  prettyUsing (x, ctx) = do
    let prettyKey v = prettyUsing @restKey (v, ctx)
    let prettyValue v = prettyUsing @restValue (v, ctx)
    prettyMapEntries $ fmap (bimap prettyKey prettyValue) (Map.toList x)

instance
  ( PrettyUsing rest1 (a `In` ctx),
    PrettyUsing rest2 (b `In` ctx)
  ) =>
  PrettyUsing ('Branch rest1 rest2) ((a, b) `In` ctx)
  where
  prettyUsing ((x, y), ctx) = do
    let x' = prettyUsing @rest1 (x, ctx)
    let y' = prettyUsing @rest2 (y, ctx)
    parens (x' <> "," <> y')

instance
  ( PrettyUsing rest1 (a `In` ctx),
    PrettyUsing rest2 (b `In` ctx)
  ) =>
  PrettyUsing ('Branch rest1 rest2) (Either a b `In` ctx)
  where
  prettyUsing (v, ctx) = case v of
    Left x -> prettyUsing @rest1 (x, ctx)
    Right y -> prettyUsing @rest2 (y, ctx)

instance
  (PrettyUsing rest (a `In` ctx)) =>
  PrettyUsing ('Functor rest) (Maybe a `In` ctx)
  where
  prettyUsing (maybeValue, ctx) = case maybeValue of
    Nothing -> "Nothing"
    Just value -> prettyUsing @rest (value, ctx)

--------------------------------------------------------------------------------
-- Conversion to BNFC representation

class Printable a where
  -- | Prints to a Lisp-like language for debugging
  printInternal :: a -> Doc b

  -- | Prints to the user surface syntax.
  printExternal :: a -> Doc b

instance Printable (D.Arg Builtin) where
  printInternal = printInternalTree . Internal.delab
  printExternal = printExternalTree . External.delab

instance Printable (D.Binder Builtin) where
  printInternal = printInternalTree . Internal.delab
  printExternal = printExternalTree . External.delab

instance Printable (D.Expr Builtin) where
  printInternal = printInternalTree . Internal.delab
  printExternal = printExternalTree . External.delab

instance Printable (D.Decl Builtin) where
  printInternal = printInternalTree . Internal.delab
  printExternal decl = case External.delab decl of
    [BNFC.DefBlock keywords name binders entries] -> printBlock keywords name binders entries
    decls -> printExternalTree decls

printInternalTree :: (Internal.Print a) => a -> Doc b
printInternalTree = pretty . bnfcPrintHack . Internal.printTree

printExternalTree :: (External.Print a) => a -> Doc b
printExternalTree = pretty . bnfcPrintHack . External.printTree

-- | The BNFC printer does not lay out blocks.
printBlock :: [BNFC.TokBlockKeyword] -> BNFC.Name -> [BNFC.NameBinder] -> [BNFC.BlockEntry] -> Doc b
printBlock keywords name binders entries =
  hsep (fmap printExternalTree keywords <> [printExternalTree name] <> fmap printExternalTree binders)
    <> ":"
    <> nest 2 (mconcat [line <> printEntry entry | entry <- entries])
  where
    printEntry = \case
      BNFC.BlockOption option value -> printExternalTree option <+> "=" <+> printExternalTree value
      BNFC.BlockField field _ typ -> printExternalTree field <+> ":" <+> printExternalTree typ
      BNFC.NestedBlock keyword nestedName nestedEntries -> printBlock [keyword] nestedName [] nestedEntries

-- BNFC printer treats the braces for implicit arguments as layout braces and
-- therefore adds a ton of tree structured new-lines everywhere. This hack attempts to undo this.
--
-- TODO: can probably do this better in terms of rewriting `render` in BNFC.Print file
bnfcPrintHack :: String -> Text
bnfcPrintHack = removeLambdaSpaces . removeDotSpaces . go removeTrailingSpace . removeNewLines . go leftAlignBrackets . Text.pack
  where
    go :: (Text -> Text) -> Text -> Text
    go f t = do
      let t' = f t
      if t == t'
        then t'
        else go f t'

    leftAlignBrackets :: Text -> Text
    leftAlignBrackets =
      Text.replace "  {" "{"
        . Text.replace "  }" "}"

    removeNewLines :: Text -> Text
    removeNewLines =
      Text.replace "\n{" " {"
        . Text.replace "{\n" "{"
        . Text.replace "\n}" "}"
        . Text.replace "}\n" "} "

    removeTrailingSpace :: Text -> Text
    removeTrailingSpace =
      Text.replace "{  " "{"
        . Text.replace "}  " "}"

    removeDotSpaces :: Text -> Text
    removeDotSpaces = Text.replace " ." "."

    removeLambdaSpaces :: Text -> Text
    removeLambdaSpaces = Text.replace "\\ " "\\"
