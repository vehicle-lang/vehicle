module Vehicle.Compile.Type.System where

import Data.List.NonEmpty (NonEmpty)
import Data.Proxy (Proxy)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyVerbose)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta (MetaSet)
import Vehicle.Compile.Type.Monad
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin)
import Vehicle.Data.Builtin.Standard.Core (Builtin (..))
import Vehicle.Data.Variable.Bound.Context.Generic (BoundCtx)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext)

-- | The type-checking monad.
type TCM builtin m =
  ( MonadTypeChecker builtin m,
    HasTypeSystem builtin
  )

-- | A class that provides an abstract interface for a set of builtins.
class (TypableBuiltin builtin) => HasTypeSystem builtin where
  convertFromStandardBuiltins ::
    (MonadTypeChecker builtin m) =>
    ScopedDecl Builtin ->
    m (UncheckedDecl builtin)

  restrictDeclType ::
    (MonadTypeChecker builtin m) =>
    RestrictedDecl ->
    DeclProvenance ->
    CheckingType builtin ->
    m (CheckingType builtin)

  restrictRecordAnnotatedAsTensor ::
    (MonadTypeChecker builtin m) =>
    DeclProvenance ->
    [GenericRecordField (CheckingType builtin)] ->
    m ()

  -- | The auxiliary instance constraints of the type system, if it has any.
  auxiliaryConstraints :: Maybe (AuxiliaryConstraints builtin)

  -- | Whether unsolved meta-variables in the fields of a record declaration
  -- should be generalised over by adding them as implicit parameters to the
  -- record's telescope. This is used by subsystems (e.g. the gradient type
  -- system) that insert holes into types (e.g. `Real ?g`) which cannot be
  -- solved within the record declaration itself. In the standard type system
  -- such metas are left unsolved and reported as errors.
  generaliseRecordDefinitions :: Proxy builtin -> Bool

  -- | The subtyping relation of the type system, if it uses coercive
  -- subtyping. If it does, then when an expression is checked against an
  -- expected type that is not equal to its actual type, a coercion may be
  -- inserted around it. If not, then the two types are always unified.
  subtyping :: Maybe (Subtyping builtin)

  -- | Performs the checks of the declaration that can only be done once it
  -- has been type-checked and its meta-variables have been substituted, e.g.
  -- checking the alternatives of case expressions, which requires the types
  -- of their scrutinees to be known. The checks may also elaborate the
  -- declaration further (e.g. normalising the patterns of case expressions).
  additionalChecksAfterTyping ::
    (MonadTypeChecker builtin m) =>
    CheckingDecl builtin ->
    m (CheckingDecl builtin)

  -- | The auxiliary declarations of a declaration, e.g. the projection
  -- functions of a record, which are type-checked immediately after it once
  -- it has been type-checked. Only the standard type system generates them, as
  -- the other type systems check programs that have already been checked by
  -- the standard type system, and that therefore already contain them.
  auxiliaryDeclarations :: Proxy builtin -> ScopedDecl Builtin -> [ScopedDecl Builtin]

-- | A subtyping relation, along with the coercions between the types that are
-- related by it. The relation should form a join-semilattice, and the
-- coercions should compose along it.
data Subtyping builtin = Subtyping
  { -- | Given the actual type of an expression and the type it is expected to
    -- have, both forced as far as possible and each paired with the
    -- meta-variables that block them from being forced any further, decides
    -- whether a coercion is needed.
    --
    -- This is only called when the actual type is not blocked on any
    -- meta-variables, as otherwise the two types are always unified. Therefore
    -- subtyping is only ever between a known type and a (possibly unknown)
    -- expected type, and never between two unknown types.
    decideCoercion ::
      forall m.
      (MonadTypeChecker builtin m) =>
      BoundCtx (CheckingType builtin) ->
      (CheckingType builtin, MetaSet) ->
      (CheckingType builtin, MetaSet) ->
      m (CoercionDecision builtin),
    -- | The join (i.e. the least upper bound) of the provided types, if it
    -- exists. This is used to decide what a type should be when the only
    -- remaining information about it is that several known types must be
    -- coerced to it.
    joinTypes :: NonEmpty (CheckingType builtin) -> Maybe (CheckingType builtin)
  }

-- | The outcome of deciding whether an expression of one type needs to be
-- coerced in order to be used where a value of another type is required.
data CoercionDecision builtin
  = -- | No coercion is needed, and the two types should be unified.
    NoCoercion
  | -- | The actual type is a strict subtype of the expected type, and the
    -- expression should be wrapped by the provided coercion.
    CoerceWith (CheckingExpr builtin -> CheckingExpr builtin)
  | -- | The decision cannot be made until the meta-variables are solved.
    CoercionBlocked MetaSet

-- | A structure that bundles all auxiliary instance constraint methods together,
-- i.e. instance constraints that are not solved by the standard generic
-- constraint resolution mechanisms but by a solver specific to the type system.
data AuxiliaryConstraints builtin = AuxiliaryConstraints
  { -- | Whether an instance constraint with the provided goal is auxiliary.
    isAuxiliaryConstraint :: CheckingExpr builtin -> Bool,
    -- | Solves an auxiliary instance constraint.
    solveAuxiliaryInstanceConstraint ::
      forall m.
      (MonadTypeChecker builtin m, MonadFreeContext builtin m) =>
      WithContext (InstanceConstraint builtin) ->
      m (),
    -- | Tries to generate a new auxiliary constraint using defaults when
    -- solving is otherwise stuck, returning whether it succeeded.
    generateDefaultAuxiliaryConstraint ::
      forall m.
      (MonadTypeChecker builtin m) =>
      m Bool,
    -- | Adds auxiliary constraints relating the inputs and outputs of the
    -- declaration's type.
    addAuxiliaryInputOutputConstraints ::
      forall m.
      (MonadTypeChecker builtin m) =>
      CheckingDecl builtin ->
      m (CheckingDecl builtin)
  }

extractElementType :: (PrintableBuiltin builtin1, PrintableBuiltin builtin2) => builtin1 -> [UncheckedArg builtin2] -> UncheckedExpr builtin2
extractElementType b args = case args of
  [tElem] -> argExpr tElem
  _ -> monomorphisationError b args

monomorphisationError :: (PrintableBuiltin builtin1, PrintableBuiltin builtin2) => builtin1 -> [UncheckedArg builtin2] -> a
monomorphisationError b args = do
  let exprDoc = prettyVerbose args
  developerError $
    "Monomorphisation should have got rid of" <+> quotePretty (show b) <> "s but found applied to args" <+> squotes exprDoc
