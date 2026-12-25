module Vehicle.Data.Builtin.Interface.Print where

import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (isJust)
import Vehicle.Data.AST.Expr.Scoped (CheckingArg, CheckingExpr, GenericExpr (..), UncheckedBinder, mapBuiltins, normAppList, pattern App)
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Conversion

class ConvertableBuiltin builtin1 builtin2 where
  convertBuiltin :: Provenance -> builtin1 -> GenericExpr hole meta builtin2

instance ConvertableBuiltin builtin builtin where
  convertBuiltin = Builtin

instance ConvertableBuiltin BuiltinType Builtin where
  convertBuiltin p = Builtin p . BuiltinType

instance ConvertableBuiltin TypeClassOp Builtin where
  convertBuiltin p = Builtin p . TypeClassOp

instance ConvertableBuiltin BuiltinConstructor Builtin where
  convertBuiltin p = Builtin p . BuiltinConstructor

instance ConvertableBuiltin BuiltinFunction Builtin where
  convertBuiltin p = Builtin p . BuiltinFunction

instance ConvertableBuiltin DerivedFunction Builtin where
  convertBuiltin p = Builtin p . DerivedFunction

convertExprBuiltins ::
  forall builtin1 builtin2 hole meta.
  (ConvertableBuiltin builtin1 builtin2) =>
  GenericExpr hole meta builtin1 ->
  GenericExpr hole meta builtin2
convertExprBuiltins = mapBuiltins $ \p b args ->
  normAppList (convertBuiltin p b) args

--------------------------------------------------------------------------------
-- Printing

class (Show builtin, Pretty builtin, ConvertableBuiltin builtin Builtin) => PrintableBuiltin builtin where
  -- | Convert expressions with the builtin back to expressions with the standard
  -- builtin type. Used for printing.
  coercionArgs :: builtin -> Maybe ([GenericArg (GenericExpr hole meta builtin)] -> GenericExpr hole meta builtin)

  -- | An explanation, specific to the type class, of why there is no instance
  -- of the type class for the provided arguments, if there is a more helpful
  -- one than the generic explanation. This allows the most common mistakes
  -- (e.g. a vector literal with the wrong number of elements) to be explained
  -- in terms of what the user wrote, rather than in terms of the instances.
  explainInstanceFailure :: InstanceFailure builtin a -> Maybe (InstanceFailureExplanation a)

  -- | An explanation, specific to the type class, of why the type of a
  -- declaration does not satisfy the restrictions on the types of
  -- declarations of its kind (e.g. networks), if there is a more
  -- helpful one than the generic explanation.
  explainTypeRestrictionFailure :: TypeRestrictionFailure builtin a -> Maybe (InstanceFailureExplanation a)

-- | A description of an instance constraint that could not be satisfied.
data InstanceFailure builtin a = InstanceFailure
  { -- | Prints an expression for the user.
    prettyFailureExpr :: CheckingExpr builtin -> Doc a,
    -- | The overloaded expression, as written by the user.
    failedOpDoc :: Doc a,
    -- | The variable bound by the argument of the overloaded expression, if
    -- the argument is a lambda, e.g. `x` in `forall x . ...`.
    failedOpBinder :: Maybe (UncheckedBinder builtin),
    -- | The type class.
    failedTypeClass :: Either Identifier builtin,
    -- | The arguments of the type class, which are fully normalised.
    failedTypeClassArgs :: [CheckingArg builtin],
    -- | If the constraint was required by a field of a record (see
    -- `RecordFieldDerivation`), then the arguments of the original constraint
    -- (fully normalised) and the path to the field, e.g. `["inner", "flag"]`.
    failedRecordField :: Maybe ([CheckingArg builtin], NonEmpty Name)
  }

-- | A description of an instance constraint, arising from the restrictions on
-- the type of an annotated declaration, that could not be satisfied.
data TypeRestrictionFailure builtin a = TypeRestrictionFailure
  { -- | Prints an expression for the user.
    prettyRestrictionExpr :: CheckingExpr builtin -> Doc a,
    -- | What the restricted type is the type of, e.g. `property 'p'` or
    -- `the input of network 'f'`.
    restrictedDeclDoc :: Doc a,
    -- | The restricted type, which is fully normalised.
    restrictedType :: CheckingExpr builtin,
    -- | The type class of the constraint that failed, which is either the
    -- restriction itself or one derived from it by an instance.
    restrictionFailedTypeClass :: Either Identifier builtin,
    -- | The arguments of the failed type class, which are fully normalised.
    restrictionFailedTypeClassArgs :: [CheckingArg builtin],
    -- | If the failed constraint was required by a field of a record (see
    -- `RecordFieldDerivation`), then the outermost record (if they are nested)
    -- and the path from it to the field, e.g. `["inner", "flag"]`.
    restrictionFailedRecordField :: Maybe (Identifier, NonEmpty Name)
  }

-- | An explanation of why an instance constraint could not be satisfied.
data InstanceFailureExplanation a = InstanceFailureExplanation
  { -- | Where the error should be reported, if somewhere other than the
    -- overloaded expression.
    explanationProvenance :: Maybe Provenance,
    explanationProblem :: Doc a,
    explanationFix :: Maybe (Doc a)
  }

isCoercionExpr :: (PrintableBuiltin builtin) => GenericExpr hole meta builtin -> Bool
isCoercionExpr = \case
  Builtin _ b -> isJust $ coercionArgs b
  App (Builtin _ b) _ -> isJust $ coercionArgs b
  _ -> False

-- | Use to convert builtins for printing that have no representation in the
-- standard `Builtin` type.
cheatConvertBuiltin :: Provenance -> Doc a -> GenericExpr hole meta builtin
cheatConvertBuiltin p b = FreeVar p $ internalIdentifier $ layoutAsText b
