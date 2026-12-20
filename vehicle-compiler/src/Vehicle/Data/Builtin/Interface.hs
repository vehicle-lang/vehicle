module Vehicle.Data.Builtin.Interface where

import Control.Monad ((<=<))
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Tensor (BoolTensor, ExtendedRatTensor, IndexTensor, NatTensor)

--------------------------------------------------------------------------------
-- Interface to standard builtins
--------------------------------------------------------------------------------

-- At various points in the compiler, we have different sets of builtins (e.g.
-- first time we type-check we use the standard set of builtins + type +
-- type classes, but when checking polarity and linearity information we
-- subsitute out all the types and type-classes for new types.)
--
-- The interfaces defined in this file allow us to abstract over the exact set
-- of builtins being used, and therefore allows us to define operations
-- (e.g. normalisation) once, rather than once for each builtin type.

type Destruct expr v = expr -> Maybe v

type Construct expr v = v -> expr

data Accessor expr v = Access
  { getExpr :: Destruct expr v,
    mkExpr :: Construct expr v
  }

applyAccessor :: (Eq op) => Accessor expr (op, x) -> op -> Accessor expr x
applyAccessor accessor op =
  Access
    { getExpr = (\(op1, x) -> if op1 == op then Just x else Nothing) <=< getExpr accessor,
      mkExpr = \v -> mkExpr accessor (op, v)
    }

--------------------------------------------------------------------------------
-- Accessor classes for builtins
--------------------------------------------------------------------------------
-- In these classes we need to separate out the types from the literals, as
-- various sets of builtins may have the literals but not the types (e.g.
-- `LinearityBuiltin`)

--------------------------------------------------------------------------------
-- Bool

class BuiltinHasBoolType builtin where
  accessBoolTypeBuiltin :: Accessor builtin ()

class BuiltinHasBoolLiterals builtin where
  accessBoolTensorLitBuiltin :: Accessor builtin BoolTensor

  accessNotBuiltin :: Accessor builtin ()
  accessAndBuiltin :: Accessor builtin ()
  accessOrBuiltin :: Accessor builtin ()
  accessImpliesBuiltin :: Accessor builtin ()
  accessReduceAndBuiltin :: Accessor builtin ()
  accessReduceOrBuiltin :: Accessor builtin ()
  accessIfBuiltin :: Accessor builtin ()

  accessCompareIndexBuiltin :: Accessor builtin ComparisonOp
  accessCompareNatBuiltin :: Accessor builtin ComparisonOp
  accessCompareRatTensorBuiltin :: Accessor builtin ComparisonOp

  accessQuantifyRatTensorBuiltin :: Accessor builtin (Quantifier, QuantifierDomain)
  accessQuantifyFiniteTensorBuiltin :: Accessor builtin Quantifier
  accessQuantifyRecordBuiltin :: Accessor builtin Quantifier

--------------------------------------------------------------------------------
-- Index

class BuiltinHasIndexType builtin where
  accessIndexTypeBuiltin :: Accessor builtin ()

class BuiltinHasIndexLiterals builtin where
  accessIndexTensorLitBuiltin :: Accessor builtin IndexTensor

--------------------------------------------------------------------------------
-- Nat

class BuiltinHasNatType builtin where
  accessNatTypeBuiltin :: Accessor builtin ()

class BuiltinHasNatLiterals builtin where
  accessNatLitBuiltin :: Accessor builtin Int
  accessNatTensorLitBuiltin :: Accessor builtin NatTensor

  accessAddNatBuiltin :: Accessor builtin ()
  accessMulNatBuiltin :: Accessor builtin ()

--------------------------------------------------------------------------------
-- Rat

class BuiltinHasRatType builtin where
  accessRatTypeBuiltin :: Accessor builtin ()

class (BuiltinHasTensors builtin) => BuiltinHasRatLiterals builtin where
  accessRatTensorLitBuiltin :: Accessor builtin ExtendedRatTensor

  accessNegRatTensorBuiltin :: Accessor builtin ()
  accessLogRatTensorBuiltin :: Accessor builtin ()
  accessExpRatTensorBuiltin :: Accessor builtin ()
  accessAddRatTensorBuiltin :: Accessor builtin ()
  accessMulRatTensorBuiltin :: Accessor builtin ()
  accessSubRatTensorBuiltin :: Accessor builtin ()
  accessDivRatTensorBuiltin :: Accessor builtin ()
  accessMinRatTensorBuiltin :: Accessor builtin ()
  accessMaxRatTensorBuiltin :: Accessor builtin ()
  accessPowRatTensorBuiltin :: Accessor builtin ()
  accessReduceAddRatBuiltin :: Accessor builtin ()
  accessReduceMulRatBuiltin :: Accessor builtin ()
  accessReduceMinRatBuiltin :: Accessor builtin ()
  accessReduceMaxRatBuiltin :: Accessor builtin ()

--------------------------------------------------------------------------------
-- List

class BuiltinHasListType builtin where
  accessListTypeBuiltin :: Accessor builtin ()

class BuiltinHasListLiterals builtin where
  accessNilBuiltin :: Accessor builtin ()
  accessConsBuiltin :: Accessor builtin ()

  accessMapListBuiltin :: Accessor builtin ()
  accessFoldListBuiltin :: Accessor builtin ()
  accessReverseListBuiltin :: Accessor builtin ()
  accessAppendListBuiltin :: Accessor builtin ()

--------------------------------------------------------------------------------
-- Vector

class BuiltinHasVectorType builtin where
  accessVectorTypeBuiltin :: Accessor builtin ()

class BuiltinHasVectors builtin where
  accessVecLitBuiltin :: Accessor builtin ()
  accessAtVectorBuiltin :: Accessor builtin ()

--------------------------------------------------------------------------------
-- Tensor

class BuiltinHasTensorType builtin where
  accessTensorTypeBuiltin :: Accessor builtin ()

class BuiltinHasTensors builtin where
  accessStackTensorBuiltin :: Accessor builtin ()
  accessConstTensorBuiltin :: Accessor builtin ()
  accessAtTensorBuiltin :: Accessor builtin ()
  accessTransposeBuiltin :: Accessor builtin ()
  accessMapTensorBuiltin :: Accessor builtin ()

class BuiltinHasForeach builtin where
  accessForeachTensorBuiltin :: Accessor builtin ()
  accessForeachVectorBuiltin :: Accessor builtin ()

-- | Indicates that this set of builtins has the standard builtin constructors
-- and functions.
class BuiltinHasStandardData builtin where
  accessBuiltinConstructor :: Accessor builtin BuiltinConstructor
  accessBuiltinFunction :: Accessor builtin BuiltinFunction

-- | Indicates that this set of builtins has the standard set of types.
class BuiltinHasStandardTypes builtin where
  accessBuiltinType :: Accessor builtin BuiltinType

class BuiltinHasIterate builtin where
  accessIterateBuiltin :: Accessor builtin ()

-- | Indicates that this set of builtins has the standard set of constructors,
-- functions and types.
class BuiltinHasStandardTypeClasses builtin where
  mkBuiltinTypeClass :: TypeClass -> builtin

-- | Indicates that this set of builtins has the standard set of constructors,
-- functions and types.
type HasStandardBuiltins builtin =
  ( BuiltinHasStandardTypes builtin,
    BuiltinHasStandardData builtin
  )
