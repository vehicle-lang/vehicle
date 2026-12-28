{-# LANGUAGE DerivingVia #-}

module Vehicle.Data.Builtin.Core.Derived where

import Control.DeepSeq (NFData)
import Data.Hashable (Hashable)
import Data.Serialize (Serialize)
import GHC.Generics (Generic)
import Generic.Data (FiniteEnumeration (..))
import Vehicle.Data.AST.Name
import Vehicle.Data.Builtin.Core.BasicOperations
import Vehicle.Prelude.Prettyprinter

data DerivedFunction
  = TypeAnn
  | QuantifyFinite Quantifier
  | QuantifyInList Quantifier
  | ForeachInList
  deriving stock (Eq, Show, Ord, Generic)
  deriving anyclass (NFData, Hashable, Serialize)
  deriving (Enum, Bounded) via (FiniteEnumeration DerivedFunction)

instance Pretty DerivedFunction where
  pretty = \case
    TypeAnn -> "typeAnn"
    QuantifyFinite q -> pretty q <> "Finite"
    QuantifyInList q -> pretty q <> "InList"
    ForeachInList -> "foreachInList"

instance HasIdentifier DerivedFunction where
  identifierOf f = stdlibIdentifier (derivedFunctionModule f) $ layoutAsText $ pretty f

-- | The module of the standard library that defines the derived function.
derivedFunctionModule :: DerivedFunction -> StdlibModule
derivedFunctionModule = \case
  TypeAnn -> StdCore
  QuantifyFinite _ -> StdQuantifiers
  QuantifyInList _ -> StdQuantifiers
  ForeachInList -> StdQuantifiers

instance HasName DerivedFunction Name where
  nameOf = nameOf . identifierOf
