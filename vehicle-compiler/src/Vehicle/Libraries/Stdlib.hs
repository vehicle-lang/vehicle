{-# LANGUAGE TemplateHaskell #-}

module Vehicle.Libraries.Stdlib
  ( getStdlib,
    stdlibName,
    stdlibContent,
    stdlibBuiltinModulePath,
    stdlibInstanceOps,
    stdlibCompilerReferencedDecls,
    isCompilerReferenced,
    stdlibDependenciesOfBuiltin,
    isBuiltinModule,
    validPropertyTypeIdent,
    validInferableParameterTypeIdent,
    validNonInferableParameterTypeIdent,
    validTensorLikeTypeIdent,
    validNetworkTypeIdent,
    validNetworkIOTypeIdent,
    validNetworkFieldTypeIdent,
    hasQuantifierIdent,
    isFiniteIdent,
    indexIsFiniteIdent,
    boolIsFiniteIdent,
    hasAddIdent,
    hasSubIdent,
    hasMulIdent,
    hasDivIdent,
    addTCProj,
    subTCProj,
    mulTCProj,
    divTCProj,
    hasEqIdent,
    hasOrderIdent,
    stdlibCompareRatTensorReduced,
    validDatasetTypeIdent,
    validDatasetListElementTypeIdent,
    validDatasetTensorElementTypeIdent,
    differentiableTensorLogicIdent,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Data.Bifunctor (Bifunctor (..))
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Map (fromList, keys)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text.Encoding (decodeUtf8)
import Vehicle.Backend.Prelude
import Vehicle.Data.Builtin.Core (ComparisonOp)
import Vehicle.Data.Builtin.Core.BasicOperations (ComparisonOp (..))
import Vehicle.Data.Builtin.Core.Derived (DerivedFunction (..))
import Vehicle.Data.Builtin.Core.StdlibTypeClassOp
import Vehicle.Data.Builtin.Standard.Core (Builtin (..), BuiltinFunction (..), Quantifier (..))
import Vehicle.Libraries
import Vehicle.Libraries.Core (LibraryContent)
import Vehicle.Prelude

stdlibInstanceOps :: Set Identifier
stdlibInstanceOps =
  Set.fromList $
    fmap (stdlibIdentifier . stdlibTypeClassOpName) stdlibTypeClassOps

-- | The declarations of the standard library that the compiler itself refers to
-- by name, rather than only through references in the program.
-- These are therefore never specialised.
stdlibCompilerReferencedDecls :: Set Identifier
stdlibCompilerReferencedDecls =
  -- Derived builtins, which are unfolded in place of the builtins
  Set.fromList (fmap identifierOf (enumerate @DerivedFunction))
    -- instances which are introduced when quantifiers over records are eliminated
    <> Set.fromList [indexIsFiniteIdent, boolIsFiniteIdent]
    -- Operations of the type-classes, which are replaced by the methods of their instances
    <> stdlibInstanceOps

isCompilerReferenced :: Identifier -> Bool
isCompilerReferenced ident = ident `Set.member` stdlibCompilerReferencedDecls

-- | The declarations of the standard library that a builtin refers to, either
-- because it is defined by one (e.g. the derived builtins) or because a later
-- pass will introduce references to them in its place.
stdlibDependenciesOfBuiltin :: Builtin -> [Identifier]
stdlibDependenciesOfBuiltin = \case
  DerivedFunction f -> [identifierOf f]
  -- A quantifier over a record is later split into quantifiers over its
  -- fields, which may introduce quantifiers over finite types (of either
  -- kind, as the quantifier may be negated in the meantime) using the
  -- `IsFinite` instances for `Index n` and `Bool`.
  BuiltinFunction QuantifyRecord {} ->
    [ identifierOf (QuantifyFinite Forall),
      identifierOf (QuantifyFinite Exists),
      indexIsFiniteIdent,
      boolIsFiniteIdent
    ]
  _ -> []

stdlibBuiltinModulePath :: Maybe SecondaryTypeSystem -> ModulePath
stdlibBuiltinModulePath typeSystem = ModulePath $ case typeSystem of
  Nothing -> ["Builtins", "Standard"]
  Just PolarityTypes -> ["Builtins", "Polarity"]
  Just LinearityTypes -> ["Builtins", "Linearity"]
  Just DecidabilityTypes -> ["Builtins", "Decidability"]
  Just GradientCarryingTypes -> ["Builtins", "GradientCarrying"]

validPropertyTypeIdent :: Identifier
validPropertyTypeIdent = stdlibIdentifier "HasValidPropertyType"

validInferableParameterTypeIdent :: Identifier
validInferableParameterTypeIdent = stdlibIdentifier "HasValidInferableParameterType"

validNonInferableParameterTypeIdent :: Identifier
validNonInferableParameterTypeIdent = stdlibIdentifier "HasValidNonInferableParameterType"

validTensorLikeTypeIdent :: Identifier
validTensorLikeTypeIdent = stdlibIdentifier "HasValidTensorLikeType"

validNetworkTypeIdent :: Identifier
validNetworkTypeIdent = stdlibIdentifier "HasValidNetworkType"

validNetworkIOTypeIdent :: Identifier
validNetworkIOTypeIdent = stdlibIdentifier "HasValidNetworkIOType"

validNetworkFieldTypeIdent :: Identifier
validNetworkFieldTypeIdent = stdlibIdentifier "HasValidNetworkFieldType"

validDatasetTypeIdent :: Identifier
validDatasetTypeIdent = stdlibIdentifier "HasValidDatasetType"

validDatasetListElementTypeIdent :: Identifier
validDatasetListElementTypeIdent = stdlibIdentifier "HasValidDatasetListElementType"

validDatasetTensorElementTypeIdent :: Identifier
validDatasetTensorElementTypeIdent = stdlibIdentifier "HasValidDatasetTensorElementType"

hasQuantifierIdent :: Identifier
hasQuantifierIdent = stdlibIdentifier "HasQuantifier"

isFiniteIdent :: Identifier
isFiniteIdent = stdlibIdentifier "IsFinite"

indexIsFiniteIdent :: Identifier
indexIsFiniteIdent = stdlibIdentifier "indexIsFinite"

boolIsFiniteIdent :: Identifier
boolIsFiniteIdent = stdlibIdentifier "boolIsFinite"

hasAddIdent :: Identifier
hasAddIdent = stdlibIdentifier "HasAdd"

addTCProj :: Identifier
addTCProj = stdlibIdentifier (stdlibTypeClassOpName AddTC)

hasSubIdent :: Identifier
hasSubIdent = stdlibIdentifier "HasSub"

subTCProj :: Identifier
subTCProj = stdlibIdentifier (stdlibTypeClassOpName SubTC)

hasMulIdent :: Identifier
hasMulIdent = stdlibIdentifier "HasMul"

mulTCProj :: Identifier
mulTCProj = stdlibIdentifier (stdlibTypeClassOpName MulTC)

hasDivIdent :: Identifier
hasDivIdent = stdlibIdentifier "HasDiv"

divTCProj :: Identifier
divTCProj = stdlibIdentifier (stdlibTypeClassOpName DivTC)

differentiableTensorLogicIdent :: Identifier
differentiableTensorLogicIdent = stdlibIdentifier "DifferentiableTensorLogic"

hasEqIdent :: Identifier
hasEqIdent = stdlibIdentifier "HasEq"

hasOrderIdent :: Identifier
hasOrderIdent = stdlibIdentifier "HasOrder"

isBuiltinModule :: ModulePath -> Bool
isBuiltinModule = \case
  ModulePath ("Builtins" : _) -> True
  _ -> False

stdlibName :: LibraryName
stdlibName = "std"

stdlibCompareRatTensorReduced :: ComparisonOp -> Identifier
stdlibCompareRatTensorReduced op = do
  let prefix = case op of
        Le -> "le"
        Lt -> "lt"
        Ge -> "ge"
        Gt -> "gt"
        Eq -> "eq"
        Ne -> "ne"

  stdlibIdentifier $ prefix <> "RatTensorReduced"

stdlibContent :: LibraryContent
stdlibContent =
  fromList $
    fmap
      (second decodeUtf8)
      [ (stdlibDefinitionsModulePath, $(makeRelativeToProject "lib/Definitions.vcl" >>= embedFile))
      -- (stdlibBuiltinModulePath Nothing, $(makeRelativeToProject "lib/Builtins/Standard.vcl" >>= embedFile)),
      -- (stdlibBuiltinModulePath $ Just PolarityTypes, $(makeRelativeToProject "lib/Builtins/Polarity.vcl" >>= embedFile)),
      -- (stdlibBuiltinModulePath $ Just LinearityTypes, $(makeRelativeToProject "lib/Builtins/Linearity.vcl" >>= embedFile)),
      -- (stdlibBuiltinModulePath $ Just DecidabilityTypes, $(makeRelativeToProject "lib/Builtins/Decidability.vcl" >>= embedFile))
      ]

getStdlib :: (MonadIO m) => m Library
getStdlib = do
  key <- getPreciseVehicleVersion
  return $
    Library
      { libraryName = stdlibName,
        libraryVersion = key,
        libraryModules = keys stdlibContent
      }
