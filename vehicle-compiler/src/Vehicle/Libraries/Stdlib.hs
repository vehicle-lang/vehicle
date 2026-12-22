{-# LANGUAGE TemplateHaskell #-}

module Vehicle.Libraries.Stdlib
  ( getStdlib,
    stdlibName,
    stdlibContent,
    stdlibBuiltinModulePath,
    stdlibInstanceOps,
    stdlibCompilerReferencedDecls,
    isCompilerReferenced,
    stdlibReferencedIdentifiers,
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
    validDatasetTypeIdent,
    validDatasetTensorElementTypeIdent,
    differentiableTensorLogicIdent,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.Map (fromList, keys)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text.Encoding (decodeUtf8)
import Vehicle.Backend.Prelude
import Vehicle.Data.Builtin.Core.Derived (DerivedFunction (..))
import Vehicle.Data.Builtin.Core.StdlibTypeClassOp
import Vehicle.Data.Builtin.Standard.Core (Builtin (..), BuiltinFunction (..), Quantifier (..))
import Vehicle.Libraries
import Vehicle.Libraries.Core (LibraryContent)
import Vehicle.Prelude

stdlibInstanceOps :: Set Identifier
stdlibInstanceOps =
  Set.fromList $
    fmap stdlibTypeClassOpIdentifier stdlibTypeClassOps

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

-- | Every declaration of the standard library that the compiler refers to.
-- The tests check that each is declared in the module of the stdlib that its
-- identifier names, so any new reference should be added here.
stdlibReferencedIdentifiers :: [Identifier]
stdlibReferencedIdentifiers =
  Set.toList stdlibCompilerReferencedDecls
    <> fmap (logicIdentifier . BuiltinLogic) (enumerate @BuiltinDifferentiableLogicID)
    <> [ validPropertyTypeIdent,
         validInferableParameterTypeIdent,
         validNonInferableParameterTypeIdent,
         validTensorLikeTypeIdent,
         validNetworkTypeIdent,
         validNetworkIOTypeIdent,
         validNetworkFieldTypeIdent,
         validDatasetTypeIdent,
         validDatasetTensorElementTypeIdent,
         hasQuantifierIdent,
         isFiniteIdent,
         hasAddIdent,
         hasSubIdent,
         hasMulIdent,
         hasDivIdent,
         hasEqIdent,
         hasOrderIdent,
         addTCProj,
         subTCProj,
         mulTCProj,
         divTCProj,
         differentiableTensorLogicIdent
       ]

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
validPropertyTypeIdent = stdlibIdentifier StdResources "HasValidPropertyType"

validInferableParameterTypeIdent :: Identifier
validInferableParameterTypeIdent = stdlibIdentifier StdResources "HasValidInferableParameterType"

validNonInferableParameterTypeIdent :: Identifier
validNonInferableParameterTypeIdent = stdlibIdentifier StdResources "HasValidNonInferableParameterType"

validTensorLikeTypeIdent :: Identifier
validTensorLikeTypeIdent = stdlibIdentifier StdResources "HasValidTensorLikeType"

validNetworkTypeIdent :: Identifier
validNetworkTypeIdent = stdlibIdentifier StdResources "HasValidNetworkType"

validNetworkIOTypeIdent :: Identifier
validNetworkIOTypeIdent = stdlibIdentifier StdResources "HasValidNetworkIOType"

validNetworkFieldTypeIdent :: Identifier
validNetworkFieldTypeIdent = stdlibIdentifier StdResources "HasValidNetworkFieldType"

validDatasetTypeIdent :: Identifier
validDatasetTypeIdent = stdlibIdentifier StdResources "HasValidDatasetType"

validDatasetTensorElementTypeIdent :: Identifier
validDatasetTensorElementTypeIdent = stdlibIdentifier StdResources "HasValidDatasetTensorElementType"

hasQuantifierIdent :: Identifier
hasQuantifierIdent = stdlibIdentifier StdQuantifiers "HasQuantifier"

isFiniteIdent :: Identifier
isFiniteIdent = stdlibIdentifier StdQuantifiers "IsFinite"

indexIsFiniteIdent :: Identifier
indexIsFiniteIdent = stdlibIdentifier StdQuantifiers "indexIsFinite"

boolIsFiniteIdent :: Identifier
boolIsFiniteIdent = stdlibIdentifier StdQuantifiers "boolIsFinite"

hasAddIdent :: Identifier
hasAddIdent = stdlibIdentifier StdCore "HasAdd"

addTCProj :: Identifier
addTCProj = stdlibTypeClassOpIdentifier AddTC

hasSubIdent :: Identifier
hasSubIdent = stdlibIdentifier StdCore "HasSub"

subTCProj :: Identifier
subTCProj = stdlibTypeClassOpIdentifier SubTC

hasMulIdent :: Identifier
hasMulIdent = stdlibIdentifier StdCore "HasMul"

mulTCProj :: Identifier
mulTCProj = stdlibTypeClassOpIdentifier MulTC

hasDivIdent :: Identifier
hasDivIdent = stdlibIdentifier StdCore "HasDiv"

divTCProj :: Identifier
divTCProj = stdlibTypeClassOpIdentifier DivTC

differentiableTensorLogicIdent :: Identifier
differentiableTensorLogicIdent = stdlibIdentifier StdDifferentiableLogics "DifferentiableTensorLogic"

hasEqIdent :: Identifier
hasEqIdent = stdlibIdentifier StdCore "HasEq"

hasOrderIdent :: Identifier
hasOrderIdent = stdlibIdentifier StdCore "HasOrder"

isBuiltinModule :: ModulePath -> Bool
isBuiltinModule = \case
  ModulePath ("Builtins" : _) -> True
  _ -> False

stdlibName :: LibraryName
stdlibName = "std"

stdlibContent :: LibraryContent
stdlibContent =
  fromList [(stdlibModulePath m, decodeUtf8 (stdlibModuleContent m)) | m <- stdlibModules]

stdlibModuleContent :: StdlibModule -> ByteString
stdlibModuleContent = \case
  StdCore -> $(makeRelativeToProject "lib/StandardLibrary/Core.vcl" >>= embedFile)
  StdQuantifiers -> $(makeRelativeToProject "lib/StandardLibrary/Quantifiers.vcl" >>= embedFile)
  StdResources -> $(makeRelativeToProject "lib/StandardLibrary/Resources.vcl" >>= embedFile)
  StdDifferentiableLogics -> $(makeRelativeToProject "lib/StandardLibrary/DifferentiableLogics.vcl" >>= embedFile)
  StdEncodings -> $(makeRelativeToProject "lib/StandardLibrary/Encodings.vcl" >>= embedFile)

getStdlib :: (MonadIO m) => m Library
getStdlib = do
  key <- getPreciseVehicleVersion
  return $
    Library
      { libraryName = stdlibName,
        libraryVersion = key,
        libraryModules = keys stdlibContent
      }
