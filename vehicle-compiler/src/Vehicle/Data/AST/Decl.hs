{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.AST.Decl where

import Control.DeepSeq (NFData)
import Data.Hashable (Hashable)
import Data.List.NonEmpty (NonEmpty)
import Data.Serialize (Serialize)
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..))
import Vehicle.Data.AST.Binder (GenericTelescope)
import Vehicle.Data.AST.Name
import Vehicle.Data.AST.Provenance
import Vehicle.Data.AST.Provenance.Traversable
import Vehicle.Data.AST.Record (GenericRecordFields)
import Vehicle.Prelude.Error (developerError)
import Vehicle.Prelude.Misc ()

--------------------------------------------------------------------------------
-- Declarations

-- | Type of top-level declarations.
data GenericDecl expr
  = -- | Postulates: abstract definitions that are assumed to exist, and
    -- which have no body.
    DefPostulate (DefPostulateInfo expr)
  | -- | Neural networks, whose implementations are supplied from outside the
    -- specification.
    DefNetwork (DefNetworkInfo expr)
  | -- | Datasets, whose contents are supplied from outside the specification.
    DefDataset (DefDatasetInfo expr)
  | -- | Parameters, whose values are supplied from outside the specification
    -- or are inferred.
    DefParameter (DefParameterInfo expr)
  | -- | Function definitions with a body
    DefFunction (DefFunctionInfo expr)
  | -- | A declaration of a new type of record
    DefRecord (DefRecordInfo expr)
  | -- | A declaration of a new enumerated type, e.g. `enum Colour = Red | Green`.
    DefEnum DefEnumInfo
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

data DefPostulateInfo expr = DefPostulateInfo
  { -- | Location in source file.
    defPostulateProvenance :: Provenance,
    -- | Name of definition.
    defPostulateIdentifier :: Identifier,
    -- | Type of the definition.
    defPostulateType :: expr
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

data DefNetworkInfo expr = DefNetworkInfo
  { -- | Location in source file.
    defNetworkProvenance :: Provenance,
    -- | Name of definition.
    defNetworkIdentifier :: Identifier,
    -- | The number of batch dimensions given in the `@network` annotation.
    defNetworkBatchDimensions :: DeclaredBatchDimensions,
    -- | How the input of the network is encoded, as given in the `@network`
    -- annotation.
    defNetworkEncoding :: Maybe (InputEncoding expr),
    -- | Type of the definition.
    defNetworkType :: expr
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

data DefDatasetInfo expr = DefDatasetInfo
  { -- | Location in source file.
    defDatasetProvenance :: Provenance,
    -- | Name of definition.
    defDatasetIdentifier :: Identifier,
    -- | Type of the definition.
    defDatasetType :: expr
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

data DefParameterInfo expr = DefParameterInfo
  { -- | Location in source file.
    defParameterProvenance :: Provenance,
    -- | Name of definition.
    defParameterIdentifier :: Identifier,
    -- | Whether the value of the parameter is inferred.
    defParameterSort :: ParameterSort,
    -- | Type of the definition.
    defParameterType :: expr
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

data DefFunctionInfo expr = DefFunctionInfo
  { -- | Location in source file.
    defFunctionProvenance :: Provenance,
    -- | Name of definition.
    defFunctionIdentifier :: Identifier,
    -- | How the function was declared.
    defFunctionSort :: DefFunctionSort,
    -- | How many arguments the function is expecting on the LHS.
    defFunctionLHSBinderCount :: LHSBinderCount,
    -- | Type of the definition.
    defFunctionType :: expr,
    -- | Body of the definition.
    defFunctionBody :: expr
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

data DefRecordInfo expr = DefRecordInfo
  { -- | Location in source file.
    defRecordProvenance :: Provenance,
    -- | Name of definition.
    defRecordIdentifier :: Identifier,
    -- | The annotation on the record, if any.
    defRecordSort :: Maybe DefRecordSort,
    -- | Type parameters.
    defRecordParameters :: GenericTelescope expr,
    -- | Fields.
    defRecordFields :: GenericRecordFields expr,
    -- | The operations derived for the record.
    defRecordOperations :: [DerivableRecordOperation]
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

data DefEnumInfo = DefEnumInfo
  { -- | Location in source file.
    defEnumProvenance :: Provenance,
    -- | Name of definition.
    defEnumIdentifier :: Identifier,
    -- | The constructors, in order.
    defEnumConstructors :: [(Provenance, Name)]
  }
  deriving stock (Show, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance HasProvenance (GenericDecl expr) where
  provenanceOf = \case
    DefPostulate info -> defPostulateProvenance info
    DefNetwork info -> defNetworkProvenance info
    DefDataset info -> defDatasetProvenance info
    DefParameter info -> defParameterProvenance info
    DefFunction info -> defFunctionProvenance info
    DefRecord info -> defRecordProvenance info
    DefEnum info -> defEnumProvenance info

instance HasIdentifier (GenericDecl expr) where
  identifierOf = \case
    DefPostulate info -> defPostulateIdentifier info
    DefNetwork info -> defNetworkIdentifier info
    DefDataset info -> defDatasetIdentifier info
    DefParameter info -> defParameterIdentifier info
    DefFunction info -> defFunctionIdentifier info
    DefRecord info -> defRecordIdentifier info
    DefEnum info -> defEnumIdentifier info

instance HasName (GenericDecl expr) Name where
  nameOf = nameOf . identifierOf

mapIdentifier ::
  (Identifier -> Identifier) ->
  GenericDecl expr ->
  GenericDecl expr
mapIdentifier f = \case
  DefPostulate info -> DefPostulate info {defPostulateIdentifier = f (defPostulateIdentifier info)}
  DefNetwork info -> DefNetwork info {defNetworkIdentifier = f (defNetworkIdentifier info)}
  DefDataset info -> DefDataset info {defDatasetIdentifier = f (defDatasetIdentifier info)}
  DefParameter info -> DefParameter info {defParameterIdentifier = f (defParameterIdentifier info)}
  DefFunction info -> DefFunction info {defFunctionIdentifier = f (defFunctionIdentifier info)}
  DefRecord info -> DefRecord info {defRecordIdentifier = f (defRecordIdentifier info)}
  DefEnum info -> DefEnum info {defEnumIdentifier = f (defEnumIdentifier info)}

isPropertyDecl :: GenericDecl expr -> Bool
isPropertyDecl = isFunctionDeclWithSort isPropertySort

isInstanceDecl :: GenericDecl expr -> Bool
isInstanceDecl = isFunctionDeclWithSort isInstanceSort

isProjectionDecl :: GenericDecl expr -> Bool
isProjectionDecl = isFunctionDeclWithSort isProjectionSort

isEnumConstructorDecl :: GenericDecl expr -> Bool
isEnumConstructorDecl = isFunctionDeclWithSort isEnumConstructorSort

isTypeClassDecl :: GenericDecl expr -> Bool
isTypeClassDecl = \case
  DefPostulate {} -> False
  DefNetwork {} -> False
  DefDataset {} -> False
  DefParameter {} -> False
  DefFunction {} -> False
  DefRecord info -> isTypeClassSort (defRecordSort info)
  DefEnum {} -> False

isEnumDecl :: GenericDecl expr -> Bool
isEnumDecl = \case
  DefPostulate {} -> False
  DefNetwork {} -> False
  DefDataset {} -> False
  DefParameter {} -> False
  DefFunction {} -> False
  DefRecord {} -> False
  DefEnum {} -> True

isFunctionDeclWithSort :: (DefFunctionSort -> Bool) -> GenericDecl expr -> Bool
isFunctionDeclWithSort isSort = \case
  DefPostulate {} -> False
  DefNetwork {} -> False
  DefDataset {} -> False
  DefParameter {} -> False
  DefFunction info -> isSort (defFunctionSort info)
  DefRecord {} -> False
  DefEnum {} -> False

getRecordFieldsFromDecl :: GenericDecl expr -> GenericRecordFields expr
getRecordFieldsFromDecl = \case
  DefRecord info -> defRecordFields info
  _ -> developerError "Record declaration is not of expected format."

--------------------------------------------------------------------------------
-- Resources

type DeclaredBatchDimensions = Maybe Int

-- | How the input of a network is encoded as tensors of reals, as given by
-- the `encode` option of the `@network` annotation. An encoder of a type `t`
-- also encodes tensors of `t` element-wise. Each encoder is an expression,
-- which is checked as part of the declaration of the network.
data InputEncoding expr
  = -- | The encoder of the whole input, e.g. `@network(encode = oneHot)`.
    EncodeInput expr
  | -- | The encoders of some of the fields of a multi-modal input, e.g.
    -- `@network(encode = {colour = oneHot})`. The other fields are not
    -- encoded.
    EncodeFields (NonEmpty (Name, expr))
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

data ParameterSort
  = Inferable
  | NonInferable
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Serialize, Hashable, ProvenanceTraversable)

instance Pretty ParameterSort where
  pretty = \case
    Inferable -> "(infer=True)"
    NonInferable -> ""

isInferable :: ParameterSort -> Bool
isInferable = \case
  Inferable -> True
  NonInferable -> False

-- | Whether the declaration is of a resource supplied from outside the
-- specification (including parameters whose values can be inferred).
isExternalResourceDecl :: GenericDecl expr -> Bool
isExternalResourceDecl = \case
  DefPostulate {} -> False
  DefNetwork {} -> True
  DefDataset {} -> True
  DefParameter {} -> True
  DefFunction {} -> False
  DefRecord {} -> False
  DefEnum {} -> False

--------------------------------------------------------------------------------
-- DefFunction

-- | How many arguments the function declaration is expecting
-- on the LHS.
--
-- e.g.
--   f : Nat -> Nat -> Nat
--   f x = \y -> x + y
--
-- should have a value of 1.
type LHSBinderCount = Int

-- | Possible declaration modes for the `DefFunction` node.
data DefFunctionSort
  = -- | The function was declared using `type ... = ...` syntax
    TypeDecl
  | -- | The function was declared as a standard function
    FunctionDecl (Maybe FunctionDeclAnnotation)
  | -- | The function was generated as a projection from a record
    ProjectionDecl
  | -- | The function was generated as a constructor of an enum
    EnumConstructorDecl
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

incrLHSBinderCount :: Int -> DefFunctionInfo expr -> DefFunctionInfo expr
incrLHSBinderCount amount info =
  info {defFunctionLHSBinderCount = defFunctionLHSBinderCount info + amount}

-- | The priority of the candidate when trying to find a default.
-- Instances with lower priority will be used as a default in
-- preference to higher priorities.
type InstancePriority = Int

-- | Possible annotations for ordinatary functions.
data FunctionDeclAnnotation
  = -- | The function was annotated with @property
    AnnProperty
  | -- | The function was annotated with @instance..
    AnnInstance (Maybe InstancePriority)
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance Pretty FunctionDeclAnnotation where
  pretty = \case
    AnnProperty -> "@property"
    AnnInstance {} -> "@instance"

isTypeSynonymSort :: DefFunctionSort -> Bool
isTypeSynonymSort = \case
  TypeDecl -> True
  FunctionDecl {} -> False
  ProjectionDecl -> False
  EnumConstructorDecl -> False

isPropertySort :: DefFunctionSort -> Bool
isPropertySort = \case
  TypeDecl -> False
  FunctionDecl ann -> case ann of
    Just AnnProperty -> True
    Just AnnInstance {} -> False
    Nothing -> False
  ProjectionDecl -> False
  EnumConstructorDecl -> False

isInstanceSort :: DefFunctionSort -> Bool
isInstanceSort = \case
  TypeDecl -> False
  FunctionDecl ann -> case ann of
    Just AnnProperty -> False
    Just AnnInstance {} -> True
    Nothing -> False
  ProjectionDecl -> False
  EnumConstructorDecl -> False

isProjectionSort :: DefFunctionSort -> Bool
isProjectionSort = \case
  TypeDecl -> False
  FunctionDecl {} -> False
  ProjectionDecl -> True
  EnumConstructorDecl -> False

isEnumConstructorSort :: DefFunctionSort -> Bool
isEnumConstructorSort = \case
  TypeDecl -> False
  FunctionDecl {} -> False
  ProjectionDecl -> False
  EnumConstructorDecl -> True

--------------------------------------------------------------------------------
-- DefRecord

-- | Possible annotations for records.
data DefRecordSort
  = -- | The record definition was annotated with @record
    AnnTensor
  | -- | The record definition was annotated with @typeclass
    AnnTypeClass
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance Pretty DefRecordSort where
  pretty = \case
    AnnTensor -> "@tensor"
    AnnTypeClass -> "@typeclass"

isTensorRecordSort :: Maybe DefRecordSort -> Bool
isTensorRecordSort = \case
  Just AnnTensor -> True
  Just AnnTypeClass -> False
  Nothing -> False

isTypeClassSort :: Maybe DefRecordSort -> Bool
isTypeClassSort = \case
  Just AnnTensor -> False
  Just AnnTypeClass -> True
  Nothing -> False

--------------------------------------------------------------------------------
-- Supports operation

data DerivableRecordOperation
  = Addition
  | Multiplication
  deriving stock (Show, Eq, Ord, Bounded, Enum, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance Pretty DerivableRecordOperation where
  pretty = pretty . show

--------------------------------------------------------------------------------
-- Type synonyms

type DeclProvenance = (Identifier, Provenance)

instance HasName DeclProvenance Name where
  nameOf = nameOf . fst

declProvenanceOf :: GenericDecl expr -> DeclProvenance
declProvenanceOf decl = (identifierOf decl, provenanceOf decl)
