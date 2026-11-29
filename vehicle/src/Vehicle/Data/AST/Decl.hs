{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.AST.Decl where

import Control.DeepSeq (NFData)
import Data.Hashable (Hashable)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Serialize (Serialize)
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..))
import Vehicle.Data.AST.Binder (GenericTelescope)
import Vehicle.Data.AST.Name
import Vehicle.Data.AST.Provenance
import Vehicle.Data.AST.Record (GenericRecordFields)
import Vehicle.Prelude.Error (developerError)

--------------------------------------------------------------------------------
-- Declarations

-- | Type of top-level declarations.
data GenericDecl expr
  = -- | Abstract definitions that require no body
    DefAbstract
      DeclProvenance -- Location in source file.
      DefAbstractSort -- The sort of abstract definition.
      expr -- Type of the definition.
  | -- | Function definitions with a body
    DefFunction
      DeclProvenance -- Location in source file.
      DefFunctionSort -- List of annotations.
      expr -- Type of the definition.
      expr -- Body of the definition.
  | -- | A declaration of a new type of record
    DefRecord
      DeclProvenance -- Location in source file.
      (Maybe DefRecordSort) -- List of annotations.
      (GenericTelescope expr) -- Type parameters.
      (GenericRecordFields expr) -- Fields.
      [DerivableRecordOperation] -- Operations
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize)

instance HasProvenance (GenericDecl expr) where
  provenanceOf = \case
    DefAbstract (_, p :| _) _ _ -> p
    DefFunction (_, p :| _) _ _ _ -> p
    DefRecord (_, p :| _) _ _ _ _ -> p

instance HasIdentifier (GenericDecl expr) where
  identifierOf = \case
    DefAbstract (i, _) _ _ -> i
    DefFunction (i, _) _ _ _ -> i
    DefRecord (i, _) _ _ _ _ -> i

instance HasName (GenericDecl expr) Name where
  nameOf = nameOf . identifierOf

mapIdentifier ::
  (Identifier -> Identifier) ->
  GenericDecl expr ->
  GenericDecl expr
mapIdentifier f = \case
  DefAbstract (n, p) r t -> DefAbstract (f n, p) r t
  DefFunction (n, p) b t e -> DefFunction (f n, p) b t e
  DefRecord (n, p) b t e s -> DefRecord (f n, p) b t e s

isPropertyDecl :: GenericDecl expr -> Bool
isPropertyDecl = \case
  DefAbstract {} -> False
  DefFunction _ anns _ _ -> isAnnotatedAsProperty anns
  DefRecord {} -> False

isTypeClassDecl :: GenericDecl expr -> Bool
isTypeClassDecl = \case
  DefAbstract {} -> False
  DefFunction {} -> False
  DefRecord _ anns _ _ _ -> isAnnotatedAsTypeClass anns

isInstanceDecl :: GenericDecl expr -> Bool
isInstanceDecl = \case
  DefFunction _ (FunctionDecl _ (Just (AnnInstance {}))) _ _ -> True
  _ -> False

isProjectionDecl :: GenericDecl expr -> Bool
isProjectionDecl = \case
  DefFunction _ ProjectionDecl {} _ _ -> True
  _ -> False

isTensorCoercionDecl :: GenericDecl expr -> Bool
isTensorCoercionDecl = \case
  DefFunction _ TensorCoercionDecl {} _ _ -> True
  _ -> False

isAbstractDecl :: GenericDecl expr -> Bool
isAbstractDecl = \case
  DefAbstract {} -> True
  DefFunction {} -> False
  DefRecord {} -> False

isExternalResourceDecl :: GenericDecl expr -> Bool
isExternalResourceDecl = \case
  DefAbstract _ sort _ -> case sort of
    NetworkDef -> True
    DatasetDef -> True
    ParameterDef parameterType -> parameterType == NonInferable
    BuiltinDef {} -> False
  DefFunction {} -> False
  DefRecord {} -> False

getRecordFieldsFromDecl :: GenericDecl expr -> GenericRecordFields expr
getRecordFieldsFromDecl = \case
  DefRecord _p _sort _telescope fields _supportedOps -> fields
  _ -> developerError "Record declaration is not of expected format."

--------------------------------------------------------------------------------
-- DeclProvenance

type DeclProvenance =
  ( Identifier, -- Name of the definition
    NonEmpty Provenance -- Locations where the name is mentioned in the definition
  )

instance HasName DeclProvenance Name where
  nameOf = nameOf . fst

declProvenanceOf :: GenericDecl expr -> DeclProvenance
declProvenanceOf = \case
  DefAbstract p _ _ -> p
  DefFunction p _ _ _ -> p
  DefRecord p _ _ _ _ -> p

class HasSpecificDeclLines a where
  -- | Get the provenance of the type line of a function
  declTypeLine :: a -> Provenance

  -- | Get the provenance of the body line of a function, if the provenance is split
  declBodyLine :: a -> Provenance

instance HasSpecificDeclLines (NonEmpty Provenance) where
  declTypeLine (p :| _) = p

  declBodyLine (p :| []) = p
  declBodyLine (_ :| p : _) = p

instance HasSpecificDeclLines DeclProvenance where
  declTypeLine (_, ps) = declTypeLine ps
  declBodyLine (_, ps) = declBodyLine ps

--------------------------------------------------------------------------------
-- DefAbstract

data DefAbstractSort
  = NetworkDef
  | DatasetDef
  | ParameterDef ParameterSort
  | BuiltinDef
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, Serialize)

instance Pretty DefAbstractSort where
  pretty t =
    "@" <> case t of
      NetworkDef -> "network"
      DatasetDef -> "dataset"
      ParameterDef {} -> "parameter"
      BuiltinDef {} -> "postulate"

data ParameterSort
  = Inferable
  | NonInferable
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Serialize, Hashable)

instance Pretty ParameterSort where
  pretty = \case
    Inferable -> "(infer=True)"
    NonInferable -> ""

isInferable :: ParameterSort -> Bool
isInferable = \case
  Inferable -> True
  NonInferable -> False

isAnnotatedAsExternalResource :: DefAbstractSort -> Bool
isAnnotatedAsExternalResource = \case
  NetworkDef -> True
  DatasetDef -> True
  ParameterDef {} -> True
  BuiltinDef {} -> False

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
-- TODO: promote LHSBinderCount into the function itself, possibly creating a record to store all the data.
data DefFunctionSort
  = -- | The function was declared using `type ... = ...` syntax
    TypeDecl LHSBinderCount
  | -- | The function was declared as a standard function
    FunctionDecl LHSBinderCount (Maybe FunctionDeclAnnotation)
  | -- | The function was generated as a projection from a record
    ProjectionDecl LHSBinderCount
  | -- | The function was generated as a tensor coercion
    TensorCoercionDecl LHSBinderCount
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, Serialize)

incrLHSBinderCount :: Int -> DefFunctionSort -> DefFunctionSort
incrLHSBinderCount amount = \case
  TypeDecl count -> TypeDecl (count + amount)
  FunctionDecl count ann -> FunctionDecl (count + amount) ann
  ProjectionDecl count -> ProjectionDecl (count + amount)
  TensorCoercionDecl count -> TensorCoercionDecl (count + amount)

lhsBinderCount :: DefFunctionSort -> LHSBinderCount
lhsBinderCount = \case
  TypeDecl count -> count
  FunctionDecl count _ann -> count
  ProjectionDecl count -> count
  TensorCoercionDecl count -> count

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
  deriving anyclass (NFData, Serialize)

instance Pretty FunctionDeclAnnotation where
  pretty = \case
    AnnProperty -> "@property"
    AnnInstance {} -> "@instance"

isAnnotatedAsProperty :: DefFunctionSort -> Bool
isAnnotatedAsProperty = \case
  FunctionDecl _ (Just AnnProperty) -> True
  _ -> False

--------------------------------------------------------------------------------
-- DefRecord

-- | Possible annotations for records.
data DefRecordSort
  = -- | The record definition was annotated with @record
    AnnTensor
  | -- | The record definition was annotated with @typeclass
    AnnTypeClass
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, Serialize)

instance Pretty DefRecordSort where
  pretty = \case
    AnnTensor -> "@tensor"
    AnnTypeClass -> "@typeclass"

isAnnotatedAsTensor :: Maybe DefRecordSort -> Bool
isAnnotatedAsTensor = \case
  Just AnnTensor -> True
  _ -> False

isAnnotatedAsTypeClass :: Maybe DefRecordSort -> Bool
isAnnotatedAsTypeClass = \case
  Just AnnTypeClass -> True
  _ -> False

--------------------------------------------------------------------------------
-- Supports operation

data DerivableRecordOperation
  = Addition
  | Multiplication
  deriving stock (Show, Eq, Ord, Bounded, Enum, Generic)
  deriving anyclass (NFData, Serialize)

instance Pretty DerivableRecordOperation where
  pretty = pretty . show
