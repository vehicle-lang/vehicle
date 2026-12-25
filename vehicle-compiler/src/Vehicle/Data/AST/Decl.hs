{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.AST.Decl where

import Control.DeepSeq (NFData)
import Data.Hashable (Hashable)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty (toList)
import Data.Serialize (Serialize)
import Data.Set (Set)
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..), (<+>))
import Vehicle.Data.AST.Binder
import Vehicle.Data.AST.Name
import Vehicle.Data.AST.Provenance
import Vehicle.Data.AST.Provenance.Traversable
import Vehicle.Data.AST.Record (GenericRecordFields, traverseRecordFields)
import Vehicle.Data.AST.Relevance (Relevance (..))
import Vehicle.Data.AST.Visibility (Visibility (..))
import Vehicle.Prelude.Error (developerError)
import Vehicle.Prelude.Misc (InputOrOutput (..))

--------------------------------------------------------------------------------
-- Declarations
--------------------------------------------------------------------------------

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

-- | Traverses the expressions in a declaration. Unlike `traverse`, the first
-- argument is used to go beneath each of the type parameters that an expression
-- is in the scope of, e.g. by adding them to the context.
traverseDeclUnderBinders ::
  (Monad m) =>
  (forall a. GenericBinder expr2 -> m a -> m a) ->
  (expr1 -> m expr2) ->
  GenericDecl expr1 ->
  m (GenericDecl expr2)
traverseDeclUnderBinders underBinder f = \case
  DefPostulate info -> DefPostulate <$> traverse f info
  DefNetwork info -> do
    (parameters, (inputs, output)) <-
      traverseTelescope underBinder f (defNetworkTypeParameters info) $
        (,) <$> traverse (traverse f) (defNetworkInputs info) <*> traverse f (defNetworkOutput info)
    return $ DefNetwork info {defNetworkTypeParameters = parameters, defNetworkInputs = inputs, defNetworkOutput = output}
  DefDataset info -> DefDataset <$> traverse f info
  DefParameter info -> DefParameter <$> traverse f info
  DefFunction info -> DefFunction <$> traverse f info
  DefRecord info -> do
    (parameters, fields) <-
      traverseTelescope underBinder f (defRecordParameters info) $
        traverseRecordFields f (defRecordFields info)
    return $ DefRecord info {defRecordParameters = parameters, defRecordFields = fields}
  DefEnum info -> return $ DefEnum info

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
  DefRecord info -> isTypeClass info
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

getRecordFieldsFromDecl :: GenericDecl expr -> GenericRecordFields expr
getRecordFieldsFromDecl = \case
  DefRecord info -> defRecordFields info
  _ -> developerError "Record declaration is not of expected format."

--------------------------------------------------------------------------------
-- Postulates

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

--------------------------------------------------------------------------------
-- Networks

data DefNetworkInfo expr = DefNetworkInfo
  { -- | Location in source file.
    defNetworkProvenance :: Provenance,
    -- | Name of definition.
    defNetworkIdentifier :: Identifier,
    -- | The number of batch dimensions that the network was declared to have.
    defNetworkBatchDimensions :: DeclaredBatchDimensions,
    -- | Type parameters, which are in scope in the inputs and output. The user
    -- cannot declare any, but some of the type subsystems add them, e.g. for the
    -- gradients of the inputs.
    defNetworkTypeParameters :: GenericTelescope expr,
    -- | The inputs, which are not in scope in each other or in the output. There
    -- is exactly one until the loss backends split it up (see
    -- `Vehicle.Backend.Loss.NetworkCalls`), as if the user declares several then
    -- they are the fields of a generated record.
    defNetworkInputs :: NonEmpty (NetworkPort expr),
    -- | The output. If the user declares several then they are also the fields of
    -- a generated record.
    defNetworkOutput :: NetworkPort expr
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

type DeclaredBatchDimensions = Maybe Int

-- | An input or output of a network.
data NetworkPort expr = NetworkPort
  { -- | The type that the specification sees.
    portType :: expr,
    -- | How values of that type are converted to or from the tensors of reals
    -- that the network operates on, if they are not such tensors themselves.
    portCoding :: Maybe (Coding expr)
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

-- | The functions that convert the values of an input or output of a network, as
-- given by the `encode` options of the inputs. An encoder of a type `t`
-- also encodes tensors of `t` element-wise. Each is an expression,
-- which is checked as part of the declaration of the network.
data Coding expr
  = -- | The function for the whole value, e.g. `encode = oneHot`.
    WholeCoding expr
  | -- | The functions for some of the fields of a multi-modal value, e.g.
    -- `encode = {colour = oneHot}`. The other fields are not converted.
    FieldCodings (NonEmpty (Name, expr))
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

-- | The identifier of the record type that is generated for the inputs (or
-- outputs) of a network if several are declared. Users cannot write names
-- containing apostrophes in declarations, so a type with this identifier is
-- always the generated one.
networkPortIdentifier :: Identifier -> InputOrOutput -> Identifier
networkPortIdentifier networkIdent io =
  Identifier
    (modulePath networkIdent)
    (networkPortName (nameOf networkIdent) io)

-- | The name of `networkPortIdentifier`, given the name of the network.
networkPortName :: Name -> InputOrOutput -> Name
networkPortName networkName io = case io of
  Input -> networkName <> "'Input"
  Output -> networkName <> "'Output"

uncodedPort :: expr -> NetworkPort expr
uncodedPort typ = NetworkPort {portType = typ, portCoding = Nothing}

networkPorts :: DefNetworkInfo expr -> NonEmpty (NetworkPort expr)
networkPorts info = defNetworkInputs info <> (defNetworkOutput info :| [])

-- | The only input of a network. Must not be used once the loss backends have
-- split up the inputs.
singleNetworkInput :: DefNetworkInfo expr -> NetworkPort expr
singleNetworkInput info = case defNetworkInputs info of
  input :| [] -> input
  _ -> developerError $ "Network" <+> pretty (defNetworkIdentifier info) <+> "unexpectedly has several inputs"

-- | Builds the type of a network, i.e. a function from its inputs to its output
-- that is generalised over its type parameters.
buildNetworkType ::
  (HasProvenance expr) =>
  -- | Constructs a function type.
  (Provenance -> GenericBinder expr -> expr -> expr) ->
  -- | Moves an expression beneath the provided number of additional binders.
  (Int -> expr -> expr) ->
  DefNetworkInfo expr ->
  expr
buildNetworkType mkPi liftUnder info =
  foldr (mkPi p) functionType (defNetworkTypeParameters info)
  where
    p = defNetworkProvenance info
    inputTypes = fmap portType (defNetworkInputs info)
    outputType = portType (defNetworkOutput info)
    functionProv = fillInProvenance (p :| provenanceOf outputType : fmap provenanceOf (NonEmpty.toList inputTypes))

    functionType =
      foldr
        (\(i, typ) -> mkPi functionProv (Binder (BinderDisplayForm OnlyType False) Explicit Relevant (liftUnder i typ)))
        (liftUnder (length inputTypes) outputType)
        (zip [0 ..] (NonEmpty.toList inputTypes))

--------------------------------------------------------------------------------
-- Datasets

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

--------------------------------------------------------------------------------
-- Parameters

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

--------------------------------------------------------------------------------
-- Functions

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

-- | The possible kinds of functions with a special meaning.
data FunctionDeclAnnotation
  = -- | The function was declared as a `property`
    AnnProperty
  | -- | The function was annotated with `@instance`
    AnnInstance (Maybe InstancePriority)
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance Pretty FunctionDeclAnnotation where
  pretty = \case
    AnnProperty -> "property"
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
-- Records

data DefRecordInfo expr = DefRecordInfo
  { -- | Location in source file.
    defRecordProvenance :: Provenance,
    -- | Name of definition.
    defRecordIdentifier :: Identifier,
    -- | The special kind of the record, if any.
    defRecordSort :: Maybe DefRecordSort,
    -- | Type parameters.
    defRecordParameters :: GenericTelescope expr,
    -- | Fields.
    defRecordFields :: GenericRecordFields expr,
    -- | The operations derived for the record.
    defRecordOperations :: Set DerivableRecordOperation
  }
  deriving stock (Show, Functor, Foldable, Traversable, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

isTensorRecord :: DefRecordInfo expr -> Bool
isTensorRecord info = case defRecordSort info of
  Just AnnTensor -> True
  _ -> False

isTypeClass :: DefRecordInfo expr -> Bool
isTypeClass info = case defRecordSort info of
  Just AnnTypeClass -> True
  _ -> False

-- | The possible kinds of records with a special meaning.
data DefRecordSort
  = -- | The record was declared as a `tensor record`
    AnnTensor
  | -- | The record was declared as a `typeclass record`
    AnnTypeClass
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance Pretty DefRecordSort where
  pretty = \case
    AnnTensor -> "tensor"
    AnnTypeClass -> "typeclass"

data DerivableRecordOperation
  = Addition
  | Multiplication
  deriving stock (Show, Eq, Ord, Bounded, Enum, Generic)
  deriving anyclass (NFData, Serialize, ProvenanceTraversable)

instance Pretty DerivableRecordOperation where
  pretty = pretty . show

--------------------------------------------------------------------------------
-- Enums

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

--------------------------------------------------------------------------------
-- Resources

data ParameterSort
  = Inferable
  | NonInferable
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Serialize, Hashable, ProvenanceTraversable)

instance Pretty ParameterSort where
  pretty = \case
    Inferable -> "inferable"
    NonInferable -> ""

isInferable :: ParameterSort -> Bool
isInferable = \case
  Inferable -> True
  NonInferable -> False

--------------------------------------------------------------------------------
-- Type synonyms

type DeclProvenance = (Identifier, Provenance)

instance HasName DeclProvenance Name where
  nameOf = nameOf . fst

declProvenanceOf :: GenericDecl expr -> DeclProvenance
declProvenanceOf decl = (identifierOf decl, provenanceOf decl)
