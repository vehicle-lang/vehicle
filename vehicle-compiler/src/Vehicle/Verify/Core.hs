{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Vehicle.Verify.Core where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON, ToJSON (..), genericToJSON)
import Data.Bifunctor (first)
import Data.List (intercalate)
import Data.Text (Text, unpack)
import GHC.Generics (Generic)
import Prettyprinter (brackets)
import Vehicle.Compile.Resource
import Vehicle.Data.Assertion (InequalityRelation (..), Relation (..))
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Tensor (HasShape (..), TensorIndices, TensorShape)
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Meta-network

data NetworkContextInfo = NetworkContextInfo
  { networkFilepath :: FilePath,
    networkType :: NetworkType TensorShape
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, FromJSON)

instance ToJSON NetworkContextInfo where
  toJSON = genericToJSON jsonOptions

-- | A list of neural networks used in a given query.
-- The last `int` refers to the number of times it is applied.
type MetaNetwork = [(Name, NetworkContextInfo, Int)]

inputShape :: NetworkContextInfo -> IOModality TensorShape
inputShape = fmap shapeOf . networkInputType . networkType

-- | The representation of the network's input, without its element type.
inputRepresentation :: NetworkContextInfo -> IOModality (TensorRepresentation () TensorShape)
inputRepresentation = fmap (first (const ())) . networkInputType . networkType

-- | The representation of the network's output, without its element type.
outputRepresentation :: NetworkContextInfo -> IOModality (TensorRepresentation () TensorShape)
outputRepresentation = fmap (first (const ())) . networkOutputType . networkType

--------------------------------------------------------------------------------
-- Queries misc

type QueryText = Text

-- | A variable used in a query.
-- In a one-to-one correspondence with `NetworkIOElementVariable`
type QueryVariable = Name

--------------------------------------------------------------------------------
-- Property addresses

-- | A name of a property in the specification.
type PropertyName = Name

-- | A unique identifier for every individual property that needs to be verified.
-- Not simply an identifier, as we need to identifier sub-properties in tensors of
-- properties.
data PropertyAddress = PropertyAddress
  { propertyName :: PropertyName,
    propertyIndices :: TensorIndices
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, FromJSON)

instance ToJSON PropertyAddress where
  toJSON = genericToJSON jsonOptions

-- | Written as in the selectors parsed by @vehicle_lang/common/_selection.py@,
-- e.g. @p[0,1]@.
instance Pretty PropertyAddress where
  pretty (PropertyAddress name indices) = case reverse indices of
    [] -> pretty name
    outermostFirst -> pretty name <> brackets (concatWith (\a b -> a <> "," <> b) (fmap pretty outermostFirst))

-- | The prefix used for all names generated for the property, e.g. the folder
-- in the verification cache that holds its files.
calculatePropertyFilePrefix :: PropertyAddress -> FilePath
calculatePropertyFilePrefix (PropertyAddress propertyName indices) =
  intercalate "-" (unpack propertyName : fmap show (reverse indices))

--------------------------------------------------------------------------------
-- Addresses

-- | The number of an individual query within a `Property` when traversed
-- depth-first.
type QueryID = Int

data QueryAddress = QueryAddress
  { property :: PropertyAddress,
    queryID :: QueryID
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData, FromJSON)

instance ToJSON QueryAddress where
  toJSON = genericToJSON jsonOptions

instance Pretty QueryAddress where
  pretty (QueryAddress property queryID) = pretty property <> ":" <> pretty queryID

--------------------------------------------------------------------------------
-- Queries

data QueryRelation
  = EqRel
  | LeRel
  | LtRel
  | GeRel
  | GtRel
  deriving stock (Show, Eq, Ord)

instance Pretty QueryRelation where
  pretty = \case
    EqRel -> pretty Eq
    LeRel -> pretty Le
    LtRel -> pretty Lt
    GeRel -> pretty Ge
    GtRel -> pretty Gt

relationToQueryRelation :: Relation -> QueryRelation
relationToQueryRelation = \case
  OEq -> EqRel
  OLt -> LtRel
  OLe -> LeRel

inequalityToQueryRelation :: InequalityRelation -> QueryRelation
inequalityToQueryRelation = \case
  Strict -> LtRel
  NonStrict -> LeRel

flipQueryRel :: QueryRelation -> QueryRelation
flipQueryRel = \case
  EqRel -> EqRel
  LeRel -> GeRel
  LtRel -> GtRel
  GeRel -> LeRel
  GtRel -> GtRel
