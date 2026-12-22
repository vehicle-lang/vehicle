module Vehicle.Data.AST.Name where

import Control.DeepSeq (NFData)
import Data.Aeson (FromJSON (..), ToJSON (..), ToJSONKey, genericToJSON)
import Data.Char (isLower)
import Data.Hashable (Hashable)
import Data.List (intercalate, sortOn)
import Data.List.Split (splitOn)
import Data.Maybe (mapMaybe)
import Data.Serialize (Serialize)
import Data.Serialize.Text ()
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..), concatWith, dot, surround)
import Text.EditDistance (defaultEditCosts, levenshteinDistance)
import Vehicle.Prelude.Misc (jsonOptions)

--------------------------------------------------------------------------------
-- Definition

type Name = Text

-- | A set of declarations in the specification.
type DeclarationNames = [Name]

--------------------------------------------------------------------------------
-- Module system

newtype ModulePath = ModulePath
  { path :: [String]
  }
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (NFData, Hashable, Serialize)

instance Pretty ModulePath where
  pretty (ModulePath path) = concatWith (surround dot) (fmap pretty path)

instance Show ModulePath where
  show (ModulePath path) = intercalate "." path

instance ToJSON ModulePath where
  toJSON = toJSON . show

instance FromJSON ModulePath where
  parseJSON value = readModulePath <$> parseJSON value

readModulePath :: String -> ModulePath
readModulePath s = ModulePath $ splitOn "." s

--------------------------------------------------------------------------------
-- Identifiers

data Identifier = Identifier
  { modulePath :: ModulePath,
    identifierName :: Name
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData, Hashable, FromJSON, ToJSONKey, Serialize)

instance ToJSON Identifier where
  -- The same as `jsonOptions`, which cannot be imported here without creating
  -- an import cycle.
  toJSON = genericToJSON jsonOptions

instance Pretty Identifier where
  pretty (Identifier m s) = pretty m <> dot <> pretty s

class HasIdentifier a where
  identifierOf :: a -> Identifier

instance HasIdentifier Identifier where
  identifierOf = id

userModulePath :: ModulePath
userModulePath = ModulePath ["User"]

-- | The modules of the standard library. Each is in the file
-- `lib/StandardLibrary/<name>.vcl`, and every user module imports all of them implicitly.
data StdlibModule
  = -- | The type-classes that the surface syntax is desugared into, other than
    -- the quantifiers.
    StdCore
  | -- | Finite types and quantifiers.
    StdQuantifiers
  | -- | The constraints on the types of resources, e.g. networks and datasets.
    StdResources
  | -- | Differentiable logics.
    StdDifferentiableLogics
  | -- | Encodings of values as tensors of reals.
    StdEncodings
  deriving stock (Eq, Ord, Show, Enum, Bounded)

stdlibModulePath :: StdlibModule -> ModulePath
stdlibModulePath m = ModulePath ["StandardLibrary", name]
  where
    name = case m of
      StdCore -> "Core"
      StdQuantifiers -> "Quantifiers"
      StdResources -> "Resources"
      StdDifferentiableLogics -> "DifferentiableLogics"
      StdEncodings -> "Encodings"

stdlibModules :: [StdlibModule]
stdlibModules = [minBound .. maxBound]

stdlibIdentifier :: StdlibModule -> Name -> Identifier
stdlibIdentifier m = Identifier (stdlibModulePath m)

isStdlibModulePath :: ModulePath -> Bool
isStdlibModulePath path = path `elem` fmap stdlibModulePath stdlibModules

isStdlibIdent :: Identifier -> Bool
isStdlibIdent ident = isStdlibModulePath (modulePath ident)

-- | The path of the module of the identifiers that the compiler makes up for
-- its own purposes, e.g. for printing, which refer to no declaration.
internalModulePath :: ModulePath
internalModulePath = ModulePath ["<internal>"]

internalIdentifier :: Name -> Identifier
internalIdentifier = Identifier internalModulePath

-- | Whether the object was written by the user, i.e. it is in either the
-- specification itself or one of the user's modules that it imports.
isUserCode :: (HasIdentifier a) => a -> Bool
isUserCode object = not (isStdlibIdent (identifierOf object))

-- | Whether the object is in the specification itself, rather than in one of
-- the modules it imports.
isSpecificationCode :: (HasIdentifier a) => a -> Bool
isSpecificationCode object = modulePath (identifierOf object) == userModulePath

changeName :: Identifier -> Name -> Identifier
changeName Identifier {..} newName = Identifier {identifierName = newName, ..}

--------------------------------------------------------------------------------
-- Names

class HasName a name | a -> name where
  nameOf :: a -> name

instance HasName Identifier Name where
  nameOf (Identifier _mod name) = name

instance HasName Name Name where
  nameOf = id

nameStartsWithLowerCase :: Name -> Bool
nameStartsWithLowerCase name = case Text.uncons name of
  Just (c, _) -> isLower c
  Nothing -> False

--------------------------------------------------------------------------------
-- Spelling

misspellingsSortedByLikelihood :: (HasName object Name) => object -> [object] -> [object]
misspellingsSortedByLikelihood symbol possibilities = do
  let scoredPossibilities = mapMaybe (symbol `isMisspellingOf`) possibilities
  let finalPossibilities = sortOn snd scoredPossibilities
  fmap fst finalPossibilities

isMisspellingOf :: (HasName object Name) => object -> object -> Maybe (object, Int)
isMisspellingOf symbol possibility = do
  let fieldName = Text.unpack $ nameOf symbol
  let distance = levenshteinDistance defaultEditCosts fieldName (Text.unpack $ nameOf possibility)
  if distance <= length fieldName `div` 2
    then Just (possibility, distance)
    else Nothing
