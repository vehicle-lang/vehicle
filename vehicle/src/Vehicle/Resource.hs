{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Resource where

import Control.Exception (IOException, catch, try)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson (FromJSON, ToJSON (..), genericToJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Digest.Pure.SHA (sha256, showDigest)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import System.Directory (makeAbsolute)
import Vehicle.Data.AST.Decl (DefAbstractSort (..))
import Vehicle.Prelude (Name, jsonOptions)
import Vehicle.Prelude.IO (MonadStdIO, fatalError)
import Vehicle.Prelude.Prettyprinter

--------------------------------------------------------------------------------
-- The different types of resources supported

data ExternalResource
  = Network
  | Dataset
  | Parameter
  deriving stock (Eq, Show, Generic)

instance ToJSON ExternalResource where
  toJSON = genericToJSON jsonOptions

instance Pretty ExternalResource where
  pretty = \case
    Network -> "network"
    Dataset -> "dataset"
    Parameter -> "parameter"

-- | The type of resource introduced by an abstract declaration, if any.
resourceTypeOf :: DefAbstractSort -> Maybe ExternalResource
resourceTypeOf = \case
  NetworkDef -> Just Network
  DatasetDef -> Just Dataset
  ParameterDef {} -> Just Parameter
  BuiltinDef -> Nothing

supportedFileFormats :: ExternalResource -> [String]
supportedFileFormats Network = [".onnx"]
supportedFileFormats Dataset = [".idx"]
supportedFileFormats Parameter = []

--------------------------------------------------------------------------------
-- Resource locations

type SpecificationLocation = FilePath

type NetworkLocations = Map Name FilePath

type DatasetLocations = Map Name FilePath

type ParameterValues = Map Name String

data Resources = Resources
  { specification :: SpecificationLocation,
    networks :: NetworkLocations,
    datasets :: DatasetLocations,
    parameters :: ParameterValues
  }

deleteResource :: ExternalResource -> Name -> Resources -> Resources
deleteResource resourceType name Resources {..} = case resourceType of
  Network -> Resources {networks = Map.delete name networks, ..}
  Dataset -> Resources {datasets = Map.delete name datasets, ..}
  Parameter -> Resources {parameters = Map.delete name parameters, ..}

instance Pretty Resources where
  pretty Resources {..} =
    vsep
      ( [ "specification:" <+> pretty specification,
          "networks" <> lineIndent (prettyMap pretty pretty networks),
          "datasets" <> lineIndent (prettyMap pretty pretty datasets),
          "parameters" <> lineIndent (prettyMap pretty pretty parameters)
        ] ::
          [Doc ann]
      )

--------------------------------------------------------------------------------
-- Resource summaries

data ResourceIntegrityInfo = ResourceIntegrityInfo
  { name :: Text,
    filePath :: FilePath,
    fileHash :: Text
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON)

instance ToJSON ResourceIntegrityInfo where
  toJSON = genericToJSON jsonOptions

instance Pretty ResourceIntegrityInfo where
  pretty ResourceIntegrityInfo {..} =
    pretty name <+> parens (pretty filePath)

data ResourcesIntegrityInfo = ResourcesIntegrityInfo
  { specificationSummary :: ResourceIntegrityInfo,
    networkSummaries :: [ResourceIntegrityInfo],
    datasetSummaries :: [ResourceIntegrityInfo],
    parameterSummaries :: ParameterValues
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON)

instance ToJSON ResourcesIntegrityInfo where
  toJSON = genericToJSON jsonOptions

data ResourceIntegrityError
  = MissingResources (NonEmpty ResourceIntegrityInfo)
  | AlteredResources (NonEmpty ResourceIntegrityInfo)
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)

instance Pretty ResourceIntegrityError where
  pretty = \case
    MissingResources missingResources ->
      "The following resources cannot not be found:"
        <> line
        <> line
        <> indent 2 (vsep (fmap pretty missingResources))
        <> line
        <> line
        <> "To fix this problem, either move the missing files back to the"
          <+> locations
          <+> "above or use Vehicle to re-compile the specification with the new"
          <+> locations
        <> "."
      where
        locations = "location" <> if length missingResources == 1 then "" else "s"
    AlteredResources alteredResources ->
      "The following resources have been altered since verification was last run:"
        <> line
        <> line
        <> indent 2 (vsep (fmap pretty alteredResources))
        <> line
        <> line
        <> "To fix this problem, use Vehicle to re-verify the specification."

--------------------------------------------------------------------------------
-- Hashing

-- | Computes the SHA-256 hash of the contents of a file as a lowercase
-- hexadecimal string.
hashFileContents :: ByteString -> Text
hashFileContents = Text.pack . showDigest . sha256 . LazyByteString.fromStrict

mkResourceIntegrityInfo :: (MonadIO m) => Name -> FilePath -> ByteString -> m ResourceIntegrityInfo
mkResourceIntegrityInfo name filePath contents = do
  absFilePath <- liftIO $ makeAbsolute filePath
  return $
    ResourceIntegrityInfo
      { name = name,
        filePath = absFilePath,
        fileHash = hashFileContents contents
      }

generateResourceIntegrityInfo :: (MonadStdIO m) => (Name, FilePath) -> m ResourceIntegrityInfo
generateResourceIntegrityInfo (name, filePath) = do
  errorOrContents <-
    liftIO $
      try @IOException
        (ByteString.readFile filePath)

  case errorOrContents of
    Left err -> do
      fatalError $
        "Error occured while reading"
          <+> quotePretty filePath
          <> ":"
          <> line
          <> indent 2 (pretty (show err))
    Right contents -> mkResourceIntegrityInfo name filePath contents

-- | Generates the integrity information for a set of resources. The
-- integrity information for the networks and datasets is expected to have
-- been generated at the point at which they were read in during compilation
-- so that the files are only read once.
generateResourcesIntegrityInfo ::
  (MonadStdIO m) =>
  SpecificationLocation ->
  [ResourceIntegrityInfo] ->
  [ResourceIntegrityInfo] ->
  ParameterValues ->
  m ResourcesIntegrityInfo
generateResourcesIntegrityInfo specification networkSummaries datasetSummaries parameters = do
  specificationSummary <- generateResourceIntegrityInfo ("specification", specification)
  return $
    ResourcesIntegrityInfo
      { specificationSummary = specificationSummary,
        networkSummaries = networkSummaries,
        datasetSummaries = datasetSummaries,
        parameterSummaries = parameters
      }

data ResourceIntegrityStatus
  = ResourceUnchanged
  | ResourceAltered
  | ResourceMissing

checkResourceIntegrity :: (MonadIO m) => ResourceIntegrityInfo -> m ResourceIntegrityStatus
checkResourceIntegrity ResourceIntegrityInfo {..} = do
  maybeNewHash <-
    liftIO $
      catch @IOException
        (Just . hashFileContents <$> ByteString.readFile filePath)
        (const $ return Nothing)

  return $ case maybeNewHash of
    Nothing -> ResourceMissing
    Just newFileHash
      | fileHash /= newFileHash -> ResourceAltered
      | otherwise -> ResourceUnchanged

checkResourcesIntegrity ::
  (MonadIO m) =>
  [ResourceIntegrityInfo] ->
  m ([ResourceIntegrityInfo], [ResourceIntegrityInfo])
checkResourcesIntegrity = \case
  [] -> return ([], [])
  (r : rs) -> do
    (missing, altered) <- checkResourcesIntegrity rs
    resourceStatus <- liftIO (checkResourceIntegrity r)
    return $ case resourceStatus of
      ResourceUnchanged -> (missing, altered)
      ResourceAltered -> (missing, r : altered)
      ResourceMissing -> (r : missing, altered)

checkIntegrityOfResources ::
  (MonadIO m) =>
  ResourcesIntegrityInfo ->
  m (Maybe ResourceIntegrityError)
checkIntegrityOfResources ResourcesIntegrityInfo {..} = do
  let resourceSummaries = specificationSummary : networkSummaries <> datasetSummaries
  (missingResources, alteredResources) <- checkResourcesIntegrity resourceSummaries
  case (missingResources, alteredResources) of
    (x : xs, _) -> return $ Just $ MissingResources (x :| xs)
    (_, x : xs) -> return $ Just $ AlteredResources (x :| xs)
    _ -> return Nothing

reparseResources :: ResourcesIntegrityInfo -> Resources
reparseResources ResourcesIntegrityInfo {..} = do
  Resources
    { specification = filePath specificationSummary,
      networks = reparseResourceType networkSummaries,
      datasets = reparseResourceType datasetSummaries,
      parameters = parameterSummaries
    }

reparseResourceType :: [ResourceIntegrityInfo] -> Map Name String
reparseResourceType = foldr (\info -> Map.insert (name info) (filePath info)) mempty
