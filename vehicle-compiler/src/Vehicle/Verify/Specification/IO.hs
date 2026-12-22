{-# LANGUAGE OverloadedStrings #-}

module Vehicle.Verify.Specification.IO
  ( writeSpecificationCacheIndex,
    writeWitnessPredicates,
    readSpecificationCacheIndex,
    writeVerificationQuery,
    writePropertyVerificationPlan,
    specificationCacheIndexFileName,
    witnessPredicatesFileName,
    propertyPlanFileName,
  )
where

import Control.Exception (IOException, catch, try)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Aeson (ToJSON, decode)
import Data.Aeson.Encode.Pretty (encodePretty')
import Data.ByteString.Lazy qualified as BIO
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (<.>), (</>))
import Vehicle.Backend.Prelude (writeResultToFile)
import Vehicle.Compile.Prelude
import Vehicle.Data.Code.JSON (JProg)
import Vehicle.Verify.Core
import Vehicle.Verify.QueryFormat
import Vehicle.Verify.Specification

--------------------------------------------------------------------------------
-- Verification plan output

writeSpecificationCacheIndex ::
  (MonadLogger m, MonadStdIO m) =>
  FilePath ->
  SpecificationCacheIndex ->
  m ()
writeSpecificationCacheIndex folder =
  writeJSONFile "cache index" (specificationCacheIndexFileName folder)

-- | Writes the program containing the functions that check the results of the
-- solver for each query set, and the declarations they use.
writeWitnessPredicates ::
  (MonadLogger m, MonadStdIO m) =>
  FilePath ->
  JProg ->
  m ()
writeWitnessPredicates folder =
  writeJSONFile "witness predicates" (witnessPredicatesFileName folder)

readSpecificationCacheIndex ::
  (MonadStdIO m) =>
  FilePath ->
  m SpecificationCacheIndex
readSpecificationCacheIndex cacheFile = do
  errorOrResult <-
    liftIO $
      catch
        (Right <$> BIO.readFile cacheFile)
        (\(e :: IOException) -> return $ Left e)

  case errorOrResult of
    Left err ->
      fatalError $
        "Unable to read the verification cache from file"
          <+> quotePretty cacheFile
          <> line
          <> indent 2 ("error:" <+> pretty (show err))
    Right result -> case decode result of
      Nothing ->
        fatalError $
          "Unabled to decode the verification cache from file"
            <+> quotePretty cacheFile
            <> "."
              <+> ""
      Just plan -> return plan

writePropertyVerificationPlan ::
  (MonadLogger m, MonadStdIO m) =>
  FilePath ->
  PropertyAddress ->
  PropertyVerificationPlan ->
  m ()
writePropertyVerificationPlan folder propertyAddress =
  writeJSONFile "verification plan" (propertyPlanFileName folder propertyAddress)

writeJSONFile ::
  (MonadLogger m, MonadStdIO m, ToJSON a) =>
  Doc () ->
  FilePath ->
  a ->
  m ()
writeJSONFile description file value = do
  logDebug MinDetail $ "Creating file:" <+> pretty file

  errorOr <- liftIO $ try @IOException $ do
    createDirectoryIfMissing True (takeDirectory file)
    BIO.writeFile file (encodePretty' prettyJSONConfig value)

  case errorOr of
    Left err ->
      fatalError $
        "Unable to write the"
          <+> description
          <+> "to file"
          <+> quotePretty file
          <> line
          <> indent 2 ("error:" <+> pretty (show err))
    Right () -> return ()

writeVerificationQuery ::
  (MonadLogger m, MonadIO m, MonadStdIO m) =>
  QueryFormat ->
  FilePath ->
  (QueryAddress, QueryText) ->
  m ()
writeVerificationQuery queryFormat verificationCache (queryAddress, queryText) = do
  let queryOutputForm = queryOutputFormat queryFormat
  let queryFilePath = calculateQueryFileName verificationCache queryAddress
  writeResultToFile (Just queryOutputForm) (Just queryFilePath) (pretty queryText)

specificationCacheIndexFileName :: FilePath -> FilePath
specificationCacheIndexFileName folder =
  folder
    </> ""
      <.> specificationCacheIndexFileExtension

witnessPredicatesFileName :: FilePath -> FilePath
witnessPredicatesFileName folder =
  folder
    </> ""
      <.> witnessPredicatesFileExtension

propertyPlanFileName :: FilePath -> PropertyAddress -> FilePath
propertyPlanFileName folder propertyAddress =
  calculatePropertyFolder folder propertyAddress
    </> "plan" <.> propertyVerificationPlanFileExtension
