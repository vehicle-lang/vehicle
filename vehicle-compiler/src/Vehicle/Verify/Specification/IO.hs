{-# LANGUAGE OverloadedStrings #-}

module Vehicle.Verify.Specification.IO
  ( writeSpecificationCacheIndex,
    writeWitnessPredicates,
    readSpecificationCacheIndex,
    writeVerificationQuery,
    writePropertyVerificationPlan,
    writeSearchCacheIndex,
    writeSearchProgram,
    writeSearchTree,
  )
where

import Control.Exception (IOException, catch, try)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Aeson (ToJSON, decode)
import Data.Aeson.Encode.Pretty (encodePretty')
import Data.ByteString.Lazy qualified as BIO
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Vehicle.Backend.LossSearch (BooleanTree (..))
import Vehicle.Backend.Prelude (writeResultToFile)
import Vehicle.Compile.Prelude
import Vehicle.Data.Code.JSON (JProg)
import Vehicle.Verify.Cache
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
  writeJSONFile "cache index" (cacheIndexFileName VerificationBackend folder)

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

--------------------------------------------------------------------------------
-- Search output

writeSearchCacheIndex ::
  (MonadLogger m, MonadStdIO m) =>
  FilePath ->
  SearchCacheIndex ->
  m ()
writeSearchCacheIndex folder =
  writeJSONFile "search index" (cacheIndexFileName SearchBackend folder)

-- | Writes the program containing the declarations that are searched for
-- every property.
writeSearchProgram ::
  (MonadLogger m, MonadStdIO m) =>
  FilePath ->
  JProg ->
  m ()
writeSearchProgram folder =
  writeJSONFile "search program" (searchProgramFileName folder)

-- | Writes the boolean tree of an individual property to its folder.
writeSearchTree ::
  (MonadLogger m, MonadStdIO m) =>
  FilePath ->
  BooleanTree ->
  m ()
writeSearchTree folder tree =
  writeJSONFile "search tree" (searchTreeFileName folder (address tree)) tree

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
  let queryFilePath = queryFileName verificationCache queryAddress
  writeResultToFile (Just queryOutputForm) (Just queryFilePath) (pretty queryText)
