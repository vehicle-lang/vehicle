module Vehicle.LSP.Common
  ( ParseSpecificationError,
    safeParseModule,
    safeInvokeAction,
    extractBNFCErrorProvenance,
  )
where

import Control.Exception
import Control.Monad.IO.Unlift (MonadUnliftIO (..))
import Control.Monad.Trans (liftIO)
import Text.Regex.TDFA
import Vehicle.Prelude
import Vehicle.Syntax.External.Abs (Module)
import Vehicle.Syntax.Parse (parseExternalModule)
import Vehicle.Verify.Specification.IO.Read

type ParseSpecificationError = (Maybe Provenance, String)

safeInvokeAction :: (MonadReadSpecification m, MonadUnliftIO m) => FilePath -> m a -> m (Either ParseSpecificationError a)
safeInvokeAction filePath action = translateErrorCall filePath <$> (withRunInIO $ \runInIO -> try $ runInIO $ action)

safeParseModule :: (MonadReadSpecification m, MonadUnliftIO m) => FilePath -> m (Either ParseSpecificationError (ModuleText, Module))
safeParseModule filePath = do
  res <- safeInvokeAction filePath $ do
    moduleText <- readSpecification filePath
    result <- translateErrorCall filePath <$> (liftIO $ try $ evaluate $ parseExternalModule moduleText)
    return $ case result of
      Left e -> Left e
      Right r -> (moduleText,) <$> translateError id filePath r
  return $ case res of
    Left e -> Left e
    Right r -> r

translateError ::
  (e -> String) ->
  FilePath ->
  Either e a ->
  Either ParseSpecificationError a
translateError toStr filePath res =
  case res of
    Left e -> do
      let eStr = toStr e
      Left (extractBNFCErrorProvenance filePath eStr, eStr)
    Right result -> Right result

translateErrorCall ::
  FilePath ->
  Either ErrorCall a ->
  Either ParseSpecificationError a
translateErrorCall = translateError (\(ErrorCall e) -> e)

-- | The location of a BNFC error is buried in the error text by the upstream parser.
-- We try our best here to pull it back out with regex.
extractBNFCErrorProvenance :: FilePath -> String -> Maybe Provenance
extractBNFCErrorProvenance moduleFile str = mkProv <$> findPosition matches
  where
    mkProv :: Position -> Provenance
    mkProv pos = Provenance (expandRange (0, 1) $ Range pos pos) moduleFile

    matches :: [[String]]
    matches = str =~ posRegex

    posRegex :: String
    posRegex = "line ([0-9]+), column ([0-9]+)"

    findPosition :: [[String]] -> Maybe Position
    findPosition ((_ : l : c : _) : _) = Just $ Position (read l) (read c)
    findPosition (_ : rest) = findPosition rest
    findPosition [] = Nothing
