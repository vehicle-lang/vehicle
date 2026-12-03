module Vehicle.LSP.Common
  ( ParseSpecificationError,
    safeParseModule,
    safeInvokeAction,
    extractBNFCErrorPositions,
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

type ParseSpecificationError = ([Position], String)

safeInvokeAction :: (MonadReadSpecification m, MonadUnliftIO m) => m a -> m (Either ParseSpecificationError a)
safeInvokeAction action = translateErrorCall <$> (withRunInIO $ \runInIO -> try $ runInIO $ action)

safeParseModule :: (MonadReadSpecification m, MonadUnliftIO m) => FilePath -> m (Either ParseSpecificationError (ModuleText, Module))
safeParseModule filePath = do
  res <- safeInvokeAction $ do
    moduleText <- readSpecification filePath
    result <- translateErrorCall <$> (liftIO $ try $ evaluate $ parseExternalModule moduleText)
    return $ case result of
      Left e -> Left e
      Right r -> (moduleText,) <$> translateError id r
  return $ case res of
    Left e -> Left e
    Right r -> r

translateError ::
  (e -> String) ->
  Either e a ->
  Either ParseSpecificationError a
translateError toStr res =
  case res of
    Left e -> do
      let eStr = toStr e
      Left (extractBNFCErrorPositions eStr, eStr)
    Right result -> Right result

translateErrorCall ::
  Either ErrorCall a ->
  Either ParseSpecificationError a
translateErrorCall = translateError (\(ErrorCall e) -> e)

-- | The location of a BNFC error is buried in the error text by the upstream parser.
-- We try our best here to pull it back out with regex.
extractBNFCErrorPositions :: String -> [Position]
extractBNFCErrorPositions str = findPosition matches
  where
    matches :: [[String]]
    matches = str =~ posRegex

    posRegex :: String
    posRegex = "line ([0-9]+), column ([0-9]+)"

    findPosition :: [[String]] -> [Position]
    findPosition ((_ : l : c : _) : rest) = Position (read l) (read c) : findPosition rest
    findPosition (_ : rest) = findPosition rest
    findPosition [] = []
