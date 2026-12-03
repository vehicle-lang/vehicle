module Vehicle.LSP.Common
  ( ParseSpecificationError,
    safeParseSpecification,
    safeInvokeAction,
  )
where

import Control.Exception
import Control.Monad.IO.Unlift (MonadUnliftIO (..))
import Control.Monad.Trans (liftIO)
import Vehicle.Prelude
import Vehicle.Syntax.External.Abs (Module)
import Vehicle.Syntax.Parse (parseExternalModule)
import Vehicle.Verify.Specification.IO.Read

type ParseSpecificationError = (Maybe Provenance, String)

safeInvokeAction :: (MonadReadSpecification m, MonadUnliftIO m) => FilePath -> m a -> m (Either ParseSpecificationError a)
safeInvokeAction filePath action = translateErrorCall filePath <$> (withRunInIO $ \runInIO -> try $ runInIO $ action)

safeParseSpecification :: (MonadReadSpecification m, MonadUnliftIO m) => FilePath -> m (Either ParseSpecificationError (ModuleText, Module))
safeParseSpecification filePath = do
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
