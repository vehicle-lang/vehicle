module Vehicle.LSP.State
  ( Server (..),
    MonadVehicleLsp,
    newServer,
    initialiseServer,
    fileUpdated,
    FileVersion,
  )
where

import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forever, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.SortedList (toSortedList)
import Data.Text (unpack)
import GHC.Conc (forkIO)
import Language.LSP.Protocol.Types
import Language.LSP.Server
import Vehicle.Compile.Error (FrontendError (..), ParseError (..), VehicleError, provenance)
import Vehicle.Compile.Prelude (MonadStdIO, userModulePath)
import Vehicle.Compile.Print.Error
import Vehicle.Data.AST.Provenance qualified as P
import Vehicle.LSP.Config (Config)
import Vehicle.Prelude.Error
import Vehicle.Prelude.Logging (runSilentLoggerT)
import Vehicle.Prelude.Prettyprinter
import Vehicle.Syntax.Parse (parseExternalModule)
import Vehicle.TypeCheck (loadUserSpecification)
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification, readSpecification)

type MonadVehicleLsp m =
  ( MonadLsp Config m,
    MonadReadSpecification m
  )

data Server = Server
  { stateRef :: TVar ServerState,
    jobQueue :: JobQueue,
    resultQueue :: ResultQueue
  }

-----------------
-- ServerState --
-----------------

type ServerState = Map NormalizedUri FileVersion

initialServerState :: (MonadIO m) => m ServerState
initialServerState = do
  return mempty

newServer :: (MonadIO m) => m Server
newServer = do
  initialState <- initialServerState
  stateRef <- liftIO $ newTVarIO initialState
  jobQueue <- liftIO newTQueueIO
  resultQueue <- liftIO newTQueueIO
  return $ Server stateRef jobQueue resultQueue

initialiseServer :: (MonadStdIO IO) => Server -> LanguageContextEnv Config -> IO ()
initialiseServer server@Server {..} env = do
  _ <- liftIO $ forkIO $ runLspT env $ jobWorker server
  _ <- liftIO $ forkIO $ runLspT env $ resultWorker resultQueue
  return ()

type FileVersion = Int32

fileUpdated ::
  (MonadIO m) =>
  Server ->
  FileVersion ->
  NormalizedUri ->
  m ()
fileUpdated Server {..} ver uri =
  liftIO $ atomically $ do
    modifyTVar' stateRef $ \serverState ->
      Map.insert uri ver serverState

    writeTQueue jobQueue (Job ver uri)

----------
-- Jobs --
----------

data Job = Job FileVersion NormalizedUri

type JobQueue = TQueue Job

lspTypeCheck :: (MonadReadSpecification m, MonadStdIO m) => NormalizedUri -> m [Diagnostic]
lspTypeCheck uri = do
  case maybeFilePath of
    Nothing ->
      return
        [ errorDiagnostic $
            formatError $
              ParseError
                (userModulePath, "") -- TODO: what can we do if the LSP is handed a bad file path?
                (RawParseError ("invalid file path! " <> unpack (getUri rawUri)))
        ]
    Just filePath -> do
      maybePreflightError <- preflightParseCheck filePath
      case maybePreflightError of
        Just err -> return [diagnosticFromLexError err]
        Nothing -> do
          (result, _warnings) <-
            runSilentLoggerT $
              logCompileErrors $
                loadUserSpecification filePath
          case result of
            -- TODO: Also return warnings as diagnostics
            -- (Can't do that currently because they do not carry provenance)
            Left errs -> return $ NonEmpty.toList $ fmap (errorDiagnostic . formatError) errs
            Right _ -> return []
  where
    rawUri = fromNormalizedUri uri
    maybeFilePath = uriToFilePath rawUri

    diagnosticFromLexError :: String -> Diagnostic
    diagnosticFromLexError err =
      -- TODO: Ideally we would use the actual position, but it is mangled with the
      -- error string. Perhaps we could use regex to extract it?
      Diagnostic
        { _range = defaultRange,
          _severity = Just DiagnosticSeverity_Error,
          _code = Nothing,
          _codeDescription = Nothing,
          _source = Nothing,
          _message = layoutAsText $ pretty err,
          _tags = Nothing,
          _relatedInformation = Nothing,
          _data_ = Nothing
        }

preflightParseCheck :: (MonadReadSpecification m, MonadIO m) => FilePath -> m (Maybe String)
preflightParseCheck filePath = do
  -- `try` only works in `IO`, but `readSpecification` must be invoked outside of `IO`,
  -- otherwise it will try to read files from disk instead of VFS.
  moduleText <- readSpecification filePath
  result <- liftIO $ try $ evaluate $ parseExternalModule moduleText
  return $ either (\(ErrorCall e) -> Just e) (const Nothing) result

jobWorker :: (MonadReadSpecification m, MonadStdIO m) => Server -> m ()
jobWorker (Server stateVar jobQueue resultQueue) = forever $ do
  (Job jobVersion uri, beforeState) <-
    liftIO $ atomically $ do
      job <- readTQueue jobQueue
      state <- readTVar stateVar
      return (job, state)

  beforeVersion <- case Map.lookup uri beforeState of
    Nothing -> developerError "Missing file"
    Just v -> return v

  when (beforeVersion == jobVersion) $ do
    -- Type checking might take a while, so we need to check that the user hasn't
    -- changed the file in the meantime.
    diags <- lspTypeCheck uri

    liftIO $ atomically $ do
      afterState <- readTVar stateVar
      afterVersion <- case Map.lookup uri afterState of
        Nothing -> developerError "Missing file"
        Just v -> return v

      when (afterVersion == jobVersion) $ do
        writeTQueue resultQueue $
          Result
            { version = jobVersion,
              uri = uri,
              diagnostics = diags
            }

-------------
-- Results --
-------------

data Result = Result
  { version :: Int32,
    uri :: NormalizedUri,
    diagnostics :: [Diagnostic]
  }

type ResultQueue = TQueue Result

resultWorker :: (MonadLsp Config m) => ResultQueue -> m ()
resultWorker resultQueue = forever $ do
  Result {..} <- liftIO $ atomically $ readTQueue resultQueue

  publishDiagnostics
    100
    uri
    (Just version)
    [(Nothing, toSortedList diagnostics)]

errorDiagnostic :: VehicleError -> Diagnostic
errorDiagnostic err =
  Diagnostic
    { _range = maybe defaultRange v2lRange (P.range <$> provenance err),
      _severity = Just DiagnosticSeverity_Error,
      _code = Nothing,
      _codeDescription = Nothing,
      _source = Nothing,
      _message = layoutAsText $ pretty err,
      _tags = Nothing,
      _relatedInformation = Nothing,
      _data_ = Nothing
    }
  where
    v2lRange :: P.Range -> Range
    v2lRange r = Range (v2lPosition $ P.start r) (v2lPosition $ P.end r)

    v2lPosition :: P.Position -> Position
    v2lPosition p = Position (v2lInt $ P.posLine p) (v2lInt $ P.posColumn p)

    -- LSP uses 0-based indexing for lines and columns while our Position uses 1-based indexing.
    v2lInt :: Int -> UInt
    v2lInt = subtract 1 . fromIntegral

defaultRange :: Range
defaultRange = Range (Position 0 0) (Position 0 0)
