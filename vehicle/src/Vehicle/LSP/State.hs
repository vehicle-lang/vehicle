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
import Control.Monad (forever, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.SortedList (SortedList, toSortedList)
import Data.Text (unpack)
import GHC.Conc (forkIO)
import Language.LSP.Protocol.Types
import Language.LSP.Server
import Vehicle.Compile.Error (FrontendError (..), ParseError (..), VehicleError, provenances)
import Vehicle.Compile.Prelude (ModulePath, MonadStdIO, Prog, userModulePath)
import Vehicle.Compile.Print.Error
import Vehicle.Data.AST.Provenance qualified as P
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.LSP.Config (Config)
import Vehicle.Prelude.Error
import Vehicle.Prelude.Logging (runSilentLoggerT)
import Vehicle.Prelude.Prettyprinter
import Vehicle.TypeCheck (TypeCheckOptions (..), typeCheckUserProg)
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification)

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

data ServerState = ServerState
  { sourceFiles :: Map NormalizedUri FileState,
    availableModules :: Map ModulePath FilePath
  }

initialServerState :: (MonadIO m) => m ServerState
initialServerState = do
  return $
    ServerState
      { sourceFiles = mempty,
        availableModules = mempty
      }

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

data FileState = FileState
  { fileVersion :: FileVersion,
    fileResult :: Maybe (Either FrontendError (Prog Builtin))
  }

fileUpdated ::
  (MonadIO m) =>
  Server ->
  FileVersion ->
  NormalizedUri ->
  m ()
fileUpdated Server {..} ver uri =
  liftIO $ atomically $ do
    modifyTVar' stateRef $ \serverState@ServerState {..} -> do
      let newFileState =
            FileState
              { fileVersion = ver,
                fileResult = Nothing
              }
      serverState
        { sourceFiles = Map.insert uri newFileState sourceFiles
        }

    writeTQueue jobQueue (Job ver uri)

----------
-- Jobs --
----------

data Job = Job FileVersion NormalizedUri

type JobQueue = TQueue Job

lspTypeCheck :: (MonadReadSpecification m, MonadStdIO m) => NormalizedUri -> m (Either FrontendError (Prog Builtin))
lspTypeCheck uri = do
  case maybeFilePath of
    Nothing ->
      pure $
        Left $
          ParseError
            (userModulePath, "") -- TODO: what can we do if the LSP is handed a bad file path?
            (RawParseError ("invalid file path! " <> unpack (getUri rawUri)))
    Just filePath -> do
      (result, _warnings) <-
        runSilentLoggerT
          ( logCompileError
              ( typeCheckUserProg
                  TypeCheckOptions
                    { specification = filePath,
                      secondaryTypeSystem = Nothing, -- TODO: run all type systems
                      declarationsToCompile = []
                    }
              )
          )
      pure result
  where
    rawUri = fromNormalizedUri uri
    maybeFilePath = uriToFilePath rawUri

jobWorker :: (MonadReadSpecification m, MonadStdIO m) => Server -> m ()
jobWorker (Server stateVar jobQueue resultQueue) = forever $ do
  Job version uri <- liftIO $ atomically $ readTQueue jobQueue

  result <- lspTypeCheck uri

  liftIO $ atomically $ do
    oldState@ServerState {..} <- readTVar stateVar
    oldFileState <- case Map.lookup uri sourceFiles of
      Nothing -> developerError "Missing file"
      Just oldFileState -> return oldFileState

    when (fileVersion oldFileState == version) $ do
      let newFileState =
            oldFileState
              { fileResult = Just result
              }
      writeTVar stateVar $
        oldState
          { sourceFiles = Map.insert uri newFileState sourceFiles
          }

      writeTQueue resultQueue $
        Result
          { version = version,
            uri = uri,
            typeError = either (Just . formatError) (const Nothing) result
          }

-------------
-- Results --
-------------

data Result = Result
  { version :: Int32,
    uri :: NormalizedUri,
    typeError :: Maybe VehicleError
  }

type ResultQueue = TQueue Result

resultWorker :: (MonadLsp Config m) => ResultQueue -> m ()
resultWorker resultQueue = forever $ do
  Result {..} <- liftIO $ atomically $ readTQueue resultQueue

  publishDiagnostics
    100
    uri
    (Just version)
    [(Nothing, maybe [] (\err -> errorDiagnostics err) typeError)]

errorDiagnostics :: VehicleError -> SortedList Diagnostic
errorDiagnostics err =
  if length provs > 0
    then toSortedList $ map diagnosticFromRange (map P.range provs)
    else [diagnosticFromRange defaultRange]
  where
    defaultRange = P.Range (P.Position 1 1) (P.Position 1 2)

    diagnosticFromRange range =
      Diagnostic
        { _range = v2lRange range,
          _severity = Just DiagnosticSeverity_Error,
          _code = Nothing,
          _codeDescription = Nothing,
          _source = Nothing,
          _message = layoutAsText $ pretty err,
          _tags = Nothing,
          _relatedInformation = Nothing,
          _data_ = Nothing
        }

    provs = provenances err

    v2lRange :: P.Range -> Range
    v2lRange r = Range (v2lPosition $ P.start r) (v2lPosition $ P.end r)

    v2lPosition :: P.Position -> Position
    v2lPosition p = Position (v2lInt $ P.posLine p) (v2lInt $ P.posColumn p)

    -- LSP uses 0-based indexing for lines and columns while our Position uses 1-based indexing.
    v2lInt :: Int -> UInt
    v2lInt = subtract 1 . fromIntegral
