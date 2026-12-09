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
import Control.Monad.IO.Unlift (MonadUnliftIO (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.SortedList (toSortedList)
import GHC.Conc (forkIO)
import Language.LSP.Protocol.Types
import Language.LSP.Server
import Vehicle.Compile.Prelude (MonadStdIO)
import Vehicle.LSP.Config (Config)
import Vehicle.LSP.Diagnostics
import Vehicle.Prelude.Error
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

    -- Clear diagnostics immediately
    writeTQueue resultQueue (Result ver uri [])

----------
-- Jobs --
----------

data Job = Job FileVersion NormalizedUri

type JobQueue = TQueue Job

jobWorker :: (MonadReadSpecification m, MonadUnliftIO m) => Server -> m ()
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
    diags <- generateDiagnostics uri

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
