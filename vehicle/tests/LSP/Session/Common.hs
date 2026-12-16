module Session.Common
  ( runSessionWithDiagnostics,
    runSessionWithTimeout,
  )
where

import Control.Exception (catch, throwIO)
import Language.LSP.Protocol.Capabilities (fullLatestClientCaps)
import Language.LSP.Test
  ( Session,
    SessionConfig (..),
    SessionException,
    defaultConfig,
    runSessionWithConfig,
  )
import System.IO (hPutStrLn, stderr)

lspSessionConfig :: SessionConfig
lspSessionConfig =
  defaultConfig
    { messageTimeout = 60,
      logStdErr = False,
      logMessages = False,
      logColor = False
    }

runSessionWithDiagnostics ::
  String ->
  FilePath ->
  Session a ->
  IO a
runSessionWithDiagnostics = runSessionWithTimeout (messageTimeout lspSessionConfig)

-- | Like `runSessionWithDiagnostics`, but waits at most this many seconds for each message.
runSessionWithTimeout ::
  Int ->
  String ->
  FilePath ->
  Session a ->
  IO a
runSessionWithTimeout timeout command root session =
  runSessionWithConfig lspSessionConfig {messageTimeout = timeout} command fullLatestClientCaps root session
    `catch` \(exception :: SessionException) -> do
      hPutStrLn stderr $
        "LSP session failure: " <> show exception
      throwIO exception
