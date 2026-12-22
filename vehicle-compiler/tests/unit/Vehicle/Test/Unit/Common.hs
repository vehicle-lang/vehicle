{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Test.Unit.Common where

import Data.Text (Text)
import Data.Text.IO qualified as TextIO
import System.IO (stderr)
import Vehicle.Prelude (MonadStdIO (..))

-- | The same as the instance in the executable, which the tests do not import.
instance MonadStdIO IO where
  writeStdout :: Text -> IO ()
  writeStdout = TextIO.putStr
  writeStderr :: Text -> IO ()
  writeStderr = TextIO.hPutStr stderr
  writeStdoutLn :: Text -> IO ()
  writeStdoutLn = TextIO.putStrLn
  writeStderrLn :: Text -> IO ()
  writeStderrLn = TextIO.hPutStrLn stderr
