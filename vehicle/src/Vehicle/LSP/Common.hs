module Vehicle.LSP.Common
  ( ParseSpecificationError,
    safeParseSpecification,
    safeParseSpecificationFromText,
  )
where

import Control.Exception
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.IO.Unlift (MonadUnliftIO (..))
import Data.Text (Text)
import Data.Text qualified as T
import Text.Regex.TDFA
import Vehicle.Prelude
import Vehicle.Syntax.External.Abs (Module)
import Vehicle.Syntax.Parse (parseExternalModule)
import Vehicle.Verify.Specification.IO.Read

type ParseSpecificationError = ([Position], String)

safeParseSpecification :: (MonadReadSpecification m, MonadUnliftIO m) => FilePath -> m (Either ParseSpecificationError Module)
safeParseSpecification filePath = do
  -- Ensure we run `readSpecification` in `m` (not in `IO`) so it reads from the VFS
  readResult <- withRunInIO $ \runInIO -> try $ runInIO $ readSpecification filePath
  case readResult of
    Left (ReadSpecificationException e) -> return $ Left ([], T.unpack e)
    Right moduleText -> safeParseSpecificationFromText moduleText

safeParseSpecificationFromText :: (MonadIO m) => Text -> m (Either ParseSpecificationError Module)
safeParseSpecificationFromText moduleText = do
  result <- liftIO $ try $ evaluate $ parseExternalModule moduleText
  case result of
    Left (ErrorCall e) -> return $ Left (getErrorPositions moduleText e, e)
    Right (Left e) -> return $ Left (getErrorPositions moduleText e, e)
    Right (Right modul) -> return $ Right modul

eofPosition :: Position
eofPosition = Position (-1) (-1)

calcRealEofPosition :: ModuleText -> Position -> Position
calcRealEofPosition moduleText pos
  | pos == eofPosition = realEofPosition
  | otherwise = pos
  where
    realEofPosition = case moduleLines of
      [] -> Position 1 1
      ls -> Position (length ls) (T.length $ last ls)

    moduleLines = T.lines moduleText

getErrorPositions :: ModuleText -> String -> [Position]
getErrorPositions text = fmap (calcRealEofPosition text) . untokenPos

-- -- | Pretty print a position.
-- printPosn :: Posn -> String
-- printPosn (Pn _ l c) = "line " ++ show l ++ ", column " ++ show c
unprintPosn :: String -> [Position]
unprintPosn str = findPositions matches
  where
    matches :: [[String]]
    matches = str =~ posnRegex

    posnRegex :: String
    posnRegex = "line ([0-9]+), column ([0-9]+)"

    findPositions :: [[String]] -> [Position]
    findPositions ((_ : l : c : _) : rest) = Position (read l) (read c) : findPositions rest
    findPositions (_ : rest) = findPositions rest
    findPositions [] = []

-- -- | Pretty print the position of the first token in the list.
-- tokenPos :: [Token] -> String
-- tokenPos (t:_) = printPosn (tokenPosn t)
-- tokenPos []    = "end of file"
untokenPos :: String -> [Position]
untokenPos str
  | isEof = [eofPosition]
  | otherwise = unprintPosn str
  where
    eofRegex :: String
    eofRegex = "end of file"

    isEof :: Bool
    isEof = str =~ eofRegex
