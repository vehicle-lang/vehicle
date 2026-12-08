module Vehicle.Syntax.Parse
  ( parseExternalModule,
    ExternalParseError,
  )
where

import Control.Exception (ErrorCall (..), evaluate, try)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Text (Text)
import Text.Regex.TDFA
import Vehicle.Syntax.External.Abs qualified as External (Module)
import Vehicle.Syntax.External.Layout as External (resolveLayout)
import Vehicle.Syntax.External.Lex as External (Token)
import Vehicle.Syntax.External.Par as External (myLexer, pModule)

--------------------------------------------------------------------------------
-- Parsing

type ExternalParser a = [External.Token] -> Either String a

type ExternalParseError =
  ( String, -- Error message
    [(Int, Int)] -- Positions mentioned in the error message
  )

parseExternalModule :: (MonadIO m) => Text -> m (Either ExternalParseError External.Module)
parseExternalModule text = do
  res <- liftIO $ try $ evaluate $ runExternalParser True External.pModule text
  return $ case res of
    Left (ErrorCall err) -> Left $ mkParseError err
    Right (Left err) -> Left $ mkParseError err
    Right (Right mo) -> Right mo

runExternalParser :: Bool -> ExternalParser a -> Text -> Either String a
runExternalParser topLevel p t = p (runExternalLexer topLevel t)

runExternalLexer :: Bool -> Text -> [External.Token]
runExternalLexer topLevel = External.resolveLayout topLevel . External.myLexer

{-
parseExternalExpr :: Text -> Either String External.Expr
parseExternalExpr = runExternalParser False External.pExpr
-}

-- | The location(s) of the error are buried in the error text by the upstream parser.
-- We try our best here to pull it back out with regex.
mkParseError :: String -> ExternalParseError
mkParseError str = (str, findPositions matches)
  where
    matches :: [[String]]
    matches = str =~ posRegex

    posRegex :: String
    posRegex = "line ([0-9]+), column ([0-9]+)"

    findPositions :: [[String]] -> [(Int, Int)]
    findPositions ((_ : l : c : _) : rest) = ((read l), (read c)) : findPositions rest
    findPositions (_ : rest) = findPositions rest
    findPositions [] = []
