module Vehicle.Syntax.Parse
  ( parseExternalModule,
    ExternalParseError,
  )
where

import Control.Exception (ErrorCall (..), evaluate, try)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Text (Text)
import Data.Text qualified as Text
import Text.Regex.TDFA
import Vehicle.Syntax.External.Abs qualified as External (Module)
import Vehicle.Syntax.External.Layout as External (resolveLayout)
import Vehicle.Syntax.External.Lex as External (Posn (..), Tok (..), Token (..), tokenText, pattern TS)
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
runExternalLexer topLevel =
  External.resolveLayout topLevel
    . splitQuantifierSeparators
    . External.myLexer

{-
parseExternalExpr :: Text -> Either String External.Expr
parseExternalExpr = runExternalParser False External.pExpr
-}

-- | The location(s) of the error are buried in the error text by the upstream parser.
-- We try our best here to pull it back out with regex.
-- We also remove the first instance of "at line N, column M" to avoid printing the
-- location twice downstream.
mkParseError :: String -> ExternalParseError
mkParseError str = (provenanceRemoved, findPositions posMatches)
  where
    provenanceRemoved :: String
    provenanceRemoved = do
      let provenanceRemovedRegex = " at " ++ posRegex
      let (bf, _, af) = str =~ provenanceRemovedRegex :: (String, String, String)
      bf ++ af

    posMatches :: [[String]]
    posMatches = str =~ posRegex

    posRegex :: String
    posRegex = "line ([0-9]+), column ([0-9]+)"

    findPositions :: [[String]] -> [(Int, Int)]
    findPositions ((_ : l : c : _) : rest) = ((read l), (read c)) : findPositions rest
    findPositions (_ : rest) = findPositions rest
    findPositions [] = []

--------------------------------------------------------------------------------
-- Quantifier separators

-- | The lexer greedily lexes a `.` followed by a name as a single record
-- access token, so the separator in a quantifier such as `forall x .x > 0` or
-- `forall (x : Real).x > 0` would otherwise be lost. This pass splits such a
-- token back into a `.` and a name when it occurs where the separator of a
-- quantifier is expected, i.e.
--
--   * after the binders of a quantifier, outside of any brackets, as binders
--     can never be followed by a record access.
--
--   * after the container of a `forall x in xs .y` quantifier, outside of any
--     brackets, but only when it is preceded by whitespace, as otherwise it
--     may be a genuine record access on the container, e.g. `forall x in d.xs`.
splitQuantifierSeparators :: [Token] -> [Token]
splitQuantifierSeparators = go
  where
    go :: [Token] -> [Token]
    go = \case
      [] -> []
      t : ts
        | isQuantifier t -> t : binders (0 :: Int) ts
        | otherwise -> t : go ts

    -- Scanning the binders of a quantifier.
    binders depth = \case
      [] -> []
      t : ts
        | isOpenBracket t -> t : binders (depth + 1) ts
        | isCloseBracket t -> if depth == 0 then go (t : ts) else t : binders (depth - 1) ts
        | depth > 0 -> t : binders depth ts
        | isSymbol "." t -> t : go ts
        | isSymbol "in" t -> t : container (0 :: Int) t ts
        | isFieldAccess t -> splitFieldAccess t <> go ts
        | isName t -> t : binders depth ts
        | otherwise -> go (t : ts)

    -- Scanning the container of a `forall x in xs . p` quantifier.
    container depth prev = \case
      [] -> []
      t : ts
        | isOpenBracket t -> t : container (depth + 1) t ts
        | isCloseBracket t -> if depth == 0 then go (t : ts) else t : container (depth - 1) t ts
        | depth > 0 -> t : container depth t ts
        | isSymbol "." t -> t : go ts
        | isFieldAccess t && precededByWhitespace prev t -> splitFieldAccess t <> go ts
        | isQuantifier t -> go (t : ts)
        | otherwise -> t : container depth t ts

    isQuantifier = \case
      PT _ T_TokForall {} -> True
      PT _ T_TokExists {} -> True
      PT _ T_TokForeach {} -> True
      _ -> False

    isName = \case
      PT _ T_Name {} -> True
      _ -> False

    isFieldAccess = \case
      PT _ T_FieldAccess {} -> True
      _ -> False

    isSymbol s = \case
      PT _ (TS s' _) -> s == s'
      _ -> False

    isOpenBracket t = any (`isSymbol` t) ["(", "{", "{{"]
    isCloseBracket t = any (`isSymbol` t) [")", "}", "}}"]

    -- Whether there is whitespace between the two tokens.
    precededByWhitespace :: Token -> Token -> Bool
    precededByWhitespace prev t = case (prev, t) of
      (PT (Pn o1 _ _) _, PT (Pn o2 _ _) _) -> o1 + Text.length (External.tokenText prev) < o2
      _ -> True

    -- Splits `.name` into a `.` symbol and a `name`.
    splitFieldAccess :: Token -> [Token]
    splitFieldAccess = \case
      PT (Pn o l c) (T_FieldAccess s) ->
        [ PT (Pn o l c) dotSymbol,
          PT (Pn (o + 1) l (c + 1)) (T_Name (Text.drop 1 s))
        ]
      t -> [t]

    -- The `.` symbol token, obtained from the lexer so that it has the
    -- correct internal identifier.
    dotSymbol :: Tok
    dotSymbol = case External.myLexer "." of
      [PT _ tok] -> tok
      _ -> error "Unable to lex '.'"
