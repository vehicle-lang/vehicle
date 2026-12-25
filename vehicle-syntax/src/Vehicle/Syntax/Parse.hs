module Vehicle.Syntax.Parse
  ( parseExternalModule,
    ExternalParseError (..),
    generatedNameErrorMessage,
    generatedNameErrorFix,
  )
where

import Control.Exception (ErrorCall (..), evaluate, try)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.List (intercalate)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Text.Regex.TDFA
import Vehicle.Syntax.External.Abs qualified as External (Module)
import Vehicle.Syntax.External.Layout as External (resolveLayout)
import Vehicle.Syntax.External.Lex as External (Posn (..), Tok (..), Token (..), tokenLineCol, tokenPosn, tokenText, pattern TS)
import Vehicle.Syntax.External.Par as External (myLexer, pModule)

--------------------------------------------------------------------------------
-- Parsing

data ExternalParseError = ExternalParseError
  { parseErrorMessage :: String,
    -- | A suggestion for how to fix the error.
    parseErrorFix :: Maybe String,
    -- | The positions mentioned in the error message.
    parseErrorPositions :: [(Int, Int)]
  }

parseExternalModule :: (MonadIO m) => Text -> m (Either ExternalParseError External.Module)
parseExternalModule text = case markBlocks (External.myLexer text) of
  Left err -> return $ Left err
  Right tokens -> do
    res <- liftIO $ try $ evaluate $ External.pModule $ resolveExternalLayout tokens
    return $ case res of
      Left (ErrorCall err) -> Left $ explainGeneratedName tokens $ mkParseError err
      Right (Left err) -> Left $ explainGeneratedName tokens $ mkParseError err
      Right (Right mo) -> Right mo

resolveExternalLayout :: [External.Token] -> [External.Token]
resolveExternalLayout = External.resolveLayout True . splitQuantifierSeparators

-- | The location(s) of the error are buried in the error text by the upstream parser.
-- We try our best here to pull it back out with regex.
-- We also remove the first instance of "at line N, column M" to avoid printing the
-- location twice downstream.
mkParseError :: String -> ExternalParseError
mkParseError str =
  ExternalParseError
    { parseErrorMessage = provenanceRemoved,
      parseErrorFix = Nothing,
      parseErrorPositions = findPositions posMatches
    }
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

-- | The grammar only allows names that contain an apostrophe to be referred to,
-- so if the parser fails at one then it is where something is being named.
explainGeneratedName :: [External.Token] -> ExternalParseError -> ExternalParseError
explainGeneratedName tokens err =
  case [t | t <- tokens, isTokenKind GeneratedNameToken t, tokenLineCol t `elem` parseErrorPositions err] of
    [] -> err
    t : _ ->
      ExternalParseError
        { parseErrorMessage = generatedNameErrorMessage (tokenString t),
          parseErrorFix = Just generatedNameErrorFix,
          parseErrorPositions = [tokenLineCol t]
        }

generatedNameErrorMessage :: String -> String
generatedNameErrorMessage name =
  "the name '" <> name <> "' cannot be used here as it contains an apostrophe."

generatedNameErrorFix :: String
generatedNameErrorFix =
  "choose a name without one. Such names are reserved for the types that Vehicle generates for the inputs and outputs of networks."

--------------------------------------------------------------------------------
-- Blocks

-- | Finds the headers of the blocks, i.e. of declarations of the form:
--
-- > network f:
-- >   input x:
-- >     type = Real
--
-- as neither the lexer nor the layout algorithm can recognise them:
--
--   * The colon at the end of a header is replaced with the `::=` symbol, as
--     unlike the colon of a type annotation it starts a new layout block.
--
--   * The block keywords (e.g. `network`) that are not in a header are turned
--     into names, so that they can still be used as the names of variables.
--
--   * `type` is turned into a name when used as the name of an option.
--
-- As it knows where each entry of a block should start, it also checks that
-- they do so correctly, and that the old annotation syntax is not being used.
markBlocks :: [Token] -> Either ExternalParseError [Token]
markBlocks = go [] 0 0
  where
    -- The arguments are the columns of the entries of the blocks that the
    -- current token is in (innermost first), the number of brackets that are
    -- open, and the line of the previous token.
    go :: [Int] -> Int -> Int -> [Token] -> Either ExternalParseError [Token]
    go blocks depth prevLine tokens = case tokens of
      [] -> return []
      t : ts
        | Just err <- outdatedSyntaxError tokens -> Left err
        | onNewLine && tokenColumn t == 1 -> case blockHeader tokens of
            Just (header, rest) -> (header <>) <$> startBlock [] header rest
            Nothing -> continue [] (if isTokenKind BlockKeyword t then 0 else depth) t ts
        | onNewLine && depth == 0 && listToMaybe openBlocks == Just (tokenColumn t) ->
            entry openBlocks tokens
        | otherwise -> continue (if depth == 0 then openBlocks else blocks) depth t ts
        where
          onNewLine = tokenLine t > prevLine
          openBlocks = if onNewLine then dropWhile (> tokenColumn t) blocks else blocks

    continue :: [Int] -> Int -> Token -> [Token] -> Either ExternalParseError [Token]
    continue blocks depth t ts = (keywordToName t :) <$> go blocks newDepth (tokenLine t) ts
      where
        newDepth
          | isOpenBracket t = depth + 1
          | isCloseBracket t = max 0 (depth - 1)
          | otherwise = depth

    -- The tokens after the header of a block. The block has no entries if the
    -- next token is not indented further than the block containing it.
    startBlock :: [Int] -> [Token] -> [Token] -> Either ExternalParseError [Token]
    startBlock blocks header = \case
      t : ts
        | tokenColumn t > fromMaybe 1 (listToMaybe blocks) -> entry (tokenColumn t : blocks) (t : ts)
      ts -> go blocks 0 (maximum (0 : fmap tokenLine header)) ts

    -- The tokens at the start of an entry of a block.
    entry :: [Int] -> [Token] -> Either ExternalParseError [Token]
    entry blocks tokens = case tokens of
      t : ts
        | Just (header, rest) <- blockHeader tokens -> (header <>) <$> startBlock blocks header rest
        | t2 : _ <- ts, isSymbol "=" t2 || isTokenKind Colon t2 -> continue blocks 0 (entryName t) ts
        | otherwise ->
            Left $
              ExternalParseError
                { parseErrorMessage = "expected an entry of the form 'name = value' or 'name : type' but found '" <> tokenString t <> "'.",
                  parseErrorFix = Just "either give the name of the entry or, if this is a continuation of the previous line, indent it further.",
                  parseErrorPositions = [tokenLineCol t]
                }
      [] -> return []

    entryName :: Token -> Token
    entryName t
      | isTokenKind TypeKeyword t = toName t
      | otherwise = t

-- | If the tokens start with the header of a block then returns the tokens of
-- the header, with the colon at the end replaced, and the remaining tokens.
blockHeader :: [Token] -> Maybe ([Token], [Token])
blockHeader tokens = case span (isTokenKind BlockKeyword) tokens of
  (keywords@(_ : _), name : ts)
    -- The parser gives the error if the name is one that cannot be declared.
    | isTokenKind NameToken name || isTokenKind GeneratedNameToken name -> finish keywords name <$> binders 0 ts
    -- The name of the declaration may itself be a keyword, e.g. `network input:`.
    | _ : _ <- init keywords,
      isTokenKind Colon name ->
        finish (init keywords) (last keywords) <$> binders 0 (name : ts)
  _ -> Nothing
  where
    finish keywords name (binderTokens, rest) = (keywords <> (keywordToName name : binderTokens), rest)

    binders :: Int -> [Token] -> Maybe ([Token], [Token])
    binders depth = \case
      [] -> Nothing
      t : ts
        | tokenColumn t == 1 -> Nothing
        | isOpenBracket t -> add t <$> binders (depth + 1) ts
        | isCloseBracket t -> if depth == 0 then Nothing else add t <$> binders (depth - 1) ts
        | depth > 0 -> add t <$> binders depth ts
        | isTokenKind Colon t -> Just ([PT (tokenPosn t) blockSymbol], ts)
        | isTokenKind NameToken t || isTokenKind GeneratedNameToken t || isTokenKind BlockKeyword t -> add t <$> binders depth ts
        | otherwise -> Nothing

    add t (ts, rest) = (keywordToName t : ts, rest)

    blockSymbol :: Tok
    blockSymbol = lexSymbol "::="

-- | Explains how to update a declaration that uses the syntax that blocks
-- replaced, i.e. `@network f : ...` and `record R where { ... }`.
outdatedSyntaxError :: [Token] -> Maybe ExternalParseError
outdatedSyntaxError = \case
  t : ts -> case t of
    PT _ (T_TokAnnotation annotation) -> case annotation of
      "@instance" -> Nothing
      "@network" -> replaced t (block "network f" ["input x:", "  type = ...", "output y:", "  type = ..."])
      "@dataset" -> replaced t (block "dataset d" ["type = ..."])
      "@parameter" -> replaced t (block "parameter p" ["type = ..."])
      "@property" -> replaced t (block "property p" ["type = ...", "definition = ..."])
      "@tensor" -> replaced t (block "tensor record R" ["field : ..."])
      "@typeclass" -> replaced t (block "typeclass record R" ["field : ..."])
      _ -> Just $ mkError t ("unknown annotation '" <> tokenString t <> "'.") "the only supported annotation is '@instance'."
    _
      | tokenString t == "record",
        isTokenKind BlockKeyword t,
        tokenColumn t == 1,
        Nothing <- blockHeader (t : ts),
        whereTok : openTok : _ <- dropWhile (not . isWhere) (takeWhile ((> 1) . tokenColumn) ts),
        isOpenBracket openTok ->
          Just $
            mkError
              whereTok
              "the fields of records are no longer declared using 'where { ... }'."
              ("instead use the syntax:\n" <> block "record R" ["field : ..."])
    _ -> Nothing
  [] -> Nothing
  where
    isWhere t = tokenString t == "where"

    replaced t new =
      Just $ mkError t ("the annotation '" <> tokenString t <> "' is no longer supported.") ("instead use the syntax:\n" <> new)

    block header entries = unlines' $ ("  " <> header <> ":") : fmap ("    " <>) entries

    unlines' = intercalate "\n"

    mkError t message fix =
      ExternalParseError
        { parseErrorMessage = message,
          parseErrorFix = Just fix,
          parseErrorPositions = [tokenLineCol t]
        }

--------------------------------------------------------------------------------
-- Tokens

-- | The kinds of token that are treated specially before parsing.
data TokenKind
  = NameToken
  | GeneratedNameToken
  | BlockKeyword
  | TypeKeyword
  | Colon
  deriving stock (Eq)

tokenKind :: Token -> Maybe TokenKind
tokenKind = \case
  PT _ T_Name {} -> Just NameToken
  PT _ T_GeneratedName {} -> Just GeneratedNameToken
  PT _ T_TokBlockKeyword {} -> Just BlockKeyword
  PT _ T_TokTypeDef {} -> Just TypeKeyword
  PT _ T_TokElemOf {} -> Just Colon
  _ -> Nothing

isTokenKind :: TokenKind -> Token -> Bool
isTokenKind kind t = tokenKind t == Just kind

toName :: Token -> Token
toName t = PT (tokenPosn t) (T_Name (External.tokenText t))

keywordToName :: Token -> Token
keywordToName t
  | isTokenKind BlockKeyword t = toName t
  | otherwise = t

tokenString :: Token -> String
tokenString = Text.unpack . External.tokenText

tokenLine, tokenColumn :: Token -> Int
tokenLine = fst . tokenLineCol
tokenColumn = snd . tokenLineCol

isSymbol :: Text -> Token -> Bool
isSymbol s = \case
  PT _ (TS s' _) -> s == s'
  _ -> False

isOpenBracket, isCloseBracket :: Token -> Bool
isOpenBracket t = any (`isSymbol` t) ["(", "{", "{{"]
isCloseBracket t = any (`isSymbol` t) [")", "}", "}}"]

-- | The token of a symbol, obtained from the lexer so that it has the correct
-- internal identifier.
lexSymbol :: Text -> Tok
lexSymbol symbol = case External.myLexer symbol of
  [PT _ tok] -> tok
  _ -> error $ "Unable to lex '" <> Text.unpack symbol <> "'"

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
        | isTokenKind NameToken t -> t : binders depth ts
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

    isFieldAccess = \case
      PT _ T_FieldAccess {} -> True
      _ -> False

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

    dotSymbol :: Tok
    dotSymbol = lexSymbol "."
