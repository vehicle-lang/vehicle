module Vehicle.LSP.SemanticTokens
  ( collectTokens,
    LspErrorMessage,
  )
where

import Colog.Core (LogAction, Severity (..), WithSeverity (..), (<&))
import Control.Lens ((^.))
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Language.LSP.Protocol.Lens
import Language.LSP.Protocol.Types as Lsp
  ( SemanticTokenAbsolute (..),
    SemanticTokens,
    defaultSemanticTokensLegend,
    makeSemanticTokens,
  )
import Vehicle.Compile.Print.Error (FormattableError (..))
import Vehicle.LSP.SemanticTokens.Comments (collectCommentsTokens)
import Vehicle.LSP.SemanticTokens.Common (LspErrorMessage)
import Vehicle.LSP.SemanticTokens.Semantic (collectSemanticTokens)
import Vehicle.LSP.SemanticTokens.Syntax (collectSyntaxTokens)
import Vehicle.LSP.State (MonadVehicleLsp)
import Vehicle.Prelude.Prettyprinter (Pretty (..), layoutAsText)

--------------------------------------------------------------------------------
-- API

collectTokens ::
  (MonadVehicleLsp m) =>
  LogAction m (WithSeverity Text) ->
  FilePath ->
  m (Either LspErrorMessage Lsp.SemanticTokens)
collectTokens logger filePath = do
  commentsToks <- catMaybes <$> collectCommentsTokens filePath

  errorOrSyntaxToks <- collectSyntaxTokens filePath

  case errorOrSyntaxToks of
    Left err -> do
      logger <& (layoutAsText $ pretty err) `WithSeverity` Warning
      return $ makeLspSemanticTokens commentsToks
    Right (syntaxToks, declMap, allNames) -> do
      errorOrSemanticToks <- collectSemanticTokens filePath declMap allNames

      case errorOrSemanticToks of
        Left (err :| _errs) -> do
          -- TODO: log all errors
          logger <& (layoutAsText $ pretty $ formatError err) `WithSeverity` Warning
          return $ makeLspSemanticTokens (syntaxToks ++ commentsToks)
        Right toks ->
          -- Note: Put semantic tokens before syntax tokens so if they overlap, the former takes precedence.
          return $ makeLspSemanticTokens (toks ++ syntaxToks ++ commentsToks)
  where
    makeLspSemanticTokens :: [Lsp.SemanticTokenAbsolute] -> Either LspErrorMessage Lsp.SemanticTokens
    makeLspSemanticTokens tokens = do
      let sortedTokens = sortOn (\t -> (t ^. line, t ^. startChar)) tokens
      makeSemanticTokens defaultSemanticTokensLegend sortedTokens
