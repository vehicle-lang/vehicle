module Vehicle.LSP.Tokens
  ( collectTokens,
    LspErrorMessage,
  )
where

import Control.Lens ((^.))
import Data.List
import Language.LSP.Protocol.Lens
import Language.LSP.Protocol.Types as Lsp
  ( SemanticTokenAbsolute (..),
    SemanticTokens,
    defaultSemanticTokensLegend,
    makeSemanticTokens,
  )
import Vehicle.LSP.State (MonadVehicleLsp)
import Vehicle.LSP.Tokens.Comments (collectCommentsTokens)
import Vehicle.LSP.Tokens.Common (LspErrorMessage)
import Vehicle.LSP.Tokens.Semantic (collectSemanticTokens)
import Vehicle.LSP.Tokens.Syntax (collectSyntaxTokens)

--------------------------------------------------------------------------------
-- API

collectTokens ::
  (MonadVehicleLsp m) =>
  FilePath ->
  m (Either LspErrorMessage Lsp.SemanticTokens)
collectTokens filePath = do
  commentsToks <- collectCommentsTokens filePath
  maybeSyntaxToks <- collectSyntaxTokens filePath
  case maybeSyntaxToks of
    Nothing ->
      return $ makeLspSemanticTokens commentsToks
    Just (syntaxToks, declMap) -> do
      semanticToks <- collectSemanticTokens filePath declMap
      -- Note: Put semantic tokens before syntax tokens so if they overlap, the former takes precedence.
      return $ makeLspSemanticTokens (semanticToks ++ syntaxToks ++ commentsToks)
  where
    makeLspSemanticTokens :: [Lsp.SemanticTokenAbsolute] -> Either LspErrorMessage Lsp.SemanticTokens
    makeLspSemanticTokens tokens = do
      let sortedTokens = sortOn (\t -> (t ^. line, t ^. startChar)) tokens
      makeSemanticTokens defaultSemanticTokensLegend sortedTokens
