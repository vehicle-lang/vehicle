module Vehicle.LSP.SemanticTokens.Common
  ( AllNames,
    DeclHeadMap,
    IntermediateSemTok,
    LspErrorMessage,
    TokenClass,
    mkTokPure,
  )
where

import Data.Map (Map)
import Data.Text (Text)
import Language.LSP.Protocol.Types as Lsp
  ( SemanticTokenAbsolute (..),
    SemanticTokenModifiers,
    SemanticTokenTypes (..),
  )
import Vehicle.Prelude
  ( Position (..),
    Provenance (Provenance),
    Range (..),
  )

-- | Inherited from `Language.LSP.Protocol.Types.SemanticTokens.makeSemanticTokens`,
-- type-aliased for readability.
type LspErrorMessage = Text

type IntermediateSemTok = Maybe Lsp.SemanticTokenAbsolute

type TokenClass = (Lsp.SemanticTokenTypes, [Lsp.SemanticTokenModifiers])

-- | Map of decl head symbols to the provenance(s) of the symbol in the decl definition
-- Workaround for the fact that functions whose type and body are defined separately
-- lose the provenance of the second instance of the head symbol:
--
--   foo : Nat
--   foo = 42
--
-- After elaboration, we only keep the provenance of the first `foo`, not the second.
type DeclHeadMap = Map Text [Provenance]

-- | All names to be populated by semantic pass, as identified by the syntax pass.
-- Used as a filter to avoid generating tokens for compiler-inserted tokens.
-- Note: Cannot use a `Set` here because `instance Ord Provenance` is no-op defined
-- so that expression comparisons ignore provenance.
type AllNames = [(Text, Provenance)]

mkTokPure :: FilePath -> Provenance -> TokenClass -> IntermediateSemTok
mkTokPure filePath (Provenance (Range (Position sl sc) (Position _el ec)) provFilePath) (tType, modifiers)
  | filePath == provFilePath && sl > 0 && sc > 0 =
      Just $
        -- LSP expects 0-indexed lines and columns but we use 1-indexed, so subtract 1 from 'sl' and 'sc'
        -- This also means that sl <= 0 || sc <= 0 indicates an invalid location.
        Lsp.SemanticTokenAbsolute
          { _line = fromIntegral sl - 1,
            _startChar = fromIntegral sc - 1,
            _length = fromIntegral (ec - sc),
            _tokenType = tType,
            _tokenModifiers = modifiers
          }
  | otherwise = Nothing
