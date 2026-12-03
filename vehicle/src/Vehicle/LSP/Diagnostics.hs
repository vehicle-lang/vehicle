module Vehicle.LSP.Diagnostics
  ( generateDiagnostics,
  )
where

import Control.Monad.IO.Unlift (MonadUnliftIO)
import Data.List.NonEmpty qualified as NonEmpty
import Language.LSP.Protocol.Types
  ( Diagnostic (..),
    DiagnosticSeverity (..),
    NormalizedUri,
    UInt,
    fromNormalizedUri,
    uriToFilePath,
  )
import Language.LSP.Protocol.Types qualified as Lsp
  ( Position (..),
    Range (..),
  )
import Vehicle.Compile.Error
import Vehicle.Compile.Print.Error
import Vehicle.Data.AST.Provenance
import Vehicle.LSP.Common
import Vehicle.Prelude (userModulePath)
import Vehicle.Prelude.Logging (runSilentLoggerT)
import Vehicle.Prelude.Prettyprinter
import Vehicle.TypeCheck (loadUserSpecification)
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification)

generateDiagnostics :: (MonadReadSpecification m, MonadUnliftIO m) => NormalizedUri -> m [Diagnostic]
generateDiagnostics uri = do
  case maybeFilePath of
    Nothing ->
      return
        [ errorDiagnostic $
            formatError $
              ParseError
                (userModulePath, "unknown")
                (RawParseError $ "invalid file path: " ++ show uri)
        ]
    Just filePath -> do
      parseResult <- safeInvokeAction filePath $ do
        runSilentLoggerT $
          logCompileErrors $
            loadUserSpecification filePath
      case parseResult of
        Left err -> return [diagnosticFromParseError err]
        Right (typeCheckResult, _warnings) -> do
          -- TODO: Also return warnings as diagnostics
          -- (Can't do that currently because they do not carry provenance)
          case typeCheckResult of
            Left errs -> return $ NonEmpty.toList $ fmap (errorDiagnostic . formatError) errs
            Right _ -> return []
  where
    maybeFilePath = uriToFilePath $ fromNormalizedUri uri

    diagnosticFromParseError :: ParseSpecificationError -> Diagnostic
    diagnosticFromParseError (p, err) = mkDiagnostic p err

    errorDiagnostic :: VehicleError -> Diagnostic
    errorDiagnostic err = mkDiagnostic prov err
      where
        prov = case provenance err of
          Just p -> Just p
          Nothing -> extractBNFCErrorProvenance mempty (show $ pretty $ problem err)

    mkDiagnostic :: (Pretty a) => Maybe Provenance -> a -> Diagnostic
    mkDiagnostic p err =
      Diagnostic
        { _range = maybe defaultRange v2lRange (range <$> p),
          _severity = Just DiagnosticSeverity_Error,
          _code = Nothing,
          _codeDescription = Nothing,
          _source = Nothing,
          _message = layoutAsText $ pretty err,
          _tags = Nothing,
          _relatedInformation = Nothing,
          _data_ = Nothing
        }

    v2lRange :: Range -> Lsp.Range
    v2lRange r = Lsp.Range (v2lPosition $ start r) (v2lPosition $ end r)

    v2lPosition :: Position -> Lsp.Position
    v2lPosition p = Lsp.Position (v2lInt $ posLine p) (v2lInt $ posColumn p)

    -- LSP uses 0-based indexing for lines and columns while our Position uses 1-based indexing.
    v2lInt :: Int -> UInt
    v2lInt = subtract 1 . fromIntegral

    defaultRange :: Lsp.Range
    defaultRange = Lsp.Range (Lsp.Position 0 0) (Lsp.Position 0 0)
