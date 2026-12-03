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
      return $
        errorDiagnostics $
          formatError $
            ParseError
              (userModulePath, "unknown")
              (RawParseError $ "invalid file path: " ++ show uri)
    Just filePath -> do
      parseResult <- safeInvokeAction $ do
        runSilentLoggerT $
          logCompileErrors $
            loadUserSpecification filePath
      case parseResult of
        Left err -> return $ diagnosticsFromParseError err
        Right (typeCheckResult, _warnings) -> do
          -- TODO: Also return warnings as diagnostics
          -- (Can't do that currently because they do not carry provenance)
          case typeCheckResult of
            Left errs -> return $ concatMap (errorDiagnostics . formatError) $ NonEmpty.toList errs
            Right _ -> return []
  where
    maybeFilePath = uriToFilePath $ fromNormalizedUri uri

    diagnosticsFromParseError :: ParseSpecificationError -> [Diagnostic]
    diagnosticsFromParseError (ps, err) = mkDiagnostics (fmap mkSingleCharRange ps) err

    mkSingleCharRange :: Position -> Range
    mkSingleCharRange pos = expandRange (0, 1) $ Range pos pos

    errorDiagnostics :: VehicleError -> [Diagnostic]
    errorDiagnostics err = mkDiagnostics rs err
      where
        rs = case provenance err of
          Just p -> [range p]
          Nothing -> fmap mkSingleCharRange $ extractBNFCErrorPositions (show $ pretty $ problem err)

    mkDiagnostics :: (Pretty a) => [Range] -> a -> [Diagnostic]
    mkDiagnostics [] err = [mkDiagnostic defaultRange err]
    mkDiagnostics rs err = fmap (flip mkDiagnostic err . v2lRange) rs

    mkDiagnostic :: (Pretty a) => Lsp.Range -> a -> Diagnostic
    mkDiagnostic r err =
      Diagnostic
        { _range = r,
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
