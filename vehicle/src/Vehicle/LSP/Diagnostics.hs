{-# LANGUAGE OverloadedStrings #-}

module Vehicle.LSP.Diagnostics
  ( generateDiagnostics,
  )
where

import Control.Exception
import Control.Monad.IO.Unlift (MonadUnliftIO (..))
import Data.List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as T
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
import Vehicle.Prelude (DeveloperError (..), userModulePath)
import Vehicle.Prelude.Prettyprinter
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification)

generateDiagnostics :: (MonadReadSpecification m, MonadUnliftIO m) => NormalizedUri -> m [Diagnostic]
generateDiagnostics uri = do
  case maybeFilePath of
    Nothing ->
      errorDiagnostics "unknown" $
        formatError $
          ParseError
            (userModulePath, "unknown")
            (RawParseError mempty $ "invalid file path: " ++ show uri)
    Just filePath -> do
      moduleResult <- safeLoadModule filePath

      -- TODO: Also return warnings as diagnostics
      -- (Can't do that currently because they do not carry provenance)
      case moduleResult of
        Left (DeveloperError err) -> mkDiagnostics [] err
        Right (result, _warnings) -> case result of
          Left errs -> concat <$> mapM (errorDiagnostics filePath . formatError) (NonEmpty.toList errs)
          Right _ -> return []
  where
    maybeFilePath = uriToFilePath $ fromNormalizedUri uri

    -- Errors in the modules that the file imports are shown at the start of
    -- the file, as their ranges refer to the other module's file.
    --
    -- TODO: This isn't a great solution, we should really show
    -- them somewhere else in a separate file!
    errorDiagnostics :: (MonadUnliftIO m) => FilePath -> VehicleError -> m [Diagnostic]
    errorDiagnostics filePath err = mkDiagnostics rs err
      where
        rs = case provenance err of
          Just p | file p == filePath -> [range p]
          _ -> []

    mkDiagnostics :: (MonadUnliftIO m, Pretty a) => [Range] -> a -> m [Diagnostic]
    mkDiagnostics [] err = singleton <$> mkDiagnostic defaultRange err
    mkDiagnostics rs err = mapM (flip mkDiagnostic err . v2lRange) rs

    mkDiagnostic :: (MonadUnliftIO m, Pretty a) => Lsp.Range -> a -> m Diagnostic
    mkDiagnostic r err = do
      errText <- safePretty "Failed to render the actual error message: " err
      return $
        Diagnostic
          { _range = r,
            _severity = Just DiagnosticSeverity_Error,
            _code = Nothing,
            _codeDescription = Nothing,
            _source = Nothing,
            _message = errText,
            _tags = Nothing,
            _relatedInformation = Nothing,
            _data_ = Nothing
          }

    safePretty :: (MonadUnliftIO m, Pretty a) => Text -> a -> m Text
    safePretty preamble x = do
      renderErrorOrText <- safeRunAction $ pure $ layoutAsText $ pretty x
      case renderErrorOrText of
        Right text -> return text
        Left (err :: SomeException) -> return $ preamble <> (T.pack $ displayException err)

    v2lRange :: Range -> Lsp.Range
    v2lRange r = Lsp.Range (v2lPosition $ start r) (v2lPosition $ end r)

    v2lPosition :: Position -> Lsp.Position
    v2lPosition p = Lsp.Position (v2lInt $ posLine p) (v2lInt $ posColumn p)

    -- LSP uses 0-based indexing for lines and columns while our Position uses 1-based indexing.
    v2lInt :: Int -> UInt
    v2lInt = subtract 1 . fromIntegral

    defaultRange :: Lsp.Range
    defaultRange = Lsp.Range (Lsp.Position 0 0) (Lsp.Position 0 0)
