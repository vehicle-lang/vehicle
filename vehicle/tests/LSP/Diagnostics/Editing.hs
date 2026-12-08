{-# LANGUAGE OverloadedStrings #-}

module Diagnostics.Editing where

import Control.Lens ((^.))
import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Text qualified as T
import Language.LSP.Protocol.Lens qualified as Lsp
import Language.LSP.Protocol.Types
  ( DiagnosticSeverity (..),
    LanguageKind (LanguageKind_Custom),
    Position (..),
    Range (..),
    TextDocumentContentChangeEvent (..),
    TextDocumentContentChangePartial (..),
    TextDocumentIdentifier,
    UInt,
    pattern InL,
  )
import Language.LSP.Test (Session, changeDoc, openDoc, waitForDiagnostics)
import Session.Common (runSessionWithDiagnostics)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

test_diagnosticsEditing :: TestTree
test_diagnosticsEditing =
  testGroup
    "diagnostics while editing"
    [ testCase "recovers from parse errors" $
        withSystemTempDirectory "vehicle-lsp-test" $ \root -> do
          writeFile (root </> "test.vcl") $
            unlines
              [ "identity : {t : Type} -> t -> t",
                "identity x = x"
              ]
          runSessionWithDiagnostics "vehicle lsp" root $ do
            doc <- openDoc "test.vcl" (LanguageKind_Custom "vehicle")
            expectDiagnostics []

            -- identity : {t : Type -> t -> t
            editLine0 doc (20, 21) ""
            expectDiagnostics [(range 31 32, "Error in file 'test.vcl' at Line 1, Columns 32-33: syntax error")]

            -- identity : {t : Type) -> t -> t
            editLine0 doc (20, 20) ")"
            expectDiagnostics [(range 22 23, "Error in file 'test.vcl' at Line 1, Columns 23-24: Layout error")]

            -- identity : {t : Type} -> t -> t
            editLine0 doc (20, 21) "}"
            expectDiagnostics []

            -- identity : {t : Real} -> t -> t
            editLine0 doc (16, 20) "Real"
            expectDiagnostics
              [ (range 25 26, "Error in file 'test.vcl' at Line 1, Columns 26-27:"),
                (range 30 31, "Error in file 'test.vcl' at Line 1, Columns 31-32:")
              ]

            -- identity : {t : Type} -> t -> t
            editLine0 doc (16, 20) "Type"
            expectDiagnostics []
    ]

-- | Replace the characters between the two columns on the first line.
editLine0 :: TextDocumentIdentifier -> (UInt, UInt) -> Text -> Session ()
editLine0 doc (start, end) text =
  changeDoc doc [TextDocumentContentChangeEvent $ InL $ TextDocumentContentChangePartial (range start end) Nothing text]

range :: UInt -> UInt -> Range
range start end = Range (Position 0 start) (Position 0 end)

-- | Expect error diagnostics with these ranges, where each message starts with the given text.
--
-- After each change, the server clears the diagnostics immediately and then publishes the
-- diagnostics for the new version. Thus we skip the first notification.
expectDiagnostics :: [(Range, Text)] -> Session ()
expectDiagnostics expected = do
  cleared <- waitForDiagnostics
  actual <- waitForDiagnostics
  liftIO $ do
    assertEqual "diagnostics are cleared after a change" [] cleared
    assertEqual "diagnostic ranges" (fmap fst expected) (fmap (^. Lsp.range) actual)
    forM_ (zip expected actual) $ \((_, prefix), diagnostic) -> do
      let message = diagnostic ^. Lsp.message
      assertEqual "severity" (Just DiagnosticSeverity_Error) (diagnostic ^. Lsp.severity)
      assertBool
        ("expected message to start with " <> show prefix <> ", got " <> show message)
        (prefix `T.isPrefixOf` message)
