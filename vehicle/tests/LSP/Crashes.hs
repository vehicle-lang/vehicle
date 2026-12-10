{-# LANGUAGE OverloadedStrings #-}

-- | Inputs and sequences of messages that make the server stop working.
--
-- Each test does the action that crashes the server and then checks that the server
-- still type-checks a new document and still answers a request.
module Crashes where

import Control.Applicative.Combinators (skipManyTill)
import Control.Concurrent (threadDelay)
import Control.Lens ((^.))
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Language.LSP.Protocol.Lens qualified as Lsp
import Language.LSP.Protocol.Message (SMethod (..))
import Language.LSP.Protocol.Types
  ( Diagnostic,
    LanguageKind (LanguageKind_Custom),
    Position (..),
    Range (..),
    SemanticTokensParams (..),
    TextDocumentContentChangeEvent (..),
    TextDocumentContentChangePartial (..),
    TextDocumentContentChangeWholeDocument (..),
    TextDocumentIdentifier,
    pattern InL,
    pattern InR,
  )
import Language.LSP.Test
  ( Session,
    anyMessage,
    changeDoc,
    closeDoc,
    createDoc,
    message,
    openDoc,
    responseForId,
    sendRequest,
  )
import Session.Common (runSessionWithTimeout)
import System.Directory (createDirectory, removeFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

test_crashes :: TestTree
test_crashes =
  testGroup
    "crashes"
    [ testGroup
        "malformed input"
        [ testCase "compiler throws while it formats an unsolved type-restriction constraint" $
            withSession $ \_root -> do
              doc <- openVehicleDoc "test.vcl" typeRestrictionError
              void $ diagnosticsFor doc
              expectServerAlive,
          testCase "edit that makes the compiler throw while it formats an error" $
            withSession $ \_root -> do
              -- @network
              -- f : Real -> Real
              doc <- openVehicleDoc "test.vcl" (recordDecls <> "@network\nf : Real -> Real\n")
              -- @network
              -- f : Real [1]
              changeDoc doc [replace (lineCount recordDecls + 1) (8, 16) " [1]"]
              void $ diagnosticsFor doc
              expectServerAlive,
          testCase "natural number literal that overflows Int (diagnostics)" $
            withSession $ \_root -> do
              doc <- openVehicleDoc "test.vcl" overflowingIndex
              void $ diagnosticsFor doc
              expectServerAlive,
          testCase "natural number literal that overflows Int (semantic tokens)" $
            withSession $ \_root -> do
              doc <- openVehicleDoc "test.vcl" overflowingIndex
              semanticTokens doc
              expectServerAlive
        ],
      testGroup
        "non-terminating type checking"
        [ testCase "type checker loops on a subtraction in an Index type" $
            withSession $ \_root -> do
              doc <- openVehicleDoc "test.vcl" loopingSpec
              _ <- sendRequest SMethod_TextDocumentSemanticTokensFull (tokensParams doc)
              -- Let the server start to check the document before the user fixes the problem.
              -- The server must then give up the old check.
              liftIO $ threadDelay 2000000
              changeDoc doc [replaceAll "y : Nat\n"]
              void $ diagnosticsFor doc
              expectServerAlive,
          testCase "rational literal with a very large exponent" $
            withSession $ \_root -> do
              doc <- openVehicleDoc "test.vcl" "x : Real\nx = 1e99999999\n"
              _ <- sendRequest SMethod_TextDocumentSemanticTokensFull (tokensParams doc)
              liftIO $ threadDelay 2000000
              changeDoc doc [replaceAll "y : Nat\n"]
              void $ diagnosticsFor doc
              expectServerAlive
        ],
      testGroup
        "object files"
        [ testCase "object file cannot be written (diagnostics)" $
            withSession $ \root -> do
              liftIO $ do
                T.writeFile (root </> "test.vcl") validSpec
                createDirectory (root </> "test.vclo")
              _ <- openDoc "test.vcl" vehicleLanguage
              expectServerAlive,
          testCase "object file cannot be written (semantic tokens)" $
            withSession $ \root -> do
              liftIO $ do
                T.writeFile (root </> "test.vcl") validSpec
                createDirectory (root </> "test.vclo")
              doc <- openDoc "test.vcl" vehicleLanguage
              void $ semanticTokens doc
              expectServerAlive
        ],
      testGroup
        "sequences of messages"
        [ testCase "document is deleted and closed before it is type-checked" $
            withSession $ \root -> do
              liftIO $ T.writeFile (root </> "test.vcl") validSpec
              _ <- openVehicleDoc "busy.vcl" slowSpec
              doc <- openDoc "test.vcl" vehicleLanguage
              liftIO $ removeFile (root </> "test.vcl")
              closeDoc doc
              expectServerAlive,
          testCase "document is closed before its semantic tokens are computed" $
            withSession $ \_root -> do
              busy <- openVehicleDoc "busy.vcl" slowSpec
              doc <- openVehicleDoc "test.vcl" validSpec
              _ <- sendRequest SMethod_TextDocumentSemanticTokensFull (tokensParams busy)
              requestId <- sendRequest SMethod_TextDocumentSemanticTokensFull (tokensParams doc)
              closeDoc doc
              -- An error response is acceptable, as the document is gone.
              void $ skipManyTill anyMessage (responseForId SMethod_TextDocumentSemanticTokensFull requestId)
              expectServerAlive
        ]
    ]

--------------------------------------------------------------------------------
-- Inputs

-- | Fails to type-check, and formatting the error throws a `DeveloperError`.
typeRestrictionError :: Text
typeRestrictionError = recordDecls <> "@network\nf : Real [1]\n"

recordDecls :: Text
recordDecls =
  T.unlines
    [ "record Point where",
      " { x : Real",
      "}"
    ]

-- | The literal is 2^64 - 1, which is -1 as an `Int`. Thus the bounds check on the
-- index passes and normalisation of the type of `y` calls `!!` with a negative index.
overflowingIndex :: Text
overflowingIndex =
  T.unlines
    [ "n : Nat",
      "n = [1, 2, 3] ! 18446744073709551615",
      "y : Vector Real n",
      "y = foreach i . 0"
    ]

-- | The instance defaulting in the type checker adds the same constraint again on each pass.
loopingSpec :: Text
loopingSpec = "@parameter\nn : Nat\nx : Index (n - 1)\nx = 0\n"

validSpec :: Text
validSpec = "x : Nat\nx = 1\n"

-- | A valid specification that takes a few seconds to type-check.
slowSpec :: Text
slowSpec =
  "x : Vector Real 400\nx = [" <> T.intercalate ", " (replicate 400 "0.5") <> "]\n"

--------------------------------------------------------------------------------
-- Utilities

withSession :: (FilePath -> Session ()) -> IO ()
withSession session =
  withSystemTempDirectory "vehicle-lsp-test" $ \root ->
    runSessionWithTimeout 30 "vehicle lsp" root (session root)

vehicleLanguage :: LanguageKind
vehicleLanguage = LanguageKind_Custom "vehicle"

-- | Open a document that is not on the disk.
openVehicleDoc :: FilePath -> Text -> Session TextDocumentIdentifier
openVehicleDoc file = createDoc file vehicleLanguage

lineCount :: Text -> Int
lineCount = length . T.lines

-- | Replace the characters between the two columns on the given line.
replace :: Int -> (Int, Int) -> Text -> TextDocumentContentChangeEvent
replace line (start, end) text =
  TextDocumentContentChangeEvent $
    InL $
      TextDocumentContentChangePartial (Range (pos start) (pos end)) Nothing text
  where
    pos column = Position (fromIntegral line) (fromIntegral column)

replaceAll :: Text -> TextDocumentContentChangeEvent
replaceAll = TextDocumentContentChangeEvent . InR . TextDocumentContentChangeWholeDocument

tokensParams :: TextDocumentIdentifier -> SemanticTokensParams
tokensParams = SemanticTokensParams Nothing Nothing

-- | Request the semantic tokens and wait for any response, including an error response.
semanticTokens :: TextDocumentIdentifier -> Session ()
semanticTokens doc = do
  requestId <- sendRequest SMethod_TextDocumentSemanticTokensFull (tokensParams doc)
  void $ skipManyTill anyMessage (responseForId SMethod_TextDocumentSemanticTokensFull requestId)

-- | Wait for a non-empty set of diagnostics for the document.
diagnosticsFor :: TextDocumentIdentifier -> Session [Diagnostic]
diagnosticsFor doc = do
  notification <- skipManyTill anyMessage (message SMethod_TextDocumentPublishDiagnostics)
  let diagnosticParams = notification ^. Lsp.params
  if diagnosticParams ^. Lsp.uri == doc ^. Lsp.uri && not (null (diagnosticParams ^. Lsp.diagnostics))
    then pure $ diagnosticParams ^. Lsp.diagnostics
    else diagnosticsFor doc

-- | Check that the server still publishes diagnostics for a new document and
-- still answers a semantic tokens request.
expectServerAlive :: Session ()
expectServerAlive = do
  doc <- openVehicleDoc "alive.vcl" "y : Nat\n"
  diagnostics <- diagnosticsFor doc
  liftIO $ assertBool "the server publishes diagnostics for a new document" (not (null diagnostics))
  response <- do
    requestId <- sendRequest SMethod_TextDocumentSemanticTokensFull (tokensParams doc)
    skipManyTill anyMessage (responseForId SMethod_TextDocumentSemanticTokensFull requestId)
  liftIO $ assertBool "the server answers a semantic tokens request" (either (const False) (const True) (response ^. Lsp.result))
