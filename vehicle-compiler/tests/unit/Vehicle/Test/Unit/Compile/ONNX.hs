module Vehicle.Test.Unit.Compile.ONNX
  ( onnxTests,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Vehicle.Compile.ExpandResources.Network.ONNX

-- | Tests reading the networks in `tests/networks`, which are described in the
-- README there.
onnxTests :: TestTree
onnxTests =
  testGroup
    "ONNX"
    [ signatureTest "batched" $
        ONNXSignature
          [Just [FreeDimension (Just "batch_size"), FixedDimension 3]]
          [Just [FreeDimension (Just "batch_size"), FixedDimension 6]],
      signatureTest "initialisersAsInputs" $
        ONNXSignature
          [Just [FixedDimension 1, FixedDimension 300]]
          [Just [FixedDimension 1, FixedDimension 2]],
      signatureTest "multipleInputsAndOutputs" $
        ONNXSignature
          [Just [FixedDimension 1, FixedDimension 3], Just [FixedDimension 1, FixedDimension 5]]
          [Just [FixedDimension 1, FixedDimension 2], Just [FixedDimension 1, FixedDimension 2]],
      signatureTest "tensorflow" $
        ONNXSignature
          [Just [FreeDimension (Just "unk__6"), FixedDimension 50]]
          [Just [FreeDimension (Just "unk__7"), FixedDimension 1]],
      testCase "truncatedFile" $ do
        contents <- readNetwork "batched"
        readONNXSignature (ByteString.dropEnd 1 contents) @?= Nothing,
      testCase "emptyFile" $ readONNXSignature "" @?= Nothing,
      testCase "notAnONNXFile" $ do
        contents <- ByteString.readFile "tests/datasets/dataset-nat-4.idx"
        readONNXSignature contents @?= Nothing
    ]

signatureTest :: String -> ONNXSignature -> TestTree
signatureTest name expected = testCase name $ do
  contents <- readNetwork name
  readONNXSignature contents @?= Just expected

readNetwork :: String -> IO ByteString
readNetwork name = ByteString.readFile $ "tests/networks/" <> name <> ".onnx"
