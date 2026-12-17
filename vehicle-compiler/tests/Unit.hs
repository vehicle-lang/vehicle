import GHC.IO.Encoding (setLocaleEncoding)
import GHC.IO.Encoding.UTF8 (utf8)
import Test.Tasty
  ( defaultMain,
    testGroup,
  )
import Vehicle.Test.Unit.Compile.CommandLine (commandLineParserTests)
import Vehicle.Test.Unit.Compile.ONNX (onnxTests)

main :: IO ()
main = do
  setLocaleEncoding utf8
  defaultMain $
    testGroup
      "Tests"
      [ commandLineParserTests,
        onnxTests
      ]
