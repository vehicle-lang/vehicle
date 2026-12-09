module Vehicle.Test.Unit.Compile.CommandLine
  ( commandLineParserTests,
  )
where

import Data.Map qualified as Map (fromList)
import Options.Applicative (ParserResult (..), execParserPure)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)
import Vehicle.Backend.Prelude (InteractiveTheoremProverID (..))
import Vehicle.CommandLine
  ( GlobalOptions (..),
    ModeOptions (..),
    Options (..),
    commandLineOptionsParserInfo,
    commandLineParserPrefs,
    defaultGlobalOptions,
  )
import Vehicle.Export (ExportOptions (..))
import Vehicle.List (ListOptions (..))
import Vehicle.Prelude
  ( Pretty (pretty),
    developerError,
    indent,
    layoutAsString,
    line,
  )
import Vehicle.Prelude.Logging (LoggingLevel (..))
import Vehicle.TypeCheck (TypeCheckOptions (..))
import Vehicle.Validate (ValidateOptions (..))

commandLineParserTests :: TestTree
commandLineParserTests =
  testGroup
    "CommandLineParser"
    [ noModeTests,
      checkModeTests,
      globalOptionTests,
      validateModeTests,
      listModeTests,
      exportModeTests
    ]

noModeTests :: TestTree
noModeTests =
  testGroup
    "noMode"
    [ parserTest
        "redirectLogs"
        "vehicle --redirect-logs myLogs/test.txt"
        $ Options
          { globalOptions =
              defaultGlobalOptions
                { logFile = Just "myLogs/test.txt"
                },
            modeOptions = Nothing
          },
      parserTest
        "logging"
        "vehicle --logging MinDetail --no-warnings"
        $ Options
          { globalOptions =
              defaultGlobalOptions
                { loggingLevel = MinDetail,
                  noWarnings = True
                },
            modeOptions = Nothing
          }
    ]

checkModeTests :: TestTree
checkModeTests =
  testGroup
    "checkMode"
    [ parserTest
        "basic"
        "vehicle typecheck \
        \--specification test/spec.vcl"
        $ Options
          { globalOptions = defaultGlobalOptions,
            modeOptions =
              Just $
                TypeCheck $
                  TypeCheckOptions
                    { specification = "test/spec.vcl",
                      secondaryTypeSystem = Nothing,
                      declarationsToCompile = mempty
                    }
          }
    ]

listModeTests :: TestTree
listModeTests =
  testGroup
    "listMode"
    [ parserTest
        "basic"
        "vehicle list \
        \--specification test/spec.vcl"
        $ Options
          { globalOptions = defaultGlobalOptions,
            modeOptions =
              Just $
                List $
                  ListOptions
                    { specification = "test/spec.vcl",
                      networkLocations = mempty,
                      datasetLocations = mempty,
                      parameterValues = mempty
                    }
          }
    ]

validateModeTests :: TestTree
validateModeTests =
  testGroup
    "validateMode"
    [ parserTest
        "basic"
        "vehicle validate --cache local/outputFolder"
        $ Options
          { globalOptions = defaultGlobalOptions,
            modeOptions =
              Just $
                Validate $
                  ValidateOptions
                    { verificationCache = "local/outputFolder"
                    }
          }
    ]

exportModeTests :: TestTree
exportModeTests =
  testGroup
    "exportMode"
    [ parserTest
        "cache"
        "vehicle export \
        \--target Agda \
        \--cache local/outputFolder"
        $ Options
          { globalOptions = defaultGlobalOptions,
            modeOptions =
              Just $
                Export $
                  ExportOptions
                    { target = Agda,
                      specification = Nothing,
                      declarationsToCompile = mempty,
                      networkLocations = mempty,
                      datasetLocations = mempty,
                      parameterValues = mempty,
                      output = Nothing,
                      moduleName = Nothing,
                      verificationCache = Just "local/outputFolder",
                      constructiveReals = False
                    }
          },
      parserTest
        "specification"
        "vehicle export \
        \--target Rocq \
        \--specification test/spec.vcl \
        \--declaration property \
        \--network f:test/network.onnx \
        \--dataset d:test/dataset.idx \
        \--parameter p:1 \
        \--output test/spec.v"
        $ Options
          { globalOptions = defaultGlobalOptions,
            modeOptions =
              Just $
                Export $
                  ExportOptions
                    { target = Rocq,
                      specification = Just "test/spec.vcl",
                      declarationsToCompile = ["property"],
                      networkLocations = Map.fromList [("f", "test/network.onnx")],
                      datasetLocations = Map.fromList [("d", "test/dataset.idx")],
                      parameterValues = Map.fromList [("p", "1")],
                      output = Just "test/spec.v",
                      moduleName = Nothing,
                      verificationCache = Nothing,
                      constructiveReals = False
                    }
          }
    ]

noWarningsTypeCheckOptions :: Options
noWarningsTypeCheckOptions =
  Options
    { globalOptions = defaultGlobalOptions {noWarnings = True},
      modeOptions =
        Just $
          TypeCheck $
            TypeCheckOptions
              { specification = "spec.vcl",
                secondaryTypeSystem = Nothing,
                declarationsToCompile = mempty
              }
    }

-- | Global options may be given anywhere, including amongst the options of
-- the mode.
globalOptionTests :: TestTree
globalOptionTests =
  testGroup
    "globalOptions"
    [ parserTest
        "globalOptionBeforeModeOptions"
        "vehicle typecheck --no-warnings -s spec.vcl"
        noWarningsTypeCheckOptions,
      parserTest
        "globalOptionAfterModeOptions"
        "vehicle typecheck -s spec.vcl --no-warnings"
        noWarningsTypeCheckOptions,
      parserTest
        "globalOptionBeforeMode"
        "vehicle --no-warnings typecheck -s spec.vcl"
        noWarningsTypeCheckOptions
    ]

parserTest :: String -> String -> Options -> TestTree
parserTest name command expected = testCase name $ do
  let args = case words command of
        (_ : as) -> as
        _ -> developerError "Malformed command. Commands must start with 'vehicle'"
  let result = execParserPure commandLineParserPrefs commandLineOptionsParserInfo args

  case result of
    Failure failure -> assertFailure (show failure)
    CompletionInvoked _cr -> error "should not return CompletionInvoked in test case"
    Success actual -> do
      let errorMessage =
            layoutAsString $
              "When parsing:"
                <> line
                <> line
                <> indent 2 (pretty command)
                <> line

      assertEqual errorMessage actual expected
