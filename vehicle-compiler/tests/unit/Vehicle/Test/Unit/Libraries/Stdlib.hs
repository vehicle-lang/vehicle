module Vehicle.Test.Unit.Libraries.Stdlib
  ( stdlibTests,
  )
where

import Control.Monad.Except (runExceptT)
import Data.Map qualified as Map
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Vehicle.Libraries (ensureLatestVersionOfLibraryInstalled)
import Vehicle.Libraries.Stdlib (getStdlib, stdlibContent, stdlibReferencedIdentifiers)
import Vehicle.Prelude
import Vehicle.Prelude.Logging (runSilentLoggerT)
import Vehicle.Test.Unit.Common ()
import Vehicle.TypeCheck (loadUserSpecification)

stdlibTests :: TestTree
stdlibTests =
  testGroup
    "Stdlib"
    [ testCase "referencedIdentifiersDeclared" referencedIdentifiersDeclared
    ]

-- | Checks that each declaration of the stdlib that the compiler refers to is
-- declared in the module of the stdlib that the compiler expects.
referencedIdentifiersDeclared :: IO ()
referencedIdentifiersDeclared =
  withSystemTempDirectory "vehicle-stdlib-test" $ \dir -> do
    let specification = dir </> "spec.vcl"
    writeFile specification ""
    (result, _warnings) <- runSilentLoggerT $ runExceptT $ do
      stdlib <- getStdlib
      ensureLatestVersionOfLibraryInstalled stdlib stdlibContent
      loadUserSpecification specification
    case result of
      Left errs -> assertFailure $ "Unable to load the stdlib: " <> show (length errs) <> " error(s)"
      Right (_prog, _modules, _graph, programCtx) -> do
        let declared = Map.unions [freeCtx | (_, _, freeCtx) <- programCtx]
        let missing = filter (`Map.notMember` declared) stdlibReferencedIdentifiers
        fmap (show . pretty) missing @?= []
