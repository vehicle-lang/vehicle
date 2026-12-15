module Vehicle.LSP.Common
  ( ModuleResult,
    safeLoadModule,
  )
where

import Control.Exception (try)
import Control.Monad.IO.Unlift (MonadUnliftIO (..))
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Vehicle.Compile.Dependency (AdjacencyGraph)
import Vehicle.Compile.Error (FrontendError)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print.Error (logCompileErrors)
import Vehicle.Data.Builtin.Standard (Builtin)
import Vehicle.Prelude.Logging.Instance (runSilentLoggerT)
import Vehicle.Prelude.Warning (CompileWarning)
import Vehicle.TypeCheck (loadUserSpecification)
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification)

type ModuleResult =
  Either
    DeveloperError
    ( Either
        (NonEmpty FrontendError)
        (Prog Builtin, Map ModulePath [Decl Builtin], AdjacencyGraph ModulePath),
      [CompileWarning]
    )

safeLoadModule ::
  (MonadReadSpecification m, MonadUnliftIO m) =>
  FilePath ->
  m ModuleResult
safeLoadModule filePath =
  withRunInIO $ \runInIO ->
    try $ runInIO $ do
      runSilentLoggerT $
        logCompileErrors $ do
          (prog, importedModules, moduleGraph, _) <- loadUserSpecification filePath
          return (prog, importedModules, moduleGraph)
