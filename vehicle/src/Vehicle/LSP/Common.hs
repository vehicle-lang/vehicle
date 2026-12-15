module Vehicle.LSP.Common
  ( ModuleResult,
    safeLoadModule,
    safeRunAction,
  )
where

import Control.Exception (Exception, SomeException, evaluate, try)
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
    SomeException
    ( Either
        (NonEmpty FrontendError)
        (Prog Builtin, Map ModulePath [Decl Builtin], AdjacencyGraph ModulePath),
      [CompileWarning]
    )

safeRunAction :: (MonadUnliftIO m, Exception e) => m a -> m (Either e a)
safeRunAction action =
  withRunInIO $ \runInIO -> try $ do
    result <- runInIO $ action
    evaluate result

safeLoadModule ::
  (MonadReadSpecification m, MonadUnliftIO m) =>
  FilePath ->
  m ModuleResult
safeLoadModule filePath =
  safeRunAction $
    runSilentLoggerT $
      logCompileErrors $ do
        (prog, importedModules, moduleGraph, _) <- loadUserSpecification filePath
        return (prog, importedModules, moduleGraph)
