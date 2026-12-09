module Vehicle.LSP.Common
  ( safeLoadModule,
  )
where

import Control.Exception (Exception, try)
import Control.Monad.IO.Unlift (MonadUnliftIO (..))
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Vehicle.Compile.Dependency (AdjacencyGraph)
import Vehicle.Compile.Error (FrontendError)
import Vehicle.Compile.Prelude (Decl, Prog)
import Vehicle.Compile.Print.Error (logCompileErrors)
import Vehicle.Data.Builtin.Standard (Builtin)
import Vehicle.Prelude (ModulePath)
import Vehicle.Prelude.Logging.Instance (runSilentLoggerT)
import Vehicle.Prelude.Warning (CompileWarning)
import Vehicle.TypeCheck (loadUserSpecification)
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification)

safeLoadModule ::
  (MonadReadSpecification m, MonadUnliftIO m, Exception e) =>
  FilePath ->
  m
    ( Either
        e
        ( Either
            (NonEmpty FrontendError)
            (Prog Builtin, Map ModulePath [Decl Builtin], AdjacencyGraph ModulePath),
          [CompileWarning]
        )
    )
safeLoadModule filePath =
  withRunInIO $ \runInIO ->
    try $ runInIO $ do
      runSilentLoggerT $
        logCompileErrors $
          loadUserSpecification filePath
