module Vehicle.Backend.Solver.QueryCompilation.Core where

import Control.Monad.Reader
import Vehicle.Backend.Solver.UserVariableElimination.Core
import Vehicle.Compile.Error
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Bound.Context.Tensor.Class (MonadReadableTensorBoundContext)

type MonadQueryCompilation m =
  ( MonadReader (PropertyMetaData, GlobalCtx) m,
    MonadReadableTensorBoundContext m,
    MonadReadableNameContext m,
    MonadBackend m
  )

getNetworkApplications :: (MonadQueryCompilation m) => m NetworkApplications
getNetworkApplications = do
  (_, ctx) <- ask
  return $ networkApplications ctx
