module Vehicle.Compile.Type.Constraint.AuxiliarySolver where

import Data.Proxy (Proxy)
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Constraint.Core (instantiateInstanceConstraintSolution)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta (MetaSet)
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Compile.Type.System (HasTypeSystem (..), TCM, solveAuxiliaryInstanceConstraint)
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin)
import Vehicle.Data.Code.ForcedValue (ThunkWithMetas)
import Vehicle.Data.Variable.Bound.Context.Generic (HasBoundCtx (..))

-----------------------------------------------------------------------------
-- Auxiliary constraint progress

data AuxiliaryConstraintProgress builtin
  = Stuck MetaSet
  | Progress [WithContext (UnificationConstraint builtin)] [WithContext (InstanceConstraint builtin)]
  | Failed (TypingError builtin)
  deriving stock (Show)

-- | Attempts to solve as many type-class constraints as possible.
runAuxiliarySolver :: forall builtin m. (TCM builtin m) => Proxy builtin -> m ()
runAuxiliarySolver proxy = case auxiliaryConstraints @builtin of
  Nothing -> return ()
  Just aux ->
    logCompilerSection2 MaxDetail "auxiliary solver run" $
      runConstraintSolver @builtin
        getActiveAuxiliaryInstanceConstraints
        setAuxiliaryInstanceConstraints
        (solveAuxiliaryInstanceConstraint aux)
        False
        proxy

handleAuxiliaryConstraintProgress ::
  (MonadTypeChecker builtin m, TypableBuiltin builtin) =>
  ThunkWithMetas builtin ->
  WithContext (InstanceConstraint builtin) ->
  AuxiliaryConstraintProgress builtin ->
  m ()
handleAuxiliaryConstraintProgress solution originalConstraint@(WithContext _ ctx) = \case
  Stuck metas -> addAuxiliaryInstanceConstraints [blockConstraintOn originalConstraint metas]
  Progress newUnificationConstraints newAuxiliaryConstraints -> do
    let unnormSolution = unnormalise (boundCtxLv $ boundContextOf ctx) solution
    instantiateInstanceConstraintSolution originalConstraint unnormSolution
    addUnificationConstraints newUnificationConstraints
    addAuxiliaryInstanceConstraints newAuxiliaryConstraints
  Failed err ->
    -- Record the failure and discard the constraint, rather than halting,
    -- so that other independent errors in the declaration can be found.
    recordFailedConstraint err (mapObject InstanceConstraint originalConstraint)

instance Semigroup (AuxiliaryConstraintProgress builtin) where
  x@Failed {} <> _ = x
  _ <> x@Failed {} = x
  Stuck m1 <> Stuck m2 = Stuck (m1 <> m2)
  Stuck {} <> x@Progress {} = x
  x@Progress {} <> Stuck {} = x
  Progress u1 r1 <> Progress u2 r2 = Progress (u1 <> u2) (r1 <> r2)

blockOn ::
  (MonadLogger m) =>
  MetaSet ->
  m (Maybe (AuxiliaryConstraintProgress builtin))
blockOn metas
  | MetaSet.null metas = return Nothing
  | otherwise = do
      logDebug MaxDetail $ "stuck-on metas" <+> pretty metas
      return $ Just $ Stuck metas
