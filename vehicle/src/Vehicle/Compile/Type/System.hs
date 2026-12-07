module Vehicle.Compile.Type.System where

import Data.Proxy (Proxy)
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyVerbose)
import Vehicle.Compile.Type.Constraint.Core (instantiateInstanceConstraintSolution)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta (MetaSet)
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin)
import Vehicle.Data.Builtin.Standard.Core (Builtin (..))
import Vehicle.Data.Code.ForcedValue (ThunkWithMetas)
import Vehicle.Data.Variable.Bound.Context.Generic (HasBoundCtx (..))
import Vehicle.Data.Variable.Free.Context (MonadFreeContext)

-- | The type-checking monad.
type TCM builtin m =
  ( MonadTypeChecker builtin m,
    HasTypeSystem builtin
  )

-- | A class that provides an abstract interface for a set of builtins.
class (TypableBuiltin builtin) => HasTypeSystem builtin where
  convertFromStandardBuiltins ::
    (MonadTypeChecker builtin m) =>
    Decl Builtin ->
    m (Decl builtin)

  restrictDeclType ::
    (MonadTypeChecker builtin m) =>
    RestrictedDecl ->
    DeclProvenance ->
    Type builtin ->
    m (Type builtin)

  restrictRecordAnnotatedAsTensor ::
    (MonadTypeChecker builtin m) =>
    DeclProvenance ->
    [GenericRecordField (Type builtin)] ->
    m ()

  isAuxiliaryConstraint ::
    Expr builtin -> Bool

  addAuxiliaryInputOutputConstraints ::
    (MonadTypeChecker builtin m) => Decl builtin -> m (Decl builtin)

  generateDefaultAuxiliaryConstraint ::
    (MonadTypeChecker builtin m) =>
    Proxy builtin ->
    m Bool

  -- | Solves an auxiliary instance constraint (i.e. a constraint that is
  -- not solvable by the default instance mechanism)
  solveAuxiliaryInstanceConstraint ::
    (MonadTypeChecker builtin m, MonadFreeContext builtin m) =>
    WithContext (InstanceConstraint builtin) ->
    m ()

  -- | Whether unsolved meta-variables in the fields of a record declaration
  -- should be generalised over by adding them as implicit parameters to the
  -- record's telescope. This is used by subsystems (e.g. the gradient type
  -- system) that insert holes into types (e.g. `Real ?g`) which cannot be
  -- solved within the record declaration itself. In the standard type system
  -- such metas are left unsolved and reported as errors.
  generaliseRecordDefinitions :: Proxy builtin -> Bool

-- | Attempts to solve as many type-class constraints as possible.
runAuxiliarySolver :: forall builtin m. (TCM builtin m) => Proxy builtin -> m ()
runAuxiliarySolver proxy = do
  logCompilerSection2 MaxDetail "auxiliary solver run" $
    runConstraintSolver @builtin
      getActiveAuxiliaryInstanceConstraints
      setAuxiliaryInstanceConstraints
      solveAuxiliaryInstanceConstraint
      False
      proxy

extractElementType :: (PrintableBuiltin builtin1, PrintableBuiltin builtin2) => builtin1 -> [Arg builtin2] -> Expr builtin2
extractElementType b args = case args of
  [tElem] -> argExpr tElem
  _ -> monomorphisationError b args

monomorphisationError :: (PrintableBuiltin builtin1, PrintableBuiltin builtin2) => builtin1 -> [Arg builtin2] -> a
monomorphisationError b args = do
  let exprDoc = prettyVerbose args
  developerError $
    "Monomorphisation should have got rid of" <+> quotePretty (show b) <> "s but found applied to args" <+> squotes exprDoc

-----------------------------------------------------------------------------
-- Auxiliary constraint progress

data AuxiliaryConstraintProgress builtin
  = Stuck MetaSet
  | Progress [WithContext (UnificationConstraint builtin)] [WithContext (InstanceConstraint builtin)]
  | Failed (TypingError builtin)
  deriving stock (Show)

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
