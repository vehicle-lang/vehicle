module Vehicle.Backend.Solver.UserVariableElimination.Core where

import Control.Monad (forM)
import Control.Monad.Except (MonadError)
import Control.Monad.Reader (MonadReader (..))
import Control.Monad.State (MonadState (..), gets, modify)
import Data.Char.SScript (subscript)
import Data.Coerce (coerce)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Map.Ordered qualified as OMap
import Data.Text (Text)
import Prettyprinter (brackets)
import Vehicle.Compile.Constants.Rational
import Vehicle.Compile.Erase.Records (RecordCtx)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.Normalise.Force (forceThunk)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (IOModality (..), NetworkIOType, NetworkName, TensorRepresentation (..), networkInputType)
import Vehicle.Data.Assertion
import Vehicle.Data.Bound (BoundedValue, Domain)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.BooleanExpr
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface (TensorOp2Args (..), accessAndTensor, accessOrTensor)
import Vehicle.Data.Code.LinearExpr
import Vehicle.Data.Hashing ()
import Vehicle.Data.MaybeTrivial
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Variable.Bound.Context.Tensor
import Vehicle.Data.Variable.Bound.Level
import Vehicle.Data.Variable.Free.Context.Class (MonadFreeContext)
import Vehicle.Verify.Core
import Vehicle.Verify.QueryFormat.Interface (QueryFormat)
import Vehicle.Verify.Specification

--------------------------------------------------------------------------------
-- Reader state

data PropertyMetaData = PropertyMetaData
  { queryFormat :: QueryFormat,
    networkCtx :: NetworkContext,
    -- | The fields of records that were originally `@tensor` records.
    recordCtx :: RecordCtx,
    propertyProvenance :: DeclProvenance,
    propertyAddress :: PropertyAddress,
    outputLocation :: Maybe FilePath
  }

--------------------------------------------------------------------------------
-- Global state

-- | Bookkeeping information associated with an application that describes
-- the variables and corresponding expressions that replace a given
-- NetworkApplication.
--
-- Each input (and output) of the network is represented by a separate tensor
-- variable, so a multi-modal network has several input (and output) variables.
data NetworkApplicationInfo = NetworkApplicationInfo
  { inputVariables :: IOModality NetworkInputTensorVariable,
    outputVariables :: IOModality NetworkOutputTensorVariable,
    inputType :: NetworkIOType TensorShape,
    -- | The value of each of the inputs of the network, i.e. the value the
    -- network is applied to if it is uni-modal, and otherwise the value of
    -- each field of the record it is applied to.
    inputValue :: IOModality (Thunk Builtin)
  }

-- | All the tensor variables representing the inputs and outputs of the
-- network application.
applicationIOVariables :: NetworkApplicationInfo -> [TensorVariable]
applicationIOVariables NetworkApplicationInfo {..} =
  fmap toTensorVar (toList inputVariables) <> fmap toTensorVar (toList outputVariables)

type NetworkApplications = Map NetworkName (NonEmpty NetworkApplicationInfo)

toListOfApplications :: NetworkApplications -> [(NetworkName, NetworkApplicationInfo)]
toListOfApplications metaNetworkApps = do
  let flattenNetworkApps (name, apps) = fmap (name,) (NonEmpty.toList apps)
  concatMap flattenNetworkApps $ Map.toList metaNetworkApps

-- | A conservative, purely syntactic representation of the argument
-- of a network application, used to detect when two applications of the same
-- network are guaranteed to be applied to the same input.
--
-- Two applications with distinct keys may still be semantically equal; these
-- are caught later on by `eliminateRedundantApplications`.
data NetworkArgKey
  = KeyBoundVar !Lv
  | KeyFreeVar !Identifier ![NetworkArgKey]
  | KeyBuiltin !Builtin ![NetworkArgKey]
  | KeyRecord ![(Name, NetworkArgKey)]
  deriving stock (Eq, Ord)

-- | Computes a conservative syntactic key for the argument of a network
-- application. Returns `Nothing` if the argument contains anything outside of
-- the supported fragment.
networkArgCacheKey ::
  forall m.
  (MonadQueryStructure m) =>
  Thunk Builtin ->
  m (Maybe NetworkArgKey)
networkArgCacheKey = go
  where
    go :: Thunk Builtin -> m (Maybe NetworkArgKey)
    go thunk = do
      value <- forceThunk thunk
      case value of
        VBoundVar lv [] -> return $ Just (KeyBoundVar lv)
        VBuiltin b spine -> fmap (KeyBuiltin b) <$> goSpine spine
        VFreeVar ident spine -> fmap (KeyFreeVar ident) <$> goSpine spine
        VRecord _ fields -> fmap KeyRecord <$> goFields (OMap.assocs fields)
        _ -> return Nothing

    goFields :: [(FieldName, Thunk Builtin)] -> m (Maybe [(Name, NetworkArgKey)])
    goFields [] = return $ Just []
    goFields ((field, value) : fields) = do
      maybeKey <- go value
      case maybeKey of
        Nothing -> return Nothing
        Just key -> fmap ((nameOf field, key) :) <$> goFields fields

    goSpine :: UnforcedSpine Builtin -> m (Maybe [NetworkArgKey])
    goSpine [] = return $ Just []
    goSpine (a : as) = do
      maybeKey <- go (argExpr a)
      case maybeKey of
        Nothing -> return Nothing
        Just key -> fmap (key :) <$> goSpine as

-- | The information needed to reuse an existing network application.
data CachedNetworkApplication = CachedNetworkApplication
  { -- | The expression that replaces the application, in terms of the
    -- output variables of the application. For a multi-modal network this is
    -- a record with a field for each of its outputs.
    cachedOutputExpr :: !(Thunk Builtin),
    -- | The equality for each input variable of the application.
    cachedInputEqualities :: !NetworkInputEqualities
  }

-- | The equalities between the input variables of network applications and the
-- values they are applied to. These are indexed by the input variable so that
-- the equality for an application that is reused multiple times is only
-- emitted once per scope, and so that they are ordered by creation.
type NetworkInputEqualities = Map NetworkInputTensorVariable (Thunk Builtin)

data GlobalCtx = GlobalCtx
  { -- | The user variables, along with their representation and type.
    userTensorVariables :: !(Map UserSliceVariable UserVariableInfo),
    networkApplications :: !NetworkApplications,
    networkApplicationCache :: !(Map (NetworkName, NetworkArgKey) CachedNetworkApplication)
  }

emptyGlobalCtx :: GlobalCtx
emptyGlobalCtx =
  GlobalCtx
    { userTensorVariables = mempty,
      networkApplications = mempty,
      networkApplicationCache = mempty
    }

addUserVarToGlobalContext ::
  (MonadLogger m, MonadTensorBoundContext m) =>
  UnforcedBinder Builtin ->
  TensorRepresentation () TensorShape ->
  -- | The name of the variable's type.
  Text ->
  GlobalCtx ->
  m (UserTensorVariable, GlobalCtx)
addUserVarToGlobalContext binder rep typeName GlobalCtx {..} = do
  let (name, p) = getNamedBinderInfo binder
  -- Create the unreduced and reduced versions of the user variables.
  tensorVar <- toSliceVar <$> addTensorBinderToContextPermenantly p name rep
  let userVar = coerce tensorVar
  let newUserVars = Map.insert userVar (UserVariableInfo rep typeName) userTensorVariables
  let newGlobalCtx =
        GlobalCtx
          { userTensorVariables = newUserVars,
            ..
          }
  return (coerce userVar, newGlobalCtx)

-- | Creates the internal name for a network variable. Not used in the final
-- queries!
createNetworkVarName :: Name -> Int -> InputOrOutput -> Name
createNetworkVarName networkName application inputOrOutput =
  layoutAsText $
    pretty networkName
      <> pretty (fmap subscript (show application))
      <> brackets (pretty inputOrOutput)

--------------------------------------------------------------------------------
-- Monads

type MonadPropertyStructure m =
  ( MonadLogger m,
    MonadFreeContext Builtin m,
    MonadReader PropertyMetaData m
  )

type MonadQueryStructure m =
  ( MonadPropertyStructure m,
    MonadTensorBoundContext m,
    MonadReadableNameContext m,
    MonadState GlobalCtx m,
    MonadError (NonEmpty BackendError) m
  )

addNetworkApplicationToGlobalCtx ::
  (MonadPropertyStructure m, MonadState GlobalCtx m, MonadTensorBoundContext m) =>
  Name ->
  NetworkContextInfo ->
  IOModality (Thunk Builtin) ->
  m (IOModality NetworkInputTensorVariable, IOModality (Thunk Builtin))
addNetworkApplicationToGlobalCtx name networkInfo inputValues = do
  -- Can't current track network application provenance
  let p = mempty

  applicationNumber <- gets (maybe 0 length . Map.lookup name . networkApplications)

  -- Create a variable representing each input of the network.
  let inputVarName = createNetworkVarName name applicationNumber Input
  inputVars <- forM (modalityVariableNames inputVarName (inputRepresentation networkInfo)) $ \(varName, rep) ->
    coerce . toSliceVar <$> addTensorBinderToContextPermenantly p varName rep

  -- Create a variable representing each output of the network.
  let outputVarName = createNetworkVarName name applicationNumber Output
  outputVars <- forM (modalityVariableNames outputVarName (outputRepresentation networkInfo)) $ \(varName, rep) ->
    coerce . toSliceVar <$> addTensorBinderToContextPermenantly p varName rep

  -- Create the object to store information about the application
  let appInfo =
        NetworkApplicationInfo
          { inputVariables = inputVars,
            outputVariables = outputVars,
            inputValue = inputValues,
            inputType = networkInputType $ networkType networkInfo
          }

  -- Update the global context
  modify $ \ctx ->
    ctx {networkApplications = Map.insertWith (<>) name [appInfo] (networkApplications ctx)}

  let outputVarExprs = fmap (\v -> Forced $ VBoundVar (toLv v) []) outputVars
  return (inputVars, outputVarExprs)

-- | Pairs each component of the inputs (or outputs) of a network with the
-- name of the variable that represents it.
modalityVariableNames :: Name -> IOModality a -> IOModality (Name, a)
modalityVariableNames baseName = \case
  UniModal a -> UniModal (baseName, a)
  MultiModal ident as -> MultiModal ident [(field, (baseName <> "." <> field, a)) | (field, a) <- as]

createSubstitutionForVariable ::
  forall m variable.
  (MonadReadableTensorBoundContext m, MonadLogger m, SliceVariableLike variable) =>
  variable ->
  LinearEquality ->
  m (LinearSubstitution SliceVariable, CompilationStep)
createSubstitutionForVariable varToSolveFor (NormalisedRelation () linearExpr) = do
  nestedVar <- lookupNestedSliceVariable varToSolveFor
  (_, rearrangedExpr) <- rearrangeExprToSolveFor (toSliceVar varToSolveFor) linearExpr
  varSubsts <- go nestedVar rearrangedExpr
  let step = SolveEquality nestedVar rearrangedExpr
  return (Map.fromList varSubsts, step)
  where
    go ::
      NestedSliceVariable ->
      LinearExpression ->
      m [(SliceVariable, LinearExpression)]
    go var rearrangedExpr = do
      childSubsts <- case childVariablesOf var of
        Nothing -> return mempty
        Just childVars -> do
          xs <- forM (zip childVars [0 ..]) $ \(childVar, index) -> do
            childExpr <- reduceLinearExprAt lookupChildVariablesCertain rearrangedExpr index
            go childVar childExpr
          let childSolutions = xs
          return (concat childSolutions)

      return $ (toSliceVar var, rearrangedExpr) : childSubsts

data BoundedAssertions inputVariable variable constant = BoundedAssertions
  { variableBounds :: [BoundedValue inputVariable (Domain constant)],
    assertions :: ConjunctAll (Assertion (LinearExpr variable constant))
  }

--------------------------------------------------------------------------------
-- Partitions

-- | A partition is an `AssertionTree` in which all variables belong to a
-- consistent mapping of user variables to tensor variables.
type Partition = ([CompilationStep], LinearAssertionTree)

-- | A `Partitions` object represents the intermediate state of query compilation.
-- It is implicitly a disjunction of set of query trees, each of which has a
-- unique solution for the user variables in terms of network variables. e.g.
--
--   Vehicle expression:
--     exists u. f [u] >= 2 or f[u+2] >= 2
--
--   maps to
--
--   Partitions:
--     1. x0 = u     && y0 >= 2
--    OR
--     2. x0 = u + 2 && y0 >= 2
newtype Partitions = Partitions (Map [CompilationStep] LinearAssertionTree)

partitionsSize :: MaybeTrivial Partitions -> Int
partitionsSize = trivialElim (const 0) (length . partitionsToDisjuncts)

singletonPartition :: Partition -> Partitions
singletonPartition (steps, tree) = Partitions $ Map.singleton steps tree

partitionsToDisjuncts :: Partitions -> DisjunctAll Partition
partitionsToDisjuncts (Partitions ps) = case Map.toList ps of
  [] -> developerError "Empty partition"
  x : xs -> DisjunctAll $ x :| xs

andPartitions :: Partitions -> Partitions -> Partitions
andPartitions xs ys = do
  let combine (s1, t1) (s2, t2) = (s1 <> s2, andBoolExpr t1 t2)
  let disjuncts = conjunctDisjuncts combine (partitionsToDisjuncts xs) (partitionsToDisjuncts ys)
  Partitions $ Map.fromList $ disjunctsToList disjuncts

orPartitions :: Partitions -> Partitions -> Partitions
orPartitions (Partitions p1) (Partitions p2) = do
  Partitions $ Map.unionWith orBoolExpr p1 p2

disjunctPartitions :: DisjunctAll Partitions -> Partitions
disjunctPartitions = foldr1 orPartitions

disjunctMaybeTrivialPartitions :: DisjunctAll (MaybeTrivial Partitions) -> MaybeTrivial Partitions
disjunctMaybeTrivialPartitions = fmap disjunctPartitions . eliminateTrivialDisjunctions

mkSingletonPartitions ::
  ([CompilationStep], MaybeTrivial LinearAssertionTree) ->
  MaybeTrivial Partitions
mkSingletonPartitions (steps, maybeAssertion) =
  fmap (\x -> singletonPartition (steps, x)) maybeAssertion

mkTrivialPartition :: LinearAssertion -> MaybeTrivial Partitions
mkTrivialPartition assertion =
  mkSingletonPartitions (mempty, NonTrivial $ Query assertion)

--------------------------------------------------------------------------------
-- Compiled boolean expressions

-- | The result of compiling a boolean expression in the body of a quantifier.
data CompiledBoolExpr = CompiledBoolExpr
  { -- | The partitions the expression compiles to.
    compiledPartitions :: !(MaybeTrivial Partitions),
    -- | Whether compiling the expression eliminated a quantifier.
    eliminatedQuantifier :: !Bool,
    -- | An expression that is used to check the witnesses and counterexamples
    -- returned by the solver. It is the original expression with each
    -- existential quantifier that was eliminated replaced by its body. If it
    -- evaluates to true for some values of the user variables, then those
    -- values are a witness for the original expression.
    witnessCondition :: !(Thunk Builtin)
  }

andCompiledBoolExprs :: Thunk Builtin -> CompiledBoolExpr -> CompiledBoolExpr -> CompiledBoolExpr
andCompiledBoolExprs dims x y =
  CompiledBoolExpr
    { compiledPartitions = andTrivial andPartitions (compiledPartitions x) (compiledPartitions y),
      eliminatedQuantifier = eliminatedQuantifier x || eliminatedQuantifier y,
      witnessCondition = Forced $ mkExpr accessAndTensor $ TensorOp2Args dims (witnessCondition x) (witnessCondition y)
    }

orCompiledBoolExprs :: Thunk Builtin -> CompiledBoolExpr -> CompiledBoolExpr -> CompiledBoolExpr
orCompiledBoolExprs dims x y =
  CompiledBoolExpr
    { compiledPartitions = orTrivial orPartitions (compiledPartitions x) (compiledPartitions y),
      eliminatedQuantifier = eliminatedQuantifier x || eliminatedQuantifier y,
      witnessCondition = Forced $ mkExpr accessOrTensor $ TensorOp2Args dims (witnessCondition x) (witnessCondition y)
    }
