module Vehicle.Backend.Solver.QueryCompilation.MetaNetworkCalculation
  ( calculateMetaNetworkApplications,
  )
where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadReader (..))
import Control.Monad.Trans.Writer.CPS (runWriterT)
import Control.Monad.Writer.Class (MonadWriter (..))
import Data.Bifunctor (Bifunctor (..))
import Data.Coerce (Coercible, coerce)
import Data.Containers.ListUtils (nubOrd)
import Data.DisjointSet (DisjointSet)
import Data.DisjointSet qualified as DisjointSet
import Data.Foldable (toList)
import Data.List (sort)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Vehicle.Backend.Solver.QueryCompilation.Core (MonadQueryCompilation, getNetworkApplications)
import Vehicle.Backend.Solver.UserVariableElimination.Core
import Vehicle.Compile.Constants.Rational
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core (lookupNetworkInfo)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (NetworkType (..), isMultiModal, zipModalities)
import Vehicle.Data.Assertion
import Vehicle.Data.Code.BooleanExpr
import Vehicle.Data.Code.LinearExpr
import Vehicle.Data.MaybeTrivial
import Vehicle.Data.Tensor as Tensor hiding (toList)
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Bound.Context.Tensor.Class
import Vehicle.Data.Variable.Bound.Level
import Vehicle.Verify.Core (NetworkContextInfo (..))
import Vehicle.Verify.QueryFormat (QueryFormat (..))
import Vehicle.Verify.Specification (CompilationStep (..))

calculateMetaNetworkApplications ::
  (MonadQueryCompilation m) =>
  ConjunctAll LinearAssertion ->
  m (MaybeTrivial (NetworkApplications, ConjunctAll LinearAssertion, [CompilationStep]))
calculateMetaNetworkApplications assertions = do
  (eliminationResult, compilationSteps) <- runWriterT $ eliminateRedundantApplications assertions
  case eliminationResult of
    Trivial b -> return $ Trivial b
    NonTrivial newAssertions -> do
      networkApps <- calculateMetaNetworkApps newAssertions
      checkIfMetaNetworkSupported networkApps
      return $ NonTrivial (networkApps, newAssertions, compilationSteps)

--------------------------------------------------------------------------------
-- Redundant network applications

-- | Equivalence classes of the applications of a network whose inputs are
-- known to be equal. Each application is identified by its key (see
-- `applicationKey`).
type EquivalenceClasses = DisjointSet NetworkInputTensorVariable

-- | Each input variable belongs to exactly one network application, and
-- therefore the first input variable of an application identifies it.
applicationKey :: NetworkApplicationInfo -> NetworkInputTensorVariable
applicationKey app = case toList (inputVariables app) of
  v : _ -> v
  [] -> developerError "Network application unexpectedly has no inputs"

prettyEquivalenceClasses :: (MonadQueryCompilation m) => EquivalenceClasses -> m (Doc a)
prettyEquivalenceClasses classes = do
  let classLists = DisjointSet.toLists classes
  classDocs <- traverse (fmap prettyFlatList . traverse prettyFriendlyInCtx) classLists
  return $ prettyMultiLineList classDocs

type SimpleEquality = (SliceVariable, Either SliceVariable RatTensor)

eliminateRedundantApplications ::
  (MonadQueryCompilation m, MonadWriter [CompilationStep] m) =>
  ConjunctAll LinearAssertion ->
  m (MaybeTrivial (ConjunctAll LinearAssertion))
eliminateRedundantApplications assertions =
  logCompilerSection2 MaxDetail "checking for redundant network applications" $ do
    let equalities = mapMaybe isSimpleVariableEquality $ conjunctsToList assertions
    logEqualitiesFound equalities

    applicationsByNetwork <- Map.toList <$> getNetworkApplications

    -- Only compute the equivalence classes of the slice variables if there is
    -- some network with more than one application, as otherwise there is
    -- nothing to eliminate.
    let hasMultipleApplications = any (\(_, apps) -> length apps > 1) applicationsByNetwork
    sliceClasses <-
      if hasMultipleApplications
        then calculateSliceEquivalenceClasses equalities
        else return emptySliceEquivalenceClasses

    equivalenceClasses <- forM applicationsByNetwork $ \(networkName, applications) ->
      logCompilerSection2 MaxDetail ("checking applications of network" <+> quotePretty networkName) $ do
        logDebug MaxDetail $ pretty (length applications) <+> "application found" <> line
        if length applications == 1
          then return mempty
          else calculateNetworkTensorInputEquivalenceClasses sliceClasses applications

    logDebugM MaxDetail $ do
      classesDoc <- traverse prettyEquivalenceClasses equivalenceClasses
      return $ "equivalenceClasses:" <> lineIndent (prettyMultiLineList classesDoc)

    -- Calculate the substitution to perform
    subst <- logCompilerSection MaxDetail "Calculating substitution:" $ do
      subst <- createSubstitutionFromEquivalenceClasses equivalenceClasses
      logDebugM MaxDetail $ prettyFriendlyInCtx subst
      return subst

    -- Perform the substitution
    let resultingAssertions =
          if Map.null subst
            then NonTrivial assertions
            else removeDuplicateConjuncts <$> eliminateTrivialConjunctions (fmap (eliminateVarsInComparison subst) assertions)

    logDebugM MaxDetail $ do
      assertionsDoc <- prettyFriendlyInCtx resultingAssertions
      return $ "Result:" <> lineIndent assertionsDoc
    return resultingAssertions

-- | Removes duplicate assertions, which may be created when substituting
-- away redundant network applications (e.g. if `g₀[input] == f₀[input]` and
-- `g₁[input] == f₀[input]` then substituting `g₁` with `g₀` will duplicate
-- the former).
removeDuplicateConjuncts :: ConjunctAll LinearAssertion -> ConjunctAll LinearAssertion
removeDuplicateConjuncts (ConjunctAll (x :| xs)) = ConjunctAll (x :| nubOrd (filter (/= x) xs))

-- | Finds equality assertions of the form `a - b == 0` (i.e. `a == b`)
isSimpleVariableEquality :: LinearAssertion -> Maybe SimpleEquality
isSimpleVariableEquality = \case
  NormalisedRelation OEq (Sparse coefficients constant) -> do
    case Map.toList coefficients of
      [(v1, a), (v2, b)] | constant `isTensorOfAll` 0 && a == -b -> Just (v1, Left v2)
      [(v1, a)] -> Just (v1, Right $ mapTensor (/ a) constant)
      _ -> Nothing
  _ -> Nothing

-- | The equivalence classes of slice variables and constants implied by the
-- simple equalities in a query.
data SliceEquivalenceClasses = SliceEquivalenceClasses
  { -- | The equivalence classes. These are closed downwards (see
    -- documentation of `calculateSliceEquivalenceClasses`) but only for
    -- slices whose rank is at least `minimumRank`.
    sliceClasses :: DisjointSet (Either SliceVariable RatTensor),
    -- | The minimum rank of any variable that appears in an equality.
    minimumRank :: Int
  }

emptySliceEquivalenceClasses :: SliceEquivalenceClasses
emptySliceEquivalenceClasses = SliceEquivalenceClasses DisjointSet.empty maxBound

-- | The rank of a slice variable, i.e. the number of dimensions it has.
rankOf :: NestedSliceVariable -> Int
rankOf = length . shapeOf

-- | Calculates the equivalence classes of slice variables implied by the
-- provided equalities. Note:
--
--   1. The equalities may relate the inputs and outputs of any network, so
--      equalities are found transitively via the variables of other networks,
--      e.g. `g₀[input] == f₀[input]` and `g₁[input] == f₀[input]` imply
--      `g₀[input] == g₁[input]`.
--
--   2. The classes are closed downwards, i.e. if two tensors are equal then
--      so are their corresponding slices, and if a tensor is equal to a
--      constant then each of its slices is equal to the corresponding slice of
--      the constant.
--
--   3. However, for efficiency, the downwards closure stops at the minimum
--      rank of any variable appearing in an equality. This loses no
--      information, as any equivalence between two slices of a lower rank
--      can only be derived from an equivalence between their ancestors at
--      the minimum rank. This is important as otherwise equalities between
--      large tensors would have to be propagated to every one of their
--      elements.
calculateSliceEquivalenceClasses ::
  (MonadQueryCompilation m) =>
  [SimpleEquality] ->
  m SliceEquivalenceClasses
calculateSliceEquivalenceClasses equalities = do
  nestedEqualities <- forM equalities $ \(v1, value) -> do
    nestedVar1 <- lookupNestedSliceVariable v1
    nestedValue <- either (fmap Left . lookupNestedSliceVariable) (return . Right) value
    return (nestedVar1, nestedValue)

  let minRank = minimum (maxBound : fmap (rankOf . fst) nestedEqualities)
  let classes = List.foldl' (addEquality minRank) DisjointSet.empty nestedEqualities
  return $ SliceEquivalenceClasses classes minRank
  where
    addEquality ::
      Int ->
      DisjointSet (Either SliceVariable RatTensor) ->
      (NestedSliceVariable, Either NestedSliceVariable RatTensor) ->
      DisjointSet (Either SliceVariable RatTensor)
    addEquality minRank classes (x, value) = case value of
      Left y -> unionVariables minRank x y classes
      Right constant -> unionConstant minRank x constant classes

    unionVariables ::
      Int ->
      NestedSliceVariable ->
      NestedSliceVariable ->
      DisjointSet (Either SliceVariable RatTensor) ->
      DisjointSet (Either SliceVariable RatTensor)
    unionVariables minRank x y classes
      | DisjointSet.equivalent (Left (toSliceVar x)) (Left (toSliceVar y)) classes = classes
      | rankOf x <= minRank = newClasses
      | otherwise = do
          let childPairs = zip (childVariablesOfNonZeroRank x) (childVariablesOfNonZeroRank y)
          foldr (uncurry (unionVariables minRank)) newClasses childPairs
      where
        newClasses = DisjointSet.union (Left (toSliceVar x)) (Left (toSliceVar y)) classes

    unionConstant ::
      Int ->
      NestedSliceVariable ->
      RatTensor ->
      DisjointSet (Either SliceVariable RatTensor) ->
      DisjointSet (Either SliceVariable RatTensor)
    unionConstant minRank x constant classes
      | DisjointSet.equivalent (Left (toSliceVar x)) (Right constant) classes = classes
      | rankOf x <= minRank = newClasses
      | otherwise = do
          let childPairs = zip (childVariablesOfNonZeroRank x) (unstack constant)
          foldr (uncurry (unionConstant minRank)) newClasses childPairs
      where
        newClasses = DisjointSet.union (Left (toSliceVar x)) (Right constant) classes

-- | Partitions the applications of a network into classes whose inputs are
-- known to be equal. Two applications have equal inputs if each of their
-- corresponding inputs are equal. Two inputs are equal if they are in the same
-- equivalence class, or if all of their corresponding slices are equal.
calculateNetworkTensorInputEquivalenceClasses ::
  forall m.
  (MonadQueryCompilation m) =>
  SliceEquivalenceClasses ->
  NonEmpty NetworkApplicationInfo ->
  m EquivalenceClasses
calculateNetworkTensorInputEquivalenceClasses sliceEqClasses applications = do
  applicationInputs <- forM (NonEmpty.toList applications) $ \app -> do
    nestedVars <- traverse lookupNestedTensorVariable (toList (inputVariables app))
    return (applicationKey app, nestedVars)
  let classes = foldl addToClass [] applicationInputs
  return $ DisjointSet.fromLists (fmap (fmap fst) classes)
  where
    addToClass ::
      [[(NetworkInputTensorVariable, [NestedSliceVariable])]] ->
      (NetworkInputTensorVariable, [NestedSliceVariable]) ->
      [[(NetworkInputTensorVariable, [NestedSliceVariable])]]
    addToClass [] v = [[v]]
    addToClass (c : cs) v = case c of
      (_, representative) : _ | and (zipWith areEqual representative (snd v)) -> (c <> [v]) : cs
      _ -> c : addToClass cs v

    areEqual :: NestedSliceVariable -> NestedSliceVariable -> Bool
    areEqual x y
      | toSliceVar x == toSliceVar y = True
      | DisjointSet.equivalent (Left (toSliceVar x)) (Left (toSliceVar y)) (sliceClasses sliceEqClasses) = True
      -- Slices with a rank lower than the minimum rank are only equivalent if
      -- they are identical, so there is no point recursing into them.
      | rankOf x <= minimumRank sliceEqClasses = False
      | otherwise = and (zipWith areEqual (childVariablesOfNonZeroRank x) (childVariablesOfNonZeroRank y))

createSubstitutionFromEquivalenceClasses ::
  (MonadQueryCompilation m, MonadWriter [CompilationStep] m) =>
  [EquivalenceClasses] ->
  m (LinearSubstitution SliceVariable)
createSubstitutionFromEquivalenceClasses equivalenceClasses = do
  applications <- toListOfApplications <$> getNetworkApplications
  let applicationsByKey = Map.fromList [(applicationKey app, app) | (_, app) <- applications]
  let lookupApplication key = case Map.lookup key applicationsByKey of
        Just app -> app
        Nothing -> developerError "Unknown network application in equivalence class"

  let allClasses = concatMap DisjointSet.toSets equivalenceClasses
  let applicationEqualities = concatMap go allClasses
  substitutions <- forM applicationEqualities $ \(eqKey, key) ->
    reduceApplicationEquality (lookupApplication eqKey) (lookupApplication key)
  return $ Map.unions substitutions
  where
    go :: Set NetworkInputTensorVariable -> [(NetworkInputTensorVariable, NetworkInputTensorVariable)]
    go xs = case sort (Set.toList xs) of
      v : vs -> fmap (,v) vs
      [] -> developerError "Disjoint sets should not contain empty equivalence classes"

-- | Given two applications of the same network with equal inputs, equates
-- each of the inputs and outputs of the first application with those of the
-- second application.
reduceApplicationEquality ::
  (MonadQueryCompilation m, MonadWriter [CompilationStep] m) =>
  NetworkApplicationInfo ->
  NetworkApplicationInfo ->
  m (LinearSubstitution SliceVariable)
reduceApplicationEquality eqApp app = do
  let inputPairs = toList $ zipModalities (inputVariables eqApp) (inputVariables app)
  let outputPairs = toList $ zipModalities (outputVariables eqApp) (outputVariables app)
  inputResults <- traverse (uncurry reduceVariableEquality) inputPairs
  outputResults <- traverse (uncurry reduceVariableEquality) outputPairs

  -- Note the compilation steps
  tell (fmap snd outputResults <> fmap snd inputResults)

  return $ Map.unions (fmap fst inputResults <> fmap fst outputResults)
  where
    reduceVariableEquality ::
      (MonadQueryCompilation m, TensorVariableLike variable) =>
      variable ->
      variable ->
      m (LinearSubstitution SliceVariable, CompilationStep)
    reduceVariableEquality eqVar var = do
      tensorShape <- shapeOf <$> lookupNestedTensorVariable var
      let constant = ConstantTensor tensorShape 0
      let coefficients = Map.fromList [(toSliceVar var, -1), (toSliceVar eqVar, 1)]
      let equality = NormalisedRelation () $ Sparse coefficients constant
      createSubstitutionForVariable eqVar equality

--------------------------------------------------------------------------------
-- Calculate the meta-network

calculateMetaNetworkApps ::
  (MonadQueryCompilation m, Traversable f) =>
  f LinearAssertion ->
  m (Map Name (NonEmpty NetworkApplicationInfo))
calculateMetaNetworkApps assertions = do
  -- First calculate the set of network applications actually used in the query
  let usedSliceVariables = foldMap variablesOf assertions
  usedTensorVariables <- lookupParentTensorVariables usedSliceVariables
  -- Then filter the network applications
  Map.mapMaybe (filterApplications usedTensorVariables) <$> getNetworkApplications
  where
    filterApplication :: Set TensorVariable -> NetworkApplicationInfo -> Bool
    filterApplication usedVars app =
      any (`Set.member` usedVars) (applicationIOVariables app)

    filterApplications :: Set TensorVariable -> NonEmpty NetworkApplicationInfo -> Maybe (NonEmpty NetworkApplicationInfo)
    filterApplications usedVars apps = NonEmpty.nonEmpty (NonEmpty.filter (filterApplication usedVars) apps)

logEqualitiesFound ::
  (MonadLogger m, MonadQueryCompilation m, Coercible var Lv) =>
  [(var, Either var RatTensor)] ->
  m ()
logEqualitiesFound equalities = do
  logDebugM MaxDetail $ do
    nameCtx <- getCompleteNamedCtx
    return $
      if null equalities
        then "No suitable equalities found"
        else "Possible equalities:" <> lineIndent (vsep (fmap (prettyEquality nameCtx) equalities)) <> line

prettyEquality ::
  (Coercible var Lv) =>
  CompleteNamedBoundCtx ->
  (var, Either var RatTensor) ->
  Doc a
prettyEquality ctx (a, b) = do
  let prettyVar v = pretty $ lookupLvInBoundCtx (coerce v) ctx
  prettyVar a <+> "==" <+> either prettyVar pretty b

--------------------------------------------------------------------------------
-- Compatability

-- | Check if the query format supports the current meta-network configuration
checkIfMetaNetworkSupported ::
  (MonadQueryCompilation m) =>
  NetworkApplications ->
  m ()
checkIfMetaNetworkSupported metaNetworkApps = do
  (PropertyMetaData {..}, _) <- ask
  unless (supportsMultiModalNetworks queryFormat) $ do
    forM_ (Map.keys metaNetworkApps) $ \name -> do
      let NetworkType inputType outputType = networkType $ lookupNetworkInfo name networkCtx
      when (isMultiModal inputType || isMultiModal outputType) $
        throwError [UnsupportedMultiModalNetwork (queryFormatID queryFormat) propertyProvenance name]

  unless (supportsMultipleNetworks queryFormat) $ do
    case toListOfApplications metaNetworkApps of
      [] -> developerError "was not expecting an empty list of meta-network applications"
      [_app] -> return ()
      apps -> do
        let formatID = queryFormatID queryFormat
        let appsWithValues = fmap (second inputValue) apps
        nameCtx <- getCompleteNamedCtx
        throwError [UnsupportedMultipleNetworkApplications formatID propertyProvenance nameCtx appsWithValues]
