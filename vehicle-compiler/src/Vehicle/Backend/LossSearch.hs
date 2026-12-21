module Vehicle.Backend.LossSearch
  ( BooleanTree (..),
    convertToSearchTree,
  )
where

import Control.Monad.Reader
import Data.Aeson (ToJSON (..), genericToJSON)
import Data.List.NonEmpty (fromList, toList)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Proxy (Proxy (..))
import Data.Text qualified as T
import GHC.Generics (Generic)
import Vehicle.Backend.Loss.Domain (compileQuantifier)
import Vehicle.Backend.Loss.LiftQuantifier (LiftedData, compileHardBooleanTree)
import Vehicle.Compile.Erase.DerivedBuiltins (eraseDerivedBuiltinsInExpr)
import Vehicle.Compile.Erase.FiniteQuantifiers (expandFiniteQuantifiersInExpr)
import Vehicle.Compile.Erase.Instances (eraseStdlibInstanceOps)
import Vehicle.Compile.Error
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendlyEmptyCtx)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Code.BooleanExpr (DisjunctAll (..))
import Vehicle.Data.Code.ForcedValue (GenericClosure (..), GenericForcedValue (..), GenericThunk (..), Thunk, emptyBoundEnv, namedBoundContextToEnv)
import Vehicle.Data.Code.Interface
import Vehicle.Data.MaybeTrivial
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)
import Vehicle.Data.Variable.Bound.Context.Name.Class
import Vehicle.Data.Variable.Bound.Context.Tensor.Instance (runFreshTensorBoundContextT)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..), runFreshFreeContextT)
import Vehicle.Verify.Specification (Property, QuerySet (..))

-- | A property that has been converted into a tree structure with fixed
-- conjuncts/disjuncts, whose query sets are disjunctions of the names of the
-- declarations which need to be searched to find a counter-example or witness
-- for the overall property.
data BooleanTree = BooleanTree
  { provenance :: Provenance,
    name :: Name,
    booleanExpression :: Property (DisjunctAll Name)
  }
  deriving stock (Show, Generic)

instance ToJSON BooleanTree where
  toJSON = genericToJSON jsonOptions

type MonadSearch m =
  ( MonadBackend m,
    MonadFreeContext Builtin m
  )

-- Returns a list of boolean trees, a list of decls which will not be converted into loss
-- (boolean expressions), and a Prog of all decls which will be converted into loss
convertToSearchTree ::
  (MonadBackend m) =>
  Prog Builtin ->
  m ([BooleanTree], [Decl Builtin], Prog Builtin)
convertToSearchTree (Main ds) = do
  runFreshFreeContextT (Proxy @Builtin) $ do
    logCompilerPass LossQuantifierLifting $ do
      (booleanTrees, boolDecls, domainExtractedDecls) <- convertDecls ds
      return (booleanTrees, boolDecls, Main domainExtractedDecls)

convertDecls ::
  (MonadSearch m) =>
  [Decl Builtin] ->
  m ([BooleanTree], [Decl Builtin], [Decl Builtin])
convertDecls = \case
  [] -> return ([], [], [])
  decl : decls -> do
    (maybeBooleanTree, maybeBoolDecl, maybeDomainExtractedDecl) <- convertDecl decl
    (booleanTrees, boolDecls, domainExtractedDecls) <- addDeclEntryToContext decl $ convertDecls decls
    let newBooleanTrees = maybeToList maybeBooleanTree ++ booleanTrees
    let newBoolDecls = fromMaybe [] maybeBoolDecl ++ boolDecls
    let newDomainExtractedDecls = fromMaybe [] maybeDomainExtractedDecl ++ domainExtractedDecls
    return (newBooleanTrees, newBoolDecls, newDomainExtractedDecls)

convertDecl ::
  forall m.
  (MonadSearch m) =>
  Decl Builtin ->
  m (Maybe BooleanTree, Maybe [Decl Builtin], Maybe [Decl Builtin])
convertDecl decl = case decl of
  DefPostulate {} -> return (Nothing, Nothing, Just [decl])
  DefNetwork {} -> return (Nothing, Nothing, Just [decl])
  DefDataset {} -> return (Nothing, Nothing, Just [decl])
  DefParameter {} -> return (Nothing, Nothing, Just [decl])
  DefFunction property@(DefFunctionInfo p ident _ _ _ expr)
    | isPropertySort (defFunctionSort property) ->
        logCompilerPass LossQuantifierLifting $ do
          let normExpr = Unforced emptyBoundEnv expr
          let declProv = (ident, p)
          booleanTreeLifted <-
            runFreshNameBoundContextT $
              flip runReaderT declProv $
                compileHardBooleanTree normExpr
          (booleanTreeNames@(BooleanTree _ _ tree), boolDecls, domainExtractedDecls) <-
            reconstructProperty property booleanTreeLifted
          logDebug MaxDetail $ prettyFriendlyEmptyCtx tree
          return (Just booleanTreeNames, Just boolDecls, Just domainExtractedDecls)
    | otherwise -> return (Nothing, Nothing, Just [decl])
  DefRecord {} -> return (Nothing, Nothing, Just [decl])
  DefEnum {} -> return (Nothing, Nothing, Just [decl])

reconstructProperty ::
  (MonadSearch m) =>
  DefFunctionInfo (Expr Builtin) ->
  Property (DisjunctAll LiftedData) ->
  m (BooleanTree, [Decl Builtin], [Decl Builtin])
reconstructProperty property@(DefFunctionInfo p ident _ _ _ _) = \case
  NonTrivial expr -> do
    reconstructed <- runSupplyT [0 :: Int ..] (traverse (reconstructQuerySet property) expr)
    let expr' = fmap (\(e, _, _) -> e) reconstructed
    let boolDecls = foldMap (\(_, b, _) -> b) reconstructed
    let domainExtractedDecls = foldMap (\(_, _, d) -> d) reconstructed
    let booleanTree = BooleanTree p (nameOf ident) (NonTrivial expr')
    return (booleanTree, boolDecls, domainExtractedDecls)
  Trivial bool -> do
    let booleanTree = BooleanTree p (nameOf ident) (Trivial bool)
    return (booleanTree, [], [])

reconstructQuerySet ::
  ( MonadSearch m,
    MonadSupply Int m
  ) =>
  DefFunctionInfo (Expr Builtin) ->
  QuerySet (DisjunctAll LiftedData) ->
  m (QuerySet (DisjunctAll Name), [Decl Builtin], [Decl Builtin])
reconstructQuerySet property (QuerySet negated (DisjunctAll liftedData)) = do
  reconstructedDisjuncts <- traverse (reconstructQueryDisjunct property) liftedData
  let (domainExtractedNames, boolDecls, domainExtractedDecls) = unzip3 $ toList reconstructedDisjuncts
  return (QuerySet negated (DisjunctAll $ fromList $ concat domainExtractedNames), concat boolDecls, concat domainExtractedDecls)

reconstructQueryDisjunct ::
  ( MonadSearch m,
    MonadSupply Int m
  ) =>
  DefFunctionInfo (Expr Builtin) ->
  LiftedData ->
  m ([Name], [Decl Builtin], [Decl Builtin])
reconstructQueryDisjunct property@(DefFunctionInfo p ident _ _ _ _) liftedData = do
  (quantifiedBoolExpr, unquantifiedBoolExpr) <- runFreshNameBoundContextT $ reconstructExpr liftedData
  logDebug MaxDetail $ prettyFriendlyEmptyCtx quantifiedBoolExpr
  domainExtractedExprs <- runFreshTensorBoundContextT $ do
    forcedValue <- forceThunk quantifiedBoolExpr
    -- Record quantifiers have already been converted to tensor quantifiers
    -- when the quantifiers were lifted.
    case toBoolValue forcedValue of
      VQuantifyRatTensor args -> do
        domainExtracted <- runReaderT (compileQuantifier mempty args) (ident, p)
        return $ toList $ unDisjunctAll domainExtracted
      _ -> return [unnormalise 0 quantifiedBoolExpr]
  (domainExtractedNames, boolDecls, domainExtractedDecls) <- reconstructDecls property (unnormalise 0 unquantifiedBoolExpr) domainExtractedExprs
  return (domainExtractedNames, boolDecls, domainExtractedDecls)

-- Returns a Thunk representing a quantified expression, and
-- a Thunk representing a unquantified expression with VLam(s) around it
reconstructExpr ::
  ( MonadLogger m,
    MonadFreeContext Builtin m,
    MonadNameContext m
  ) =>
  LiftedData ->
  m (Thunk Builtin, Thunk Builtin)
reconstructExpr (quantifiers, value) = case quantifiers of
  [] -> return (value, value)
  (quantifier, args) : qs -> do
    let binder = quantifyBinder args
    (newQuantifiedBody, newLamBody) <- addNameToContext binder $ do
      (reconstructedQuantified, reconstructedLam) <- reconstructExpr (qs, value)
      lv <- getBinderDepth
      let quantifiedBody = unnormalise lv reconstructedQuantified
      let lamBody = unnormalise lv reconstructedLam
      return (quantifiedBody, lamBody)
    newEnv <- namedBoundContextToEnv <$> getNameContext
    let newLamExpr = Forced $ VLam binder (Closure newEnv newLamBody)
    let newQuantifiedArgs = args {quantifyBody = Closure newEnv newQuantifiedBody}
    let newQuantifiedExpr = Forced $ mkExpr accessQuantifyRatTensor (quantifier, newQuantifiedArgs)
    return (newQuantifiedExpr, newLamExpr)

-- This takes a single unquantified expression, and
-- a list of the domain extracted expressions associated with it
reconstructDecls ::
  ( MonadSearch m,
    MonadSupply Int m
  ) =>
  DefFunctionInfo (Expr Builtin) ->
  Expr Builtin ->
  [Expr Builtin] ->
  m ([Name], [Decl Builtin], [Decl Builtin])
reconstructDecls property@DefFunctionInfo {defFunctionIdentifier = ident} boolExpr domainExtractedExprs = case domainExtractedExprs of
  [] -> return ([], [], [])
  e : es -> do
    exprCount <- demand @Int
    let newNameDomainExtracted = nameOf ident <> "_" <> T.pack (show exprCount)
    let newIdentDomainExtracted = changeName ident newNameDomainExtracted
    -- Normalisation may have unfolded the definitions of derived builtins (e.g.
    -- the quantifiers over finite types), leaving applications of the
    -- operations of the standard library's type-classes.
    finalDomainExtractedExpr <- eraseStdlibInstanceOps e
    let domainExtractedDecl = DefFunction property {defFunctionIdentifier = newIdentDomainExtracted, defFunctionBody = finalDomainExtractedExpr}
    let newNameBool = newNameDomainExtracted <> "_bool"
    let newIdentBool = changeName ident newNameBool
    finalBoolExpr <- expandFiniteQuantifiersInExpr <$> (eraseStdlibInstanceOps =<< eraseDerivedBuiltinsInExpr boolExpr)
    let boolDecl = DefFunction property {defFunctionIdentifier = newIdentBool, defFunctionBody = finalBoolExpr}
    (newDomainExtractedNames, boolDecls, domainExtractedDecls) <- reconstructDecls property boolExpr es
    return (newNameDomainExtracted : newDomainExtractedNames, boolDecl : boolDecls, domainExtractedDecl : domainExtractedDecls)
