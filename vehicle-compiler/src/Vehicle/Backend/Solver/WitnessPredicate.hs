-- | Constructs the witness predicates, which decide whether the values that
-- the solver returns for the user variables of a query set are a witness for
-- it, from the witness conditions built while compiling the query sets (see
-- `witnessCondition`).
--
-- The witness predicates of all the properties in a specification are written
-- out as a single program, `WitnessPredicates`, which contains them as
-- top-level declarations along with the declarations that they use. The plan
-- of each query set refers to its witness predicate by name.
module Vehicle.Backend.Solver.WitnessPredicate
  ( WitnessPredicate,
    constructWitnessPredicate,
    WitnessPredicates,
    exportWitnessPredicates,
    witnessPredicatesToJSON,
  )
where

import Control.Monad (unless)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadReader (..))
import Control.Monad.State (StateT, evalStateT, execStateT, gets, lift, modify)
import Control.Monad.Writer (execWriter, tell)
import Data.Foldable (traverse_)
import Data.Functor.Compose (Compose (..))
import Data.List (elemIndex)
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Map.Ordered qualified as OMap
import Data.Maybe (isJust)
import Data.Monoid (Any (..))
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Traversable (mapAccumL)
import Vehicle.Backend.Solver.UserVariableElimination.Core (MonadPropertyStructure, PropertyMetaData (..))
import Vehicle.Compile.Erase.DerivedBuiltins (eraseDerivedBuiltinsInExpr)
import Vehicle.Compile.Erase.Instances (eraseStdlibInstanceOps)
import Vehicle.Compile.Erase.TypeSynonyms (eraseTypeSynonymsInExpr)
import Vehicle.Compile.Error
import Vehicle.Compile.Normalise.Core (MonadNorm)
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Normalise.Simplify (simplifyTensor)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendlyEmptyCtx, prettyVerbose)
import Vehicle.Compile.Print.Error (prettyCompileErrors)
import Vehicle.Compile.Resource (TensorRepresentation)
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface (mkDims, pattern IBoolType, pattern IRatType, pattern ITensorType)
import Vehicle.Data.Code.JSON (JDecl, JProg, convertToJSONDecls)
import Vehicle.Data.Code.JSON qualified as JSON (JProg (..))
import Vehicle.Data.Tensor (TensorShape, shapeOf)
import Vehicle.Data.Variable.Bound.Context.Name (NamedBoundCtx, getNameContext)
import Vehicle.Data.Variable.Bound.Context.Tensor.Class (MonadTensorBoundContext (..))
import Vehicle.Data.Variable.Bound.Level
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))
import Vehicle.Verify.Core (calculatePropertyFilePrefix)
import Vehicle.Verify.Specification (GenericPropertyPlan, PropertyPlan, UserVariableInfo (..))

--------------------------------------------------------------------------------
-- Construction

-- | The witness predicate of a query set: a closed function that takes the values
-- of the user variables, in the order in which they are bound, and evaluates
-- whether they are a true witness for the query set.
data WitnessPredicate = WitnessPredicate
  { witnessPredicateArity :: Int,
    witnessPredicateType :: Type Builtin,
    witnessPredicateBody :: Expr Builtin
  }

-- | Constructs the witness predicate of a query set from its witness condition,
-- which only refers to the user variables, as it is built from the expression
-- written by the user (see `witnessCondition`).
constructWitnessPredicate ::
  (MonadTensorBoundContext m, MonadNorm Builtin m) =>
  Map UserSliceVariable UserVariableInfo ->
  Thunk Builtin ->
  m WitnessPredicate
constructWitnessPredicate userVariables witnessCondition = do
  nameCtx <- getNameContext
  let ctxLv = boundCtxLv nameCtx
  body <- removeDiscardedQuantifiers ctxLv witnessCondition
  let userVariableLevels = fmap toLv (Map.keys userVariables)
  let binders = fmap (userVariableBinder nameCtx) (Map.toList userVariables)
  return
    WitnessPredicate
      { witnessPredicateArity = length binders,
        witnessPredicateType = foldr (Pi mempty) IBoolType binders,
        witnessPredicateBody = foldr (Lam mempty) (bindUserVariables ctxLv userVariableLevels body) binders
      }

-- | Quotes the witness condition, removing the quantifiers that it still
-- contains. As every quantifier that was not discarded by normalisation has
-- been eliminated, and replaced by its body, the remaining quantifiers are
-- ones that normalisation discards, e.g. in a branch of an `if` that is not
-- taken, or in a helper function applied to arguments for which it does not
-- use the quantifier. They cannot be written out, so they are removed by
-- evaluating only the parts of the expression that lead to them, which leaves
-- the rest of the expression as it was written.
removeDiscardedQuantifiers ::
  forall m.
  (MonadTensorBoundContext m, MonadNorm Builtin m) =>
  Lv ->
  Thunk Builtin ->
  m (Expr Builtin)
removeDiscardedQuantifiers initialLv initialValue =
  evalStateT (removeInThunk initialLv initialValue) mempty
  where
    -- The state records whether each declaration seen so far contains a
    -- quantifier, either directly or in one of the declarations that it uses.
    removeInThunk :: Lv -> Thunk Builtin -> StateT (Map Identifier Bool) m (Expr Builtin)
    removeInThunk lv value = do
      let expr = unnormalise lv value
      hasQuantifier <- exprContainsQuantifier expr
      if hasQuantifier
        then removeInValue lv =<< simplifyTensor value
        else return expr

    removeInValue :: Lv -> ForcedValue Builtin -> StateT (Map Identifier Bool) m (Expr Builtin)
    removeInValue lv value = case value of
      VBuiltin b spine
        | isQuantifier b -> quantifierNotDiscarded lv value
        | otherwise -> removeInApp lv (Builtin mempty b) spine
      VFreeVar ident spine -> do
        -- The function was not unfolded, so its body cannot be changed.
        hasQuantifier <- declContainsQuantifier ident
        if hasQuantifier
          then quantifierNotDiscarded lv value
          else removeInApp lv (FreeVar mempty ident) spine
      VBoundVar var spine ->
        removeInApp lv (BoundVar mempty (dbLevelToIndex lv var)) spine
      VRecordAcc recordType record field spine -> do
        recordExpr <- removeInThunk lv record
        removeInApp lv (RecordProj mempty (unnormalise lv recordType) recordExpr field) spine
      VRecord recordType fields ->
        Record mempty (unnormalise lv recordType) <$> traverseRecordFields (removeInThunk lv) (OMap.assocs fields)
      VLam binder closure -> do
        let body = extendClosureWithBound closure binder lv
        bodyExpr <- addNonTensorBinderToContext binder $ removeInThunk (lv + 1) body
        return $ Lam mempty (unnormalise lv binder) bodyExpr
      VPi {} -> quantifierNotDiscarded lv value
      VUniverse {} -> quantifierNotDiscarded lv value

    removeInApp :: Lv -> Expr Builtin -> UnforcedSpine Builtin -> StateT (Map Identifier Bool) m (Expr Builtin)
    removeInApp lv fn spine = normAppList fn <$> traverse (traverse (removeInThunk lv)) spine

    quantifierNotDiscarded :: Lv -> ForcedValue Builtin -> StateT (Map Identifier Bool) m a
    quantifierNotDiscarded lv value =
      developerError $
        "Witness condition contains a quantifier that is not discarded by normalisation:"
          <+> prettyVerbose (unnormalise lv (Forced value) :: Expr Builtin)

    exprContainsQuantifier :: Expr Builtin -> StateT (Map Identifier Bool) m Bool
    exprContainsQuantifier expr
      | getAny (execWriter (traverseBuiltinsM noteQuantifier expr)) = return True
      | otherwise = anyM declContainsQuantifier (Set.toList (freeVarsIn expr))
      where
        noteQuantifier p b args = do
          tell $ Any $ isQuantifier b
          return $ normAppList (Builtin p b) args

    declContainsQuantifier :: Identifier -> StateT (Map Identifier Bool) m Bool
    declContainsQuantifier ident = do
      cached <- gets (Map.lookup ident)
      case cached of
        Just result -> return result
        Nothing -> do
          decl <- getDeclEntry (Proxy @Builtin) ident
          result <- case decl of
            DefFunction _ _ _ _ body -> exprContainsQuantifier body
            DefAbstract {} -> return False
            DefRecord {} -> return False
            DefEnum {} -> return False
          modify (Map.insert ident result)
          return result

    anyM :: (a -> StateT (Map Identifier Bool) m Bool) -> [a] -> StateT (Map Identifier Bool) m Bool
    anyM f = foldr (\x rest -> f x >>= \b -> if b then return True else rest) (return False)

    isQuantifier :: Builtin -> Bool
    isQuantifier b =
      isJust (getExpr accessQuantifyRatTensorBuiltin b)
        || isJust (getExpr accessQuantifyRecordBuiltin b)

-- | Re-indexes an expression in the context at the given level, which only
-- refers to the user variables of the context, so that it lives in the
-- context that consists of only the user variables, in the same order.
bindUserVariables :: Lv -> [Lv] -> Expr Builtin -> Expr Builtin
bindUserVariables ctxLv userVariableLevels = substituteDB 0 $ \ix -> do
  let level = dbIndexToLevel ctxLv ix
  case elemIndex level userVariableLevels of
    Just position -> Left $ dbLevelToIndex (Lv (length userVariableLevels)) (Lv position)
    Nothing -> developerError $ "Witness predicate refers to non-user variable" <+> pretty level

-- | The binder for a user variable, whose type is the tensor that represents
-- it, as records have been erased.
userVariableBinder :: NamedBoundCtx -> (UserSliceVariable, UserVariableInfo) -> Binder Builtin
userVariableBinder nameCtx (userVar, UserVariableInfo {..}) = do
  let name = lookupLvInBoundCtx (toLv userVar) nameCtx
  mkExplicitBinder (tensorType userVariableRep) (fmap (mempty,) name)
  where
    tensorType :: TensorRepresentation () TensorShape -> Type Builtin
    tensorType rep = ITensorType IRatType (mkDims (shapeOf rep))

--------------------------------------------------------------------------------
-- Export

-- | Exported witness predicates, along with the declarations that they use.
data WitnessPredicates = WitnessPredicates
  { -- | The declarations used by the witness predicates, in an order in which
    -- each declaration first occurs after the declarations it refers to. A
    -- declaration may occur more than once. Declarations that are not needed
    -- at runtime, e.g. records, have no JSON.
    usedDeclarations :: [(Identifier, [JDecl])],
    -- | The witness predicates.
    witnessPredicateDecls :: [JDecl]
  }

instance Semigroup WitnessPredicates where
  WitnessPredicates used1 preds1 <> WitnessPredicates used2 preds2 =
    WitnessPredicates (used1 <> used2) (preds1 <> preds2)

instance Monoid WitnessPredicates where
  mempty = WitnessPredicates [] []

-- | Exports the witness predicates in the plan of a property, replacing each
-- with its name, and returns them along with the declarations that they use.
--
-- Witness predicates are named after the property, followed by a `#`, which
-- cannot occur in the name of a declaration written by the user, and the
-- number of witness predicates in the property before it.
exportWitnessPredicates ::
  (MonadPropertyStructure m, MonadError (NonEmpty BackendError) m) =>
  GenericPropertyPlan WitnessPredicate ->
  m (PropertyPlan, WitnessPredicates)
exportWitnessPredicates plan = do
  -- `Compose` traverses the witness predicates of the query sets in order.
  let numbered = snd $ mapAccumL (\index predicate -> (index + 1, (index, predicate))) 0 (Compose (Compose plan))
  exported <- traverse (uncurry exportWitnessPredicate) numbered
  return (getCompose (getCompose (fmap fst exported)), foldMap snd exported)

-- | Exports the witness predicate with the given number, and returns its name
-- along with its declaration and the declarations that it uses.
exportWitnessPredicate ::
  (MonadPropertyStructure m, MonadError (NonEmpty BackendError) m) =>
  Int ->
  WitnessPredicate ->
  m (Name, WitnessPredicates)
exportWitnessPredicate index WitnessPredicate {..} =
  logCompilerSection2 MaxDetail "export of witness predicate" $ do
    PropertyMetaData {..} <- ask
    let (propertyIdent, p) = propertyProvenance
    let name = Text.pack (calculatePropertyFilePrefix propertyAddress) <> "#witness" <> Text.pack (show index)
    let ident = Identifier (modulePath propertyIdent) name
    typ <- eraseTypeSynonymsInExpr witnessPredicateType
    body <- eraseExpr witnessPredicateBody
    let decl = DefFunction p ident (FunctionDecl witnessPredicateArity Nothing) typ body
    logDebug MaxDetail $ "check-function" <+> pretty name <+> "=" <+> prettyFriendlyEmptyCtx body
    usedDecls <- collectDeclarations body
    let convert = do
          jsonDecl <- convertToJSONDecls [decl]
          -- Converted separately, as declarations that are not needed at
          -- runtime, e.g. records, have no JSON.
          jsonUsedDecls <- traverse (\usedDecl -> (identifierOf usedDecl,) <$> convertToJSONDecls [usedDecl]) usedDecls
          return (jsonDecl, jsonUsedDecls)
    result <- (Right <$> convert) `catchError` (return . Left)
    case result of
      Left errs ->
        developerError $
          "Unable to export the witness predicate"
            <+> quotePretty name
            <> line
            <> indent 2 (prettyCompileErrors False errs)
      Right (jsonDecl, jsonUsedDecls) -> do
        return (name, WitnessPredicates jsonUsedDecls jsonDecl)

-- | The witness predicates as a JSON program, in which each declaration only
-- refers to those before it.
witnessPredicatesToJSON :: WitnessPredicates -> JProg
witnessPredicatesToJSON WitnessPredicates {..} =
  JSON.Main $ removeDuplicates mempty usedDeclarations <> witnessPredicateDecls
  where
    -- The order remains one in which each declaration only refers to those
    -- before it, as each declaration first occurs after its dependencies.
    removeDuplicates :: Set Identifier -> [(Identifier, [JDecl])] -> [JDecl]
    removeDuplicates _ [] = []
    removeDuplicates seen ((ident, decl) : decls)
      | ident `Set.member` seen = removeDuplicates seen decls
      | otherwise = decl <> removeDuplicates (Set.insert ident seen) decls

-- | Replaces the derived builtins, the operations of the standard library's
-- type-classes and the type synonyms with their definitions, as the loss
-- function backends do.
eraseExpr :: (MonadLogger m, MonadFreeContext Builtin m) => Expr Builtin -> m (Expr Builtin)
eraseExpr expr = eraseTypeSynonymsInExpr =<< eraseStdlibInstanceOps =<< eraseDerivedBuiltinsInExpr expr

-- | The declarations the expression uses, directly or indirectly, in an order
-- in which each declaration only refers to those before it.
collectDeclarations ::
  forall m.
  (MonadLogger m, MonadFreeContext Builtin m) =>
  Expr Builtin ->
  m [Decl Builtin]
collectDeclarations expr = do
  (_, decls) <- execStateT (traverse_ visit (freeVarsIn expr)) (mempty, [])
  return $ reverse decls
  where
    visit :: Identifier -> StateT (Set Identifier, [Decl Builtin]) m ()
    visit ident = do
      visited <- gets (Set.member ident . fst)
      unless visited $ do
        modify $ \(seen, decls) -> (Set.insert ident seen, decls)
        decl <- lift $ eraseDecl =<< getDeclEntry (Proxy @Builtin) ident
        traverse_ visit (foldMap freeVarsIn (declExprs decl))
        modify $ \(seen, decls) -> (seen, decl : decls)

eraseDecl :: (MonadLogger m, MonadFreeContext Builtin m) => Decl Builtin -> m (Decl Builtin)
eraseDecl = \case
  DefFunction p ident sort typ body -> DefFunction p ident sort <$> eraseTypeSynonymsInExpr typ <*> eraseExpr body
  DefAbstract p ident sort typ -> DefAbstract p ident sort <$> eraseTypeSynonymsInExpr typ
  decl@DefRecord {} -> return decl
  decl@DefEnum {} -> return decl

-- | The expressions in a declaration that may refer to other declarations.
declExprs :: Decl Builtin -> [Expr Builtin]
declExprs = \case
  DefFunction _ _ _ typ body -> [typ, body]
  DefAbstract _ _ _ typ -> [typ]
  DefRecord {} -> []
  DefEnum {} -> []
