{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Vehicle.Compile.Sugar.Resugar.External
  ( Delaborate,
    delab,
  )
where

import Control.Monad (forM)
import Control.Monad.Identity (Identity (runIdentity))
import Data.Bifunctor (Bifunctor (..))
import Data.Bitraversable (Bitraversable (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty (toList)
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set (toList)
import Data.Text (Text, pack)
import Vehicle.Compile.Sugar.Binders
import Vehicle.Compile.Sugar.Core
import Vehicle.Data.AST qualified as V
import Vehicle.Data.AST.Arg
import Vehicle.Data.AST.Expr.Desugared qualified as V
import Vehicle.Data.Builtin.Core.StdlibTypeClassOp
import Vehicle.Data.Builtin.Standard.Core qualified as V
import Vehicle.Data.Tensor (Tensor (..))
import Vehicle.Prelude.Error
import Vehicle.Prelude.Misc (InputOrOutput (..))
import Vehicle.Prelude.Prettyprinter
import Vehicle.Syntax.External.Abs qualified as B
import Vehicle.Syntax.Token

--------------------------------------------------------------------------------
-- Conversion to BNFC AST

delab :: (Show t, Delaborate t bnfc) => t -> bnfc
delab e = runIdentity (delabM e)

--------------------------------------------------------------------------------
-- Implementation

-- | Constraint for the monad stack used by the elaborator.
type MonadDelab m = Monad m

-- * Conversion

class Delaborate t bnfc | t -> bnfc where
  delabM :: (MonadDelab m) => t -> m bnfc

instance Delaborate (V.Module V.Builtin) B.Module where
  delabM (V.Module imports decls) = do
    imports' <- traverse delabM imports
    decls' <- concat <$> traverse delabM decls
    return $ B.DefModule imports' decls'

instance Delaborate V.ImportStatement B.ImportStatement where
  delabM (V.ImportStatement _ (V.ModulePath path)) = case path of
    [] -> developerError "Found an import of a module with an empty path"
    firstFrag : otherFrags -> do
      let otherFrags' = fmap (B.ModulePathFrag . mkToken B.FieldAccess . pack . ('.' :)) otherFrags
      return $ B.Import tokImport (mkToken B.Name (pack firstFrag)) otherFrags'

-- | The result may contain several declarations, as the type of a function is
-- declared separately from its definition.
instance Delaborate (V.Decl V.Builtin) [B.Decl] where
  delabM = \case
    V.DefPostulate (V.DefPostulateInfo _ ident typ) -> do
      -- Not in the user syntax.
      typ' <- delabM typ
      return [B.DefFunType (delabIdentifier ident) tokElemOf typ']
    V.DefNetwork (V.DefNetworkInfo _ ident batchDims parameters inputs outputs) -> do
      parameters' <- traverse delabNameBinder parameters
      let batchDimsOption = [mkNatOption BatchDimensionsOption n | n <- maybeToList batchDims]
      inputs' <- mkPorts Input <$> traverse delabM inputs
      outputs' <- mkPorts Output <$> traverse delabM outputs
      return [mkBlock ["network"] ident parameters' (batchDimsOption <> [inputs', outputs'])]
    V.DefDataset (V.DefDatasetInfo _ ident typ) -> do
      typ' <- delabM typ
      return [mkBlock ["dataset"] ident [] [mkOption TypeOption typ']]
    V.DefParameter (V.DefParameterInfo _ ident sort typ) -> do
      typ' <- delabM typ
      let inferable = case sort of
            V.NonInferable -> []
            V.Inferable -> [mkOption InferableOption (B.Literal (B.BoolLiteral (mkToken B.Boolean "True")))]
      return [mkBlock ["parameter"] ident [] (mkOption TypeOption typ' : inferable)]
    V.DefFunction info -> case V.defFunctionSort info of
      V.TypeDecl -> delabTypeDecl info
      V.FunctionDecl ann -> case ann of
        Nothing -> delabFunctionDecl info
        Just (V.AnnInstance priority) -> (delabInstanceAnn priority :) <$> delabFunctionDecl info
        Just V.AnnProperty -> do
          typ' <- delabM (V.defFunctionType info)
          body' <- delabM (V.defFunctionBody info)
          return [mkBlock ["property"] (V.defFunctionIdentifier info) [] [mkOption TypeOption typ', mkOption DefinitionOption body']]
      V.ProjectionDecl -> delabFunctionDecl info
      V.EnumConstructorDecl -> delabFunctionDecl info
    V.DefRecord info -> do
      delabRecordDecl info
    V.DefEnum (V.DefEnumInfo _ ident cs) -> do
      let constructors = fmap (B.EnumCon . mkToken B.Name . snd) cs
      return [B.DefEnum (mkToken B.TokEnum "enum") (delabIdentifier ident) constructors]

instance Delaborate (V.Expr V.Builtin) B.Expr where
  delabM expr = case expr of
    V.Universe _ -> return $ B.Type (mkToken B.TokType "Type")
    V.Var _ n -> return $ B.Var (delabSymbol n)
    V.Hole _ n -> return $ B.Hole (mkToken B.HoleToken n)
    V.Pi _ t1 t2 -> delabPi t1 t2
    V.Let _ e1 b e2 -> delabLet e1 b e2
    V.Lam _ binder body -> delabLam binder body
    V.App (V.Builtin _ b) args -> delabBuiltin b (NonEmpty.toList args)
    V.App (V.Var _ n) args
      | Just op <- lookupStdlibTypeClassOp n ->
          delabStdlibTypeClassOp op (NonEmpty.toList args)
    V.App fun args -> do
      fun' <- delabM fun
      delabApp fun' (NonEmpty.toList args)
    V.Builtin _ op -> delabBuiltin op []
    V.Record _ fields -> delabRecord fields
    V.RecordAcc _ record field -> delabRecordAccess record field

instance Delaborate (V.Arg V.Builtin) B.Arg where
  delabM arg = do
    let modalities = delabRelevance arg
    e' <- delabM (V.argExpr arg)
    return $ case (V.visibilityOf arg, modalities) of
      (V.Explicit {}, []) -> B.ExplicitArg e'
      (V.Explicit {}, m : ms) -> B.ExplicitArgMods m ms e'
      (V.Implicit {}, []) -> B.ImplicitArg e'
      (V.Implicit {}, m : ms) -> B.ImplicitArgMods m ms e'
      (V.Instance {}, _) -> B.InstanceArg modalities e'

instance Delaborate (V.Binder V.Builtin) B.BasicBinder where
  delabM binder = do
    let n' = delabSymbol $ fromMaybe "_" (V.nameOf binder)
    let m' = delabModalities binder
    t' <- delabM (V.binderValue binder)
    return $ case V.visibilityOf binder of
      V.Explicit -> B.ExplicitBinder m' [n'] tokElemOf t'
      V.Implicit {} -> B.ImplicitBinder m' [n'] tokElemOf t'
      V.Instance {} -> B.InstanceBinder m' [n'] tokElemOf t'

instance Delaborate V.FieldName B.Name where
  delabM (V.FieldName _ name) = return $ mkToken B.Name name

-- | Used for things not in the user-syntax.
cheatDelab :: Text -> B.Expr
cheatDelab n = B.Var (delabSymbol n)

cheatDelabPretty :: (MonadDelab m, Pretty a) => a -> [V.Arg V.Builtin] -> m B.Expr
cheatDelabPretty x = delabApp (rawHead x)

-- | The head used to display a builtin that has no surface syntax, or whose
-- arguments cannot be displayed using its surface syntax.
rawHead :: (Pretty a) => a -> B.Expr
rawHead = cheatDelab . layoutAsText . pretty

delabRelevance :: (V.HasRelevance a) => a -> [B.Modality]
delabRelevance x = case V.relevanceOf x of
  V.Relevant -> []
  V.Irrelevant -> [B.Irrelevant]

delabRecordAccess :: (MonadDelab m) => V.Expr V.Builtin -> V.FieldName -> m B.Expr
delabRecordAccess expr fieldName = do
  let tok = mkToken B.FieldAccess ("." <> V.nameOf fieldName)
  B.RecordAcc <$> delabM expr <*> pure tok

delabNameBinder :: (MonadDelab m) => V.Binder V.Builtin -> m B.NameBinder
delabNameBinder b = case V.binderNamingForm b of
  V.OnlyType {} ->
    developerError $
      "Should not be delaborating the `OnlyType` binder to a `NamedBinder`"
        <> lineIndent ("binder:" <> pretty (show (V.typeOf b)))
  V.NameAndType {} -> B.BasicNameBinder <$> delabM b
  V.OnlyName name _ -> do
    let modalities = delabModalities b
    let finalName = delabSymbol name
    case (V.visibilityOf b, modalities) of
      (V.Explicit, []) -> return $ B.ExplicitNameBinder finalName
      -- There is no syntax for an explicit name binder with modalities (see
      -- the grammar), so we have to display the binder's type as well.
      (V.Explicit, _ : _) -> B.BasicNameBinder <$> delabM b
      (V.Implicit {}, _) -> return $ B.ImplicitNameBinder modalities finalName
      (V.Instance {}, _) -> return $ B.InstanceNameBinder modalities finalName

delabModalities :: V.Binder V.Builtin -> [B.Modality]
delabModalities binder
  | V.isRelevant binder = mempty
  | otherwise = [B.Irrelevant]

delabTypeBinder :: (MonadDelab m) => V.Binder V.Builtin -> m B.TypeBinder
delabTypeBinder b = case V.binderNamingForm b of
  -- There is no syntax for a named binder in a function type without its
  -- type, so we always display the type.
  V.OnlyName {} -> B.BasicTypeBinder <$> delabM b
  V.NameAndType {} -> B.BasicTypeBinder <$> delabM b
  V.OnlyType {} -> do
    let modalities = delabModalities b
    typ <- delabM (V.binderValue b)
    return $ case (V.visibilityOf b, modalities) of
      (V.Explicit, []) -> B.ExplicitTypeBinder typ
      (V.Explicit, m : ms) -> B.ExplicitTypeBinderMods m ms typ
      (V.Implicit {}, []) -> B.ImplicitTypeBinder typ
      (V.Implicit {}, m : ms) -> B.ImplicitTypeBinderMods m ms typ
      (V.Instance {}, _) -> B.InstanceTypeBinder modalities typ

delabLetBinding :: (MonadDelab m) => (V.Binder V.Builtin, V.Expr V.Builtin) -> m B.LetDecl
delabLetBinding (binder, bound) = B.LDecl <$> delabNameBinder binder <*> delabM bound

delabNatLit :: Int -> B.Natural
delabNatLit n = mkToken B.Natural (pack $ show n)

{-
delabRatLit :: Rational -> B.Rational
delabRatLit r = mkToken B.Rational (pack $ show (fromRational r :: Double))
-}
delabSymbol :: Text -> B.Name
delabSymbol = mkToken B.Name

delabIdentifier :: V.Identifier -> B.Name
delabIdentifier (V.Identifier _ n) = mkToken B.Name n

delabApp :: (MonadDelab m) => B.Expr -> [V.Arg V.Builtin] -> m B.Expr
delabApp fun allArgs = go fun <$> traverse delabM (reverse allArgs)
  where
    go fn [] = fn
    go fn (arg : args) = B.App (go fn args) arg

delabBuiltin :: (MonadDelab m) => V.Builtin -> [V.Arg V.Builtin] -> m B.Expr
delabBuiltin fun args = case fun of
  V.BuiltinFunction f -> delabBuiltinFunction f args
  V.BuiltinType t -> delabBuiltinType t args
  V.BuiltinConstructor c -> delabConstructor c args
  V.BuiltinCast c -> delabCast c args
  V.TypeClassOp tc -> delabTypeClassOp tc args
  V.TypeClass t -> delabTypeClass t args
  V.NatInDomainConstraint -> cheatDelabPretty fun args
  V.DerivedFunction f -> delabDerivedFunction f args

delabCast :: (MonadDelab m) => V.BuiltinCast -> [V.Arg V.Builtin] -> m B.Expr
delabCast fun args = case fun of
  V.FromNat {} -> rawDelab
  V.FromRat {} -> rawDelab
  V.FromVectorToList {} -> rawDelab
  where
    rawDelab = cheatDelabPretty fun args

delabDerivedFunction :: (MonadDelab m) => V.DerivedFunction -> [V.Arg V.Builtin] -> m B.Expr
delabDerivedFunction fun args = case fun of
  -- Reverse the arguments to make it un-well typed again
  V.TypeAnn -> delabInfixOp2 B.Ann tokElemOf (reverse args)
  V.QuantifyFinite q -> delabQuantifier q (rawHead fun) args
  V.QuantifyInList q -> do
    let mkIn = case q of
          V.Forall -> B.ForallIn tokForall
          V.Exists -> B.ExistsIn tokExists
    delabOverContainer mkIn (rawHead fun) args
  V.ForeachInList -> delabOverContainer (B.ForeachIn tokForeach) (rawHead fun) args

delabBuiltinFunction :: (MonadDelab m) => V.BuiltinFunction -> [V.Arg V.Builtin] -> m B.Expr
delabBuiltinFunction fun args = case fun of
  V.Not -> delabOp1 B.Not tokNot args
  V.And -> delabInfixOp2 B.And tokAnd args
  V.Or -> delabInfixOp2 B.Or tokOr args
  V.Implies -> delabInfixOp2 B.Impl tokImpl args
  V.If -> delabIf args
  V.Case patterns -> delabCase patterns args
  V.Add _dom -> delabInfixOp2 B.Add tokAdd args
  V.Mul _dom -> delabInfixOp2 B.Mul tokMul args
  V.Neg _dom -> delabOp1 B.Neg tokSub args
  V.Sub _dom -> delabInfixOp2 B.Sub tokSub args
  V.Div _dom -> delabInfixOp2 B.Div tokDiv args
  V.Min _dom -> delabApp (B.Min tokMin) args
  V.Max _dom -> delabApp (B.Max tokMax) args
  V.Pow _dom -> delabInfixOp2 B.Pow tokPow args
  V.Log _dom -> delabApp (B.Log tokLog) args
  V.Exp _dom -> delabApp (B.Exp tokExp) args
  V.QuantifyRatTensor q _ -> delabQuantifier q (rawHead fun) args
  V.QuantifyRecord q -> delabQuantifier q (rawHead fun) args
  V.QuantifyFiniteTensor q -> case q of
    V.Forall -> delabApp (B.QuantifyForallFiniteTensor tokQuantifyForallFiniteTensor) args
    V.Exists -> delabApp (B.QuantifyExistsFiniteTensor tokQuantifyExistsFiniteTensor) args
  V.CompareRatTensor op -> case args of
    [V.isEmptyList . argExpr -> True, _rDims, xs, ys] -> delabCompareReduced op [xs, ys]
    [_pDims, V.isEmptyList . argExpr -> True, xs, ys] -> delabComparePointwise op [xs, ys]
    [xs, ys] -> delabCompareReduced op [xs, ys]
    _ -> cheatDelabPretty op args
  V.CompareIndex op -> delabComparison op args
  V.CompareNat op -> delabComparison op args
  V.FoldList -> delabApp (B.Fold tokFold) args
  V.MapList -> delabApp (B.Map tokMap) args
  V.MapTensor -> delabApp (B.MapTensor tokMapTensor) args
  V.AppendList -> delabApp (B.Append tokAppend) args
  V.AtTensor -> delabInfixOp2 B.At tokAt args
  V.AtVector -> delabInfixOp2 B.At tokAt args
  V.ForeachTensor -> delabForeach (rawHead fun) args
  V.ForeachVector -> delabForeach (rawHead fun) args
  V.ReduceAndTensor -> delabApp (B.ReduceAnd tokReduceAnd) args
  V.ReduceOrTensor -> delabApp (B.ReduceOr tokReduceOr) args
  -- Builtins not yet in the surface syntax.
  V.ReduceAddRatTensor -> delabApp (B.ReduceAdd tokReduceAdd) args
  V.ReduceMulRatTensor -> delabApp (B.ReduceMul tokReduceMul) args
  V.ReduceMaxRatTensor -> delabApp (B.ReduceMax tokReduceMax) args
  V.ReduceMinRatTensor -> delabApp (B.ReduceMin tokReduceMin) args
  V.StackTensor {} -> rawDelab
  V.ConstTensor -> delabApp (B.Const tokConst) args
  V.Iterate -> rawDelab
  V.Transpose -> delabApp (B.Transpose tokTranspose) args
  V.SearchRatTensor {} -> rawDelab
  V.WhereTensor {} -> rawDelab
  V.ReverseList -> rawDelab
  V.EnumToIndex {} -> rawDelab
  V.EnumFromIndex {} -> rawDelab
  where
    rawDelab = cheatDelabPretty fun args

delabBuiltinType :: (MonadDelab m) => V.BuiltinType -> [V.Arg V.Builtin] -> m B.Expr
delabBuiltinType fun args = case fun of
  V.UnitType -> delabApp (B.Unit tokUnit) args
  V.BoolType -> delabApp (B.Bool tokBool) args
  V.RatType -> delabApp (B.Real tokReal) args
  V.IndexType -> delabApp (B.Index tokIndex) args
  V.NatType -> delabApp (B.Nat tokNat) args
  V.ListType -> delabApp (B.List tokList) args
  V.VectorType -> delabApp (B.Vector tokVector) args
  V.TensorType -> delabApp (B.Tensor tokTensor) args
  V.EnumType e -> delabApp (B.Var (delabIdentifier (V.enumIdentifier e))) args
  V.TensorRecordType r -> delabApp (B.Var (delabIdentifier r)) args

delabTypeClass :: (MonadDelab m) => V.TypeClass -> [V.Arg V.Builtin] -> m B.Expr
delabTypeClass tc args = delabApp (B.Var (delabSymbol (layoutAsText $ pretty tc))) args

delabConstructor :: (MonadDelab m) => V.BuiltinConstructor -> [V.Arg V.Builtin] -> m B.Expr
delabConstructor fun args = case fun of
  V.Cons -> delabInfixOp2 B.Cons tokCons args
  V.Nil -> delabApp (B.Nil tokNil) args
  V.UnitLiteral -> return $ B.Literal $ B.UnitLiteral tokUnitLiteral
  V.NatLiteral x -> return $ B.Literal $ B.NatLiteral $ delabNatLit x
  V.IndexTensorLiteral t -> return $ delabTensor t
  V.VectorLiteral -> delabVecLiteral (rawHead fun) args
  V.NatTensorLiteral t -> return $ delabTensor t
  V.RatTensorLiteral t -> return $ delabTensor t
  V.BoolTensorLiteral t -> return $ delabTensor t
  V.EnumTensorLiteral {} -> cheatDelabPretty fun args

delabTensor :: (Pretty a) => Tensor a -> B.Expr
delabTensor t = case t of
  ConstantTensor [] value -> cheat value
  ConstantTensor shape value -> B.App (B.App (cheatDelab "const") (B.ExplicitArg $ cheat value)) (B.ExplicitArg $ cheat shape)
  denseTensor -> cheat denseTensor
  where
    cheat :: (Pretty b) => b -> B.Expr
    cheat = cheatDelab . layoutAsText . pretty

delabTypeClassOp :: (MonadDelab m) => V.TypeClassOp -> [V.Arg V.Builtin] -> m B.Expr
delabTypeClassOp op args = case op of
  V.FromNatTC {} -> cheatDelabPretty op args
  V.FromRatTC {} -> cheatDelabPretty op args
  V.VecLiteralTC {} -> delabVecLiteral (rawHead op) args
  V.TensorTypeTC -> cheatDelabPretty op args

-- | Converts an application of a stdlib type-class operation back into the
-- surface-syntax operator that it was desugared from. This is only possible if
-- the arguments are exactly those that the operator syntax displays, e.g. the
-- two explicit operands of `>`, and otherwise the application is displayed
-- using the name of the type-class operation.
delabStdlibTypeClassOp :: (MonadDelab m) => StdlibTypeClassOp -> [V.Arg V.Builtin] -> m B.Expr
delabStdlibTypeClassOp tcOp args = case tcOp of
  QuantifierTC q -> delabQuantifier q fallbackHead args
  ForeachTC -> delabForeach fallbackHead args
  MapTC -> delabApp (B.Map tokMap) args
  FoldTC -> delabApp (B.Fold tokFold) args
  ToIndexTC -> delabApp fallbackHead args
  FromIndexTC -> delabApp fallbackHead args
  NegTC -> case args of
    [arg] | V.isExplicit arg -> delabOp1 B.Neg tokSub args
    _ -> delabApp fallbackHead args
  _ | not (isBinaryOpArgs args) -> delabApp fallbackHead args
  AddTC -> delabInfixOp2 B.Add tokAdd args
  SubTC -> delabInfixOp2 B.Sub tokSub args
  MulTC -> delabInfixOp2 B.Mul tokMul args
  DivTC -> delabInfixOp2 B.Div tokDiv args
  ComparisonTC op -> delabComparison op args
  AtTC -> delabInfixOp2 B.At tokAt args
  where
    fallbackHead = cheatDelab (stdlibTypeClassOpName tcOp)
    isBinaryOpArgs = \case
      [arg1, arg2] -> V.isExplicit arg1 && V.isExplicit arg2
      _ -> False

delabComparison :: (MonadDelab m) => V.ComparisonOp -> [V.Arg V.Builtin] -> m B.Expr
delabComparison op args = case op of
  V.Eq -> delabInfixOp2 B.Eq tokEq args
  V.Ne -> delabInfixOp2 B.Ne tokNe args
  V.Le -> delabInfixOp2 B.Le tokLe args
  V.Lt -> delabInfixOp2 B.Lt tokLt args
  V.Ge -> delabInfixOp2 B.Ge tokGe args
  V.Gt -> delabInfixOp2 B.Gt tokGt args

delabOp1 :: (MonadDelab m, IsToken token) => (token -> B.Expr -> B.Expr) -> token -> [V.Arg V.Builtin] -> m B.Expr
delabOp1 op tk [arg]
  | V.isExplicit arg = op tk <$> delabM (argExpr arg)
delabOp1 _ tk args = delabApp (cheatDelab $ tkSymbol tk) args

delabInfixOp2 :: (MonadDelab m, IsToken token) => (B.Expr -> token -> B.Expr -> B.Expr) -> token -> [V.Arg V.Builtin] -> m B.Expr
delabInfixOp2 op tk args@[arg1, arg2]
  | all V.isExplicit args = op <$> delabM (argExpr arg1) <*> pure tk <*> delabM (argExpr arg2)
delabInfixOp2 _op tk args
  | null args = delabApp (cheatDelab $ "(" <> tkSymbol tk <> ")") []
  | otherwise = delabApp (cheatDelab $ tkSymbol tk) args

delabIf :: (MonadDelab m) => [V.Arg V.Builtin] -> m B.Expr
delabIf args@[arg1, arg2, arg3]
  | all V.isExplicit args = do
      e1 <- delabM (argExpr arg1)
      e2 <- delabM (argExpr arg2)
      e3 <- delabM (argExpr arg3)
      return $ B.If tokIf e1 tokThen e2 tokElse e3
delabIf args = cheatDelabPretty V.If args

-- | Converts an application of the `Case` builtin back into a case
-- expression. Its implicit and instance arguments are not printed.
delabCase :: (MonadDelab m) => [V.CasePattern] -> [V.Arg V.Builtin] -> m B.Expr
delabCase patterns args = do
  explicitArgs <- traverse (delabM . argExpr) (filter V.isExplicit args)
  case explicitArgs of
    scrutinee : rest | Just alts <- delabAlternatives patterns rest -> do
      return $ B.Case tokCase scrutinee alts
    _ -> cheatDelabPretty (V.Case patterns) args
  where
    delabAlternatives = \cases
      [] [] -> Just []
      (V.CasePatternWildcard _ : ps) (body : es) ->
        (B.CaseAlt (B.CasePatternWildcard tokWildcard) tokArrow body :) <$> delabAlternatives ps es
      (V.CasePatternExpr : ps) (pat : body : es) -> do
        pat' <- case pat of
          B.Var n -> Just (B.CasePatternName n)
          B.Literal l -> Just (B.CasePatternLiteral l)
          _ -> Nothing
        (B.CaseAlt pat' tokArrow body :) <$> delabAlternatives ps es
      _ _ -> Nothing

delabPi :: (MonadDelab m) => V.Binder V.Builtin -> V.Expr V.Builtin -> m B.Expr
delabPi binder body = do
  binder' <- delabTypeBinder binder
  body' <- delabM body
  return $ B.Fun binder' tokArrow body'

-- | Collapses let expressions into a sequence of let declarations
delabLet :: (MonadDelab m) => V.Expr V.Builtin -> V.Binder V.Builtin -> V.Expr V.Builtin -> m B.Expr
delabLet bound binder body = do
  let (otherBoundExprs, foldedBody) = foldLetBinders body
  let boundExprs = (binder, bound) : otherBoundExprs
  binders' <- traverse delabLetBinding boundExprs
  body' <- delabM foldedBody
  return $ B.Let tokLet binders' body'

-- | Collapses consecutative lambda expressions into a sequence of binders
delabLam :: (MonadDelab m) => V.Binder V.Builtin -> V.Expr V.Builtin -> m B.Expr
delabLam binder body = do
  let (foldedBinders, foldedBody) = foldLamBinders binder body
  binders' <- traverse delabNameBinder (binder : foldedBinders)
  body' <- delabM foldedBody
  return $ B.Lam tokLambda binders' tokArrow body'

delabFunctionDecl ::
  (MonadDelab m) =>
  V.DefFunctionInfo (V.Expr V.Builtin) ->
  m [B.Decl]
delabFunctionDecl (V.DefFunctionInfo _ ident _ binderCount typ expr) = do
  let n' = delabIdentifier ident
  let (binders, body) = foldDeclBinders binderCount expr
  defType <- B.DefFunType n' tokElemOf <$> delabM typ
  defExpr <- B.DefFunExpr n' <$> traverse delabNameBinder binders <*> delabM body
  return [defType, defExpr]

delabInstanceAnn :: Maybe V.InstancePriority -> B.Decl
delabInstanceAnn = \case
  Nothing -> B.DefAnn instanceAnn []
  Just priority -> B.DefAnn instanceAnn [B.FieldAssign (delabSymbol DefaultOption) (natLiteral priority)]

delabTypeDecl ::
  (MonadDelab m) =>
  V.DefFunctionInfo (V.Expr V.Builtin) ->
  m [B.Decl]
delabTypeDecl (V.DefFunctionInfo _ ident _ binderCount _ expr) = do
  let (binders, body) = foldDeclBinders binderCount expr
  let n' = delabIdentifier ident
  defType <- B.DefType tokTypeDef n' <$> traverse delabNameBinder binders <*> delabM body
  return [defType]

delabRecordDecl ::
  (MonadDelab m) =>
  V.DefRecordInfo (V.Expr V.Builtin) ->
  m [B.Decl]
delabRecordDecl (V.DefRecordInfo _ ident sort params fields ops) = do
  params' <- traverse delabNameBinder params
  fields' <- forM fields $ \(field, typ) -> do
    field' <- delabM field
    B.BlockField field' tokElemOf <$> delabM typ
  let modifiers = case sort of
        Nothing -> []
        Just V.AnnTensor -> ["tensor"]
        Just V.AnnTypeClass -> ["typeclass"]
  let supports = case Set.toList ops of
        [] -> []
        ops' -> [mkOption SupportsOption (B.VecLiteral tokSeqOpen [B.Var (delabSymbol (pack (show op))) | op <- ops'] tokSeqClose)]
  return [mkBlock (modifiers <> ["record"]) ident params' (fields' <> supports)]

--------------------------------------------------------------------------------
-- Blocks

mkBlock :: [Text] -> V.Identifier -> [B.NameBinder] -> [B.BlockEntry] -> B.Decl
mkBlock keywords ident = B.DefBlock (fmap (mkToken B.TokBlockKeyword) keywords) (delabIdentifier ident)

mkOption :: Text -> B.Expr -> B.BlockEntry
mkOption name = B.BlockOption (delabSymbol name)

mkNatOption :: Text -> Int -> B.BlockEntry
mkNatOption name = mkOption name . natLiteral

natLiteral :: Int -> B.Expr
natLiteral = B.Literal . B.NatLiteral . delabNatLit

-- | The inputs or outputs of a network. If there are several then they are
-- displayed as a single unnamed one whose type is the record generated for them,
-- as their individual types are only stored in the declaration of that record.
mkPorts :: InputOrOutput -> V.NetworkPorts B.Expr -> B.BlockEntry
mkPorts io (V.NetworkPorts typ ports) =
  B.NestedBlock (mkToken B.TokBlockKeyword keyword) (delabSymbol name) $
    mkOption TypeOption typ : maybeToList (fmap (mkOption (codingOption io)) coding)
  where
    keyword = case io of
      Input -> InputKeyword
      Output -> OutputKeyword

    (name, coding) = case ports of
      port :| [] -> (V.portName port, V.codingFunction <$> V.portCoding port)
      _ -> ("_", if null codingFields then Nothing else Just (B.Record codingFields))

    codingFields = mapMaybe mkCodingField (NonEmpty.toList ports)

    mkCodingField port = do
      portCoding <- V.portCoding port
      return $ B.FieldAssign (delabSymbol (V.portName port)) (V.codingFunction portCoding)

-- | Displays a quantifier using the quantifier syntax if its only argument is
-- the lambda being quantified over, and otherwise using the provided head.
delabQuantifier :: (MonadDelab m) => V.Quantifier -> B.Expr -> [V.Arg V.Builtin] -> m B.Expr
delabQuantifier q fallbackHead args = case args of
  [V.RelevantExplicitArg (V.Lam _ binder body)] -> do
    let (binders, foldedBody) = first (binder :) $ foldQuantifierBinders q binder body
    let mkTk = case q of
          V.Forall -> B.Forall tokForall
          V.Exists -> B.Exists tokExists
    binders' <- traverse delabNameBinder binders
    body' <- delabM foldedBody
    return $ mkTk binders' body'
  _ -> delabApp fallbackHead args

-- | Displays a function over a container, e.g. `forallInList`, using the
-- provided `... in ...` syntax if its only arguments are a lambda and the
-- container, and otherwise using the provided head.
delabOverContainer :: (MonadDelab m) => (B.NameBinder -> B.Expr -> B.Expr -> B.Expr) -> B.Expr -> [V.Arg V.Builtin] -> m B.Expr
delabOverContainer mkIn fallbackHead args = case args of
  [V.RelevantExplicitArg (V.Lam _ binder body), V.RelevantExplicitArg container] -> do
    binder' <- delabNameBinder binder
    body' <- delabM body
    container' <- delabM container
    return $ mkIn binder' container' body'
  _ -> delabApp fallbackHead args

-- | Displays a foreach using the foreach syntax if its only argument is the
-- lambda, and otherwise using the provided head.
delabForeach :: (MonadDelab m) => B.Expr -> [V.Arg V.Builtin] -> m B.Expr
delabForeach fallbackHead args = case args of
  [V.RelevantExplicitArg (V.Lam _ binder body)] -> do
    let (foldedBinders, foldedBody) = foldForeachBinders binder body
    binders' <- traverse delabNameBinder (binder : foldedBinders)
    body' <- delabM foldedBody
    return $ B.Foreach tokForeach binders' body'
  _ -> delabApp fallbackHead args

delabRecord :: (MonadDelab m) => V.RecordFields V.Builtin -> m B.Expr
delabRecord fields = do
  fields' <- traverse (bitraverse delabM delabM) fields
  return $ B.Record (fmap (uncurry B.FieldAssign) fields')

delabCompareReduced :: (MonadDelab m) => V.ComparisonOp -> [V.Arg V.Builtin] -> m B.Expr
delabCompareReduced op args = case op of
  V.Eq -> delabInfixOp2 B.Eq tokEq args
  V.Ne -> delabInfixOp2 B.Ne tokNe args
  V.Le -> delabInfixOp2 B.Le tokLe args
  V.Lt -> delabInfixOp2 B.Lt tokLt args
  V.Ge -> delabInfixOp2 B.Ge tokGe args
  V.Gt -> delabInfixOp2 B.Gt tokGt args

delabComparePointwise :: (MonadDelab m) => V.ComparisonOp -> [V.Arg V.Builtin] -> m B.Expr
delabComparePointwise op args = case op of
  V.Eq -> delabInfixOp2 B.EqPoint tokEqPoint args
  V.Ne -> delabInfixOp2 B.NePoint tokNePoint args
  V.Le -> delabInfixOp2 B.LePoint tokLePoint args
  V.Lt -> delabInfixOp2 B.LtPoint tokLtPoint args
  V.Ge -> delabInfixOp2 B.GePoint tokGePoint args
  V.Gt -> delabInfixOp2 B.GtPoint tokGtPoint args

-- | Displays a vector literal using the vector literal syntax if all of its
-- arguments are its explicit elements, and otherwise using the provided head.
delabVecLiteral :: (MonadDelab m) => B.Expr -> [V.Arg V.Builtin] -> m B.Expr
delabVecLiteral fallbackHead args
  | all V.isExplicit args =
      B.VecLiteral tokSeqOpen <$> traverse (delabM . argExpr) args <*> pure tokSeqClose
  | otherwise = delabApp fallbackHead args
