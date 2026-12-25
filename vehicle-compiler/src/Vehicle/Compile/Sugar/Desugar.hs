{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Compile.Sugar.Desugar
  ( elabModule,
    elaborateExpr,
  )
where

import Control.Monad (foldM_, unless)
import Control.Monad.Except (MonadError (..), throwError)
import Control.Monad.Reader (runReaderT)
import Data.Bitraversable (bitraverse)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Semigroup (sconcat)
import Data.Set qualified as Set (insert, member)
import Data.Text (Text, unpack)
import Data.Text qualified as Text
import Data.These (These (..))
import Vehicle.Compile.Error
import Vehicle.Compile.Sugar.Block
import Vehicle.Compile.Sugar.Core
import Vehicle.Data.AST qualified as V
import Vehicle.Data.AST.Expr.Desugared qualified as V
import Vehicle.Data.Builtin.Core.StdlibTypeClassOp
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Builtin.Standard qualified as V
import Vehicle.Data.DifferentiableLogic (tensorLogicName)
import Vehicle.Data.Real (ExtendedRational (..))
import Vehicle.Prelude
import Vehicle.Syntax.External.Abs qualified as B
import Vehicle.Syntax.Parse (generatedNameErrorFix, generatedNameErrorMessage)
import Vehicle.Syntax.Token

--------------------------------------------------------------------------------
-- Partially elaborating declarations

elabModule ::
  (MonadError ParseError m, DesugarableBuiltin Builtin) =>
  ParseLocation ->
  B.Module ->
  m (V.Module Builtin)
elabModule file (B.DefModule imports decls) = flip runReaderT file $ do
  imports' <- traverse elabImportStatement imports
  decls' <- elabDecls decls
  return $ V.Module imports' decls'

elabImportStatement :: (MonadElab m) => B.ImportStatement -> m V.ImportStatement
elabImportStatement (B.Import tk firstFrag otherFrags) = do
  let otherFragTokens = fmap (\(B.ModulePathFrag frag) -> frag) otherFrags
  importProvenance <- mkProvenance tk
  firstFragProvenance <- mkProvenance firstFrag
  otherFragProvenances <- traverse mkProvenance otherFragTokens
  let p = fillInProvenance (importProvenance :| firstFragProvenance : otherFragProvenances)
  -- The other fragments are lexed as field accesses, and so start with a `.`.
  let otherFragStrings = fmap (drop 1 . unpack . tkSymbol) otherFragTokens
  let modulePath = V.ModulePath $ unpack (tkSymbol firstFrag) : otherFragStrings
  return $ V.ImportStatement p modulePath

elabDecls :: (MonadElab m, DesugarableBuiltin Builtin) => [B.Decl] -> m [V.Decl Builtin]
elabDecls = \case
  [] -> return []
  -- Blocks, which may expand to several declarations.
  B.DefBlock keywords name parameters entries : ds -> do
    newDecls <- elabBlock name =<< checkBlock keywords name parameters entries
    (newDecls <>) <$> elabDecls ds
  -- Annotated functions.
  B.DefAnn ann options : ds -> do
    -- The parser rejects all other annotations.
    annotation <- elabInstanceOptions ann options
    case ds of
      B.DefFunType {} : _ -> elabFunctionDecls (Just annotation) ds
      B.DefFunExpr {} : _ -> elabFunctionDecls (Just annotation) ds
      _ -> do
        p <- mkProvenance ann
        throwError $ AnnotationWithNoFunction p (tkSymbol ann)
  B.DefType _ n bs t : ds -> (:) <$> elabTypeDef n bs t <*> elabDecls ds
  B.DefEnum _ name constructors : ds -> (:) <$> elabEnumDefinition name constructors <*> elabDecls ds
  ds@(B.DefFunType {} : _) -> elabFunctionDecls Nothing ds
  ds@(B.DefFunExpr {} : _) -> elabFunctionDecls Nothing ds

-- | Elaborates a list of declarations that starts with a function, which may
-- be made up of two declarations: its type and its body.
elabFunctionDecls ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  Maybe V.FunctionDeclAnnotation ->
  [B.Decl] ->
  m [V.Decl Builtin]
elabFunctionDecls annotation = \case
  B.DefFunType typeName _ t : B.DefFunExpr exprName bs e : ds ->
    (:) <$> elabFunctionDef annotation typeName exprName (Just t) bs e <*> elabDecls ds
  B.DefFunExpr n bs e : ds ->
    (:) <$> elabFunctionDef annotation n n Nothing bs e <*> elabDecls ds
  B.DefFunType n _ _ : _ -> do
    p <- mkProvenance n
    ident <- elabName n
    throwError $ FunctionWithoutDefinition p ident
  ds -> elabDecls ds

--------------------------------------------------------------------------------
-- Blocks

elabBlock ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  B.Name ->
  Block ->
  m [V.Decl Builtin]
elabBlock name block = do
  p <- mkProvenance name
  ident <- elabName name
  case block of
    NetworkDecl network -> elabNetwork name network
    DatasetDecl typ -> do
      typ' <- elabDeclType typ
      return [V.DefDataset (V.DefDatasetInfo p ident typ')]
    ParameterDecl sort typ -> do
      typ' <- elabDeclType typ
      return [V.DefParameter (V.DefParameterInfo p ident sort typ')]
    PropertyDecl maybeType definition ->
      (: []) <$> elabFunctionDef (Just V.AnnProperty) name name maybeType [] definition
    LogicDecl fields -> do
      let typ = V.Var p tensorLogicName
      (: []) <$> elabGenericDefFun p ident (V.FunctionDecl Nothing) typ [] (B.Record fields)
    RecordDecl RecordBlock {..} -> do
      telescope <- elabNameBinders elabExpr recordParameters
      fields <- traverse elabRecordFieldDef recordFields
      return [V.DefRecord (V.DefRecordInfo p ident recordSort telescope fields recordOperations)]

-- | A network is represented as a function from its input to its output. If it
-- has several inputs (or outputs) then a record type with a field for each of
-- them is generated, called `f'Input` (or `f'Output`) for a network `f`.
elabNetwork ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  B.Name ->
  NetworkBlock ->
  m [V.Decl Builtin]
elabNetwork name NetworkBlock {..} = do
  p <- mkProvenance name
  ident <- elabName name
  (inputDecls, inputTyp) <- elabPorts "'Input" (fmap (\input -> (inputName input, inputType input)) networkInputs)
  (outputDecls, outputTyp) <- elabPorts "'Output" (fmap (\output -> (outputName output, outputType output)) networkOutputs)
  let arrow = tkUpdateText "->" name
  typ <- elabDeclType $ B.Fun (B.ExplicitTypeBinder inputTyp) (B.TokArrow (tkLocation arrow, tkSymbol arrow)) outputTyp
  encoding <- elabNetworkEncoding networkInputs
  let network = V.DefNetwork (V.DefNetworkInfo p ident networkBatchDimensions encoding typ)
  return $ inputDecls <> outputDecls <> [network]
  where
    elabPorts suffix = \case
      (_, typ) :| [] -> return ([], typ)
      ports -> do
        let recordName = tkUpdateText (tkSymbol name <> suffix) name
        p <- mkProvenance name
        ident <- elabName recordName
        fields <- traverse elabRecordFieldDef ports
        let record = V.DefRecord (V.DefRecordInfo p ident Nothing [] (NonEmpty.toList fields) [])
        return ([record], B.GeneratedVar (B.GeneratedName (tkLocation recordName, tkSymbol recordName)))

-- | If the network has a single input then its encoding may either be for the
-- whole input, or give the encodings of the input's fields. Otherwise each input
-- is a field of the network's input record.
elabNetworkEncoding ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  NonEmpty NetworkInput ->
  m (Maybe (V.InputEncoding (V.Expr Builtin)))
elabNetworkEncoding = \case
  input :| [] -> traverse (uncurry elabInputEncoding) (inputEncoding input)
  inputs -> do
    let encodings = [(tkSymbol (inputName input), encoder) | input <- NonEmpty.toList inputs, Just (_, encoder) <- [inputEncoding input]]
    fieldEncodings <- traverse (traverse elabExpr) encodings
    return $ V.EncodeFields <$> NonEmpty.nonEmpty fieldEncodings

elabTypeDef ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  B.Name ->
  [B.NameBinder] ->
  B.Expr ->
  m (V.Decl Builtin)
elabTypeDef name binders expr = do
  p <- mkProvenance name
  ident <- elabName name

  typeTyp <- elabTelescopeType binders (tokType 0)
  elabGenericDefFun p ident V.TypeDecl typeTyp binders expr

elabFunctionDef ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  Maybe V.FunctionDeclAnnotation ->
  B.Name ->
  B.Name ->
  Maybe B.Expr ->
  [B.NameBinder] ->
  B.Expr ->
  m (V.Decl Builtin)
elabFunctionDef annotation name1 name2 maybeType binders expr = do
  p <- mkProvenance name1
  ident1 <- elabName name1
  ident2 <- elabName name2

  unless (ident1 == ident2) $ do
    throwError $ FunctionWithMismatchedNames p ident1 ident2

  typ <- case maybeType of
    Just t -> elabDeclType t
    Nothing -> constructUnknownDefType name1 binders

  elabGenericDefFun p ident1 (V.FunctionDecl annotation) typ binders expr

elabEnumDefinition ::
  (MonadElab m) =>
  B.Name ->
  [B.EnumConstructor] ->
  m (V.Decl Builtin)
elabEnumDefinition name constructors = do
  p <- mkProvenance name
  ident <- elabName name
  constructors' <- traverse (\(B.EnumCon c) -> (,tkSymbol c) <$> mkProvenance c) constructors
  return $
    V.DefEnum (V.DefEnumInfo p ident constructors')

elabGenericDefFun ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  V.Provenance ->
  V.Identifier ->
  V.DefFunctionSort ->
  V.Expr Builtin ->
  [B.NameBinder] ->
  B.Expr ->
  m (V.Decl Builtin)
elabGenericDefFun p ident sort t' binders e = do
  -- This is a bit evil, we don't normally store possibly empty set of
  -- binders, but we will use this to indicate the set of LHS variables.
  let body = case binders of
        [] -> e
        _ -> B.Lam tokLambda binders tokArrow e
  e' <- elabDeclType body
  return $
    V.DefFunction (V.DefFunctionInfo p ident sort (length binders) t' e')

-- | A record literal gives the encoders of the fields of the input, as an
-- encoder of the whole input can't be a record.
elabInputEncoding ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  B.Name ->
  B.Expr ->
  m (V.InputEncoding (V.Expr Builtin))
elabInputEncoding optionTk = \case
  B.Record fieldAssigns -> case fieldAssigns of
    [] -> do
      p <- mkProvenance optionTk
      throwError $ EmptyFieldEncodings p
    firstField : otherFields -> do
      foldM_ checkUnique mempty (firstField : otherFields)
      V.EncodeFields <$> traverse elabFieldEncoder (firstField :| otherFields)
  encoder -> V.EncodeInput <$> elabExpr encoder
  where
    elabFieldEncoder (B.FieldAssign field encoder) = (tkSymbol field,) <$> elabExpr encoder

    checkUnique seen (B.FieldAssign field _)
      | tkSymbol field `Set.member` seen = do
          p <- mkProvenance field
          throwError $ DuplicateFieldEncoding p (tkSymbol field)
      | otherwise = return $ Set.insert (tkSymbol field) seen

elabInstanceOptions ::
  (MonadElab m) =>
  B.TokAnnotation ->
  [B.RecordFieldAssign] ->
  m V.FunctionDeclAnnotation
elabInstanceOptions ann annOptions = do
  let assignments = [(name, value) | B.FieldAssign name value <- annOptions]
  options <- checkOptions (BlockHeader (tkSymbol ann) (tkUpdateText (tkSymbol ann) (B.Name (tkLocation ann, mempty)))) [DefaultOption] assignments
  V.AnnInstance <$> traverse readNatOption (lookupOption DefaultOption options)

--------------------------------------------------------------------------------
-- Full elaboration

elabDeclType ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  B.Expr ->
  m (V.Expr Builtin)
elabDeclType = elabExpr

elaborateExpr ::
  (MonadError ParseError m, DesugarableBuiltin Builtin) =>
  ParseLocation ->
  B.Expr ->
  m (V.Expr Builtin)
elaborateExpr file expr = runReaderT (elabExpr expr) file

elabExpr :: (MonadElab m, DesugarableBuiltin Builtin) => B.Expr -> m (V.Expr Builtin)
elabExpr expr = case expr of
  B.Type t -> V.Universe <$> mkProvenance t
  B.Var n -> V.Var <$> mkProvenance n <*> pure (tkSymbol n)
  B.GeneratedVar n -> V.Var <$> mkProvenance n <*> pure (tkSymbol n)
  B.Hole n -> V.mkHole <$> mkProvenance n <*> pure (tkSymbol n)
  B.Literal l -> elabLiteral l
  B.Fun t1 tk t2 -> op2 V.Pi tk (elabTypeBinder elabExpr False t1) (elabExpr t2)
  B.VecLiteral tk1 es _tk2 -> elabVecLiteral tk1 es
  B.App e1 e2 -> elabApp e1 e2
  B.Let tk1 ds e -> elabLet tk1 ds e
  B.Lam tk1 ns _tk2 e -> elabLam tk1 ns e
  B.Record xs -> elabRecord xs
  B.RecordAcc e n -> elabRecordAcc e n
  B.Forall tk1 ns e -> stdlibQuantifier tk1 (stdlibTypeClassOpName (QuantifierTC V.Forall)) ns e
  B.Exists tk1 ns e -> stdlibQuantifier tk1 (stdlibTypeClassOpName (QuantifierTC V.Exists)) ns e
  B.ForallIn tk1 ns e1 e2 -> elabQuantifierIn tk1 V.Forall ns e1 e2
  B.ExistsIn tk1 ns e1 e2 -> elabQuantifierIn tk1 V.Exists ns e1 e2
  B.Foreach tk1 ns e -> elabForeach tk1 ns e
  B.Unit tk -> builtinType V.UnitType tk []
  B.Index tk -> elabUnappliedIndexType tk
  B.Bool tk -> castToTensorType V.BoolType tk
  B.Real tk -> castToTensorType V.RatType tk
  B.Nat tk -> builtinType V.NatType tk []
  B.List tk -> builtinType V.ListType tk []
  B.Vector tk -> builtinType V.VectorType tk []
  B.Tensor tk -> builtinTypeClassOp V.TensorTypeTC tk []
  B.NonCastingTensor tk -> builtinType V.TensorType tk []
  B.NonCastingReal tk -> builtinType V.RatType tk []
  B.NonCastingIndex tk -> builtinType V.IndexType tk []
  B.Nil tk -> constructor V.Nil tk []
  B.Cons e1 tk e2 -> constructor V.Cons tk [e1, e2]
  B.Not tk e -> builtinFunction V.Not tk [e]
  B.Impl e1 tk e2 -> builtinFunction V.Implies tk [e1, e2]
  B.And e1 tk e2 -> builtinFunction V.And tk [e1, e2]
  B.Or e1 tk e2 -> builtinFunction V.Or tk [e1, e2]
  B.Transpose tk -> builtinFunction V.Transpose tk []
  B.If tk1 e1 _ e2 _ e3 -> builtinFunction V.If tk1 [e1, e2, e3]
  B.Case tk e alts -> elabCase tk e alts
  B.Eq e1 tk e2 -> stdlibComparison V.Eq tk e1 e2
  B.Ne e1 tk e2 -> stdlibComparison V.Ne tk e1 e2
  B.Le e1 tk e2 -> stdlibComparison V.Le tk e1 e2
  B.Lt e1 tk e2 -> stdlibComparison V.Lt tk e1 e2
  B.Ge e1 tk e2 -> stdlibComparison V.Ge tk e1 e2
  B.Gt e1 tk e2 -> stdlibComparison V.Gt tk e1 e2
  B.EqPoint e1 tk e2 -> elabComparePointwise V.Eq tk [e1, e2]
  B.NePoint e1 tk e2 -> elabComparePointwise V.Ne tk [e1, e2]
  B.LePoint e1 tk e2 -> elabComparePointwise V.Le tk [e1, e2]
  B.LtPoint e1 tk e2 -> elabComparePointwise V.Lt tk [e1, e2]
  B.GePoint e1 tk e2 -> elabComparePointwise V.Ge tk [e1, e2]
  B.GtPoint e1 tk e2 -> elabComparePointwise V.Gt tk [e1, e2]
  B.Add e1 tk e2 -> stdlibFunction (stdlibTypeClassOpName AddTC) tk [e1, e2]
  B.Sub e1 tk e2 -> stdlibFunction (stdlibTypeClassOpName SubTC) tk [e1, e2]
  B.Mul e1 tk e2 -> stdlibFunction (stdlibTypeClassOpName MulTC) tk [e1, e2]
  B.Div e1 tk e2 -> stdlibFunction (stdlibTypeClassOpName DivTC) tk [e1, e2]
  B.Pow e1 tk e2 -> builtinFunction (V.Pow V.PowRatTensor) tk [e1, e2]
  B.Min tk -> builtinFunction (V.Min V.MinRatTensor) tk []
  B.Max tk -> builtinFunction (V.Max V.MaxRatTensor) tk []
  B.Log tk -> builtinFunction (V.Log V.LogRatTensor) tk []
  B.Exp tk -> builtinFunction (V.Exp V.ExpRatTensor) tk []
  B.Neg tk e -> stdlibFunction (stdlibTypeClassOpName NegTC) tk [e]
  B.AddNat tk -> builtinFunction (V.Add V.AddNat) tk []
  B.MulNat tk -> builtinFunction (V.Mul V.MulNat) tk []
  B.AddRealTensor tk -> builtinFunction (V.Add V.AddRatTensor) tk []
  B.SubRealTensor tk -> builtinFunction (V.Sub V.SubRatTensor) tk []
  B.MulRealTensor tk -> builtinFunction (V.Mul V.MulRatTensor) tk []
  B.DivRealTensor tk -> builtinFunction (V.Div V.DivRatTensor) tk []
  B.NegRealTensor tk -> builtinFunction (V.Neg V.NegRatTensor) tk []
  B.AtVector tk -> builtinFunction V.AtVector tk []
  B.AtTensor tk -> builtinFunction V.AtTensor tk []
  B.ForeachVector tk -> builtinFunction V.ForeachVector tk []
  B.ForeachTensor tk -> builtinFunction V.ForeachTensor tk []
  B.MapList tk -> builtinFunction V.MapList tk []
  B.MapTensor tk -> builtinFunction V.MapTensor tk []
  B.FoldList tk -> builtinFunction V.FoldList tk []
  B.QuantifyForallRealTensor tk -> elabQuantifyRatTensor V.Forall tk []
  B.QuantifyExistsRealTensor tk -> elabQuantifyRatTensor V.Exists tk []
  B.QuantifyForallFiniteTensor tk -> builtinFunction (V.QuantifyFiniteTensor V.Forall) tk []
  B.QuantifyExistsFiniteTensor tk -> builtinFunction (V.QuantifyFiniteTensor V.Exists) tk []
  B.QuantifyForallTensorLike tk -> builtinFunction (V.QuantifyRecord V.Forall) tk []
  B.QuantifyExistsTensorLike tk -> builtinFunction (V.QuantifyRecord V.Exists) tk []
  B.CompareIndexEq tk -> builtinFunction (V.CompareIndex V.Eq) tk []
  B.CompareIndexNe tk -> builtinFunction (V.CompareIndex V.Ne) tk []
  B.CompareIndexLe tk -> builtinFunction (V.CompareIndex V.Le) tk []
  B.CompareIndexLt tk -> builtinFunction (V.CompareIndex V.Lt) tk []
  B.CompareIndexGe tk -> builtinFunction (V.CompareIndex V.Ge) tk []
  B.CompareIndexGt tk -> builtinFunction (V.CompareIndex V.Gt) tk []
  B.CompareNatEq tk -> builtinFunction (V.CompareNat V.Eq) tk []
  B.CompareNatNe tk -> builtinFunction (V.CompareNat V.Ne) tk []
  B.CompareNatLe tk -> builtinFunction (V.CompareNat V.Le) tk []
  B.CompareNatLt tk -> builtinFunction (V.CompareNat V.Lt) tk []
  B.CompareNatGe tk -> builtinFunction (V.CompareNat V.Ge) tk []
  B.CompareNatGt tk -> builtinFunction (V.CompareNat V.Gt) tk []
  B.CompareRatTensorPointwiseEq tk -> elabComparePointwise V.Eq tk []
  B.CompareRatTensorPointwiseNe tk -> elabComparePointwise V.Ne tk []
  B.CompareRatTensorPointwiseLe tk -> elabComparePointwise V.Le tk []
  B.CompareRatTensorPointwiseLt tk -> elabComparePointwise V.Lt tk []
  B.CompareRatTensorPointwiseGe tk -> elabComparePointwise V.Ge tk []
  B.CompareRatTensorPointwiseGt tk -> elabComparePointwise V.Gt tk []
  B.CompareRatTensorReducedEq tk -> elabCompareReduced V.Eq tk []
  B.CompareRatTensorReducedNe tk -> elabCompareReduced V.Ne tk []
  B.CompareRatTensorReducedLe tk -> elabCompareReduced V.Le tk []
  B.CompareRatTensorReducedLt tk -> elabCompareReduced V.Lt tk []
  B.CompareRatTensorReducedGe tk -> elabCompareReduced V.Ge tk []
  B.CompareRatTensorReducedGt tk -> elabCompareReduced V.Gt tk []
  B.At e1 tk e2 -> stdlibFunction (stdlibTypeClassOpName AtTC) tk [e1, e2]
  B.Map tk -> stdlibFunction (stdlibTypeClassOpName MapTC) tk []
  B.Fold tk -> stdlibFunction (stdlibTypeClassOpName FoldTC) tk []
  B.Append tk -> builtinFunction V.AppendList tk []
  B.Const tk -> builtinFunction V.ConstTensor tk []
  B.ReduceOr tk -> builtinFunction V.ReduceOrTensor tk []
  B.ReduceAnd tk -> builtinFunction V.ReduceAndTensor tk []
  B.ReduceAdd tk -> builtinFunction V.ReduceAddRatTensor tk []
  B.ReduceMul tk -> builtinFunction V.ReduceMulRatTensor tk []
  B.ReduceMin tk -> builtinFunction V.ReduceMinRatTensor tk []
  B.ReduceMax tk -> builtinFunction V.ReduceMaxRatTensor tk []
  B.IsTensorType tk -> builtinTypeClass V.IsTensorType tk []
  -- NOTE: we reverse the arguments to make it well-typed.
  B.Ann e tk t -> derivedFunction V.TypeAnn tk [t, e]

elabArg :: (MonadElab m) => B.Arg -> m (V.Arg Builtin)
elabArg = \case
  B.ExplicitArg e -> mkArg mempty V.Explicit <$> elabExpr e
  B.ExplicitArgMods modality modalities e -> mkArg (modality : modalities) V.Explicit <$> elabExpr e
  B.ImplicitArg e -> mkArg mempty (V.Implicit False) <$> elabExpr e
  B.ImplicitArgMods modality modalities e -> mkArg (modality : modalities) (V.Implicit False) <$> elabExpr e
  B.InstanceArg modalities e -> mkArg modalities (V.Instance False) <$> elabExpr e

elabName :: (MonadElab m) => B.Name -> m V.Identifier
elabName n = do
  modl <- getModule
  return $ V.Identifier modl $ tkSymbol n

elabRecordFieldName :: (MonadElab m) => B.Name -> m V.FieldName
elabRecordFieldName tk = do
  p <- mkProvenance tk
  return $ V.FieldName p (tkSymbol tk)

elabRecordFieldAssign :: (MonadElab m) => B.RecordFieldAssign -> m (V.RecordField Builtin)
elabRecordFieldAssign (B.FieldAssign name expr) = do
  (,) <$> elabRecordFieldName name <*> elabExpr expr

elabRecordFieldDef :: (MonadElab m) => (B.Name, B.Expr) -> m (V.RecordField Builtin)
elabRecordFieldDef (name, expr) =
  (,) <$> elabRecordFieldName name <*> elabExpr expr

elabRecord :: (MonadElab m) => [B.RecordFieldAssign] -> m (V.Expr Builtin)
elabRecord xs = do
  fields <- traverse elabRecordFieldAssign xs
  -- I'm struggling to make the left/right braces into tokens as the tokenizer doesn't
  -- seem to recognise them correctly. Hence this very ugly hack.
  -- pL <- mkProvenance tkL
  -- pR <- mkProvenance tkR
  -- let p = V.fillInProvenance (pL :| [pR])
  let p = case fields of
        [] -> mempty
        f : fs -> V.fillInProvenance $ fmap V.provenanceOf (f :| fs)
  return $ V.Record p fields

elabRecordAcc :: (MonadElab m) => B.Expr -> B.FieldAccess -> m (V.Expr Builtin)
elabRecordAcc e field = do
  p <- mkProvenance field
  let fieldName = V.FieldName p $ Text.tail $ tkSymbol field
  r <- elabExpr e
  return $ V.RecordAcc p r fieldName

-- | Elaborates a sequence of binders, where the first is unfolded and the
-- remainder are folded into it.
elabNameBinders ::
  (MonadElab m) =>
  (B.Expr -> m expr) ->
  [B.NameBinder] ->
  m [V.GenericBinder expr]
elabNameBinders elab = \case
  [] -> return []
  d : ds -> do
    d' <- elabNameBinder elab False d
    ds' <- traverse (elabNameBinder elab True) ds
    return $ concatMap NonEmpty.toList (d' : ds')

-- | Elaborates a binder in a position where only a single variable may be bound,
-- e.g. a `let` declaration or a `forall x in xs` quantifier.
elabSingleNameBinder ::
  (MonadElab m, DesugarableBuiltin Builtin) =>
  B.NameBinder ->
  m (V.Binder Builtin)
elabSingleNameBinder binder = do
  binders <- elabNameBinder elabExpr False binder
  case binders of
    b :| [] -> return b
    _ :| (b : _) -> throwError $ MultipleVariablesInSingleBinder (V.provenanceOf b)

elabTypeBinder ::
  (MonadElab m) =>
  (B.Expr -> m expr) ->
  Bool ->
  B.TypeBinder ->
  m (V.GenericBinder expr)
elabTypeBinder elab folded = \case
  B.ExplicitTypeBinder t -> mkBinder elab folded mempty V.Explicit =<< typeBinderNaming t
  B.ExplicitTypeBinderMods m ms t -> mkBinder elab folded (m : ms) V.Explicit =<< typeBinderNaming t
  B.ImplicitTypeBinder t -> mkBinder elab folded mempty (V.Implicit False) =<< typeBinderNaming t
  B.ImplicitTypeBinderMods m ms t -> mkBinder elab folded (m : ms) (V.Implicit False) =<< typeBinderNaming t
  B.InstanceTypeBinder modalities t -> mkBinder elab folded modalities (V.Instance False) =<< typeBinderNaming t
  B.BasicTypeBinder b -> NonEmpty.head <$> elabBasicBinders elab folded b

elabNameBinder ::
  (MonadElab m) =>
  (B.Expr -> m expr) ->
  Bool ->
  B.NameBinder ->
  m (NonEmpty (V.GenericBinder expr))
elabNameBinder elab folded = \case
  B.ExplicitNameBinder n -> pure <$> mkBinder elab folded mempty V.Explicit (This n)
  B.ImplicitNameBinder modalities n -> pure <$> mkBinder elab folded modalities (V.Implicit False) (This n)
  B.InstanceNameBinder modalities n -> pure <$> mkBinder elab folded modalities (V.Instance False) (This n)
  B.BasicNameBinder b -> elabBasicBinders elab folded b

-- | A basic binder may bind multiple names that share a type, e.g. `(i j : A)`,
-- in which case it is expanded into one binder per name. All but the first
-- are marked as folded so that they are printed back together.
elabBasicBinders ::
  (MonadElab m) =>
  (B.Expr -> m expr) ->
  Bool ->
  B.BasicBinder ->
  m (NonEmpty (V.GenericBinder expr))
elabBasicBinders elab folded = \case
  B.ExplicitBinder mods ns _tk typ -> mkBinders elab folded mods V.Explicit ns typ
  B.ImplicitBinder mods ns _tk typ -> mkBinders elab folded mods (V.Implicit False) ns typ
  B.InstanceBinder mods ns _tk typ -> mkBinders elab folded mods (V.Instance False) ns typ

-- | The parser cannot distinguish the named binder `(x : A)` from a bracketed
-- annotation `x : A` (see the note in `External.cf`), so it always parses the
-- latter. An annotated variable in binder position is therefore converted
-- into a named binder here.
--
-- For the same reason the parser cannot reject `(x' : A)`, so it is done here.
typeBinderNaming :: (MonadElab m) => B.Expr -> m (These B.Name B.Expr)
typeBinderNaming = \case
  B.Ann (B.Var n) _tk t -> return $ These n t
  B.Ann (B.GeneratedVar n) _tk _t -> do
    p <- mkProvenance n
    throwError $ RawParseError (Just p) (generatedNameErrorMessage (unpack (tkSymbol n))) (Just generatedNameErrorFix)
  t -> return $ That t

-- re: elabCompareReduced and elabComparePointwise, even though Pointwise and Reduced Tensor Comparisons are distinct in the frontend/user syntax,
-- the compiler moves them to a single representation, V. CompareRatTensor, that is able to handle both pointwise and reduced comparisons
elabCompareReduced :: (MonadElab m, IsToken token) => V.ComparisonOp -> token -> [B.Expr] -> m (V.Expr Builtin)
elabCompareReduced op tk args = do
  p <- mkProvenance tk
  let fn = V.Builtin p (V.BuiltinFunction (V.CompareRatTensor op))
  pDims <- elabExpr $ B.Nil $ mkToken B.TokNil "nil"
  rDims <- elabExpr $ B.Hole $ mkToken B.HoleToken "_rDims"
  let implArgs = [V.implicitIrrelevant pDims, V.implicit rDims]
  explicitArgs <- fmap V.explicit <$> traverse elabExpr args
  return $ V.normAppList fn (implArgs ++ explicitArgs)

elabComparePointwise :: (MonadElab m, IsToken token) => V.ComparisonOp -> token -> [B.Expr] -> m (V.Expr Builtin)
elabComparePointwise op tk args = do
  p <- mkProvenance tk
  let fn = V.Builtin p (V.BuiltinFunction (V.CompareRatTensor op))
  pDims <- elabExpr $ B.Hole $ mkToken B.HoleToken "_pDims"
  rDims <- elabExpr $ B.Nil $ mkToken B.TokNil "nil"
  let implArgs = [V.implicitIrrelevant pDims, V.implicit rDims]
  explicitArgs <- fmap V.explicit <$> traverse elabExpr args
  return $ V.normAppList fn (implArgs ++ explicitArgs)

-- the only thing we need to add when desugaring is the pointwise dims, which is always nil
elabQuantifyRatTensor :: (MonadElab m, IsToken token) => V.Quantifier -> token -> [B.Expr] -> m (V.Expr Builtin)
elabQuantifyRatTensor quant tk args = do
  p <- mkProvenance tk
  let fn = V.Builtin p (V.BuiltinFunction (V.QuantifyRatTensor quant V.TensorDomain))
  pDims <- elabExpr $ B.Nil $ mkToken B.TokNil "nil"
  let implArgs = [V.implicitIrrelevant pDims]
  explicitArgs <- fmap V.explicit <$> traverse elabExpr args
  return $ V.normAppList fn (implArgs ++ explicitArgs)

findRelevance :: [B.Modality] -> V.Relevance
findRelevance ms
  | null ms = V.Relevant
  | otherwise = V.Irrelevant

mkArg :: [B.Modality] -> V.Visibility -> V.Expr Builtin -> V.Arg Builtin
mkArg modalities v = V.Arg v (findRelevance modalities)

mkBinder ::
  (MonadElab m) =>
  (B.Expr -> m expr) ->
  V.BinderFoldingForm ->
  [B.Modality] ->
  V.Visibility ->
  These B.Name B.Expr ->
  m (V.GenericBinder expr)
mkBinder elab folded modalities visibility nameTyp = do
  let relevance = findRelevance modalities
  (form, typ) <- case nameTyp of
    This nameTk -> do
      p <- mkProvenance nameTk
      let name = tkSymbol nameTk
      let typ = mkHole (tkLocation nameTk) $ "typeOf[" <> name <> "]"
      let naming = V.OnlyName name p
      return (naming, typ)
    That typ -> do
      let naming = V.OnlyType
      return (naming, typ)
    These nameTk typ -> do
      p <- mkProvenance nameTk
      let name = tkSymbol nameTk
      let naming = V.NameAndType name p
      return (naming, typ)

  let displayForm = V.BinderDisplayForm form folded
  elabType <- elab typ
  return $ V.Binder displayForm visibility relevance elabType

-- | Constructs one binder per name, all sharing the same type. All but the
-- first are marked as folded so that they are printed back together.
mkBinders ::
  (MonadElab m) =>
  (B.Expr -> m expr) ->
  V.BinderFoldingForm ->
  [B.Modality] ->
  V.Visibility ->
  [B.Name] ->
  B.Expr ->
  m (NonEmpty (V.GenericBinder expr))
mkBinders elab folded modalities visibility names typ = case names of
  [] -> developerError "Parser should not produce a binder with no names"
  n : ns -> do
    b <- mk folded n
    bs <- traverse (mk True) ns
    return (b :| bs)
  where
    mk f name = mkBinder elab f modalities visibility (These name typ)

elabLetDecl :: (MonadElab m, DesugarableBuiltin Builtin) => B.LetDecl -> m (V.Binder Builtin, V.Expr Builtin)
elabLetDecl (B.LDecl b e) = bitraverse elabSingleNameBinder elabExpr (b, e)

-- | Elaborates a case expression to the `Case` builtin applied to the
-- scrutinee and then, for each alternative, its pattern (unless it is a
-- wildcard) followed by its body. Which patterns are valid depends on the
-- type of the scrutinee, and so is checked after type checking.
elabCase :: (MonadElab m, DesugarableBuiltin Builtin) => B.TokCase -> B.Expr -> [B.CaseAlternative] -> m (V.Expr Builtin)
elabCase tk scrutinee alts = do
  (patterns, args) <- unzip <$> traverse elabAlternative alts
  builtinFunction (V.Case patterns) tk (scrutinee : concat args)
  where
    elabAlternative (B.CaseAlt pat _ body) = case pat of
      B.CasePatternName n -> return (V.CasePatternExpr, [B.Var n, body])
      B.CasePatternLiteral l -> return (V.CasePatternExpr, [B.Literal l, body])
      B.CasePatternWildcard tk' -> do
        p <- mkProvenance tk'
        return (V.CasePatternWildcard p, [body])

elabLiteral :: (MonadElab m, DesugarableBuiltin Builtin) => B.Lit -> m (V.Expr Builtin)
elabLiteral = \case
  B.UnitLiteral t -> do
    p <- mkProvenance t
    return $ elabUnitLiteral p
  B.BoolLiteral t -> do
    p <- mkProvenance t
    let b = readBoolLiteral t
    return $ elabBoolLiteral p b
  B.NatLiteral t -> do
    p <- mkProvenance t
    let n = readNatLiteral t
    return $ elabNatLiteral p n
  B.RatLiteral t -> do
    p <- mkProvenance t
    let r = readRat (tkSymbol t)
    return $ elabDecimalLiteral p (Finite r)
  B.InfLiteral tk -> do
    p <- mkProvenance tk
    return $ elabDecimalLiteral p PosInfinity

op2 ::
  (MonadElab m, V.HasProvenance a, V.HasProvenance b, IsToken token) =>
  (V.Provenance -> a -> b -> c) ->
  token ->
  m a ->
  m b ->
  m c
op2 mk t e1 e2 = do
  ce1 <- e1
  ce2 <- e2
  tProv <- mkProvenance t
  let p = V.fillInProvenance (tProv :| [V.provenanceOf ce1, V.provenanceOf ce2])
  return $ mk p ce1 ce2

builtin :: (MonadElab m, IsToken token) => Builtin -> token -> [B.Expr] -> m (V.Expr Builtin)
builtin b t args = do
  tProv <- mkProvenance t
  app (V.Builtin tProv b) <$> traverse elabExpr args

constructor :: (MonadElab m, IsToken token) => V.BuiltinConstructor -> token -> [B.Expr] -> m (V.Expr Builtin)
constructor b = builtin (V.BuiltinConstructor b)

builtinType :: (MonadElab m, IsToken token) => V.BuiltinType -> token -> [B.Expr] -> m (V.Expr Builtin)
builtinType b = builtin (V.BuiltinType b)

builtinTypeClass :: (MonadElab m, IsToken token) => V.TypeClass -> token -> [B.Expr] -> m (V.Expr Builtin)
builtinTypeClass b = builtin (V.TypeClass b)

builtinTypeClassOp :: (MonadElab m, IsToken token) => V.TypeClassOp -> token -> [B.Expr] -> m (V.Expr Builtin)
builtinTypeClassOp b = builtin (V.TypeClassOp b)

builtinFunction :: (MonadElab m, IsToken token) => V.BuiltinFunction -> token -> [B.Expr] -> m (V.Expr Builtin)
builtinFunction b = builtin (V.BuiltinFunction b)

derivedFunction :: (MonadElab m, IsToken token) => V.DerivedFunction -> token -> [B.Expr] -> m (V.Expr Builtin)
derivedFunction b = builtin (V.DerivedFunction b)

stdlibFunction :: (MonadElab m, IsToken token) => V.Name -> token -> [B.Expr] -> m (V.Expr Builtin)
stdlibFunction name tk args = do
  p <- mkProvenance tk
  app (V.Var p name) <$> traverse elabExpr args

castToTensorType :: (MonadElab m, IsToken token) => V.BuiltinType -> token -> m (V.Expr Builtin)
castToTensorType tElem tk = do
  tElem' <- builtinType tElem tk []
  scalarTensorType tk tElem'

-- | The type of tensors of rank zero with the provided type of elements.
scalarTensorType :: (MonadElab m, IsToken token) => token -> V.Expr Builtin -> m (V.Expr Builtin)
scalarTensorType tk tElem = do
  p <- mkProvenance tk
  dims <- constructor V.Nil tk []
  let tTensor = V.Builtin p (V.BuiltinType V.TensorType)
  return $ app tTensor [tElem, dims]

-- | `Index n` is a tensor of indices of rank zero, in the same way that `Bool`
-- and `Real` are tensors of rank zero (see `castToTensorType`).
elabIndexType :: (MonadElab m, IsToken token) => token -> V.Arg Builtin -> m (V.Expr Builtin)
elabIndexType tk size = do
  p <- mkProvenance tk
  let tElem = V.normAppList (V.Builtin p (V.BuiltinType V.IndexType)) [size]
  scalarTensorType tk tElem

-- | `Index` on its own is the function from `n` to `Index n`.
elabUnappliedIndexType :: (MonadElab m, IsToken token) => token -> m (V.Expr Builtin)
elabUnappliedIndexType tk = do
  p <- mkProvenance tk
  natType <- builtinType V.NatType tk []
  body <- elabIndexType tk (mkArg mempty V.Explicit (V.Var p "n"))
  return $ V.Lam p (V.mkExplicitBinder natType (Just (p, "n"))) body

app :: V.Expr Builtin -> [V.Expr Builtin] -> V.Expr Builtin
app fun argExprs = V.normAppList fun args
  where
    args = fmap (mkArg mempty V.Explicit) argExprs

elabVecLiteral :: (MonadElab m, IsToken token) => token -> [B.Expr] -> m (V.Expr Builtin)
elabVecLiteral tk xs = do
  p <- mkProvenance tk
  let tCont = V.Arg (V.Implicit True) V.Relevant (V.mkHole p "tCont")
  let tElem = V.Arg (V.Implicit True) V.Relevant (V.mkHole p "tElem")
  let n = V.Arg (V.Implicit True) V.Relevant (V.Builtin p (V.BuiltinConstructor $ V.NatLiteral (length xs)))
  xs' <- fmap (mkArg mempty V.Explicit) <$> traverse elabExpr xs
  return $ V.normAppList (V.Builtin p (V.TypeClassOp V.VecLiteralTC)) (tCont : tElem : n : xs')

elabApp :: (MonadElab m, DesugarableBuiltin Builtin) => B.Expr -> B.Arg -> m (V.Expr Builtin)
elabApp fun arg = case fun of
  B.Index tk -> elabIndexType tk =<< elabArg arg
  _ -> do
    fun' <- elabExpr fun
    arg' <- elabArg arg
    return $ V.normAppList fun' [arg']

-- | Constructs the type of a declaration whose LHS binds the provided
-- variables, i.e. a sequence of pi types over the binders. The pi types
-- don't appear in the source, so they are given a provenance with no location.
elabTelescopeType :: (MonadElab m, DesugarableBuiltin Builtin) => [B.NameBinder] -> B.Expr -> m (V.Expr Builtin)
elabTelescopeType binders body = do
  p <- V.Provenance mempty <$> getFile
  body' <- elabExpr body
  binders' <- elabNameBinders elabExpr binders
  return $ foldr (V.Pi p) body' binders'

elabLam :: (MonadElab m, DesugarableBuiltin Builtin) => B.TokLambda -> [B.NameBinder] -> B.Expr -> m (V.Expr Builtin)
elabLam tk binders body = do
  p <- mkProvenance tk
  binders' <- elabNamedBinders tk binders
  body' <- elabExpr body
  return $ foldr (V.Lam p) body' binders'

stdlibComparison :: (MonadElab m, IsToken token, DesugarableBuiltin Builtin) => V.ComparisonOp -> token -> B.Expr -> B.Expr -> m (V.Expr Builtin)
stdlibComparison op tk e1 e2 = do
  let Tk tkDetails = toToken tk
  let chainedOrder = case e1 of
        B.Le _ _ e -> Just (V.Le, e)
        B.Lt _ _ e -> Just (V.Lt, e)
        B.Ge _ _ e -> Just (V.Ge, e)
        B.Gt _ _ e -> Just (V.Gt, e)
        B.Eq _ _ e -> Just (V.Eq, e)
        _ -> Nothing
  p <- mkProvenance tk
  case chainedOrder of
    Nothing -> do
      let tcOp = V.Var p (stdlibTypeClassOpName (ComparisonTC op))
      app tcOp <$> traverse elabExpr [e1, e2]
    Just (prevOp, e)
      | not (V.chainable prevOp op) -> do
          throwError $ UnchainableComparisons p prevOp op
      | otherwise -> elabExpr $ B.And e1 (B.TokAnd ((0, 0), mempty)) $ case op of
          V.Le -> B.Le e (B.TokLe tkDetails) e2
          V.Lt -> B.Lt e (B.TokLt tkDetails) e2
          V.Ge -> B.Ge e (B.TokGe tkDetails) e2
          V.Gt -> B.Gt e (B.TokGt tkDetails) e2
          V.Eq -> B.Eq e (B.TokEq tkDetails) e2
          V.Ne -> B.Ne e (B.TokNe tkDetails) e2

stdlibQuantifier ::
  (MonadElab m, IsToken token) =>
  token ->
  V.Name ->
  [B.NameBinder] ->
  B.Expr ->
  m (V.Expr Builtin)
stdlibQuantifier tk name binders body = do
  p <- mkProvenance tk
  let quant = V.Var p name

  binders' <- elabNamedBinders tk binders
  mapM_ (checkQuantifiedBinderIsExplicit tk) binders'
  body' <- elabExpr body

  let mkQuantifier binder newBody =
        V.normAppList
          quant
          [ mkArg mempty V.Explicit (V.Lam p binder newBody)
          ]
  return $ foldr mkQuantifier body' binders'

elabQuantifierIn ::
  (MonadElab m, IsToken token, DesugarableBuiltin Builtin) =>
  token ->
  V.Quantifier ->
  B.NameBinder ->
  B.Expr ->
  B.Expr ->
  m (V.Expr Builtin)
elabQuantifierIn tk q binder container body = do
  p <- mkProvenance tk
  let quantBuiltin = V.DerivedFunction $ V.QuantifyInList q
  binder' <- elabSingleNameBinder binder
  checkQuantifiedBinderIsExplicit tk binder'
  container' <- elabExpr container
  body' <- elabExpr body

  return $
    V.normAppList
      (V.Builtin p quantBuiltin)
      [ mkArg mempty V.Explicit (V.Lam p binder' body'),
        mkArg mempty V.Explicit container'
      ]

elabForeach ::
  (MonadElab m, IsToken token, DesugarableBuiltin Builtin) =>
  token ->
  [B.NameBinder] ->
  B.Expr ->
  m (V.Expr Builtin)
elabForeach tk binders body = do
  p <- mkProvenance tk

  binders' <- elabNamedBinders tk binders
  mapM_ (checkQuantifiedBinderIsExplicit tk) binders'
  body' <- elabExpr body

  let mkForeach binder newBody =
        V.normAppList
          (V.Var p (stdlibTypeClassOpName ForeachTC))
          [ mkArg mempty V.Explicit (V.Lam p binder newBody)
          ]

  return $ foldr mkForeach body' binders'

elabLet :: (MonadElab m, DesugarableBuiltin Builtin) => B.TokLet -> [B.LetDecl] -> B.Expr -> m (V.Expr Builtin)
elabLet tk decls body = do
  p <- mkProvenance tk
  decls' <- traverse elabLetDecl decls
  body' <- elabExpr body
  return $ foldr (insertLet p) body' decls'
  where
    insertLet :: V.Provenance -> (V.Binder Builtin, V.Expr Builtin) -> V.Expr Builtin -> V.Expr Builtin
    insertLet p (binder, bound) = V.Let p bound binder

-- | The variables bound by quantifiers (e.g. `forall`, `exists` and `foreach`)
-- must be explicit, as the quantifier is always applied to an explicit
-- function. A common source of non-explicit binders is mistakenly using
-- `forall {A : Type} . ...` to write a polymorphic type.
checkQuantifiedBinderIsExplicit :: (MonadElab m, IsToken token) => token -> V.Binder Builtin -> m ()
checkQuantifiedBinderIsExplicit tk binder =
  unless (V.isExplicit binder) $
    throwError $
      NonExplicitQuantifiedVariable
        (V.provenanceOf (V.namingForm (V.binderDisplayForm binder)))
        (tkSymbol tk)
        (V.nameOf binder)
        (V.visibilityOf binder)
        (isTypeUniverse (V.typeOf binder))
  where
    isTypeUniverse = \case
      V.Universe {} -> True
      _ -> False

elabNamedBinders :: (MonadElab m, IsToken token, DesugarableBuiltin Builtin) => token -> [B.NameBinder] -> m (NonEmpty (V.Binder Builtin))
elabNamedBinders tk binders = case binders of
  [] -> do
    p <- mkProvenance tk
    throwError $ MissingVariables p (tkSymbol tk)
  (d : ds) -> do
    d' <- elabNameBinder elabExpr False d
    ds' <- traverse (elabNameBinder elabExpr True) ds
    return $ sconcat (d' :| ds')

-- | Constructs a pi type filled with an appropriate number of holes for
--  a definition which has no accompanying type.
-- | The hole for the omitted return type is given the position of the name of
-- the declaration, so that errors about the type are reported there.
constructUnknownDefType :: (MonadElab m, DesugarableBuiltin Builtin) => B.Name -> [B.NameBinder] -> m (V.Expr Builtin)
constructUnknownDefType name binders = elabTelescopeType binders (mkHole (tkLocation name) (tkSymbol name))

mkHole :: (Int, Int) -> Text -> B.Expr
mkHole location name = B.Hole $ B.HoleToken (location, name)
