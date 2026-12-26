{-# OPTIONS_GHC -Wno-orphans #-}

-- | The declarations and expressions that are exported to JSON, so that they
-- can be translated to Python. They are exported both by the loss function
-- backends and in the verification plans, which use them to check the
-- witnesses and counterexamples returned by the solver. They can also be
-- printed, so that what is exported can be read.
module Vehicle.Data.Code.JSON
  ( convertToJSONProg,
    convertToJSONDecls,
    JProg (..),
    JDecl (..),
    JBinder (..),
    JType (..),
    JSort (..),
    JExpr (..),
    JSearchVariable (..),
  )
where

import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadReader, ReaderT (..))
import Data.Aeson (ToJSON (..), genericToJSON)
import Data.List.NonEmpty (NonEmpty (..), (<|))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..), braces, concatWith, hsep, parens, vsep, (<+>))
import Vehicle.Compile.Arity
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude (DeclProvenance, HasProvenance (..), Ix (..))
import Vehicle.Compile.Prelude qualified as S (Arg, Binder, Decl, Expr, GenericDecl (..), GenericExpr (..), GenericProg (..), Prog, mapBinderNamingForm, mapBindingNamingFormName)
import Vehicle.Compile.Prelude.Utils (getNamedBinderInfo)
import Vehicle.Compile.Print
import Vehicle.Data.AST.Decl
  ( DefDatasetInfo (..),
    DefFunctionInfo (..),
    DefNetworkInfo (..),
    DefParameterInfo (..),
    isPropertySort,
  )
import Vehicle.Data.AST.Expr.Scoped (Type, networkFunctionType, substArgs)
import Vehicle.Data.AST.Name (Name)
import Vehicle.Data.AST.Provenance (Provenance)
import Vehicle.Data.AST.Record (FieldName (..))
import Vehicle.Data.Builtin.Core.BasicOperations (ComparisonOp)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard.Core (Builtin (..))
import Vehicle.Data.Builtin.Standard.Core qualified as B
import Vehicle.Data.Builtin.Standard.Normalise ()
import Vehicle.Data.Code.Interface.Args
import Vehicle.Data.Code.Interface.Patterns
import Vehicle.Data.Tensor (ExtendedRatTensor, Tensor (ConstantTensor), pattern ZeroDimTensor)
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Prelude (Doc, GenericArg (..), HasIdentifier (..), HasName (..), HasType (..), Identifier (..), indent, internalIdentifier, jsonOptions, line, resolutionError)
import Vehicle.Prelude.Error (developerError)
import Vehicle.Prelude.Logging.Class

--------------------------------------------------------------------------------
-- Public methods
--------------------------------------------------------------------------------

convertToJSONProg :: (MonadBackend m) => S.Prog Builtin -> m JProg
convertToJSONProg prog =
  logCompilerSection2 MinDetail currentPass $ do
    runFreshNameBoundContextT $
      convertProg prog

-- | Converts declarations, each of which must be closed apart from references
-- to the declarations before it.
convertToJSONDecls :: (MonadBackend m) => [S.Decl Builtin] -> m [JDecl]
convertToJSONDecls decls =
  logCompilerSection2 MaxDetail currentPass $
    runFreshNameBoundContextT $
      convertDecls decls

--------------------------------------------------------------------------------
-- The AST exported to JSON
--------------------------------------------------------------------------------

newtype JProg
  = Main [JDecl]
  deriving stock (Generic)

instance ToJSON JProg where
  toJSON = genericToJSON jsonOptions

data JDecl
  = DefFunction Name Bool JType JExpr
  | DefAbstract Name JSort JType
  deriving stock (Generic)

data JBinder
  = Binder Provenance Name JType
  deriving stock (Show, Generic)

-- | Functions are uncurried: a function type has all of its inputs and a
-- lambda all of its binders, so the output of a `Pi` is never a `Pi` and the
-- body of a `Lam` is never a `Lam`. Build them with `mkPi` and `mkLam`, which
-- maintain this. Currently assumes that there are no partial function applications.
data JType
  = Pi (NonEmpty JType) JType
  | BoolType
  | RatType
  | TensorType JType
  | VectorType JType
  | ListType JType
  | DimensionType
  | DimensionIndexType
  | TypeVar Name [JExpr]
  deriving stock (Show, Generic)

data JSort
  = Network
  | Dataset
  | Parameter
  | Builtin
  deriving stock (Show, Generic)

data JExpr
  = -- Types
    Lam (NonEmpty JBinder) JExpr
  | Var Name [JExpr]
  | Let JExpr JBinder JExpr
  | Record [(Name, JExpr)]
  | RecordAcc JExpr Name [JExpr]
  | BoolTensor (Tensor Bool)
  | BoolNot JExpr
  | BoolAnd JExpr JExpr
  | BoolOr JExpr JExpr
  | BoolImplies JExpr JExpr
  | BoolCompareIndex ComparisonOp JExpr JExpr
  | BoolCompareNat ComparisonOp JExpr JExpr
  | BoolCompareRatTensor ComparisonOp JExpr JExpr JExpr JExpr
  | BoolReduceAnd JExpr
  | BoolReduceOr JExpr
  | BoolIf JExpr JExpr JExpr
  | -- Rational tensors
    RatTensor ExtendedRatTensor
  | NegRatTensor JExpr
  | LogRatTensor JExpr
  | ExpRatTensor JExpr
  | AddRatTensor JExpr JExpr
  | SubRatTensor JExpr JExpr
  | MulRatTensor JExpr JExpr
  | DivRatTensor JExpr JExpr
  | MinRatTensor JExpr JExpr
  | MaxRatTensor JExpr JExpr
  | PowRatTensor JExpr JExpr
  | ReduceAddRatTensor JExpr
  | ReduceMulRatTensor JExpr
  | ReduceMinRatTensor JExpr
  | ReduceMaxRatTensor JExpr
  | ConstTensor JTensorElementType JExpr JExpr
  | StackTensor JTensorElementType [JExpr]
  | ForeachTensor JExpr JExpr
  | MapTensor JExpr JExpr
  | AtTensor JExpr JExpr
  | -- | A search for the minimum of the body over the variables. Directly
    -- nested searches are merged, so that the body of a search is never a
    -- search: build them with `mkSearch`, which maintains this.
    SearchRatTensor (NonEmpty JSearchVariable) JExpr
  | WhereTensor JExpr JExpr JExpr
  | -- Vector
    VectorLiteral [JExpr]
  | AtVector JExpr JExpr
  | ForeachVector JExpr JExpr
  | -- Lists
    ListNil
  | ListCons JExpr JExpr
  | FoldList JExpr JExpr JExpr
  | MapList JExpr JExpr
  | ReverseList JExpr
  | AppendList JExpr JExpr
  | -- Dimensions
    Dimension Int
  | -- | An index, i.e. a tensor of indices of rank zero, which unlike the
    -- other tensors is represented by an integer.
    DimensionIndex Int
  | -- | A tensor of indices of non-zero rank.
    IndexTensor (Tensor Int)
  | Transpose JExpr
  deriving stock (Show, Generic)

-- | A variable of a search, with its dimensions and its lower and upper
-- bounds. They are in the scope of the variables of the search before it, so
-- its bounds may depend on them.
data JSearchVariable
  = SearchVariable JBinder JExpr JExpr JExpr
  deriving stock (Show, Generic)

data JTensorElementType
  = BoolElementType
  | RatElementType
  | IndexElementType
  deriving stock (Show, Generic)

-- | A function type, merged with its output if that is also a function type.
mkPi :: JType -> JType -> JType
mkPi input = \case
  Pi inputs output -> Pi (input <| inputs) output
  output -> Pi (input :| []) output

-- | A lambda, merged with its body if that is also a lambda.
mkLam :: JBinder -> JExpr -> JExpr
mkLam binder = \case
  Lam binders body -> Lam (binder <| binders) body
  body -> Lam (binder :| []) body

-- | A search, merged with its body if that is also a search. As the minimum
-- over `x` of the minimum over `y` is the minimum over `x` and `y`, the merged
-- search has the same value, but can search over its variables jointly.
mkSearch :: JSearchVariable -> JExpr -> JExpr
mkSearch variable = \case
  SearchRatTensor variables body -> SearchRatTensor (variable <| variables) body
  body -> SearchRatTensor (variable :| []) body

instance ToJSON JDecl where
  toJSON = genericToJSON jsonOptions

instance ToJSON JExpr where
  toJSON = genericToJSON jsonOptions

instance ToJSON JType where
  toJSON = genericToJSON jsonOptions

instance ToJSON JSort where
  toJSON = genericToJSON jsonOptions

instance ToJSON JBinder where
  toJSON = genericToJSON jsonOptions

instance ToJSON JSearchVariable where
  toJSON = genericToJSON jsonOptions

instance ToJSON ComparisonOp where
  toJSON = toJSON . show

instance ToJSON JTensorElementType where
  toJSON = toJSON . show

--------------------------------------------------------------------------------
-- Conversion to JExpr
--------------------------------------------------------------------------------

currentPass :: Doc a
currentPass = "conversion to JSON"

type MonadJSON m =
  ( MonadBackend m,
    MonadNameContext m
  )

unsupportedError :: (MonadJSON m, Pretty a) => a -> m b
unsupportedError a = throwError [UnsupportedLossOperation (internalIdentifier "unknown", mempty) Nothing (pretty a)]

dependentTypesError :: (Pretty a) => a -> b
dependentTypesError b = developerError $ "Conversion of" <+> pretty b <+> "is not yet implemented"

--------------------------------------------------------------------------------
-- Programs and declarations

convertProg :: (MonadJSON m) => S.Prog Builtin -> m JProg
convertProg (S.Main decls) = Main <$> convertDecls decls

convertDecls :: (MonadJSON m) => [S.Decl Builtin] -> m [JDecl]
convertDecls = \case
  [] -> return []
  decl : decls -> do
    decl' <- convertDecl decl
    decls' <- convertDecls decls
    return $ maybe decls' (: decls') decl'

convertDecl :: (MonadJSON m) => S.Decl Builtin -> m (Maybe JDecl)
convertDecl decl = flip runReaderT (identifierOf decl, provenanceOf decl) $ case decl of
  S.DefPostulate {} -> developerError "Postulates are not yet supported in JSON conversion"
  S.DefNetwork info -> convertResource Network (defNetworkIdentifier info) (networkFunctionType info)
  S.DefDataset (DefDatasetInfo _ ident typ) -> convertResource Dataset ident typ
  S.DefParameter (DefParameterInfo _ ident _ typ) -> convertResource Parameter ident typ
  S.DefRecord {} -> return Nothing
  S.DefEnum {} -> developerError "Enums should have been erased before JSON conversion"
  S.DefFunction (DefFunctionInfo _ ident sort _ typ body) -> do
    typ' <- convertTypeValue typ
    expr' <- convertExpr body
    return $ Just $ DefFunction (nameOf ident) (isPropertySort sort) typ' expr'
  where
    convertResource resourceSort ident typ = do
      typ' <- convertTypeValue typ
      return $ Just $ DefAbstract (nameOf ident) resourceSort typ'

--------------------------------------------------------------------------------
-- General

type MonadJSONExpr m =
  ( MonadBackend m,
    MonadNameContext m,
    MonadReader DeclProvenance m
  )

ensureUniqueBinderName :: (MonadJSONExpr m) => S.Binder Builtin -> m (S.Binder Builtin)
ensureUniqueBinderName binder = do
  nameSet <- Set.fromList . catMaybes <$> getNameContext
  let result = flip S.mapBinderNamingForm binder $ S.mapBindingNamingFormName $ \name ->
        if name `Set.notMember` nameSet
          then name
          else findUniqueName name 2 nameSet
  logDebug MidDetail $ pretty (nameOf binder) <+> pretty (Set.toList nameSet) <+> pretty (nameOf result)
  return result
  where
    findUniqueName :: Name -> Int -> Set Name -> Name
    findUniqueName name number names = do
      let newName = Text.pack $ Text.unpack name <> show number
      if newName `Set.member` names
        then findUniqueName name (number + 1) names
        else newName

convertBoundVar ::
  (MonadJSONExpr m) =>
  (S.Expr Builtin -> m jvalue1) ->
  (Name -> [jvalue1] -> jvalue2) ->
  Ix ->
  [S.Arg Builtin] ->
  m jvalue2
convertBoundVar convert toVar v args = do
  name <- ixToProperName mempty v
  spine' <- traverse (convert . argExpr) args
  return $ toVar name spine'

convertFreeVar ::
  (MonadJSONExpr m) =>
  (S.Expr Builtin -> m jvalue1) ->
  (Name -> [jvalue1] -> jvalue2) ->
  Identifier ->
  [S.Arg Builtin] ->
  m jvalue2
convertFreeVar convert toVar v args = do
  let name = nameOf v
  spine' <- traverse (convert . argExpr) args
  return $ toVar name spine'

convertRecordAcc ::
  (MonadJSONExpr m) =>
  Type Builtin ->
  S.Expr Builtin ->
  FieldName ->
  [S.Arg Builtin] ->
  m JExpr
convertRecordAcc _typ record field args = do
  record' <- convertExpr record
  spine' <- traverse (convertExpr . argExpr) args
  return $ RecordAcc record' (nameOf field) spine'

--------------------------------------------------------------------------------
-- Types

convertTypeValue :: (MonadJSONExpr m) => Type Builtin -> m JType
convertTypeValue expr = do
  showEntry expr
  result <- case expr of
    S.Universe {} -> resolutionError currentPass "Universe"
    S.Record {} -> resolutionError currentPass "Record"
    S.RecordProj {} -> resolutionError currentPass "RecordProj"
    S.Let {} -> dependentTypesError ("Let" :: String)
    S.Lam {} -> dependentTypesError ("Lam" :: String)
    S.Pi _ binder body -> do
      binder' <- ensureUniqueBinderName binder
      typ' <- convertTypeValue (typeOf binder')
      closure' <- addNameToContext binder $ convertTypeValue body
      return $ mkPi typ' closure'
    S.App fun args -> do
      let args' = NonEmpty.toList args
      case fun of
        S.Builtin _ b -> convertBuiltinType b args'
        S.BoundVar _ v -> convertBoundVar convertExpr TypeVar v args'
        -- Type synonyms have been expanded by this point, so the only applied
        -- free variables in types are records. Their parameters (which may
        -- themselves be types, e.g. `Pair Real Real`, or ones introduced by the
        -- loss type-system for the propositions in their fields) only matter
        -- for type-checking, so they are dropped.
        S.FreeVar _ v -> convertFreeVar convertExpr TypeVar v []
        _ -> developerError "Unexpected type application"
    S.Builtin _ b -> convertBuiltinType b []
    S.BoundVar _ v -> convertBoundVar convertExpr TypeVar v []
    S.FreeVar _ v -> convertFreeVar convertExpr TypeVar v []
  showExit result
  return result

convertBuiltinType :: (MonadJSONExpr m) => Builtin -> [S.Arg Builtin] -> m JType
convertBuiltinType b spine = case b of
  BuiltinType op -> case op of
    B.UnitType -> unsupportedError b
    B.BoolType -> convertNullaryOp b BoolType spine
    B.IndexType -> convertIndexType spine
    B.NatType -> convertNullaryOp b DimensionType spine
    B.RatType -> convertNullaryOp b RatType spine
    B.ListType -> convertListType spine
    B.TensorType -> convertTensorType spine
    B.VectorType -> convertVectorType spine
    B.EnumType {} -> developerError "Enums should have been erased before JSON conversion"
    B.TensorRecordType {} -> developerError "Tensor records should have been erased before JSON conversion"
  _ -> dependentTypesError b

convertIndexType :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JType
convertIndexType spine = case spine of
  (fmap argExpr -> [_t]) -> return DimensionIndexType
  _ -> arityError B.IndexType 1 spine

convertTensorType :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JType
convertTensorType spine = case spine of
  -- An index is a tensor of indices of rank zero, but is represented in the
  -- JSON by the type of indices itself.
  (fmap argExpr -> [t@(IIndexType _), IDimNil]) -> convertTypeValue t
  (fmap argExpr -> [t, _ds]) -> TensorType <$> convertTypeValue t
  _ -> arityError B.TensorType 2 spine

convertVectorType :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JType
convertVectorType spine = case spine of
  (fmap argExpr -> [t, _d]) -> VectorType <$> convertTypeValue t
  _ -> arityError B.VectorType 2 spine

convertListType :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JType
convertListType spine = case spine of
  (fmap argExpr -> [t]) -> ListType <$> convertTypeValue t
  _ -> arityError B.ListType 1 spine

--------------------------------------------------------------------------------
-- Expressions

convertExpr :: (MonadJSONExpr m) => S.Expr Builtin -> m JExpr
convertExpr expr = do
  showEntry expr
  result <- case expr of
    S.Universe {} -> resolutionError currentPass "Universe"
    S.Pi {} -> resolutionError currentPass "Pi"
    S.Let _ bound binder body -> do
      bound' <- convertExpr bound
      binder' <- ensureUniqueBinderName binder
      binder'' <- convertBinder binder'
      body' <- addNameToContext binder' $ convertExpr body
      return $ Let bound' binder'' body'
    S.Record _ _typ fields -> do
      fields' <- traverse (\(k, v) -> (nameOf k,) <$> convertExpr v) fields
      return $ Record fields'
    S.RecordProj _ typ recordVal field -> convertRecordAcc typ recordVal field []
    S.Lam _ binder body -> do
      binder' <- ensureUniqueBinderName binder
      binder'' <- convertBinder binder'
      closure' <- addNameToContext binder' $ convertExpr body
      return $ mkLam binder'' closure'
    S.App fun args -> do
      let args' = NonEmpty.toList args
      case fun of
        S.Builtin _ b -> convertBuiltin b args'
        S.BoundVar _ v -> convertBoundVar convertExpr Var v args'
        S.FreeVar _ v -> convertFreeVar convertExpr Var v args'
        S.RecordProj _ typ recordVal field -> convertRecordAcc typ recordVal field args'
        S.Lam {} -> convertExpr $ substArgs fun $ NonEmpty.toList args
        _ -> do
          funDoc <- prettyFriendlyInCtx fun
          developerError $ "Unexpected expr application:" <+> funDoc
    S.Builtin _ b -> convertBuiltin b []
    S.BoundVar _ v -> convertBoundVar convertExpr Var v []
    S.FreeVar _ v -> convertFreeVar convertExpr Var v []
  showExit result
  return result

convertBinder :: (MonadJSONExpr m) => S.Binder Builtin -> m JBinder
convertBinder binder = do
  let (name, p) = getNamedBinderInfo binder
  typ' <- convertTypeValue (typeOf binder)
  return $ Binder p name typ'

convertBuiltin :: (MonadJSONExpr m) => Builtin -> [S.Arg Builtin] -> m JExpr
convertBuiltin b spine = case b of
  BuiltinType op -> resolutionError currentPass (pretty op)
  BuiltinConstructor op -> case op of
    B.Nil -> convertNil spine
    B.Cons -> convertCons spine
    B.UnitLiteral -> unsupportedError b
    B.BoolTensorLiteral t -> convertNullaryOp b (BoolTensor t) spine
    B.NatTensorLiteral _ -> unsupportedError b
    B.IndexTensorLiteral (ZeroDimTensor i) -> convertNullaryOp b (DimensionIndex i) []
    B.IndexTensorLiteral t -> convertNullaryOp b (IndexTensor t) []
    B.NatLiteral x -> convertNullaryOp b (Dimension x) spine
    B.RatTensorLiteral t -> convertNullaryOp b (RatTensor t) spine
    B.VectorLiteral -> convertVectorLiteral spine
    B.EnumTensorLiteral {} -> developerError "Enums should have been erased before JSON conversion"
  BuiltinFunction op -> case op of
    B.Not -> convertTensorOp1 b BoolNot spine
    B.And -> convertTensorOp2 b BoolAnd spine
    B.Or -> convertTensorOp2 b BoolOr spine
    B.Implies -> convertTensorOp2 b BoolImplies spine
    B.QuantifyRatTensor {} -> developerError "QuantifyRatTensor should not have reached JSON conversion"
    B.QuantifyFiniteTensor {} -> developerError "QuantifyFiniteTensor should have been expanded before JSON conversion"
    B.QuantifyRecord {} -> developerError "QuantifyRecord should not have reached JSON conversion"
    B.Case {} -> developerError "Case expressions are not yet supported after type checking"
    B.EnumToIndex {} -> developerError "Enums should have been erased before JSON conversion"
    B.EnumFromIndex {} -> developerError "Enums should have been erased before JSON conversion"
    B.If -> convertIf spine
    B.CompareIndex cmp -> convertCompareIndex cmp spine
    B.CompareNat cmp -> convertCompareNat cmp spine
    B.CompareRatTensor cmp -> convertCompareRatTensor cmp spine
    B.ReduceAndTensor -> convertTensorReduction b BoolReduceAnd spine
    B.ReduceOrTensor -> convertTensorReduction b BoolReduceOr spine
    B.Neg B.NegRatTensor -> convertTensorOp1 b NegRatTensor spine
    B.Add B.AddRatTensor -> convertTensorOp2 b AddRatTensor spine
    B.Mul B.MulRatTensor -> convertTensorOp2 b MulRatTensor spine
    B.Sub B.SubRatTensor -> convertTensorOp2 b SubRatTensor spine
    B.Div B.DivRatTensor -> convertTensorOp2 b DivRatTensor spine
    B.Min B.MinRatTensor -> convertTensorOp2 b MinRatTensor spine
    B.Max B.MaxRatTensor -> convertTensorOp2 b MaxRatTensor spine
    B.Pow B.PowRatTensor -> convertTensorOp2 b PowRatTensor spine
    B.Log B.LogRatTensor -> convertTensorOp1 b LogRatTensor spine
    B.Exp B.ExpRatTensor -> convertTensorOp1 b ExpRatTensor spine
    B.ReduceAddRatTensor -> convertTensorReduction b ReduceAddRatTensor spine
    B.ReduceMulRatTensor -> convertTensorReduction b ReduceMulRatTensor spine
    B.ReduceMinRatTensor -> convertTensorReduction b ReduceMinRatTensor spine
    B.ReduceMaxRatTensor -> convertTensorReduction b ReduceMaxRatTensor spine
    B.AtTensor -> convertAtTensor spine
    B.ForeachTensor -> convertForeachTensor spine
    B.MapTensor -> convertMapTensor spine
    B.StackTensor -> convertStackTensor spine
    B.ConstTensor -> convertConstTensor spine
    B.Transpose -> convertTranspose convertExpr spine
    B.ForeachVector -> convertForeachVector spine
    B.AtVector -> convertAtVector spine
    B.SearchRatTensor -> convertSearch spine
    B.WhereTensor -> convertWhere spine
    B.FoldList -> convertFoldList spine
    B.MapList -> convertMapList spine
    B.ReverseList -> convertReverseList spine
    B.AppendList -> convertAppendList spine
    -- Dimension operations, not yet converted
    B.Add B.AddNat -> unsupportedError b
    B.Mul B.MulNat -> unsupportedError b
    B.Iterate -> unsupportedError b
  _ -> dependentTypesError b

convertNullaryOp :: (MonadJSONExpr m) => Builtin -> a -> [S.Arg Builtin] -> m a
convertNullaryOp b fn = \case
  [] -> return fn
  spine -> arityError b 0 spine

convertNonNullaryOp ::
  (MonadJSONExpr m, IsArgs args, Pretty fn) =>
  fn ->
  Arity ->
  (args (S.Expr Builtin) -> m a) ->
  [S.Arg Builtin] ->
  m a
convertNonNullaryOp op arity f spine =
  case getExpr accessSpine spine of
    Just args -> f args
    Nothing -> arityError op arity spine

convertNil :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertNil = convertNonNullaryOp B.Nil 1 $
  \(NilArgs _t) ->
    return ListNil

convertCons :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertCons = convertNonNullaryOp B.Cons 3 $
  \(ConsArgs _t v ds) ->
    ListCons <$> convertExpr v <*> convertExpr ds

convertFoldList :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertFoldList = convertNonNullaryOp B.FoldList 5 $
  \(FoldListArgs _a _b f e xs) ->
    FoldList <$> convertExpr f <*> convertExpr e <*> convertExpr xs

convertMapList :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertMapList = convertNonNullaryOp B.MapList 4 $
  \(MapListArgs _a _b f xs) ->
    MapList <$> convertExpr f <*> convertExpr xs

convertReverseList :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertReverseList = convertNonNullaryOp B.ReverseList 2 $
  \(ReverseListArgs _t xs) ->
    ReverseList <$> convertExpr xs

convertAppendList :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertAppendList = convertNonNullaryOp B.AppendList 3 $
  \(AppendListArgs _t xs ys) ->
    AppendList <$> convertExpr xs <*> convertExpr ys

convertTensorOp1 ::
  (MonadJSONExpr m) =>
  Builtin ->
  (JExpr -> JExpr) ->
  [S.Arg Builtin] ->
  m JExpr
convertTensorOp1 b fn = convertNonNullaryOp b 2 $
  \(TensorOp1Args _ x) ->
    fn <$> convertExpr x

convertTensorOp2 ::
  (MonadJSONExpr m) =>
  Builtin ->
  (JExpr -> JExpr -> JExpr) ->
  [S.Arg Builtin] ->
  m JExpr
convertTensorOp2 b fn = convertNonNullaryOp b 3 $
  \(TensorOp2Args _ x y) ->
    fn <$> convertExpr x <*> convertExpr y

convertTensorReduction ::
  (MonadJSONExpr m) =>
  Builtin ->
  (JExpr -> JExpr) ->
  [S.Arg Builtin] ->
  m JExpr
convertTensorReduction b fn = convertNonNullaryOp b 2 $
  \(TensorReductionArgs _ xs) ->
    fn <$> convertExpr xs

convertAtTensor ::
  (MonadJSONExpr m) =>
  [S.Arg Builtin] ->
  m JExpr
convertAtTensor = convertNonNullaryOp B.AtTensor 5 $
  \(AtTensorArgs _t _d _ds xs i) ->
    AtTensor <$> convertExpr xs <*> convertExpr i

convertStackTensor :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertStackTensor = convertNonNullaryOp B.StackTensor 4 $
  \(StackTensorArgs t _d _ds xs) ->
    StackTensor <$> convertTensorElementType t <*> traverse convertExpr xs

convertConstTensor :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertConstTensor = convertNonNullaryOp B.ConstTensor 3 $
  \(ConstTensorArgs t v ds) ->
    ConstTensor <$> convertTensorElementType t <*> convertExpr v <*> convertExpr ds

convertTensorElementType :: (MonadJSONExpr m) => Type Builtin -> m JTensorElementType
convertTensorElementType = \case
  IBoolType -> return BoolElementType
  IRatType -> return RatElementType
  IIndexType _ -> return IndexElementType
  t -> do
    tDoc <- prettyFriendlyInCtx t
    developerError $ "Unexpected tensor element type (should have been monomorphised):" <+> tDoc

convertForeachTensor :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertForeachTensor = convertNonNullaryOp B.ForeachTensor 4 $
  \(ForeachTensorArgs _t d _ds fn) ->
    ForeachTensor <$> convertExpr d <*> convertExpr fn

convertMapTensor :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertMapTensor = convertNonNullaryOp B.MapTensor 5 $
  \(MapTensorArgs _a _b _ds f xs) ->
    MapTensor <$> convertExpr f <*> convertExpr xs

convertVectorLiteral :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertVectorLiteral = convertNonNullaryOp B.VectorLiteral 3 $
  \(VectorLitArgs _t _ xs) ->
    VectorLiteral <$> traverse convertExpr xs

convertAtVector ::
  (MonadJSONExpr m) =>
  [S.Arg Builtin] ->
  m JExpr
convertAtVector = convertNonNullaryOp B.AtVector 4 $
  \(AtVectorArgs _t _d xs i) ->
    AtVector <$> convertExpr xs <*> convertExpr i

convertForeachVector :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertForeachVector = convertNonNullaryOp B.ForeachVector 3 $
  \(ForeachVectorArgs _t d fn) ->
    ForeachVector <$> convertExpr d <*> convertExpr fn

convertIf :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertIf = convertNonNullaryOp B.If 4 $
  \(IfArgs _t c x y) ->
    BoolIf <$> convertExpr c <*> convertExpr x <*> convertExpr y

convertCompareIndex :: (MonadJSONExpr m) => B.ComparisonOp -> [S.Arg Builtin] -> m JExpr
convertCompareIndex op = convertNonNullaryOp (B.CompareIndex op) 4 $
  \(IndexComparisonArgs _n1 _n2 x y) ->
    BoolCompareIndex op <$> convertExpr x <*> convertExpr y

convertCompareNat :: (MonadJSONExpr m) => B.ComparisonOp -> [S.Arg Builtin] -> m JExpr
convertCompareNat op = convertNonNullaryOp (B.CompareNat op) 2 $
  \(Op2Args x y) ->
    BoolCompareNat op <$> convertExpr x <*> convertExpr y

convertCompareRatTensor :: (MonadJSONExpr m) => B.ComparisonOp -> [S.Arg Builtin] -> m JExpr
convertCompareRatTensor op = convertNonNullaryOp (B.CompareRatTensor op) 4 $
  \(TensorComparisonArgs pDims rDims x y) ->
    BoolCompareRatTensor op <$> convertExpr pDims <*> convertExpr rDims <*> convertExpr x <*> convertExpr y

convertTranspose ::
  (MonadJSONExpr m) =>
  (S.Expr Builtin -> m JExpr) ->
  [S.Arg Builtin] ->
  m JExpr
convertTranspose convert spine = case getExpr accessSpine spine of
  Just (TransposeTensorArgs _t _ds xs) -> Transpose <$> convert xs
  Nothing -> arityError B.Transpose 3 spine

convertSearch :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertSearch = convertNonNullaryOp B.SearchRatTensor 4 $
  \(SearchRatTensorArgs dims lowerBound upperBound fn) -> case fn of
    S.Lam _ binder body -> do
      dims' <- convertExpr dims
      lowerBound' <- convertExpr lowerBound
      upperBound' <- convertExpr upperBound
      binder' <- ensureUniqueBinderName binder
      binder'' <- convertBinder binder'
      body' <- addNameToContext binder' $ convertExpr body
      return $ mkSearch (SearchVariable binder'' dims' lowerBound' upperBound') body'
    _ -> developerError "Malformed search operation"

convertWhere :: (MonadJSONExpr m) => [S.Arg Builtin] -> m JExpr
convertWhere = convertNonNullaryOp B.WhereTensor 3 $
  \(WhereTensorArgs _dims input cond value) -> do
    WhereTensor <$> convertExpr input <*> convertExpr cond <*> convertExpr value

arityError :: (MonadBackend m, Pretty fn) => fn -> Arity -> [S.Arg Builtin] -> m a
arityError fun arity explicitArgs =
  developerError $
    "Number of args is different from expected arity:"
      <> line
      <> indent
        2
        ( "fun:"
            <+> pretty fun
            <> line
            <> "fun-arity:"
            <+> pretty arity
            <> line
            <> "args-len:"
            <+> prettyVerbose (length explicitArgs)
            <> line
            <> "args:"
            <+> prettyVerbose explicitArgs
        )

showEntry :: (MonadJSONExpr m) => S.Expr Builtin -> m ()
showEntry e = do
  logDebug MaxDetail $ "json-enter:" <+> prettyVerbose e
  incrCallDepth

showExit :: (MonadJSONExpr m) => a -> m ()
showExit _e = do
  logDebug MaxDetail "json-exit"
  decrCallDepth

--------------------------------------------------------------------------------
-- Printing
--------------------------------------------------------------------------------

-- The programs exported to JSON are printed in a syntax resembling Vehicle's,
-- so that what is exported can be read (e.g. in the golden tests). Every field
-- of the AST is printed. Those that would not be explicit arguments in Vehicle
-- (the element types of tensors, the sizes iterated over, the dimensions of
-- comparisons and the names of searches) are printed in braces directly after
-- the name of the operation, e.g. `const{Real} 0.0 dims`.

instance Pretty JProg where
  pretty (Main decls) = concatWith (\x y -> x <> line <> line <> y) (fmap pretty decls)

instance Pretty JDecl where
  pretty = \case
    DefFunction name isProperty typ body ->
      vsep $
        if isProperty
          then
            [ "property" <+> pretty name <> ":",
              indent 2 $ "type =" <+> pretty typ,
              indent 2 $ "definition =" <+> prettyExpr lowestLevel body
            ]
          else
            [ pretty name <+> ":" <+> pretty typ <> ";",
              pretty name <+> "=" <+> prettyExpr lowestLevel body
            ]
    DefAbstract name sort typ ->
      vsep
        [ pretty sort <+> pretty name <> ":",
          indent 2 $ "type =" <+> pretty typ
        ]

instance Pretty JSort where
  pretty = \case
    Network -> "network"
    Dataset -> "dataset"
    Parameter -> "parameter"
    Builtin -> "builtin"

instance Pretty JBinder where
  pretty (Binder _ name typ) = parens (pretty name <+> ":" <+> pretty typ)

instance Pretty JSearchVariable where
  pretty (SearchVariable binder dims lower upper) =
    pretty binder <+> braces (prettyExpr lowestLevel dims) <+> "in" <+> "[" <> prettyExpr lowestLevel lower <> "," <+> prettyExpr lowestLevel upper <> "]"

instance Pretty JType where
  pretty = prettyType lowestLevel

instance Pretty JExpr where
  pretty = prettyExpr lowestLevel

instance Pretty JTensorElementType where
  pretty = \case
    BoolElementType -> "Bool"
    RatElementType -> "Real"
    IndexElementType -> "Index"

-- | The precedence of the context that is being printed in: an expression is
-- wrapped in parentheses when its own precedence is lower.
type Precedence = Int

lowestLevel, impliesLevel, orLevel, andLevel, compareLevel, consLevel, addLevel, mulLevel, negLevel, powLevel, atLevel, appLevel, atomLevel :: Precedence
lowestLevel = 0
impliesLevel = 1
orLevel = 2
andLevel = 3
compareLevel = 4
consLevel = 5
addLevel = 6
mulLevel = 7
negLevel = 8
powLevel = 9
atLevel = 10
appLevel = 11
atomLevel = 12

prettyType :: Precedence -> JType -> Doc a
prettyType p = \case
  Pi inputs output ->
    parensIf (p > lowestLevel) $
      hsep [prettyType (lowestLevel + 1) input <+> "->" | input <- NonEmpty.toList inputs] <+> prettyType lowestLevel output
  BoolType -> "Bool"
  RatType -> "Real"
  TensorType t -> prettyApp p "Tensor" [prettyType atomLevel t]
  VectorType t -> prettyApp p "Vector" [prettyType atomLevel t]
  ListType t -> prettyApp p "List" [prettyType atomLevel t]
  DimensionType -> "Nat"
  DimensionIndexType -> "Index"
  TypeVar name spine -> prettyApp p (pretty name) (fmap (prettyExpr atomLevel) spine)

prettyExpr :: Precedence -> JExpr -> Doc a
prettyExpr p = \case
  Lam binders body ->
    parensIf (p > lowestLevel) $
      "\\" <> hsep (fmap pretty (NonEmpty.toList binders)) <+> "->" <+> prettyExpr lowestLevel body
  Let bound binder body ->
    parensIf (p > lowestLevel) $
      "let" <+> pretty binder <+> "=" <+> prettyExpr lowestLevel bound <+> "in" <+> prettyExpr lowestLevel body
  Var name spine -> app (pretty name) spine
  Record fields -> "{" <> commaSep [pretty name <+> "=" <+> prettyExpr lowestLevel value | (name, value) <- fields] <> "}"
  RecordAcc record field spine -> app (prettyExpr atomLevel record <> "." <> pretty field) spine
  BoolTensor t -> prettyTensorLiteral p t
  BoolNot e -> app "not" [e]
  BoolAnd e1 e2 -> infixR andLevel "and" e1 e2
  BoolOr e1 e2 -> infixR orLevel "or" e1 e2
  BoolImplies e1 e2 -> infixR impliesLevel "=>" e1 e2
  BoolCompareIndex op e1 e2 -> infixN compareLevel (pretty op) e1 e2
  BoolCompareNat op e1 e2 -> infixN compareLevel (pretty op) e1 e2
  BoolCompareRatTensor op pointwiseDims reduceDims e1 e2 ->
    app (pretty op <+> implicits [pointwiseDims] <> implicits [reduceDims]) [e1, e2]
  BoolReduceAnd xs -> app "reduceAnd" [xs]
  BoolReduceOr xs -> app "reduceOr" [xs]
  BoolIf c e1 e2 ->
    parensIf (p > lowestLevel) $
      "if" <+> prettyExpr lowestLevel c <+> "then" <+> prettyExpr lowestLevel e1 <+> "else" <+> prettyExpr lowestLevel e2
  RatTensor t -> prettyTensorLiteral p t
  NegRatTensor e -> parensIf (p > negLevel) $ "-" <+> prettyExpr powLevel e
  LogRatTensor e -> app "log" [e]
  ExpRatTensor e -> app "exp" [e]
  AddRatTensor e1 e2 -> infixL addLevel "+" e1 e2
  SubRatTensor e1 e2 -> infixL addLevel "-" e1 e2
  MulRatTensor e1 e2 -> infixL mulLevel "*" e1 e2
  DivRatTensor e1 e2 -> infixL mulLevel "/" e1 e2
  MinRatTensor e1 e2 -> app "min" [e1, e2]
  MaxRatTensor e1 e2 -> app "max" [e1, e2]
  PowRatTensor e1 e2 -> infixR powLevel "^" e1 e2
  ReduceAddRatTensor xs -> app "reduceAdd" [xs]
  ReduceMulRatTensor xs -> app "reduceMul" [xs]
  ReduceMinRatTensor xs -> app "reduceMin" [xs]
  ReduceMaxRatTensor xs -> app "reduceMax" [xs]
  ConstTensor t c ds -> app ("const" <> braces (pretty t)) [c, ds]
  StackTensor t xs -> prettyApp p ("stack" <> braces (pretty t)) [prettyListLiteral xs]
  ForeachTensor d fn -> app ("foreach" <+> implicits [d]) [fn]
  MapTensor f xs -> app "mapTensor" [f, xs]
  AtTensor xs i -> infixL atLevel "!" xs i
  SearchRatTensor variables body ->
    parensIf (p > lowestLevel) $
      "search" <+> commaSep (fmap pretty (NonEmpty.toList variables)) <+> "->" <+> prettyExpr lowestLevel body
  WhereTensor input cond value -> app "where" [input, cond, value]
  VectorLiteral xs -> prettyApp p "vector" [prettyListLiteral xs]
  AtVector xs i -> app "atVector" [xs, i]
  ForeachVector d fn -> app ("foreachVector" <+> implicits [d]) [fn]
  ListNil -> prettyListLiteral []
  expr@(ListCons x xs) -> case listElements expr of
    Just elements -> prettyListLiteral elements
    Nothing -> infixR consLevel "::" x xs
  FoldList f e xs -> app "fold" [f, e, xs]
  MapList f xs -> app "map" [f, xs]
  ReverseList xs -> app "reverse" [xs]
  AppendList xs ys -> infixR consLevel "++" xs ys
  Dimension d -> pretty d
  DimensionIndex i -> pretty i
  IndexTensor t -> prettyTensorLiteral p t
  Transpose xs -> app "transpose" [xs]
  where
    app fun args = prettyApp p fun (fmap (prettyExpr atomLevel) args)
    implicits args = braces $ commaSep (fmap (prettyExpr lowestLevel) args)
    infixL level op e1 e2 = parensIf (p > level) $ prettyExpr level e1 <+> op <+> prettyExpr (level + 1) e2
    infixR level op e1 e2 = parensIf (p > level) $ prettyExpr (level + 1) e1 <+> op <+> prettyExpr level e2
    infixN level op e1 e2 = parensIf (p > level) $ prettyExpr (level + 1) e1 <+> op <+> prettyExpr (level + 1) e2

-- | The elements of a list, if it is built from `ListCons` and `ListNil` alone.
listElements :: JExpr -> Maybe [JExpr]
listElements = \case
  ListNil -> Just []
  ListCons x xs -> (x :) <$> listElements xs
  _ -> Nothing

prettyListLiteral :: [JExpr] -> Doc a
prettyListLiteral xs = "[" <> commaSep (fmap (prettyExpr lowestLevel) xs) <> "]"

prettyTensorLiteral :: (Pretty e) => Precedence -> Tensor e -> Doc a
prettyTensorLiteral p t = case t of
  -- Printed as an application of `const`.
  ConstantTensor (_ : _) _ -> parensIf (p > appLevel) (pretty t)
  _ -> pretty t

prettyApp :: Precedence -> Doc a -> [Doc a] -> Doc a
prettyApp p fun = \case
  [] -> fun
  args -> parensIf (p > appLevel) $ hsep (fun : args)

commaSep :: [Doc a] -> Doc a
commaSep = concatWith (\x y -> x <> "," <+> y)

parensIf :: Bool -> Doc a -> Doc a
parensIf b doc = if b then parens doc else doc
