module Vehicle.Backend.ITP.Agda
  ( AgdaOptions (..),
    compileProgToAgda,
    writeAgdaFile,
  )
where

import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (MonadIO (..))
import Data.Foldable (fold)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (catMaybes, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Version (makeVersion)
import GHC.Real (denominator, numerator)
import GHC.Stack (HasCallStack)
import Prettyprinter hiding (hcat, hsep, vcat, vsep)
import System.FilePath (takeBaseName)
import Vehicle.Backend.ITP.Core (ComparisonType (..), FiniteQuantifierArgs (..), builtinAppArgs, decideIfPointwiseOrReductionComparison, finiteQuantifierBinderAndBody, getFiniteQuantifierArgs, indexQuantifierSize, isScalarBoolTensorType, scalarEnumTensorType, scalarIndexTensorTypeSize, scalarTensorRecordType, unsupportedBuiltinFeature, unsupportedQuantifierArgsFeature)
import Vehicle.Backend.Prelude
import Vehicle.Compile.CapitaliseTypeNames (capitaliseTypeNames)
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Compile.Sugar.Binders
import Vehicle.Data.AST.Expr.Scoped ()
import Vehicle.Data.Builtin.Decidability
import Vehicle.Data.Builtin.Standard (BuiltinType (..))
import Vehicle.Data.Builtin.Standard hiding (TensorType)
import Vehicle.Data.Code.Interface (pattern IDimNil)
import Vehicle.Data.Real
import Vehicle.Data.Tensor (Tensor, TensorShape, foldMapTensor, pattern ZeroDimTensor)
import Vehicle.Data.Universe (UniverseLevel (..))
import Vehicle.Data.Variable.Bound.Context.Name

--------------------------------------------------------------------------------
-- Agda-specific options

data AgdaOptions = AgdaOptions
  { verificationCache :: Maybe FilePath,
    output :: Maybe FilePath,
    moduleName :: Maybe String
  }

compileProgToAgda :: (MonadBackend m) => Prog DecidabilityBuiltin -> AgdaOptions -> m (Doc a)
compileProgToAgda prog options =
  logCompilerSection2 MinDetail currentPhase $ do
    logDebug MaxDetail $ prettyExternal prog
    prog2 <- capitaliseTypeNames prog
    programDoc <- runFreshNameBoundContextT $ compileProg options prog2
    let programStream = layoutPretty defaultLayoutOptions programDoc
    -- Collects dependencies by first discarding precedence info and then
    -- folding using Set Monoid
    let progamDependencies = fold (reAnnotateS fst programStream)

    let nameOfModule = Text.pack $ case moduleName options of
          Just name -> name
          _ -> maybe "Spec" takeBaseName (output options)

    let agdaProgram =
          unAnnotate
            ( (vsep2 :: [Code] -> Code)
                [ optionStatements ["allow-exec"],
                  importStatements progamDependencies,
                  moduleHeader nameOfModule,
                  programDoc
                ]
            )

    return agdaProgram

writeAgdaFile ::
  (MonadLogger m, MonadIO m, MonadStdIO m) =>
  Maybe FilePath ->
  Doc a ->
  m ()
writeAgdaFile = writeResultToFile (Just agdaOutputFormat)

agdaOutputFormat :: ExternalOutputFormat
agdaOutputFormat =
  ExternalOutputFormat
    { formatName = "Agda",
      formatVersion = Just $ makeVersion [2, 6, 2],
      commentStyle = Line "--"
    }

--------------------------------------------------------------------------------
-- Debug functions

type MonadAgdaCompile m =
  ( MonadBackend m,
    MonadNameContext m
  )

logEntry :: (MonadAgdaCompile m) => Expr DecidabilityBuiltin -> m ()
logEntry e = do
  incrCallDepth
  ctx <- getNameContext
  logDebug MaxDetail $ "compile-entry" <+> prettyExternal (WithContext e ctx)

logExit :: (MonadAgdaCompile m) => Code -> m ()
logExit e = do
  logDebug MaxDetail $ "compile-exit " <+> e
  decrCallDepth

--------------------------------------------------------------------------------
-- Modules

-- | All possible Agda modules the program may depend on.
data Dependency
  = -- Vehicle Agda library (hopefully will migrate these with time)
    VehicleCore
  | VehicleUtils
  | DataTensor
  | DataTensorInstances
  | DataTensorAll
  | DataTensorAny
  | -- Standard library
    DataUnit
  | DataEmpty
  | DataProduct
  | DataSum
  | DataNat
  | DataNatInstances
  | DataNatDivMod
  | DataInteger
  | DataIntegerInstances
  | DataIntegerDivMod
  | DataRat
  | DataRatInstances
  | DataBool
  | DataBoolInstances
  | DataFin
  | DataFinBase
  | DataFinAll
  | DataFinAny
  | DataList
  | DataListInstances
  | DataListAll
  | DataListAny
  | DataVector
  | DataVectorInstances
  | DataProductNary
  | FunctionBase
  | PropEquality
  | RelNullary
  | RelNullaryDecidable
  deriving stock (Eq, Ord)

instance Pretty Dependency where
  pretty = \case
    VehicleCore -> "Vehicle"
    VehicleUtils -> "Vehicle.Utils"
    DataTensor -> "Vehicle.Data.Tensor as" <+> tensorQualifier
    DataTensorInstances -> "Vehicle.Data.Tensor.Instances"
    DataTensorAll -> "Vehicle.Data.Tensor.Relation.Unary.All as" <+> tensorQualifier
    DataTensorAny -> "Vehicle.Data.Tensor.Relation.Unary.Any as" <+> tensorQualifier
    DataUnit -> "Data.Unit"
    DataEmpty -> "Data.Empty"
    DataProduct -> "Data.Product"
    DataSum -> "Data.Sum"
    DataNat -> "Data.Nat as" <+> natQualifier <+> "using" <+> parens "ℕ"
    DataNatInstances -> "Data.Nat.Instances"
    DataNatDivMod -> "Data.Nat.DivMod as" <+> natQualifier
    DataInteger -> "Data.Integer as" <+> intQualifier <+> "using" <+> parens "ℤ"
    DataIntegerInstances -> "Data.Integer.Instances"
    DataIntegerDivMod -> "Data.Int.DivMod as" <+> intQualifier
    DataRat -> "Data.Rational as" <+> ratQualifier <+> "using" <+> parens "ℚ"
    DataRatInstances -> "Data.Rational.Instances"
    DataBool -> "Data.Bool as" <+> boolQualifier <+> "using" <+> parens "Bool; true; false; if_then_else_; not; _∧_; _∨_"
    DataBoolInstances -> "Data.Bool.Instances"
    DataFin -> "Data.Fin as" <+> finQualifier <+> "using" <+> parens "Fin; #_"
    DataFinBase -> "Data.Fin.Base as" <+> finBaseQualifier <+> "using" <+> parens "toℕ"
    DataFinAll -> "Data.Vec.Functional.Relation.Unary.All as" <+> finQualifier
    DataFinAny -> "Data.Vec.Functional.Relation.Unary.Any as" <+> finQualifier
    DataList -> "Data.List.Base"
    DataListInstances -> "Data.List.Instances"
    DataListAll -> "Data.List.Relation.Unary.All as" <+> listQualifier
    DataListAny -> "Data.List.Relation.Unary.Any as" <+> listQualifier
    DataVector -> "Data.Vec.Functional" <+> "renaming" <+> parens "[] to []ᵥ; _∷_ to _∷ᵥ_"
    DataVectorInstances -> "Data.Vec.Functional.Instances"
    DataProductNary -> "Data.Product.Nary.NonDependent"
    FunctionBase -> "Function.Base"
    PropEquality -> "Relation.Binary.PropositionalEquality"
    RelNullary -> "Relation.Nullary"
    RelNullaryDecidable -> "Relation.Nullary.Decidable"

optionStatement :: Text -> Doc a
optionStatement option = "{-# OPTIONS --" <> pretty option <+> "#-}"

optionStatements :: [Text] -> Doc a
optionStatements = vsep . map optionStatement

importStatement :: Dependency -> Doc a
importStatement dep = "open import" <+> pretty dep

importStatements :: Set Dependency -> Doc a
importStatements deps = vsep $ map importStatement dependencies
  where
    dependencies = sort (VehicleCore : Set.toList deps)

moduleHeader :: Text -> Doc a
moduleHeader moduleName = "module" <+> pretty moduleName <+> "where"

boolQualifier :: Doc a
boolQualifier = "𝔹"

finQualifier :: Doc a
finQualifier = "Fin"

finBaseQualifier :: Doc a
finBaseQualifier = "FinBase"

natQualifier :: Doc a
natQualifier = "ℕ"

intQualifier :: Doc a
intQualifier = "ℤ"

ratQualifier :: Doc a
ratQualifier = "ℚ"

listQualifier :: Doc a
listQualifier = "List"

tensorQualifier :: Doc a
tensorQualifier = "𝕋"

indentCode :: Code -> Code
indentCode = indent 2

scopeCode :: Code -> Code -> Code
scopeCode keyword code = keyword <> line <> indentCode code

--------------------------------------------------------------------------------
-- Intermediate results of compilation

type Precedence = Int

type Code = Doc (Set Dependency, Precedence)

data PropComparisonDomain
  = NatPropComparison
  | RatTensorPropComparison

data AgdaComparison
  = DirectComparison [Dependency] (Maybe Code) Text
  | NegatedComparison AgdaComparison

minPrecedence :: Precedence
minPrecedence = -1000

maxPrecedence :: Precedence
maxPrecedence = 1000

getPrecedence :: Code -> Precedence
getPrecedence e = maybe maxPrecedence snd (docAnn e)

annotateConstant :: [Dependency] -> Code -> Code
annotateConstant dependencies = annotate (Set.fromList dependencies, maxPrecedence)

annotateApp :: (MonadAgdaCompile m) => [Dependency] -> Maybe Code -> Code -> [Arg DecidabilityBuiltin] -> m Code
annotateApp dependencies qualifier fun args = do
  let funDoc = maybe "" (<> ".") qualifier <> fun

  (precedence, annDoc) <-
    if null args
      then return (getPrecedence fun, funDoc)
      else do
        let precedence = 20
        let bracketedFun
              | getPrecedence fun > precedence = funDoc
              | otherwise = parens funDoc
        bracketedArgs <- compileArgs precedence args
        return (precedence, hsep (bracketedFun : bracketedArgs))

  return $ annotate (Set.fromList dependencies, precedence) annDoc

annotateInfixApp ::
  (MonadAgdaCompile m) =>
  [Dependency] ->
  Precedence ->
  Maybe Code ->
  Text ->
  [Arg DecidabilityBuiltin] ->
  m Code
annotateInfixApp dependencies precedence =
  annotateInfixAppWithResultPrecedence dependencies precedence precedence

annotateInfixAppWithResultPrecedence ::
  (MonadAgdaCompile m) =>
  [Dependency] ->
  Precedence ->
  Precedence ->
  Maybe Code ->
  Text ->
  [Arg DecidabilityBuiltin] ->
  m Code
annotateInfixAppWithResultPrecedence dependencies argumentPrecedence resultPrecedence qualifier op args
  | not (all isExplicit args) = annotateApp dependencies qualifier (pretty op) args
  | otherwise = do
      bracketedArgs <- compileArgs argumentPrecedence args
      doc <- insertInfixArgs qualifier op bracketedArgs
      return $ annotate (Set.fromList dependencies, resultPrecedence) doc

-- | Inserts infix args into the correct positions
--
-- e.g. insertInfixArgs (Just "B") "if_then_else_" [a, b] = B.if a then b else_
insertInfixArgs :: (MonadLogger m) => Maybe Code -> Text -> [Code] -> m Code
insertInfixArgs qual rawOp as = do
  let components = go qual rawOp as
  return $ hsep components
  where
    go :: Maybe Code -> Text -> [Code] -> [Code]
    go qualifier opText = \case
      []
        | Text.null opText -> []
        | otherwise -> [pretty opText]
      arg : args -> do
        let (prefix, maybeSuffix) = Text.break (== '_') opText
        let suffix = case Text.uncons maybeSuffix of
              Just (_underscore, suff) -> suff
              Nothing ->
                developerError $
                  "the operation"
                    <+> pretty rawOp
                    <+> "has too many arguments"
                    <+> list as

        if Text.null prefix
          then arg : go qualifier suffix args
          else do
            let back = go Nothing suffix args
            let front = pretty prefix
            let qualifiedFront = maybe front (\q -> q <> "." <> front) qualifier
            qualifiedFront : arg : back

argBrackets :: Precedence -> Visibility -> Code -> Code
argBrackets parentPrecedence v e = case v of
  Explicit {}
    | getPrecedence e > parentPrecedence -> e
    | otherwise -> parens e
  Implicit {} -> braces e
  Instance {} -> braces (braces e)

binderBrackets :: Bool -> Visibility -> Code -> Code
binderBrackets topLevel = \case
  Explicit {} | topLevel -> id
  Explicit {} | otherwise -> parens
  Implicit {} -> braces
  Instance {} -> braces . braces

--------------------------------------------------------------------------------
-- Compilation of program structure

compileProg :: (MonadAgdaCompile m) => AgdaOptions -> Prog DecidabilityBuiltin -> m Code
compileProg opts (Main ds) = do
  decls <- catMaybes <$> traverse (compileDecl opts) ds
  return $ vsep2 decls

compileDecl :: (MonadAgdaCompile m) => AgdaOptions -> Decl DecidabilityBuiltin -> m (Maybe Code)
compileDecl opts = \case
  DefPostulate (DefPostulateInfo _ ident typ) -> Just <$> compilePostulate ident typ
  DefNetwork info -> Just <$> compilePostulate (defNetworkIdentifier info) (networkFunctionType info)
  DefDataset (DefDatasetInfo _ ident typ) -> Just <$> compilePostulate ident typ
  DefParameter (DefParameterInfo _ ident _ typ) -> Just <$> compilePostulate ident typ
  DefFunction info@(DefFunctionInfo _ ident funSort _ _ body) -> case funSort of
    TypeDecl -> Just <$> compileFunctionDecl info
    FunctionDecl Nothing -> Just <$> compileFunctionDecl info
    FunctionDecl (Just AnnProperty) -> Just <$> compileProperty opts ident body
    FunctionDecl (Just AnnInstance {}) -> Just <$> compileFunctionDecl info
    ProjectionDecl -> return Nothing
    EnumConstructorDecl -> return Nothing
  DefRecord (DefRecordInfo p ident _ params fields _) ->
    Just <$> compileRecordDecl p ident params fields
  DefEnum (DefEnumInfo _ ident constructors) ->
    return $ Just $ compileEnumDecl (Enumeration ident (fmap snd constructors))

-- | Compiles an enum to a data type, along with the functions that convert
-- its constructors to and from their indices, e.g.
--
--    data Colour : Set where
--      Red : Colour
--      Green : Colour
--
--    toIndexColour : Colour → Fin 2
--    toIndexColour Red = # 0
--    toIndexColour Green = # 1
--
--    fromIndexColour : Fin 2 → Colour
--    fromIndexColour Fin.zero = Red
--    fromIndexColour (Fin.suc Fin.zero) = Green
compileEnumDecl :: Enumeration -> Code
compileEnumDecl enum = do
  let enumName = compileIdentifier (enumIdentifier enum)
  let constructors = zip (enumConstructors enum) [0 :: Int ..]
  let finType = annotateConstant [DataFin] ("Fin" <+> pretty (enumSize enum))
  let toIndexName = compileEnumToIndexName enum
  let fromIndexName = compileEnumFromIndexName enum

  let dataDecl =
        "data"
          <+> enumName
          <+> ":"
          <+> compileType 0
          <+> "where"
          <> line
          <> indent 2 (vsep [pretty c <+> ":" <+> enumName | (c, _) <- constructors])

  let toIndexDecl =
        vsep $
          (toIndexName <+> ":" <+> enumName <+> "→" <+> finType)
            : [toIndexName <+> pretty c <+> "=" <+> compileIndexLiteral i | (c, i) <- constructors]

  let finPattern i
        | i == 0 = annotateConstant [DataFin] "Fin.zero"
        | otherwise = parens ("Fin.suc" <+> finPattern (i - 1))
  let fromIndexDecl =
        vsep $
          (fromIndexName <+> ":" <+> finType <+> "→" <+> enumName)
            : [fromIndexName <+> finPattern i <+> "=" <+> pretty c | (c, i) <- constructors]

  vsep2 ([dataDecl, toIndexDecl, fromIndexDecl] :: [Code])

compileEnumConstructor :: Enumeration -> Int -> Code
compileEnumConstructor e i = pretty (enumConstructorName e i)

compileEnumToIndexName :: Enumeration -> Code
compileEnumToIndexName enum = "toIndex" <> compileIdentifier (enumIdentifier enum)

compileEnumFromIndexName :: Enumeration -> Code
compileEnumFromIndexName enum = "fromIndex" <> compileIdentifier (enumIdentifier enum)

compileRecordDecl ::
  (MonadAgdaCompile m) =>
  Provenance ->
  Identifier ->
  Telescope DecidabilityBuiltin ->
  RecordFields DecidabilityBuiltin ->
  m Code
compileRecordDecl p ident telescope fields = do
  t' <-
    if null telescope
      then return (compileType 0)
      else throwError [UnimplementedFeature p "Compiling parameterised records to Agda"]
  fs' <- traverseRecordFields compileExpr fields

  let recordName = compileIdentifier ident
  return $
    "record"
      <+> recordName
      <+> ":"
      <+> t'
      <+> "where"
      <> line
      <> indent 2 "field"
      <> line
      <> indent 4 (vsep $ fmap (\(f, t) -> pretty f <+> ":" <+> t) fs')
      <> line
      <> line
      <> "open"
      <+> recordName

compileFunctionDecl ::
  (MonadAgdaCompile m) =>
  DefFunctionInfo (Expr DecidabilityBuiltin) ->
  m Code
compileFunctionDecl (DefFunctionInfo _ ident _ binderCount t e) = do
  let (binders, body) = foldDeclBinders binderCount e
  let binders' = mapMaybe compileTopLevelBinder binders
  (_, cbody) <- compileBinders binders (compileExpr body)
  compileFunDef (compileIdentifier ident) <$> compileExpr t <*> pure binders' <*> pure cbody

compileExpr :: (MonadAgdaCompile m) => Expr DecidabilityBuiltin -> m Code
compileExpr expr = do
  logEntry expr
  result <- case expr of
    Universe _ l -> return $ compileType l
    FreeVar _ n -> return $ annotateConstant [] (pretty (nameOf n))
    BoundVar p ix -> do
      n <- ixToProperName p ix
      return $ annotateConstant [] (pretty n)
    Pi _ binder result -> case binderNamingForm binder of
      OnlyType -> do
        cInput <- compileBinder binder
        cOutput <- addNameToContext binder $ compileExpr result
        -- The arrow is right associative, so an input that is itself a
        -- function type (or other loosely binding expression) needs brackets.
        let cInput'
              | getPrecedence cInput <= minPrecedence = parens cInput
              | otherwise = cInput
        return $ annotate (mempty, minPrecedence) (cInput' <+> "→" <+> cOutput)
      _ -> do
        let (binders, body) = foldPiBinders binder result
        compileTypeLevelQuantifier Forall (binder :| binders) body
    Let _ bound binder body -> do
      cBoundExpr <- compileLetBinder (binder, bound)
      cBody <- addNameToContext binder $ compileExpr body
      return $
        annotate
          (mempty, minPrecedence)
          ("let" <+> cBoundExpr <+> "in" <+> cBody)
    Lam _ binder body -> compileLam binder body
    Builtin p b -> compileBuiltin p b []
    App fun args -> compileApp fun args
    Record _p _i fs -> do
      fs' <- traverse compileRecordField fs
      return $
        "record"
          <> line
          <> indent
            2
            ( "{"
                <+> concatWith (\x y -> x <> line <> ";" <+> y) fs'
                <> line
                <> "}"
            )
    RecordProj _p _t r field ->
      annotateApp [] Nothing (pretty field) [explicit r]
  logExit result
  return result

compileArg :: (MonadAgdaCompile m) => Precedence -> Arg DecidabilityBuiltin -> m Code
compileArg precedence arg = do
  body <- compileExpr (argExpr arg)
  return $ argBrackets precedence (visibilityOf arg) body

compileArgs :: (MonadAgdaCompile m) => Precedence -> [Arg DecidabilityBuiltin] -> m [Code]
compileArgs precedence = traverse (compileArg precedence)

compileLetBinder ::
  (MonadAgdaCompile m) =>
  LetBinder (Expr DecidabilityBuiltin) ->
  m Code
compileLetBinder (binder, expr) = do
  let binderName = pretty (getBinderName binder)
  cExpr <- compileExpr expr
  return $ binderName <+> "=" <+> cExpr

compileLam :: (MonadAgdaCompile m) => Binder DecidabilityBuiltin -> Expr DecidabilityBuiltin -> m Code
compileLam binder expr = do
  let (binders, body) = foldLamBinders binder expr
  (cBinders, cBody) <- compileBinders (binder : binders) (compileExpr body)
  return $ annotate (mempty, minPrecedence) ("λ" <+> hsep cBinders <+> "→" <+> cBody)

compileIdentifier :: Identifier -> Code
compileIdentifier ident = pretty (nameOf ident :: Name)

compileType :: UniverseLevel -> Code
compileType (UniverseLevel l)
  | l == 0 = "Set"
  | otherwise = annotateConstant [] ("Set" <> pretty l)

compileTopLevelBinder :: Binder DecidabilityBuiltin -> Maybe Code
compileTopLevelBinder binder
  | visibilityOf binder /= Explicit = Nothing
  | otherwise = do
      let binderName = pretty (getBinderName binder)
      let addBrackets = binderBrackets True (visibilityOf binder)
      Just $ addBrackets binderName

compileBinders :: (MonadAgdaCompile m) => [Binder DecidabilityBuiltin] -> m Code -> m ([Code], Code)
compileBinders [] c = ([],) <$> c
compileBinders (b : bs) c = do
  (cbs, cc) <- addNameToContext b $ compileBinders bs c
  cb <- compileBinder b
  return (cb : cbs, cc)

compileBinder :: (MonadAgdaCompile m) => Binder DecidabilityBuiltin -> m Code
compileBinder binder = do
  binderType <- compileExpr (typeOf binder)
  (binderDoc, noExplicitBrackets) <- case binderNamingForm binder of
    OnlyName name _ -> return (pretty name, True)
    OnlyType -> return (binderType, True)
    NameAndType name _ -> do
      let annName = pretty name <+> ":" <+> binderType
      return (annName, False)

  return $ binderBrackets noExplicitBrackets (visibilityOf binder) binderDoc

compileRecordField :: (MonadAgdaCompile m) => GenericRecordField (Expr DecidabilityBuiltin) -> m Code
compileRecordField (field, fieldValue) = do
  fieldValue' <- compileExpr fieldValue
  return $ pretty field <+> "=" <+> fieldValue'

compileApp :: (MonadAgdaCompile m) => Expr DecidabilityBuiltin -> NonEmpty (Arg DecidabilityBuiltin) -> m Code
compileApp fun args = case fun of
  Builtin p b -> do
    let userArgs = builtinAppArgs b args
    compileBuiltin p b userArgs
  _ -> do
    cFun <- compileExpr fun
    let userArgs = NonEmpty.filter (not . wasInsertedByCompiler) args
    annotateApp [] Nothing cFun userArgs

compileDerivedFunction ::
  (MonadAgdaCompile m) =>
  Provenance ->
  DerivedFunction ->
  [Arg DecidabilityBuiltin] ->
  m Code
compileDerivedFunction p fn args = case fn of
  QuantifyFinite q -> do
    let finiteArgs = getFiniteQuantifierArgs args
    let predicate = [finiteQuantifierPredicate finiteArgs]
    case indexQuantifierSize finiteArgs of
      Just {} -> case q of
        Exists -> annotateApp [VehicleUtils] Nothing "existsIndex" predicate
        Forall -> annotateApp [VehicleUtils] Nothing "forallIndex" predicate
      -- Decidable quantification over other finite types would require
      -- support in the Agda library.
      Nothing -> throwError [UnimplementedFeature p (unsupportedBuiltinFeature fn "Agda")]
  QuantifyInList q -> case q of
    Exists -> annotateApp [DataList] (Just listQualifier) "any" args
    Forall -> annotateApp [DataList] (Just listQualifier) "all" args
  ForeachInList -> annotateApp [VehicleUtils] Nothing "foreachInList" args
  TypeAnn -> annotateInfixApp [FunctionBase] 0 Nothing "_∋_" args

--------------------------------------------------------------------------------
-- Compilation of builtins

compileBuiltin :: (MonadAgdaCompile m) => Provenance -> DecidabilityBuiltin -> [Arg DecidabilityBuiltin] -> m Code
compileBuiltin p b args = case b of
  StandardBuiltinType t -> compileBuiltinType t args
  StandardBuiltinConstructor c -> compileBuiltinConstructor c args
  StandardBuiltinFunction f -> compileBuiltinFunction p f args
  StandardBuiltinDerivedFunction f -> compileDerivedFunction p f args
  DecidabilityBuiltinFunction f -> compileDecidabilityBuiltinFunction f args
  DecidabilityBuiltinTypeClass {} -> monoError b
  DecidabilityBuiltinTypeClassOp {} -> monoError b

compileBuiltinType ::
  (MonadAgdaCompile m) =>
  BuiltinType ->
  [Arg DecidabilityBuiltin] ->
  m Code
compileBuiltinType t args = case t of
  UnitType -> return $ annotateConstant [DataUnit] "⊤"
  BoolType -> return $ annotateConstant [DataBool] (boolQualifier <> ".Bool")
  IndexType -> annotateApp [DataFin] Nothing "Fin" args
  EnumType e -> return $ compileIdentifier (enumIdentifier e)
  TensorRecordType r -> return $ annotateConstant [] (pretty (nameOf r))
  NatType -> return $ annotateConstant [DataNat] natQualifier
  RatType -> return $ annotateConstant [DataRat] ratQualifier
  ListType -> annotateApp [DataList] Nothing "List" args
  VectorType -> annotateApp [DataVector] Nothing "Vector" args
  TensorType
    | isScalarBoolTensorType args -> return $ annotateConstant [DataBool] (boolQualifier <> ".Bool")
    | Just size <- scalarIndexTensorTypeSize args -> compileBuiltinType IndexType [size]
    | Just e <- scalarEnumTensorType args -> compileBuiltinType (EnumType e) []
    | Just r <- scalarTensorRecordType args -> compileBuiltinType (TensorRecordType r) []
    | otherwise -> annotateApp [DataTensor] Nothing "Tensor" args

compileBuiltinConstructor ::
  (MonadAgdaCompile m) =>
  BuiltinConstructor ->
  [Arg DecidabilityBuiltin] ->
  m Code
compileBuiltinConstructor c args = case c of
  Nil -> return $ annotateConstant [DataList] "[]"
  Cons -> annotateInfixApp [DataList] 5 Nothing "_∷_" args
  UnitLiteral -> return $ annotateConstant [DataUnit] "tt"
  IndexTensorLiteral (ZeroDimTensor n) -> return $ compileIndexLiteral n
  IndexTensorLiteral t -> return $ compileTensorLiteral compileIndexLiteral t
  NatLiteral n -> return $ compileNatLiteral n
  VectorLiteral -> compileVecLiteral args
  NatTensorLiteral t -> return $ compileTensorLiteral compileNatLiteral t
  BoolTensorLiteral t -> return $ compileTensorLiteral compileBoolLiteral t
  RatTensorLiteral t -> return $ compileTensorLiteral compileRealLiteral t
  EnumTensorLiteral e (ZeroDimTensor i) -> return $ compileEnumConstructor e i
  EnumTensorLiteral e t -> return $ compileTensorLiteral (compileEnumConstructor e) t

compileBuiltinFunction ::
  forall m.
  (MonadAgdaCompile m, HasCallStack) =>
  Provenance ->
  BuiltinFunction ->
  [Arg DecidabilityBuiltin] ->
  m Code
compileBuiltinFunction p f args = case f of
  And -> annotateInfixApp [DataBool] 6 Nothing "_∧_" args
  Or -> annotateInfixApp [DataBool] 5 Nothing "_∨_" args
  Not -> annotateApp [DataBool] Nothing "not" args
  Implies -> annotateInfixApp [VehicleUtils] 4 Nothing "_⇒_" args
  Add AddNat -> annotateInfixApp [DataNat] 6 (Just natQualifier) "_+_" args
  Mul MulNat -> annotateInfixApp [DataNat] 7 (Just natQualifier) "_*_" args
  Add AddRatTensor -> annotateInfixApp [DataTensor] 6 (Just tensorQualifier) "_+_" args
  Sub SubRatTensor -> annotateInfixApp [DataTensor] 6 (Just tensorQualifier) "_-_" args
  Mul MulRatTensor -> annotateInfixApp [DataTensor] 7 (Just tensorQualifier) "_*_" args
  Div DivRatTensor -> annotateInfixApp [DataTensor] 7 (Just tensorQualifier) "_÷_" args
  Neg NegRatTensor -> annotateInfixApp [DataTensor] 8 (Just tensorQualifier) "-_" args
  Min MinRatTensor -> annotateInfixApp [DataTensor] 6 (Just tensorQualifier) "_⊓_" args
  Max MaxRatTensor -> annotateInfixApp [DataTensor] 7 (Just tensorQualifier) "_⊔_" args
  CompareIndex op -> compileNatBoolComparison op =<< traverse compileIndexAsNat args
  CompareNat op -> compileNatBoolComparison op =<< compileArgs 4 args
  -- Scalar Booleans are represented by `Bool` rather than `Tensor Bool []`, so
  -- a comparison without pointwise dimensions uses the whole tensor operation,
  -- which returns a `Bool`.
  CompareRatTensor op
    | (argExpr -> IDimNil) : _reducedDims : as <- args ->
        annotateInfixApp [DataTensor] 4 Nothing ("_" <> boolComparisonOperatorBase op <> "_") as
  CompareRatTensor op -> do
    case decideIfPointwiseOrReductionComparison args of
      Pointwise as -> annotateInfixApp [VehicleUtils, DataTensor] 4 Nothing ("_" <> boolComparisonOperatorBase op <> "∙_") as
      Reduced as -> annotateInfixApp [DataTensor] 4 Nothing ("_" <> boolComparisonOperatorBase op <> "_") as
  FoldList -> annotateApp [DataList] (Just listQualifier) "foldr" args
  MapList -> annotateApp [DataList] (Just listQualifier) "map" args
  ReverseList -> annotateApp [DataList] (Just listQualifier) "reverse" args
  AppendList -> annotateInfixApp [DataList] 5 (Just listQualifier) "_++_" args
  ReduceAndTensor -> annotateApp [DataTensor] Nothing "reduceAnd" args
  ReduceOrTensor -> annotateApp [DataTensor] Nothing "reduceOr" args
  ReduceAddRatTensor -> annotateApp [DataTensor] Nothing "reduceAdd" args
  ReduceMinRatTensor -> annotateApp [DataTensor] Nothing "reduceMin" args
  ReduceMaxRatTensor -> annotateApp [DataTensor] Nothing "reduceMax" args
  ReduceMulRatTensor -> annotateApp [DataTensor] Nothing "reduceMul" args
  ConstTensor -> annotateApp [DataTensor] Nothing "constTensor" args
  EnumToIndex e -> annotateApp [] Nothing (compileEnumToIndexName e) args
  EnumFromIndex e -> annotateApp [] Nothing (compileEnumFromIndexName e) args
  QuantifyRatTensor q _ -> compileQuantifierFunction p q args
  QuantifyRecord q -> compileQuantifierFunction p q args
  AtTensor -> annotateInfixAppWithResultPrecedence [DataTensor] 6 (-1) Nothing "_!_" args
  AtVector -> annotateInfixApp [FunctionBase] (-1) Nothing "_$_" args
  If -> annotateInfixApp [DataBool] 0 Nothing "if_then_else_" args
  ForeachTensor -> annotateApp [DataTensor] Nothing "foreach" args
  ForeachVector -> annotateApp [VehicleUtils] Nothing "foreachVector" args
  StackTensor {} -> compileStack args
  Transpose -> unsupportedError
  MapTensor -> unsupportedError
  QuantifyFiniteTensor {} -> unsupportedError
  SearchRatTensor {} -> unsupportedError
  WhereTensor {} -> unsupportedError
  Case {} -> unsupportedError
  Iterate -> unsupportedError
  Pow {} -> unsupportedError
  Log {} -> unsupportedError
  Exp {} -> unsupportedError
  where
    unsupportedError :: m a
    unsupportedError = throwError [UnimplementedFeature p (unsupportedBuiltinFeature f "Agda")]

compileDecidabilityBuiltinFunction ::
  (MonadAgdaCompile m) =>
  DecidabilityBuiltinFunction ->
  [Arg DecidabilityBuiltin] ->
  m Code
compileDecidabilityBuiltinFunction f args = case f of
  PropType -> return $ compileType 0
  -- Booleans are coerced to propositions via `T`.
  BoolTensorToProp -> annotateApp [DataBool] (Just boolQualifier) "T" args
  BoolVectorToProp -> monoError f
  PropTrue -> return $ annotateConstant [DataUnit] "⊤"
  PropFalse -> return $ annotateConstant [DataEmpty] "⊥"
  PropNot -> annotateInfixApp [RelNullary] 3 Nothing "¬_" args
  PropAnd -> annotateInfixApp [DataProduct] 2 Nothing "_×_" args
  PropOr -> annotateInfixApp [DataSum] 1 Nothing "_⊎_" args
  PropImplies -> annotateInfixApp [] minPrecedence Nothing "_→_" args
  PropCompareIndex op -> compileIndexPropComparison op args
  PropCompareNat op -> compilePropComparison NatPropComparison op args
  PropCompareRatTensor op -> compilePropComparison RatTensorPropComparison op args
  PropQuantifyFinite q -> do
    let (binder, body) = finiteQuantifierBinderAndBody (getFiniteQuantifierArgs args)
    compileTypeLevelQuantifier q [binder] body
  PropQuantifyInList q -> case q of
    Forall -> annotateApp [DataListAll] (Just listQualifier) "All" args
    Exists -> annotateApp [DataListAny] (Just listQualifier) "Any" args
  PropNaryProduct -> annotateApp [DataProductNary] Nothing "Product" args
  PropNaryProductAt -> annotateApp [DataProductNary] Nothing "projₙ" args
  PropNaryProductForeach -> annotateApp [VehicleUtils] Nothing "foreachNary" args

compileQuantifierFunction ::
  (MonadAgdaCompile m) =>
  Provenance ->
  Quantifier ->
  [Arg DecidabilityBuiltin] ->
  m Code
compileQuantifierFunction p q args = case reverse args of
  (ExplicitArg _ (Lam _ binder body)) : _ -> compileTypeLevelQuantifier q [binder] body
  _ -> throwError [UnimplementedFeature p (unsupportedQuantifierArgsFeature q "Agda")]

compileStack :: (MonadAgdaCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileStack stackArgs = do
  elements <- compileArgs 5 stackArgs
  let vector = toVec elements
  return $ annotate (Set.fromList [DataTensor, DataVector], 20) ("stack" <+> parens vector)

compileIndexPropComparison :: (MonadAgdaCompile m) => ComparisonOp -> [Arg DecidabilityBuiltin] -> m Code
compileIndexPropComparison op args =
  compileComparison (propComparison NatPropComparison op) =<< traverse compileIndexAsNat args

-- | Compiles an index as the natural number it represents. Literals are
-- compiled directly to natural numbers, as the size of their type is not
-- compiled, and Agda cannot always infer it in `toℕ (# i)`.
compileIndexAsNat :: (MonadAgdaCompile m) => Arg DecidabilityBuiltin -> m Code
compileIndexAsNat arg = case getIndexLiteral (argExpr arg) of
  Just i -> return $ compileNatLiteral i
  Nothing -> annotateApp [DataFinBase] (Just finBaseQualifier) "toℕ" [arg]
  where
    getIndexLiteral :: Expr DecidabilityBuiltin -> Maybe Int
    getIndexLiteral = \case
      Builtin _ (StandardBuiltinConstructor (IndexTensorLiteral (ZeroDimTensor i))) -> Just i
      App (Builtin _ (StandardBuiltinConstructor (IndexTensorLiteral (ZeroDimTensor i)))) _ -> Just i
      _ -> Nothing

-- | Compiles a boolean comparison between natural numbers using the
-- operators in `Data.Nat`, which only provides `_≡ᵇ_`, `_≤ᵇ_` and `_<ᵇ_`.
compileNatBoolComparison :: (MonadAgdaCompile m) => ComparisonOp -> [Code] -> m Code
compileNatBoolComparison op args = case (op, args) of
  (Eq, [x, y]) -> direct "_≡ᵇ_" x y
  (Le, [x, y]) -> direct "_≤ᵇ_" x y
  (Lt, [x, y]) -> direct "_<ᵇ_" x y
  (Ge, [x, y]) -> direct "_≤ᵇ_" y x
  (Gt, [x, y]) -> direct "_<ᵇ_" y x
  (Ne, [x, y]) -> do
    body <- direct "_≡ᵇ_" x y
    return $ annotate (Set.singleton DataBool, 20) ("not" <+> parens body)
  _ ->
    developerError $
      "expected two arguments to boolean comparison" <+> pretty op <+> "but found" <+> list args
  where
    direct operator x y = do
      body <- insertInfixArgs (Just natQualifier) operator [x, y]
      return $ annotate (Set.singleton DataNat, 4) body

compilePropComparison ::
  (MonadAgdaCompile m) =>
  PropComparisonDomain ->
  ComparisonOp ->
  [Arg DecidabilityBuiltin] ->
  m Code
compilePropComparison domain op args =
  compileComparison (propComparison domain op) =<< compileArgs 4 args

compileComparison :: (MonadAgdaCompile m) => AgdaComparison -> [Code] -> m Code
compileComparison comparison args = case comparison of
  DirectComparison dependencies qualifier operator -> do
    body <- insertInfixArgs qualifier operator args
    return $ annotate (Set.fromList dependencies, 4) body
  NegatedComparison inner -> do
    body <- compileComparison inner args
    return $ annotate (Set.singleton RelNullary, 3) ("¬" <+> parens body)

propComparison :: PropComparisonDomain -> ComparisonOp -> AgdaComparison
propComparison domain op = case (domain, op) of
  (NatPropComparison, Eq) -> direct [PropEquality] Nothing "_≡_"
  (NatPropComparison, Ne) -> direct [PropEquality] Nothing "_≢_"
  (NatPropComparison, Le) -> direct [DataNat] (Just natQualifier) "_≤_"
  (NatPropComparison, Lt) -> direct [DataNat] (Just natQualifier) "_<_"
  (NatPropComparison, Ge) -> direct [DataNat] (Just natQualifier) "_≥_"
  (NatPropComparison, Gt) -> direct [DataNat] (Just natQualifier) "_>_"
  (RatTensorPropComparison, Eq) -> direct [DataTensor] Nothing "_≋_"
  (RatTensorPropComparison, Ne) ->
    NegatedComparison $ direct [DataTensor] Nothing "_≋_"
  (RatTensorPropComparison, Le) -> direct [DataTensor] Nothing "_≤_"
  (RatTensorPropComparison, Lt) -> direct [DataTensor] Nothing "_<_"
  (RatTensorPropComparison, Ge) -> direct [DataTensor] Nothing "_≥_"
  (RatTensorPropComparison, Gt) -> direct [DataTensor] Nothing "_>_"
  where
    direct = DirectComparison

compileTypeLevelQuantifier ::
  (MonadAgdaCompile m) =>
  Quantifier ->
  NonEmpty (Binder DecidabilityBuiltin) ->
  Expr DecidabilityBuiltin ->
  m Code
compileTypeLevelQuantifier q binders body = do
  (cBinders, cBody) <- compileBinders (NonEmpty.toList binders) (compileExpr body)
  quant <- case q of
    Forall -> return "∀"
    Exists -> return $ annotateConstant [DataProduct] "∃ λ"
  return $ quant <+> hsep cBinders <+> "→" <+> cBody

compileIndexLiteral :: Int -> Code
compileIndexLiteral i = annotate ([DataFin], 10) ("#" <+> pretty i)

compileNatLiteral :: Int -> Code
compileNatLiteral = pretty

compileIntLiteral :: Int -> Code
compileIntLiteral i
  | i >= 0 = annotate ([DataInteger], 8) (intQualifier <> ".+" <+> pretty i)
  | otherwise = annotate ([DataInteger], 6) (intQualifier <> ".-" <+> compileIntLiteral (-i))

compileRealLiteral :: ExtendedRational -> Code
compileRealLiteral = \case
  Finite r
    | denominator r == 1 -> annotate (Set.singleton DataTensor, minPrecedence) ("natScalar" <+> pretty (numerator r))
    | otherwise -> do
        let num = compileIntLiteral (fromInteger $ numerator r)
        let denom = compileNatLiteral (fromInteger $ denominator r)
        let rat = annotate ([DataRat], 7) (num <+> ratQualifier <> "./" <+> denom)
        annotate (Set.singleton DataTensor, minPrecedence) ("scalar" <+> parens rat)
  _ -> developerError "Compiling infinite values to Agda not supported"

-- | Compiling vector literals. No literals in Agda so have to go via cons.
toVec :: [Code] -> Code
toVec = foldr (\v vs -> annotate (Set.singleton DataVector, 5) (v <+> "∷ᵥ" <+> vs)) (annotateConstant [DataVector] "[]ᵥ")

compileVecLiteral :: (MonadAgdaCompile m) => [Arg DecidabilityBuiltin] -> m Code
compileVecLiteral = fmap toVec . compileArgs 5

compileTensorLiteral :: (a -> Code) -> Tensor a -> Code
compileTensorLiteral compileElement =
  foldMapTensor compileElement compileTensorLayer
  where
    compileTensorLayer :: TensorShape -> [Code] -> Code
    compileTensorLayer _shape elements =
      annotate
        (Set.fromList [DataTensor, DataVector], 20)
        ("stack" <+> parens (toVec elements))

compileBoolLiteral :: Bool -> Code
compileBoolLiteral = \case
  True -> annotateConstant [DataBool] "true"
  False -> annotateConstant [DataBool] "false"

boolComparisonOperatorBase :: ComparisonOp -> Text
boolComparisonOperatorBase = \case
  Le -> "≤ᵇ"
  Lt -> "<ᵇ"
  Ge -> "≥ᵇ"
  Gt -> ">ᵇ"
  Eq -> "≡ᵇ"
  Ne -> "≢ᵇ"

compileFunDef :: Code -> Code -> [Code] -> Code -> Code
compileFunDef n t ns e =
  n
    <+> ":"
    <+> align t
    <> line
    <> n
    <+> (if null ns then mempty else hsep ns <> " ")
    <> "="
    <+> e

-- | Compile a `network` declaration
compilePostulate ::
  (MonadAgdaCompile m) =>
  Identifier ->
  Type DecidabilityBuiltin ->
  m Code
compilePostulate ident typ = do
  let name = compileIdentifier ident
  t <- compileExpr typ
  return $ "postulate" <+> name <+> ":" <+> align t

compileProperty ::
  (MonadAgdaCompile m) =>
  AgdaOptions ->
  Identifier ->
  Expr DecidabilityBuiltin ->
  m Code
compileProperty options ident body = do
  let propertyName = compileIdentifier ident
  propertyBody <- compileExpr body
  let maybeVerificationCache = verificationCache options
  return $
    case maybeVerificationCache of
      Nothing ->
        "postulate" <+> propertyName <+> ":" <+> align propertyBody
      Just verificationCache ->
        scopeCode "abstract" $
          propertyName
            <+> ":"
            <+> align propertyBody
            <> line
            <> propertyName
            <+> "= checkSpecification record"
            <> line
            <> indentCode
              ( "{ cache ="
                  <+> dquotes (pretty verificationCache)
                  <> line
                  <> "}"
              )

currentPhase :: Doc ()
currentPhase = "compilation to Agda"

monoError :: (Pretty b) => b -> a
monoError f =
  developerError $
    "Monomorphisation should have got rid of builtin"
      <+> quotePretty f
