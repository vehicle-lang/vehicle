-- | Utilities for compiling away records.
--
-- Before the program is passed to the loss and solver backends, quantifiers
-- over records that are not annotated with `@tensor` are split into
-- quantifiers over their fields (`eraseRecordQuantifiers`), and then records
-- annotated with `@tensor` are replaced by their underlying tensors
-- (`eraseTensorRecords`).
module Vehicle.Compile.Erase.TensorRecords
  ( eraseEnumsAndTensorRecordsAndRecordQuantifiers,
    getQuantifiedVariableRepresentation,
  )
where

import Control.Monad (zipWithM, (>=>))
import Control.Monad.Except (MonadError (..))
import Data.List (elemIndex)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Proxy (Proxy (..))
import Data.Void (Void)
import Vehicle.Compile.Erase.Enums (eraseEnums)
import Vehicle.Compile.Erase.RecordQuantifiers (eraseRecordQuantifiers, quantifyTensor)
import Vehicle.Compile.Error (BackendError (..), MonadBackend)
import Vehicle.Compile.Normalise.Evaluate (getDims)
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly, prettyVerbose)
import Vehicle.Compile.Resource (TensorRepresentation (..), tensorOfRecords)
import Vehicle.Data.AST.Expr.Scoped qualified as Scoped
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor (TensorShape, shapeOf)
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, addDeclToContext, runFreshFreeContextT)

-- | Erases the enums and records from the program, for the loss and solver
-- backends. The passes must be run in this order, as:
--
--   * fields of enum type can only be quantified over once they have become
--     indices,
--   * splitting the quantifiers over records leaves the quantifiers over their
--     fields of `@tensor` record type to `eraseTensorRecords`, which turns
--     them into quantifiers over tensors that remember the structure of the
--     record.
--
-- Note that this must happen after the resources are expanded, as the types
-- of the networks are calculated from the original records.
eraseEnumsAndTensorRecordsAndRecordQuantifiers :: (MonadBackend m) => Prog Builtin -> m (Prog Builtin)
eraseEnumsAndTensorRecordsAndRecordQuantifiers = eraseEnums >=> eraseRecordQuantifiers >=> eraseTensorRecords

--------------------------------------------------------------------------------
-- Elimination of `@tensor` records

-- | Replaces every `@tensor` record in the program with the tensor that
-- underlies it. For example given:
--
--   @tensor
--   record Pair where { a : Real, b : Real }
--
-- then:
--
--   * the type `Pair` becomes `Tensor Rat [2]`, and the type of tensors of
--     pairs `Tensor Pair [n]` becomes `Tensor Rat [n, 2]`, i.e. the
--     dimensions of the record are innermost,
--   * the record literal `{a = e1, b = e2}` becomes `stack [e1, e2]`,
--   * the projection `e.b` becomes `e ! 1`,
--   * the operations on tensors of pairs (e.g. `!`, `foreach` and tensor
--     literals) become the same operations on the underlying tensor, as the
--     dimensions of the records are innermost,
--   * the quantifier over `Pair` becomes a quantifier over `Tensor Rat [2]`
--     whose domain records the structure of the record, so that the backends
--     can still describe the variable in terms of the original record.
--
-- The declarations of the records themselves are removed from the program.
eraseTensorRecords ::
  (MonadBackend m) =>
  Prog Builtin ->
  m (Prog Builtin)
eraseTensorRecords (Main decls) =
  logCompilerSection2 MinDetail "elimination of @tensor records" $
    runFreshFreeContextT (Proxy @Builtin) $ do
      decls' <- goDecls emptyTable decls
      let result = Main decls'
      logDebug MidDetail $ prettyFriendly result
      return result
  where
    goDecls table = \case
      [] -> return []
      d : ds -> do
        (d', keep, table') <- eliminateTensorRecordsInDecl table d
        ds' <- addDeclToContext d' $ goDecls table' ds
        return (if keep then d' : ds' else ds')

-- | The information about a `@tensor` record needed to eliminate it.
data TensorRecordInfo = TensorRecordInfo
  { -- | The type of the elements of the underlying tensor.
    recordElementType :: Expr Builtin,
    -- | The dimensions of each field (i.e. of the underlying tensor without
    -- its first dimension).
    recordFieldDims :: Expr Builtin,
    -- | The fields of the record in the order that they are declared, which
    -- is the order in which they are stacked in the underlying tensor.
    recordFieldNames :: [Name],
    -- | The representation of the record, if the dimensions of its fields
    -- are known.
    recordRepresentation :: Maybe (TensorRepresentation () TensorShape)
  }

recordNumberOfFields :: TensorRecordInfo -> Expr Builtin
recordNumberOfFields info = INatLiteral (length (recordFieldNames info))

recordTensorDims :: TensorRecordInfo -> Expr Builtin
recordTensorDims info = IDimCons (recordNumberOfFields info) (recordFieldDims info)

recordTensorType :: TensorRecordInfo -> Expr Builtin
recordTensorType info = ITensorType (recordElementType info) (recordTensorDims info)

data TensorRecordTable = TensorRecordTable
  { -- | The `@tensor` records encountered so far.
    tensorRecords :: Map Identifier TensorRecordInfo,
    -- | Type synonyms for `@tensor` records, along with the record.
    tensorRecordSynonyms :: Map Identifier Identifier
  }

emptyTable :: TensorRecordTable
emptyTable = TensorRecordTable mempty mempty

-- | Returns the `@tensor` record, if any, that the type refers to: either
-- the record itself, whose name is scoped as the type of its tensors of rank
-- zero, or a type synonym for it.
lookupTensorRecordType :: TensorRecordTable -> Type Builtin -> Maybe Identifier
lookupTensorRecordType table = \case
  ITensorType (Builtin _ (BuiltinType (TensorRecordType ident))) IDimNil -> Just ident
  FreeVar _ ident -> Map.lookup ident (tensorRecordSynonyms table)
  _ -> Nothing

-- | Returns the `@tensor` record, if any, that the type of the elements of a
-- tensor refers to.
lookupRecordElementInfo :: TensorRecordTable -> Type Builtin -> Maybe TensorRecordInfo
lookupRecordElementInfo table = \case
  Builtin _ (BuiltinType (TensorRecordType ident)) -> lookupTensorRecordInfo table ident
  _ -> Nothing

-- | Returns the `@tensor` record, if any, of which the type is a tensor,
-- along with the dimensions of the tensor. This includes the record itself,
-- or a type synonym for it, as a tensor of rank zero.
lookupTensorOfRecords :: TensorRecordTable -> Type Builtin -> Maybe (TensorRecordInfo, Expr Builtin)
lookupTensorOfRecords table = \case
  ITensorType (lookupRecordElementInfo table -> Just info) dims -> Just (info, dims)
  recordType -> do
    info <- lookupTensorRecordInfo table =<< lookupTensorRecordType table recordType
    return (info, IDimNil)

-- | The representation of a tensor of the record with the provided
-- dimensions, if both the dimensions and the representation of the record
-- are known. The dimensions are only known if they refer to no bound
-- variables, as they are evaluated in the empty environment.
tensorOfRecordsRepresentation ::
  (MonadLogger m, MonadFreeContext Builtin m) =>
  TensorRecordInfo ->
  Expr Builtin ->
  m (Maybe (TensorRepresentation () TensorShape))
tensorOfRecordsRepresentation info dims
  | not (null (Scoped.boundVariablesIn 0 dims)) = return Nothing
  | otherwise = do
      maybeDims <- runFreshNameBoundContextT $ getDims (Unforced emptyBoundEnv dims)
      return $ tensorOfRecords <$> maybeDims <*> recordRepresentation info

-- | Appends the dimensions of the record to the dimensions of a tensor of
-- records, i.e. the dimensions of the underlying tensor.
appendRecordDims :: TensorRecordInfo -> Expr Builtin -> Expr Builtin
appendRecordDims info = \case
  IDimNil -> recordTensorDims info
  IDimCons d ds -> IDimCons d (appendRecordDims info ds)
  ds -> normAppList (Builtin mempty (BuiltinFunction AppendList)) [implicit INatType, explicit ds, explicit (recordTensorDims info)]

lookupTensorRecordInfo :: TensorRecordTable -> Identifier -> Maybe TensorRecordInfo
lookupTensorRecordInfo table ident = Map.lookup ident (tensorRecords table)

-- | Eliminates the `@tensor` records in a declaration. Also returns whether
-- the declaration should be kept, and the updated information about the
-- records encountered so far.
eliminateTensorRecordsInDecl ::
  (MonadBackend m, MonadFreeContext Builtin m) =>
  TensorRecordTable ->
  Decl Builtin ->
  m (Decl Builtin, Bool, TensorRecordTable)
eliminateTensorRecordsInDecl table decl = case decl of
  -- The declaration of a `@tensor` record is removed, and so is left as it is
  -- (it refers to the type of the elements of its own tensors).
  DefRecord (DefRecordInfo _ ident sort _ fields _)
    | isTensorRecordSort sort -> do
        table' <- addTensorRecord table ident fields
        return (decl, False, table')
  _ -> do
    decl' <- traverse (eliminateInExpr table) decl
    let keep = return (decl', True, table)
    case decl of
      DefFunction (DefFunctionInfo _ ident sort _ _ body)
        | isTypeSynonymSort sort,
          Just recordIdent <- lookupTensorRecordType table body ->
            return (decl', True, addTensorRecordSynonym ident recordIdent table)
        | otherwise -> keep
      _ -> keep

-- | Records a new `@tensor` record in the table.
addTensorRecord ::
  (MonadBackend m, MonadFreeContext Builtin m) =>
  TensorRecordTable ->
  Identifier ->
  RecordFields Builtin ->
  m TensorRecordTable
addTensorRecord table ident fields = do
  info <- getTensorRecordInfo table ident fields
  logDebug MaxDetail $ "Eliminating @tensor record" <+> quotePretty ident <+> "as" <+> prettyVerbose (recordTensorType info)
  return $ table {tensorRecords = Map.insert ident info (tensorRecords table)}

-- | Records a type synonym for a `@tensor` record in the table.
addTensorRecordSynonym :: Identifier -> Identifier -> TensorRecordTable -> TensorRecordTable
addTensorRecordSynonym synonymIdent recordIdent table =
  table {tensorRecordSynonyms = Map.insert synonymIdent recordIdent (tensorRecordSynonyms table)}

-- | Calculates the information about a `@tensor` record from its fields. The
-- fields of a `@tensor` record are all tensors of the same type and shape (as
-- guaranteed by `restrictRecordAnnotatedAsTensor` in the type-checker).
getTensorRecordInfo ::
  (MonadBackend m, MonadFreeContext Builtin m) =>
  TensorRecordTable ->
  Identifier ->
  RecordFields Builtin ->
  m TensorRecordInfo
getTensorRecordInfo table ident fields = runFreshNameBoundContextT $ do
  let fieldNames = fmap (nameOf . fst) fields
  erasedFieldTypes <- traverse (eliminateInExpr table . snd) fields
  forcedFieldTypes <- traverse (forceThunk . Unforced emptyBoundEnv) erasedFieldTypes
  (elementType, fieldDims) <- case forcedFieldTypes of
    firstFieldType : _
      | VTensorType elementType dims <- toTypeValue firstFieldType ->
          (,) <$> deepEval elementType <*> deepEval dims
    _ ->
      developerError $
        "Expected the fields of the @tensor record" <+> quotePretty ident <+> "to be tensors"

  -- The representation of each of the fields, if known.
  let fieldRepresentation (_, fieldType) forcedFieldType =
        case (lookupTensorOfRecords table fieldType, toTypeValue forcedFieldType) of
          -- A tensor of records, whose dimensions are those of the erased
          -- type without the dimensions of the records.
          (Just (info, dims), _) -> tensorOfRecordsRepresentation info dims
          (Nothing, VTensorType _ dims) -> fmap (PlainTensor ()) <$> getDims dims
          _ -> return Nothing
  fieldReps <- sequence <$> zipWithM fieldRepresentation fields forcedFieldTypes
  let representation = do
        reps <- fieldReps
        nonEmptyFields <- NonEmpty.nonEmpty (zip fieldNames reps)
        return $ RecordTensor ident nonEmptyFields

  return $
    TensorRecordInfo
      { recordElementType = elementType,
        recordFieldDims = fieldDims,
        recordFieldNames = fieldNames,
        recordRepresentation = representation
      }

-- | Replaces the `@tensor` records in an expression with their underlying
-- tensors.
eliminateInExpr ::
  forall m.
  (MonadBackend m, MonadFreeContext Builtin m) =>
  TensorRecordTable ->
  Expr Builtin ->
  m (Expr Builtin)
eliminateInExpr table = go
  where
    go :: Expr Builtin -> m (Expr Builtin)
    go expr = case expr of
      -- A type synonym for a record.
      FreeVar {}
        | Just info <- lookupTensorRecordInfo table =<< lookupTensorRecordType table expr ->
            return $ recordTensorType info
        | otherwise -> return expr
      -- The record, or a tensor of records.
      ITensorType (recordElementInfo -> Just info) dims ->
        ITensorType (recordElementType info) . appendRecordDims info <$> go dims
      -- The operations on tensors that are generic in the type of their
      -- elements become the same operations on the underlying tensor. Those
      -- that are not (e.g. `map`) are not supported.
      (getExpr accessAtTensor -> Just (AtTensorArgs (recordElementInfo -> Just info) d ds xs i)) -> do
        args' <- AtTensorArgs (recordElementType info) <$> go d <*> (appendRecordDims info <$> go ds) <*> go xs <*> go i
        return $ mkExpr accessAtTensor args'
      (getExpr accessStackTensor -> Just (StackTensorArgs (recordElementInfo -> Just info) d ds xs)) -> do
        args' <- StackTensorArgs (recordElementType info) <$> go d <*> (appendRecordDims info <$> go ds) <*> traverse go xs
        return $ mkExpr accessStackTensor args'
      (getExpr accessForeachTensor -> Just (ForeachTensorArgs (recordElementInfo -> Just info) d ds f)) -> do
        args' <- ForeachTensorArgs (recordElementType info) <$> go d <*> (appendRecordDims info <$> go ds) <*> go f
        return $ mkExpr accessForeachTensor args'
      (getExpr accessConstTensor -> Just (ConstTensorArgs (recordElementInfo -> Just {}) _ _)) -> unsupported "Creating a constant tensor of `@tensor` records"
      (getExpr accessMapTensor -> Just (MapTensorArgs a b _ _ _))
        | Just {} <- recordElementInfo a -> unsupported "Mapping over a tensor of `@tensor` records"
        | Just {} <- recordElementInfo b -> unsupported "Mapping to a tensor of `@tensor` records"
      (getExpr accessTransposeTensor -> Just (TransposeTensorArgs (recordElementInfo -> Just {}) _ _)) -> unsupported "Transposing a tensor of `@tensor` records"
      App fun args -> goApp fun args
      Pi p binder result -> Pi p <$> traverse go binder <*> go result
      Lam p binder body -> Lam p <$> traverse go binder <*> go body
      Let p bound binder body -> Let p <$> go bound <*> traverse go binder <*> go body
      Record p recordType fields
        | Just info <- recordInfoOf recordType -> stackFields info fields
        | otherwise -> Record p <$> go recordType <*> traverse (traverse go) fields
      RecordProj p recordType record field
        | Just info <- recordInfoOf recordType -> projectField info record field
        | otherwise -> RecordProj p <$> go recordType <*> go record <*> pure field
      -- Any other use of the type of the elements of the tensors of a record.
      Builtin _ (BuiltinType (TensorRecordType ident)) ->
        unsupported $ "Using the `@tensor` record" <+> quotePretty (nameOf ident :: Name) <+> "in this way"
      Universe {} -> return expr
      Builtin {} -> return expr
      BoundVar {} -> return expr
      where
        unsupported :: Doc Void -> m a
        unsupported feature = throwError (UnimplementedFeature (provenanceOf expr) feature :| [])

    goApp :: Expr Builtin -> NonEmpty (Arg Builtin) -> m (Expr Builtin)
    goApp fun args = case (fun, args) of
      -- Quantifiers over a tensor of records (including a record itself)
      -- become quantifiers over the underlying tensor, whose domain records
      -- the structure of the records if it is known.
      (Builtin p (BuiltinFunction (QuantifyRecord q)), typeArg :| [fnArg])
        | Just (info, dims) <- lookupTensorOfRecords table (argExpr typeArg) -> do
            representation <- tensorOfRecordsRepresentation info dims
            let domain = maybe TensorDomain RecordDomain representation
            dims' <- appendRecordDims info <$> go dims
            quantifyTensor p q domain (recordElementType info) dims' <$> traverse go fnArg
      _ -> normApp <$> go fun <*> traverse (traverse go) args

    recordInfoOf :: Type Builtin -> Maybe TensorRecordInfo
    recordInfoOf recordType = lookupTensorRecordInfo table =<< lookupTensorRecordType table recordType

    recordElementInfo :: Type Builtin -> Maybe TensorRecordInfo
    recordElementInfo = lookupRecordElementInfo table

    -- `{a = e1, b = e2}` becomes `stack [e1, e2]`, with the fields in the
    -- order in which they are declared.
    stackFields :: TensorRecordInfo -> RecordFields Builtin -> m (Expr Builtin)
    stackFields info fields = do
      let values = [(nameOf field, value) | (field, value) <- fields]
      let lookupField name = case lookup name values of
            Just value -> go value
            Nothing -> developerError $ "Missing field" <+> quotePretty name <+> "in @tensor record literal"
      elements <- traverse lookupField (recordFieldNames info)
      return $
        mkExpr accessStackTensor $
          StackTensorArgs
            { stackType = recordElementType info,
              stackFirstDim = recordNumberOfFields info,
              stackRemainingDims = recordFieldDims info,
              stackElements = elements
            }

    -- `e.b` becomes `e ! 1`, or directly the value of the field if `e` is a
    -- record literal.
    projectField :: TensorRecordInfo -> Expr Builtin -> FieldName -> m (Expr Builtin)
    projectField info record field = case record of
      Record _ _ fields
        | Just value <- lookup (nameOf field) [(nameOf f, v) | (f, v) <- fields] -> go value
      _ -> do
        let index = case elemIndex (nameOf field) (recordFieldNames info) of
              Just i -> i
              Nothing -> developerError $ "Unknown field" <+> quotePretty (nameOf field) <+> "of @tensor record"
        record' <- go record
        return $
          mkExpr accessAtTensor $
            AtTensorArgs
              { atType = recordElementType info,
                atFirstDim = recordNumberOfFields info,
                atRemainingDims = recordFieldDims info,
                atTensor = record',
                atIndex = IIndexLiteral index (recordNumberOfFields info)
              }

--------------------------------------------------------------------------------
-- Representations of quantified variables

-- | The representation of a variable of the provided shape bound by a
-- quantifier with the provided domain.
getQuantifiedVariableRepresentation ::
  QuantifierDomain ->
  TensorShape ->
  TensorRepresentation () TensorShape
getQuantifiedVariableRepresentation domain shape = case domain of
  TensorDomain -> PlainTensor () shape
  RecordDomain rep
    | shapeOf rep == shape -> rep
    | otherwise ->
        developerError $
          "Variable with representation"
            <+> pretty rep
            <+> "has unexpected shape"
            <+> pretty shape
