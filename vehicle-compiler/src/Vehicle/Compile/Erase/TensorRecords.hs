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
import Data.List (elemIndex)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Erase.Enums (eraseEnums)
import Vehicle.Compile.Erase.RecordQuantifiers (eraseRecordQuantifiers)
import Vehicle.Compile.Normalise.Evaluate (getDims)
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly, prettyVerbose)
import Vehicle.Compile.Resource (TensorRepresentation (..))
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
eraseEnumsAndTensorRecordsAndRecordQuantifiers :: (MonadLogger m) => Prog Builtin -> m (Prog Builtin)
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
--   * the type `Pair` becomes `Tensor Rat [2]`,
--   * the record literal `{a = e1, b = e2}` becomes `stack [e1, e2]`,
--   * the projection `e.b` becomes `e ! 1`,
--   * the quantifier over `Pair` becomes a quantifier over `Tensor Rat [2]`
--     whose domain records the structure of the record, so that the backends
--     can still describe the variable in terms of the original record.
--
-- The declarations of the records themselves are removed from the program.
eraseTensorRecords ::
  (MonadLogger m) =>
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

recordDomain :: TensorRecordInfo -> QuantifierDomain
recordDomain = maybe TensorDomain RecordDomain . recordRepresentation

data TensorRecordTable = TensorRecordTable
  { -- | The `@tensor` records encountered so far.
    tensorRecords :: Map Identifier TensorRecordInfo,
    -- | Type synonyms for `@tensor` records, along with the record.
    tensorRecordSynonyms :: Map Identifier Identifier
  }

emptyTable :: TensorRecordTable
emptyTable = TensorRecordTable mempty mempty

-- | Returns the `@tensor` record, if any, that the identifier refers to.
lookupTensorRecordIdent :: TensorRecordTable -> Identifier -> Maybe Identifier
lookupTensorRecordIdent table ident
  | Map.member ident (tensorRecords table) = Just ident
  | otherwise = Map.lookup ident (tensorRecordSynonyms table)

-- | Returns the `@tensor` record, if any, that the type refers to.
lookupTensorRecordType :: TensorRecordTable -> Type Builtin -> Maybe Identifier
lookupTensorRecordType table = \case
  FreeVar _ ident -> lookupTensorRecordIdent table ident
  _ -> Nothing

lookupTensorRecordInfo :: TensorRecordTable -> Identifier -> Maybe TensorRecordInfo
lookupTensorRecordInfo table ident = Map.lookup ident (tensorRecords table)

-- | Eliminates the `@tensor` records in a declaration. Also returns whether
-- the declaration should be kept, and the updated information about the
-- records encountered so far.
eliminateTensorRecordsInDecl ::
  (MonadLogger m, MonadFreeContext Builtin m) =>
  TensorRecordTable ->
  Decl Builtin ->
  m (Decl Builtin, Bool, TensorRecordTable)
eliminateTensorRecordsInDecl table decl = do
  let decl' = fmap (eliminateInExpr table) decl
  let keep = return (decl', True, table)
  case decl of
    DefRecord _ ident sort _ fields _
      | isAnnotatedAsTensor sort -> do
          table' <- addTensorRecord table ident fields
          return (decl', False, table')
      | otherwise -> keep
    DefFunction _ ident sort _ body
      | isTypeDeclSort sort,
        Just recordIdent <- lookupTensorRecordType table body ->
          return (decl', True, addTensorRecordSynonym ident recordIdent table)
      | otherwise -> keep
    _ -> keep

-- | Records a new `@tensor` record in the table.
addTensorRecord ::
  (MonadLogger m, MonadFreeContext Builtin m) =>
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
  (MonadLogger m, MonadFreeContext Builtin m) =>
  TensorRecordTable ->
  Identifier ->
  RecordFields Builtin ->
  m TensorRecordInfo
getTensorRecordInfo table ident fields = runFreshNameBoundContextT $ do
  let fieldNames = fmap (nameOf . fst) fields
  forcedFieldTypes <- traverse (\(_, t) -> forceThunk $ Unforced emptyBoundEnv (eliminateInExpr table t)) fields
  (elementType, fieldDims) <- case forcedFieldTypes of
    firstFieldType : _
      | VTensorType elementType dims <- toTypeValue firstFieldType ->
          (,) <$> deepEval elementType <*> deepEval dims
    _ ->
      developerError $
        "Expected the fields of the @tensor record" <+> quotePretty ident <+> "to be tensors"

  -- The representation of each of the fields, if known.
  let fieldRepresentation (_, fieldType) forcedFieldType =
        case lookupTensorRecordType table fieldType of
          Just recordIdent -> return $ recordRepresentation =<< lookupTensorRecordInfo table recordIdent
          Nothing -> case toTypeValue forcedFieldType of
            VTensorType _ dims -> fmap (PlainTensor ()) <$> getDims dims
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
eliminateInExpr :: TensorRecordTable -> Expr Builtin -> Expr Builtin
eliminateInExpr table = go
  where
    go :: Expr Builtin -> Expr Builtin
    go expr = case expr of
      FreeVar _ ident
        | Just info <- lookupTensorRecordInfo table =<< lookupTensorRecordIdent table ident ->
            recordTensorType info
        | otherwise -> expr
      App fun args -> goApp fun args
      Pi p binder result -> Pi p (fmap go binder) (go result)
      Lam p binder body -> Lam p (fmap go binder) (go body)
      Let p bound binder body -> Let p (go bound) (fmap go binder) (go body)
      Record p recordType fields
        | Just info <- recordInfoOf recordType -> stackFields info fields
        | otherwise -> Record p (go recordType) (fmap (fmap go) fields)
      RecordProj p recordType record field
        | Just info <- recordInfoOf recordType -> projectField info record field
        | otherwise -> RecordProj p (go recordType) (go record) field
      Universe {} -> expr
      Builtin {} -> expr
      BoundVar {} -> expr

    goApp :: Expr Builtin -> NonEmpty (Arg Builtin) -> Expr Builtin
    goApp fun args = case (fun, args) of
      -- Quantifiers over a record become quantifiers over its underlying tensor.
      (Builtin p (BuiltinFunction (QuantifyRecord q)), typeArg :| rest)
        | Just info <- recordInfoOf (argExpr typeArg) -> do
            let quantifier = Builtin p (BuiltinFunction (QuantifyRatTensor q (recordDomain info)))
            let dimArgs = [implicit IDimNil, implicitIrrelevant (recordTensorDims info)]
            normAppList quantifier (dimArgs <> fmap (fmap go) rest)
      _ -> normApp (go fun) (fmap (fmap go) args)

    recordInfoOf :: Type Builtin -> Maybe TensorRecordInfo
    recordInfoOf recordType = lookupTensorRecordInfo table =<< lookupTensorRecordType table recordType

    -- `{a = e1, b = e2}` becomes `stack [e1, e2]`, with the fields in the
    -- order in which they are declared.
    stackFields :: TensorRecordInfo -> RecordFields Builtin -> Expr Builtin
    stackFields info fields = do
      let values = [(nameOf field, value) | (field, value) <- fields]
      let lookupField name = case lookup name values of
            Just value -> go value
            Nothing -> developerError $ "Missing field" <+> quotePretty name <+> "in @tensor record literal"
      mkExpr accessStackTensor $
        StackTensorArgs
          { stackType = recordElementType info,
            stackFirstDim = recordNumberOfFields info,
            stackRemainingDims = recordFieldDims info,
            stackElements = fmap lookupField (recordFieldNames info)
          }

    -- `e.b` becomes `e ! 1`, or directly the value of the field if `e` is a
    -- record literal.
    projectField :: TensorRecordInfo -> Expr Builtin -> FieldName -> Expr Builtin
    projectField info record field = case record of
      Record _ _ fields
        | Just value <- lookup (nameOf field) [(nameOf f, v) | (f, v) <- fields] -> go value
      _ -> do
        let index = case elemIndex (nameOf field) (recordFieldNames info) of
              Just i -> i
              Nothing -> developerError $ "Unknown field" <+> quotePretty (nameOf field) <+> "of @tensor record"
        mkExpr accessAtTensor $
          AtTensorArgs
            { atType = recordElementType info,
              atFirstDim = recordNumberOfFields info,
              atRemainingDims = recordFieldDims info,
              atTensor = go record,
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
