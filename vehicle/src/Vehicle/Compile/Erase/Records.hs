-- | Utilities for compiling away records.
--
-- Records annotated with `@tensor` are eliminated from the whole program in a
-- single pass (`eraseTensorRecords`) before it is passed to the loss and
-- solver backends. Quantifiers over other records are split into quantifiers
-- over their fields by the backends themselves (`eraseRecordQuantifier`),
-- as the name of the user's variable is only known once the quantifier has
-- been applied.
module Vehicle.Compile.Erase.Records
  ( eraseTensorRecords,
    RecordCtx,
    eraseRecordQuantifier,
    getQuantifiedVariableRepresentation,
  )
where

import Control.Monad.Identity (Identity (..))
import Data.Foldable (foldrM)
import Data.List (elemIndex)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Normalise.Builtin (getDims)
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
import Vehicle.Data.Variable.Bound.Context.Name.Class (MonadNameContext)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, addDeclToContext, getInstantiatedRecordFields, getRecordProvenance, isTensorRecord, runFreshFreeContextT)
import Vehicle.Libraries.Stdlib (boolIsFiniteIdent, indexIsFiniteIdent)

--------------------------------------------------------------------------------
-- Elimination of `@tensor` records

-- | For each record that is not annotated with `@tensor`, the representation
-- of each of its fields whose type was a `@tensor` record. This allows the
-- variables introduced by `eraseRecordQuantifier` for those fields to
-- still be described in terms of the original record, even though the types
-- of the fields are now tensors.
type RecordCtx = Map Identifier (Map Name (TensorRepresentation () TensorShape))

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
  m (Prog Builtin, RecordCtx)
eraseTensorRecords (Main decls) =
  logCompilerSection2 MinDetail "elimination of @tensor records" $
    runFreshFreeContextT (Proxy @Builtin) $ do
      (decls', recordCtx) <- goDecls emptyTable mempty decls
      let result = Main decls'
      logDebug MidDetail $ prettyFriendly result
      return (result, recordCtx)
  where
    goDecls table recordCtx = \case
      [] -> return ([], recordCtx)
      d : ds -> do
        (d', keep, table', recordCtx') <- eliminateTensorRecordsInDecl table recordCtx d
        (ds', finalRecordCtx) <- addDeclToContext d' $ goDecls table' recordCtx' ds
        return (if keep then d' : ds' else ds', finalRecordCtx)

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
  RecordCtx ->
  Decl Builtin ->
  m (Decl Builtin, Bool, TensorRecordTable, RecordCtx)
eliminateTensorRecordsInDecl table recordCtx decl = do
  let decl' = fmap (eliminateInExpr table) decl
  let keep = return (decl', True, table, recordCtx)
  case decl of
    DefRecord _ ident sort _ fields _
      | isAnnotatedAsTensor sort -> do
          table' <- addTensorRecord table ident fields
          return (decl', False, table', recordCtx)
      | otherwise ->
          return (decl', True, table, addTensorRecordFields table ident fields recordCtx)
    DefFunction _ ident sort _ body
      | isTypeDeclSort sort,
        Just recordIdent <- lookupTensorRecordType table body ->
          return (decl', True, addTensorRecordSynonym ident recordIdent table, recordCtx)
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

-- | Records the representations of the fields of a record (not annotated
-- with `@tensor`) whose types are `@tensor` records.
addTensorRecordFields :: TensorRecordTable -> Identifier -> RecordFields Builtin -> RecordCtx -> RecordCtx
addTensorRecordFields table ident fields recordCtx
  | Map.null fieldReps = recordCtx
  | otherwise = Map.insert ident fieldReps recordCtx
  where
    fieldReps = Map.fromList (mapMaybe fieldRep fields)
    fieldRep (field, fieldType) = do
      recordIdent <- lookupTensorRecordType table fieldType
      rep <- recordRepresentation =<< lookupTensorRecordInfo table recordIdent
      return (nameOf field, rep)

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
  fieldReps <- sequence <$> sequence (zipWith fieldRepresentation fields forcedFieldTypes)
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
      Hole {} -> expr
      Meta {} -> expr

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
-- Elimination of quantifiers over other records

-- | Eliminates a quantifier over a record that is not annotated with
-- `@tensor` (quantifiers over `@tensor` records having already been
-- eliminated by `eraseTensorRecords`).
eraseRecordQuantifier ::
  (MonadLogger m, MonadFreeContext Builtin m, MonadNameContext m) =>
  RecordCtx ->
  (Quantifier, QuantifyRecordArgs (Thunk Builtin) (Closure Builtin)) ->
  m (Thunk Builtin)
eraseRecordQuantifier recordCtx (q, args@QuantifyRecordArgs {..}) = do
  forcedType <- forceThunk quantifyRecordType
  (recordIdent, typeArgs) <- case forcedType of
    VFreeVar ident spine -> return (ident, spine)
    _ -> developerError $ "Expected the type of a record quantifier to be a record but found" <+> prettyVerbose forcedType

  isTensor <- isTensorRecord recordIdent
  if isTensor
    then developerError $ "Quantifiers over the @tensor record" <+> quotePretty recordIdent <+> "should have been eliminated"
    else eliminatePlainRecordQuantifier recordCtx q recordIdent typeArgs args

-- | Converts a quantifier over a record that is not annotated with `@tensor`
-- into a sequence of quantifiers over each of its fields. For example given:
--
--   record Pair where { a : Real, b : Index 3 }
--
-- then `forall (x : Pair) . body` becomes
-- `forall (va : Real) . forall (vb : Index 3) . body[{a = va, b = vb} / x]`.
--
-- The quantifier used for each field depends on its type: tensors (including
-- `@tensor` records, which have already been replaced by their underlying
-- tensors) are quantified over by `QuantifyRatTensor`, indices and Booleans by
-- `QuantifyFinite` and records by `QuantifyRecord` (which is in turn
-- eliminated by this function). The type-checker guarantees, via the
-- generated `HasQuantifier` instance for the record, that every field has one
-- of these types.
--
-- The new variables are named after the path to the field from the user's
-- variable (e.g. `va` is named `x.a`), so that the backends can still describe
-- them in terms of it.
eliminatePlainRecordQuantifier ::
  (MonadLogger m, MonadFreeContext Builtin m, MonadNameContext m) =>
  RecordCtx ->
  Quantifier ->
  Identifier ->
  UnforcedSpine Builtin ->
  QuantifyRecordArgs (Thunk Builtin) (Closure Builtin) ->
  m (Thunk Builtin)
eliminatePlainRecordQuantifier recordCtx q recordIdent typeArgs QuantifyRecordArgs {..} = do
  fields <- getInstantiatedRecordFields recordIdent typeArgs
  p <- getRecordProvenance recordIdent
  let numberOfFields = length fields
  let variableName = fromMaybe "_" (nameOf quantifyRecordBinder)

  -- Note that types of the record and its fields are closed, and therefore
  -- don't need lifting when placed under the new binders.
  recordType <- deepEval quantifyRecordType

  -- Construct `body[{a = va, b = vb} / x]`, where `va` and `vb` are the new
  -- variables for the fields. The new binders replace the old binder, so the
  -- remaining variables are lifted accordingly.
  let fieldValue i = BoundVar p (Ix (numberOfFields - 1 - i))
  let recordValue = Record p recordType [(FieldName p fieldName, fieldValue i) | ((fieldName, _), i) <- zip fields [0 ..]]
  let Closure env body = quantifyRecordBody
  let substVar i = if i == 0 then Right recordValue else Left (Ix (unIx i + numberOfFields - 1))
  let newBody = reduceFieldProjections recordIdent $ substituteDB 0 substVar body

  -- A quantifier over a finite type with the provided size and `IsFinite` instance.
  let quantifyFinite domain size instArg fn = do
        let quantifier = Builtin p (DerivedFunction (QuantifyFinite q))
        normAppList quantifier [implicit domain, implicit size, instanceArg instArg, fn]

  -- Quantify over each field in turn, with the first field outermost.
  let quantifyField (fieldName, fieldType) innerExpr = do
        fieldTypeExpr <- deepEval fieldType
        let fieldVariableName = variableName <> "." <> fieldName
        let fieldBinder =
              quantifyRecordBinder
                { binderDisplayForm = BinderDisplayForm (NameAndType fieldVariableName p) False,
                  binderValue = fieldTypeExpr
                }
        let fn = explicit $ Lam p fieldBinder innerExpr
        forcedFieldType <- forceThunk fieldType
        case toTypeValue forcedFieldType of
          VTensorType elemType dims -> do
            forcedElemType <- forceThunk elemType
            forcedDims <- forceThunk dims
            case (forcedElemType, forcedDims) of
              -- Fields of type `Bool` are quantified over using its `IsFinite` instance.
              (IBoolType, IDimNil) -> do
                let instArg = FreeVar p boolIsFiniteIdent
                return $ quantifyFinite fieldTypeExpr (INatLiteral 2) instArg fn
              _ -> do
                pointwiseDims <- deepEval (Forced IDimNil :: Thunk Builtin)
                baseDims <- deepEval dims
                -- Remember if the field was originally a `@tensor` record.
                let domain = maybe TensorDomain RecordDomain $ Map.lookup fieldName =<< Map.lookup recordIdent recordCtx
                let quantifier = Builtin p (BuiltinFunction (QuantifyRatTensor q domain))
                return $ normAppList quantifier [implicit pointwiseDims, implicitIrrelevant baseDims, fn]
          VIndexType size -> do
            sizeExpr <- deepEval size
            let instArg = App (FreeVar p indexIsFiniteIdent) [implicit sizeExpr]
            return $ quantifyFinite fieldTypeExpr sizeExpr instArg fn
          VTypeFreeVar {} -> do
            let quantifier = Builtin p (BuiltinFunction (QuantifyRecord q))
            return $ normAppList quantifier [implicitIrrelevant fieldTypeExpr, fn]
          _ ->
            developerError $
              "Unexpected type of field"
                <+> quotePretty fieldName
                <+> "in quantified record"
                <+> quotePretty recordIdent
                <> ":"
                  <+> prettyVerbose forcedFieldType

  result <- foldrM quantifyField newBody fields
  return $ Unforced env result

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

-- | Reduces applications of the provided record's projection functions to
-- record literals.
--
-- A field access `q.x` in the specification is represented internally as an
-- application `x q` of the projection function `x` generated for the record
-- (see `createRecordProjectionFn`). Therefore when
-- `eliminatePlainRecordQuantifier` substitutes the record literal
-- `{x = vx, y = vy}` for `q`, where `vx` and `vy` are the new variables for
-- the fields, `q.x` becomes `x {x = vx, y = vy}`. This function reduces it to
-- `vx`, so that the variables for the fields appear directly, e.g. in error
-- messages.
reduceFieldProjections :: Identifier -> Expr Builtin -> Expr Builtin
reduceFieldProjections recordIdent = runIdentity . traverseFreeVarsM (const id) reduce
  where
    reduce recGo p ident args = do
      args' <- traverseArgs recGo args
      case reverse args' of
        lastArg : _
          | isExplicit lastArg,
            Record _ _ fields <- argExpr lastArg,
            Just value <- lookup ident [(fieldAccessIdentifier recordIdent field, value) | (field, value) <- fields] ->
              return value
        _ -> return $ normAppList (FreeVar p ident) args'
