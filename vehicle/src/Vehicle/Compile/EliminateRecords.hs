-- | Utilities for compiling quantifiers over records down to quantifiers
-- over tensors and indices.
module Vehicle.Compile.EliminateRecords
  ( eliminateRecordQuantifier,
    getQuantifiedVariableRepresentation,
  )
where

import Control.Monad.Identity (Identity (..))
import Data.Foldable (foldrM)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyVerbose)
import Vehicle.Compile.Resource (TensorRepresentation (..))
import Vehicle.Compile.Scope.Records (constructFromTensorFreeVar)
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor (TensorShape)
import Vehicle.Data.Variable.Bound.Context.Name.Class (MonadNameContext)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, getInstantiatedRecordFields, getRecordProvenance, getTensorisableRecordFields, isTensorRecord)

-- | Eliminates a quantifier over a record. How this is done depends on
-- whether the record is annotated with `@tensor` or not.
eliminateRecordQuantifier ::
  (MonadLogger m, MonadFreeContext Builtin m, MonadNameContext m) =>
  (Quantifier, QuantifyRecordArgs (Thunk Builtin) (Closure Builtin)) ->
  m (Thunk Builtin)
eliminateRecordQuantifier (q, args@QuantifyRecordArgs {..}) = do
  forcedType <- forceThunk quantifyRecordType
  (recordIdent, typeArgs) <- case forcedType of
    VFreeVar ident spine -> return (ident, spine)
    _ -> developerError $ "Expected the type of a record quantifier to be a record but found" <+> prettyVerbose forcedType

  isTensor <- isTensorRecord recordIdent
  if isTensor
    then eliminateTensorRecordQuantifier q recordIdent args
    else eliminatePlainRecordQuantifier q recordIdent typeArgs args

-- | Converts a quantifier over a `@tensor` record into a quantifier over the
-- tensor underlying the record. For example given:
--
--   @tensor
--   record Pair where { a : Real, b : Real }
--
-- then `forall (x : Pair) . body` becomes
-- `forall (x : Tensor Rat [2]) . body[_PairFromTensor x / x]`.
--
-- The new binder keeps the name of the user's variable, and the record is
-- recorded in the domain of the new quantifier, so that the backends can
-- still describe the variable in terms of the original record.
eliminateTensorRecordQuantifier ::
  (MonadLogger m, MonadFreeContext Builtin m, MonadNameContext m) =>
  Quantifier ->
  Identifier ->
  QuantifyRecordArgs (Thunk Builtin) (Closure Builtin) ->
  m (Thunk Builtin)
eliminateTensorRecordQuantifier q recordIdent QuantifyRecordArgs {..} = do
  -- The fields of a `@tensor` record are all tensors of the same type and
  -- shape, so the underlying tensor is formed by stacking them.
  fields <- getTensorisableRecordFields recordIdent
  let (_, firstFieldType) = NonEmpty.head fields
  forcedFieldType <- forceThunk $ Unforced emptyBoundEnv firstFieldType
  let fieldDims = case toTypeValue forcedFieldType of
        VTensorType _ dims -> dims
        _ -> Forced IDimNil
  let dims = Forced $ IDimCons (Forced $ INatLiteral (length fields)) fieldDims

  -- Retype the user's binder, keeping its name.
  let tensorType = Forced $ ITensorType (Forced IRatType) dims
  let tensorBinder = fmap (const tensorType) quantifyRecordBinder

  -- Construct `body[_PairFromTensor x / x]`. Note that the new binder is
  -- in the same position as the old one, so only index 0 needs replacing.
  recordProv <- getRecordProvenance recordIdent
  let fromTensorExpr = App (FreeVar recordProv $ constructFromTensorFreeVar recordIdent) [explicit $ BoundVar recordProv 0]
  let Closure env body = quantifyRecordBody
  let substVar i = if i == 0 then Right fromTensorExpr else Left i
  let newBody = substituteDB 0 substVar body

  let args =
        QuantifyRatTensorArgs
          { quantifyPointwiseDims = Forced IDimNil,
            quantifyBaseDims = dims,
            quantifyBinder = tensorBinder,
            quantifyBody = Closure env newBody,
            quantifyDomain = RecordDomain recordIdent
          }
  return $ Forced $ mkExpr accessQuantifyRatTensor (q, args)

-- | Converts a quantifier over a record that is not annotated with `@tensor`
-- into a sequence of quantifiers over each of its fields. For example given:
--
--   record Pair where { a : Real, b : Index 3 }
--
-- then `forall (x : Pair) . body` becomes
-- `forall (va : Real) . forall (vb : Index 3) . body[{a = va, b = vb} / x]`.
--
-- The quantifier used for each field depends on its type: tensors are
-- quantified over by `QuantifyRatTensor`, indices by `QuantifyIndex` and
-- records by `QuantifyRecord` (which is in turn eliminated by this function).
-- The type-checker guarantees, via the generated `HasQuantifier` instance for
-- the record, that every field has one of these types.
--
-- The new variables are named after the path to the field from the user's
-- variable (e.g. `va` is named `x.a`), so that the backends can still describe
-- them in terms of it.
eliminatePlainRecordQuantifier ::
  (MonadLogger m, MonadFreeContext Builtin m, MonadNameContext m) =>
  Quantifier ->
  Identifier ->
  UnforcedSpine Builtin ->
  QuantifyRecordArgs (Thunk Builtin) (Closure Builtin) ->
  m (Thunk Builtin)
eliminatePlainRecordQuantifier q recordIdent typeArgs QuantifyRecordArgs {..} = do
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
          VTensorType _ dims -> do
            pointwiseDims <- deepEval (Forced IDimNil :: Thunk Builtin)
            baseDims <- deepEval dims
            let quantifier = Builtin p (BuiltinFunction (QuantifyRatTensor q TensorDomain))
            return $ normAppList quantifier [implicit pointwiseDims, implicitIrrelevant baseDims, fn]
          VIndexType size -> do
            sizeExpr <- deepEval size
            let quantifier = Builtin p (DerivedFunction (QuantifyIndex q))
            return $ normAppList quantifier [implicit sizeExpr, fn]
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
  (MonadFreeContext Builtin m) =>
  QuantifierDomain ->
  TensorShape ->
  m (TensorRepresentation ())
getQuantifiedVariableRepresentation domain shape = case domain of
  TensorDomain -> return $ PlainTensor () shape
  RecordDomain recordIdent -> do
    fields <- getTensorisableRecordFields recordIdent
    case shape of
      numberOfFields : fieldShape
        | numberOfFields == length fields -> do
            let mkField (name, _) = (name, PlainTensor () fieldShape)
            return $ RecordTensor recordIdent (fmap mkField fields)
      _ ->
        developerError $
          "Variable of record type"
            <+> quotePretty recordIdent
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
