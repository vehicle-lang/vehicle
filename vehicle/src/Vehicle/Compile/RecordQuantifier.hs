-- | Utilities for compiling quantifiers over `@tensor` records down to
-- quantifiers over the tensors underlying them.
module Vehicle.Compile.RecordQuantifier
  ( eliminateRecordQuantifier,
    getQuantifiedVariableRepresentation,
  )
where

import Data.List.NonEmpty qualified as NonEmpty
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
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, getRecordProvenance, getTensorisableRecordFields)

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
eliminateRecordQuantifier ::
  (MonadLogger m, MonadFreeContext Builtin m, MonadNameContext m) =>
  (Quantifier, QuantifyRecordArgs (Thunk Builtin) (Closure Builtin)) ->
  m (Thunk Builtin)
eliminateRecordQuantifier (q, QuantifyRecordArgs {..}) = do
  forcedType <- forceThunk quantifyRecordType
  recordIdent <- case forcedType of
    VFreeVar ident _spine -> return ident
    _ -> developerError $ "Expected the type of a record quantifier to be a record but found" <+> prettyVerbose forcedType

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
