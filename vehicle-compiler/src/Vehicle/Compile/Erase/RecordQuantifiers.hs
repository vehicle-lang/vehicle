-- | Elimination of quantifiers over records that are not annotated with
-- `@tensor`, by splitting them into quantifiers over the records' fields.
module Vehicle.Compile.Erase.RecordQuantifiers
  ( eraseRecordQuantifiers,
    quantifyTensor,
  )
where

import Control.Monad.Identity (Identity (..))
import Data.Maybe (fromMaybe)
import Vehicle.Compile.Normalise.Force (deepEval, forceThunk)
import Vehicle.Compile.Normalise.TypedValue (TypeValue (..), toTypeValue, pattern VTensorRecordType)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyFriendly, prettyVerbose)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)
import Vehicle.Data.Variable.Bound.Context.Name.Class (MonadNameContext (..), getNameContext)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, getInstantiatedRecordFields, getRecordProvenance, traverseProgDecls)
import Vehicle.Libraries.Stdlib (boolIsFiniteIdent, indexIsFiniteIdent)

-- | Splits every quantifier over a record that is not annotated with
-- `@tensor` into a sequence of quantifiers over each of its fields. For
-- example given:
--
--   record Pair where { a : Real, b : Index 3 }
--
-- then `forall (x : Pair) . body` becomes
-- `forall (va : Real) . forall (vb : Index 3) . body[{a = va, b = vb} / x]`.
--
-- The quantifier used for each field depends on its type: tensors of reals are
-- quantified over by `QuantifyRatTensor`, tensors of indices and Booleans by
-- `QuantifyFinite`, records that are not annotated with `@tensor` are split
-- in turn, and tensors of `@tensor` records (including the records
-- themselves) are quantified over by `QuantifyRecord`. The
-- type-checker guarantees, via the generated `HasQuantifier` instance for the
-- record, that every field has one of these types.
--
-- Quantifiers over `@tensor` records are left for `eraseTensorRecords`, which
-- must therefore be run afterwards. That way the variables for fields of
-- `@tensor` record type can still be described in terms of the record.
-- Enums must already have been erased, as fields of enum type are expected
-- to have become indices.
--
-- The new variables are named after the path to the field from the user's
-- variable (e.g. `va` is named `x.a`), so that the backends can still describe
-- them in terms of it.
eraseRecordQuantifiers :: (MonadLogger m) => Prog Builtin -> m (Prog Builtin)
eraseRecordQuantifiers prog =
  logCompilerSection2 MinDetail "elimination of record quantifiers" $ do
    result <- traverseProgDecls prog $ \decl ->
      Just <$> runFreshNameBoundContextT (traverse (traverseBuiltinsUnderBindersM addNameToContext eraseInBuiltin) decl)
    logDebug MidDetail $ prettyFriendly result
    return result
  where
    eraseInBuiltin p b args = case b of
      BuiltinFunction (QuantifyRecord q) -> case args of
        [typeArg, fnArg] -> eraseRecordQuantifier p q typeArg fnArg
        _ -> developerError $ "Expected a record quantifier to be applied to a type and a function but found" <+> prettyVerbose (normAppList (Builtin p b) args)
      _ -> return $ normAppList (Builtin p b) args

-- | Splits a quantifier over a record into quantifiers over its fields, unless
-- the record is annotated with `@tensor`. The arguments of the quantifier must
-- already have had their record quantifiers eliminated.
eraseRecordQuantifier ::
  (MonadLogger m, MonadFreeContext Builtin m, MonadNameContext m) =>
  Provenance ->
  Quantifier ->
  Arg Builtin ->
  Arg Builtin ->
  m (Expr Builtin)
eraseRecordQuantifier p q typeArg fnArg = do
  let recordType = argExpr typeArg
  env <- namedBoundContextToEnv <$> getNameContext
  forcedType <- forceThunk (Unforced env recordType)
  case forcedType of
    -- The name of a `@tensor` record is scoped as a tensor of rank zero.
    ITensorType {} -> return $ normAppList (Builtin p (BuiltinFunction (QuantifyRecord q))) [typeArg, fnArg]
    VFreeVar recordIdent typeArgs -> splitRecordQuantifier q recordIdent typeArgs recordType (argExpr fnArg)
    _ -> developerError $ "Expected the type of a record quantifier to be a record but found" <+> prettyVerbose forcedType

splitRecordQuantifier ::
  (MonadLogger m, MonadFreeContext Builtin m, MonadNameContext m) =>
  Quantifier ->
  Identifier ->
  UnforcedSpine Builtin ->
  Type Builtin ->
  Expr Builtin ->
  m (Expr Builtin)
splitRecordQuantifier q recordIdent typeArgs recordType fn = do
  fields <- getInstantiatedRecordFields recordIdent typeArgs
  p <- getRecordProvenance recordIdent
  let numberOfFields = length fields

  -- The quantified function may not be a lambda, in which case it is
  -- eta-expanded.
  let (binder, body) = case fn of
        Lam _ lamBinder lamBody -> (lamBinder, lamBody)
        _ -> (mkExplicitBinder recordType Nothing, normAppList (liftDBIndices 1 fn) [explicit (BoundVar p 0)])
  let variableName = fromMaybe "_" (nameOf binder)

  -- Construct `body[{a = va, b = vb} / x]`, where `va` and `vb` are the new
  -- variables for the fields. The new binders replace the old binder, so the
  -- remaining variables are lifted accordingly.
  let fieldValue i = BoundVar p (Ix (numberOfFields - 1 - i))
  let liftedRecordType = liftDBIndices (Lv numberOfFields) recordType
  let recordValue = Record p liftedRecordType [(FieldName p fieldName, fieldValue i) | ((fieldName, _), i) <- zip fields [0 ..]]
  let substVar i = if i == 0 then Right recordValue else Left (Ix (unIx i + numberOfFields - 1))
  let newBody = reduceFieldProjections recordIdent $ substituteDB 0 substVar body

  -- Quantify over each field in turn, with the first field outermost. Each
  -- field is quantified over in the context of the variables for the
  -- preceding fields, so that the types of the fields, which may refer to
  -- variables bound outside of the quantifier, are lifted over them.
  let quantifyFields = \case
        [] -> return newBody
        (fieldName, fieldType) : remainingFields -> do
          fieldTypeExpr <- deepEval fieldType
          let fieldVariableName = variableName <> "." <> fieldName
          let fieldBinder =
                binder
                  { binderDisplayForm = BinderDisplayForm (NameAndType fieldVariableName p) False,
                    binderValue = fieldTypeExpr
                  }
          innerExpr <- addNameToContext fieldBinder (quantifyFields remainingFields)
          let fieldFn = explicit $ Lam p fieldBinder innerExpr
          forcedFieldType <- forceThunk fieldType
          case toTypeValue forcedFieldType of
            VTensorType elemType dims -> do
              forcedElemType <- forceThunk elemType
              case forcedElemType of
                -- Fields whose type is a tensor of `@tensor` records,
                -- including the record itself, whose name is scoped as a
                -- tensor of rank zero.
                VTensorRecordType {} ->
                  eraseRecordQuantifier p q (implicitIrrelevant fieldTypeExpr) fieldFn
                _ -> do
                  elemTypeExpr <- deepEval elemType
                  dimsExpr <- deepEval dims
                  return $ quantifyTensor p q TensorDomain elemTypeExpr dimsExpr fieldFn
            VTypeFreeVar {} ->
              eraseRecordQuantifier p q (implicitIrrelevant fieldTypeExpr) fieldFn
            _ ->
              developerError $
                "Unexpected type of field"
                  <+> quotePretty fieldName
                  <+> "in quantified record"
                  <+> quotePretty recordIdent
                  <> ":"
                    <+> prettyVerbose forcedFieldType

  quantifyFields fields

-- | A quantifier over the tensors with the provided type of elements and
-- dimensions. Tensors of `Bool` and `Index n` are quantified over using their
-- `IsFinite` instances, and tensors of reals over the provided domain.
quantifyTensor :: Provenance -> Quantifier -> QuantifierDomain -> Expr Builtin -> Expr Builtin -> Arg Builtin -> Expr Builtin
quantifyTensor p q domain elemType dims fn = case elemType of
  IBoolType -> quantifyFinite (INatLiteral 2) (FreeVar p boolIsFiniteIdent)
  IIndexType size -> quantifyFinite size (App (FreeVar p indexIsFiniteIdent) [implicit size])
  IRatType -> do
    let quantifier = Builtin p (BuiltinFunction (QuantifyRatTensor q domain))
    normAppList quantifier [implicit IDimNil, implicitIrrelevant dims, fn]
  _ -> developerError $ "Unexpected type of elements of quantified tensor" <+> prettyVerbose elemType
  where
    quantifyFinite size instArg = do
      let quantifier = Builtin p (DerivedFunction (QuantifyFinite q))
      normAppList quantifier [implicit elemType, implicit size, implicit dims, instanceArg instArg, fn]

-- | Reduces applications of the provided record's projection functions to
-- record literals.
--
-- A field access `q.x` in the specification is represented internally as an
-- application `x q` of the projection function `x` generated for the record
-- (see `createRecordProjectionFn`). Therefore when `splitRecordQuantifier`
-- substitutes the record literal `{x = vx, y = vy}` for `q`, where `vx` and
-- `vy` are the new variables for the fields, `q.x` becomes
-- `x {x = vx, y = vy}`. This function reduces it to `vx`, so that the
-- variables for the fields appear directly, e.g. in error messages.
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
