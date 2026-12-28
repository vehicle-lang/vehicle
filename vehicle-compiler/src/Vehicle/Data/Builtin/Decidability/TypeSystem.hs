{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Decidability.TypeSystem () where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Proxy (Proxy (..))
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Bidirectional (checkDeclType, checkNetworkTypes)
import Vehicle.Compile.Type.Core
import Vehicle.Compile.Type.Meta.Set (MetaSet)
import Vehicle.Compile.Type.Meta.Set qualified as MetaSet
import Vehicle.Compile.Type.Monad
import Vehicle.Compile.Type.Monad.Class (prependMissingFreeVarImplicitArgs)
import Vehicle.Compile.Type.System
import Vehicle.Data.Builtin.Decidability
import Vehicle.Data.Builtin.Decidability.Type ()
import Vehicle.Data.Builtin.Standard
  ( Builtin (..),
    BuiltinConstructor (..),
    BuiltinFunction (..),
    BuiltinType (..),
    DerivedFunction (..),
  )
import Vehicle.Data.Code.Interface.Patterns (pattern IBoolType, pattern ITensorType)
import Vehicle.Data.Variable.Bound.Context.Generic (BoundCtx)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))
import Prelude hiding (pi)

--------------------------------------------------------------------------------
-- Type system
--------------------------------------------------------------------------------

instance TypeSystem DecidabilityBuiltin where
  convertExpr = convertDecidabilityExpr
  convertRecord = traverse convertDecidabilityExpr
  restrictPropertyType = restrictDecidabilityPropertyType
  checkParameter = checkParameterDecl
  checkDataset = checkDatasetDecl
  checkNetwork = checkNetworkDecl
  restrictRecordAnnotatedAsTensor = restrictDecidabilityRecordAnnotatedAsTensor
  generaliseRecordDefinitions _ = False
  subtypingSystem = Just decidabilitySubtyping
  additionalChecksAfterTyping = return
  generateAdditionalDeclarations _ _ = []
  additionalConstraintSystem = Nothing

--------------------------------------------------------------------------------
-- Conversion
--------------------------------------------------------------------------------

convertToDecidabilityBuiltins ::
  forall m.
  (MonadTypeChecker DecidabilityBuiltin m) =>
  BuiltinUpdate m Name MetaID Builtin DecidabilityBuiltin
convertToDecidabilityBuiltins p b args = return $
  case b of
    BuiltinFunction f -> do
      case f of
        -- Convert to type-classes for resolution
        Not -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC FieldNot)
        And -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC FieldAnd)
        Or -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC FieldOr)
        Implies -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC FieldImplies)
        CompareRatTensor op -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC $ FieldCompareRatTensor op)
        ForeachTensor -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC FieldForeachTensor)
        ReduceAndTensor -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC FieldReduceAnd)
        ReduceOrTensor -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC FieldReduceOr)
        ForeachVector -> insertTypeArgumentAndConvertTo (VectorTypeClassFieldTC FieldForeachVector)
        CompareIndex op -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC $ FieldCompareIndex op)
        CompareNat op -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC $ FieldCompareNat op)
        QuantifyRatTensor q d -> quantifier q d
        -- Indexing needs the elements of the container, and a container that has
        -- been converted to a single `Prop` no longer has any. Therefore the
        -- container must always be data, although its elements may be `Prop`.
        AtVector -> sameFunction f
        AtTensor -> sameFunction f
        -- Nothing needs to change
        QuantifyRecord {} -> sameFunction f
        QuantifyFiniteTensor {} -> sameFunction f
        If -> sameFunction f
        Neg {} -> sameFunction f
        Add {} -> sameFunction f
        Sub {} -> sameFunction f
        Mul {} -> sameFunction f
        Div {} -> sameFunction f
        Min {} -> sameFunction f
        Max {} -> sameFunction f
        Pow {} -> sameFunction f
        Exp {} -> sameFunction f
        Log {} -> sameFunction f
        ReduceAddRatTensor -> sameFunction f
        ReduceMulRatTensor -> sameFunction f
        ReduceMinRatTensor -> sameFunction f
        ReduceMaxRatTensor -> sameFunction f
        FoldList -> sameFunction f
        MapList -> sameFunction f
        ReverseList -> sameFunction f
        AppendList -> sameFunction f
        Iterate -> sameFunction f
        Transpose -> sameFunction f
        MapTensor -> sameFunction f
        StackTensor -> sameFunction f
        ConstTensor -> sameFunction f
        Case {} -> sameFunction f
        EnumToIndex {} -> sameFunction f
        EnumFromIndex {} -> sameFunction f
        SearchRatTensor {} -> developerError "Should not encounter SearchRatTensor as only created internally"
        WhereTensor {} -> developerError "Should not encounter WhereTensor as only created internally"
    BuiltinConstructor c -> do
      let original = normAppList (Builtin p (StandardBuiltinConstructor c)) args
      case c of
        VectorLiteral {} -> castWith (VectorTypeClassFieldTC FieldFromVectorLiteral) original
        _ -> original
    BuiltinType s -> do
      let b' = case s of
            TensorType -> DecidabilityBuiltinTypeClassOp TensorTypeTC
            VectorType -> DecidabilityBuiltinTypeClassOp VectorTypeTC
            _ -> StandardBuiltinType s
      normAppList (Builtin p b') args
    DerivedFunction f -> case f of
      TypeAnn -> sameDerivedFunction f
      QuantifyFinite q -> case args of
        -- The size of the finite type and its `IsFinite` instance are not
        -- needed to determine decidability, nor by the ITP backends which
        -- quantify over the type directly, so they are removed here. This
        -- avoids having to type the `IsFinite` record in this system.
        [tElem, _size, dims, InstanceArg {}, predicate] ->
          normAppList (Builtin p $ DecidabilityBuiltinTypeClassOp (TensorTypeClassFieldTC $ FieldQuantifyFinite q)) [implicit (Hole p "_"), finiteDomain tElem dims, predicate]
        _ -> developerError $ "Malformed" <+> quotePretty (QuantifyFinite q) <+> "with" <+> pretty (length args) <+> "arguments"
      QuantifyInList q -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC $ FieldQuantifyInList q)
    _ -> monomorphisationError b args
  where
    -- Nothing changes
    sameDerivedFunction f = normAppList (Builtin p (StandardBuiltinDerivedFunction f)) args
    sameFunction f = normAppList (Builtin p (StandardBuiltinFunction f)) args
    quantifier q d = case args of
      [] -> developerError "unexpected quantifier args"
      -- We remove the extra unused _pDims in this pass as we don't need it in the decidability backend.
      _pDims : as -> normAppList (Builtin p (StandardBuiltinFunction $ QuantifyRatTensor q d)) as

    -- The variable bound by a quantifier over a finite type ranges over the
    -- tensors of that type, and so if the type is `Bool` they must be the
    -- tensors of the decidable `Bool` rather than of `Prop`. Otherwise, e.g.
    -- `exists (b : Bool) . b` would be translated to `exists (b : Prop) . b`.
    -- Any use of the variable as a `Prop` (e.g. `b and (forall x . ...)`) is
    -- then handled by the coercion from `Bool` to `Prop` (see `decidabilitySubtyping`).
    -- Hence the domain is the type of the tensors itself, rather than the
    -- type-class operation that would choose between them.
    finiteDomain tElem dims = flip fmap tElem $ \t ->
      normAppList (Builtin p (StandardBuiltinType TensorType)) [explicit t, explicit (argExpr dims)]

    -- Apply a cast
    castWith f original = normAppList (Builtin p $ DecidabilityBuiltinTypeClassOp f) [explicit original]

    insertTypeArgumentAndConvertTo f = do
      let newArgs = implicit (Hole p "_") : args
      normAppList (Builtin p $ DecidabilityBuiltinTypeClassOp f) newArgs

convertDecidabilityExpr ::
  (MonadTypeChecker DecidabilityBuiltin m) =>
  ScopedExpr Builtin ->
  m (UncheckedExpr DecidabilityBuiltin)
convertDecidabilityExpr expr =
  prependMissingFreeVarImplicitArgs =<< traverseBuiltinsM convertToDecidabilityBuiltins (weakenMetas expr)

--------------------------------------------------------------------------------
-- Resources
--------------------------------------------------------------------------------

-- | Checks the type of a parameter, which has no restrictions in the
-- decidability type system.
checkParameterDecl ::
  (MonadTypeChecker DecidabilityBuiltin m) =>
  DefParameterInfo (ScopedExpr Builtin) ->
  m (DefParameterInfo (CheckingExpr DecidabilityBuiltin))
checkParameterDecl info = do
  checkedType <- checkDecidabilityResourceType (defParameterIdentifier info) (defParameterType info)
  return
    info
      { defParameterType = checkedType
      }

-- | Checks the type of a dataset, which has no restrictions in the
-- decidability type system.
checkDatasetDecl ::
  (MonadTypeChecker DecidabilityBuiltin m) =>
  DefDatasetInfo (ScopedExpr Builtin) ->
  m (DefDatasetInfo (CheckingExpr DecidabilityBuiltin))
checkDatasetDecl info = do
  checkedType <- checkDecidabilityResourceType (defDatasetIdentifier info) (defDatasetType info)
  return
    info
      { defDatasetType = checkedType
      }

-- | Checks the types of a network, which have no restrictions in the
-- decidability type system.
checkNetworkDecl ::
  (MonadTypeChecker DecidabilityBuiltin m) =>
  DefNetworkInfo (ScopedExpr Builtin) ->
  m (DefNetworkInfo (CheckingExpr DecidabilityBuiltin))
checkNetworkDecl info = checkNetworkWithoutCodings info $ \inputType outputType -> do
  inputType' <- convertExpr inputType
  outputType' <- convertExpr outputType
  checkNetworkTypes (defNetworkIdentifier info) [] inputType' outputType'

checkDecidabilityResourceType ::
  (MonadTypeChecker DecidabilityBuiltin m) =>
  Identifier ->
  ScopedExpr Builtin ->
  m (CheckingType DecidabilityBuiltin)
checkDecidabilityResourceType ident uncheckedType =
  checkDeclType ident =<< convertExpr uncheckedType

restrictDecidabilityPropertyType ::
  forall m.
  (MonadTypeChecker DecidabilityBuiltin m) =>
  DeclProvenance ->
  CheckingType DecidabilityBuiltin ->
  m (CheckingType DecidabilityBuiltin)
restrictDecidabilityPropertyType (ident, p) declType = do
  freeEnv <- getFreeCtx (Proxy @DecidabilityBuiltin)
  let expr = App (Builtin p (DecidabilityBuiltinTypeClass ValidPropertyType)) [explicit declType]
  let origin = freshInstanceOrigin $ InstanceTypeRestrictionOrigin $ TypeRestrictionOrigin freeEnv (ident, provenanceOf declType) (Left RestrictedProperty) declType
  _ <- createFreshInstanceConstraint False mempty p origin Irrelevant expr
  return declType

restrictDecidabilityRecordAnnotatedAsTensor ::
  forall m.
  (MonadTypeChecker DecidabilityBuiltin m) =>
  DeclProvenance ->
  [GenericRecordField (CheckingType DecidabilityBuiltin)] ->
  m ()
restrictDecidabilityRecordAnnotatedAsTensor (_ident, _p) _fields =
  return ()

--------------------------------------------------------------------------------
-- Subtyping
--------------------------------------------------------------------------------

-- | In the decidability type system a decidable Boolean can be used wherever a
-- proposition is required, by coercing it with `BoolTensorToProp`, i.e. data
-- `Tensor Bool ds` is a subtype of `Prop`. Note that `Prop` is the top of the
-- relation, and so whenever the actual type is `Prop` no coercion is needed
-- and the two types are unified.
decidabilitySubtyping :: SubtypingSystem DecidabilityBuiltin
decidabilitySubtyping =
  SubtypingSystem
    { decideCoercion = decideDecidabilityCoercion,
      joinTypes = joinDecidabilityTypes
    }

-- | The only non-trivial coercion is from data `Tensor Bool ds` to `Prop`.
-- If the expected type is not yet known then the decision is blocked on it.
decideDecidabilityCoercion ::
  (Monad m) =>
  BoundCtx (CheckingType DecidabilityBuiltin) ->
  (CheckingType DecidabilityBuiltin, MetaSet) ->
  (CheckingType DecidabilityBuiltin, MetaSet) ->
  m (CoercionDecision DecidabilityBuiltin)
decideDecidabilityCoercion _ctx (actualType, _) (expectedType, expectedBlockingMetas) =
  return $ case actualType of
    ITensorType IBoolType dims -> case expectedType of
      IPropType p -> CoerceWith $ \e ->
        App (Builtin p (DecidabilityBuiltinFunction BoolTensorToProp)) [implicitIrrelevant dims, explicit e]
      _
        | MetaSet.null expectedBlockingMetas -> NoCoercion
        | otherwise -> CoercionBlocked expectedBlockingMetas
    _ -> NoCoercion

-- | The join of any set of types containing `Prop` is `Prop`, and otherwise
-- the types must all be equal, in which case no coercion is needed.
joinDecidabilityTypes :: NonEmpty (CheckingType DecidabilityBuiltin) -> Maybe (CheckingType DecidabilityBuiltin)
joinDecidabilityTypes types = case [p | IPropType p <- toList types] of
  p : _ -> Just (IPropType p)
  [] -> Nothing

--------------------------------------------------------------------------------
-- Utilities
--------------------------------------------------------------------------------

pattern IPropType :: Provenance -> GenericExpr hole meta DecidabilityBuiltin
pattern IPropType p = Builtin p (DecidabilityBuiltinFunction PropType)
