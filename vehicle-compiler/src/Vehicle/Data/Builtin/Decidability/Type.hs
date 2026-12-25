{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Decidability.Type
  ( typeDecidabilityBuiltin,
  )
where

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
import Vehicle.Data.Builtin.Interface.Type
import Vehicle.Data.Builtin.Standard
  ( Builtin (..),
    BuiltinConstructor (..),
    BuiltinFunction (..),
    BuiltinType (..),
    DerivedFunction (..),
  )
import Vehicle.Data.Code.DSL
import Vehicle.Data.Code.Interface.Patterns (pattern IBoolType, pattern ITensorType)
import Vehicle.Data.DSL
import Vehicle.Data.Variable.Bound.Context.Generic (BoundCtx)
import Vehicle.Data.Variable.Free.Context (MonadFreeContext (..))
import Prelude hiding (pi)

--------------------------------------------------------------------------------
-- Typing
--------------------------------------------------------------------------------

instance TypableBuiltin DecidabilityBuiltin where
  typeBuiltin p b = return $ fromDSL p $ typeDecidabilityBuiltin b
  useDependentMetas _ = True
  isConstructor = isDecidabilityConstructor

  isCastConstraint _ = False

isDecidabilityConstructor :: DecidabilityBuiltin -> Bool
isDecidabilityConstructor = \case
  StandardBuiltinType {} -> False
  StandardBuiltinFunction {} -> False
  StandardBuiltinConstructor {} -> True
  StandardBuiltinDerivedFunction {} -> True
  DecidabilityBuiltinTypeClass {} -> False
  DecidabilityBuiltinTypeClassOp {} -> False
  DecidabilityBuiltinFunction {} -> False

typeDecidabilityBuiltin :: DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeDecidabilityBuiltin = \case
  StandardBuiltinType t -> typeOfBuiltinType t
  StandardBuiltinConstructor c -> typeOfBuiltinConstructor c
  StandardBuiltinFunction f -> case f of
    QuantifyRatTensor {} -> forAllDims $ \dims -> (tRatTensor dims ~> tProp) ~> tProp
    QuantifyRecord {} -> forAllTypes $ \t -> (t ~> tProp) ~> tProp
    _ -> typeOfBuiltinFunction f
  StandardBuiltinDerivedFunction f -> typeOfDerivedFunction f
  DecidabilityBuiltinTypeClass t -> typeDecidableTypeClass t
  DecidabilityBuiltinTypeClassOp t -> typeDecidableTypeClassOp t
  DecidabilityBuiltinFunction f -> typeDecidableFunction f

typeOfDerivedFunction :: DerivedFunction -> DSLExpr DecidabilityBuiltin
typeOfDerivedFunction = \case
  TypeAnn -> forAllExpl "t" type0 $ \t -> t ~> t
  QuantifyFinite {} -> forAllTypes $ \t -> (t ~> tBool) ~> tBool
  QuantifyInList {} -> forAllTypes $ \t -> (t ~> tBool) ~> tList t ~> tBool

typeDecidableTypeClass :: DecidabilityBuiltinTypeClass -> DSLExpr DecidabilityBuiltin
typeDecidableTypeClass = \case
  IsTensorType -> type0
  IsVectorType -> type0
  HasTensorTypeClassField _f -> absTensorType ~> type0
  HasVectorTypeClassField _f -> absVectorType ~> type0
  ValidPropertyType -> type0 ~> type0

typeDecidableTypeClassOp :: DecidabilityBuiltinTypeClassOp -> DSLExpr DecidabilityBuiltin
typeDecidableTypeClassOp = \case
  TensorTypeTC -> isTensorType ~~~> absTensorType
  VectorTypeTC -> isVectorType ~~~> absVectorType
  VectorTypeClassFieldTC field ->
    forAll "vector" absVectorType $ \vectorSol ->
      let vector e d = vectorSol @@ [e] .@@ [d]
       in builtinDecidableTypeClass (HasVectorTypeClassField field)
            @@ [vectorSol]
            ~~~> case field of
              FieldFromVectorLiteral ->
                forAllTypes $ \tElem ->
                  forAllDim Irrelevant $ \d ->
                    tVector tElem d ~> vector tElem d
              FieldForeachVector ->
                forAllTypes $ \tElem ->
                  forAllDim Relevant $ \d ->
                    (tIndexTensor d dimNil ~> tElem) ~> vector tElem d
              FieldAtVector ->
                forAllTypes $ \tElem ->
                  forAllDim Relevant $ \d ->
                    vector tElem d ~> (tIndexTensor d dimNil ~> tElem)
  TensorTypeClassFieldTC field ->
    forAll "tensor" absTensorType $ \tensorSol ->
      let tensor e ds = tensorSol @@ [e] .@@ [ds]
       in builtinDecidableTypeClass (HasTensorTypeClassField field)
            @@ [tensorSol]
            ~~~> case field of
              FieldNot -> forAllDims $ \ds -> typeOp1 (tensor tBool ds)
              FieldAnd -> forAllDims $ \ds -> typeOp2 (tensor tBool ds)
              FieldOr -> forAllDims $ \ds -> typeOp2 (tensor tBool ds)
              FieldImplies -> forAllDims $ \ds -> typeOp2 (tensor tBool ds)
              FieldReduceAnd -> forAllDims $ \ds -> tensor tBool ds ~> tensor tBool dimNil
              FieldReduceOr -> forAllDims $ \ds -> tensor tBool ds ~> tensor tBool dimNil
              FieldForeachTensor -> forAllTypes $ \tElem -> forAllDim Relevant $ \d -> forAllDims $ \ds -> (tIndexTensor d dimNil ~> tensor tElem ds) ~> tensor tElem (dimCons d ds)
              FieldAtTensor -> forAllTypes $ \tElem -> forAllDim Relevant $ \d -> forAllDims $ \ds -> tensor tElem (dimCons d ds) ~> (tIndexTensor d dimNil ~> tensor tElem ds)
              FieldCompareIndex {} -> typeOfCompareIndex (tensor tBool dimNil)
              FieldCompareNat {} -> typeOfCompareNat (tensor tBool dimNil)
              FieldCompareRatTensor {} ->
                forAllDims $ \pointwiseDims ->
                  forAllDims $ \reducedDims ->
                    tTensor tRat (append tDims pointwiseDims reducedDims)
                      ~> tTensor tRat (append tDims pointwiseDims reducedDims)
                      ~> tensor tBool pointwiseDims
              FieldQuantifyInList {} -> typeOfQuantifyInList tensorSol
              FieldQuantifyFinite {} -> typeOfQuantifyFinite tensorSol

absTensorType :: DSLExpr DecidabilityBuiltin
absTensorType = type0 ~> tDims .~> type0

absVectorType :: DSLExpr DecidabilityBuiltin
absVectorType = type0 ~> tDim .~> type0

typeDecidableFunction :: DecidabilityBuiltinFunction -> DSLExpr DecidabilityBuiltin
typeDecidableFunction = \case
  PropType -> type0
  BoolTensorToProp -> typeOfCastBoolTensor tProp
  BoolVectorToProp -> typeOfCastVector tProp tProp
  PropTrue -> tProp
  PropFalse -> tProp
  PropNot -> typeOp1 tProp
  PropAnd -> typeOp2 tProp
  PropOr -> typeOp2 tProp
  PropImplies -> typeOp2 tProp
  PropCompareIndex _op -> typeOfCompareIndex tProp
  PropCompareNat _op -> typeOfCompareNat tProp
  PropCompareRatTensor _op ->
    forAllDims $ \pointwiseDims ->
      forAllDims $ \reducedDims ->
        tTensor tRat (append tDims pointwiseDims reducedDims)
          ~> tTensor tRat (append tDims pointwiseDims reducedDims)
          ~> tProp
  PropQuantifyFinite _q -> typeOfQuantifyFinite propTensor
  PropQuantifyInList _q -> typeOfQuantifyInList propTensor
  PropNaryProduct -> developerError "PropNaryProduct not supported"
  PropNaryProductAt -> developerError "PropNaryProduct not supported"
  PropNaryProductForeach -> developerError "PropNaryProduct not supported"

typeOfCompareIndex :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeOfCompareIndex tRes =
  forAllIrrelevantNat "n1" $ \n1 ->
    forAllIrrelevantNat "n2" $ \n2 ->
      tIndexTensor n1 dimNil ~> tIndexTensor n2 dimNil ~> tRes

typeOfCompareNat :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeOfCompareNat tRes = tNat ~> tNat ~> tRes

typeOfCastBoolTensor :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeOfCastBoolTensor t = forAllDims $ \dims -> tBoolTensor dims ~> t .@@ [dims]

typeOfCastVector :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeOfCastVector tElem tRes = forAllDim Irrelevant $ \d -> tVector tElem d ~> tRes .@@ [d]

typeOfQuantifyFinite :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeOfQuantifyFinite t = forAllTypes $ \tElem -> (tElem ~> t @@ [tBool] .@@ [dimNil]) ~> t @@ [tBool] .@@ [dimNil]

typeOfQuantifyInList :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeOfQuantifyInList t = forAllTypes $ \tElem -> (tElem ~> t @@ [tBool] .@@ [dimNil]) ~> tList tElem ~> t @@ [tBool] .@@ [dimNil]

typeOp1 :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeOp1 t = t ~> t

typeOp2 :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
typeOp2 t = t ~> t ~> t

--------------------------------------------------------------------------------
-- TypeSystem
--------------------------------------------------------------------------------

instance HasTypeSystem DecidabilityBuiltin where
  convertExpr = convertDecidabilityExpr
  convertRecord = traverse convertDecidabilityExpr
  restrictPropertyType = restrictDecidabilityPropertyType

  -- Resources have no restrictions in the decidability type system.
  checkParameter info = traverse (checkDecidabilityResourceType (defParameterIdentifier info)) info
  checkDataset info = traverse (checkDecidabilityResourceType (defDatasetIdentifier info)) info
  checkNetwork info = flip checkNetworkWithoutCodings info $ \inputs output -> do
    inputs' <- traverse convertExpr inputs
    checkNetworkTypes (defNetworkIdentifier info) [] inputs' =<< convertExpr output
  restrictRecordAnnotatedAsTensor = restrictDecidabilityRecordAnnotatedAsTensor
  generaliseRecordDefinitions _ = False
  subtyping = Just decidabilitySubtyping
  additionalChecksAfterTyping = return
  auxiliaryDeclarations _ _ = []
  auxiliaryConstraints = Nothing

-- | In the decidability type system a decidable Boolean can be used wherever a
-- proposition is required, by coercing it with `BoolTensorToProp`, i.e. data
-- `Tensor Bool ds` is a subtype of `Prop`. Note that `Prop` is the top of the
-- relation, and so whenever the actual type is `Prop` no coercion is needed
-- and the two types are unified.
decidabilitySubtyping :: Subtyping DecidabilityBuiltin
decidabilitySubtyping =
  Subtyping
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

pattern IPropType :: Provenance -> GenericExpr hole meta DecidabilityBuiltin
pattern IPropType p = Builtin p (DecidabilityBuiltinFunction PropType)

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
        AtVector -> insertTypeArgumentAndConvertTo (VectorTypeClassFieldTC FieldAtVector)
        AtTensor -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC FieldAtTensor)
        CompareIndex op -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC $ FieldCompareIndex op)
        CompareNat op -> insertTypeArgumentAndConvertTo (TensorTypeClassFieldTC $ FieldCompareNat op)
        QuantifyRatTensor q d -> quantifier q d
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
