{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Decidability.Type
  ( typeDecidabilityBuiltin,
  )
where

import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Decidability
import Vehicle.Data.Builtin.Interface.Type
import Vehicle.Data.Builtin.Standard
  ( BuiltinFunction (..),
    DerivedFunction (..),
  )
import Vehicle.Data.Code.DSL
import Vehicle.Data.DSL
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
  ForeachInList -> forAllTypePairs $ \t1 t2 -> (t1 ~> t2) ~> tList t1 ~> tList t2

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
