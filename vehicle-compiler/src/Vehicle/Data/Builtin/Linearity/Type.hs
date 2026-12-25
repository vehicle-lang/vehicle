{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Linearity.Type
  ( typeLinearityBuiltin,
    isLinearityBuiltinConstructor,
  )
where

import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin (..))
import Vehicle.Data.Builtin.Linearity
import Vehicle.Data.Code.DSL (iterate)
import Vehicle.Data.DSL
import Prelude hiding (iterate)

--------------------------------------------------------------------------------
-- Typing
--------------------------------------------------------------------------------

instance TypableBuiltin LinearityBuiltin where
  typeBuiltin p b = return (fromDSL p $ typeLinearityBuiltin p b)
  useDependentMetas _ = False
  isConstructor = isLinearityBuiltinConstructor
  isCastConstraint _ = False

isLinearityBuiltinConstructor :: LinearityBuiltin -> Bool
isLinearityBuiltinConstructor = \case
  LinearityConstructor {} -> True
  LinearityFunction {} -> False
  Linearity {} -> True
  LinearityRelation {} -> True

-- | Return the type of the provided builtin.
typeLinearityBuiltin :: Provenance -> LinearityBuiltin -> LinearityDSLExpr
typeLinearityBuiltin p = \case
  LinearityConstructor c -> typeOfConstructor c
  LinearityFunction f -> typeOfBuiltinFunction p f
  Linearity {} -> tLin
  LinearityRelation r -> typeOfLinearityRelation r

typeOfBuiltinFunction :: Provenance -> BuiltinFunction -> LinearityDSLExpr
typeOfBuiltinFunction p = \case
  -- Boolean operations
  Not {} -> typeOfOp1
  Implies -> typeOfOp2 maxLinearity
  And {} -> typeOfOp2 maxLinearity
  Or {} -> typeOfOp2 maxLinearity
  QuantifyRatTensor q _ -> typeOfQuantifier q
  QuantifyRecord q -> typeOfQuantifier q
  QuantifyFiniteTensor {} -> typeOfQuantifyFiniteTensor
  If -> typeOfIf
  ReduceAndTensor -> typeOfOp1
  ReduceOrTensor -> typeOfOp1
  -- Arithmetic operations
  Add {} -> typeOfOp2 maxLinearity
  Mul {} -> typeOfOp2 (mulLinearity p)
  Neg {} -> typeOfOp1
  Sub {} -> typeOfOp2 maxLinearity
  Div {} -> typeOfOp2 (divLinearity p)
  Min {} -> typeOfOp2 maxLinearity
  Max {} -> typeOfOp2 maxLinearity
  Pow {} -> typeOfOp2 (powLinearity p)
  Exp {} -> typeOfOp1
  Log {} -> typeOfOp1
  ReduceAddRatTensor -> typeOfOp1
  ReduceMulRatTensor ->
    forAllLinearityPairs $ \l1 l2 ->
      mulLinearity p l1 l1 l2 .~~~> l1 ~> l2
  ReduceMinRatTensor -> typeOfOp1
  ReduceMaxRatTensor -> typeOfOp1
  -- Comparisons
  CompareNat {} -> typeOfOp2 maxLinearity
  CompareIndex {} -> typeOfOp2 maxLinearity
  CompareRatTensor {} -> typeOfOp2 maxLinearity
  -- Container functions
  FoldList -> typeOfFold
  MapList -> typeOfMap
  MapTensor -> typeOfMap
  ReverseList -> typeOfOp1
  AppendList -> typeOfOp2 maxLinearity
  AtVector -> typeOfAt
  AtTensor -> typeOfAt
  StackTensor -> typeOfStack
  ConstTensor -> forAllLinearities $ \l -> l ~> constant ~> l
  ForeachTensor -> typeOfForeach
  ForeachVector -> typeOfForeach
  Iterate -> typeOfIterate
  Transpose -> typeOfOp1
  SearchRatTensor {} -> developerError "SearchRatTensor should not appear in linearity typing"
  WhereTensor {} -> developerError "WhereTensor should not appear in linearity typing"
  Case {} -> developerError "Case expressions are not yet supported after type checking"
  EnumToIndex {} -> typeOfOp1
  EnumFromIndex {} -> typeOfOp1

typeOfConstructor :: BuiltinConstructor -> LinearityDSLExpr
typeOfConstructor = \case
  Nil -> constant
  Cons -> typeOfOp2 maxLinearity
  UnitLiteral {} -> constant
  IndexTensorLiteral {} -> constant
  NatLiteral {} -> constant
  VectorLiteral {} -> typeOfVectorLiteral
  NatTensorLiteral {} -> constant
  BoolTensorLiteral {} -> constant
  RatTensorLiteral {} -> constant
  EnumTensorLiteral {} -> constant

typeOfLinearityRelation :: LinearityRelation -> LinearityDSLExpr
typeOfLinearityRelation = \case
  MaxLinearity -> tLin ~> tLin ~> tLin ~> type0
  MulLinearity {} -> tLin ~> tLin ~> tLin ~> type0
  DivLinearity {} -> tLin ~> tLin ~> tLin ~> type0
  PowLinearity {} -> tLin ~> tLin ~> tLin ~> type0
  FunctionLinearity {} -> tLin ~> tLin ~> type0
  QuantifierLinearity {} -> (tLin ~> tLin) ~> tLin ~> type0

typeOfOp1 :: LinearityDSLExpr
typeOfOp1 = forAllLinearities $ \l -> l ~> l

typeOfOp2 ::
  (LinearityDSLExpr -> LinearityDSLExpr -> LinearityDSLExpr -> LinearityDSLExpr) ->
  LinearityDSLExpr
typeOfOp2 constraint =
  forAllLinearityTriples $ \l1 l2 l3 ->
    constraint l1 l2 l3 .~~~> l1 ~> l2 ~> l3

typeOfIf :: LinearityDSLExpr
typeOfIf =
  forAllLinearityTriples $ \lCond lArg1 lArg2 ->
    forAllLinearities $ \lArgs ->
      forAllLinearities $ \lRes ->
        maxLinearity lCond lArgs lRes
          .~~~> maxLinearity lArg1 lArg2 lArgs
          .~~~> lCond
          ~> lArg1
          ~> lArg2
          ~> lRes

typeOfAt :: LinearityDSLExpr
typeOfAt = typeOfOp2 maxLinearity

-- | A quantifier over the tensors of a finite type is a finite conjunction or
-- disjunction of its predicate applied to constants.
typeOfQuantifyFiniteTensor :: LinearityDSLExpr
typeOfQuantifyFiniteTensor = forAllLinearities $ \l -> (constant ~> constant) ~> (constant ~> l) ~> l

typeOfForeach :: LinearityDSLExpr
typeOfForeach = forAllLinearities $ \l -> (constant ~> l) ~> l

typeOfFold :: LinearityDSLExpr
typeOfFold =
  forAllLinearityTriples $ \l1 l2 l3 ->
    maxLinearity l1 l2 l3 .~~~> (l1 ~> l2 ~> l3) ~> l1 ~> l2 ~> l3

typeOfMap :: LinearityDSLExpr
typeOfMap =
  forAllLinearities $ \l1 ->
    forAllLinearities $ \l2 ->
      (l1 ~> l2) ~> l1 ~> l2

typeOfQuantifier :: Quantifier -> LinearityDSLExpr
typeOfQuantifier q =
  forAll "f" type0 $ \tLam ->
    forAll "A" type0 $ \tRes ->
      quantLinearity q tLam tRes .~~~> tLam ~> tRes

typeOfIterate :: LinearityDSLExpr
typeOfIterate = ((type0 ~> type0) ~> type0 ~> type0) ~> constant ~> type0

typeOfVectorLiteral :: LinearityDSLExpr
typeOfVectorLiteral =
  forAll "n" constant $ \n ->
    iterate
      type0
      ( \fn maxSoFar ->
          forAll "l" tLin $ \li ->
            forAll "l_max" tLin $ \newMax ->
              maxLinearity maxSoFar li newMax .~~~> li ~> fn @@ [newMax]
      )
      n
      constant

typeOfStack :: LinearityDSLExpr
typeOfStack = typeOfVectorLiteral
