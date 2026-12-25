{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Polarity.Type
  ( typePolarityBuiltin,
    isPolarityBuiltinConstructor,
  )
where

import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Core
import Vehicle.Data.Builtin.Interface.Type (TypableBuiltin (..))
import Vehicle.Data.Builtin.Polarity
import Vehicle.Data.Code.DSL (iterate)
import Vehicle.Data.DSL
import Prelude hiding (iterate, pi)

--------------------------------------------------------------------------------
-- Typing
--------------------------------------------------------------------------------

instance TypableBuiltin PolarityBuiltin where
  typeBuiltin p b = return (fromDSL p $ typePolarityBuiltin b)
  useDependentMetas _ = False
  isConstructor = isPolarityBuiltinConstructor
  isCastConstraint _ = False

isPolarityBuiltinConstructor :: PolarityBuiltin -> Bool
isPolarityBuiltinConstructor = \case
  PolarityConstructor {} -> True
  PolarityFunction {} -> False
  Polarity {} -> True
  PolarityRelation {} -> True

-- | Return the type of the provided builtin.
typePolarityBuiltin :: PolarityBuiltin -> PolarityDSLExpr
typePolarityBuiltin = \case
  PolarityConstructor c -> typeOfConstructor c
  PolarityFunction f -> typeOfBuiltinFunction f
  Polarity {} -> tPol
  PolarityRelation r -> typeOfPolarityRelation r

typeOfBuiltinFunction :: BuiltinFunction -> PolarityDSLExpr
typeOfBuiltinFunction = \case
  -- Boolean operations
  Not {} -> typeOfOp1 negPolarity
  Implies -> typeOfOp2 impliesPolarity
  And {} -> typeOfOp2 maxPolarity
  Or {} -> typeOfOp2 maxPolarity
  ReduceAndTensor -> forAllPolarities $ \p -> p ~> p
  ReduceOrTensor -> forAllPolarities $ \p -> p ~> p
  QuantifyRatTensor q _ -> typeOfQuantifier q
  QuantifyRecord q -> typeOfQuantifier q
  QuantifyFiniteTensor {} -> typeOfQuantifyFiniteTensor
  If -> typeOfIf
  -- Comparisons
  CompareNat {} -> typeOfOp2 maxPolarity
  CompareIndex {} -> typeOfOp2 maxPolarity
  CompareRatTensor {} -> typeOfOp2 maxPolarity
  -- Arithmetic operations
  Add {} -> typeOfUnquantifiedOp2
  Mul {} -> typeOfUnquantifiedOp2
  Neg {} -> typeOfUnquantifiedOp1
  Sub {} -> typeOfUnquantifiedOp2
  Div {} -> typeOfUnquantifiedOp2
  Min {} -> typeOfUnquantifiedOp2
  Max {} -> typeOfUnquantifiedOp2
  Pow {} -> typeOfUnquantifiedOp2
  Log {} -> typeOfUnquantifiedOp1
  Exp {} -> typeOfUnquantifiedOp1
  ReduceAddRatTensor -> typeOfUnquantifiedOp1
  ReduceMulRatTensor -> typeOfUnquantifiedOp1
  ReduceMinRatTensor -> typeOfUnquantifiedOp1
  ReduceMaxRatTensor -> typeOfUnquantifiedOp1
  -- Container functions
  FoldList -> typeOfFold
  MapList -> typeOfMap
  MapTensor -> typeOfMap
  ReverseList -> forAllPolarities $ \pol -> pol ~> pol
  AppendList -> typeOfOp2 maxPolarity
  AtVector -> typeOfAt
  AtTensor -> typeOfAt
  StackTensor -> typeOfStack
  ConstTensor -> forAllPolarities $ \pol -> pol ~> unquantified ~> pol
  ForeachTensor -> typeOfForeach
  ForeachVector -> typeOfForeach
  Iterate -> typeOfIterate
  Transpose -> forAllPolarities $ \pol -> pol ~> pol
  SearchRatTensor {} -> developerError "SearchRatTensor should not appear in polarity typing"
  WhereTensor {} -> developerError "WhereTensor should not appear in polarity typing"
  Case {} -> developerError "Case expressions are not yet supported after type checking"
  EnumToIndex {} -> forAllPolarities $ \pol -> pol ~> pol
  EnumFromIndex {} -> forAllPolarities $ \pol -> pol ~> pol

typeOfConstructor :: BuiltinConstructor -> PolarityDSLExpr
typeOfConstructor = \case
  -- Interesting
  Nil -> typeOfNil
  Cons -> typeOfCons
  -- Uninteresting
  UnitLiteral {} -> unquantified
  IndexTensorLiteral {} -> unquantified
  NatLiteral {} -> unquantified
  VectorLiteral {} -> typeOfVectorLiteral
  NatTensorLiteral {} -> unquantified
  BoolTensorLiteral {} -> unquantified
  RatTensorLiteral {} -> unquantified
  EnumTensorLiteral {} -> unquantified

typeOfPolarityRelation :: PolarityRelation -> PolarityDSLExpr
typeOfPolarityRelation = \case
  NegPolarity -> tPol ~> tPol ~> type0
  ImpliesPolarity -> tPol ~> tPol ~> tPol ~> type0
  IfPolarity -> tPol ~> tPol ~> tPol ~> tPol ~> type0
  MaxPolarity -> tPol ~> tPol ~> tPol ~> type0
  AddPolarity {} -> tPol ~> tPol ~> type0
  QuantifierPolarity {} -> (tPol ~> tPol) ~> tPol ~> type0
  FunctionPolarity {} -> tPol ~> tPol ~> type0

typeOfOp1 ::
  (PolarityDSLExpr -> PolarityDSLExpr -> PolarityDSLExpr) ->
  PolarityDSLExpr
typeOfOp1 constraint =
  forAllPolarityPairs $ \p1 p2 ->
    constraint p1 p2 .~~~> p1 ~> p2

typeOfOp2 ::
  (PolarityDSLExpr -> PolarityDSLExpr -> PolarityDSLExpr -> PolarityDSLExpr) ->
  PolarityDSLExpr
typeOfOp2 constraint =
  forAllPolarityTriples $ \l1 l2 l3 ->
    constraint l1 l2 l3 .~~~> l1 ~> l2 ~> l3

typeOfUnquantifiedOp1 :: PolarityDSLExpr
typeOfUnquantifiedOp1 = unquantified ~> unquantified

typeOfUnquantifiedOp2 :: PolarityDSLExpr
typeOfUnquantifiedOp2 = unquantified ~> unquantified ~> unquantified

typeOfIf :: PolarityDSLExpr
typeOfIf =
  forAllPolarityTriples $ \pCond pArg1 pArg2 ->
    forAllPolarities $ \pRes ->
      ifPolarity pCond pArg1 pArg2 pRes
        .~~~> pCond
        ~> pArg1
        ~> pArg2
        ~> pRes

typeOfAt :: PolarityDSLExpr
typeOfAt = typeOfOp2 maxPolarity

-- | A quantifier over the tensors of a finite type is a finite conjunction or
-- disjunction of its predicate applied to constants.
typeOfQuantifyFiniteTensor :: PolarityDSLExpr
typeOfQuantifyFiniteTensor = forAllPolarities $ \pol -> (unquantified ~> unquantified) ~> (unquantified ~> pol) ~> pol

typeOfForeach :: PolarityDSLExpr
typeOfForeach = forAllPolarities $ \pol -> (unquantified ~> pol) ~> pol

typeOfNil :: PolarityDSLExpr
typeOfNil = unquantified

typeOfCons :: PolarityDSLExpr
typeOfCons = typeOfOp2 maxPolarity

typeOfFold :: PolarityDSLExpr
typeOfFold =
  forAllPolarityTriples $ \p1 p2 p3 ->
    maxPolarity p1 p2 p3 .~~~> (p1 ~> p2 ~> p3) ~> p2 ~> p1 ~> p3

typeOfMap :: PolarityDSLExpr
typeOfMap =
  forAllPolarities $ \p1 ->
    forAllPolarities $ \p2 ->
      (p1 ~> p2) ~> p1 ~> p2

typeOfQuantifier :: Quantifier -> PolarityDSLExpr
typeOfQuantifier q =
  forAll "f" type0 $ \tLam ->
    forAll "A" type0 $ \tRes ->
      quantifierPolarity q tLam tRes
        .~~~> tLam
        ~> tRes

typeOfIterate :: PolarityDSLExpr
typeOfIterate = ((type0 ~> type0) ~> type0 ~> type0) ~> unquantified ~> type0

typeOfVectorLiteral :: PolarityDSLExpr
typeOfVectorLiteral =
  forAll "n" unquantified $ \n ->
    iterate
      type0
      ( \fn maxSoFar ->
          forAll "p" tPol $ \p ->
            forAll "p_max" tPol $ \newMax ->
              maxPolarity maxSoFar p newMax .~~~> p ~> fn @@ [newMax]
      )
      n
      unquantified

typeOfStack :: PolarityDSLExpr
typeOfStack = typeOfVectorLiteral
