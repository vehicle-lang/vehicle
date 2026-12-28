{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use const" #-}
{-# HLINT ignore "Use id" #-}

module Vehicle.Data.Builtin.Decidability.Instances
  ( decidabilityBuiltinInstances,
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Void (Void)
import Vehicle.Compile.Type.Constraint.Core
import Vehicle.Compile.Type.Core (InstanceCandidate, InstanceDatabase (..))
import Vehicle.Data.AST.Decl (InstancePriority)
import Vehicle.Data.Builtin.Core (BuiltinFunction (..), DerivedFunction (..))
import Vehicle.Data.Builtin.Decidability
import Vehicle.Data.Code.DSL
import Vehicle.Data.DSL
import Vehicle.Prelude (Relevance (..), Visibility (..))

decidabilityBuiltinInstances :: InstanceDatabase DecidabilityBuiltin
decidabilityBuiltinInstances = makeInstanceDatabase allInstances

-- Manually declared here as we have no way of declaring them in the language
-- itself.

-- Also note that annoyingly because of a lack of first class records we have
-- to duplicate the context for both the candidate and the candidate's solution.

allInstances :: [InstanceCandidate Void DecidabilityBuiltin]
allInstances =
  mkCandidate
    <$>
    --------------
    -- Property --
    --------------
    [ ( decTypeClass ValidPropertyType [tProp],
        tUnit,
        Nothing
      )
    ]
      -------------
      -- Tensors --
      -------------
      <> [ ( isTensorType,
             tTensorRaw,
             Just 0
           ),
           ( isTensorType,
             propTensor,
             Nothing
           )
         ]
      <> tensorTypeClassCandidate FieldNot (builtinFunction Not) PropNot
      <> tensorTypeClassCandidate FieldAnd (builtinFunction And) PropAnd
      <> tensorTypeClassCandidate FieldOr (builtinFunction Or) PropOr
      <> tensorTypeClassCandidate FieldImplies (builtinFunction Implies) PropImplies
      <> tensorTypeClassCandidate FieldReduceAnd (builtinFunction ReduceAndTensor) PropAnd
      <> tensorTypeClassCandidate FieldReduceOr (builtinFunction ReduceOrTensor) PropOr
      <> tensorTypeClassCandidates FieldForeachTensor (builtinFunction ForeachTensor) foreachTensorToProp
      <> comparisonCandidates Le
      <> comparisonCandidates Lt
      <> comparisonCandidates Ge
      <> comparisonCandidates Gt
      <> comparisonCandidates Eq
      <> comparisonCandidates Ne
      <> quantifierCandidates Forall
      <> quantifierCandidates Exists
      -------------
      -- Vectors --
      -------------
      <> [ ( isVectorType,
             tVectorRaw,
             Just 0
           ),
           ( isVectorType,
             propVector,
             Nothing
           )
         ]
      <> vectorTypeClassCandidates FieldFromVectorLiteral vectorToVector (decFunction BoolVectorToProp)
      <> vectorTypeClassCandidates FieldForeachVector (\tElem -> builtinFunction ForeachVector @@@ [tElem]) foreachToProp

type TempCandidate =
  ( DSLExpr DecidabilityBuiltin,
    DSLExpr DecidabilityBuiltin,
    Maybe InstancePriority
  )

decTypeClass :: DecidabilityBuiltinTypeClass -> NonEmpty (DSLExpr DecidabilityBuiltin) -> DSLExpr DecidabilityBuiltin
decTypeClass tc args = builtin (DecidabilityBuiltinTypeClass tc) @@ args

vectorToVector :: DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin
vectorToVector tElem =
  lamDim $ \d ->
    explLam "bs" (tVector tElem d) $ \bs -> bs

-- | A `foreach` over an index whose elements are propositions, and whose result
-- is itself required to be a proposition, holds if all of its elements do.
foreachToProp :: DSLExpr DecidabilityBuiltin
foreachToProp =
  lam "d" (Implicit False) Relevant tDim $ \d ->
    decFunction (PropQuantifyFinite Forall) @@@ [tIndexTensor d dimNil]

foreachTensorToProp :: DSLExpr DecidabilityBuiltin
foreachTensorToProp =
  implLam "t" type0 $ \_t ->
    lam "d" (Implicit False) Relevant tDim $ \d ->
      lamDims $ \_ds ->
        decFunction (PropQuantifyFinite Forall) @@@ [tIndexTensor d dimNil]

-- | The candidates for an operation that constructs a vector. The class is
-- indexed by the type of the elements as well as by the vector type, as a
-- vector can only be converted to a `Prop` if its elements are `Prop`s.
vectorTypeClassCandidates ::
  VectorTypeClassField ->
  -- | The operation for vectors with the provided type of elements.
  (DSLExpr DecidabilityBuiltin -> DSLExpr DecidabilityBuiltin) ->
  -- | The operation for `Prop`.
  DSLExpr DecidabilityBuiltin ->
  [TempCandidate]
vectorTypeClassCandidates field standardOp propOp =
  [ ( forAllTypes $ \tElem -> decTypeClass (HasVectorTypeClassField field) [tVectorRaw, tElem],
      implLam "t" type0 standardOp,
      Nothing
    ),
    ( decTypeClass (HasVectorTypeClassField field) [propVector, tProp],
      propOp,
      Nothing
    )
  ]

tensorTypeClassCandidate ::
  TensorTypeClassField ->
  DSLExpr DecidabilityBuiltin ->
  DecidabilityBuiltinFunction ->
  [TempCandidate]
tensorTypeClassCandidate field standardOp typeOp =
  tensorTypeClassCandidates field standardOp (decFunction typeOp)

tensorTypeClassCandidates ::
  TensorTypeClassField ->
  DSLExpr DecidabilityBuiltin ->
  DSLExpr DecidabilityBuiltin ->
  [TempCandidate]
tensorTypeClassCandidates field standardOp propOp =
  [ ( decTypeClass (HasTensorTypeClassField field) [tTensorRaw],
      standardOp,
      Nothing
    ),
    ( decTypeClass (HasTensorTypeClassField field) [propTensor],
      propOp,
      Nothing
    )
  ]

comparisonCandidates :: ComparisonOp -> [TempCandidate]
comparisonCandidates op =
  tensorTypeClassCandidate (FieldCompareIndex op) (builtinFunction $ CompareIndex op) (PropCompareIndex op)
    <> tensorTypeClassCandidate (FieldCompareNat op) (builtinFunction $ CompareNat op) (PropCompareNat op)
    <> tensorTypeClassCandidate (FieldCompareRatTensor op) (builtinFunction $ CompareRatTensor op) (PropCompareRatTensor op)

quantifierCandidates :: Quantifier -> [TempCandidate]
quantifierCandidates q =
  tensorTypeClassCandidate (FieldQuantifyFinite q) (builtinDerivedFunction $ QuantifyFinite q) (PropQuantifyFinite q)
    <> tensorTypeClassCandidate (FieldQuantifyInList q) (builtinDerivedFunction $ QuantifyInList q) (PropQuantifyInList q)
