module Vehicle.Data.Builtin.Loss.Instances
  ( lossBuiltinInstances,
  )
where

import Data.Void (Void)
import Vehicle.Compile.Prelude (HasName (..), Identifier, Relevance (Irrelevant))
import Vehicle.Compile.Type.Constraint.Core
import Vehicle.Compile.Type.Core (InstanceCandidate, InstanceDatabase (..))
import Vehicle.Data.AST.Decl (InstancePriority)
import Vehicle.Data.AST.Record (FieldName (..))
import Vehicle.Data.Builtin.Core (BuiltinFunction (..))
import Vehicle.Data.Builtin.Loss
import Vehicle.Data.Code.DSL
import Vehicle.Data.DSL
import Vehicle.Data.DifferentiableLogic
import Vehicle.Libraries.Stdlib (differentiableTensorLogicIdent)

lossBuiltinInstances ::
  LossMode ->
  Identifier ->
  InstanceDatabase (LossBuiltin mode)
lossBuiltinInstances mode logic = makeInstanceDatabase (allInstances mode logic)

type TempCandidate mode =
  ( DSLExpr (LossBuiltin mode),
    DSLExpr (LossBuiltin mode),
    Maybe InstancePriority
  )

-- | Manually declared here as we currently have no way of declaring them in the language
-- itself.
allInstances :: LossMode -> Identifier -> [InstanceCandidate Void (LossBuiltin mode)]
allInstances mode dl =
  mkCandidate
    <$>
    ----------------------
    -- Boolean literals --
    ----------------------
    booleanLiteralCandidates dl
      ------------------------
      -- Boolean operations --
      ------------------------
      <> notCandidates dl
      <> andCandidates dl
      <> orCandidates dl
      <> impliesCandidates dl
      <> booleanReductionOpCandidates dl hasReduceAnd ReduceAndTensor ReduceConjunction
      <> booleanReductionOpCandidates dl hasReduceOr ReduceOrTensor ReduceDisjunction
      <> ifRatTensorCandidates
      <> ifNonRatTensorCandidates
      <> existsCandidates
      ----------------------
      -- CompareRatTensor --
      ----------------------
      <> pointwiseComparisonCandidates dl Le
      <> pointwiseComparisonCandidates dl Lt
      <> pointwiseComparisonCandidates dl Ge
      <> pointwiseComparisonCandidates dl Gt
      <> pointwiseComparisonCandidates dl Eq
      <> pointwiseComparisonCandidates dl Ne
      <> reducedComparisonCandidates dl Le ReduceConjunction
      <> reducedComparisonCandidates dl Lt ReduceConjunction
      <> reducedComparisonCandidates dl Ge ReduceConjunction
      <> reducedComparisonCandidates dl Gt ReduceConjunction
      <> reducedComparisonCandidates dl Eq ReduceConjunction
      <> reducedComparisonCandidates dl Ne ReduceDisjunction
      ---------------
      -- Resources --
      ---------------
      <> networkInstances mode
      <> datasetInstances
      <> parameterInstances
      -----------
      -- Other --
      -----------
      <> maxGradientInstances

booleanLiteralCandidates :: Identifier -> [TempCandidate mode]
booleanLiteralCandidates dl =
  [ ( hasBoolLiterals tBool,
      lossCast FromBoolTensorToBoolTensor,
      Just 0
    ),
    ( hasBoolLiterals tRatWithoutGradients,
      lamDims $ \ds ->
        explLam "bs" (tBoolTensor ds) $ \bs ->
          whereTensor withoutGradients ds (constTensor (tRat .@@ [withoutGradients]) ds (logicField dl TruthityElement)) bs (logicField dl FalsityElement),
      Nothing
    )
  ]

notCandidates :: Identifier -> [TempCandidate mode]
notCandidates dl =
  [ ( hasNot tBool,
      builtinFunction Not,
      Nothing
    ),
    ( hasNot tRatWithGradients,
      logicField dl PointwiseNegation,
      Nothing
    )
  ]

-- | `b and l` is `l` where `b` holds and false elsewhere.
andCandidates :: Identifier -> [TempCandidate mode]
andCandidates dl =
  [ boolBoolCandidate hasAnd And,
    boolLossCandidate hasAnd $ \dims b l -> whereTensor withGradients dims l b (logicField dl FalsityElement),
    lossBoolCandidate hasAnd $ \dims l b -> whereTensor withGradients dims l b (logicField dl FalsityElement),
    lossLossCandidate dl hasAnd PointwiseConjunction
  ]

-- | `b or l` is true where `b` holds and `l` elsewhere.
orCandidates :: Identifier -> [TempCandidate mode]
orCandidates dl =
  [ boolBoolCandidate hasOr Or,
    boolLossCandidate hasOr $ \dims b l -> whereTensor withGradients dims l (notTensor dims b) (logicField dl TruthityElement),
    lossBoolCandidate hasOr $ \dims l b -> whereTensor withGradients dims l (notTensor dims b) (logicField dl TruthityElement),
    lossLossCandidate dl hasOr PointwiseDisjunction
  ]

-- | A type class of binary boolean operations, e.g. `hasAnd`, applied to the
-- types of its arguments and result.
type BinaryOpTypeClass mode =
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode)

-- | The candidate for a binary boolean operation on two booleans, which is the
-- operation itself.
boolBoolCandidate :: BinaryOpTypeClass mode -> BuiltinFunction -> TempCandidate mode
boolBoolCandidate hasOp boolOp =
  ( hasOp tBool tBool tBool,
    builtinFunction boolOp,
    Nothing
  )

-- | The candidate for a binary boolean operation on a boolean, which has no
-- gradients, and a loss, given its body in terms of the dimensions and the
-- two arguments.
boolLossCandidate ::
  BinaryOpTypeClass mode ->
  (DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)) ->
  TempCandidate mode
boolLossCandidate hasOp body =
  ( hasOp tBool tRatWithGradients tRatWithGradients,
    lamDims $ \dims ->
      explLam "x" (tBoolTensor dims) $ \x ->
        explLam "y" (tRatTensorWithGradients dims) $ \y ->
          body dims x y,
    Nothing
  )

-- | The candidate for a binary boolean operation on a loss and a boolean, which
-- has no gradients, given its body in terms of the dimensions and the two
-- arguments.
lossBoolCandidate ::
  BinaryOpTypeClass mode ->
  (DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)) ->
  TempCandidate mode
lossBoolCandidate hasOp body =
  ( hasOp tRatWithGradients tBool tRatWithGradients,
    lamDims $ \dims ->
      explLam "x" (tRatTensorWithGradients dims) $ \x ->
        explLam "y" (tBoolTensor dims) $ \y ->
          body dims x y,
    Nothing
  )

-- | The candidate for a binary boolean operation on two losses, which is the
-- corresponding operation of the differentiable logic.
lossLossCandidate :: Identifier -> BinaryOpTypeClass mode -> TensorDifferentiableLogicField -> TempCandidate mode
lossLossCandidate dl hasOp logicOp =
  ( hasOp tRatWithGradients tRatWithGradients tRatWithGradients,
    logicField dl logicOp,
    Nothing
  )

-- | `whereTensor gradients dims xs bs y` is `xs` where `bs` holds, and `y`
-- elsewhere, where `gradients` states whether `xs` has gradients.
whereTensor ::
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode) ->
  DSLExpr (LossBuiltin mode)
whereTensor gradients dims xs bs y = builtinFunction WhereTensor .@@@ [gradients, dims] @@ [xs, bs, y]

-- | `b => l` is `l` where `b` holds and true elsewhere, and `l => b` is the
-- negation of `l` where `b` does not hold and true elsewhere.
impliesCandidates :: Identifier -> [TempCandidate mode]
impliesCandidates dl =
  [ boolBoolCandidate hasImplies Implies,
    boolLossCandidate hasImplies $ \dims b l -> whereTensor withGradients dims l b (logicField dl TruthityElement),
    lossBoolCandidate hasImplies $ \dims l b -> whereTensor withGradients dims (logicField dl PointwiseNegation .@@@ [dims] @@ [l]) (notTensor dims b) (logicField dl TruthityElement),
    ( hasImplies tRatWithGradients tRatWithGradients tRatWithGradients,
      lamDims $ \dims ->
        explLam "x" (tRatTensorWithGradients dims) $ \x ->
          explLam "y" (tRatTensorWithGradients dims) $ \y ->
            logicField dl PointwiseDisjunction .@@@ [dims] @@ [logicField dl PointwiseNegation .@@@ [dims] @@ [x], y],
      Nothing
    )
  ]

booleanReductionOpCandidates ::
  Identifier ->
  (DSLExpr (LossBuiltin mode) -> DSLExpr (LossBuiltin mode)) ->
  BuiltinFunction ->
  TensorDifferentiableLogicField ->
  [TempCandidate mode]
booleanReductionOpCandidates dl hasOp boolOp logicOp =
  [ ( hasOp tBool,
      builtinFunction boolOp,
      Nothing
    ),
    ( hasOp tRatWithGradients,
      logicField dl logicOp,
      Nothing
    )
  ]

reducedComparisonCandidates :: Identifier -> ComparisonOp -> TensorDifferentiableLogicField -> [TempCandidate mode]
reducedComparisonCandidates dl op reduceOp =
  [ ( hasReducedRatTensorComparison
        op
        tRatWithoutGradients
        tRatWithoutGradients
        tBool,
      builtinFunction (CompareRatTensor op) @@@ [dimNil],
      Nothing
    ),
    ( hasReducedRatTensorComparison
        op
        tRatWithoutGradients
        tRatWithGradients
        tRatWithGradients,
      lamDims $ \dims ->
        explLam "x" (tRatTensorWithoutGradients dims) $ \x ->
          explLam "y" (tRatTensorWithGradients dims) $ \y ->
            logicField dl reduceOp .@@@ [dims] @@ [logicField dl (PointwiseComparison op) .@@@ [dims] @@ [x, y]],
      Nothing
    ),
    ( hasReducedRatTensorComparison
        op
        tRatWithGradients
        tRatWithoutGradients
        tRatWithGradients,
      lamDims $ \dims ->
        explLam "x" (tRatTensorWithGradients dims) $ \x ->
          explLam "y" (tRatTensorWithoutGradients dims) $ \y ->
            logicField dl reduceOp .@@@ [dims] @@ [logicField dl (PointwiseComparison op) .@@@ [dims] @@ [x, y]],
      Nothing
    ),
    ( hasReducedRatTensorComparison
        op
        tRatWithGradients
        tRatWithGradients
        tRatWithGradients,
      lamDims $ \dims ->
        explLam "x" (tRatTensorWithGradients dims) $ \x ->
          explLam "y" (tRatTensorWithGradients dims) $ \y ->
            logicField dl reduceOp .@@@ [dims] @@ [logicField dl (PointwiseComparison op) .@@@ [dims] @@ [x, y]],
      Nothing
    )
  ]

pointwiseComparisonCandidates :: Identifier -> ComparisonOp -> [TempCandidate mode]
pointwiseComparisonCandidates dl op =
  [ ( hasPointwiseRatTensorComparison
        op
        tRatWithoutGradients
        tRatWithoutGradients
        tBool,
      lamDims $ \pDims ->
        builtinFunction (CompareRatTensor op) @@@ [pDims] .@@@ [dimNil],
      Nothing
    ),
    ( hasPointwiseRatTensorComparison
        op
        tRatWithoutGradients
        tRatWithGradients
        tRatWithGradients,
      logicField dl (PointwiseComparison op),
      Nothing
    ),
    ( hasPointwiseRatTensorComparison
        op
        tRatWithGradients
        tRatWithoutGradients
        tRatWithGradients,
      logicField dl (PointwiseComparison op),
      Nothing
    ),
    ( hasPointwiseRatTensorComparison
        op
        tRatWithGradients
        tRatWithGradients
        tRatWithGradients,
      logicField dl (PointwiseComparison op),
      Nothing
    )
  ]

ifNonRatTensorCandidates :: [TempCandidate mode]
ifNonRatTensorCandidates =
  [ ( hasIfNonRatTensor tBool,
      builtinFunction If,
      Nothing
    ),
    ( hasIfNonRatTensor tRatWithGradients,
      lossBuiltinFunction IfWhoseConditionHasGradients,
      Nothing
    )
  ]

ifRatTensorCandidates :: [TempCandidate mode]
ifRatTensorCandidates =
  [ ( hasIfRatTensor tBool,
      lossBuiltinFunction IfRatTensor,
      Nothing
    ),
    ( hasIfRatTensor tRatWithGradients,
      lossBuiltinFunction IfWhoseConditionHasGradients,
      Nothing
    )
  ]

existsCandidates :: [TempCandidate mode]
existsCandidates =
  [ ( hasExists tRatWithGradients,
      builtinFunction SearchRatTensor,
      Nothing
    ),
    ( hasExists tBool,
      builtinFunction (QuantifyRatTensor Exists TensorDomain),
      Nothing
    )
  ]

parameterInstances :: [TempCandidate mode]
parameterInstances =
  [ ( validParameterType (tBoolTensor dimNil),
      unitLit,
      Nothing
    ),
    ( forAllIrrelevantNat "n" $ \n ->
        validParameterType (tIndexTensor n dimNil),
      irrelImplNatLam "n" $ const unitLit,
      Nothing
    ),
    ( validParameterType tNat,
      unitLit,
      Nothing
    ),
    ( validParameterType (tRatTensorWithoutGradients dimNil),
      unitLit,
      Nothing
    )
  ]

datasetInstances :: [TempCandidate mode]
datasetInstances =
  [ ( validDatasetType tNat,
      unitLit,
      Nothing
    ),
    ( forAllDim Irrelevant $ \d ->
        forAllDims $ \dims ->
          validDatasetType (tIndexTensor d dims),
      lamDim $ \_ -> lamDims $ const unitLit,
      Nothing
    ),
    ( forAllDims $ \dims ->
        validDatasetType (tNatTensor dims),
      lamDims $ const unitLit,
      Nothing
    ),
    ( forAllDims $ \dims ->
        validDatasetType (tRatTensorWithoutGradients dims),
      lamDims $ const unitLit,
      Nothing
    ),
    ( forAllTypes $ \t ->
        validDatasetType t
          .~~~> validDatasetType (tList t),
      lamType $ \t ->
        instLam "r" (validDatasetType t) $
          const unitLit,
      Nothing
    ),
    ( forAllTypes $ \t ->
        forAllDim Irrelevant $ \d ->
          validDatasetType t
            .~~~> validDatasetType (tVector t d),
      lamType $ \t ->
        lamDim $
          const $
            instLam "r" (validDatasetType t) $
              const
                unitLit,
      Nothing
    )
  ]

networkInstances :: LossMode -> [TempCandidate mode]
networkInstances mode =
  [ case mode of
      -- In train mode, where we differentiate with respect to the network weights,
      -- the output of a network always has gradients...
      Train ->
        ( forAllTypePairs $ \t1 t2 ->
            forAllGradients $ \g ->
              validNetworkIOType g t1
                .~~~> validNetworkIOType withGradients t2
                .~~~> validNetworkType (t1 ~> t2),
          lamType $ \t1 ->
            lamType $ \t2 ->
              implLam "g" tGradient $ \g ->
                instLam "r1" (validNetworkIOType g t1) $
                  const $
                    instLam "r2" (validNetworkIOType withGradients t2) $
                      const
                        unitLit,
          Nothing
        )
      -- In search mode, where we differentiate with respect to the quantified variables,
      -- a network application simply preserves gradients...
      Search ->
        ( forAllTypePairs $ \t1 t2 ->
            forAllGradients $ \g ->
              validNetworkIOType g t1
                .~~~> validNetworkIOType g t2
                .~~~> validNetworkType (t1 ~> t2),
          lamType $ \t1 ->
            lamType $ \t2 ->
              implLam "g" tGradient $ \g ->
                instLam "r1" (validNetworkIOType g t1) $
                  const $
                    instLam "r2" (validNetworkIOType g t2) $
                      const
                        unitLit,
          Nothing
        ),
    ( forAllGradients $ \g ->
        forAllDims $ \dims ->
          validNetworkIOType g (tTensor (tRat .@@ [g]) dims),
      implLam "g" tGradient $
        const $
          lamDims $
            const
              unitLit,
      Nothing
    )
  ]

maxGradientInstances :: [TempCandidate mode]
maxGradientInstances =
  [ ( maxGradients withGradients withGradients withGradients,
      unitLit,
      Nothing
    ),
    ( maxGradients withoutGradients withGradients withGradients,
      unitLit,
      Nothing
    ),
    ( maxGradients withGradients withoutGradients withGradients,
      unitLit,
      Nothing
    ),
    ( maxGradients withoutGradients withoutGradients withoutGradients,
      unitLit,
      Nothing
    )
  ]

logicField :: Identifier -> TensorDifferentiableLogicField -> DSLExpr builtin
logicField logic field = recordProj (freeVar differentiableTensorLogicIdent) (freeVar logic) (FieldName mempty $ nameOf field)
