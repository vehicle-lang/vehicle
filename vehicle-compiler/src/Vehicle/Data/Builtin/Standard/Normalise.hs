{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Standard.Normalise where

import Vehicle.Compile.Normalise.Builtin
import Vehicle.Compile.Normalise.Core
import Vehicle.Data.Builtin.Core as Syntax
import Vehicle.Data.Builtin.Interface (Accessor (..))
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Builtin.Standard.Print ()
import Vehicle.Data.Code.Interface
import Vehicle.Data.Real (ExtendedRational (..))
import Vehicle.Prelude (HasIdentifier (identifierOf), Pretty (..), developerError, (<+>))

---------------------------------------------------------------------------------
--- Forced normalisation

instance NormalisableBuiltin Builtin where
  evalScheme = \case
    BuiltinFunction f -> case f of
      CompareIndex op -> Eval (evalCompareIndex op)
      CompareNat op -> Eval (evalCompareNat op)
      CompareRatTensor op -> Eval (evalCompareRatTensor op)
      Not -> Eval evalNot
      And -> Eval evalAnd
      Or -> Eval evalOr
      Add AddNat -> Eval evalAddNat
      Mul MulNat -> Eval evalMulNat
      Neg NegRatTensor -> Eval evalNegRatTensor
      Add AddRatTensor -> Eval evalAddRatTensor
      Sub SubRatTensor -> Eval evalSubRatTensor
      Mul MulRatTensor -> Eval evalMulRatTensor
      Div DivRatTensor -> Eval evalDivRatTensor
      Min MinRatTensor -> Eval evalMinRatTensor
      Max MaxRatTensor -> Eval evalMaxRatTensor
      Pow PowRatTensor -> Eval evalPowRatTensor
      Log LogRatTensor -> None
      Exp ExpRatTensor -> None
      ReduceAddRatTensor -> Eval evalReduceAddRatTensor
      ReduceMulRatTensor -> Eval evalReduceMulRatTensor
      ReduceMinRatTensor -> Eval evalReduceMinRatTensor
      ReduceMaxRatTensor -> Eval evalReduceMaxRatTensor
      ReduceAndTensor -> Eval evalReduceAndTensor
      ReduceOrTensor -> Eval evalReduceOrTensor
      If -> Eval evalIf
      Implies -> Eval evalImplies
      AtVector -> Eval evalAtVector
      AtTensor -> Eval evalAtTensor
      StackTensor -> Eval evalStackTensor
      ConstTensor -> Eval evalConstTensor
      FoldList -> Eval evalFoldList
      MapList -> Eval evalMapList
      ReverseList -> Eval evalReverseList
      AppendList -> Eval evalAppendList
      ForeachTensor -> Eval evalForeachTensor
      ForeachVector -> Eval evalForeachVector
      Iterate -> Eval evalIterate
      Transpose -> Eval evalTransposeTensor
      SearchRatTensor {} -> None
      WhereTensor {} -> None
      QuantifyRatTensor {} -> None
      QuantifyRecord {} -> None
      Case patterns -> Eval (evalCase patterns)
      EnumToIndex e -> Eval (evalEnumToIndex e)
      EnumFromIndex e -> Eval (evalEnumFromIndex e)
    BuiltinCast c -> case c of
      FromNat FromNatToNat -> Eval forcedEvalFromNatToNat
      FromNat FromNatToIndex -> Eval forcedEvalFromNatToIndex
      FromNat FromNatToRat -> Eval forcedEvalFromNatToRat
      FromRat FromRatToRat -> Eval forcedEvalFromRatToRat
      FromVectorToList -> Eval forcedEvalVectorToList
    DerivedFunction f -> Derived (identifierOf f)
    TypeClassOp {} -> TypeClassOperation
    _ -> None

  isCast p b = case b of
    BuiltinCast c -> Just $ case c of
      FromNat FromNatToNat -> forceEvalSimpleBuiltin p b forcedEvalFromNatToNat
      FromNat FromNatToIndex -> forceEvalSimpleBuiltin p b forcedEvalFromNatToIndex
      FromNat FromNatToRat -> forceEvalSimpleBuiltin p b forcedEvalFromNatToRat
      FromRat FromRatToRat -> forceEvalSimpleBuiltin p b forcedEvalFromRatToRat
      FromVectorToList -> forceEvalSimpleBuiltin p b forcedEvalVectorToList
    BuiltinFunction StackTensor ->
      Just $
        -- Also force stacks to resolve as they are kind of cast.
        forceEvalSimpleBuiltin p b evalStackTensor
    _ -> Nothing

  isTypeClassOp = \case
    TypeClassOp {} -> True
    _ -> False

forcedEvalFromNatToNat ::
  (MonadNormBuiltin m) =>
  EvalSimple expr thunk FromNatToSimpleArgs Builtin m
forcedEvalFromNatToNat (FromNatToSimpleArgs v _) = return $ Evaluated v

forcedEvalFromNatToIndex ::
  forall m expr thunk.
  (MonadNormBuiltin m, HasBuiltinConstructor expr thunk) =>
  EvalSimple expr thunk FromNatToIndexArgs Builtin m
forcedEvalFromNatToIndex (FromNatToIndexArgs d value _) = do
  forcedValue <- force @expr value
  return $ case forcedValue of
    INatLiteral v -> Evaluated $ exprToThunk $ IIndexLiteral v d
    _ -> Unevaluable [forcedValue]

forcedEvalFromNatToRat ::
  forall m expr thunk.
  (MonadNormBuiltin m, HasBuiltinConstructor expr thunk) =>
  EvalSimple expr thunk FromNatToSimpleArgs Builtin m
forcedEvalFromNatToRat (FromNatToSimpleArgs value _) = do
  forcedValue <- force @expr value
  return $ case forcedValue of
    INatLiteral n -> Evaluated $ exprToThunk $ IRatLiteral $ Finite $ fromIntegral n
    _ -> Unevaluable [forcedValue]

forcedEvalFromRatToRat ::
  (MonadNormBuiltin m) =>
  EvalSimple expr thunk Op1Args Builtin m
forcedEvalFromRatToRat (Op1Args x) = return $ Evaluated x

forcedEvalVectorToList ::
  forall expr thunk m.
  (MonadNormBuiltin m, HasBuiltinConstructor expr thunk) =>
  EvalSimple expr thunk VectorToListArgs Builtin m
forcedEvalVectorToList (VectorToListArgs t d xs) = do
  d' <- force @expr d
  return $ case d' of
    INatLiteral n | n == length xs -> Evaluated $ exprToThunk $ mkListExpr t xs
    _ -> Unevaluable [d']

-- | Evaluates a case expression whose scrutinee is a constructor, by finding
-- the alternative whose pattern matches it (or the wildcard if there is none).
-- Once the patterns have been checked they are constructor values, and so
-- forcing them is cheap. Before then (i.e. during type-checking, e.g. of a
-- case expression in a type) a pattern may need evaluating to find out which
-- constructor it is.
evalCase ::
  forall m expr thunk.
  (MonadNormBuiltin m, HasBuiltinConstructor expr thunk) =>
  [CasePattern] ->
  EvalSimple expr thunk CaseArgs Builtin m
evalCase patterns (CaseArgs _ scrutinee alternativeArgs) = do
  forcedScrutinee <- force @expr scrutinee
  case constructorIndex forcedScrutinee of
    Nothing -> return $ Unevaluable [forcedScrutinee]
    Just index -> findAlternative index patterns alternativeArgs
  where
    findAlternative :: Int -> [CasePattern] -> [thunk Builtin] -> m (BuiltinEvaluationResult expr thunk Builtin)
    findAlternative index = \cases
      (CasePatternExpr : ps) (pat : body : args) -> do
        forcedPat <- force @expr pat
        case constructorIndex forcedPat of
          Nothing -> return $ Unevaluable [forcedPat]
          Just patIndex
            | patIndex == index -> return $ Evaluated body
            | otherwise -> findAlternative index ps args
      (CasePatternWildcard {} : _) (body : _) -> return $ Evaluated body
      ps args -> developerError $ "Mismatched patterns and arguments of case:" <+> pretty (length ps) <+> pretty (length args)

-- | The index of the value if it is a constructor of a finite type. This must
-- agree with the `IsFinite` instances of the types in the standard library
-- and of enums.
constructorIndex :: (HasBuiltinConstructor expr thunk) => expr Builtin -> Maybe Int
constructorIndex = \case
  IIndexLiteral i _ -> Just i
  IBoolLiteral b -> Just (fromEnum b)
  (getExpr accessBuiltinC -> Just (BuiltinConstructor (EnumLiteral _ i), [])) -> Just i
  _ -> Nothing

-- | Converts a constructor of an enum to its index.
evalEnumToIndex ::
  forall m expr thunk.
  (MonadNormBuiltin m, HasBuiltinConstructor expr thunk) =>
  Enumeration ->
  EvalSimple expr thunk Op1Args Builtin m
evalEnumToIndex e (Op1Args value) = do
  forcedValue <- force @expr value
  return $ case getExpr accessBuiltinC forcedValue of
    Just (BuiltinConstructor (EnumLiteral _ i), []) ->
      Evaluated $ exprToThunk $ IIndexLiteral i (exprToThunk $ INatLiteral (enumSize e))
    _ -> Unevaluable [forcedValue]

-- | Converts an index to the constructor of the enum with that index.
evalEnumFromIndex ::
  forall m expr thunk.
  (MonadNormBuiltin m, HasBuiltinConstructor expr thunk) =>
  Enumeration ->
  EvalSimple expr thunk Op1Args Builtin m
evalEnumFromIndex e (Op1Args value) = do
  forcedValue <- force @expr value
  return $ case forcedValue of
    IIndexLiteral i _ -> Evaluated $ exprToThunk $ mkExpr accessBuiltinC (BuiltinConstructor (EnumLiteral e i), [])
    _ -> Unevaluable [forcedValue]

instance (HasBuiltinConstructor expr thunk) => HasTensorLiterals expr Builtin where
  tensorLiterals =
    [ Wrapper accessBoolTensorLiteral,
      Wrapper accessNatTensorLiteral,
      Wrapper accessRatTensorLiteral
    ]

instance (HasBuiltinConstructor expr thunk) => HasLiftableTensorOperations expr thunk Builtin where
  liftableTensorOp1s =
    [ (accessNegRatTensor, IRatType),
      (accessNotTensor, IBoolType)
    ]

  liftableTensorOp2s =
    [ (accessAddRatTensor, IRatType),
      (accessMulRatTensor, IRatType),
      (accessSubRatTensor, IRatType),
      (accessDivRatTensor, IRatType),
      (accessMinRatTensor, IRatType),
      (accessMaxRatTensor, IRatType),
      (accessImpliesTensor, IBoolType),
      (accessAndTensor, IBoolType),
      (accessOrTensor, IBoolType)
    ]

  liftableTensorComparisons =
    [ (accessCompareRatTensor, IRatType)
    ]
