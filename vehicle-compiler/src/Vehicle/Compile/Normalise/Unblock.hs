module Vehicle.Compile.Normalise.Unblock
  ( unblockBoolExpr,
    lowerNot,
    UnblockingActions (..),
    OperationUnblockingFunction,
    TypeUnblockingFunction,
    unblockRatTensorValue,
    unblockIndexTensorValue,
    unblockRecordValue,
    unblockVectorValue,
    unblockListValue,
    unblockIf,
    unblockAtTensor,
    unblockAtVector,
    unblockTransposeTensor,
    unblockForeachTensor,
    unblockMapTensor,
    unblockQuantifyFiniteTensor,
    unblockReduceTensor,
    unblockMinRatTensor,
    unblockMaxRatTensor,
    unblockConstTensor,
    unblockTensorOp2,
    unblockTensorOp1,
    unblockRecordAcc,
    unblockSliceVariable,
    noUnblocking,
  )
where

import Control.Monad.Except (MonadError (..))
import Vehicle.Compile.Error (BlockingReason (..))
import Vehicle.Compile.Normalise.Evaluate
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Simplify (simplifyTensor)
import Vehicle.Compile.Normalise.Simplify.If (unfoldIf)
import Vehicle.Compile.Normalise.Simplify.Not (lowerNotStep)
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.BooleanExpr (IfTree (..), elimIfTree, forIfTreeM)
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.ForcedValue qualified as Forced
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor (HasShape (..))
import Vehicle.Data.Variable.Bound.Context.Name
import Vehicle.Data.Variable.Bound.Context.Tensor (MonadReadableTensorBoundContext, lookupNestedSliceVariable)
import Vehicle.Data.Variable.Bound.Level (SliceVariable, VariableLike (..), childVariablesOf)
import Vehicle.Data.Variable.Free.Context.Class

--------------------------------------------------------------------------------
-- Unblocking
--------------------------------------------------------------------------------

type MonadUnblock m =
  ( MonadLogger m,
    MonadFreeContext Builtin m,
    MonadNameContext m
  )

type MonadPurify m = MonadUnblock m

data UnblockingActions m = UnblockingActions
  { -- | How to handle a bound variable. The bound variable can be of any type.
    unblockBoundVar ::
      TypeUnblockingFunction (Thunk Builtin) m ->
      Lv ->
      UnforcedSpine Builtin ->
      m (IfTree (Thunk Builtin) (Thunk Builtin)),
    -- | How to handle a network application.
    unblockNetworkApp ::
      TypeUnblockingFunction (Thunk Builtin) m ->
      TypeUnblockingFunction (Thunk Builtin) m ->
      Identifier ->
      OperationUnblockingFunction NetworkAppArgs (Thunk Builtin) m,
    -- | How to handle a dataset or parameter. The dataset or parameter can be any type.
    unblockDatasetOrParameter ::
      TypeUnblockingFunction (Thunk Builtin) m ->
      Identifier ->
      m (IfTree (Thunk Builtin) (Thunk Builtin))
  }

noUnblocking :: (MonadError BlockingReason m) => UnblockingActions m
noUnblocking =
  UnblockingActions
    { unblockBoundVar = \_ v _ -> throwError $ BlockingVar v,
      unblockNetworkApp = \_ _ ident _args -> throwError $ BlockingNetwork ident,
      unblockDatasetOrParameter = \_ ident -> throwError $ BlockingDatasetOrParameter ident
    }

-- | Lifts all `if`s in the provided expression `e` to the top-level, while
-- preserving the guarantee that the expression is normalised as much as
-- possible.
unblockBoolExpr ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  Thunk Builtin ->
  m (Thunk Builtin)
unblockBoolExpr actions expr = do
  exprDoc <- prettyFriendlyInCtx expr
  logCompilerSection2 MaxDetail ("unblocking" <+> exprDoc) $ do
    ifTree <- unblockBoolTensorValue actions expr
    let elimIf c x y = unfoldIf $ IfArgs (Forced IBoolType) c x y
    elimIfTree elimIf return ifTree

--------------------------------------------------------------------------------
-- Not elimination

-- | Pushes a `not` inwards until it is eliminated, unblocking the expression
-- whenever it gets stuck. Negations in the bodies of binders are not eliminated,
-- and neither are those of bound variables as they cannot be reduced further.
lowerNot ::
  forall m.
  (MonadLogger m, MonadNameContext m, MonadFreeContext Builtin m) =>
  -- | How to unblock an expression that the `not` cannot be pushed through.
  (Thunk Builtin -> m (Thunk Builtin)) ->
  TensorOp1Args (Thunk Builtin) ->
  m (Thunk Builtin)
lowerNot unblock (TensorOp1Args dimensions tensor) = go dimensions tensor
  where
    go :: Thunk Builtin -> Thunk Builtin -> m (Thunk Builtin)
    go dims value = do
      forcedValue <- forceThunk value
      maybeResult <- lowerNotStep go dims forcedValue
      result <- case (maybeResult, forcedValue) of
        (Just result, _) -> return result
        (Nothing, VBoundVar {}) -> return $ Forced $ mkExpr accessNotTensor $ TensorOp1Args dims (Forced forcedValue)
        (Nothing, _) -> go dims =<< unblock (Forced forcedValue)

      logDebugM MaxDetail $ do
        ctx <- getNameContext
        return $ "push-not:" <+> prettyFriendly (WithContext result ctx)

      return result

--------------------------------------------------------------------------------
-- Main unblocking functions

type TypeUnblockingFunction a m =
  (MonadUnblock m) =>
  Thunk Builtin ->
  m (IfTree (Thunk Builtin) a)

unblockBoolTensorValue :: UnblockingActions m -> TypeUnblockingFunction (Thunk Builtin) m
unblockBoolTensorValue actions value = showEntry value $ do
  forcedValue <- simplifyTensor value
  case toBoolTensorValue forcedValue of
    -- Already unblocked
    VBoolTensorLiteral {} -> return $ IfLeaf $ Forced forcedValue
    VBoolStackTensor {} -> return $ IfLeaf $ Forced forcedValue
    VBoolTensorQuantifyRat {} -> return $ IfLeaf $ Forced forcedValue
    -- Recursively unblock
    VBoolConstTensor args -> unblockConstTensor unblock actions args
    VBoolTensorCompareRatTensor (op, args) -> unblockCompareRatTensor actions op args
    VBoolTensorAnd args -> unblockTensorOp2 unblock (evalOrError evalAnd) args
    VBoolTensorOr args -> unblockTensorOp2 unblock (evalOrError evalOr) args
    VBoolTensorNot args -> unblockTensorOp1 unblock (evalOrError evalNot) args
    VBoolTensorImplies args -> unblock $ elimImplies args
    VBoolTensorIf args -> unblockIf unblock args
    VBoolTensorReduceAnd args -> unblockReduceTensor unblock (evalOrError evalReduceAndTensor) args
    VBoolTensorReduceOr args -> unblockReduceTensor unblock (evalOrError evalReduceOrTensor) args
    VBoolTensorCompareIndex (op, args) -> unblockIndexOp2 (unblockIndexTensorValue actions) (evalCompareIndex op) args
    VBoolTensorCompareNat (op, args) -> unblockOp2 (unblockNatValue actions) (evalCompareNat op) args
    VBoolTensorTensorAt args -> unblockAtTensor actions unblock unblock (unblockIndexTensorValue actions) args
    VBoolTensorVectorAt args -> unblockAtVector unblock (unblockVectorValue actions) (unblockIndexTensorValue actions) args
    VBoolTensorForeach args -> unblockForeachTensor actions args
    VBoolTensorMap args -> unblockMapTensor actions unblock args
    VBoolTensorQuantifyFinite (q, args) -> unblockQuantifyFiniteTensor actions unblock q args
    VBoolTensorFoldList args -> unblockFoldList actions args
    VBoolTensorParameter ident -> unblockDatasetOrParameter actions unblock ident
    VBoolTensorBoundVar v spine -> unblockBoundVar actions unblock v spine
    VBoolTensorRecordAcc typ record field spine -> unblockRecordAcc actions unblock typ record field spine
  where
    unblock = unblockBoolTensorValue actions

unblockRatTensorValue ::
  (MonadPurify m) =>
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m
unblockRatTensorValue actions@UnblockingActions {..} expr =
  showEntry expr $ do
    forcedValue <- forceThunk expr
    case toRatTensorValue forcedValue of
      -- Rational operators
      VRatTensorLiteral {} -> return $ IfLeaf expr
      VRatConstTensor {} -> return $ IfLeaf expr
      VRatStackTensor {} -> return $ IfLeaf expr
      -- Recursively purify.
      VIfRatTensor args -> unblockIf unblock args
      VNegRatTensor args -> unblockTensorOp1 unblock (evalOrRebuild accessNegRatTensor evalNegRatTensor) args
      VLogRatTensor args -> unblockTensorOp1 unblock (evalOrRebuild accessLogRatTensor evalLogRatTensor) args
      VExpRatTensor args -> unblockTensorOp1 unblock (evalOrRebuild accessExpRatTensor evalExpRatTensor) args
      VAddRatTensor args -> unblockTensorOp2 unblock (evalOrRebuild accessAddRatTensor evalAddRatTensor) args
      VSubRatTensor args -> unblockTensorOp2 unblock (evalOrRebuild accessSubRatTensor evalSubRatTensor) args
      VMulRatTensor args -> unblockTensorOp2 unblock (evalOrRebuild accessMulRatTensor evalMulRatTensor) args
      VDivRatTensor args -> unblockTensorOp2 unblock (evalOrRebuild accessDivRatTensor evalDivRatTensor) args
      VPowRatTensor args -> unblockTensorOp2 unblock (evalOrRebuild accessPowRatTensor evalPowRatTensor) args
      VReduceAddRatTensor args -> unblockReduceTensor unblock (evalOrError evalReduceAddRatTensor) args
      VReduceMulRatTensor args -> unblockReduceTensor unblock (evalOrError evalReduceMulRatTensor) args
      VReduceMinRatTensor args -> unblockReduceTensor unblock (evalOrError evalReduceMinRatTensor) args
      VReduceMaxRatTensor args -> unblockReduceTensor unblock (evalOrError evalReduceMaxRatTensor) args
      VMinRatTensor args -> unblockMinRatTensor unblock args
      VMaxRatTensor args -> unblockMaxRatTensor unblock args
      VRatTensorBoundVar v spine -> unblockBoundVar unblock v spine
      VNetworkApplication n args -> unblockNetworkApp unblock (unblockRecordValue actions) n args
      VParameterOrDataset ident -> unblockDatasetOrParameter unblock ident
      VRatAtTensor args -> unblockAtTensor actions unblock unblock (unblockIndexTensorValue actions) args
      VRatAtVector args -> unblockAtVector unblock (unblockVectorValue actions) (unblockIndexTensorValue actions) args
      VRatForeach args -> unblockForeachTensor actions args
      VMapRatTensor args -> unblockMapTensor actions unblock args
      VRatTensorTranspose args -> unblockTransposeTensor unblock args
      VRatTensorRecordAcc typ value fieldName args -> unblockRecordAcc actions unblock typ value fieldName args
  where
    unblock = unblockRatTensorValue actions

unblockRecordValue ::
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m
unblockRecordValue actions@UnblockingActions {..} expr = showEntry expr $ do
  forcedValue <- forceThunk expr
  case toRecordValue forcedValue of
    VRecordRecord {} -> return $ IfLeaf expr
    VRecordBoundVar v spine -> unblockBoundVar unblockRecord v spine
    VRecordNetworkApp n args -> unblockNetworkApp (unblockRatTensorValue actions) unblockRecord n args
    VRecordDataset ident -> unblockDatasetOrParameter unblockRecord ident
    VRecordMeta {} -> unexpectedExprError currentPass "record meta"
    VRecordBuiltin b spine -> case VBuiltin b spine of
      (getExpr accessIf -> Just args) -> unblockIf unblockRecord args
      (getExpr accessAtVector -> Just args) -> unblockAtVector unblockRecord (unblockVectorValue actions) (unblockIndexTensorValue actions) args
      _ -> unexpectedExprError currentPass (pretty b <+> "record")
    VRecordRecordAcc typ record field spine -> unblockRecordAcc actions unblockRecord typ record field spine
  where
    unblockRecord = unblockRecordValue actions

unblockIndexTensorValue ::
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m
unblockIndexTensorValue actions value = showEntry value $ do
  forcedValue <- forceThunk value
  case toIndexTensorValue forcedValue of
    -- Already unblocked
    VIndexTensorLiteral {} -> return $ IfLeaf value
    VIndexStackTensor {} -> return $ IfLeaf value
    -- Recursively unblock
    VIndexConstTensor args -> unblockConstTensor unblock actions args
    VIndexForeachTensor args -> unblockForeachTensor actions args
    VIndexMapTensor args -> unblockMapTensor actions unblock args
    VIndexTensorAt args -> unblockAtTensor actions unblock unblock unblock args
    VIndexVectorAt args -> unblockAtVector unblock (unblockVectorValue actions) unblock args
    VIndexIf args -> unblockIf unblock args
    VIndexParameter ident -> unblockDatasetOrParameter actions unblock ident
    VIndexRecordAcc typ record field spine -> unblockRecordAcc actions unblock typ record field spine
    VIndexBoundVar v spine -> unblockBoundVar actions unblock v spine
  where
    unblock = unblockIndexTensorValue actions

unblockNatValue ::
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m
unblockNatValue actions value = showEntry value $ do
  forcedValue <- forceThunk value
  case toNatValue forcedValue of
    VNatLiteral {} -> return $ IfLeaf value
    VNatIf ifArgs -> unblockIf (unblockNatValue actions) ifArgs
    VNatAdd args -> unblockOp2 (unblockNatValue actions) evalAddNat args
    VNatMul args -> unblockOp2 (unblockNatValue actions) evalMulNat args
    VNatAtVector args -> unblockAtVector (unblockNatValue actions) (unblockVectorValue actions) (unblockIndexTensorValue actions) args
    VNatBoundVar v spine -> unblockBoundVar actions (unblockNatValue actions) v spine
    VNatParameter ident -> unblockDatasetOrParameter actions (unblockNatValue actions) ident

unblockVectorValue ::
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m
unblockVectorValue actions value = showEntry value $ do
  forcedValue <- forceThunk value
  case toVectorValue forcedValue of
    VVectorLiteral {} -> return $ IfLeaf $ Forced forcedValue
    VVectorIf args -> unblockIf (unblockVectorValue actions) args
    VVectorAt args -> unblockAtVector (unblockVectorValue actions) (unblockVectorValue actions) (unblockIndexTensorValue actions) args
    VVectorForeach args -> unblockForeachVector actions args
    VVectorBoundVar v spine -> unblockBoundVar actions (unblockVectorValue actions) v spine
    VVectorDataset ident -> unblockDatasetOrParameter actions (unblockVectorValue actions) ident
    VVectorRecordAcc typ record field spine -> unblockRecordAcc actions (unblockVectorValue actions) typ record field spine

unblockListValue ::
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m
unblockListValue actions value = showEntry value $ do
  forcedValue <- forceThunk value
  case toListValue forcedValue of
    VListNil {} -> return $ IfLeaf value
    VListCons {} -> return $ IfLeaf value
    VListMap args -> unblockMapList actions args
    VListIf args -> unblockIf (unblockListValue actions) args
    VListBoundVar v spine -> unblockBoundVar actions (unblockListValue actions) v spine
    VListDataset ident -> unblockDatasetOrParameter actions (unblockListValue actions) ident
    VListRecordAcc typ record field spine -> unblockRecordAcc actions (unblockListValue actions) typ record field spine

--------------------------------------------------------------------------------
-- Unblocking individual operations

type OperationUnblockingFunction args a m =
  (MonadUnblock m) => args (Thunk Builtin) -> m (IfTree (Thunk Builtin) a)

unblockIf ::
  TypeUnblockingFunction a m ->
  OperationUnblockingFunction IfArgs a m
unblockIf unblock (IfArgs _ c x y) = do
  IfTree c <$> unblock x <*> unblock y

unblockOp2 ::
  (MonadUnblock m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  EvalSimple ForcedValue Thunk Op2Args Builtin m ->
  OperationUnblockingFunction Op2Args (Thunk Builtin) m
unblockOp2 unblock evalFn (Op2Args x y) = do
  x' <- unblock x
  y' <- unblock y
  forIfTreeM x' $ \x'' ->
    forIfTreeM y' $ \y'' ->
      IfLeaf <$> do
        evalOrError evalFn $ Op2Args x'' y''

unblockIndexOp2 ::
  (MonadUnblock m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  EvalSimple ForcedValue Thunk IndexComparisonArgs Builtin m ->
  OperationUnblockingFunction IndexComparisonArgs (Thunk Builtin) m
unblockIndexOp2 unblock evalFn (IndexComparisonArgs n1 n2 x y) = do
  x' <- unblock x
  y' <- unblock y
  forIfTreeM x' $ \x'' ->
    forIfTreeM y' $ \y'' ->
      IfLeaf <$> do
        evalOrError evalFn $ IndexComparisonArgs n1 n2 x'' y''

unblockTensorOp1 ::
  (MonadUnblock m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  (TensorOp1Args (Thunk Builtin) -> m (Thunk Builtin)) ->
  OperationUnblockingFunction TensorOp1Args (Thunk Builtin) m
unblockTensorOp1 unblock evalFn (TensorOp1Args ds xs) = do
  xs' <- unblock xs
  forIfTreeM xs' $ \xs'' ->
    IfLeaf
      <$> evalFn (TensorOp1Args ds xs'')

unblockTensorOp2 ::
  (MonadUnblock m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  (TensorOp2Args (Thunk Builtin) -> m (Thunk Builtin)) ->
  OperationUnblockingFunction TensorOp2Args (Thunk Builtin) m
unblockTensorOp2 unblock evalFn (TensorOp2Args ds xs ys) = do
  xs' <- unblock xs
  ys' <- unblock ys
  forIfTreeM xs' $ \xs'' ->
    forIfTreeM ys' $ \ys'' -> do
      IfLeaf
        <$> evalFn (TensorOp2Args ds xs'' ys'')

unblockCompareRatTensor ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  ComparisonOp ->
  OperationUnblockingFunction TensorComparisonArgs (Thunk Builtin) m
unblockCompareRatTensor actions op (TensorComparisonArgs pDims rDims xs ys) = do
  xs' <- unblockRatTensorValue actions xs
  ys' <- unblockRatTensorValue actions ys
  forIfTreeM xs' $ \xs'' ->
    forIfTreeM ys' $ \ys'' -> do
      IfLeaf
        <$> evalOrRebuild (applyAccessor accessCompareRatTensor op) (evalCompareRatTensor op) (TensorComparisonArgs pDims rDims xs'' ys'')

unblockTransposeTensor ::
  (MonadUnblock m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  OperationUnblockingFunction TransposeTensorArgs (Thunk Builtin) m
unblockTransposeTensor unblock (TransposeTensorArgs t ds xs) = do
  xs' <- unblock xs
  forIfTreeM xs' $ \xs'' ->
    IfLeaf <$> evalOrRebuild accessTransposeTensor evalTransposeTensor (TransposeTensorArgs t ds xs'')

unblockReduceTensor ::
  (MonadUnblock m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  (TensorReductionArgs (Thunk Builtin) -> m (Thunk Builtin)) ->
  OperationUnblockingFunction TensorReductionArgs (Thunk Builtin) m
unblockReduceTensor unblockArg evalFn (TensorReductionArgs ds xs) = do
  xs' <- unblockArg xs
  forIfTreeM xs' $ \xs'' ->
    IfLeaf <$> do
      evalFn $ TensorReductionArgs ds xs''

unblockAtTensor ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  OperationUnblockingFunction AtTensorArgs (Thunk Builtin) m
unblockAtTensor actions unblock unblockTensor unblockIndex (AtTensorArgs tElem d ds xs i) = do
  fxs <- forceThunk xs
  xs' <- case fxs of
    -- Optimisation: unblock a bound tensor variable to its stack of child variables without
    -- unblocking every element, as only one of them is about to be selected.
    -- The selected element is then unblocked by `unblock` below.
    VBoundVar v [] -> unblockBoundVar actions (return . IfLeaf) v []
    _ -> unblockTensor xs
  i' <- unblockIndex i
  forIfTreeM xs' $ \xs'' ->
    forIfTreeM i' $ \i'' ->
      unblock
        =<< evalOrError evalAtTensor (AtTensorArgs tElem d ds xs'' i'')

unblockAtVector ::
  (MonadUnblock m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  OperationUnblockingFunction AtVectorArgs (Thunk Builtin) m
unblockAtVector unblockElem unblockVector unblockIndex (AtVectorArgs tElem d xs i) = do
  xs' <- unblockVector xs
  i' <- unblockIndex i
  forIfTreeM xs' $ \xs'' ->
    forIfTreeM i' $ \i'' ->
      unblockElem
        =<< evalOrError evalAtVector (AtVectorArgs tElem d xs'' i'')

-- | Unblocks the record, projects the field out of each of the resulting
-- records and then unblocks the projected field using the provided function
-- (as, unlike the record, the field may itself still be blocked, e.g. on
-- a network application).
unblockRecordAcc ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  UnforcedType Builtin ->
  Thunk Builtin ->
  FieldName ->
  UnforcedSpine Builtin ->
  m (IfTree (Thunk Builtin) (Thunk Builtin))
unblockRecordAcc actions unblockField typ value fieldName args = do
  value' <- unblockRecordValue actions value
  forIfTreeM value' $ \value'' ->
    unblockField . Forced =<< forceRecordAcc typ value'' fieldName args

unblockForeachTensor ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  OperationUnblockingFunction ForeachTensorArgs (Thunk Builtin) m
unblockForeachTensor actions (ForeachTensorArgs tElem d ds fn) = do
  d' <- unblockNatValue actions d
  forIfTreeM d' $ \d'' ->
    IfLeaf <$> do
      let result = evalOrError evalForeachTensor
      result $ ForeachTensorArgs tElem d'' ds fn

-- | A quantifier over the tensors of a finite type is blocked only by its
-- outermost dimension. Once that is known, one step of it is expanded (see
-- `evalQuantifyFiniteTensor`), and the result is unblocked in turn.
unblockQuantifyFiniteTensor ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  Quantifier ->
  OperationUnblockingFunction QuantifyFiniteTensorArgs (Thunk Builtin) m
unblockQuantifyFiniteTensor actions unblock q args = do
  unblockedList <- unblockListValue actions (quantifyFiniteTensorDims args)
  unblockedDims <- forIfTreeM unblockedList $ \dims -> do
    forcedDims <- forceThunk dims
    case forcedDims of
      IDimCons d rowDims -> do
        unblockedDim <- unblockNatValue actions d
        forIfTreeM unblockedDim $ \d' -> return $ IfLeaf $ Forced $ IDimCons d' rowDims
      _ -> return $ IfLeaf dims
  forIfTreeM unblockedDims $ \dims ->
    unblock =<< evalOrError (evalQuantifyFiniteTensor q) args {quantifyFiniteTensorDims = dims}

-- | A map is blocked only by the shape of its list of dimensions. Once that
-- is known, it becomes a `foreach` (see `evalMapTensor`), which is unblocked
-- in turn.
unblockMapTensor ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  OperationUnblockingFunction MapTensorArgs (Thunk Builtin) m
unblockMapTensor actions unblock args = do
  ds' <- unblockListValue actions (mapTensorDims args)
  forIfTreeM ds' $ \ds'' ->
    unblock =<< evalOrError evalMapTensor args {mapTensorDims = ds''}

unblockRatTensorExtrema ::
  ComparisonOp ->
  TypeUnblockingFunction (Thunk Builtin) m ->
  OperationUnblockingFunction TensorOp2Args (Thunk Builtin) m
unblockRatTensorExtrema op unblock (TensorOp2Args ds x y) = do
  x' <- unblock x
  y' <- unblock y
  forIfTreeM x' $ \x'' ->
    forIfTreeM y' $ \y'' -> do
      let cArgs = TensorComparisonArgs (Forced IDimNil) ds x'' y''
      let c = Forced $ mkExpr accessCompareRatTensor (op, cArgs)
      return $ IfTree c (IfLeaf x'') (IfLeaf y'')

unblockMinRatTensor ::
  TypeUnblockingFunction (Thunk Builtin) m ->
  OperationUnblockingFunction TensorOp2Args (Thunk Builtin) m
unblockMinRatTensor = unblockRatTensorExtrema Le

unblockMaxRatTensor ::
  TypeUnblockingFunction (Thunk Builtin) m ->
  OperationUnblockingFunction TensorOp2Args (Thunk Builtin) m
unblockMaxRatTensor = unblockRatTensorExtrema Ge

unblockForeachVector ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  OperationUnblockingFunction ForeachVectorArgs (Thunk Builtin) m
unblockForeachVector actions (ForeachVectorArgs tElem d fn) = do
  d' <- unblockNatValue actions d
  forIfTreeM d' $ \d'' ->
    IfLeaf <$> do
      evalOrError evalForeachVector $ ForeachVectorArgs tElem d'' fn

unblockMapList ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  OperationUnblockingFunction MapListArgs (Thunk Builtin) m
unblockMapList actions (MapListArgs t1 t2 f xs) = do
  xs' <- unblockListValue actions xs
  forIfTreeM xs' $ \xs'' ->
    IfLeaf <$> do
      evalOrError evalMapList $ MapListArgs t1 t2 f xs''

unblockFoldList ::
  (MonadUnblock m) =>
  UnblockingActions m ->
  OperationUnblockingFunction FoldListArgs (Thunk Builtin) m
unblockFoldList actions (FoldListArgs t1 t2 f e xs) = do
  xs' <- unblockListValue actions xs
  forIfTreeM xs' $ \xs'' ->
    IfLeaf <$> do
      evalOrError evalFoldList $ FoldListArgs t1 t2 f e xs''

unblockConstTensor ::
  (MonadUnblock m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  UnblockingActions m ->
  OperationUnblockingFunction ConstTensorArgs (Thunk Builtin) m
unblockConstTensor unblockValue actions (ConstTensorArgs t x ds) = do
  x' <- unblockValue x
  ds' <- unblockListValue actions ds
  forIfTreeM x' $ \x'' ->
    forIfTreeM ds' $ \ds'' ->
      IfLeaf <$> do
        evalOrRebuildConst $ ConstTensorArgs t x'' ds''

-- | Given a variable `x`:
--   - if not a tensor variable errors
--   - if an element variable then returns `x`
--   - if not an element variable then unblocks `[x!0, x!1, ..., x!n]
unblockSliceVariable ::
  (MonadUnblock m, MonadReadableTensorBoundContext m) =>
  TypeUnblockingFunction (Thunk Builtin) m ->
  SliceVariable ->
  m (IfTree (Thunk Builtin) (Thunk Builtin))
unblockSliceVariable unblock var = do
  nestedVar <- lookupNestedSliceVariable var
  case (childVariablesOf nestedVar, shapeOf nestedVar) of
    (Nothing, []) -> return $ IfLeaf $ Forced $ Forced.VBoundVar (toLv var) []
    (Just childVars, d : ds) ->
      unblock $
        Forced $
          mkExpr accessStackTensor $
            StackTensorArgs
              { stackType = Forced IRatType,
                stackFirstDim = Forced $ INatLiteral d,
                stackRemainingDims = Forced $ mkDims ds,
                stackElements = flip map childVars $ \v -> Forced $ Forced.VBoundVar (toLv v) []
              }
    _ -> developerError "mismatched children and shape"

--------------------------------------------------------------------------------
-- Utilities

currentPass :: Doc a
currentPass = "unblocking"

showEntry :: forall m. (MonadUnblock m) => Thunk Builtin -> m (IfTree (Thunk Builtin) (Thunk Builtin)) -> m (IfTree (Thunk Builtin) (Thunk Builtin))
showEntry input resultFn = do
  logDebugM MaxDetail $ do
    ctx <- getNameContext
    let doc = prettyFriendly (WithContext input ctx)
    return $ "unblock-entry:" <+> doc
  incrCallDepth

  result <- resultFn
  decrCallDepth
  logDebugM MaxDetail $ do
    ctx <- getNameContext
    -- let doc = prettyVerbose result
    let doc = prettyFriendly (WithContext result ctx)
    return $ "unblock-exit:" <+> doc

  return result
