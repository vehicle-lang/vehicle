module Vehicle.Compile.Normalise.Evaluate.Tensor where

import Control.Applicative ((<|>))
import Control.Monad (foldM, zipWithM)
import Data.Bifunctor (first)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Data.Vector qualified as Vector
import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Core (BuiltinFunction (StackTensor))
import Vehicle.Data.Builtin.Core.BasicOperations (Quantifier (..))
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Code.DSL (builtinFunction, dimCons, dimNil, foreachTensor, natLit, quantifyFiniteTensor, reduceAndTensor, reduceOrTensor, stackTensor, tBool, tIndexTensor, tTensor)
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.DSL (DSLExpr, boundVar, explLam, fromDSLAt, (@@), (@@@))
import Vehicle.Data.Tensor
import Vehicle.Data.Tensor qualified as Tensor

-----------------------------------------------------------------------------
-- Pointwise operations

evalTensorOp1 ::
  forall expr thunk builtin a m.
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m, HasTensorExpr expr thunk builtin, Eq a) =>
  Accessor (expr builtin) (TensorOp1Args (thunk builtin)) ->
  Accessor (expr builtin) (Tensor a) ->
  (a -> a) ->
  EvalSimple expr thunk TensorOp1Args builtin m
evalTensorOp1 accessOp accessLit op = go
  where
    go :: EvalSimple expr thunk TensorOp1Args builtin m
    go (TensorOp1Args vds vxs) = do
      ds' <- force vds
      xs' <- force vxs
      case (ds', xs') of
        (_ds, getExpr accessLit -> Just t) ->
          return $ Evaluated $ exprToThunk $ mkExpr accessLit $ mapTensor op t
        (_ds, getExpr accessConstTensor -> Just xs) -> do
          xs'' <- traverseConstTensorValue (evalFull (exprToThunk IDimNil)) xs
          return $ Evaluated $ exprToThunk $ mkExpr accessConstTensor xs''
        (IDimCons _ ds, getExpr accessStackTensor -> Just xs) -> do
          xs'' <- traverseStackTensorElements (evalFull ds) xs
          return $ Evaluated $ exprToThunk $ mkExpr accessStackTensor xs''
        _ -> return Unevaluable

    evalFull :: thunk builtin -> thunk builtin -> m (thunk builtin)
    evalFull ds x = evalOrRebuild accessOp go $ TensorOp1Args ds x

evalTensorOp2 ::
  forall expr thunk builtin a m.
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m, HasTensorExpr expr thunk builtin, Eq a) =>
  Accessor (expr builtin) (TensorOp2Args (thunk builtin)) ->
  Accessor (expr builtin) (Tensor a) ->
  (a -> a -> a) ->
  -- | Left unit
  Maybe a ->
  -- | Right unit
  Maybe a ->
  -- | Left zero
  Maybe a ->
  -- | Right zero
  Maybe a ->
  EvalSimple expr thunk TensorOp2Args builtin m
evalTensorOp2 accessOp accessLit op leftUnit rightUnit leftZero rightZero = go
  where
    go :: EvalSimple expr thunk TensorOp2Args builtin m
    go (TensorOp2Args vds vxs vys) = do
      fds <- force @expr vds
      fxs <- force @expr vxs
      fys <- force @expr vys
      case (fds, fxs, fys) of
        (_, getExpr accessLit -> Just xs, getExpr accessLit -> Just ys) -> do
          return $ Evaluated $ exprToThunk $ mkExpr accessLit $ zipWithTensor op xs ys
        (_, getExpr accessLit -> Just (ConstantTensor _ x), getExpr accessConstTensor -> Just ys) -> do
          newConstValue <- evalFull (exprToThunk IDimNil) (exprToThunk $ mkExpr accessLit $ ZeroDimTensor x) (constValue ys)
          return $ Evaluated $ exprToThunk $ mkExpr accessConstTensor $ ys {constValue = newConstValue}
        (_, getExpr accessConstTensor -> Just xs, getExpr accessLit -> Just (ConstantTensor _ y)) -> do
          newConstValue <- evalFull (exprToThunk IDimNil) (constValue xs) (exprToThunk $ mkExpr accessLit $ ZeroDimTensor y)
          return $ Evaluated $ exprToThunk $ mkExpr accessConstTensor $ xs {constValue = newConstValue}
        (_, getExpr accessConstTensor -> Just xs, getExpr accessConstTensor -> Just ys) -> do
          newConstValue <- evalFull (exprToThunk IDimNil) (constValue xs) (constValue ys)
          return $ Evaluated $ exprToThunk $ mkExpr accessConstTensor $ xs {constValue = newConstValue}
        -- Otherwise apply the operation to each of the elements. Unlike const tensors, we need to eval the elements
        -- as after being combined with constants, short-circuiting of operations may allow for further reduction.
        (IDimCons d ds, _, _) | Just t <- elementType fxs <|> elementType fys -> do
          maybeElements <- splitTensors accessLit d ds fxs fys
          case maybeElements of
            Nothing -> shortCircuit fxs fys
            Just (us, vs) -> do
              newElements <- zipWithM (evalFull ds) us vs
              return $ Evaluated $ exprToThunk $ mkExpr accessStackTensor $ StackTensorArgs t d ds newElements
        _ -> shortCircuit fxs fys

    shortCircuit :: expr builtin -> expr builtin -> m (BuiltinEvaluationResult thunk builtin)
    shortCircuit fxs fys = do
      maybeLeftConst <- getConstValue fxs
      maybeRightConst <- getConstValue fys
      if (isJust leftUnit && leftUnit == maybeLeftConst) || (isJust rightZero && rightZero == maybeRightConst)
        then return $ Evaluated $ exprToThunk fys
        else
          if (isJust rightUnit && rightUnit == maybeRightConst) || (isJust leftZero && leftZero == maybeLeftConst)
            then return $ Evaluated $ exprToThunk fxs
            else return Unevaluable

    evalFull :: thunk builtin -> thunk builtin -> thunk builtin -> m (thunk builtin)
    evalFull d x y = do
      result <- go $ TensorOp2Args d x y
      case result of
        Unevaluable -> return $ exprToThunk $ mkExpr accessOp $ TensorOp2Args d x y
        Evaluated res -> return res

    elementType :: expr builtin -> Maybe (thunk builtin)
    elementType = \case
      (getExpr accessStackTensor -> Just xs) -> Just $ stackType xs
      (getExpr accessConstTensor -> Just xs) -> Just $ constType xs
      _ -> Nothing

    getConstValue :: expr builtin -> m (Maybe a)
    getConstValue = \case
      (getExpr accessLit -> Just (ConstantTensor _ v)) -> return $ Just v
      (getExpr accessConstTensor -> Just constTensor) -> do
        forcedValue <- force $ constValue constTensor
        getConstValue forcedValue
      _ -> return Nothing

-- | Splits two tensors with dimensions `d :: ds` into their elements along the
-- outermost dimension. Succeeds if each is either a literal, a stack or a const tensor.
splitTensors ::
  forall expr thunk builtin a m.
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m, HasTensorExpr expr thunk builtin, Eq a) =>
  Accessor (expr builtin) (Tensor a) ->
  thunk builtin ->
  thunk builtin ->
  expr builtin ->
  expr builtin ->
  m (Maybe ([thunk builtin], [thunk builtin]))
splitTensors accessLit d ds xs ys = do
  maybeSize <- getDim d
  fds <- force @expr ds
  let split n = \case
        (getExpr accessLit -> Just t) -> Just $ exprToThunk . mkExpr accessLit <$> unstack t
        (getExpr accessStackTensor -> Just s) -> Just $ stackElements s
        (getExpr accessConstTensor -> Just c) -> Just $ replicate n $ case fds of
          IDimNil -> constValue c
          _ -> exprToThunk $ mkExpr accessConstTensor $ c {constDims = ds}
        _ -> Nothing
  return $ do
    n <- maybeSize
    (,) <$> split n xs <*> split n ys

-----------------------------------------------------------------------------
-- Reductions

evalReduceTensor ::
  forall expr thunk builtin a m.
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m, HasTensorExpr expr thunk builtin) =>
  Accessor (expr builtin) (TensorReductionArgs (thunk builtin)) ->
  Accessor (expr builtin) (Tensor a) ->
  Accessor (expr builtin) (TensorOp2Args (thunk builtin)) ->
  (a -> a -> a) ->
  a ->
  -- | Whether the operation is idempotent (i.e. `x op x = x`).
  Bool ->
  EvalSimple expr thunk TensorReductionArgs builtin m
evalReduceTensor accessReductionOp accessLit accessOp2 op2 unit isIdempotent = go
  where
    go :: EvalSimple expr thunk TensorReductionArgs builtin m
    go (TensorReductionArgs vds vxs) = do
      fds <- force @expr vds
      fxs <- force @expr vxs
      case (fds, fxs) of
        (IDimNil, _) ->
          return $ Evaluated $ exprToThunk fxs
        (_, getExpr accessLit -> Just xs) ->
          return $ Evaluated $ exprToThunk $ mkExpr accessLit $ foldTensor op2 unit xs
        (IDimCons _ ds, getExpr accessStackTensor -> Just xs) -> do
          case stackElements xs of
            [] -> return $ Evaluated $ exprToThunk $ mkExpr accessLit (ZeroDimTensor unit)
            v : vs -> do
              v' <- evalFull ds v
              Evaluated <$> foldM (foldFn ds) v' vs
        -- A constant tensor whose (scalar) element is not a literal, e.g. one
        -- arising from a quantifier over an index whose variable is unused.
        (_, getExpr accessConstTensor -> Just (ConstTensorArgs _ x cds)) -> do
          maybeDims <- getDims cds
          case maybeDims of
            Nothing -> return Unevaluable
            Just dims
              | product dims == 0 -> return $ Evaluated $ exprToThunk $ mkExpr accessLit (ZeroDimTensor unit)
              | isIdempotent -> return $ Evaluated x
              | otherwise -> do
                  let scalarDims = exprToThunk IDimNil
                  return $ Evaluated $ foldl1 (evalBop scalarDims) (replicate (product dims) x)
        _ ->
          return Unevaluable

    evalFull :: thunk builtin -> thunk builtin -> m (thunk builtin)
    evalFull ds xs = evalOrRebuild accessReductionOp go (TensorReductionArgs ds xs)

    evalBop :: thunk builtin -> thunk builtin -> thunk builtin -> thunk builtin
    evalBop ds xs ys = exprToThunk $ mkExpr accessOp2 (TensorOp2Args ds xs ys)

    foldFn :: thunk builtin -> thunk builtin -> thunk builtin -> m (thunk builtin)
    -- The results of reducing the elements are scalars, regardless of the elements' dimensions.
    foldFn ds r y = evalBop (exprToThunk IDimNil) r <$> evalFull ds y

-----------------------------------------------------------------------------
-- Transpose

evalTransposeTensor ::
  forall m expr thunk builtin.
  (MonadNormBuiltin m, NormalisableExpr expr thunk builtin m, HasTensorLiterals expr builtin, BuiltinHasNatLiterals builtin, BuiltinHasNatType builtin, HasTensorExpr expr thunk builtin) =>
  EvalSimple expr thunk TransposeTensorArgs builtin m
evalTransposeTensor (TransposeTensorArgs tElem inputDims tensor) = do
  ftensor <- force tensor
  case goLiteral ftensor tensorLiterals <|> goConst ftensor of
    Just result -> return $ Evaluated $ exprToThunk result
    Nothing -> do
      maybeResult <- goStack ftensor
      case maybeResult of
        Just result -> return $ Evaluated result
        Nothing -> return Unevaluable
  where
    goLiteral :: expr builtin -> [TensorLiteralAccessor expr builtin] -> Maybe (expr builtin)
    goLiteral _ [] = Nothing
    goLiteral ft (Wrapper Access {getExpr = getLit, mkExpr = mkLit} : rest) =
      (mkLit . first Tensor.transposeTensor <$> getLit ft) <|> goLiteral ft rest

    goConst :: expr builtin -> Maybe (expr builtin)
    goConst ft = do
      ConstTensorArgs t v _ <- getExpr accessConstTensor ft
      let rds = exprToThunk $ mkExpr accessReverseList $ ReverseListArgs (exprToThunk INatType) inputDims
      pure $ mkExpr accessConstTensor (ConstTensorArgs t v rds)

    goStack :: expr builtin -> m (Maybe (thunk builtin))
    goStack forcedTensor = do
      maybeShape <- getDims inputDims
      case maybeShape of
        Just shape -> do
          maybeLeaves <- gatherStack shape forcedTensor
          case maybeLeaves of
            Just leaves -> return $ Just $ foldMapTensorLike id mkStack (reverse shape) (permuteFlat shape leaves)
            Nothing -> return Nothing
        Nothing -> return Nothing
      where
        gatherStack :: TensorShape -> expr builtin -> m (Maybe [thunk builtin])
        gatherStack [] v = return $ Just [exprToThunk v]
        gatherStack (d : ds) v = case getExpr accessStackTensor v of
          Nothing -> return Nothing
          Just (StackTensorArgs _ _ _ rows) ->
            if length rows /= d
              then return Nothing
              else do
                forcedRows <- traverse (force @expr) rows
                subs <- traverse (gatherStack ds) forcedRows
                return $ fmap concat (sequence subs)

        permuteFlat :: TensorShape -> [thunk builtin] -> [thunk builtin]
        permuteFlat shape leaves = do
          let values = Vector.fromList leaves
          [values Vector.! flattenIndices shape (reverse revIs) | revIs <- allMultiIndices (reverse shape)]

        mkStack :: TensorShape -> [thunk builtin] -> thunk builtin
        mkStack ds elems =
          exprToThunk $
            mkExpr
              accessStackTensor
              ( StackTensorArgs
                  tElem
                  (exprToThunk (INatLiteral (length elems)))
                  (exprToThunk (mkDims ds))
                  elems
              )

-----------------------------------------------------------------------------
-- At

evalAtTensor ::
  forall expr thunk builtin m.
  (MonadNormBuiltin m, HasTensorLiterals expr builtin, BuiltinHasListLiterals builtin, BuiltinHasIndexLiterals builtin, BuiltinHasNatType builtin, HasTensorExpr expr thunk builtin) =>
  EvalSimple expr thunk AtTensorArgs builtin m
evalAtTensor (AtTensorArgs _t _d ds tensor index) = do
  fTensor <- force @expr tensor
  case fTensor of
    (getExpr accessConstTensor -> Just constArgs) -> return $ Evaluated $ exprToThunk $ mkExpr accessConstTensor $ constArgs {constDims = ds}
    (getExpr accessStackTensor -> Just stackArgs) -> do
      fIndex <- force @expr index
      case fIndex of
        IIndexLiteral i _ -> return $ Evaluated $ stackElements stackArgs !! i
        _ -> return Unevaluable
    _ -> goLiterals fTensor tensorLiterals
  where
    goLiterals :: expr builtin -> [TensorLiteralAccessor expr builtin] -> m (BuiltinEvaluationResult thunk builtin)
    goLiterals fTensor literals = case literals of
      Wrapper Access {..} : remainingLiterals -> case getExpr fTensor of
        Nothing -> goLiterals fTensor remainingLiterals
        Just (ConstantTensor (_dim : dims) c, args) -> return $ Evaluated $ exprToThunk $ mkExpr (ConstantTensor dims c, args)
        Just (xs, args) -> do
          fIndex <- force @expr index
          case fIndex of
            IIndexLiteral ci _ -> return $ Evaluated $ exprToThunk $ mkExpr (xs `at` ci, args)
            _ -> return Unevaluable
      [] -> return Unevaluable

-----------------------------------------------------------------------------
-- Foreach

evalForeachTensor ::
  forall m expr thunk builtin.
  (MonadLogger m, NormalisableExpr expr thunk builtin m, HasTensorLiterals expr builtin, HasTensorExpr expr thunk builtin, BuiltinHasNatLiterals builtin, BuiltinHasIndexLiterals builtin, BuiltinHasForeach builtin) =>
  EvalSimple expr thunk ForeachTensorArgs builtin m
evalForeachTensor (ForeachTensorArgs t d ds f) = do
  d' <- force @expr d
  case d' of
    INatLiteral n -> do
      xs <- traverse (\i -> exprToThunk <$> forceApp f [explicit (exprToThunk $ IIndexLiteral i d)]) [0 .. (n - 1 :: Int)]
      let stackArgs = StackTensorArgs t d ds xs
      return $ Evaluated $ exprToThunk $ mkExpr accessStackTensor stackArgs
    _ -> return Unevaluable

-----------------------------------------------------------------------------
-- Map

-- | Applies the function to the elements of a tensor. A tensor of rank zero
-- is its own only element, and otherwise the map is turned into a `foreach`
-- over the outermost dimension of maps over the elements along it, i.e.
-- `mapTensor f xs` becomes `foreach i . mapTensor f (xs ! i)`. That way the
-- map is evaluated, simplified and unblocked in the same way as `foreach`,
-- and so needs only the shape of the list of dimensions to be known.
evalMapTensor ::
  forall meta builtin m.
  ( MonadLogger m,
    NormalisableExpr (GenericForcedValue meta) (GenericThunk meta) builtin m,
    HasTensorExpr (GenericForcedValue meta) (GenericThunk meta) builtin,
    BuiltinHasIndexType builtin,
    BuiltinHasTensorType builtin,
    BuiltinHasForeach builtin
  ) =>
  MapTensorArgs (GenericThunk meta builtin) ->
  m (BuiltinEvaluationResult (GenericThunk meta) builtin)
evalMapTensor (MapTensorArgs a b ds f xs) = do
  fds <- force @(GenericForcedValue meta) ds
  case fds of
    IDimNil -> Evaluated . Forced <$> forceApp f [explicit xs]
    IDimCons d ds' -> do
      -- The body of the `foreach` refers to the arguments through the
      -- environment of its closure, in which the index is variable 0.
      let env = BoundEnv [(mkExplicitBinder () Nothing, arg) | arg <- [xs, f, ds', d, b, a]]
      let var i = BoundVar mempty (Ix i)
      let (vxs, vf, vds, vd, vb, va) = (var 1, var 2, var 3, var 4, var 5, var 6)
      let element = mkExpr accessAtTensor $ AtTensorArgs va vd vds vxs (var 0)
      let body = mkExpr accessMapTensor $ MapTensorArgs va vb vds vf element
      let binder = mkExplicitBinder (Forced $ ITensorType (Forced (IIndexType d)) (Forced IDimNil)) (Just (mempty, "i"))
      let fn = mkExpr accessForcedLamC (binder, Closure env body)
      return $ Evaluated $ Forced $ mkExpr accessForeachTensor $ ForeachTensorArgs b d ds' fn
    _ -> return Unevaluable

-----------------------------------------------------------------------------
-- Quantification over tensors of finite types

-- | One step of the expansion of `QuantifyFiniteTensor`, given the other
-- arguments of the quantifier: the type of the elements `t`, their number
-- `n`, the conversion `fromIndex` from their indices and the predicate `f`.
-- A quantifier over a single value, i.e. a tensor of rank zero, is the
-- reduction of a `foreach` over its index, e.g. `forall (x : t) . f x`
-- becomes `reduceAnd (foreach i . f (fromIndex i))`. A quantifier over
-- tensors whose outermost dimension is a literal `d` becomes `d` quantifiers
-- over their rows, which have the remaining dimensions, e.g.
-- `forall (xs : Tensor t [2, 3]) . f xs` becomes
-- `forall (x0 : Tensor t [3]) . forall (x1 : Tensor t [3]) . f [x0, x1]`.
--
-- TODO: Got to come up with a better place for this...
quantifyFiniteTensorStep ::
  forall builtin.
  (HasStandardBuiltins builtin) =>
  Quantifier ->
  -- | The outermost dimension and the remaining dimensions, if the rank is
  -- not zero.
  Maybe (Int, DSLExpr builtin) ->
  DSLExpr builtin ->
  DSLExpr builtin ->
  DSLExpr builtin ->
  DSLExpr builtin ->
  DSLExpr builtin
quantifyFiniteTensorStep q outerDim t n fromIndex f = case outerDim of
  Nothing -> do
    let predicate = explLam "i" (tIndexTensor n dimNil) $ \i -> f @@ [fromIndex @@ [i]]
    reduce (dimCons n dimNil) (foreachTensor tBool n dimNil predicate)
  Just (rows, rowDims) -> quantifyRows rows rowDims [] rows
  where
    reduce :: DSLExpr builtin -> DSLExpr builtin -> DSLExpr builtin
    reduce = case q of
      Forall -> reduceAndTensor
      Exists -> reduceOrTensor

    -- Quantifies over the given number of remaining rows, given the
    -- preceding rows, most recent first.
    quantifyRows :: Int -> DSLExpr builtin -> [DSLExpr builtin] -> Int -> DSLExpr builtin
    quantifyRows rows rowDims xs remaining
      | remaining == 0 = f @@ [stackRows rows rowDims (reverse xs)]
      | otherwise = do
          let predicate = explLam "x" (tTensor t rowDims) $ \x -> quantifyRows rows rowDims (x : xs) (remaining - 1)
          quantifyFiniteTensor q t n rowDims fromIndex predicate

    stackRows :: Int -> DSLExpr builtin -> [DSLExpr builtin] -> DSLExpr builtin
    stackRows rows rowDims xs = case NonEmpty.nonEmpty xs of
      Just ys -> stackTensor t (natLit rows) rowDims ys
      Nothing -> builtinFunction StackTensor @@@ [t, natLit rows, rowDims]

-- | Takes one step of the expansion of a quantifier over the tensors of a
-- finite type once their outermost dimension is known (see
-- `quantifyFiniteTensorStep`).
evalQuantifyFiniteTensor ::
  forall meta builtin m.
  ( MonadLogger m,
    NormalisableExpr (GenericForcedValue meta) (GenericThunk meta) builtin m,
    HasNatType (GenericForcedValue meta) (GenericThunk meta) builtin,
    HasNatExpr (GenericForcedValue meta) (GenericThunk meta) builtin,
    HasListExpr (GenericForcedValue meta) (GenericThunk meta) builtin,
    HasStandardBuiltins builtin
  ) =>
  Quantifier ->
  QuantifyFiniteTensorArgs (GenericThunk meta builtin) ->
  m (BuiltinEvaluationResult (GenericThunk meta) builtin)
evalQuantifyFiniteTensor q (QuantifyFiniteTensorArgs t n ds fromIndex f) = do
  forcedDims <- force @(GenericForcedValue meta) ds
  case forcedDims of
    IDimNil -> return $ expand [] Nothing
    IDimCons d rowDims -> do
      maybeRows <- getDim @(GenericForcedValue meta) d
      return $ maybe Unevaluable (expand [rowDims] . Just) maybeRows
    _ -> return Unevaluable
  where
    -- The step is evaluated in an environment of the other arguments, which
    -- it refers to by the levels of their variables.
    expand :: [GenericThunk meta builtin] -> Maybe Int -> BuiltinEvaluationResult (GenericThunk meta) builtin
    expand rowDims maybeRows = do
      let args = [t, n, fromIndex, f] <> rowDims
      let env = BoundEnv [(mkExplicitBinder () Nothing, arg) | arg <- reverse args]
      let outerDim = (,boundVar 4) <$> maybeRows
      let step = quantifyFiniteTensorStep q outerDim (boundVar 0) (boundVar 1) (boundVar 2) (boundVar 3)
      Evaluated $ Unforced env (fromDSLAt mempty (Lv (length args)) step)

-----------------------------------------------------------------------------
-- Stack

evalStackTensor ::
  (MonadNormBuiltin m, HasTensorLiterals expr builtin, BuiltinHasNatLiterals builtin, HasTensorExpr expr thunk builtin) =>
  EvalSimple expr thunk StackTensorArgs builtin m
evalStackTensor = evalStackTensorWithPrimitives tensorLiterals

evalStackTensorWithPrimitives ::
  forall m expr thunk builtin.
  (MonadNormBuiltin m, BuiltinHasNatLiterals builtin, HasTensorExpr expr thunk builtin) =>
  [TensorLiteralAccessor expr builtin] ->
  EvalSimple expr thunk StackTensorArgs builtin m
evalStackTensorWithPrimitives tensorLits (StackTensorArgs _t d ds xs) = do
  fd <- force @expr d
  fds <- getDims ds
  -- If we know that all the tensors being stacked are concrete tensors, then
  -- we must know the dimensions as well.
  maybeResult <- case (fd, fds) of
    (INatLiteral n, Just ns) | length xs == n -> do
      fxs <- traverse force xs
      sequence $ go ns fxs tensorLits
    _ -> return Nothing
  case maybeResult of
    Nothing -> return Unevaluable
    Just result -> return result
  where
    go :: TensorShape -> [expr builtin] -> [TensorLiteralAccessor expr builtin] -> Maybe (m (BuiltinEvaluationResult thunk builtin))
    go elemDims elements = \case
      Wrapper Access {..} : prims ->
        case traverse getExpr elements of
          -- The arguments of the elements are all equal, so those of the
          -- first are those of the result.
          Just xss@((_, args) : _) -> Just $ return $ Evaluated $ exprToThunk $ mkExpr (stack elemDims (map fst xss), args)
          -- An empty stack has no elements to take the arguments from.
          _ -> go elemDims elements prims
      [] -> Nothing

-----------------------------------------------------------------------------
-- Const

type EvalConstTensorConstraints expr thunk builtin m =
  ( MonadNormBuiltin m,
    NormalisableExpr expr thunk builtin m,
    HasTensorLiterals expr builtin,
    BuiltinHasNatLiterals builtin,
    HasTensorExpr expr thunk builtin
  )

evalConstTensor ::
  forall expr thunk builtin m.
  ( EvalConstTensorConstraints expr thunk builtin m
  ) =>
  EvalSimple expr thunk ConstTensorArgs builtin m
evalConstTensor (ConstTensorArgs _t xs ds) = do
  fxs <- force xs
  maybeDims <- getDims ds
  case maybeDims of
    Nothing -> return Unevaluable
    Just [] -> return $ Evaluated xs
    Just dims -> case go dims fxs tensorLiterals of
      Just result -> return $ Evaluated $ exprToThunk result
      _ -> return Unevaluable
  where
    go :: [Int] -> expr builtin -> [TensorLiteralAccessor expr builtin] -> Maybe (expr builtin)
    go dims fxs = \case
      [] -> Nothing
      Wrapper Access {..} : prims -> case getExpr fxs of
        Just (t, args) -> case t of
          ZeroDimTensor v -> Just $ mkExpr (ConstantTensor dims v, args)
          _ -> developerError "Non-zero dimensional tensor argument for ConstTensor"
        Nothing -> go dims fxs prims

evalOrRebuildConst ::
  (EvalConstTensorConstraints expr thunk builtin m) =>
  ConstTensorArgs (thunk builtin) ->
  m (thunk builtin)
evalOrRebuildConst = evalOrRebuild accessConstTensor evalConstTensor

-----------------------------------------------------------------------------
-- Where

evalWhereTensor ::
  forall expr thunk builtin m.
  (MonadNormBuiltin m, HasTensorLiterals expr builtin, BuiltinHasListLiterals builtin, BuiltinHasIndexLiterals builtin, BuiltinHasNatType builtin, HasTensorExpr expr thunk builtin) =>
  EvalSimple expr thunk WhereTensorArgs builtin m
evalWhereTensor (WhereTensorArgs _dims _input _condition _index) = do
  developerError "evalWhereTensor not yet implemented"
