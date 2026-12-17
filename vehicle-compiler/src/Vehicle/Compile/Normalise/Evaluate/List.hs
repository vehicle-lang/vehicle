module Vehicle.Compile.Normalise.Evaluate.List where

import Vehicle.Compile.Normalise.Core
import Vehicle.Compile.Normalise.Evaluate.Core
import Vehicle.Compile.Prelude
import Vehicle.Data.Builtin.Interface
import Vehicle.Data.Builtin.Interface.Print (PrintableBuiltin)
import Vehicle.Data.Code.Interface

-----------------------------------------------------------------------------
-- List

evalMapList ::
  forall expr thunk builtin m.
  (MonadLogger m, HasBuiltinConstructor expr thunk, NormalisableExpr expr thunk builtin m, BuiltinHasListLiterals builtin) =>
  EvalSimple expr thunk MapListArgs builtin m
evalMapList (MapListArgs t1 t2 f xs) = do
  fxs <- force xs
  case fxs of
    INil _ -> return $ Evaluated $ exprToThunk $ INil t2
    ICons _ v vs -> do
      v' <- exprToThunk <$> forceApp f [explicit v]
      let vs' = exprToThunk $ mkExpr accessMapList (MapListArgs t1 t2 f vs)
      return $ Evaluated $ exprToThunk $ ICons t2 v' vs'
    _ -> return Unevaluable

evalFoldList ::
  forall m expr thunk builtin.
  (MonadLogger m, HasBuiltinConstructor expr thunk, NormalisableExpr expr thunk builtin m, BuiltinHasListLiterals builtin) =>
  EvalSimple expr thunk FoldListArgs builtin m
evalFoldList (FoldListArgs a b f e xs) = do
  fxs <- force xs
  case fxs of
    INil _ -> return $ Evaluated e
    ICons _ v vs -> do
      let r = exprToThunk $ mkExpr accessFoldList (FoldListArgs a b f e vs)
      Evaluated . exprToThunk <$> forceApp f [explicit v, explicit r]
    _ -> return Unevaluable

evalReverseList ::
  forall m expr thunk builtin.
  (MonadNormBuiltin m, PrintableBuiltin builtin, BuiltinHasListLiterals builtin, NormalisableExpr expr thunk builtin m) =>
  EvalSimple expr thunk ReverseListArgs builtin m
evalReverseList (ReverseListArgs t xs) = go xs (exprToThunk (INil t))
  where
    go :: thunk builtin -> thunk builtin -> m (BuiltinEvaluationResult thunk builtin)
    go curr acc = do
      fcurr <- force curr
      case fcurr of
        INil _ -> return $ Evaluated acc
        ICons _ v vs -> go vs (exprToThunk (ICons t v acc))
        _ -> return Unevaluable

type EvalAppendListConstraints expr thunk builtin m =
  ( MonadNormBuiltin m,
    PrintableBuiltin builtin,
    BuiltinHasListLiterals builtin,
    NormalisableExpr expr thunk builtin m
  )

evalAppendList ::
  (EvalAppendListConstraints expr thunk builtin m) =>
  EvalSimple expr thunk AppendListArgs builtin m
evalAppendList (AppendListArgs t xs ys) = do
  fxs <- force xs
  fys <- force ys
  case (fxs, fys) of
    (_, INil _) -> return $ Evaluated $ exprToThunk fxs
    (INil _, _) -> return $ Evaluated $ exprToThunk fys
    (ICons _ x xs', _) -> do
      recAppend <- evalOrRebuildAppendList $ AppendListArgs t xs' ys
      return $ Evaluated $ exprToThunk $ ICons t x recAppend
    _ -> return Unevaluable

evalOrRebuildAppendList ::
  (EvalAppendListConstraints expr thunk builtin m) =>
  AppendListArgs (thunk builtin) ->
  m (thunk builtin)
evalOrRebuildAppendList = evalOrRebuild accessAppendList evalAppendList
