module Vehicle.Compile.Scope.Generalise
  ( generaliseType,
  )
where

import Control.Monad (foldM, void, when)
import Control.Monad.Reader (MonadReader)
import Control.Monad.Writer.Strict (MonadWriter (..), execWriterT)
import Data.Foldable (traverse_)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Vehicle.Compile.Prelude
import Vehicle.Compile.Scope.Core
import Vehicle.Data.AST.Expr.Desugared qualified as S

--------------------------------------------------------------------------------
-- Expr generalisation

type GeneralisableVariable = (Provenance, Name)

type MonadGeneralise builtin m =
  ( MonadLogger m,
    MonadReader (LocalCtx builtin) m
  )

generaliseType :: (MonadGeneralise builtin m) => S.Expr builtin -> m (S.Expr builtin)
generaliseType expr = do
  candidates <- execWriterT (findGeneralisableVariables expr)
  generaliseOverVariables (reverse candidates) expr

findGeneralisableVariables :: (MonadGeneralise builtin m, MonadWriter [GeneralisableVariable] m) => S.Expr builtin -> m ()
findGeneralisableVariables = \case
  S.Var p v -> registerVar p v
  S.Universe {} -> return ()
  S.Hole {} -> return ()
  S.Builtin {} -> return ()
  S.App fun args -> do
    findGeneralisableVariables fun
    traverse_ (traverse_ findGeneralisableVariables) args
  S.Pi _ binder res ->
    findGeneralisableVariablesBinder binder $ findGeneralisableVariables res
  S.Lam _ binder body -> do
    findGeneralisableVariablesBinder binder $ findGeneralisableVariables body
  S.Let _ bound binder body -> do
    findGeneralisableVariables bound
    findGeneralisableVariablesBinder binder $ findGeneralisableVariables body
  S.Record _ fields -> do
    void $ traverseRecordFields findGeneralisableVariables fields
  S.RecordAcc _ record _field -> do
    findGeneralisableVariables record

findGeneralisableVariablesBinder :: (MonadGeneralise builtin m, MonadWriter [GeneralisableVariable] m) => S.Binder builtin -> m () -> m ()
findGeneralisableVariablesBinder binder update = do
  traverse_ findGeneralisableVariables binder
  addBinder binder update

registerVar :: (MonadGeneralise builtin m, MonadWriter [GeneralisableVariable] m) => Provenance -> Name -> m ()
registerVar p symbol = do
  maybeVar <- lookupMaybeVariable symbol
  when (isNothing maybeVar && nameStartsWithLowerCase symbol) $
    tell [(p, symbol)]

generaliseOverVariables ::
  (MonadLogger m) =>
  [GeneralisableVariable] ->
  S.Expr builtin ->
  m (S.Expr builtin)
generaliseOverVariables vars e = fst <$> foldM generaliseOverVariable (e, mempty) vars

generaliseOverVariable ::
  (MonadLogger m) =>
  (S.Expr builtin, Set Name) ->
  GeneralisableVariable ->
  m (S.Expr builtin, Set Name)
generaliseOverVariable (expr, seenNames) (p, name)
  | name `Set.member` seenNames = return (expr, seenNames)
  | otherwise = do
      logDebug MaxDetail $
        "Generalising over unbound variable" <+> quotePretty name
      let binderType = S.mkHole p ("typeOf[" <> name <> "]")
      let binderDisplayForm = BinderDisplayForm (OnlyName name p) True
      let binder = Binder binderDisplayForm (Implicit True) Relevant binderType
      let newExpr = S.Pi p binder expr
      return (newExpr, Set.insert name seenNames)
