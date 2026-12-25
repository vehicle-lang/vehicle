module Vehicle.Compile.Erase.Irrelevance
  ( eraseIrrelevantCode,
  )
where

import Control.Monad.Reader (MonadReader (..), ReaderT (..))
import Data.List.NonEmpty qualified as NonEmpty (toList)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal)
import Vehicle.Data.Builtin.Interface.Print

-- | Removes all irrelevant code from the program/expression.
eraseIrrelevantCode ::
  (MonadLogger m, PrintableBuiltin builtin) =>
  (Type builtin -> Bool, Expr builtin -> Bool) ->
  Prog builtin ->
  m (Prog builtin)
eraseIrrelevantCode filters prog = do
  logCompilerSection2 MinDetail "removal of irrelevant code" $ do
    result <- runReaderT (remove prog) filters
    logDebug MidDetail $ "Result:" <> lineIndent (prettyExternal result)
    return result

-------------------------------------------------------------------------------
-- Remove polarity and linearity annotations

type MonadRemove builtin m =
  ( MonadReader (Type builtin -> Bool, Expr builtin -> Bool) m,
    MonadLogger m,
    PrintableBuiltin builtin
  )

class EraseIrrelevantCode builtin m a where
  remove :: (MonadRemove builtin m) => a -> m a

instance EraseIrrelevantCode builtin m (Prog builtin) where
  remove = traverseDecls remove

instance EraseIrrelevantCode builtin m (Decl builtin) where
  remove = \case
    DefRecord info -> do
      (parameters, removeInBody) <- removeFromTelescope (defRecordParameters info)
      fields <- traverseRecordFields removeInBody (defRecordFields info)
      return $ DefRecord info {defRecordParameters = parameters, defRecordFields = fields}
    DefNetwork info -> do
      (parameters, removeInBody) <- removeFromTelescope (defNetworkTypeParameters info)
      inputs <- traverse (traverse removeInBody) (defNetworkInputs info)
      output <- traverse removeInBody (defNetworkOutput info)
      return $ DefNetwork info {defNetworkTypeParameters = parameters, defNetworkInputs = inputs, defNetworkOutput = output}
    DefPostulate info -> DefPostulate <$> traverse remove info
    DefDataset info -> DefDataset <$> traverse remove info
    DefParameter info -> DefParameter <$> traverse remove info
    DefFunction info -> DefFunction <$> traverse remove info
    DefEnum info -> return $ DefEnum info

-- | Removes the irrelevant binders (and any other irrelevant code) from a
-- telescope. Also returns the function that removes the irrelevant code from an
-- expression beneath the telescope, which substitutes the removed binders away.
removeFromTelescope ::
  (MonadRemove builtin m) =>
  Telescope builtin ->
  m (Telescope builtin, Expr builtin -> m (Expr builtin))
removeFromTelescope = \case
  [] -> return ([], remove)
  binder : binders -> do
    removeBinder <- isRemoved binder
    if removeBinder
      then do
        let (binders', substInBody) = substTelescope arbitraryExpr binders
        (binders'', removeInBody) <- removeFromTelescope binders'
        return (binders'', removeInBody . substInBody)
      else do
        binder' <- remove binder
        (binders', removeInBody) <- removeFromTelescope binders
        return (binder' : binders', removeInBody)

isRemoved :: (MonadRemove builtin m) => Binder builtin -> m Bool
isRemoved binder = do
  (typeFilter, _) <- ask
  return $ isIrrelevant binder && typeFilter (typeOf binder)

instance EraseIrrelevantCode builtin m (Expr builtin) where
  remove expr = do
    -- showRemoveEntry expr
    result <- case expr of
      App fun args -> do
        normAppList <$> remove fun <*> removeArgs (NonEmpty.toList args)
      Pi p binder res -> do
        removeBinder <- isRemoved binder
        if removeBinder
          then remove $ arbitraryExpr `substDBInto` res
          else Pi p <$> remove binder <*> remove res
      Lam p binder body -> do
        removeBinder <- isRemoved binder
        if removeBinder
          then remove $ arbitraryExpr `substDBInto` body
          else Lam p <$> remove binder <*> remove body
      Let p bound binder body -> Let p <$> remove bound <*> remove binder <*> remove body
      Record p recordType fields -> Record p <$> remove recordType <*> traverseRecordFields remove fields
      RecordProj p recordType record field -> RecordProj p <$> remove recordType <*> remove record <*> pure field
      Universe {} -> return expr
      FreeVar {} -> return expr
      BoundVar {} -> return expr
      Builtin {} -> return expr

    -- showRemoveExit result
    return result

instance (EraseIrrelevantCode builtin m (Expr builtin)) => EraseIrrelevantCode builtin m (Arg builtin) where
  remove = traverse remove

instance (EraseIrrelevantCode builtin m (Expr builtin)) => EraseIrrelevantCode builtin m (Binder builtin) where
  remove = traverse remove

removeArgs ::
  (MonadRemove builtin m, EraseIrrelevantCode builtin m (Expr builtin)) =>
  [Arg builtin] ->
  m [Arg builtin]
removeArgs args = do
  (_, argFilter) <- ask
  traverse remove $ filter (\a -> isRelevant a || keepArg argFilter a) args

keepArg :: (Expr builtin -> Bool) -> Arg builtin -> Bool
keepArg argFilter arg = case argExpr arg of
  BoundVar _ (-1) -> False
  expr -> not (argFilter expr)

arbitraryExpr :: Expr builtin
arbitraryExpr = BoundVar mempty (-1)

{-
--------------------------------------------------------------------------------
-- Debug functions

showRemoveEntry :: (MonadRemove m) => Expr builtin -> m ()
showRemoveEntry _e = do
  -- logDebug MaxDetail ("remove-entry" <+> prettyVerbose e)
  incrCallDepth

showRemoveExit :: (MonadRemove m) => Expr builtin -> m ()
showRemoveExit _e = do
  -- logDebug MaxDetail ("remove-exit " <+> prettyVerbose e)
  decrCallDepth
-}
