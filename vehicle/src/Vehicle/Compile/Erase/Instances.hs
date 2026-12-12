module Vehicle.Compile.Erase.Instances
  ( eraseInstancesAndCasts,
    eraseStdlibInstanceOps,
  )
where

import Control.Monad.Trans (lift)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Vehicle.Compile.Normalise.Core qualified as Forced
import Vehicle.Compile.Normalise.Force (findInstanceArg)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal)
import Vehicle.Data.Builtin.Interface (BuiltinHasListLiterals)
import Vehicle.Data.Variable.Free.Context (FreeContextT, MonadFreeContext (..), addDeclToContext, runFreshFreeContextT)
import Vehicle.Libraries.Stdlib (stdlibInstanceOps)

-- | Replaces every type-class operation and method of the standard library's
-- type-classes with the implementation from its instance argument, and
-- replaces every cast with the result of the cast.
eraseInstancesAndCasts ::
  forall m builtin.
  (MonadLogger m, Forced.NormalisableBuiltin builtin, BuiltinHasListLiterals builtin, Show builtin) =>
  Prog builtin ->
  m (Prog builtin)
eraseInstancesAndCasts (Main decls) =
  logCompilerSection2 MidDetail "resolution of instance arguments and casts" $ do
    resolvedDecls <- runFreshFreeContextT (Proxy @builtin) (resolveDecls decls)
    let prog' = Main resolvedDecls
    logDebug MidDetail $ "Result:" <> lineIndent (prettyExternal prog')
    return prog'
  where
    -- Declarations are processed in dependency order, and each resolved
    -- declaration is added to the free context so that references to
    -- instance declarations in later declarations can be unfolded.
    resolveDecls :: [Decl builtin] -> FreeContextT builtin m [Decl builtin]
    resolveDecls = \case
      [] -> return []
      decl : ds -> do
        decl1 <- lift $ traverse (traverseBuiltinsM removeBuiltinInstances) decl
        decl2 <- lift $ traverse (traverseBuiltinsM removeCasts) decl1
        decl3 <- traverse eraseStdlibInstanceOps decl2
        ds' <- addDeclToContext decl3 $ resolveDecls ds
        return (decl3 : ds')

    removeBuiltinInstances :: BuiltinUpdate m builtin builtin
    removeBuiltinInstances p b args
      | Forced.isTypeClassOp b = do
          (inst, remainingArgs) <- findInstanceArg b args
          -- Replace the provenance of the final solution with the provenance of where the
          -- constraint was generated. This is needed to get the information to propagate
          -- properly for the polarity and linearity types, otherwise the provenance ends
          -- up empty as the candidates are constructed independently.
          let newInst = replaceProvenance p inst
          let result = substArgs newInst remainingArgs
          return result
      | otherwise = case Forced.isCast p b of
          Just f -> f args
          Nothing -> return $ normAppList (Builtin p b) args

    removeCasts :: BuiltinUpdate m builtin builtin
    removeCasts p b args = case Forced.isCast p b of
      Just f -> f args
      Nothing -> return $ normAppList (Builtin p b) args

-- | Replaces every application of an operation of a standard library
-- type-class to a solved instance argument with the
-- corresponding method of the instance, and then reduces any projections out of
-- instances. The instances must be in the free context.
eraseStdlibInstanceOps ::
  forall builtin m.
  (MonadLogger m, MonadFreeContext builtin m, Show builtin) =>
  Expr builtin ->
  m (Expr builtin)
eraseStdlibInstanceOps expr =
  traverseFreeVarsM (\_b r -> r) removeExternalInstances expr >>= removeInstanceProjections
  where
    removeExternalInstances :: FreeVarUpdate m builtin
    removeExternalInstances recGo p ident args
      | Set.member ident stdlibInstanceOps = do
          args' <- traverseArgs recGo args
          (inst, remainingArgs) <- findInstanceArg ident args'
          unfoldedInst <- unfoldInstance inst
          case unfoldedInst of
            Record _ _ fields -> do
              let solution = lookupRecordField fields (FieldName p (nameOf ident))
              -- Replace the provenance of the final solution with the provenance of where the
              -- constraint was generated. This is needed to get the information to propagate
              -- properly for the polarity and linearity types, otherwise the provenance ends
              -- up empty as the candidates are constructed independently.
              let newSolution = replaceProvenance p solution
              -- Beta-reduce the solution, as otherwise methods of generated instances
              -- (e.g. record comparisons) leave lambda redexes that the type subsystems
              -- cannot infer the type of.
              let finalValue = substArgs newSolution remainingArgs
              return finalValue
            -- The instance is a variable (e.g. in the definition of a derived
            -- builtin that is generic over the instance, such as `forallFinite`),
            -- and so the application cannot be reduced until it is unfolded.
            BoundVar {} -> return $ normAppList (FreeVar p ident) args'
            _ -> developerError "Malformed standard instance argument"
      | otherwise = do
          args' <- traverseArgs recGo args
          return $ normAppList (FreeVar p ident) args'

-- | Reduces projections out of instance declarations, e.g. `inst.leTC x y`.
-- These arise when an instance that is parameterised by other instances (e.g.
-- the generated comparison instances for records) is inlined, as its body
-- projects the methods out of its instance arguments.
removeInstanceProjections ::
  forall builtin m.
  (MonadFreeContext builtin m) =>
  Expr builtin ->
  m (Expr builtin)
removeInstanceProjections = go
  where
    go :: Expr builtin -> m (Expr builtin)
    go expr = case expr of
      RecordProj p t r field -> do
        t' <- go t
        r' <- go r
        reduceProjection p t' r' field []
      App (RecordProj p t r field) args -> do
        t' <- go t
        r' <- go r
        args' <- traverse (traverse go) args
        reduceProjection p t' r' field (NonEmpty.toList args')
      App fun args -> App <$> go fun <*> traverse (traverse go) args
      Pi p binder res -> Pi p <$> traverse go binder <*> go res
      Lam p binder body -> Lam p <$> traverse go binder <*> go body
      Let p bound binder body -> Let p <$> go bound <*> traverse go binder <*> go body
      Record p t fs -> Record p <$> go t <*> traverseRecordFields go fs
      BoundVar {} -> return expr
      FreeVar {} -> return expr
      Universe {} -> return expr
      Meta {} -> return expr
      Hole {} -> return expr
      Builtin {} -> return expr

    reduceProjection p t r field args = do
      let unreduced = normAppList (RecordProj p t r field) args
      isInstanceRef <- isInstanceReference r
      if not isInstanceRef
        then return unreduced
        else do
          unfoldedInst <- unfoldInstance r
          case unfoldedInst of
            Record _ _ fields -> do
              let solution = replaceProvenance p (lookupRecordField fields field)
              return $ substArgs solution args
            _ -> return unreduced

    isInstanceReference :: Expr builtin -> m Bool
    isInstanceReference e = case toHead e of
      (FreeVar _ ident, _) -> do
        -- Not every free variable is guaranteed to be in the context
        -- (e.g. in the loss backend), so we can't use `getDeclEntry` here.
        freeCtx <- getFreeCtx (Proxy @builtin)
        return $ maybe False isInstanceDecl (lookupInFreeCtxMaybe ident freeCtx)
      _ -> return False

-- | Solved instance arguments are references to instance declarations.
-- This unfolds such a reference to the definition of the instance.
unfoldInstance ::
  forall builtin m.
  (MonadFreeContext builtin m) =>
  Expr builtin ->
  m (Expr builtin)
unfoldInstance inst = case toHead inst of
  (FreeVar _ instIdent, instArgs) -> do
    decl <- getDeclEntry (Proxy @builtin) instIdent
    case decl of
      DefFunction _ _ _ _ definition ->
        unfoldInstance (substArgs definition instArgs)
      _ -> return inst
  _ -> return inst
