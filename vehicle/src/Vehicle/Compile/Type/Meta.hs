module Vehicle.Compile.Type.Meta
  ( MetaSet,
    MetaVariableContext,
    MetaInfo (..),
    SolvedMetaInfo (..),
    extendMetaCtx,
    makeMetaType,
    getMetaDependencies,
    lookupMetaInfo,
    findUltimateUnsolvedMeta,
  )
where

import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Meta.Set (MetaSet)
import Vehicle.Compile.Type.Meta.Variable
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Code.ForcedValue

findUltimateUnsolvedMeta ::
  (MonadLogger m, PrintableBuiltin builtin) =>
  MetaVariableContext builtin ->
  MetaID ->
  m MetaID
findUltimateUnsolvedMeta ctx meta = do
  maybeNextMeta <- case lookupMetaSolution ctx meta of
    Just solution -> findMetaInSolution ctx $ unnormalised solution
    Nothing -> return Nothing

  case maybeNextMeta of
    Just nextMeta -> do
      logDebug MaxDetail $ "Found" <+> pretty nextMeta
      findUltimateUnsolvedMeta ctx nextMeta
    _ -> return meta

findMetaInSolution ::
  (MonadLogger m, PrintableBuiltin builtin) =>
  MetaVariableContext builtin ->
  CheckingExpr builtin ->
  m (Maybe MetaID)
findMetaInSolution ctx = \case
  Lam _ _ body -> findMetaInSolution ctx body
  Meta _ m -> return $ Just m
  App (Meta _ m) args -> do
    let metaInfo = lookupMetaInfo ctx m
    return $
      if length (metaCtx metaInfo) == length args
        then return m
        else Nothing
  _e -> return Nothing
