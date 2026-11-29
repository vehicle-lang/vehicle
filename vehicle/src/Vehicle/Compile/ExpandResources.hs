module Vehicle.Compile.ExpandResources
  ( expandResources,
  )
where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Writer.Strict (MonadWriter (..), WriterT (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.ExpandResources.Dataset
import Vehicle.Compile.ExpandResources.Network
import Vehicle.Compile.ExpandResources.Parameter
import Vehicle.Compile.Normalise.Quote
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print.Warning ()
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue (GenericThunk (..), Thunk)
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Free.Context
import Vehicle.Prelude.Warning (CompileWarning (..))

-- | Calculates the context for external resources, reading them from disk and
-- inferring the values of inferable parameters.
expandResources ::
  forall m.
  (MonadStdIO m, MonadBackend m) =>
  Resources ->
  Prog Builtin ->
  m (Prog Builtin, NetworkContext, ResourcesIntegrityInfo, [MissingResource], [UninferableParameter])
expandResources resources prog =
  logCompilerSection2 MinDetail "expansion of external resources" $ do
    logDebug MidDetail $ "Provided resources:" <> lineIndent (pretty resources)

    (progWithoutResources, ExpandResourcesState {..}) <- runExpandResourcesT resources (readResourcesInProg prog)

    checkForUnusedResources unusedResources

    (finalProg, uninferableParameters) <- fillInInferableParametersInProg inferableParamCtx progWithoutResources
    integrityInfo <-
      generateResourcesIntegrityInfo
        (specification resources)
        (Map.elems networkIntegrityInfo)
        (Map.elems datasetIntegrityInfo)
        (parameters resources)
    return (finalProg, networkCtx, integrityInfo, missingResources, uninferableParameters)

mkFunctionDefFromResource ::
  DeclProvenance ->
  Type Builtin ->
  Thunk Builtin ->
  Decl Builtin
mkFunctionDefFromResource dp typ normValue = do
  let sort = FunctionDecl 0 Nothing
  let body = unnormalise 0 normValue
  DefFunction dp sort typ body

--------------------------------------------------------------------------------
-- 1st pass - reading in resources

-- | Goes through the program finding all
-- the resources, comparing the data against the type in the spec, and making
-- note of the values for implicit parameters.
readResourcesInProg :: (MonadIO m, MonadExpandResources m) => Prog Builtin -> m (Prog Builtin)
readResourcesInProg (Main ds) = Main <$> readResourcesInDecls ds

readResourcesInDecls :: (MonadIO m, MonadExpandResources m) => [Decl Builtin] -> m [Decl Builtin]
readResourcesInDecls = \case
  [] -> return []
  decl : decls -> do
    newDecl <- readResourceInDecl decl
    decls' <- addDeclToContext newDecl $ readResourcesInDecls decls
    return $ newDecl : decls'

readResourceInDecl :: (MonadIO m, MonadExpandResources m) => Decl Builtin -> m (Decl Builtin)
readResourceInDecl decl = case decl of
  DefAbstract dp defType declType -> do
    maybeNewDecl <- case defType of
      BuiltinDef {} -> return Nothing
      ParameterDef sort -> readParameter dp declType sort
      DatasetDef -> readDataset dp declType
      NetworkDef -> readNetwork dp declType
    return $ fromMaybe decl maybeNewDecl
  _ -> return decl

readParameter ::
  (MonadIO m, MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  ParameterSort ->
  m (Maybe (Decl Builtin))
readParameter dp@(ident, ps) typ = \case
  Inferable -> do
    noteInferableParameter ps ident typ
    return Nothing
  NonInferable -> do
    maybeParameterString <- findNonInferableParameterValue dp
    forM maybeParameterString $ \parameterString -> do
      parameterValue <- parseParameterValue dp typ parameterString
      noteNonInferableParameter ident parameterValue
      return $ mkFunctionDefFromResource dp typ parameterValue

readDataset ::
  (MonadIO m, MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  m (Maybe (Decl Builtin))
readDataset dp typ = do
  maybeFile <- findDatasetValue dp
  forM maybeFile $ \file -> do
    datasetExpr <- parseDataset dp typ file
    return $ mkFunctionDefFromResource dp typ datasetExpr

readNetwork ::
  (MonadIO m, MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  m (Maybe (Decl Builtin))
readNetwork dp@(ident, _) typ = do
  maybeFile <- findNetworkValue dp
  case maybeFile of
    Nothing -> return Nothing
    Just file -> do
      -- We doen't currently use the contents of the network itself, but reading it
      -- here both checks that it exists and generates its integrity hash.
      _ <- readResourceFile dp Network file
      networkType <- checkNetwork dp typ file
      noteNetwork ident networkType
      return Nothing

--------------------------------------------------------------------------------
-- 2nd pass - reading in resources

fillInInferableParametersInProg ::
  (MonadLogger m) =>
  InferableParameterContext ->
  Prog Builtin ->
  m (Prog Builtin, [UninferableParameter])
fillInInferableParametersInProg ctx prog =
  runWriterT (traverseDecls (fillInInferableParametersInDecl ctx) prog)

fillInInferableParametersInDecl ::
  (MonadLogger m, MonadWriter [UninferableParameter] m) =>
  InferableParameterContext ->
  Decl Builtin ->
  m (Decl Builtin)
fillInInferableParametersInDecl ctx decl = case decl of
  DefAbstract dp@(ident, _) (ParameterDef Inferable) declType -> do
    case Map.lookup ident ctx of
      Just (_, _, Just ((_, inferProv), _, v)) -> do
        logDebug MaxDetail $ "Inferred" <+> quotePretty ident <+> "as" <+> quotePretty v
        return $ mkFunctionDefFromResource (ident, inferProv) declType (Forced $ INatLiteral v)
      _ -> do
        tell [dp]
        return decl
  _ -> return decl

--------------------------------------------------------------------------------
-- Warnings

checkForUnusedResources ::
  (MonadLogger m) =>
  Resources ->
  m ()
checkForUnusedResources Resources {..} = do
  warnIfUnusedResources Parameter parameters
  warnIfUnusedResources Dataset datasets
  warnIfUnusedResources Network networks

warnIfUnusedResources ::
  (MonadLogger m) =>
  ExternalResource ->
  Map Name b ->
  m ()
warnIfUnusedResources resourceType notFound = do
  let unusedNames = Map.keysSet notFound
  when (Set.size unusedNames > 0) $
    logWarning $
      UnusedResources resourceType unusedNames
