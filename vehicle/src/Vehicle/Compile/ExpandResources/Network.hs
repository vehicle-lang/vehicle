module Vehicle.Compile.ExpandResources.Network
  ( checkNetwork,
  )
where

import Control.Monad.Except (MonadError (..))
import Data.Map qualified as Map
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource.Extract (getNetworkType)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Variable.Bound.Context.Name (MonadNameContext, runFreshNameBoundContextT)
import Vehicle.Verify.Core (NetworkContextInfo (..))

--------------------------------------------------------------------------------
-- Network typing

checkNetwork ::
  forall m.
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  FilePath ->
  m NetworkContextInfo
checkNetwork decl networkType filePath = do
  typ <- runFreshNameBoundContextT $ getNetworkType (tensorDimensions decl networkType) networkType
  return $ NetworkContextInfo filePath typ

-- | Calculates the dimensions of an input or output tensor of a network,
-- throwing an error if any of them are not known.
tensorDimensions ::
  forall m.
  (MonadExpandResources m, MonadNameContext m) =>
  DeclProvenance ->
  Type Builtin ->
  InputOrOutput ->
  UnforcedDims Builtin ->
  m [Int]
tensorDimensions decl networkType io = goDims
  where
    gluedType :: GluedType Builtin
    gluedType =
      -- This is a hack...
      Glued networkType (Unforced emptyBoundEnv networkType)

    goDims :: UnforcedDims Builtin -> m [Int]
    goDims dims = do
      forcedDims <- forceThunk dims
      case toDimensionsValue forcedDims of
        VDimsNil -> return []
        VDimsCons d ds -> (:) <$> goDim d <*> goDims ds
        _ -> throwError [NetworkTypeHasVariableSizeTensor decl gluedType dims io]

    goDim :: UnforcedDims Builtin -> m Int
    goDim dim = do
      forcedDim <- forceThunk dim
      case forcedDim of
        INatLiteral n -> return n
        VFreeVar varIdent _ -> do
          implicitParameters <- getInferableParameterContext
          case Map.lookup varIdent implicitParameters of
            Just (_, _, Nothing) -> throwError [NetworkTypeHasImplicitSizeTensor decl gluedType varIdent io]
            Just (_, _, Just (_, _, d)) -> return d
            Nothing -> do
              explicitParameters <- getExplicitParameterContext
              case Map.lookup varIdent explicitParameters of
                Nothing -> throwError [NetworkTypeHasVariableSizeTensor decl gluedType dim io]
                Just value -> goDim value
        _ -> throwError [NetworkTypeHasVariableSizeTensor decl gluedType dim io]
