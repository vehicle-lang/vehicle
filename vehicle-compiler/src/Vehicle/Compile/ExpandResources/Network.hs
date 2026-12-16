module Vehicle.Compile.ExpandResources.Network
  ( checkNetwork,
  )
where

import Control.Monad.Except (MonadError (..))
import Data.Map qualified as Map
import Data.Text (Text)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (DimsSummary (..), SizeSummary (..))
import Vehicle.Compile.Resource.Extract (getNetworkType, summariseDims)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)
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
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  InputOrOutput ->
  UnforcedDims Builtin ->
  m [Int]
tensorDimensions decl networkType io dims = do
  -- Any parameters whose values are known have already been substituted into
  -- the context, and so are reduced away when summarising the dimensions.
  summary <- summariseDims dims
  case summary of
    KnownDims sizes -> traverse knownSize sizes
    OpaqueDims text params -> variableSizeError text params
  where
    gluedType :: GluedType Builtin
    gluedType =
      -- This is a hack...
      Glued networkType (Unforced emptyBoundEnv networkType)

    knownSize :: SizeSummary -> m Int
    knownSize = \case
      KnownSize n -> return n
      OpaqueSize text params -> variableSizeError text params

    variableSizeError :: Text -> [Name] -> m a
    variableSizeError text params = do
      -- If the size depends on an inferable parameter then its value has not
      -- been inferred from any of the resources read so far.
      inferableParams <- getInferableParameterContext
      case filter ((`elem` params) . nameOf) (Map.keys inferableParams) of
        inferableIdent : _ -> throwError [NetworkTypeHasImplicitSizeTensor decl gluedType inferableIdent io]
        [] -> throwError [NetworkTypeHasVariableSizeTensor decl gluedType text io]
