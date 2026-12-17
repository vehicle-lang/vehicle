module Vehicle.Compile.ExpandResources.Network
  ( checkNetwork,
    inferNetworkSizes,
  )
where

import Control.Monad.Except (MonadError (..))
import Data.ByteString (ByteString)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.ExpandResources.Network.ONNX
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (DimsSummary (..), NetworkIOType, NetworkType (..), SizeSummary (..), TensorRepresentation (..), modalityComponents)
import Vehicle.Compile.Resource.Extract (getNetworkType, summariseDims)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)
import Vehicle.Verify.Core (NetworkContextInfo (..))

--------------------------------------------------------------------------------
-- Network typing

-- | Calculates the type of the network, throwing an error if any of its sizes
-- are not known. Any reasons why the values of inferable parameters could not be
-- inferred from the network's file are used to explain the error.
checkNetwork ::
  forall m.
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  FilePath ->
  [(Identifier, NetworkSizeInferenceFailure)] ->
  m NetworkContextInfo
checkNetwork decl networkType filePath failures = do
  typ <- runFreshNameBoundContextT $ getNetworkType (tensorDimensions decl networkType failures) networkType
  return $ NetworkContextInfo filePath typ

-- | Calculates the dimensions of an input or output tensor of a network,
-- throwing an error if any of them are not known.
tensorDimensions ::
  forall m.
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  [(Identifier, NetworkSizeInferenceFailure)] ->
  InputOrOutput ->
  UnforcedDims Builtin ->
  m [Int]
tensorDimensions decl networkType failures io dims = do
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
        inferableIdent : _ -> do
          let failure = fromMaybe NetworkSizeNotADimension (lookup inferableIdent failures)
          throwError [NetworkTypeHasImplicitSizeTensor decl gluedType inferableIdent io failure]
        [] -> throwError [NetworkTypeHasVariableSizeTensor decl gluedType text io]

--------------------------------------------------------------------------------
-- Inferring the values of parameters

-- | Infers the values of the inferable parameters that are used as the sizes of
-- a network's dimensions from the contents of the network's file, throwing an
-- error if they contradict values that have already been inferred. Returns the
-- parameters that could not be inferred, along with the reasons why.
--
-- The contents are only decoded if the type uses an inferable parameter.
inferNetworkSizes ::
  forall m.
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  ByteString ->
  m [(Identifier, NetworkSizeInferenceFailure)]
inferNetworkSizes decl networkType contents = do
  NetworkType inputType outputType <-
    runFreshNameBoundContextT $ getNetworkType (const getResourceDims) networkType
  let inputs = tensorSizes inputType
  let outputs = tensorSizes outputType
  case concatMap (concatMap inferableSizes) (inputs <> outputs) of
    [] -> return []
    params -> case readONNXSignature contents of
      Nothing -> return [(param, NetworkShapeNotFound) | param <- params]
      Just ONNXSignature {..} -> do
        inputFailures <- inferTensors Input inputs onnxInputs
        outputFailures <- inferTensors Output outputs onnxOutputs
        return $ inputFailures <> outputFailures
  where
    inferTensors ::
      InputOrOutput ->
      [[ResourceDims]] ->
      [Maybe ONNXShape] ->
      m [(Identifier, NetworkSizeInferenceFailure)]
    inferTensors io expected actual
      | length expected /= length actual = do
          let failure = NetworkTensorCountMismatch io (length expected) (length actual)
          return [(param, failure) | param <- concatMap inferableSizes (concat expected)]
      | otherwise =
          concat <$> sequence [inferTensor io sizes shape | (tensor, shape) <- zip expected actual, sizes <- tensor]

    inferTensor ::
      InputOrOutput ->
      ResourceDims ->
      Maybe ONNXShape ->
      m [(Identifier, NetworkSizeInferenceFailure)]
    inferTensor io expected = \case
      Nothing -> return [(param, NetworkShapeNotFound) | param <- inferableSizes expected]
      Just shape -> case alignShape shape =<< expected of
        Nothing -> return [(param, NetworkShapeMismatch io shape) | param <- inferableSizes expected]
        Just dims -> catMaybes <$> traverse (inferDimension io shape) dims

    inferDimension ::
      InputOrOutput ->
      ONNXShape ->
      (ResourceDim, ONNXDimension) ->
      m (Maybe (Identifier, NetworkSizeInferenceFailure))
    inferDimension io shape = \case
      (InferableDim param, FixedDimension n) -> do
        noteInferredValue param (decl, Network, n)
        return Nothing
      (InferableDim param, FreeDimension {}) ->
        return $ Just (param, NetworkDimensionNotFixed io shape)
      _ -> return Nothing

inferableSizes :: ResourceDims -> [Identifier]
inferableSizes sizes = [param | InferableDim param <- fromMaybe [] sizes]

-- | Pairs up the dimensions of a tensor in the specification with those in the
-- network's file, or returns `Nothing` if they are not compatible.
--
-- The types in the specification do not include the batch dimension (or any
-- other redundant dimensions), and so the file may have extra dimensions at the
-- start of its shape, provided that they are either not fixed or of size 1.
alignShape :: ONNXShape -> [ResourceDim] -> Maybe [(ResourceDim, ONNXDimension)]
alignShape shape sizes
  | length shape < length sizes = Nothing
  | all isRedundant extraDims && all isCompatible dims = Just dims
  | otherwise = Nothing
  where
    (extraDims, remainingDims) = splitAt (length shape - length sizes) shape
    dims = zip sizes remainingDims

    isRedundant = \case
      FixedDimension n -> n == 1
      FreeDimension {} -> True

    isCompatible = \case
      (KnownDim expected, FixedDimension actual) -> expected == actual
      _ -> True

-- | The sizes of each of the tensors in the input or output of a network. There
-- may be several sets of sizes for a single tensor, one for each of the fields
-- of a `@tensor` record.
tensorSizes :: NetworkIOType ResourceDims -> [[ResourceDims]]
tensorSizes = fmap (go . snd) . modalityComponents
  where
    go :: TensorRepresentation a ResourceDims -> [ResourceDims]
    go = \case
      PlainTensor _ sizes -> [sizes]
      RecordTensor _ fields -> do
        let fieldDimension = KnownDim (length fields)
        fmap (fieldDimension :) <$> concatMap (go . snd) (NonEmpty.toList fields)
