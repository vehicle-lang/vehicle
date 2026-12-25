module Vehicle.Compile.ExpandResources.Network
  ( LoadedNetwork,
    loadNetwork,
    checkNetwork,
  )
where

import Control.Monad (forM_)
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
import Vehicle.Data.Tensor (HasShape (..), TensorShape)
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)
import Vehicle.Verify.Core (NetworkContextInfo (..))

--------------------------------------------------------------------------------
-- Network typing

-- | Calculates the type of the network, throwing an error if any of its sizes
-- are not known, or if it does not match the network's file. The latter is only
-- checked if the number of batch dimensions was declared, as otherwise it is
-- ambiguous which dimensions in the file correspond to those in the type. Any
-- reasons why the values of inferable parameters could not be inferred from the
-- network's file are used to explain the error.
checkNetwork ::
  forall m.
  (MonadExpandResources m) =>
  LoadedNetwork ->
  m NetworkContextInfo
checkNetwork network@LoadedNetwork {..} = do
  typ <- runFreshNameBoundContextT $ getNetworkType (tensorDimensions network) networkInfo
  case (declaredBatchDims network, networkSignature) of
    (Just _, Just ONNXSignature {..}) -> do
      checkTensors Input (networkInputType typ) onnxInputs
      checkTensors Output (networkOutputType typ) onnxOutputs
    _ -> return ()
  return $ NetworkContextInfo networkFile typ
  where
    checkTensors :: InputOrOutput -> NetworkIOType TensorShape -> [Maybe ONNXShape] -> m ()
    checkTensors io expected actual = do
      let expectedShapes = fmap (fmap KnownDim . shapeOf . snd) (modalityComponents expected)
      case alignTensors io expectedShapes actual of
        Left mismatch -> throwError [mismatchError network mismatch]
        Right tensors -> forM_ tensors $ \(sizes, maybeShape) ->
          forM_ maybeShape $ \shape ->
            case alignShape (declaredBatchDims network) shape sizes of
              Left mismatch -> throwError [mismatchError network (NetworkShapeMismatch io shape mismatch)]
              Right _ -> return ()

mismatchError :: LoadedNetwork -> NetworkMismatch -> ResourceError
mismatchError network =
  NetworkTypeDoesNotMatchFile (networkDeclProvenance network) (gluedNetworkType network) (networkFile network)

gluedNetworkType :: LoadedNetwork -> GluedType Builtin
gluedNetworkType LoadedNetwork {..} = do
  let typ = networkFunctionType networkInfo
  -- This is a hack...
  Glued typ (Unforced emptyBoundEnv typ)

-- | Calculates the dimensions of an input or output tensor of a network,
-- throwing an error if any of them are not known.
tensorDimensions ::
  forall m.
  (MonadExpandResources m) =>
  LoadedNetwork ->
  InputOrOutput ->
  UnforcedDims Builtin ->
  m [Int]
tensorDimensions network io dims = do
  -- Any parameters whose values are known have already been substituted into
  -- the context, and so are reduced away when summarising the dimensions.
  summary <- summariseDims dims
  case summary of
    KnownDims sizes -> traverse knownSize sizes
    OpaqueDims text params -> variableSizeError text params
  where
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
          let failure = fromMaybe NetworkSizeNotADimension (lookup inferableIdent (inferenceFailures network))
          throwError [NetworkTypeHasImplicitSizeTensor (networkDeclProvenance network) (gluedNetworkType network) inferableIdent io failure]
        [] -> throwError [NetworkTypeHasVariableSizeTensor (networkDeclProvenance network) (gluedNetworkType network) text io]

--------------------------------------------------------------------------------
-- Inferring the values of parameters

-- | A network whose file has been read, but whose type has not yet been checked.
data LoadedNetwork = LoadedNetwork
  { -- | The declaration of the network.
    networkInfo :: DefNetworkInfo (Type Builtin),
    networkFile :: FilePath,
    -- | The shapes in the file, or `Nothing` if it is not a valid ONNX file.
    -- Lazy, so that the file is only decoded if the shapes are needed.
    networkSignature :: Maybe ONNXSignature,
    -- | The parameters that could not be inferred from the file.
    inferenceFailures :: [(Identifier, NetworkSizeInferenceFailure)]
  }

declaredBatchDims :: LoadedNetwork -> DeclaredBatchDimensions
declaredBatchDims = defNetworkBatchDimensions . networkInfo

networkDeclProvenance :: LoadedNetwork -> DeclProvenance
networkDeclProvenance = declProvenanceOf . DefNetwork . networkInfo

-- | Reads the contents of a network's file, and infers the values of the
-- inferable parameters that are used as the sizes of the network's dimensions.
-- Throws an error if they contradict values that have already been inferred.
loadNetwork ::
  (MonadExpandResources m) =>
  DefNetworkInfo (Type Builtin) ->
  FilePath ->
  ByteString ->
  m LoadedNetwork
loadNetwork networkInfo networkFile contents = do
  let network = LoadedNetwork {networkSignature = readONNXSignature contents, inferenceFailures = [], ..}
  failures <- inferNetworkSizes network
  return $ network {inferenceFailures = failures}

-- | Returns the parameters that could not be inferred, along with the reasons why.
inferNetworkSizes ::
  forall m.
  (MonadExpandResources m) =>
  LoadedNetwork ->
  m [(Identifier, NetworkSizeInferenceFailure)]
inferNetworkSizes network@LoadedNetwork {..} = do
  NetworkType inputType outputType <-
    runFreshNameBoundContextT $ getNetworkType (const getResourceDims) networkInfo
  let inputs = tensorSizes inputType
  let outputs = tensorSizes outputType
  case concatMap (concatMap inferableSizes) (inputs <> outputs) of
    [] -> return []
    params -> case networkSignature of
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
    inferTensors io expected actual = case alignTensors io expected actual of
      Left mismatch -> noteMismatch mismatch (concatMap inferableSizes (concat expected))
      Right tensors -> concat <$> sequence [inferTensor io sizes shape | (tensor, shape) <- tensors, sizes <- tensor]

    inferTensor ::
      InputOrOutput ->
      ResourceDims ->
      Maybe ONNXShape ->
      m [(Identifier, NetworkSizeInferenceFailure)]
    inferTensor io maybeSizes maybeShape = case (maybeSizes, maybeShape) of
      -- The number of dimensions in the type is not known, and so it has no inferable sizes.
      (Nothing, _) -> return []
      (Just _, Nothing) -> return [(param, NetworkShapeNotFound) | param <- inferableSizes maybeSizes]
      (Just sizes, Just shape) -> case alignShape (declaredBatchDims network) shape sizes of
        Left mismatch -> noteMismatch (NetworkShapeMismatch io shape mismatch) (inferableSizes maybeSizes)
        Right dims -> catMaybes <$> traverse (inferDimension io shape) dims

    -- If the number of batch dimensions was declared then any mismatch is an
    -- error. Otherwise the file is not checked against the type, and so it is
    -- only a problem if the parameters are not inferred from something else.
    noteMismatch :: NetworkMismatch -> [Identifier] -> m [(Identifier, NetworkSizeInferenceFailure)]
    noteMismatch mismatch params = case declaredBatchDims network of
      Just _ -> throwError [mismatchError network mismatch]
      Nothing -> return [(param, NetworkFileMismatch mismatch) | param <- params]

    inferDimension ::
      InputOrOutput ->
      ONNXShape ->
      (ResourceDim, ONNXDimension) ->
      m (Maybe (Identifier, NetworkSizeInferenceFailure))
    inferDimension io shape = \case
      (InferableDim param, FixedDimension n) -> do
        noteInferredValue param (networkDeclProvenance network, Network, n)
        return Nothing
      (InferableDim param, FreeDimension {}) ->
        return $ Just (param, NetworkDimensionNotFixed io shape)
      _ -> return Nothing

inferableSizes :: ResourceDims -> [Identifier]
inferableSizes sizes = [param | InferableDim param <- fromMaybe [] sizes]

-- | Pairs up the tensors in the specification with those in the network's file.
alignTensors :: InputOrOutput -> [a] -> [b] -> Either NetworkMismatch [(a, b)]
alignTensors io expected actual
  | length expected /= length actual = Left $ NetworkTensorCountMismatch io (length expected) (length actual)
  | otherwise = Right $ zip expected actual

-- | Pairs up the dimensions of a tensor in the specification with those in the
-- network's file.
--
-- The types in the specification do not include the batch dimensions, and so
-- the file should have that many extra dimensions at the start of its shape. If
-- the number was not declared then there may be any number of them. Either way
-- they must be either not fixed or of size 1.
alignShape :: DeclaredBatchDimensions -> ONNXShape -> [ResourceDim] -> Either ShapeMismatch [(ResourceDim, ONNXDimension)]
alignShape declaredDims shape sizes = case declaredDims of
  Nothing
    | numExtraDims < 0 || not (null fixedBatchSizes) || not (null unexpectedSizes) -> Left IncompatibleShape
    | otherwise -> Right dims
  Just numBatchDims
    | numExtraDims /= numBatchDims -> Left $ UnexpectedDimensionCount numBatchDims (length sizes)
    | size : _ <- fixedBatchSizes -> Left $ UnsupportedBatchSize size
    | (expected, actual) : _ <- unexpectedSizes -> Left $ UnexpectedDimensionSize expected actual
    | otherwise -> Right dims
  where
    numExtraDims = length shape - length sizes
    (batchDims, remainingDims) = splitAt numExtraDims shape
    dims = zip sizes remainingDims

    fixedBatchSizes = [size | FixedDimension size <- batchDims, size /= 1]
    unexpectedSizes = [(expected, actual) | (KnownDim expected, FixedDimension actual) <- dims, expected /= actual]

-- | The sizes of each of the tensors in the input or output of a network. There
-- may be several sets of sizes for a single tensor, one for each of the fields
-- of a tensor record.
tensorSizes :: NetworkIOType ResourceDims -> [[ResourceDims]]
tensorSizes = fmap (go . snd) . modalityComponents
  where
    go :: TensorRepresentation a ResourceDims -> [ResourceDims]
    go = \case
      PlainTensor _ sizes -> [sizes]
      RecordTensor _ fields -> do
        let fieldDimension = KnownDim (length fields)
        fmap (fieldDimension :) <$> concatMap (go . snd) (NonEmpty.toList fields)
      TensorOfRecords dims rep -> fmap (dims <>) (go rep)
