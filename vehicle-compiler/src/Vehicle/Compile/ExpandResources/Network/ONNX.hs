-- | Reads the shapes of the inputs and outputs of a network from an ONNX file.
--
-- ONNX files are encoded using Protocol Buffers. As only the shapes are needed,
-- this decodes just the handful of fields that lead to them, and skips over
-- everything else, i.e. the operators and the weights. The field numbers come
-- from https://github.com/onnx/onnx/blob/main/onnx/onnx.proto, and are
-- guaranteed not to change between versions of the format.
module Vehicle.Compile.ExpandResources.Network.ONNX
  ( ONNXDimension (..),
    ONNXShape,
    ONNXSignature (..),
    readONNXSignature,
  )
where

import Control.Monad (guard)
import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Int (Int64)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word64)
import Vehicle.Prelude

--------------------------------------------------------------------------------
-- Interface

data ONNXDimension
  = -- | The size of the dimension is fixed.
    FixedDimension Int
  | -- | The size of the dimension is not fixed, e.g. it is the size of the
    -- batch. It may have been given a name.
    FreeDimension (Maybe Text)
  deriving stock (Eq, Show)

instance Pretty ONNXDimension where
  pretty = \case
    FixedDimension n -> pretty n
    FreeDimension name -> maybe "?" pretty name

type ONNXShape = [ONNXDimension]

-- | The shapes of the inputs and outputs of a network, in order. The shape is
-- `Nothing` if the file does not say what it is.
data ONNXSignature = ONNXSignature
  { onnxInputs :: [Maybe ONNXShape],
    onnxOutputs :: [Maybe ONNXShape]
  }
  deriving stock (Eq, Show)

-- | Returns `Nothing` if the contents are not those of a valid ONNX file.
readONNXSignature :: ByteString -> Maybe ONNXSignature
readONNXSignature contents = do
  model <- decodeMessage contents
  -- ModelProto.graph
  graphs <- submessages 7 model
  guard $ not (null graphs)
  let graph = concat graphs
  -- GraphProto.initializer, and GraphProto.sparse_initializer, whose name is
  -- that of the tensor of its values.
  initialisers <- submessages 5 graph
  sparseInitialisers <- traverse (submessages 1) =<< submessages 15 graph
  let initialiserNames = Set.fromList $ concatMap (bytesFields 8) (initialisers <> concat sparseInitialisers)
  -- GraphProto.input and GraphProto.output. Older versions of the format
  -- require the weights to be listed as inputs as well as initialisers.
  inputs <- submessages 11 graph
  outputs <- submessages 12 graph
  let isInitialiser input = any (`Set.member` initialiserNames) (bytesFields 1 input)
  ONNXSignature
    <$> traverse readShape (filter (not . isInitialiser) inputs)
    <*> traverse readShape outputs

--------------------------------------------------------------------------------
-- Shapes

-- | Reads the shape from a ValueInfoProto.
readShape :: Message -> Maybe (Maybe ONNXShape)
readShape valueInfo = do
  -- ValueInfoProto.type, TypeProto.tensor_type and TypeProto.Tensor.shape
  types <- submessages 2 valueInfo
  tensorTypes <- submessages 1 (concat types)
  shapes <- submessages 2 (concat tensorTypes)
  if null shapes
    then return Nothing
    else do
      -- TensorShapeProto.dim
      dims <- submessages 1 (concat shapes)
      return $ Just $ fmap readDimension dims

-- | Reads a TensorShapeProto.Dimension.
readDimension :: Message -> ONNXDimension
readDimension dim = case reverse dim of
  -- Dimension.dim_value. Some tools use a non-positive size to mean that the
  -- size is not fixed.
  (1, VarInt value) : _
    | signedValue value > 0 -> FixedDimension (fromIntegral value)
  -- Dimension.dim_param
  (2, Bytes name) : _
    | Right text <- decodeUtf8' name, not (ByteString.null name) -> FreeDimension (Just text)
  _ -> FreeDimension Nothing
  where
    signedValue :: Word64 -> Int64
    signedValue = fromIntegral

--------------------------------------------------------------------------------
-- Protocol Buffers

data FieldValue
  = VarInt Word64
  | -- | A string, or an encoded message.
    Bytes ByteString
  | -- | A fixed-width number. None of the fields needed have such a type.
    FixedWidth

-- | The fields in a message, along with their numbers. Note that concatenating
-- two messages merges them, which is how multiple occurrences of a
-- non-repeated field should be handled.
type Message = [(Word64, FieldValue)]

bytesFields :: Word64 -> Message -> [ByteString]
bytesFields number message = [bytes | (n, Bytes bytes) <- message, n == number]

submessages :: Word64 -> Message -> Maybe [Message]
submessages number message = traverse decodeMessage (bytesFields number message)

decodeMessage :: ByteString -> Maybe Message
decodeMessage input
  | ByteString.null input = return []
  | otherwise = do
      (key, afterKey) <- decodeVarInt input
      let number = key `shiftR` 3
      guard (number > 0)
      (value, rest) <- case key .&. 7 of
        0 -> do
          (value, rest) <- decodeVarInt afterKey
          return (VarInt value, rest)
        1 -> do
          (_, rest) <- splitExactly 8 afterKey
          return (FixedWidth, rest)
        2 -> do
          (size, afterSize) <- decodeVarInt afterKey
          (bytes, rest) <- splitExactly size afterSize
          return (Bytes bytes, rest)
        5 -> do
          (_, rest) <- splitExactly 4 afterKey
          return (FixedWidth, rest)
        _ -> Nothing
      ((number, value) :) <$> decodeMessage rest

splitExactly :: Word64 -> ByteString -> Maybe (ByteString, ByteString)
splitExactly size input = do
  guard (size <= fromIntegral (ByteString.length input))
  return $ ByteString.splitAt (fromIntegral size) input

-- | Decodes a variable-width integer, which is stored with the least
-- significant 7 bits first. The top bit of each byte is set if there are more.
decodeVarInt :: ByteString -> Maybe (Word64, ByteString)
decodeVarInt = go 0 0
  where
    go :: Int -> Word64 -> ByteString -> Maybe (Word64, ByteString)
    go shift acc input = do
      guard (shift < 70)
      (byte, rest) <- ByteString.uncons input
      let acc' = acc .|. (fromIntegral (byte .&. 127) `shiftL` shift)
      if testBit byte 7 then go (shift + 7) acc' rest else return (acc', rest)
