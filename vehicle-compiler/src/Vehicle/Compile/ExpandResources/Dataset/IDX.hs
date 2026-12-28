module Vehicle.Compile.ExpandResources.Dataset.IDX
  ( decodeIDXFile,
    idxShape,
    IDXSlice,
    openIDX,
    splitIDXSlice,
    parseIDXSlice,
  )
where

import Control.Monad (forM_, unless, zipWithM)
import Control.Monad.Except (MonadError (throwError))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.IDX
  ( IDXData,
    decodeIDX,
    idxDimensions,
    idxDoubleContent,
    idxIntContent,
    isIDXIntegral,
  )
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Ordered qualified as OMap
import Data.Vector.Generic qualified as V
import Data.Vector.Unboxed (Vector)
import Data.Vector.Unboxed qualified as Vector
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.Quote (unnormalise)
import Vehicle.Compile.Normalise.TypedValue (DimensionsValue (..), NatValue (..), toDimensionsValue, toNatValue)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (DatasetElementType (..), DatasetType (..))
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Real (ExtendedRational (..))
import Vehicle.Data.Tensor as Tensor (Tensor, TensorShape, fromVector, mapTensor)
import Vehicle.Data.Variable.Bound.Context.Name.Instance (runFreshNameBoundContextT)

-- The current dimension in the dataset being parsed
type CurrentDimension = Int

data ParseContext m a = ParseContext
  { declProv :: DeclProvenance, -- The provenance of the dataset declaration
    datasetFile :: FilePath, -- The path of the dataset
    expectedDatasetType :: GluedType Builtin, -- The overall dataset type
    actualDims :: TensorShape, -- Actual dimensions of dataset
    elemParser :: ElemParser m a
  }

-- | Decodes the contents of an IDX file.
decodeIDXFile ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  FilePath ->
  ByteString ->
  m IDXData
decodeIDXFile decl file contents =
  case decodeIDX (LazyByteString.fromStrict contents) of
    Nothing -> throwError [UnableToParseResource decl Dataset file]
    Just idxData -> return idxData

idxShape :: IDXData -> TensorShape
idxShape = Vector.toList . idxDimensions

-- | A contiguous part of the data in an IDX file.
data IDXSlice m = forall a. (Vector.Unbox a) => IDXSlice (ParseContext m a) CurrentDimension TensorShape (Vector a)

-- | All of the data in an IDX file, which is expected to be of the given type.
openIDX ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  FilePath ->
  Thunk Builtin ->
  IDXData ->
  IDXSlice m
openIDX decl file expectedType idxData = do
  let shape = idxShape idxData
  let gluedType = Glued (unnormalise 0 expectedType) expectedType
  let wholeFile :: (Vector.Unbox a) => ElemParser m a -> Vector a -> IDXSlice m
      wholeFile parser = IDXSlice (ParseContext decl file gluedType shape parser) 0 shape
  if isIDXIntegral idxData
    then wholeFile (intElemParser decl gluedType file) (idxIntContent idxData)
    else wholeFile (doubleElemParser decl gluedType file) (idxDoubleContent idxData)

-- | Splits the data into that of each of the elements of a container, whose
-- expected size is provided if it has one, i.e. if it is not a list.
splitIDXSlice ::
  (MonadExpandResources m) =>
  Maybe (Thunk Builtin) ->
  IDXSlice m ->
  m [IDXSlice m]
splitIDXSlice expectedSize (IDXSlice ctx currentDim shape elems) = case shape of
  [] -> dimensionMismatchError ctx
  d : ds -> do
    forM_ expectedSize $ \size -> checkDimension ctx currentDim size d
    return $ IDXSlice ctx (currentDim + 1) ds <$> partitionData d ds elems

-- | Converts the data to a value, checking that it matches the expected type.
parseIDXSlice ::
  (MonadExpandResources m) =>
  DatasetType (Thunk Builtin) (Thunk Builtin) ->
  IDXSlice m ->
  m (Thunk Builtin)
parseIDXSlice expectedType (IDXSlice ctx currentDim shape elems) =
  parseValue ctx currentDim shape elems expectedType

parseValue ::
  (MonadExpandResources m, Vector.Unbox a) =>
  ParseContext m a ->
  CurrentDimension ->
  TensorShape ->
  Vector a ->
  DatasetType (Thunk Builtin) (Thunk Builtin) ->
  m (Thunk Builtin)
parseValue ctx currentDim actualDims elems expectedType = case expectedType of
  DatasetTensorType tElem expectedDims ->
    parseTensor ctx currentDim actualDims elems tElem expectedDims
  DatasetRecordType ident fields ->
    parseRecord ctx currentDim actualDims elems ident fields
  DatasetElementType typ ->
    elemParser ctx actualDims elems typ

parseRecord ::
  forall m a.
  (MonadExpandResources m, Vector.Unbox a) =>
  ParseContext m a ->
  CurrentDimension ->
  TensorShape ->
  Vector a ->
  Identifier ->
  [(Name, DatasetType (Thunk Builtin) (Thunk Builtin))] ->
  m (Thunk Builtin)
parseRecord ctx currentDim actualDims actualElems ident fields = do
  case actualDims of
    [] -> dimensionMismatchError ctx
    d : ds -> do
      checkDimension ctx currentDim (Forced $ INatLiteral $ length fields) d
      let splitElems = partitionData d ds actualElems
      exprs <- zipWithM (parseField ds) splitElems fields
      return $ Forced $ VRecord (Forced $ VFreeVar ident []) $ OMap.fromList exprs
  where
    parseField ::
      TensorShape ->
      Vector a ->
      (Name, DatasetType (Thunk Builtin) (Thunk Builtin)) ->
      m (FieldName, Thunk Builtin)
    parseField elemShape elems (fieldName, fieldType) = do
      fieldValue <- parseValue ctx (currentDim + 1) elemShape elems fieldType
      return (FieldName (snd $ declProv ctx) fieldName, fieldValue)

parseTensor ::
  (MonadExpandResources m, Vector.Unbox a) =>
  ParseContext m a ->
  CurrentDimension ->
  TensorShape ->
  Vector a ->
  DatasetElementType (Thunk Builtin) ->
  Thunk Builtin ->
  m (Thunk Builtin)
parseTensor ctx currentDim actualDims elems expectedElemType expectedDims = do
  checkTensorDimensions ctx currentDim expectedDims actualDims
  elemParser ctx actualDims elems expectedElemType

checkTensorDimensions ::
  (MonadExpandResources m) =>
  ParseContext m a ->
  CurrentDimension ->
  UnforcedType Builtin ->
  TensorShape ->
  m ()
checkTensorDimensions ctx dimNo expectedShape actualShape = do
  forcedShape <- runFreshNameBoundContextT $ forceThunk expectedShape
  case (toDimensionsValue forcedShape, actualShape) of
    (VDimsNil, []) -> return ()
    (VDimsCons dim dims, d : ds) -> do
      checkDimension ctx dimNo dim d
      checkTensorDimensions ctx (dimNo + 1) dims ds
    _ -> dimensionMismatchError ctx

checkDimension ::
  (MonadExpandResources m) =>
  ParseContext m a ->
  CurrentDimension ->
  UnforcedType Builtin ->
  Int ->
  m ()
checkDimension ctx currentDim expectedDimValue actualDim = do
  forcedDim <- runFreshNameBoundContextT $ forceThunk expectedDimValue
  case toNatValue forcedDim of
    VNatLiteral expectedDim
      | expectedDim == actualDim -> return ()
      | otherwise ->
          throwError [DatasetDimensionSizeMismatch (declProv ctx) (datasetFile ctx) expectedDim actualDim currentDim]
    VNatParameter dimIdent -> do
      -- If the value of an inferable parameter could not be inferred from this
      -- dimension then the shape of the dataset is not compatible with its type
      -- (see `loadDataset`). The error for the dimension that is the
      -- actual cause will be more useful than one about the parameter.
      inferable <- isInferableParameter dimIdent
      unless inferable $ variableSizeError ctx expectedDimValue
    _ -> variableSizeError ctx expectedDimValue

type ElemParser m a =
  TensorShape ->
  Vector a ->
  DatasetElementType (Thunk Builtin) ->
  m (Thunk Builtin)

doubleElemParser ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  GluedType Builtin ->
  FilePath ->
  ElemParser m Double
doubleElemParser decl datasetType file dims values expectedElementType =
  case expectedElementType of
    DatasetRealType {} -> do
      return $ Forced $ IRatTensor (mapTensor (Finite . toRational) (toTensor dims values))
    _ -> do
      throwError [DatasetTypeMismatch decl file datasetType (fromDatasetElementType expectedElementType) "Rat"]

intElemParser ::
  forall m.
  (MonadExpandResources m) =>
  DeclProvenance ->
  GluedType Builtin ->
  FilePath ->
  ElemParser m Int
intElemParser decl datasetType file dims values expectedElementType = do
  case expectedElementType of
    DatasetIndexType dim -> do
      forcedDim <- (runFreshNameBoundContextT $ forceThunk dim :: m (ForcedValue Builtin))
      case forcedDim of
        INatLiteral n -> do
          let invalid = Vector.filter (\value -> value < 0 || n <= value) values
          if Vector.null invalid
            then return $ Forced $ IIndexTensorLiteral (toTensor dims values) dim
            else throwError [DatasetInvalidIndex decl file (Vector.head invalid) n]
        _ -> throwError [DatasetTypeVariableSizeIndex decl datasetType forcedDim]
    DatasetNatType {} -> do
      let invalid = Vector.filter (< 0) values
      if Vector.null invalid
        then return $ Forced $ INatTensor (toTensor dims values)
        else throwError [DatasetInvalidNat decl file (Vector.head invalid)]
    _ ->
      throwError [DatasetTypeMismatch decl file datasetType (fromDatasetElementType expectedElementType) "Int"]

-- | Split data by the first dimension of the C-Array.
partitionData :: (Vector.Unbox a) => Int -> TensorShape -> Vector a -> [Vector a]
partitionData dim dims content = do
  let entrySize = product dims
  i <- [0 .. dim - 1]
  return $ Vector.slice (i * entrySize) entrySize content

toTensor :: (Eq a, Vector.Unbox a) => TensorShape -> Vector a -> Tensor a
toTensor shape values = Tensor.fromVector shape (V.convert values)

variableSizeError :: (MonadError (NonEmpty ResourceError) m) => ParseContext m a -> UnforcedType Builtin -> m b
variableSizeError ParseContext {..} dim =
  throwError [DatasetVariableSizeTensor declProv expectedDatasetType dim]

dimensionMismatchError :: (MonadError (NonEmpty ResourceError) m) => ParseContext m a -> m b
dimensionMismatchError ParseContext {..} =
  throwError [DatasetDimensionsMismatch declProv datasetFile expectedDatasetType actualDims]
