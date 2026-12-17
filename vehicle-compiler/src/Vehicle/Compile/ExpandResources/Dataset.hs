module Vehicle.Compile.ExpandResources.Dataset
  ( readDatasetFile,
    inferDatasetSizes,
    parseDataset,
  )
where

import Control.Monad (forM_, guard, zipWithM)
import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (MonadIO)
import Data.IDX (IDXData)
import Data.List (uncons)
import Data.Maybe (fromMaybe)
import System.FilePath (takeExtension)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.ExpandResources.Dataset.IDX (decodeIDXFile, idxShape, readIDX)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (DatasetType (..), traverseDatasetType)
import Vehicle.Compile.Resource.Extract (getDatasetType)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Tensor (TensorShape)

--------------------------------------------------------------------------------
-- Dataset parsing

-- | Reads the file, first checking that its format is supported. IDX is
-- currently the only format that is.
readDatasetFile ::
  (MonadIO m, MonadExpandResources m) =>
  DeclProvenance ->
  FilePath ->
  m IDXData
readDatasetFile decl@(ident, _) filePath = case takeExtension filePath of
  ".idx" -> do
    logDebug MinDetail $ "Reading" <+> squotes (pretty ident)
    decodeIDXFile decl filePath =<< readResourceFile decl Dataset filePath
  ext -> throwError [UnsupportedResourceFormat decl Dataset ext]

-- | Checks the data against the type of the dataset, and converts it to a value.
parseDataset ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  FilePath ->
  IDXData ->
  m (Thunk Builtin)
parseDataset decl expectedType filePath idxData = do
  datasetType <- getDatasetType $ Unforced emptyBoundEnv expectedType
  readIDX filePath idxData decl expectedType datasetType

--------------------------------------------------------------------------------
-- Inferring the values of parameters

-- | Infers the values of the inferable parameters that are used as the sizes of
-- the dataset's dimensions from the shape of its data, throwing an error if they
-- contradict values that have already been inferred. Does nothing if the shape
-- is not compatible with the dataset's type, which is reported by `parseDataset`.
inferDatasetSizes ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  IDXData ->
  m ()
inferDatasetSizes decl expectedType idxData = do
  datasetType <- getDatasetType $ Unforced emptyBoundEnv expectedType
  datasetDims <- traverseDatasetType getResourceDim getResourceDims datasetType
  forM_ (fromMaybe [] (alignDataset datasetDims (idxShape idxData))) $ \case
    (InferableDim param, size) -> noteInferredValue param (decl, Dataset, size)
    _ -> return ()

-- | Pairs up the dimensions in the type of a dataset with those of its data, or
-- returns `Nothing` if they are not compatible.
alignDataset :: DatasetType ResourceDim ResourceDims -> TensorShape -> Maybe [(ResourceDim, Int)]
alignDataset datasetType shape = case datasetType of
  DatasetElementType {} -> Just []
  DatasetTensorType _ maybeDims -> do
    dims <- maybeDims
    guard (length dims == length shape)
    zipWithM alignDim dims shape
  DatasetListType tElem -> do
    (_, elemShape) <- uncons shape
    alignDataset tElem elemShape
  DatasetVectorType tElem dim -> do
    (size, elemShape) <- uncons shape
    (:) <$> alignDim dim size <*> alignDataset tElem elemShape
  DatasetRecordType _ fields -> do
    (size, fieldShape) <- uncons shape
    guard (length fields == size)
    concat <$> traverse (\(_, fieldType) -> alignDataset fieldType fieldShape) fields
  where
    alignDim :: ResourceDim -> Int -> Maybe (ResourceDim, Int)
    alignDim dim size = case dim of
      KnownDim expected | expected /= size -> Nothing
      _ -> Just (dim, size)
