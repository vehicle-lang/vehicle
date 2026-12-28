module Vehicle.Compile.ExpandResources.Dataset
  ( ProvidedFiles,
    LoadedDataset,
    findDatasetFiles,
    loadDataset,
    parseDataset,
  )
where

import Control.Applicative (ZipList (..))
import Control.Monad (forM_, guard, zipWithM)
import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (MonadIO)
import Data.Foldable (toList, traverse_)
import Data.IDX (IDXData)
import Data.List (uncons)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Map.Ordered qualified as OMap
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import System.FilePath (takeExtension)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.ExpandResources.Dataset.IDX
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource
import Vehicle.Compile.Resource.Extract (getDatasetLayout)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Tensor (TensorShape)

getDatasetFileLayout ::
  (MonadExpandResources m) =>
  Identifier ->
  Type Builtin ->
  m (DatasetLayout (Thunk Builtin) (DatasetFile (Thunk Builtin) (Thunk Builtin)))
getDatasetFileLayout ident typ =
  datasetFileLayout (nameOf ident) <$> getDatasetLayout (Unforced emptyBoundEnv typ)

--------------------------------------------------------------------------------
-- Finding the files

-- | The paths of the files provided for a dataset.
data ProvidedFiles
  = -- | All of the files, along with the names that they were provided under.
    AllFiles (NonEmpty (Name, FilePath))
  | -- | Only some of the files. The names are those of the missing ones.
    SomeFiles (NonEmpty Name)
  | -- | A single file for a dataset whose fields must be provided separately,
    -- under the given names.
    FileForAllFields FilePath (NonEmpty Name)

-- | Finds the files provided for the dataset, returning `Nothing` if there are
-- none.
findDatasetFiles ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  m (Maybe ProvidedFiles)
findDatasetFiles decl@(ident, _) typ = do
  layout <- getDatasetFileLayout ident typ
  let names = layoutFiles (fmap fileName layout)
  files <- traverse (\name -> (name,) <$> takeProvidedValue Dataset name) names
  -- This has already been found if the dataset is stored in a single file.
  wholeFile <- takeProvidedValue Dataset (nameOf ident)
  let missing = [name | (name, Nothing) <- NonEmpty.toList files]
  case (wholeFile, traverse sequence files, missing) of
    (Just file, _, _) -> return $ Just $ FileForAllFields file names
    (Nothing, Just allFiles, _) -> return $ Just $ AllFiles allFiles
    (Nothing, Nothing, name : rest)
      | length missing < length names -> return $ Just $ SomeFiles (name :| rest)
    (Nothing, Nothing, _) -> do
      noteMissingResource $ MissingResource Dataset decl names
      return Nothing

-- | The files of a dataset, in the order in which the fields are declared.
layoutFiles :: DatasetLayout nat file -> NonEmpty file
layoutFiles = \case
  DatasetVectorType elements _ -> layoutFiles elements
  DatasetListType elements -> layoutFiles elements
  DatasetFilePerField _ fields -> layoutFiles . snd =<< fields
  DatasetSingleFile file -> file :| []

--------------------------------------------------------------------------------
-- Loading the files

-- | The paths and contents of the files of a dataset, by the names that they
-- were provided under.
type LoadedDataset = Map Name (FilePath, IDXData)

-- | Reads the files and infers the values of any inferable parameters from
-- their shapes.
loadDataset ::
  (MonadIO m, MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  ProvidedFiles ->
  m LoadedDataset
loadDataset decl@(ident, _) typ = \case
  SomeFiles missing -> throwError [DatasetFieldsNotProvided decl missing]
  FileForAllFields file names -> throwError [DatasetNeedsFilePerField decl file names]
  AllFiles files -> do
    let loadFile (name, file) = (name,) . (file,) <$> readDatasetFile decl name file
    loadedDataset <- Map.fromList . NonEmpty.toList <$> traverse loadFile files
    layout <- getDatasetFileLayout ident typ
    let shapes = fmap (\file -> (file, idxShape (snd (lookupFile loadedDataset file)))) layout
    -- Check this first, as if the fields have different numbers of values then
    -- they will also imply different values for any inferable parameter.
    checkFieldSizes decl 0 shapes
    traverse_ (inferDatasetSizes decl) shapes
    return loadedDataset

lookupFile :: LoadedDataset -> DatasetFile nat dims -> (FilePath, IDXData)
lookupFile files DatasetFile {fileName = name} = case Map.lookup name files of
  Just file -> file
  Nothing -> developerError $ "The dataset file" <+> quotePretty name <+> "has unexpectedly not been loaded"

-- | Reads the file, first checking that its format is supported. IDX is
-- currently the only format that is.
readDatasetFile ::
  (MonadIO m, MonadExpandResources m) =>
  DeclProvenance ->
  Name ->
  FilePath ->
  m IDXData
readDatasetFile decl name filePath = case takeExtension filePath of
  ".idx" -> do
    logDebug MinDetail $ "Reading" <+> quotePretty name
    decodeIDXFile decl filePath =<< readResourceFile decl Dataset name filePath
  ext -> throwError [UnsupportedResourceFormat decl Dataset ext]

-- | Checks that the files for the fields of the records contain the same number
-- of values. Does nothing if a file has too few dimensions for the containers,
-- which is reported by `parseDataset`.
checkFieldSizes ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  Int -> -- The number of containers that the layout is nested within
  DatasetLayout nat1 (DatasetFile nat2 dims, TensorShape) ->
  m ()
checkFieldSizes decl dim = \case
  DatasetVectorType elements _ -> checkContainer elements
  DatasetListType elements -> checkContainer elements
  DatasetFilePerField _ fields -> traverse_ (checkFieldSizes decl dim . snd) fields
  DatasetSingleFile {} -> return ()
  where
    checkContainer elements = do
      let sizeOf (file, shape) = (fileName file,) <$> listToMaybe (drop dim shape)
      case mapMaybe sizeOf (toList elements) of
        first : rest
          | different : _ <- filter ((/= snd first) . snd) rest ->
              throwError [DatasetFieldSizesMismatch decl dim first different]
        _ -> return ()
      checkFieldSizes decl (dim + 1) elements

--------------------------------------------------------------------------------
-- Inferring the values of parameters

-- | Infers the values of the inferable parameters that are used as the sizes of
-- the file's dimensions from the shape of its data, throwing an error if they
-- contradict values that have already been inferred. Does nothing if the shape
-- is not compatible with the file's type, which is reported by `parseDataset`.
inferDatasetSizes ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  (DatasetFile (Thunk Builtin) (Thunk Builtin), TensorShape) ->
  m ()
inferDatasetSizes decl (DatasetFile {..}, shape) = do
  containerDims <- traverse (traverse getResourceDim) containerSizes
  valueDims <- traverseDatasetType getResourceDim getResourceDims valueType
  forM_ (fromMaybe [] (alignFile containerDims valueDims shape)) $ \case
    (InferableDim param, size) -> noteInferredValue param (decl, Dataset, size)
    _ -> return ()

-- | Pairs up the dimensions in the type of a file with those of its data, or
-- returns `Nothing` if they are not compatible.
alignFile :: [Maybe ResourceDim] -> DatasetType ResourceDim ResourceDims -> TensorShape -> Maybe [(ResourceDim, Int)]
alignFile containerDims valueDims shape = case containerDims of
  [] -> alignValue valueDims shape
  maybeDim : dims -> do
    (size, elemShape) <- uncons shape
    aligned <- traverse (`alignDim` size) maybeDim
    (toList aligned <>) <$> alignFile dims valueDims elemShape

alignValue :: DatasetType ResourceDim ResourceDims -> TensorShape -> Maybe [(ResourceDim, Int)]
alignValue typ shape = case typ of
  DatasetElementType {} -> Just []
  DatasetTensorType _ maybeDims -> do
    dims <- maybeDims
    guard (length dims == length shape)
    zipWithM alignDim dims shape
  DatasetRecordType _ fields -> do
    (size, fieldShape) <- uncons shape
    guard (length fields == size)
    concat <$> traverse (\(_, fieldType) -> alignValue fieldType fieldShape) fields

alignDim :: ResourceDim -> Int -> Maybe (ResourceDim, Int)
alignDim dim size = case dim of
  KnownDim expected | expected /= size -> Nothing
  _ -> Just (dim, size)

--------------------------------------------------------------------------------
-- Parsing the files

-- | Checks the data against the type of the dataset, and converts it to a value.
parseDataset ::
  forall m.
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  LoadedDataset ->
  m (Thunk Builtin)
parseDataset decl@(ident, _) expectedType files = do
  layout <- getDatasetFileLayout ident expectedType
  let startOfFile file = do
        let (path, idxData) = lookupFile files file
        (file, openIDX decl path (fileType file) idxData)
  parseLayout decl (fmap startOfFile layout)

-- | Constructs the value of a dataset from the parts of its files that contain
-- the data for that value.
parseLayout ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  DatasetLayout (Thunk Builtin) (DatasetFile (Thunk Builtin) (Thunk Builtin), IDXSlice m) ->
  m (Thunk Builtin)
parseLayout decl@(_, p) = \case
  DatasetVectorType elements size ->
    Forced . IVecLiteral (elementType elements) size <$> parseElements (Just size) elements
  DatasetListType elements ->
    Forced . mkListExpr (elementType elements) <$> parseElements Nothing elements
  DatasetFilePerField ident fields -> do
    let parseField (name, layout) = (FieldName p name,) <$> parseLayout decl layout
    fieldValues <- traverse parseField fields
    return $ Forced $ VRecord (recordType ident) $ OMap.fromList $ NonEmpty.toList fieldValues
  DatasetSingleFile (file, contents) -> parseIDXSlice (valueType file) contents
  where
    parseElements size elements = do
      splitFiles <- traverse (traverse (splitIDXSlice size)) elements
      -- The files have already been checked to have the same number of elements.
      traverse (parseLayout decl) $ getZipList $ traverse (ZipList . sequence) splitFiles

    elementType = layoutType . fmap (valueType . fst)

-- | The type of the values with the provided layout.
layoutType :: DatasetLayout (Thunk Builtin) (DatasetType (Thunk Builtin) (Thunk Builtin)) -> Thunk Builtin
layoutType = \case
  DatasetVectorType elements size -> containerType (Just size) (layoutType elements)
  DatasetListType elements -> containerType Nothing (layoutType elements)
  DatasetFilePerField ident _ -> recordType ident
  DatasetSingleFile typ -> fromDatasetType typ

-- | The type of all the data in the file.
fileType :: DatasetFile (Thunk Builtin) (Thunk Builtin) -> Thunk Builtin
fileType DatasetFile {..} = foldr containerType (fromDatasetType valueType) containerSizes

-- | The type of a vector of the provided size, or of a list if there is none.
containerType :: Maybe (Thunk Builtin) -> Thunk Builtin -> Thunk Builtin
containerType maybeSize tElem = Forced $ case maybeSize of
  Just size -> IVectorType tElem size
  Nothing -> IListType tElem

recordType :: Identifier -> Thunk Builtin
recordType ident = Forced $ VFreeVar ident []
