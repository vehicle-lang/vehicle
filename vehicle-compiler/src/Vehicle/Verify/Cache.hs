-- | The layout of a cache, which holds the output of compiling a specification
-- for verification, for search, or for both.
--
-- Each backend owns a fixed set of files in the cache: its index and other
-- files in the root of the cache, and some of the files in the folder of each
-- property. Compiling for a backend replaces only the files that it owns, so
-- that compiling for one backend does not remove the output of the other.
--
-- The file names must be kept in sync with `vehicle_lang/common/_cache.py` in
-- the Python bindings, which reads the cache and writes the results.
module Vehicle.Verify.Cache
  ( CacheBackend (..),
    cacheIndexFileName,
    witnessPredicatesFileName,
    searchProgramFileName,
    networksFolderName,
    propertyFolder,
    propertyPlanFileName,
    queryFileName,
    searchTreeFileName,
    prepareCacheFolder,
  )
where

import Control.Monad (filterM, unless, when)
import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (MonadIO (..))
import Data.Char (isDigit)
import Data.Foldable (for_)
import Data.List (isPrefixOf, isSuffixOf, stripPrefix)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, removeDirectory)
import System.FilePath ((<.>), (</>))
import Vehicle.Compile.Error (BackendError (..), MonadBackend)
import Vehicle.Prelude.IO (removeFileIfExists)
import Vehicle.Verify.Core (PropertyAddress, QueryAddress (..), calculatePropertyFilePrefix)

-- | The backends whose output can be stored in a cache.
data CacheBackend
  = VerificationBackend
  | SearchBackend
  deriving stock (Eq, Show, Enum, Bounded)

--------------------------------------------------------------------------------
-- Files in the root of the cache

-- | An empty file that marks the folder as a cache. It is written before any
-- other file, so that a cache can be recompiled even if the compiler was
-- killed, e.g. as compiling was cancelled, before it wrote the index.
cacheMarkerFileName :: FilePath -> FilePath
cacheMarkerFileName cache = cache </> ".vcl-cache"

-- | The index of the backend's output: the properties, and the resources used
-- to compile them.
cacheIndexFileName :: CacheBackend -> FilePath -> FilePath
cacheIndexFileName backend cache = cache </> cacheIndexFile backend

cacheIndexFile :: CacheBackend -> FilePath
cacheIndexFile = \case
  VerificationBackend -> ".vcl-cache-index"
  SearchBackend -> ".vcl-search-index"

-- | The program containing the functions that check the results of the
-- solver for each query set.
witnessPredicatesFileName :: FilePath -> FilePath
witnessPredicatesFileName cache = cache </> witnessPredicatesFile

witnessPredicatesFile :: FilePath
witnessPredicatesFile = ".vcl-witness-predicates"

-- | The program containing the declarations searched for each property.
searchProgramFileName :: FilePath -> FilePath
searchProgramFileName cache = cache </> searchProgramFile

searchProgramFile :: FilePath
searchProgramFile = ".vcl-search-program"

-- | The folder of the networks that were converted to ONNX in order to be
-- verified, e.g. from PyTorch models passed to the Python bindings. It is
-- written by the Python bindings before the specification is compiled, as the
-- queries refer to the networks in it, and so no backend owns it.
networksFolderName :: FilePath -> FilePath
networksFolderName cache = cache </> networksFolder

networksFolder :: FilePath
networksFolder = ".vcl-networks"

-- | The files in the root of the cache that the backend owns, starting with
-- the index.
backendRootFiles :: CacheBackend -> [FilePath]
backendRootFiles backend =
  cacheIndexFile backend : case backend of
    VerificationBackend -> [witnessPredicatesFile]
    SearchBackend -> [searchProgramFile]

--------------------------------------------------------------------------------
-- Files in the folder of each property

-- | The folder in the cache that holds the files of the property.
propertyFolder :: FilePath -> PropertyAddress -> FilePath
propertyFolder cache address = cache </> calculatePropertyFilePrefix address

-- | The plan for verifying the property using its queries.
propertyPlanFileName :: FilePath -> PropertyAddress -> FilePath
propertyPlanFileName cache address = propertyFolder cache address </> propertyPlanFile

propertyPlanFile :: FilePath
propertyPlanFile = "plan.vcl-plan"

-- | A query used to verify a property.
queryFileName :: FilePath -> QueryAddress -> FilePath
queryFileName cache (QueryAddress address queryID) =
  propertyFolder cache address </> queryFilePrefix <> show queryID <.> queryFileExtension

queryFilePrefix :: FilePath
queryFilePrefix = "query"

queryFileExtension :: FilePath
queryFileExtension = "txt"

-- | Whether the file is a query, e.g. `query1.txt`, or the translation of one
-- to the format of a particular solver, e.g. `query1.marabou.txt`, which is
-- written by the Python bindings when the query is verified.
isQueryFile :: FilePath -> Bool
isQueryFile file = case stripPrefix queryFilePrefix file of
  Nothing -> False
  Just queryIDAndExtensions -> do
    let (queryID, extensions) = span isDigit queryIDAndExtensions
    not (null queryID)
      && "." `isPrefixOf` extensions
      && ("." <> queryFileExtension) `isSuffixOf` extensions

-- | The boolean structure of the property, whose query sets are searched.
searchTreeFileName :: FilePath -> PropertyAddress -> FilePath
searchTreeFileName cache address = propertyFolder cache address </> searchTreeFile

searchTreeFile :: FilePath
searchTreeFile = "search.vcl-search"

-- | The result of the property, which is written by the Python bindings after
-- the property has been verified or searched.
propertyResultFile :: CacheBackend -> FilePath
propertyResultFile = \case
  VerificationBackend -> "verification.vcl-result"
  SearchBackend -> "search.vcl-result"

-- | Whether the backend owns the file with the given name in the folder of a
-- property.
ownsPropertyFile :: CacheBackend -> FilePath -> Bool
ownsPropertyFile backend file =
  file == propertyResultFile backend || case backend of
    VerificationBackend -> file == propertyPlanFile || isQueryFile file
    SearchBackend -> file == searchTreeFile

--------------------------------------------------------------------------------
-- Preparing the cache

-- | Prepares the folder for the output of the backend. If the folder already
-- contains a cache then the files that the backend owns are deleted, as
-- otherwise the results of an earlier run would be left in it and could be
-- mistaken for those of the new output, but the files of the other backend
-- are kept. To avoid deleting the user's files, any other folder that
-- contains anything but the folder of converted networks is rejected.
prepareCacheFolder :: (MonadIO m, MonadBackend m) => CacheBackend -> FilePath -> m ()
prepareCacheFolder backend cache = do
  exists <- liftIO $ doesPathExist cache
  when exists $ do
    isDirectory <- liftIO $ doesDirectoryExist cache
    unless isDirectory $ throwError [OutputFolderNotAVerificationCache cache]
    -- Caches compiled by earlier versions have an index but no marker.
    let indexFiles = fmap (`cacheIndexFileName` cache) ([minBound .. maxBound] :: [CacheBackend])
    isCache <- liftIO $ or <$> traverse doesFileExist (cacheMarkerFileName cache : indexFiles)
    isEmpty <- liftIO $ all (== networksFolder) <$> listDirectory cache
    unless (isCache || isEmpty) $ throwError [OutputFolderNotAVerificationCache cache]
  liftIO $ do
    createDirectoryIfMissing True cache
    writeFile (cacheMarkerFileName cache) ""
    removeBackendFiles backend cache

-- | Deletes the files that the backend owns. The index is deleted first, so
-- that an interrupted deletion never leaves an index that refers to files that
-- have been deleted. The files that it does leave are deleted when the cache
-- is next compiled.
removeBackendFiles :: CacheBackend -> FilePath -> IO ()
removeBackendFiles backend cache = do
  for_ (backendRootFiles backend) $ \file ->
    removeFileIfExists (cache </> file)
  entries <- filter (/= networksFolder) <$> listDirectory cache
  folders <- filterM doesDirectoryExist (fmap (cache </>) entries)
  for_ folders $ \folder -> do
    files <- listDirectory folder
    for_ (filter (ownsPropertyFile backend) files) $ \file ->
      removeFileIfExists (folder </> file)
    remaining <- listDirectory folder
    when (null remaining) $ removeDirectory folder
