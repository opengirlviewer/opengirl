{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llfilesystem — asset cache and path resolution.
module LLFilesystem.FFI where

import Foreign.C.Types
import Foreign.C.String
import Foreign.Ptr
import Foreign.Marshal.Alloc
import Data.IORef
import Data.Word (Word32, Word64)
import Data.Int (Int8)
import qualified Data.Map.Strict as Map
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID, nullUUID, uuidFromString)
import LLFilesystem.Dir
import LLFilesystem.DiskCache (metaDataToFilepath)
import LLFilesystem.DirIterator (globMatch)

-- ============================================================
-- LLDir FFI — path resolution
-- ============================================================

{-# NOINLINE globalDir #-}
globalDir :: IORef LLDir
globalDir = unsafePerformIO (newIORef defaultDir)

-- | Initialize LLDir with base paths.
foreign export ccall lldir_init :: CString -> CString -> CString -> IO ()
lldir_init :: CString -> CString -> CString -> IO ()
lldir_init appDirStr userDirStr tempDirStr = do
  appDir <- peekCString appDirStr
  userDir <- peekCString userDirStr
  tempDir <- peekCString tempDirStr
  let dir = defaultDir
        { ldAppRODataDir = appDir
        , ldOSUserDir = userDir
        , ldLindenUserDir = userDir
        , ldSkinDir = appDir ++ "/skins"
        , ldLanguage = "en"
        , ldExecutableDir = appDir
        , ldWorkingDir = "."
        , ldCacheDir = tempDir ++ "/cache"
        , ldDirDelimiter = "/"
        , ldTempDir = tempDir
        , ldOSUserAppDir = userDir
        , ldDefaultSkinDir = appDir ++ "/skins/default"
        , ldUserSkinDir = userDir ++ "/skins"
        , ldDumpDir = tempDir ++ "/dump"
        , ldDefaultCacheDir = tempDir ++ "/cache"
        , ldSkinBaseDir = appDir ++ "/skins"
        , ldOSCacheDir = tempDir ++ "/os_cache"
        }
  writeIORef globalDir dir

-- | Get expanded filename. Caller must free.
foreign export ccall lldir_get_expanded :: Word32 -> CString -> IO CString
lldir_get_expanded :: Word32 -> CString -> IO CString
lldir_get_expanded pathType filenameStr = do
  filename <- peekCString filenameStr
  dir <- readIORef globalDir
  newCString (getExpandedFilename dir (ELLPath pathType) [filename])

-- | Get dir delimiter. Caller must free.
foreign export ccall lldir_get_delimiter :: IO CString
lldir_get_delimiter :: IO CString
lldir_get_delimiter = do
  dir <- readIORef globalDir
  newCString (ldDirDelimiter dir)

-- | Get base filename from path. Caller must free.
foreign export ccall lldir_get_base_filename :: CString -> CInt -> IO CString
lldir_get_base_filename :: CString -> CInt -> IO CString
lldir_get_base_filename pathStr stripExt = do
  path <- peekCString pathStr
  newCString (getBaseFileName path (stripExt /= 0))

-- | Get directory part of path. Caller must free.
foreign export ccall lldir_get_dir_name :: CString -> IO CString
lldir_get_dir_name :: CString -> IO CString
lldir_get_dir_name pathStr = do
  path <- peekCString pathStr
  newCString (getDirName path)

-- | Get file extension. Caller must free.
foreign export ccall lldir_get_extension :: CString -> IO CString
lldir_get_extension :: CString -> IO CString
lldir_get_extension pathStr = do
  path <- peekCString pathStr
  newCString (getExtension path)

-- ============================================================
-- DiskCache FFI
-- ============================================================

-- | Convert UUID + asset type to cache filepath. Caller must free.
foreign export ccall lldiskcache_filepath :: CString -> CString -> Int8 -> IO CString
lldiskcache_filepath :: CString -> CString -> Int8 -> IO CString
lldiskcache_filepath cacheDirStr uuidStr assetType = do
  cacheDir <- peekCString cacheDirStr
  uuidS <- peekCString uuidStr
  let uuid = case uuidFromString uuidS of
               Just u  -> u
               Nothing -> nullUUID
  newCString (metaDataToFilepath cacheDir uuid assetType)

-- ============================================================
-- Glob matching
-- ============================================================

-- | Test if a filename matches a glob pattern. Returns 1/0.
foreign export ccall llfs_glob_match :: CString -> CString -> IO CInt
llfs_glob_match :: CString -> CString -> IO CInt
llfs_glob_match patStr nameStr = do
  pat <- peekCString patStr
  name <- peekCString nameStr
  pure (if globMatch pat name then 1 else 0)

-- | Free a C string allocated by lldir/llfs functions.
foreign export ccall llfs_free_string :: CString -> IO ()
llfs_free_string :: CString -> IO ()
llfs_free_string ptr = if ptr == nullPtr then pure () else free ptr
