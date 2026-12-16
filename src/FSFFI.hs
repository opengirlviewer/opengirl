{-# LANGUAGE ForeignFunctionInterface #-}

-- | FFI bridge for the llfilesystem replacement.
--
-- Exports C-callable functions matching the LLDir, LLFileSystem,
-- LLDiskCache, and LLDirIterator interfaces that newview/ calls.
--
-- Global state: DirConfig is held in an IORef, initialized once
-- via lldir_init. All path queries read from this config.

module FSFFI where

import Foreign
import Foreign.C.Types
import Foreign.C.String
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as BS
import System.IO (SeekMode(..))

import FSTypes
import FSDir
import FSDiskCache
import FSVFS
import FSDirIterator

-- ====================================================================
-- Global state
-- ====================================================================

-- | Global directory config, initialized by lldir_init.
{-# NOINLINE globalDirConfig #-}
globalDirConfig :: IORef DirConfig
globalDirConfig = unsafePerformIO $ newIORef defaultDirConfig

-- | Global cache config, initialized by lldir_init.
{-# NOINLINE globalCacheConfig #-}
globalCacheConfig :: IORef CacheConfig
globalCacheConfig = unsafePerformIO $ newIORef (defaultCacheConfig "")

-- ====================================================================
-- Initialization
-- ====================================================================

-- | @void lldir_init(const char* app_name, const char* exec_dir)@
foreign export ccall lldir_init :: CString -> CString -> IO ()

lldir_init :: CString -> CString -> IO ()
lldir_init appNamePtr execDirPtr = do
  appName <- peekCString appNamePtr
  execDir <- peekCString execDirPtr
  dc <- initDirConfig appName execDir
  writeIORef globalDirConfig dc
  writeIORef globalCacheConfig (defaultCacheConfig (dcCacheDir dc))

-- | @void lldir_shutdown(void)@
foreign export ccall lldir_shutdown :: IO ()

lldir_shutdown :: IO ()
lldir_shutdown = return ()

-- ====================================================================
-- Path resolution
-- ====================================================================

-- | @const char* lldir_get_expanded_filename(int path_type, const char* filename)@
--
-- Returns a newly allocated C string. Caller must free.
foreign export ccall lldir_get_expanded_filename :: CInt -> CString -> IO CString

lldir_get_expanded_filename :: CInt -> CString -> IO CString
lldir_get_expanded_filename pathTypeInt filenamePtr = do
  dc <- readIORef globalDirConfig
  filename <- peekCString filenamePtr
  let pathType = intToELLPath (fromIntegral pathTypeInt)
      result = getExpandedFilename dc pathType filename
  newCString result

-- | @const char* lldir_get_expanded_filename2(int path_type, const char* subdir, const char* filename)@
foreign export ccall lldir_get_expanded_filename2 :: CInt -> CString -> CString -> IO CString

lldir_get_expanded_filename2 :: CInt -> CString -> CString -> IO CString
lldir_get_expanded_filename2 pathTypeInt subdirPtr filenamePtr = do
  dc <- readIORef globalDirConfig
  subdir <- peekCString subdirPtr
  filename <- peekCString filenamePtr
  let pathType = intToELLPath (fromIntegral pathTypeInt)
      result = getExpandedFilename2 dc pathType subdir filename
  newCString result

-- ====================================================================
-- Path queries
-- ====================================================================

-- | @const char* lldir_get_cache_dir(void)@
foreign export ccall lldir_get_cache_dir :: IO CString

lldir_get_cache_dir :: IO CString
lldir_get_cache_dir = do
  dc <- readIORef globalDirConfig
  newCString (getCacheDir dc)

-- | @const char* lldir_get_temp_dir(void)@
foreign export ccall lldir_get_temp_dir :: IO CString

lldir_get_temp_dir :: IO CString
lldir_get_temp_dir = do
  dc <- readIORef globalDirConfig
  newCString (getTempDir dc)

-- | @const char* lldir_get_executable_dir(void)@
foreign export ccall lldir_get_executable_dir :: IO CString

lldir_get_executable_dir :: IO CString
lldir_get_executable_dir = do
  dc <- readIORef globalDirConfig
  newCString (getExecutableDir dc)

-- | @const char* lldir_get_user_app_dir(void)@
foreign export ccall lldir_get_user_app_dir :: IO CString

lldir_get_user_app_dir :: IO CString
lldir_get_user_app_dir = do
  dc <- readIORef globalDirConfig
  newCString (getOSUserAppDir dc)

-- | @const char* lldir_get_skin_dir(void)@
foreign export ccall lldir_get_skin_dir :: IO CString

lldir_get_skin_dir :: IO CString
lldir_get_skin_dir = do
  dc <- readIORef globalDirConfig
  newCString (getSkinDir dc)

-- | @const char* lldir_get_dump_dir(void)@
foreign export ccall lldir_get_dump_dir :: IO CString

lldir_get_dump_dir :: IO CString
lldir_get_dump_dir = do
  dc <- readIORef globalDirConfig
  newCString (getDumpDir dc)

-- ====================================================================
-- Path manipulation
-- ====================================================================

-- | @const char* lldir_get_base_filename(const char* path, int strip_exten)@
foreign export ccall lldir_get_base_filename :: CString -> CInt -> IO CString

lldir_get_base_filename :: CString -> CInt -> IO CString
lldir_get_base_filename pathPtr stripInt = do
  path <- peekCString pathPtr
  newCString (getBaseFileName path (stripInt /= 0))

-- | @const char* lldir_get_dir_name(const char* path)@
foreign export ccall lldir_get_dir_name :: CString -> IO CString

lldir_get_dir_name :: CString -> IO CString
lldir_get_dir_name pathPtr = do
  path <- peekCString pathPtr
  newCString (getDirName path)

-- | @const char* lldir_get_extension(const char* path)@
foreign export ccall lldir_get_extension :: CString -> IO CString

lldir_get_extension :: CString -> IO CString
lldir_get_extension pathPtr = do
  path <- peekCString pathPtr
  newCString (getExtension path)

-- ====================================================================
-- File operations
-- ====================================================================

-- | @int lldir_file_exists(const char* path)@
foreign export ccall lldir_file_exists :: CString -> IO CInt

lldir_file_exists :: CString -> IO CInt
lldir_file_exists pathPtr = do
  path <- peekCString pathPtr
  exists <- fileExists path
  return (if exists then 1 else 0)

-- | @int lldir_count_files(const char* dir, const char* mask)@
foreign export ccall lldir_count_files :: CString -> CString -> IO CInt

lldir_count_files :: CString -> CString -> IO CInt
lldir_count_files dirPtr maskPtr = do
  dir <- peekCString dirPtr
  mask <- peekCString maskPtr
  count <- countFilesInDir dir mask
  return (fromIntegral count)

-- | @void lldir_delete_files(const char* dir, const char* mask)@
foreign export ccall lldir_delete_files :: CString -> CString -> IO ()

lldir_delete_files :: CString -> CString -> IO ()
lldir_delete_files dirPtr maskPtr = do
  dir <- peekCString dirPtr
  mask <- peekCString maskPtr
  deleteFilesInDir dir mask

-- | @const char* lldir_get_scrubbed_filename(const char* filename)@
foreign export ccall lldir_get_scrubbed_filename :: CString -> IO CString

lldir_get_scrubbed_filename :: CString -> IO CString
lldir_get_scrubbed_filename filenamePtr = do
  filename <- peekCString filenamePtr
  newCString (scrubFileName filename)

-- ====================================================================
-- Disk cache
-- ====================================================================

-- | @const char* lldiskcache_filepath(const uint8_t* uuid16, int asset_type)@
foreign export ccall lldiskcache_filepath :: Ptr Word8 -> CInt -> IO CString

lldiskcache_filepath :: Ptr Word8 -> CInt -> IO CString
lldiskcache_filepath uuidPtr assetTypeInt = do
  uuidBytes' <- BS.packCStringLen (castPtr uuidPtr, 16)
  cc <- readIORef globalCacheConfig
  let uuid = UUID uuidBytes'
      at = intToAssetType (fromIntegral assetTypeInt)
      path = metaDataToFilepath uuid at (ccCacheDir cc)
  newCString path

-- | @int lldiskcache_purge(void)@
foreign export ccall lldiskcache_purge :: IO CInt

lldiskcache_purge :: IO CInt
lldiskcache_purge = do
  cc <- readIORef globalCacheConfig
  count <- purgeCache cc
  return (fromIntegral count)

-- | @void lldiskcache_clear(void)@
foreign export ccall lldiskcache_clear :: IO ()

lldiskcache_clear :: IO ()
lldiskcache_clear = do
  cc <- readIORef globalCacheConfig
  clearCache cc

-- ====================================================================
-- VFS (LLFileSystem)
-- ====================================================================

-- | @void* llfs_open(const uint8_t* uuid16, int asset_type, int mode)@
-- Returns an opaque handle (StablePtr), or NULL on failure.
foreign export ccall llfs_open :: Ptr Word8 -> CInt -> CInt -> IO (Ptr ())

llfs_open :: Ptr Word8 -> CInt -> CInt -> IO (Ptr ())
llfs_open uuidPtr assetTypeInt modeInt = do
  uuidBytes' <- BS.packCStringLen (castPtr uuidPtr, 16)
  cc <- readIORef globalCacheConfig
  let uuid = UUID uuidBytes'
      at = intToAssetType (fromIntegral assetTypeInt)
      mode = intToFileMode (fromIntegral modeInt)
  mh <- vfsOpen uuid at mode (ccCacheDir cc)
  case mh of
    Nothing -> return nullPtr
    Just h  -> castStablePtrToPtr <$> newStablePtr h

-- | @void llfs_close(void* handle)@
foreign export ccall llfs_close :: Ptr () -> IO ()

llfs_close :: Ptr () -> IO ()
llfs_close ptr
  | ptr == nullPtr = return ()
  | otherwise = do
      let sp = castPtrToStablePtr ptr :: StablePtr VFSHandle
      h <- deRefStablePtr sp
      vfsClose h
      freeStablePtr sp

-- | @int llfs_read(void* handle, uint8_t* buffer, int bytes)@
foreign export ccall llfs_read :: Ptr () -> Ptr Word8 -> CInt -> IO CInt

llfs_read :: Ptr () -> Ptr Word8 -> CInt -> IO CInt
llfs_read ptr bufPtr n
  | ptr == nullPtr = return 0
  | otherwise = do
      let sp = castPtrToStablePtr ptr :: StablePtr VFSHandle
      h <- deRefStablePtr sp
      bs <- vfsRead h (fromIntegral n)
      let len = BS.length bs
      BS.useAsCStringLen bs $ \(src, srcLen) ->
        copyBytes (castPtr bufPtr) src srcLen
      return (fromIntegral len)

-- | @int llfs_write(void* handle, const uint8_t* buffer, int bytes)@
foreign export ccall llfs_write :: Ptr () -> Ptr Word8 -> CInt -> IO CInt

llfs_write :: Ptr () -> Ptr Word8 -> CInt -> IO CInt
llfs_write ptr bufPtr n
  | ptr == nullPtr = return 0
  | otherwise = do
      let sp = castPtrToStablePtr ptr :: StablePtr VFSHandle
      h <- deRefStablePtr sp
      bs <- BS.packCStringLen (castPtr bufPtr, fromIntegral n)
      written <- vfsWrite h bs
      return (fromIntegral written)

-- | @int llfs_seek(void* handle, int offset, int origin)@
-- origin: 0=AbsoluteSeek, 1=RelativeSeek, 2=SeekFromEnd
foreign export ccall llfs_seek :: Ptr () -> CInt -> CInt -> IO CInt

llfs_seek :: Ptr () -> CInt -> CInt -> IO CInt
llfs_seek ptr offset origin
  | ptr == nullPtr = return (-1)
  | otherwise = do
      let sp = castPtrToStablePtr ptr :: StablePtr VFSHandle
      h <- deRefStablePtr sp
      let seekMode = case origin of
                       0 -> AbsoluteSeek
                       1 -> RelativeSeek
                       _ -> SeekFromEnd
      vfsSeek h (fromIntegral offset) seekMode
      return 0

-- | @int llfs_tell(void* handle)@
foreign export ccall llfs_tell :: Ptr () -> IO CInt

llfs_tell :: Ptr () -> IO CInt
llfs_tell ptr
  | ptr == nullPtr = return 0
  | otherwise = do
      let sp = castPtrToStablePtr ptr :: StablePtr VFSHandle
      h <- deRefStablePtr sp
      pos <- vfsTell h
      return (fromIntegral pos)

-- | @int llfs_eof(void* handle)@
foreign export ccall llfs_eof :: Ptr () -> IO CInt

llfs_eof :: Ptr () -> IO CInt
llfs_eof ptr
  | ptr == nullPtr = return 1
  | otherwise = do
      let sp = castPtrToStablePtr ptr :: StablePtr VFSHandle
      h <- deRefStablePtr sp
      eof <- vfsEof h
      return (if eof then 1 else 0)

-- | @int llfs_get_size(void* handle)@
foreign export ccall llfs_get_size :: Ptr () -> IO CInt

llfs_get_size :: Ptr () -> IO CInt
llfs_get_size ptr
  | ptr == nullPtr = return 0
  | otherwise = do
      let sp = castPtrToStablePtr ptr :: StablePtr VFSHandle
      h <- deRefStablePtr sp
      sz <- vfsGetSize h
      return (fromIntegral sz)

-- | @int llfs_exists(const uint8_t* uuid16, int asset_type)@
foreign export ccall llfs_exists :: Ptr Word8 -> CInt -> IO CInt

llfs_exists :: Ptr Word8 -> CInt -> IO CInt
llfs_exists uuidPtr assetTypeInt = do
  uuidBytes' <- BS.packCStringLen (castPtr uuidPtr, 16)
  cc <- readIORef globalCacheConfig
  let uuid = UUID uuidBytes'
      at = intToAssetType (fromIntegral assetTypeInt)
  exists <- vfsExists uuid at (ccCacheDir cc)
  return (if exists then 1 else 0)

-- | @void llfs_remove(const uint8_t* uuid16, int asset_type)@
foreign export ccall llfs_remove :: Ptr Word8 -> CInt -> IO ()

llfs_remove :: Ptr Word8 -> CInt -> IO ()
llfs_remove uuidPtr assetTypeInt = do
  uuidBytes' <- BS.packCStringLen (castPtr uuidPtr, 16)
  cc <- readIORef globalCacheConfig
  let uuid = UUID uuidBytes'
      at = intToAssetType (fromIntegral assetTypeInt)
  vfsRemove uuid at (ccCacheDir cc)

-- ====================================================================
-- Directory iterator
-- ====================================================================

-- | @void* lldiriter_new(const char* dir, const char* glob)@
foreign export ccall lldiriter_new :: CString -> CString -> IO (Ptr ())

lldiriter_new :: CString -> CString -> IO (Ptr ())
lldiriter_new dirPtr globPtr = do
  dir <- peekCString dirPtr
  glob <- peekCString globPtr
  iter <- newDirIterator dir glob
  castStablePtrToPtr <$> newStablePtr iter

-- | @int lldiriter_next(void* iter, char* fname_buf, int buf_size)@
-- Returns 1 if a match was found (copied to fname_buf), 0 if exhausted.
foreign export ccall lldiriter_next :: Ptr () -> CString -> CInt -> IO CInt

lldiriter_next :: Ptr () -> CString -> CInt -> IO CInt
lldiriter_next ptr bufPtr bufSize
  | ptr == nullPtr = return 0
  | otherwise = do
      let sp = castPtrToStablePtr ptr :: StablePtr DirIterator
      iter <- deRefStablePtr sp
      mf <- dirIterNext iter
      case mf of
        Nothing -> return 0
        Just f -> do
          -- Copy filename to buffer (truncated to bufSize - 1)
          let truncated = take (fromIntegral bufSize - 1) f
          withCStringLen truncated $ \(src, len) -> do
            copyBytes bufPtr src len
            pokeElemOff bufPtr len (0 :: CChar)
          return 1

-- | @void lldiriter_free(void* iter)@
foreign export ccall lldiriter_free :: Ptr () -> IO ()

lldiriter_free :: Ptr () -> IO ()
lldiriter_free ptr
  | ptr == nullPtr = return ()
  | otherwise = freeStablePtr (castPtrToStablePtr ptr :: StablePtr DirIterator)

-- ====================================================================
-- Enum conversions
-- ====================================================================

intToELLPath :: Int -> ELLPath
intToELLPath 0  = LL_PATH_NONE
intToELLPath 1  = LL_PATH_USER_SETTINGS
intToELLPath 2  = LL_PATH_APP_SETTINGS
intToELLPath 3  = LL_PATH_PER_SL_ACCOUNT
intToELLPath 4  = LL_PATH_CACHE
intToELLPath 5  = LL_PATH_CHARACTER
intToELLPath 6  = LL_PATH_HELP
intToELLPath 7  = LL_PATH_LOGS
intToELLPath 8  = LL_PATH_TEMP
intToELLPath 9  = LL_PATH_SKINS
intToELLPath 10 = LL_PATH_TOP_SKIN
intToELLPath 11 = LL_PATH_CHAT_LOGS
intToELLPath 12 = LL_PATH_PER_ACCOUNT_CHAT_LOGS
intToELLPath 13 = LL_PATH_USER_SKIN
intToELLPath 14 = LL_PATH_LOCAL_ASSETS
intToELLPath 15 = LL_PATH_EXECUTABLE
intToELLPath 16 = LL_PATH_DEFAULT_SKIN
intToELLPath 17 = LL_PATH_FONTS
intToELLPath 18 = LL_PATH_DUMP
intToELLPath 19 = LL_PATH_TOP_SKINTHEME
intToELLPath 20 = LL_PATH_FS_RESOURCES
intToELLPath 21 = LL_PATH_FS_SOUND_CACHE
intToELLPath _  = LL_PATH_NONE

intToAssetType :: Int -> AssetType
intToAssetType 0  = AT_TEXTURE
intToAssetType 1  = AT_SOUND
intToAssetType 2  = AT_CALLINGCARD
intToAssetType 3  = AT_LANDMARK
intToAssetType 4  = AT_SCRIPT
intToAssetType 5  = AT_CLOTHING
intToAssetType 6  = AT_OBJECT
intToAssetType 7  = AT_NOTECARD
intToAssetType 8  = AT_CATEGORY
intToAssetType 10 = AT_LSL_TEXT
intToAssetType 11 = AT_LSL_BYTECODE
intToAssetType 12 = AT_TEXTURE_TGA
intToAssetType 13 = AT_BODYPART
intToAssetType 17 = AT_SOUND_WAV
intToAssetType 18 = AT_IMAGE_TGA
intToAssetType 19 = AT_IMAGE_JPEG
intToAssetType 20 = AT_ANIMATION
intToAssetType 21 = AT_GESTURE
intToAssetType 22 = AT_SIMSTATE
intToAssetType 49 = AT_MESH
intToAssetType 40 = AT_WIDGET
intToAssetType 45 = AT_PERSON
intToAssetType 56 = AT_SETTINGS
intToAssetType 57 = AT_MATERIAL
intToAssetType 70 = AT_GLTF
intToAssetType 71 = AT_GLTF_BIN
intToAssetType _  = AT_UNKNOWN

intToFileMode :: Int -> FileMode
intToFileMode 0 = FM_READ
intToFileMode 1 = FM_WRITE
intToFileMode 2 = FM_READ_WRITE
intToFileMode 3 = FM_APPEND
intToFileMode _ = FM_READ
