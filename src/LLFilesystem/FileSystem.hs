-- | File system abstraction.
-- Replaces llfilesystem.h. UUID+AssetType-based file addressing.
module LLFilesystem.FileSystem
  ( LLFileSystem(..)
  , newFileSystem
  , fsRead
  , fsWrite
  , fsSeek
  , fsTell
  , fsGetSize
  , fsEof
  , pattern FS_READ
  , pattern FS_WRITE
  , pattern FS_READ_WRITE
  , pattern FS_APPEND
  ) where

import Data.Word (Word32)
import Data.IORef
import qualified Data.ByteString as BS
import LLCommon.UUID (LLUUID)
import LLCommon.AssetType (LLAssetType)

-- | File access modes.
pattern FS_READ :: Word32
pattern FS_READ = 0x00000001

pattern FS_WRITE :: Word32
pattern FS_WRITE = 0x00000002

pattern FS_READ_WRITE :: Word32
pattern FS_READ_WRITE = 0x00000003

pattern FS_APPEND :: Word32
pattern FS_APPEND = 0x00000006

-- | File system handle state.
data LLFileSystem = LLFileSystem
  { fsFileID    :: !LLUUID
  , fsFileType  :: !LLAssetType
  , fsMode      :: !Word32
  , fsPosition  :: !(IORef Int)
  , fsBytesRead :: !(IORef Int)
  }

-- | Create a new file system handle.
newFileSystem :: LLUUID -> LLAssetType -> Word32 -> IO LLFileSystem
newFileSystem fileID fileType mode = do
  posRef  <- newIORef 0
  readRef <- newIORef 0
  return LLFileSystem
    { fsFileID    = fileID
    , fsFileType  = fileType
    , fsMode      = mode
    , fsPosition  = posRef
    , fsBytesRead = readRef
    }

-- | Read bytes from the file. Returns bytes actually read.
-- Stub: actual disk I/O deferred to FFI integration.
fsRead :: LLFileSystem -> Int -> IO BS.ByteString
fsRead fs bytes = do
  writeIORef (fsBytesRead fs) bytes
  pos <- readIORef (fsPosition fs)
  writeIORef (fsPosition fs) (pos + bytes)
  return $ BS.replicate bytes 0

-- | Write bytes to the file. Returns success.
-- Stub: actual disk I/O deferred to FFI integration.
fsWrite :: LLFileSystem -> BS.ByteString -> IO Bool
fsWrite fs bs = do
  pos <- readIORef (fsPosition fs)
  writeIORef (fsPosition fs) (pos + BS.length bs)
  return True

-- | Seek to position in file.
fsSeek :: LLFileSystem -> Int -> IO Bool
fsSeek fs offset = do
  writeIORef (fsPosition fs) offset
  return True

-- | Get current position in file.
fsTell :: LLFileSystem -> IO Int
fsTell fs = readIORef (fsPosition fs)

-- | Get file size. Stub returns 0.
fsGetSize :: LLFileSystem -> IO Int
fsGetSize _fs = return 0

-- | Check if at end of file.
fsEof :: LLFileSystem -> IO Bool
fsEof fs = do
  pos  <- readIORef (fsPosition fs)
  size <- fsGetSize fs
  return (pos >= size)
