{-# LANGUAGE ScopedTypeVariables #-}

-- | LLFileSystem (VFS) replacement — asset I/O by UUID.
--
-- The Virtual File System maps asset IDs (UUID + type) to cache
-- files and provides read/write/seek operations. This replaces
-- the old VFS and the newer LLFileSystem from llfilesystem.

module FSVFS
  ( -- * VFS handle
    VFSHandle(..)
  , VFSState(..)

    -- * Open/close
  , vfsOpen
  , vfsClose

    -- * I/O operations
  , vfsRead
  , vfsWrite
  , vfsSeek
  , vfsTell
  , vfsEof
  , vfsGetSize
  , vfsGetMaxSize

    -- * Static operations
  , vfsExists
  , vfsRemove
  , vfsRename
  , vfsGetFileSize
  ) where

import FSTypes (UUID, AssetType, FileMode(..))
import FSDiskCache (metaDataToFilepath)

import System.IO
  ( Handle, IOMode(..), SeekMode(..)
  , openBinaryFile, hClose, hSeek, hTell
  , hIsEOF, hFileSize )
import System.Directory
  ( doesFileExist, removeFile, renameFile
  , createDirectoryIfMissing, getFileSize
  )
import System.FilePath (takeDirectory)
import qualified Data.ByteString as BS
import Data.IORef
import Control.Exception (catch, SomeException)

------------------------------------------------------------------------
-- VFS types
------------------------------------------------------------------------

-- | Mutable VFS handle state.
data VFSState = VFSState
  { vsHandle       :: Maybe Handle
  , vsFilePath     :: FilePath
  , vsLastBytesRead :: Int
  } deriving (Show)

-- | Opaque VFS handle wrapping an IORef for mutation.
newtype VFSHandle = VFSHandle { unVFSHandle :: IORef VFSState }

------------------------------------------------------------------------
-- Open / Close
------------------------------------------------------------------------

-- | Open a VFS file by UUID + asset type.
-- Creates the cache subdirectory if needed.
vfsOpen :: UUID -> AssetType -> FileMode -> FilePath -> IO (Maybe VFSHandle)
vfsOpen uuid assetType mode cacheDir = do
  let path = metaDataToFilepath uuid assetType cacheDir
      ioMode = fileModeToIOMode mode
  -- Ensure parent directory exists for writes
  case mode of
    FM_WRITE      -> createDirectoryIfMissing True (takeDirectory path)
    FM_READ_WRITE -> createDirectoryIfMissing True (takeDirectory path)
    FM_APPEND     -> createDirectoryIfMissing True (takeDirectory path)
    FM_READ       -> return ()
  -- Check file exists for read-only mode
  case mode of
    FM_READ -> do
      exists <- doesFileExist path
      if exists
        then openHandle path ioMode
        else return Nothing
    _ -> openHandle path ioMode
  where
    openHandle path ioMode = do
      mh <- (Just <$> openBinaryFile path ioMode)
              `catch` \(_ :: SomeException) -> return Nothing
      case mh of
        Nothing -> return Nothing
        Just h -> do
          ref <- newIORef VFSState
            { vsHandle = Just h
            , vsFilePath = path
            , vsLastBytesRead = 0
            }
          return (Just (VFSHandle ref))

-- | Close a VFS handle.
vfsClose :: VFSHandle -> IO ()
vfsClose (VFSHandle ref) = do
  st <- readIORef ref
  case vsHandle st of
    Just h -> do
      hClose h `catch` \(_ :: SomeException) -> return ()
      writeIORef ref st { vsHandle = Nothing }
    Nothing -> return ()

------------------------------------------------------------------------
-- I/O operations
------------------------------------------------------------------------

-- | Read up to n bytes. Returns the bytes read.
vfsRead :: VFSHandle -> Int -> IO BS.ByteString
vfsRead (VFSHandle ref) n = do
  st <- readIORef ref
  case vsHandle st of
    Nothing -> return BS.empty
    Just h -> do
      bs <- BS.hGet h n `catch` \(_ :: SomeException) -> return BS.empty
      writeIORef ref st { vsLastBytesRead = BS.length bs }
      return bs

-- | Write bytes to the VFS file.
vfsWrite :: VFSHandle -> BS.ByteString -> IO Int
vfsWrite (VFSHandle ref) bs = do
  st <- readIORef ref
  case vsHandle st of
    Nothing -> return 0
    Just h -> do
      BS.hPut h bs `catch` \(_ :: SomeException) -> return ()
      return (BS.length bs)

-- | Seek within the VFS file.
vfsSeek :: VFSHandle -> Integer -> SeekMode -> IO ()
vfsSeek (VFSHandle ref) offset seekMode = do
  st <- readIORef ref
  case vsHandle st of
    Nothing -> return ()
    Just h  -> hSeek h seekMode offset
                 `catch` \(_ :: SomeException) -> return ()

-- | Get current position in the file.
vfsTell :: VFSHandle -> IO Integer
vfsTell (VFSHandle ref) = do
  st <- readIORef ref
  case vsHandle st of
    Nothing -> return 0
    Just h  -> hTell h `catch` \(_ :: SomeException) -> return 0

-- | Check if at end of file.
vfsEof :: VFSHandle -> IO Bool
vfsEof (VFSHandle ref) = do
  st <- readIORef ref
  case vsHandle st of
    Nothing -> return True
    Just h  -> hIsEOF h `catch` \(_ :: SomeException) -> return True

-- | Get the file size.
vfsGetSize :: VFSHandle -> IO Integer
vfsGetSize (VFSHandle ref) = do
  st <- readIORef ref
  case vsHandle st of
    Nothing -> return 0
    Just h  -> hFileSize h `catch` \(_ :: SomeException) -> return 0

-- | Get max file size (same as current size for disk-backed files).
vfsGetMaxSize :: VFSHandle -> IO Integer
vfsGetMaxSize = vfsGetSize

------------------------------------------------------------------------
-- Static operations
------------------------------------------------------------------------

-- | Check if a cached asset file exists.
vfsExists :: UUID -> AssetType -> FilePath -> IO Bool
vfsExists uuid assetType cacheDir =
  doesFileExist (metaDataToFilepath uuid assetType cacheDir)

-- | Remove a cached asset file.
vfsRemove :: UUID -> AssetType -> FilePath -> IO ()
vfsRemove uuid assetType cacheDir = do
  let path = metaDataToFilepath uuid assetType cacheDir
  removeFile path `catch` \(_ :: SomeException) -> return ()

-- | Rename a cached asset file (change UUID and/or type).
vfsRename :: UUID -> AssetType -> UUID -> AssetType -> FilePath -> IO ()
vfsRename oldUUID oldType newUUID newType cacheDir = do
  let oldPath = metaDataToFilepath oldUUID oldType cacheDir
      newPath = metaDataToFilepath newUUID newType cacheDir
  createDirectoryIfMissing True (takeDirectory newPath)
  renameFile oldPath newPath `catch` \(_ :: SomeException) -> return ()

-- | Get the size of a cached asset file.
vfsGetFileSize :: UUID -> AssetType -> FilePath -> IO Integer
vfsGetFileSize uuid assetType cacheDir = do
  let path = metaDataToFilepath uuid assetType cacheDir
  exists <- doesFileExist path
  if exists
    then getFileSize path `catch` \(_ :: SomeException) -> return 0
    else return 0

------------------------------------------------------------------------
-- Internal helpers
------------------------------------------------------------------------

-- | Convert FileMode to System.IO.IOMode.
fileModeToIOMode :: FileMode -> IOMode
fileModeToIOMode FM_READ       = ReadMode
fileModeToIOMode FM_WRITE      = WriteMode
fileModeToIOMode FM_READ_WRITE = ReadWriteMode
fileModeToIOMode FM_APPEND     = AppendMode
