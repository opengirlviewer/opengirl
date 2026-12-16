{-# LANGUAGE BangPatterns #-}
-- | Local disk cache for BabyGrid textures.
-- Stores decoded textures on disk so they survive viewer restarts.
module BabyGrid.DiskCache
  ( DiskCache
  , newDiskCache
  , diskCacheStore
  , diskCacheLookup
  , diskCacheHas
  , diskCacheSize
  ) where

import Data.IORef
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import System.Directory (doesFileExist, createDirectoryIfMissing, getFileSize)
import System.FilePath ((</>))
import Control.Exception (try, SomeException, toException)
import qualified Viewer.SafeFile as SF   -- [SAFEFILE] diskCacheStore off unsafe calls
import Viewer.DiskCacheCap (cacheWriteAdmitPeek)

-- | Disk-backed texture cache.
data DiskCache = DiskCache
  { dcDir      :: !FilePath                          -- ^ Cache directory
  , dcIndex    :: !(IORef (Map.Map String Int))       -- ^ UUID string -> file size
  , dcTotalSize :: !(IORef Int)                       -- ^ Total bytes on disk
  }

-- | Create a new disk cache in the given directory.
{-# INLINE newDiskCache #-}
newDiskCache :: FilePath -> IO DiskCache
newDiskCache dir = do
  createDirectoryIfMissing True dir
  idx <- newIORef Map.empty
  total <- newIORef 0
  pure (DiskCache dir idx total)

-- | Store texture data to disk cache.
{-# INLINE diskCacheStore #-}
diskCacheStore :: DiskCache -> String -> BS.ByteString -> IO Bool
diskCacheStore dc uuid texData = do
  let fp = dcDir dc </> uuid ++ ".tex"
  -- [DISKCAP] free-disk guard, peek only (one IORef read): a paused cache stores nothing (False).
  admit <- cacheWriteAdmitPeek
  result <- if not admit then pure (Left (toException (userError "cache paused: free disk under the reserve")))
            else try (SF.writeStrict "BabyGrid.diskCacheStore" fp texData) :: IO (Either SomeException ())
  case result of
    Left _  -> pure False
    Right _ -> do
      let sz = BS.length texData
      modifyIORef' (dcIndex dc) (Map.insert uuid sz)
      modifyIORef' (dcTotalSize dc) (+ sz)
      pure True

-- | Look up texture data from disk cache.
{-# INLINE diskCacheLookup #-}
diskCacheLookup :: DiskCache -> String -> IO (Maybe BS.ByteString)
diskCacheLookup dc uuid = do
  let fp = dcDir dc </> uuid ++ ".tex"
  exists <- doesFileExist fp
  if not exists then pure Nothing
  else do
    result <- try (BS.readFile fp) :: IO (Either SomeException BS.ByteString)
    case result of
      Left _    -> pure Nothing
      Right dat -> pure (Just dat)

-- | Check if a texture exists in the disk cache (without loading).
{-# INLINE diskCacheHas #-}
diskCacheHas :: DiskCache -> String -> IO Bool
diskCacheHas dc uuid = do
  idx <- readIORef (dcIndex dc)
  if Map.member uuid idx
    then pure True
    else doesFileExist (dcDir dc </> uuid ++ ".tex")

-- | Get total size of the disk cache in bytes.
{-# INLINE diskCacheSize #-}
diskCacheSize :: DiskCache -> IO Int
diskCacheSize dc = readIORef (dcTotalSize dc)
