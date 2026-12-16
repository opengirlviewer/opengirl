{-# LANGUAGE ScopedTypeVariables #-}

-- | LLDiskCache replacement — UUID-based disk cache management.
--
-- Maps asset UUIDs to filesystem paths and manages cache size
-- through LRU purging.

module FSDiskCache
  ( -- * Cache configuration
    CacheConfig(..)
  , defaultCacheConfig

    -- * Core operations (pure path mapping)
  , metaDataToFilepath
  , uuidToSubdir

    -- * Cache management (IO)
  , purgeCache
  , clearCache
  , getCacheInfo
  , getCacheSize
  ) where

import FSTypes (UUID(..), AssetType(..), assetTypeToExt, uuidToString)

import System.FilePath ((</>))
import System.Directory
  ( doesDirectoryExist, listDirectory, removeFile
  , removeDirectoryRecursive, getFileSize
  , getModificationTime, createDirectoryIfMissing
  )
import Data.List (sortOn)
import Control.Monad (forM, forM_, when)
import Control.Exception (catch, SomeException)
import qualified Data.ByteString as BS

------------------------------------------------------------------------
-- Cache configuration
------------------------------------------------------------------------

-- | Disk cache configuration.
data CacheConfig = CacheConfig
  { ccCacheDir           :: FilePath   -- ^ Root cache directory
  , ccMaxSizeBytes       :: Integer    -- ^ Maximum cache size
  , ccHighWaterPercent   :: Double     -- ^ Start purging at this % of max
  , ccLowWaterPercent    :: Double     -- ^ Stop purging at this % of max
  } deriving (Show, Eq)

-- | Default cache config: 1GB max, purge at 95% down to 80%.
defaultCacheConfig :: FilePath -> CacheConfig
defaultCacheConfig dir = CacheConfig
  { ccCacheDir         = dir
  , ccMaxSizeBytes     = 1073741824  -- 1 GB
  , ccHighWaterPercent = 0.95
  , ccLowWaterPercent  = 0.80
  }

------------------------------------------------------------------------
-- Pure path mapping
------------------------------------------------------------------------

-- | Map a UUID + asset type to its cache file path.
--
-- The path uses the first character of the UUID hex string as a
-- subdirectory for distribution, matching the C++ implementation:
--
-- @metaDataToFilepath uuid AT_TEXTURE "/cache"@
-- → @"/cache/a/a1b2c3d4-..."@
--
-- This is the critical function — it MUST match the C++ behavior
-- exactly for cache compatibility.
metaDataToFilepath :: UUID -> AssetType -> FilePath -> FilePath
metaDataToFilepath uuid assetType cacheDir =
  let uuidStr = uuidToString uuid
      subdir = uuidToSubdir uuid
      ext = assetTypeToExt assetType
  in cacheDir </> subdir </> (uuidStr ++ ext)

-- | Extract the subdirectory character from a UUID.
-- Uses the first hex character of the UUID for bucket distribution.
--
-- @uuidToSubdir (uuidFromString "a1b2c3d4-...")@ → @"a"@
uuidToSubdir :: UUID -> String
uuidToSubdir (UUID bs)
  | BS.null bs = "0"
  | otherwise  =
      let firstByte = BS.index bs 0
          hi = firstByte `div` 16
          toHexChar n
            | n < 10    = toEnum (fromIntegral n + fromEnum '0')
            | otherwise = toEnum (fromIntegral n - 10 + fromEnum 'a')
      in [toHexChar hi]

------------------------------------------------------------------------
-- Cache management (IO)
------------------------------------------------------------------------

-- | Purge the cache to bring it under the low water mark.
-- Removes files by oldest access time first (LRU).
purgeCache :: CacheConfig -> IO Int
purgeCache cfg = do
  let dir = ccCacheDir cfg
  exists <- doesDirectoryExist dir
  if not exists
    then return 0
    else do
      entries <- collectCacheFiles dir
      let totalSize = sum (map snd entries)
          highWater = floor (fromIntegral (ccMaxSizeBytes cfg) * ccHighWaterPercent cfg) :: Integer
          lowWater  = floor (fromIntegral (ccMaxSizeBytes cfg) * ccLowWaterPercent cfg) :: Integer
      if totalSize <= highWater
        then return 0
        else do
          -- Sort by modification time (oldest first) for LRU purge
          sorted <- sortByOldest entries
          purgeFiles sorted totalSize lowWater 0

-- | Clear all cached files.
clearCache :: CacheConfig -> IO ()
clearCache cfg = do
  let dir = ccCacheDir cfg
  exists <- doesDirectoryExist dir
  when exists $ do
    subdirs <- listDirectory dir
    forM_ subdirs $ \sub -> do
      let subPath = dir </> sub
      isDir <- doesDirectoryExist subPath
      when isDir $
        removeDirectoryRecursive subPath `catch` ignoreErr

-- | Get cache info string (for About box).
getCacheInfo :: CacheConfig -> IO String
getCacheInfo cfg = do
  size <- getCacheSize cfg
  let maxMB = fromIntegral (ccMaxSizeBytes cfg) / (1024 * 1024 :: Double)
      curMB = fromIntegral size / (1024 * 1024 :: Double)
  return $ "Cache: " ++ show (round curMB :: Int) ++ "MB / "
        ++ show (round maxMB :: Int) ++ "MB"

-- | Get total size of all cached files in bytes.
getCacheSize :: CacheConfig -> IO Integer
getCacheSize cfg = do
  let dir = ccCacheDir cfg
  exists <- doesDirectoryExist dir
  if not exists
    then return 0
    else do
      entries <- collectCacheFiles dir
      return $ sum (map snd entries)

------------------------------------------------------------------------
-- Internal helpers
------------------------------------------------------------------------

-- | Collect all cache files with their sizes.
collectCacheFiles :: FilePath -> IO [(FilePath, Integer)]
collectCacheFiles dir = do
  subdirs <- safeListDir dir
  results <- forM subdirs $ \sub -> do
    let subPath = dir </> sub
    isDir <- doesDirectoryExist subPath
    if isDir
      then do
        files <- safeListDir subPath
        forM files $ \f -> do
          let fp = subPath </> f
          sz <- safeGetSize fp
          return (fp, sz)
      else return []
  return (concat results)

-- | Sort file entries by modification time, oldest first.
sortByOldest :: [(FilePath, Integer)] -> IO [(FilePath, Integer)]
sortByOldest entries = do
  timed <- forM entries $ \(fp, sz) -> do
    mtime <- getModificationTime fp `catch` \(_ :: SomeException) ->
               return (read "1970-01-01 00:00:00 UTC")
    return (mtime, fp, sz)
  let sorted = sortOn (\(t, _, _) -> t) timed
  return [(fp, sz) | (_, fp, sz) <- sorted]

-- | Purge files until we're under the target size.
purgeFiles :: [(FilePath, Integer)] -> Integer -> Integer -> Int -> IO Int
purgeFiles [] _ _ count = return count
purgeFiles _ currentSize target count
  | currentSize <= target = return count
purgeFiles ((fp, sz):rest) currentSize target count = do
  removeFile fp `catch` ignoreErr
  purgeFiles rest (currentSize - sz) target (count + 1)

safeListDir :: FilePath -> IO [FilePath]
safeListDir dir =
  listDirectory dir `catch` \(_ :: SomeException) -> return []

safeGetSize :: FilePath -> IO Integer
safeGetSize fp =
  getFileSize fp `catch` \(_ :: SomeException) -> return 0

ignoreErr :: SomeException -> IO ()
ignoreErr _ = return ()

-- | Ensure cache subdirectories exist (0-9, a-f).
_initCacheSubdirs :: FilePath -> IO ()
_initCacheSubdirs dir =
  forM_ hexChars $ \c ->
    createDirectoryIfMissing True (dir </> [c])
  where
    hexChars :: String
    hexChars = "0123456789abcdef"
