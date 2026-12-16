-- | Disk cache management.
-- Replaces lldiskcache.h. Cache with purge algorithm and watermark percentages.
module LLFilesystem.DiskCache
  ( LLDiskCache(..)
  , newDiskCache
  , metaDataToFilepath
  , dcSetMaxSizeBytes
  , dcSetHighWaterPercentage
  , dcSetLowWaterPercentage
  , dcShouldPurge
  , dcPurgeTarget
  , pattern DEFAULT_HIGH_WATER_PERCENT
  , pattern DEFAULT_LOW_WATER_PERCENT
  ) where

import Data.Word (Word64)
import LLCommon.UUID (LLUUID, uuidToString)
import LLCommon.AssetType (LLAssetType)

-- | Default high water mark percentage.
pattern DEFAULT_HIGH_WATER_PERCENT :: Float
pattern DEFAULT_HIGH_WATER_PERCENT = 95.0

-- | Default low water mark percentage.
pattern DEFAULT_LOW_WATER_PERCENT :: Float
pattern DEFAULT_LOW_WATER_PERCENT = 70.0

-- | Disk cache configuration.
data LLDiskCache = LLDiskCache
  { dcCacheDir        :: !String
  , dcMaxSizeBytes    :: !Word64
  , dcHighPercent     :: !Float
  , dcLowPercent      :: !Float
  , dcEnableDebugInfo :: !Bool
  } deriving (Show, Eq)

-- | Create a new disk cache configuration.
newDiskCache :: String -> Word64 -> Bool -> LLDiskCache
newDiskCache cacheDir maxSize enableDebug = LLDiskCache
  { dcCacheDir        = cacheDir
  , dcMaxSizeBytes    = maxSize
  , dcHighPercent     = DEFAULT_HIGH_WATER_PERCENT
  , dcLowPercent      = DEFAULT_LOW_WATER_PERCENT
  , dcEnableDebugInfo = enableDebug
  }

-- | Convert UUID + asset type to a cache filepath.
-- Uses the UUID string as filename with asset type extension.
metaDataToFilepath :: String -> LLUUID -> LLAssetType -> String
metaDataToFilepath cacheDir uuid at =
  cacheDir ++ "\\" ++ uuidToString uuid ++ "_" ++ show at ++ ".asset"

-- | Set maximum cache size in bytes.
dcSetMaxSizeBytes :: LLDiskCache -> Word64 -> LLDiskCache
dcSetMaxSizeBytes dc size = dc { dcMaxSizeBytes = size }

-- | Set high water mark percentage.
dcSetHighWaterPercentage :: LLDiskCache -> Float -> LLDiskCache
dcSetHighWaterPercentage dc pct = dc { dcHighPercent = pct }

-- | Set low water mark percentage.
dcSetLowWaterPercentage :: LLDiskCache -> Float -> LLDiskCache
dcSetLowWaterPercentage dc pct = dc { dcLowPercent = pct }

-- | Check if current size exceeds high water mark.
dcShouldPurge :: LLDiskCache -> Word64 -> Bool
dcShouldPurge dc currentSize =
  let threshold = floor (fromIntegral (dcMaxSizeBytes dc) * dcHighPercent dc / 100.0 :: Float) :: Word64
  in currentSize >= threshold

-- | Get the purge target size (low water mark).
dcPurgeTarget :: LLDiskCache -> Word64
dcPurgeTarget dc =
  floor (fromIntegral (dcMaxSizeBytes dc) * dcLowPercent dc / 100.0 :: Float)
