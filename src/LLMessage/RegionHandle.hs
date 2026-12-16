-- | Region handle conversion utilities, replacing llregionhandle.h.
-- Region handles encode a (globalX, globalY) position as a U64.
-- Grid coordinates are region positions divided by 256 (REGION_WIDTH_UNITS).
module LLMessage.RegionHandle
  ( -- * Region handle conversions
    toRegionHandle
  , fromRegionHandle
  , gridToRegionHandle
  , gridFromRegionHandle
  , regionHandleFromBinary
    -- * Constants
  , regionWidthUnits
  , regionWidthMeters
  ) where

import qualified Data.ByteString as BS
import Data.Word (Word32, Word64)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))

-- | Region width in grid units (meters).
regionWidthUnits :: Word32
regionWidthUnits = 256

-- | Alias for regionWidthUnits.
regionWidthMeters :: Double
regionWidthMeters = 256.0

-- | Create a region handle from global X and Y coordinates.
-- handle = (globalX << 32) | globalY
toRegionHandle :: Word32 -> Word32 -> Word64
toRegionHandle globalX globalY =
  (fromIntegral globalX `shiftL` 32) + fromIntegral globalY

-- | Extract global X and Y coordinates from a region handle.
fromRegionHandle :: Word64 -> (Word32, Word32)
fromRegionHandle handle =
  ( fromIntegral (handle `shiftR` 32)
  , fromIntegral (handle .&. 0xFFFFFFFF) )

-- | Convert grid coordinates (integer region indices) to a region handle.
-- Grid (x, y) maps to global (x * 256, y * 256).
gridToRegionHandle :: Word32 -> Word32 -> Word64
gridToRegionHandle gridX gridY =
  toRegionHandle (gridX * regionWidthUnits) (gridY * regionWidthUnits)

-- | Convert region handle to grid coordinates.
gridFromRegionHandle :: Word64 -> (Word32, Word32)
gridFromRegionHandle handle =
  let (gx, gy) = fromRegionHandle handle
  in (gx `div` regionWidthUnits, gy `div` regionWidthUnits)

-- | A region handle sent as an 8-byte LLSD binary (EventQueue TeleportFinish / CrossedRegion
-- RegionHandle, EnableSimulator Handle): network byte order, most significant byte first.
-- Measured 10-24: in 7 cross-region TPs the big-endian reading equals the handle our own UDP
-- TeleportLocationRequest asked for; the little-endian one never does. Anything but 8 bytes
-- is not a handle.
regionHandleFromBinary :: BS.ByteString -> Maybe Word64
regionHandleFromBinary bs
  | BS.length bs == 8 = Just (BS.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0 bs)
  | otherwise         = Nothing
