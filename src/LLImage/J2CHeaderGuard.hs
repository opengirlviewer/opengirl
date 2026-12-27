-- | Checks on a JPEG 2000 codestream's own header, run before OpenJPEG sees it. The Haskell twin
-- of engine/j2c_header_guard.h (same rules, same limits).
--
-- * 'sizRefusal': the SIZ marker declares more components, tiles x components, or samples over
--   all components than a texture decode needs.
-- * 'psotOverrunAt' / 'clampPsot': a tile-part whose Psot says it runs past the bytes we hold;
--   our copy gets Psot = bytes held + 1, so OpenJPEG sizes the buffer from what we hold.
--
-- A header these functions cannot walk is left to OpenJPEG, exactly as before. Pure.
module LLImage.J2CHeaderGuard
  ( sizRefusal
  , psotOverrunAt
  , clampPsot
  , guardPsot
  , maxComponents
  , maxTileComponents
  , maxSamples
  ) where

import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.ByteString (ByteString)
import Data.Word (Word8, Word64)

maxComponents, maxTileComponents, maxSamples :: Word64
maxComponents     = 256
maxTileComponents = 16384
maxSamples        = 4 * 16 * 1024 * 1024
{-# INLINE maxComponents #-}
{-# INLINE maxTileComponents #-}
{-# INLINE maxSamples #-}

at :: ByteString -> Int -> Word64
at b i = fromIntegral (BSU.unsafeIndex b i)

be16, be32 :: ByteString -> Int -> Word64
be16 b o = (at b o `shiftL` 8) .|. at b (o + 1)
be32 b o = (be16 b o `shiftL` 16) .|. be16 b (o + 2)

-- | 0 = accept (or a header this cannot read); 1 = too many components; 2 = too many
-- tiles x components; 3 = too many samples at reduce level @reduce@.
sizRefusal :: Int -> ByteString -> Int
sizRefusal reduce b
  | n < 2 + 2 + 38 || BS.take 4 b /= BS.pack [0xFF, 0x4F, 0xFF, 0x51] = 0
  | comps == 0 || lsiz /= 38 + 3 * comps || 4 + fromIntegral lsiz > n = 0
  | x1 <= x0 || y1 <= y0 || tw == 0 || th == 0 || tx0 > x0 || ty0 > y0 = 0
  | comps > maxComponents = 1
  | tilesX * tilesY * comps > maxTileComponents = 2
  | reduce < 0 || reduce >= 32 = 0
  | any (\(dx, dy) -> dx == 0 || dy == 0) subs = 0
  | sum [ (((x1 - x0) `div` dx) `shiftR` reduce) * (((y1 - y0) `div` dy) `shiftR` reduce)
        | (dx, dy) <- subs ] > maxSamples = 3
  | otherwise = 0
  where
    n = BS.length b
    s = 4                              -- Lsiz
    lsiz = be16 b s
    x1 = be32 b (s + 4); y1 = be32 b (s + 8); x0 = be32 b (s + 12); y0 = be32 b (s + 16)
    tw = be32 b (s + 20); th = be32 b (s + 24); tx0 = be32 b (s + 28); ty0 = be32 b (s + 32)
    comps = be16 b (s + 36)
    tilesX = (x1 - tx0 + tw - 1) `div` tw
    tilesY = (y1 - ty0 + th - 1) `div` th
    subs = [ (at b (s + 38 + 3 * c + 1), at b (s + 38 + 3 * c + 2)) | c <- [0 .. fromIntegral comps - 1] ]

-- | Offset of the SOT marker of the first tile-part whose Psot runs past the bytes held.
psotOverrunAt :: ByteString -> Maybe Int
psotOverrunAt b
  | n < 4 || BS.index b 0 /= 0xFF || BS.index b 1 /= 0x4F = Nothing
  | otherwise = mainHeader 2
  where
    n = BS.length b
    mainHeader o
      | o + 4 > n = Nothing
      | BS.index b o /= 0xFF = Nothing
      | BS.index b (o + 1) == 0x90 = tileParts o
      | BS.index b (o + 1) == 0xD9 = Nothing
      | otherwise = mainHeader (o + 2 + fromIntegral (be16 b (o + 2)))
    tileParts o
      | o + 12 > n || BS.index b o /= 0xFF || BS.index b (o + 1) /= 0x90 = Nothing
      | psot == 0 = Nothing                     -- the last tile-part, running to EOC
      | fromIntegral o + psot > fromIntegral n = Just o
      | psot < 14 = Nothing                     -- malformed; leave it to OpenJPEG
      | otherwise = tileParts (o + fromIntegral psot)
      where psot = be32 b (o + 6)

-- | Rewrite the Psot of the SOT at @sot@ to the bytes held from there + 1 (a copy).
clampPsot :: Int -> ByteString -> ByteString
clampPsot sot b
  | sot < 0 || sot + 12 > BS.length b = b
  | otherwise = BS.concat [BS.take (sot + 6) b, BS.pack (word32be held), BS.drop (sot + 10) b]
  where
    held = min 0xFFFFFFFF (fromIntegral (BS.length b - sot) + 1) :: Word64
    word32be v = [fromIntegral (v `shiftR` k) :: Word8 | k <- [24, 16, 8, 0]]

-- | The codestream OpenJPEG should be given: unchanged, or with the one overrunning Psot clamped.
guardPsot :: ByteString -> ByteString
guardPsot b = maybe b (`clampPsot` b) (psotOverrunAt b)
