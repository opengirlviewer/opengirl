-- | Minimal TGA image loader (pure Haskell, no external dependencies).
-- Supports uncompressed and RLE-compressed grayscale, RGB, and RGBA.
module LLImage.TGA (loadTGA) where

import qualified Data.ByteString as BS
import Data.Bits ((.&.))
import Data.Word (Word8)

-- | Load a TGA file and return (width, height, RGBA pixels).
-- Grayscale images produce RGBA(255,255,255,gray) — suitable as alpha masks.
-- RGB images get alpha=255.  Returns Nothing on unsupported format.
loadTGA :: FilePath -> IO (Maybe (Int, Int, BS.ByteString))
loadTGA path = do
  raw <- BS.readFile path
  return (parseTGA raw)

parseTGA :: BS.ByteString -> Maybe (Int, Int, BS.ByteString)
parseTGA raw
  | BS.length raw < 18 = Nothing
  | otherwise =
      let idLen     = fromIntegral (BS.index raw 0)
          cmapType  = BS.index raw 1
          imgType   = BS.index raw 2
          cmapLen   = fromIntegral (BS.index raw 5)
                    + fromIntegral (BS.index raw 6) * 256
          cmapBits  = fromIntegral (BS.index raw 7) :: Int
          width     = fromIntegral (BS.index raw 12)
                    + fromIntegral (BS.index raw 13) * 256
          height    = fromIntegral (BS.index raw 14)
                    + fromIntegral (BS.index raw 15) * 256
          depth     = BS.index raw 16
          desc      = BS.index raw 17
          topDown   = (desc .&. 0x20) /= 0
          cmapBytes = if cmapType == 0 then 0
                      else cmapLen * ((cmapBits + 7) `div` 8)
          dataOff   = 18 + idLen + cmapBytes
          rleData   = BS.drop dataOff raw
          bpp       = fromIntegral depth `div` 8 :: Int
      in case (imgType, depth) of
           -- Uncompressed
           (3, 8)  -> Just (width, height, grayToRGBA  width height topDown rleData)
           (2, 24) -> Just (width, height, bgr24ToRGBA width height topDown rleData)
           (2, 32) -> Just (width, height, bgra32ToRGBA width height topDown rleData)
           -- RLE compressed
           (11, 8) -> let decoded = decodeRLE bpp (width * height) rleData
                      in Just (width, height, grayToRGBA width height topDown decoded)
           (10, 24) -> let decoded = decodeRLE bpp (width * height) rleData
                       in Just (width, height, bgr24ToRGBA width height topDown decoded)
           (10, 32) -> let decoded = decodeRLE bpp (width * height) rleData
                       in Just (width, height, bgra32ToRGBA width height topDown decoded)
           _       -> Nothing

-- | Decode TGA RLE-compressed data.  Returns uncompressed pixel bytes.
decodeRLE :: Int -> Int -> BS.ByteString -> BS.ByteString
decodeRLE bpp totalPixels src = BS.pack (go 0 0)
  where
    go pixCount off
      | pixCount >= totalPixels = []
      | off >= BS.length src    = []
      | otherwise =
          let header = BS.index src off
              isRun  = (header .&. 0x80) /= 0
              count  = fromIntegral (header .&. 0x7F) + 1
          in if isRun
             then -- RLE packet: 1 pixel repeated 'count' times
                  let pixel = [BS.index src (off + 1 + i) | i <- [0..bpp-1]]
                      repeated = concat (replicate count pixel)
                  in repeated ++ go (pixCount + count) (off + 1 + bpp)
             else -- Raw packet: 'count' literal pixels
                  let rawBytes = [BS.index src (off + 1 + i) | i <- [0..count*bpp-1]]
                  in rawBytes ++ go (pixCount + count) (off + 1 + count * bpp)

-- | Grayscale -> RGBA(255,255,255,gray).  White texture, alpha from luminance.
grayToRGBA :: Int -> Int -> Bool -> BS.ByteString -> BS.ByteString
grayToRGBA w h topDown src = BS.pack $ do
  y <- if topDown then [0..h-1] else [h-1, h-2..0]
  x <- [0..w-1]
  let g = BS.index src (y * w + x)
  [255, 255, 255, g]

-- | BGR 24-bit -> RGBA (alpha=255).
bgr24ToRGBA :: Int -> Int -> Bool -> BS.ByteString -> BS.ByteString
bgr24ToRGBA w h topDown src = BS.pack $ do
  y <- if topDown then [0..h-1] else [h-1, h-2..0]
  x <- [0..w-1]
  let off = (y * w + x) * 3
  [BS.index src (off+2), BS.index src (off+1), BS.index src off, 255]

-- | BGRA 32-bit -> RGBA.
bgra32ToRGBA :: Int -> Int -> Bool -> BS.ByteString -> BS.ByteString
bgra32ToRGBA w h topDown src = BS.pack $ do
  y <- if topDown then [0..h-1] else [h-1, h-2..0]
  x <- [0..w-1]
  let off = (y * w + x) * 4
  [BS.index src (off+2), BS.index src (off+1), BS.index src off, BS.index src (off+3)]
