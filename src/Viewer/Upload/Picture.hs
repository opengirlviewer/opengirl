{-# LANGUAGE OverloadedStrings #-}
-- | The kind and size of a picture from the first bytes of its file. Nothing is decoded here.
module Viewer.Upload.Picture
  ( pictureHeader
  ) where

import qualified Data.ByteString as BS
import Data.Text (Text)

-- | Mime type, width and height. An empty type = we do not know these bytes; 0 x 0 = the size could not be read.
pictureHeader :: BS.ByteString -> (Text, Int, Int)
pictureHeader b
  | "\x89PNG\r\n\x1a\n" `BS.isPrefixOf` b = let (w, h) = pngSize b in ("image/png", w, h)
  | "\xFF\xD8\xFF" `BS.isPrefixOf` b      = let (w, h) = jpegSize b in ("image/jpeg", w, h)
  | "RIFF" `BS.isPrefixOf` b && BS.take 4 (BS.drop 8 b) == "WEBP" = ("image/webp", 0, 0)
  | "\xABKTX 20" `BS.isPrefixOf` b        = ("image/ktx2", 0, 0)
  | "GIF8" `BS.isPrefixOf` b              = ("image/gif", 0, 0)
  | "BM" `BS.isPrefixOf` b                = ("image/bmp", 0, 0)
  | otherwise                             = ("", 0, 0)
{-# INLINABLE pictureHeader #-}

pngSize :: BS.ByteString -> (Int, Int)
pngSize b
  | BS.take 4 (BS.drop 12 b) == "IHDR" && BS.length b >= 24 = (big 4 b 16, big 4 b 20)
  | otherwise                                                = (0, 0)

-- | The size stands in the first "start of frame" marker, behind others. A thousand of those is far more than any camera
-- writes; a file can hold a thousand pictures, so the search must not be long.
jpegSize :: BS.ByteString -> (Int, Int)
jpegSize b = go (1000 :: Int) 2
  where
    go left at
      | left == 0 || at + 9 > BS.length b || big 1 b at /= 0xFF = (0, 0)
      | mark == 0xFF                                            = go (left - 1) (at + 1)
      | mark >= 0xC0 && mark <= 0xCF && mark `notElem` [0xC4, 0xC8, 0xCC] = (big 2 b (at + 7), big 2 b (at + 5))
      | mark == 0xD9 || mark == 0xDA                            = (0, 0)
      | mark == 0x01 || (mark >= 0xD0 && mark <= 0xD8)          = go (left - 1) (at + 2)
      | otherwise                                               = go (left - 1) (at + 2 + max 2 (big 2 b (at + 2)))
      where mark = big 1 b (at + 1)

-- | So many bytes as one number, highest first; 0 for bytes that are not there.
big :: Int -> BS.ByteString -> Int -> Int
big n b at = foldl (\sofar k -> sofar * 256 + maybe 0 fromIntegral (b BS.!? (at + k))) 0 [0 .. n - 1]
