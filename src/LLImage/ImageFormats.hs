-- | Image format handler types.
-- Replaces llimagebmp.h, llimagedxt.h, llimagej2c.h, llimagejpeg.h,
-- llimagepng.h, llimagetga.h.
module LLImage.ImageFormats
  ( EDXTFileFormat(..)
  , pattern DEFAULT_COMPRESSION_RATE
  , pattern LINDEN_J2C_COMMENT_PREFIX
  ) where

-- | DXT file format types.
data EDXTFileFormat
  = FORMAT_UNKNOWN
  | FORMAT_I8
  | FORMAT_A8
  | FORMAT_RGB8
  | FORMAT_RGBA8
  | FORMAT_DXT1
  | FORMAT_DXT2
  | FORMAT_DXT3
  | FORMAT_DXT4
  | FORMAT_DXT5
  | FORMAT_DXR1
  | FORMAT_DXR2
  | FORMAT_DXR3
  | FORMAT_DXR4
  | FORMAT_DXR5
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Default JPEG2000 compression rate.
pattern DEFAULT_COMPRESSION_RATE :: Float
pattern DEFAULT_COMPRESSION_RATE = 0.125  -- 1/8

-- | Linden J2C comment prefix.
pattern LINDEN_J2C_COMMENT_PREFIX :: String
pattern LINDEN_J2C_COMMENT_PREFIX = "LL_"
