-- | Core image types, codec enum, and constants.
-- Replaces llimage.h, llimagedimensionsinfo.h.
module LLImage.Image
  ( EImageCodec(..)
  , ImageType(..)
  , pattern MIN_IMAGE_MIP
  , pattern MAX_IMAGE_MIP
  , pattern MAX_DISCARD_LEVEL
  , pattern MIN_IMAGE_SIZE
  , pattern MAX_IMAGE_SIZE
  , pattern MAX_IMAGE_COMPONENTS
  , pattern MAX_IMAGE_DATA_SIZE
  , pattern FIRST_PACKET_SIZE
  , pattern MAX_IMG_PACKET_SIZE
  , pattern HTTP_PACKET_SIZE
  , pattern MIN_LAYER_SIZE
  , pattern MAX_NB_LAYERS
  , getCodecFromExtension
  ) where

import Data.Word (Word32)
import Data.Char (toLower)

-- | Image codec types.
data EImageCodec
  = IMG_CODEC_INVALID
  | IMG_CODEC_RGB
  | IMG_CODEC_J2C
  | IMG_CODEC_BMP
  | IMG_CODEC_TGA
  | IMG_CODEC_JPEG
  | IMG_CODEC_DXT
  | IMG_CODEC_PNG
  | IMG_CODEC_EOF
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Image base type.
data ImageType
  = TYPE_NORMAL
  | TYPE_AVATAR_BAKE
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern MIN_IMAGE_MIP :: Word32
pattern MIN_IMAGE_MIP = 2
pattern MAX_IMAGE_MIP :: Word32
pattern MAX_IMAGE_MIP = 12
pattern MAX_DISCARD_LEVEL :: Word32
pattern MAX_DISCARD_LEVEL = 5
pattern MIN_IMAGE_SIZE :: Word32
pattern MIN_IMAGE_SIZE = 4
pattern MAX_IMAGE_SIZE :: Word32
pattern MAX_IMAGE_SIZE = 4096
pattern MAX_IMAGE_COMPONENTS :: Word32
pattern MAX_IMAGE_COMPONENTS = 8
pattern MAX_IMAGE_DATA_SIZE :: Word32
pattern MAX_IMAGE_DATA_SIZE = 134217728
pattern FIRST_PACKET_SIZE :: Word32
pattern FIRST_PACKET_SIZE = 600
pattern MAX_IMG_PACKET_SIZE :: Word32
pattern MAX_IMG_PACKET_SIZE = 1000
pattern HTTP_PACKET_SIZE :: Word32
pattern HTTP_PACKET_SIZE = 1496
pattern MIN_LAYER_SIZE :: Word32
pattern MIN_LAYER_SIZE = 2000
pattern MAX_NB_LAYERS :: Word32
pattern MAX_NB_LAYERS = 64

-- | Get codec type from file extension.
getCodecFromExtension :: String -> EImageCodec
getCodecFromExtension ext = case map toLower ext of
  "bmp"  -> IMG_CODEC_BMP
  "tga"  -> IMG_CODEC_TGA
  "j2c"  -> IMG_CODEC_J2C
  "j2k"  -> IMG_CODEC_J2C
  "jp2"  -> IMG_CODEC_J2C
  "jpeg" -> IMG_CODEC_JPEG
  "jpg"  -> IMG_CODEC_JPEG
  "png"  -> IMG_CODEC_PNG
  "dxt"  -> IMG_CODEC_DXT
  _      -> IMG_CODEC_INVALID
