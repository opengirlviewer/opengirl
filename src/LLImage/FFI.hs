{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llimage — image codec selection and format constants.
module LLImage.FFI where

import Foreign.C.Types
import Foreign.C.String
import Foreign.Ptr
import Foreign.Marshal.Alloc
import Data.Word (Word8)
import Data.Int (Int32)

import LLImage.Image
import LLImage.ImageFormats

-- ============================================================
-- Codec detection
-- ============================================================

-- | Get image codec from file extension string.
-- Returns EImageCodec enum value.
foreign export ccall llimage_codec_from_extension :: CString -> IO CInt
llimage_codec_from_extension :: CString -> IO CInt
llimage_codec_from_extension extStr = do
  ext <- peekCString extStr
  pure (fromIntegral (fromEnum (getCodecFromExtension ext)))

-- ============================================================
-- Image size constants
-- ============================================================

-- | Get minimum image size.
foreign export ccall llimage_min_size :: IO CInt
llimage_min_size :: IO CInt
llimage_min_size = pure (fromIntegral MIN_IMAGE_SIZE)

-- | Get maximum image size.
foreign export ccall llimage_max_size :: IO CInt
llimage_max_size :: IO CInt
llimage_max_size = pure (fromIntegral MAX_IMAGE_SIZE)

-- | Get max number of discard levels.
foreign export ccall llimage_max_discard :: IO CInt
llimage_max_discard :: IO CInt
llimage_max_discard = pure (fromIntegral MAX_DISCARD_LEVEL)

-- | Get first packet size.
foreign export ccall llimage_first_packet_size :: IO CInt
llimage_first_packet_size :: IO CInt
llimage_first_packet_size = pure (fromIntegral FIRST_PACKET_SIZE)

-- | Get HTTP packet size.
foreign export ccall llimage_http_packet_size :: IO CInt
llimage_http_packet_size :: IO CInt
llimage_http_packet_size = pure (fromIntegral HTTP_PACKET_SIZE)

-- ============================================================
-- Codec type enum values (for C callers that need the numeric codes)
-- ============================================================

-- | Get codec enum value for J2C (JPEG2000).
foreign export ccall llimage_codec_j2c :: IO CInt
llimage_codec_j2c :: IO CInt
llimage_codec_j2c = pure (fromIntegral (fromEnum IMG_CODEC_J2C))

-- | Get codec enum value for PNG.
foreign export ccall llimage_codec_png :: IO CInt
llimage_codec_png :: IO CInt
llimage_codec_png = pure (fromIntegral (fromEnum IMG_CODEC_PNG))

-- | Get codec enum value for JPEG.
foreign export ccall llimage_codec_jpeg :: IO CInt
llimage_codec_jpeg :: IO CInt
llimage_codec_jpeg = pure (fromIntegral (fromEnum IMG_CODEC_JPEG))

-- | Get default compression rate.
foreign export ccall llimage_default_compression_rate :: IO CFloat
llimage_default_compression_rate :: IO CFloat
llimage_default_compression_rate = pure (realToFrac DEFAULT_COMPRESSION_RATE)
