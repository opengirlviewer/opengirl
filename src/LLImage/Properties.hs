-- | QuickCheck properties for LLImage modules.
module LLImage.Properties (llimageProperties) where

import Test.QuickCheck
import QCReplay (qcReplay)
import LLImage.Image
import LLImage.ImageFormats
import LLImage.ImageFilter
import LLImage.MapImageType

llimageProperties :: IO Bool
llimageProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  results <- sequence
    [ qc "image_codec_enum"        (property prop_codec_enum)
    , qc "image_type_enum"         (property prop_type_enum)
    , qc "image_constants"         (property prop_image_constants)
    , qc "image_codec_extension"   (property prop_codec_extension)
    , qc "dxt_format_enum"         (property prop_dxt_format_enum)
    , qc "j2c_compression_rate"    (property prop_j2c_compression_rate)
    , qc "filter_blend_enum"       (property prop_filter_blend_enum)
    , qc "filter_shape_enum"       (property prop_filter_shape_enum)
    , qc "filter_screen_enum"      (property prop_filter_screen_enum)
    , qc "map_image_enum"          (property prop_map_image_enum)
    ]
  let n = length results; p = length (filter id results)
  putStrLn $ "  LLImage: " ++ show p ++ "/" ++ show n ++ " passed"
  return (and results)

prop_codec_enum :: Bool
prop_codec_enum = length ([minBound..maxBound] :: [EImageCodec]) == 9

prop_type_enum :: Bool
prop_type_enum = [minBound..maxBound] == [TYPE_NORMAL, TYPE_AVATAR_BAKE]

prop_image_constants :: Bool
prop_image_constants =
  MAX_IMAGE_SIZE == 4096 && MIN_IMAGE_SIZE == 4 && MAX_DISCARD_LEVEL == 5

prop_codec_extension :: Bool
prop_codec_extension =
  getCodecFromExtension "png" == IMG_CODEC_PNG
  && getCodecFromExtension "j2c" == IMG_CODEC_J2C
  && getCodecFromExtension "xyz" == IMG_CODEC_INVALID

prop_dxt_format_enum :: Bool
prop_dxt_format_enum = length ([minBound..maxBound] :: [EDXTFileFormat]) == 15

prop_j2c_compression_rate :: Bool
prop_j2c_compression_rate = DEFAULT_COMPRESSION_RATE == 0.125

prop_filter_blend_enum :: Bool
prop_filter_blend_enum = length ([minBound..maxBound] :: [EStencilBlendMode]) == 4

prop_filter_shape_enum :: Bool
prop_filter_shape_enum = length ([minBound..maxBound] :: [EStencilShape]) == 4

prop_filter_screen_enum :: Bool
prop_filter_screen_enum = [minBound..maxBound] == [SCREEN_MODE_2DSINE, SCREEN_MODE_LINE]

prop_map_image_enum :: Bool
prop_map_image_enum = length ([minBound..maxBound] :: [EMapImageType]) == 7
