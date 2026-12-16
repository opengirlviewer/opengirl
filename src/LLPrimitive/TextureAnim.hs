-- | Texture animation parameters.
-- Replaces lltextureanim.h.
module LLPrimitive.TextureAnim
  ( LLTextureAnim(..)
  , defaultTextureAnim
  , decodeTextureAnim16
  , pattern TA_ON
  , pattern TA_LOOP
  , pattern TA_REVERSE
  , pattern TA_PING_PONG
  , pattern TA_SMOOTH
  , pattern TA_ROTATE
  , pattern TA_SCALE
  ) where

import Data.Word (Word8,Word32)
import qualified Data.ByteString as BS
import Data.Bits ((.|.),shiftL)
import GHC.Float (castWord32ToFloat)
import Data.Int (Int8)

-- | Texture animation mode flags.
pattern TA_ON :: Word8
pattern TA_ON = 0x01

pattern TA_LOOP :: Word8
pattern TA_LOOP = 0x02

pattern TA_REVERSE :: Word8
pattern TA_REVERSE = 0x04

pattern TA_PING_PONG :: Word8
pattern TA_PING_PONG = 0x08

pattern TA_SMOOTH :: Word8
pattern TA_SMOOTH = 0x10

pattern TA_ROTATE :: Word8
pattern TA_ROTATE = 0x20

pattern TA_SCALE :: Word8
pattern TA_SCALE = 0x40

-- | Texture animation state.
data LLTextureAnim = LLTextureAnim
  { taMode  :: !Word8
  , taFace  :: !Int8
  , taSizeX :: !Word8
  , taSizeY :: !Word8
  , taStart :: !Float
  , taLength :: !Float
  , taRate  :: !Float
  } deriving (Show, Eq)

-- | Default texture animation (all off).
defaultTextureAnim :: LLTextureAnim
defaultTextureAnim = LLTextureAnim
  { taMode   = 0
  , taFace   = 0
  , taSizeX  = 4
  , taSizeY  = 4
  , taStart  = 0.0
  , taLength = 0.0
  , taRate   = 1.0
  }


-- Exact legacy wire block: four bytes followed by three little-endian F32s.
-- Evaluation of flags/rates is separate; no sign, length or phase normalization.
decodeTextureAnim16 :: BS.ByteString -> Either String LLTextureAnim
decodeTextureAnim16 bytes
 | BS.length bytes /= 16 = Left "texture animation requires exactly16 bytes"
 | any (\x->isNaN x || isInfinite x) [start,len,rate] =
     Left "nonfinite texture animation field"
 | otherwise = Right (LLTextureAnim (at 0) (fromIntegral(at 1)) (at 2) (at 3) start len rate)
 where
  at = BS.index bytes
  word off = foldr (.|.) 0 [fromIntegral(at(off+i)) `shiftL` (8*i) | i<-[0..3]] :: Word32
  start=castWord32ToFloat(word 4)
  len=castWord32ToFloat(word 8)
  rate=castWord32ToFloat(word 12)
