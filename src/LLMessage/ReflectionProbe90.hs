-- ExtraParams 0x90: retained raw F32LE ambiance, F32LE clip, U8 flags.
-- Field names match LLPrimitive.Primitive. No defaulting or clamping here.
module LLMessage.ReflectionProbe90
 ( ReflectionProbe90(..), decodeReflectionProbe90, scanReflectionProbe90 ) where
import qualified Data.ByteString as B
import Data.Word
import Data.Bits
import GHC.Float (castWord32ToFloat)

data ReflectionProbe90 = ReflectionProbe90
 { probeRaw90 :: !B.ByteString, probeAmbiance :: !Float
 , probeClipDistance :: !Float, probeFlags :: !Word8 } deriving (Eq,Show)
u32 :: B.ByteString -> Int -> Word32
u32 b i = foldr (.|.) 0 [shiftL (fromIntegral (B.index b (i+k))) (8*k) | k<-[0..3]]
decodeReflectionProbe90 :: B.ByteString -> Either String ReflectionProbe90
decodeReflectionProbe90 b
 | B.length b /= 9 = Left "reflection0x90 must contain exactly9 bytes"
 | any (\x -> isNaN x || isInfinite x) [amb,clip] = Left "nonfinite reflection0x90 field"
 | otherwise = Right (ReflectionProbe90 b amb clip (B.index b 8))
 where amb=castWord32ToFloat (u32 b 0);clip=castWord32ToFloat (u32 b 4)
-- Complete counted list only. A valid list without0x90 is authoritative clear;
-- malformed or duplicate entries are rejection, never implicit absence.
scanReflectionProbe90 :: B.ByteString -> Either String (Maybe ReflectionProbe90)
scanReflectionProbe90 b
 | B.null b = Right Nothing -- full ObjectUpdate may supply zero-length ExtraParams
 | otherwise = go (fromIntegral (B.head b)::Int) (B.tail b) Nothing
 where
 go 0 rest found | B.null rest = Right found
                 | otherwise = Left "trailing ExtraParams bytes"
 go n rest found
  | B.length rest < 6 = Left "truncated ExtraParams header"
  | toInteger size > toInteger (B.length rest-6) = Left "truncated ExtraParams body"
  | typ==0x90 = case found of
      Just _ -> Left "duplicate reflection0x90"
      Nothing -> do p<-decodeReflectionProbe90 body;go (n-1) tailBytes (Just p)
  | otherwise = go (n-1) tailBytes found
  where
   typ=fromIntegral (B.index rest 0) .|. shiftL (fromIntegral (B.index rest 1)) 8 :: Word16
   size=u32 rest 2
   body=B.take (fromIntegral size) (B.drop 6 rest)
   tailBytes=B.drop (6+fromIntegral size) rest
