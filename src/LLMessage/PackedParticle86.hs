-- Protocol contract: BSD OpenMetaverse fd524624a1a15b3dcd23c91ca0cefd8a6f5594fe.
-- See bound FORMAT.md. This does not change the existing expanded DataPacker API.
module LLMessage.PackedParticle86 (decodeLegacy86, Decoded86(..)) where
import qualified Data.ByteString as B
import Data.Bits
import Data.Word
import LLMessage.PartData
import LLCommon.UUID (LLUUID(..))

data Decoded86 = Decoded86 { encodedBytes :: B.ByteString, decodedSystem :: PartSysData }
 deriving (Eq,Show)

decodeLegacy86 :: B.ByteString -> Either String Decoded86
decodeLegacy86 b
 | B.length b /= 86 = Left "legacy particle block must be exactly 86 bytes"
 | flags .&. (LL_PART_DATA_GLOW .|. LL_PART_DATA_BLEND) /= 0 = Left "extended glow/blend requires a separately bound format"
 | otherwise = Right (Decoded86 b system)
 where
  u8 i = B.index b i
  u16 i = fromIntegral (u8 i) .|. shiftL (fromIntegral (u8 (i+1))) 8 :: Word32
  u32 i = u16 i .|. shiftL (u16 (i+2)) 16
  f88 i = fromIntegral (u16 i) / 256
  f35 i = fromIntegral (u8 i) / 32
  f87 i = fromIntegral (u16 i) / 128 - 256
  color i = fromIntegral (u8 i) / 255
  uuid i = LLUUID (B.take 16 (B.drop i b))
  flags = u32 68
  part = defaultPartData
   { pdFlags=flags, pdMaxAge=f88 72
   , pdStartColorR=color 74,pdStartColorG=color 75,pdStartColorB=color 76,pdStartColorA=color 77
   , pdEndColorR=color 78,pdEndColorG=color 79,pdEndColorB=color 80,pdEndColorA=color 81
   , pdStartScaleX=f35 82,pdStartScaleY=f35 83,pdEndScaleX=f35 84,pdEndScaleY=f35 85 }
  system = defaultPartSysData
   { psCRC=u32 0,psFlags=u32 4,psPattern=u8 8,psMaxAge=f88 9,psStartAge=f88 11
   , psInnerAngle=f35 13,psOuterAngle=f35 14,psBurstRate=f88 15,psBurstRadius=f88 17
   , psBurstSpeedMin=f88 19,psBurstSpeedMax=f88 21,psBurstPartCount=u8 23
   , psAngularVelX=f87 24,psAngularVelY=f87 26,psAngularVelZ=f87 28
   , psPartAccelX=f87 30,psPartAccelY=f87 32,psPartAccelZ=f87 34
   , psPartImageID=uuid 36,psTargetUUID=uuid 52,psPartData=part }
