-- Child-only outbound packets. No movement-completion, teleport, or logout.
module LLMessage.ChildRegionSend
 ( useCircuitPacket, handshakePacket, throttlePacket, pingReplyPacket, requestPacket
 , childCameraPacket ) where
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as L
import LLCommon.UUID(LLUUID(..))
import Data.Word
import Data.Bits
import GHC.Float(castWord32ToFloat)
bytes = L.toStrict . BB.toLazyByteString
uuid (LLUUID b)=BB.byteString b
header reliable seqNo=BB.word8 (if reliable then 64 else 0)<>BB.word32BE seqNo<>BB.word8 0
low n=BB.word8 255<>BB.word8 255<>BB.word16BE n
useCircuitPacket :: Word32 -> LLUUID -> LLUUID -> Word32 -> B.ByteString
useCircuitPacket seqNo agent session circuit=bytes(header True seqNo<>low 3<>BB.word32LE circuit<>uuid session<>uuid agent)
handshakePacket :: Word32 -> LLUUID -> LLUUID -> B.ByteString
handshakePacket seqNo agent session=bytes(header True seqNo<>low 149<>uuid agent<>uuid session<>BB.word32LE 6)
throttlePacket :: Word32 -> LLUUID -> LLUUID -> Word32 -> B.ByteString
throttlePacket seqNo agent session circuit=bytes(header True seqNo<>low 81<>uuid agent<>uuid session<>BB.word32LE circuit<>BB.word32LE 0<>BB.word8 28<>mconcat(map BB.floatLE [200000,500000,50000,50000,2000000,1000000,500000]))
pingReplyPacket :: Word32 -> Word8 -> B.ByteString
pingReplyPacket seqNo ping=bytes(header False seqNo<>BB.word8 2<>BB.word8 ping)
requestPacket :: Word32 -> LLUUID -> LLUUID -> [Word32] -> Either String B.ByteString
requestPacket seqNo agent session ids
 | null ids || length ids>255 || any(==0)ids=Left "child object request count/ID"
 | otherwise=Right(bytes(header True seqNo<>BB.word8 255<>BB.word8 3<>uuid agent<>uuid session<>BB.word8(fromIntegral(length ids))<>mconcat[BB.word8 0<>BB.word32LE i|i<-ids]))

-- Clone actual successful home AgentUpdate camera/Far, translating camera origin.
-- Header sequence and controls belong to the child circuit. Auth bytes remain private.
childCameraPacket :: Word32 -> Word64 -> Word64 -> B.ByteString -> Either String B.ByteString
childCameraPacket seqNo home child packet
 | B.length packet/=121 || B.index packet 6/=4 || B.index packet 5/=0 = Left "home AgentUpdate extent/ID"
 | any(\v->isNaN v||isInfinite v)[x,y,z,far] = Left "nonfinite home camera/Far"
 | otherwise=Right(bytes(header False seqNo<>BB.byteString(B.take 58(B.drop 6 packet))<>BB.floatLE x<>BB.floatLE y<>BB.floatLE z<>BB.byteString(B.take 40(B.drop 76 packet))<>BB.word32LE 0<>BB.word8 0))
 where
 origin h=(toInteger(h `shiftR` 32),toInteger(h .&. 0xffffffff))
 (hx,hy)=origin home;(cx,cy)=origin child
 f off=castWord32ToFloat(sum[fromIntegral(B.index packet(off+i)) `shiftL` (8*i)|i<-[0..3]])
 x=f 64+fromInteger(hx-cx);y=f 68+fromInteger(hy-cy);z=f 72;far=f 112
