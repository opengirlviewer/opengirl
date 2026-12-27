-- Bounded framing of child UDP traffic. Uses the viewer's own object decoders.
module LLMessage.ChildRegionWire
 ( Datagram(..), Message(..), decodeDatagram, decodeMessage, Terse(..) ) where
import qualified Data.ByteString as B
import Data.Bits
import Data.Word
import GHC.Float(castWord32ToFloat)
import LLMessage.PacketHeader(extraHeaderLen,splitExtraHeader)
import LLMessage.ZeroCoding(zeroCodeDecode,zeroCodeCheckRuns,ZeroRunProblem(..))
import Viewer.UdpCircuit(parseOneObjectBlock,parseCompressedBlob,omegaGate)
import Viewer.SceneTypes
import LLCommon.UUID(LLUUID)

data Datagram=Datagram {datagramSequence:: !Word32,datagramReliable:: !Bool
 ,datagramAcks:: ![Word32],datagramBody:: !B.ByteString} deriving Show
data Terse=Terse !Word32 ![Float] !B.ByteString deriving Show
data Message
 = ObjectRows !Word64 ![(SceneObject,Maybe PrimLight)]
 | CachedRows !Word64 ![(Word32,Word32)]
 | TerseRows !Word64 ![Terse]
 | KillRows ![Word32]
 | Ping !Word8
 | Handshake !B.ByteString
 | AckRows ![Word32]
 | Disable
 | Unhandled !Word32
 deriving Show

le :: (Bits a,Num a) => B.ByteString -> Int -> Int -> a
le b off n=foldr (\i a->(a `shiftL` 8).|.fromIntegral(B.index b(off+i))) 0 [0..n-1]
be :: (Bits a,Num a) => B.ByteString -> Int -> Int -> a
be b off n=foldl (\a i->(a `shiftL` 8).|.fromIntegral(B.index b(off+i))) 0 [0..n-1]
require True _=Right ()
require False e=Left e
-- Check expansion before zeroCodeDecode allocates. Zero runs include only the
-- payload after the six-byte fixed header, read with the codec's own run rule
-- (each extra 00 inside a run is 256 zeros); a run cut off by the end is refused.
expanded b=case zeroCodeCheckRuns 65536 b of
 Left ZeroRunPastLimit->Left "child zero-code expansion limit"
 Left ZeroRunCutOff->Left "truncated child zero run"
 Right _->Right ()

decodeDatagram raw=do
 require(B.length raw>=7 && B.length raw<=65507)"child datagram extent"
 let flags=B.head raw
 (stripped,acks)<-if testBit flags 4 then do
   let n=fromIntegral(B.last raw);start=B.length raw-1-4*n
   require(start>=7)"invalid appended ACK extent"
   pure(B.take start raw,[be raw(start+4*i)4|i<-[0..n-1]])
  else Right(raw,[])
 if testBit flags 7 then expanded stripped else Right ()
 let decoded=if testBit flags 7 then zeroCodeDecode stripped else stripped
 require(B.length decoded>=7 && B.length decoded<=65536)"decoded child extent"
 -- Byte 5 counts extra-header bytes AFTER the message number, inside the zero-coded part
 -- (LLMessage.PacketHeader): taken out here, so decodeMessage sees number ++ body as before.
 (_extra,body)<-maybe(Left "child extra header past the datagram")Right
   (splitExtraHeader(extraHeaderLen raw)(B.drop 6 decoded))
 pure(Datagram(be raw 1 4)(testBit flags 6)acks body)

decodeMessage body=do
 require(not(B.null body))"empty child message"
 if B.head body/=255 then high(B.head body)(B.tail body) else do
  require(B.length body>=2)"short child message ID"
  if B.index body 1/=255 then Right(Unhandled(0x10000+fromIntegral(B.index body 1))) else do
   require(B.length body>=4)"short low child message ID"
   let ident=be body 2 2::Word32;p=B.drop 4 body
   case ident of
    148->require(B.length p>=10)"short RegionHandshake">>Right(Handshake p)
    152->Right Disable
    65531->AckRows <$> fixedIDs p
    _->Right(Unhandled(0x20000+ident))
 where
 high 1 p= require(B.length p==5)"StartPingCheck extent">>Right(Ping(B.head p))
 high 12 p=do (h,n,b)<-header p; ObjectRows h <$> full n b
 high 13 p=do (h,n,b)<-header p; ObjectRows h <$> compressed n b
 high 14 p=do
  (h,n,b)<-header p
  require(B.length b==n*12)"cached object extent"
  Right(CachedRows h [(le b(i*12)4,le b(i*12+4)4)|i<-[0..n-1]])
 high 15 p=do (h,n,b)<-header p; TerseRows h <$> terse n b
 high 16 p=KillRows <$> fixedIDs p
 high k _=Right(Unhandled(fromIntegral k))
 header p=do
  require(B.length p>=11)"child object header"
  Right(le p 0 8,fromIntegral(B.index p 10),B.drop 11 p)
 end b=require(B.null b)"trailing child object bytes"
 full 0 b=end b>>Right []
 full n b=case parseOneObjectBlock b of
  Nothing->Left "child full object decode"
  Just(o,l,_,rest)->do
   require(B.length rest<B.length b)"child object parser made no progress"
   ((o,l):) <$> full(n-1)rest
 compressed 0 b=end b>>Right []
 compressed n b=do
  require(B.length b>=6)"compressed child length prefix"
  let size=le b 4 2::Int
  require(B.length b>=6+size)"compressed child extent"
  case parseCompressedBlob (le b 0 4) (B.take size(B.drop 6 b)) of
   Nothing->Left "compressed child object decode"
   Just(o,l,_)->((o,l):) <$> compressed(n-1)(B.drop(6+size)b)
 terse 0 b=end b>>Right []
 terse n b=do
  require(not(B.null b))"terse child length prefix"
  let len=fromIntegral(B.head b)
  require(B.length b>=1+len+2)"terse child extent"
  let blob=B.take len(B.tail b);tail0=B.drop(1+len)b;tn=le tail0 0 2::Int
  require(B.length tail0>=2+tn)"terse child texture extent"
  require(len>=6)"truncated child terse identity"
  if B.index blob 5/=0 then do
   require(len>=60)"truncated child avatar terse"
   terse(n-1)(B.drop(2+tn)tail0)
  else do
   require(len>=44)"truncated child object terse"
   let f i=castWord32ToFloat(le blob i 4)
       q i lo hi=lo+fromIntegral(le blob i 2::Word16)/65535*(hi-lo)
       (ox,oy,oz)=omegaGate "child-terse" (128/65535) (q 38 (-64)64,q 40 (-64)64,q 42 (-64)64)
       av=[ox,oy,oz]
       values=[f 6,f 10,f 14]++[q i (-128)128|i<-[18,20,22]]++[q i (-1)1|i<-[30,32,34,36]]++av
       tex=B.take tn(B.drop 2 tail0)
   require(all(\v->not(isNaN v||isInfinite v))values)"nonfinite child terse"
   require(tn==0 || (tn>=4 && (le tex 0 4::Int)==tn-4))"terse child texture inner extent"
   (Terse(le blob 0 4)values(B.drop 4 tex):) <$> terse(n-1)(B.drop(2+tn)tail0)
 fixedIDs p=do
  require(not(B.null p))"empty child ID count"
  let n=fromIntegral(B.head p)
  require(B.length p==1+4*n)"child ID array extent"
  Right[le p(1+4*i)4|i<-[0..n-1]]
