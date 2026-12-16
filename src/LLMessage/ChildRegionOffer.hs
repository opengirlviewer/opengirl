module LLMessage.ChildRegionOffer
 ( decodeEnableSimulator, AgentCommunication, communicationAgent, communicationEndpoint
 , communicationSeed, decodeAgentCommunication ) where
import LLCommon.LLSD
import LLCommon.UUID(LLUUID,isNull)
import Viewer.ChildRegionState(Endpoint(..),Offer(..))
import qualified Data.ByteString as B
import qualified Data.Vector as V
import Data.Bits
import Data.Word
import Text.Read(readMaybe)
import Network.URI(parseURI,uriScheme,uriAuthority,uriUserInfo)

-- Deliberately no Show instance: a seed capability is private operational input.
data AgentCommunication=AgentCommunication
 {communicationAgent:: !LLUUID,communicationEndpoint:: !Endpoint,communicationSeed:: !String}
bytes n x=case x of LLSDBinary b | B.length b==n->Right b;_->Left "invalid fixed binary field"
bigEndian :: (Bits a, Num a) => B.ByteString -> a
bigEndian=B.foldl' (\a b->shiftL a 8 .|. fromIntegral b) 0
port x=case x of LLSDInteger n | n>0 && n<=65535->Right(fromIntegral n);_->Left "invalid port"
size info k=case mapGet k info of LLSDUndefined->Right ();LLSDInteger 256->Right ();_->Left "unsupported region extent"
decodeEnableSimulator body=case mapGet "SimulatorInfo" body of
 LLSDArray rows | not(V.null rows) && V.length rows<=8->mapM one(V.toList rows)
 _->Left "invalid SimulatorInfo array"
 where
 one info=do
  h<-bytes 8(mapGet "Handle" info)
  ip<-bytes 4(mapGet "IP" info)
  p<-port(mapGet "Port" info)
  size info "RegionSizeX";size info "RegionSizeY"
  pure(Offer (bigEndian h::Word64)(Endpoint (bigEndian ip::Word32) p))
decodeAgentCommunication body=do
 a<-case mapGet "agent-id" body of LLSDUUID u | not(isNull u)->Right u;_->Left "invalid communication agent"
 address<-case mapGet "sim-ip-and-port" body of LLSDString s->Right s;_->Left "invalid communication endpoint"
 ep<-endpoint address
 seed<-case mapGet "seed-capability" body of LLSDString s->Right s;LLSDURI s->Right s;_->Left "invalid seed type"
 case parseURI seed of
  Just u | uriScheme u=="https:",Just auth<-uriAuthority u,null(uriUserInfo auth),length seed<=4096->Right(AgentCommunication a ep seed)
  _->Left "invalid HTTPS seed"
 where
 endpoint s=case break(==':')s of
  (host,':':ps)->do
   p<-maybe(Left "invalid endpoint port")Right(readMaybe ps::Maybe Int)
   octets<-mapM (\x->maybe(Left "invalid IPv4")Right(readMaybe x::Maybe Int))(split host)
   if length octets/=4 || any(\n->n<0||n>255)octets || p<=0 || p>65535 then Left "invalid IPv4 endpoint"
    else Right(Endpoint(foldl(\v n->v*256+fromIntegral n)0 octets)(fromIntegral p))
  _->Left "invalid endpoint syntax"
 split s=case break(=='.')s of(a,[])->[a];(a,_:b)->a:split b
