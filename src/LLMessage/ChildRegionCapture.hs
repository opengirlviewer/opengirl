-- Additive named EQG-envelope record; never masquerades as a home UDP record.
module LLMessage.ChildRegionCapture
 ( childRecordName, legacyChildRecordName, isChildRecordName, encodeChildRecord, decodeChildRecord, ChildRecord(..) ) where
import LLCommon.LLSD
import Viewer.ChildRegionState
import qualified Data.ByteString as B
import Data.Bits
import Data.Word
import qualified Data.Map.Strict as M

childRecordName :: String
childRecordName="__OpenGirlChildRegionV1"
-- | [NAME-SCRUB 2026-12-16] The name captures made before the project rename carry; replay
-- still reads them (on the name-scrub allow list). New captures write 'childRecordName'.
legacyChildRecordName :: String
legacyChildRecordName="__BabygirlChildRegionV1"
isChildRecordName :: String -> Bool
isChildRecordName n=n==childRecordName||n==legacyChildRecordName
data ChildRecord=ChildRecord
 { childRecordHome:: !Word64, childRecordLease:: !Lease
 , childRecordAction:: !String, childRecordPayload:: !B.ByteString } deriving Show
b64 n=LLSDBinary(B.pack[fromIntegral(n `shiftR` k)|k<-[56,48..0]])
b32 n=LLSDBinary(B.pack[fromIntegral(n `shiftR` k)|k<-[24,16..0]])
encodeChildRecord (ChildRecord home (Lease epoch generation (Offer h (Endpoint ip port))) action payload)=
 LLSDMap $ M.fromList [("version",LLSDInteger 1),("home",b64 home),("epoch",b64 epoch)
 ,("generation",b64 generation),("region",b64 h),("ip",b32 ip)
 ,("port",LLSDInteger(fromIntegral port)),("action",LLSDString action)
 ,("payload",LLSDBinary payload)]
decodeChildRecord body=do
 case mapGet "version" body of LLSDInteger 1->Right ();_->Left "child capture version"
 home<-number 8 "home";epoch<-number 8 "epoch";generation<-number 8 "generation"
 region<-number 8 "region";ip<-number 4 "ip"
 port<-case mapGet "port" body of LLSDInteger n|n>0&&n<=65535->Right(fromIntegral n);_->Left "child capture port"
 action<-case mapGet "action" body of LLSDString n|n `elem` ["open","recv","sent","close","eqg"]->Right n;_->Left "child capture action"
 payload<-case mapGet "payload" body of LLSDBinary b|B.length b<=1048576->Right b;_->Left "child capture payload extent"
 if home==0||epoch==0||generation==0 then Left "child capture identity zero" else
  Right(ChildRecord home (Lease epoch generation(Offer region(Endpoint ip port))) action payload)
 where
 number :: (Bits a,Num a) => Int -> String -> Either String a
 number size key=case mapGet key body of
  LLSDBinary b|B.length b==size->Right(B.foldl'(\n byte->(n `shiftL` 8).|.fromIntegral byte)0 b)
  _->Left("child capture field extent: "++key)
