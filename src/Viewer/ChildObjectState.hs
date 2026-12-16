-- Wire identity/order planning. Native writes and success publication are separate.
module Viewer.ChildObjectState
 ( ObjectLedger(..), Entry(..), emptyLedger, planInsert, planKill, forgetLease
 , newerSequence, checkedParent, deadTree ) where
import Viewer.ChildRegionState
import LLCommon.UUID (LLUUID,isNull)
import Data.Word
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data Entry = Entry { entryUUID :: !LLUUID, entryParent :: !Word32
                   , entrySequence :: !Word32 } deriving (Eq,Show)
data ObjectLedger = ObjectLedger
 { entries :: !(M.Map (Word64,Word32) Entry)
 , stamps :: !(M.Map (Word64,Word32) Word32) } deriving (Eq,Show)
emptyLedger = ObjectLedger M.empty M.empty
-- RFC1982-style half-range comparison; equal/ambiguous/reordered is not newer.
newerSequence :: Word32 -> Word32 -> Bool
newerSequence now old = let d=now-old in d/=0 && d<0x80000000

checkedParent ledger h lid parent = walk S.empty parent (0::Int)
 where
 walk _ 0 _ = Right ()
 walk seen n depth
  | n==lid || S.member n seen = Left "cyclic child-region parent chain"
  | depth>=64 = Left "child-region parent depth exceeds64"
  | otherwise = case M.lookup (h,n) (entries ledger) of
     Nothing -> Right ()
     Just e -> walk (S.insert n seen) (entryParent e) (depth+1)

deadTree ledger h roots = go (S.fromList roots)
 where
 go found =
  let next=S.union found (S.fromList [lid | ((region,lid),e)<-M.toList(entries ledger)
                                               ,region==h,S.member(entryParent e)found])
  in if next==found then found else go next

-- Drop aliases rather than recycle them: a new UUID at an old wire localID must
-- not inherit the old object's children, particle/probe source, or native cache.
dropKeys r ledger h gone =
 let keys=S.map (\lid->(h,lid)) gone
     removed=[a | (k,a)<-M.toList(aliases r),S.member k keys]
 in (r {aliases=M.withoutKeys (aliases r) keys}
    ,ledger {entries=M.withoutKeys(entries ledger)keys},removed)

planInsert r ledger lease seqNo lid uuid parent
 | not(validLease r lease) = Left "stale object lease"
 | lid==0 || isNull uuid = Left "invalid child object identity"
 | Just old<-M.lookup(h,lid)(stamps ledger),not(newerSequence seqNo old) = Left "stale/duplicate child object packet"
 | M.notMember(h,lid)(stamps ledger) && length [()|((k,_),_)<-M.toList(stamps ledger),k==h]>=8192 = Left "child identity history capacity8192"
 | otherwise = do
    checkedParent ledger h lid parent
    let reused=case M.lookup(h,lid)(entries ledger) of Just e->entryUUID e/=uuid;_->False
        gone=if reused then deadTree ledger h [lid] else S.empty
        (r0,b0,removed)=dropKeys r ledger h gone
    (r1,a)<-allocateLocal r0 lease lid
    (r2,p)<-allocateLocal r1 lease parent
    let b1=b0 {entries=M.insert(h,lid)(Entry uuid parent seqNo)(entries b0)
              ,stamps=foldl (\m wire->M.insertWith (\new old->if newerSequence new old then new else old) (h,wire) seqNo m) (M.insert(h,lid)seqNo(stamps b0)) (S.toList gone)}
    Right(r2,b1,a,p,removed)
 where h=offerHandle(leaseOffer lease)

-- Stale kills cannot select newer roots. Retiring a selected parent also
-- invalidates its descendants conservatively. Tombstones survive kills. The
-- fixed history budget rejects new identities rather than forgetting ordering.
planKill r ledger lease seqNo lids
 | not(validLease r lease) = Left "stale kill lease"
 | any(==0)lids = Left "zero child kill identity"
 | otherwise =
   let eligible=[lid|lid<-lids,maybe True (newerSequence seqNo)(M.lookup(h,lid)(stamps ledger))]
       gone=deadTree ledger h eligible
       allKeys=S.union(S.fromList [lid|((k,lid),_)<-M.toList(stamps ledger),k==h]) gone
   in if S.size allKeys>8192 then Left "child kill history capacity8192" else
      let (r1,b1,removed)=dropKeys r ledger h gone
          stamp m lid=M.insertWith (\new old->if newerSequence new old then new else old) (h,lid) seqNo m
      in Right(r1,b1 {stamps=foldl stamp(stamps b1)(S.toList gone)},removed)
 where h=offerHandle(leaseOffer lease)

forgetLease ledger lease =
 let h=offerHandle(leaseOffer lease)
 in ledger {entries=M.filterWithKey(\(k,_) _->k/=h)(entries ledger)
           ,stamps=M.filterWithKey(\(k,_) _->k/=h)(stamps ledger)}
