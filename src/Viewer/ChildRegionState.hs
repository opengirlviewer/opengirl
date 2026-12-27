-- Pure child-region admission and local-ID namespace. No sockets or scene writes.
module Viewer.ChildRegionState
 ( Endpoint(..), Offer(..), Lease(..), Registry(..), emptyRegistry, admitOffer
 , retireLease, allocateLocal, reserveHome, translatedPosition, validLease, beginEpoch
 , endpointFromDotted, releaseForbidden ) where
import Data.Word
import Data.Bits
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Text.Read(readMaybe)

data Endpoint=Endpoint !Word32 !Word16 deriving(Eq,Ord,Show)

-- | [SEED404] C2 (lane-GUI 2026-12-17): the TeleportFinish sim endpoint ("a.b.c.d", port) in the offer's
-- encoding (first octet most significant, as LLMessage.ChildRegionOffer builds it and the worker connects
-- with). Nothing for anything that is not a dotted IPv4 quad or for port 0.
{-# INLINE endpointFromDotted #-}
endpointFromDotted :: String -> Word16 -> Maybe Endpoint
endpointFromDotted host port = do
 octets<-mapM (\x->readMaybe x::Maybe Int) (split host)
 if length octets/=4 || any (\n->n<0||n>255) octets || port==0 then Nothing
  else Just(Endpoint(foldl (\v n->v*256+fromIntegral n) 0 octets) port)
 where
 split s=case break (=='.') s of (a,[])->[a];(a,_:b)->a:split b
-- | [SEED404] C3 (lane-NET 2026-12-25): may a dying child's event queue still send its done=true? Not when the child
-- was retired as the teleport destination (C2), and not when its sim is the one the root went to last: a child's
-- blocked long poll outlives its home by up to a minute, so the child can belong to a home before the last one,
-- where the retire no longer finds it. Its late release then closed the queue we had just arrived on.
{-# INLINE releaseForbidden #-}
releaseForbidden :: Bool -> Maybe Endpoint -> Endpoint -> Bool
releaseForbidden retired rootDest child=retired || rootDest==Just child
data Offer=Offer {offerHandle:: !Word64,offerEndpoint:: !Endpoint} deriving(Eq,Show)
data Lease=Lease {leaseEpoch:: !Word64,leaseGeneration:: !Word64,leaseOffer:: !Offer} deriving(Eq,Show)
data Registry=Registry
 { registryEpoch:: !Word64,homeHandle:: !Word64,nextGeneration:: !Word64
 , leases:: !(M.Map Word64 Lease),aliases:: !(M.Map (Word64,Word32) Word32)
 , homeIDs:: !(S.Set Word32),nextAlias:: !Word32 } deriving(Eq,Show)
emptyRegistry=Registry 0 0 1 M.empty M.empty S.empty maxBound
beginEpoch epoch home
 | epoch==0 || home==0 = Left "zero session epoch/home"
 | otherwise=Right emptyRegistry {registryEpoch=epoch,homeHandle=home}
origin h=(toInteger(h `shiftR` 32),toInteger(h .&. 0xffffffff))
adjacent home child=let (hx,hy)=origin home;(cx,cy)=origin child
 in child/=home && cx `mod` 256==0 && cy `mod` 256==0 && abs(cx-hx)<=256 && abs(cy-hy)<=256
validLease r l=registryEpoch r==leaseEpoch l && M.lookup (offerHandle(leaseOffer l)) (leases r)==Just l
-- Endpoint replacement requires explicit retire/cleanup first. Duplicate offers do not restart.
admitOffer r epoch o@(Offer h (Endpoint ip port))
 | epoch==0 || homeHandle r==0 = Left "inactive session"
 | epoch/=registryEpoch r = Left "stale offer epoch"
 | ip==0 || ip==maxBound || port==0 = Left "invalid child endpoint"
 | not(adjacent(homeHandle r) h) = Left "nonadjacent/home offer"
 | Just l<-M.lookup h (leases r) = if leaseOffer l==o then Right(r,l,False) else Left "endpoint replacement requires retirement"
 | any ((==offerEndpoint o).offerEndpoint.leaseOffer) (M.elems(leases r)) = Left "endpoint already bound to another region"
 | M.size(leases r)>=8 = Left "eight-child capacity"
 | nextGeneration r==maxBound = Left "generation exhausted"
 | otherwise=let l=Lease epoch (nextGeneration r) o in Right(r {nextGeneration=nextGeneration r+1,leases=M.insert h l(leases r)},l,True)
retireLease r l
 | not(validLease r l) = (r,[])
 | otherwise=let h=offerHandle(leaseOffer l);(gone,keep)=M.partitionWithKey (\(k,_) _->k==h)(aliases r)
 in (r {leases=M.delete h(leases r),aliases=keep},M.elems gone)
-- Aliases are never recycled within an epoch, including kill/reuse of wire local IDs.
-- A wire local ID retains its alias until lease retirement; late lease work is rejected.
allocateLocal r l wire
 | not(validLease r l) = Left "stale lease"
 | wire==0 = Right(r,0)
 | Just a<-M.lookup (h,wire)(aliases r) = Right(r,a)
 | length [()|((k,_),_)<-M.toList(aliases r),k==h]>=8192 = Left "child object/parent alias capacity"
 | otherwise=choose(nextAlias r)
 where
 h=offerHandle(leaseOffer l)
 choose n
  | n<0xf0000000 = Left "child alias range exhausted"
  | S.member n(homeIDs r) = choose(n-1)
  | otherwise=Right(r {aliases=M.insert(h,wire)n(aliases r),nextAlias=n-1},n)
-- Home IDs are authoritative. If one collides with a child alias, retire the whole
-- affected lease before the home insert; caller must apply returned removals first.
reserveHome r wire
 | wire==0 = Left "zero home local ID"
 -- Only the reserved high alias range can collide; ordinary low home IDs
 -- need no retained set entry. Exhaustion ends child admission, never home writes.
 | wire<0xf0000000 = Right(r,[],[])
 | S.notMember wire(homeIDs r) && S.size(homeIDs r)>=131072 =
    Right(emptyRegistry,M.elems(aliases r),M.elems(leases r))
 | otherwise=let owners=S.fromList[h|((h,_),a)<-M.toList(aliases r),a==wire]
                 ls=[l|h<-S.toList owners,Just l<-[M.lookup h(leases r)]]
                 step (a,ids) l=let(b,more)=retireLease a l in(b,ids++more)
                 (r1,removed)=foldl step(r,[])ls
             in Right(r1 {homeIDs=S.insert wire(homeIDs r1)},removed,ls)
translatedPosition r l parent (x,y,z)
 | not(validLease r l) = Left "stale transform lease"
 | any (\v->isNaN v||isInfinite v) [x,y,z] = Left "nonfinite wire position"
 | parent/=0 = Right(x,y,z)
 | otherwise=let { (hx,hy)=origin(homeHandle r); (cx,cy)=origin(offerHandle(leaseOffer l)); px=x+fromInteger(cx-hx); py=y+fromInteger(cy-hy) }
             in if any (\v->isNaN v||isInfinite v) [px,py] then Left "translation overflow" else Right(px,py,z)
