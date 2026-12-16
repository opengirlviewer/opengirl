{-# LANGUAGE BangPatterns #-}
module Main where
import qualified OpenGirl.Env
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.ByteString as B
import Data.List (sortOn,foldl')
import Control.Monad (unless,forM_)
import Control.Exception(evaluate,try,ErrorCall)
import Data.IORef
import Control.Concurrent.STM(newTVarIO,atomically,writeTVar)
import Data.Maybe(isNothing)
import Foreign(peekElemOff)
import GHC.Float(castFloatToWord32)
import GHC.Stats
import GHC.Conc(getAllocationCounter)
import GHC.Clock(getMonotonicTimeNSec)
import LLCommon.UUID
import Viewer.LegacyReferenceDelta
import qualified Viewer.LegacyRequestQueue as Q
import qualified Viewer.TexturePriorityView as PV
check label b=unless b(fail label)
uuid :: Int -> LLUUID
uuid n=LLUUID(B.pack(replicate 12 0++[fromIntegral(div n 16777216),fromIntegral(div n 65536),fromIntegral(div n 256),fromIntegral n]))
full d s demand=(M.unionWith min d(M.map fst demand),M.unionWith max s(M.map snd demand))
overrides d s demand=(M.mapWithKey (\u (v,_)->maybe v(min v)(M.lookup u d))demand,
                        M.mapWithKey (\u (_,v)->maybe v(max v)(M.lookup u s))demand)
key d s av u=(if S.member u av then 1 else 0, PV.findWithDefault 1e10 u d / max 1(let r=PV.findWithDefault 1 u s in r*r))
whenMetadata n action=if mod n 97==0 then action else pure ()
main=do
 OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
 let ids=map uuid[1..8000]
     d=M.fromList(zip ids(map fromIntegral[1..8000]))
     s=M.fromList[(u,fromIntegral(mod i 31)/3)| (i,u)<-zip[1..]ids]
     av=S.fromList(take 73 ids)
     demand=M.fromList[(u,(fromIntegral i,fromIntegral(mod i 17)))|(i,u)<-zip[1..] (take 1400 ids)]
     override0=PV.seed d s demand
     merged=PV.fromPages d s override0
     q=Q.fromList(Just(uncurry (\x y->key x y av)merged)) [] ids
     pinned=take 7(reverse ids)
     qp=Q.fromList(Just(uncurry (\x y->key x y av)merged)) pinned ids
 check "plain exact" (Q.toList(Q.fromList Nothing [] [3,2,3::Int])==[3,2,3])
 check "sticky exact" (take 7(Q.toList qp)==pinned)
 check "timed activation preserves exact queue" (Q.toList(Q.activate (uncurry (\x y->key x y av)merged) pinned(Q.fromList Nothing [] ids))==Q.toList qp)
 let go 0 _ _ _ _ _ _=pure()
     go n od os oa old oldMerged oldQ=do
       let u=uuid(mod n 8000+1)
           nd=if mod n 7==0 then M.delete u od else M.insert u (fromIntegral(mod n 211)) od
           ns=if mod n 5==0 then M.delete u os else M.insert u (fromIntegral(mod n 37)/9) os
           na=if mod n 13==0 then S.insert u oa else S.delete u oa
           next=if mod n 3==0 then Nothing else Just(fromIntegral(mod n 17),fromIntegral(mod n 31)/7)
           new=maybe(M.delete u old)(\v->M.insert u v old)next
           ((!ds,!rs),!changed)=mergeTexturePriorities(od,os,oa,old) oldMerged nd ns na [(u,next)] new
           nq=Q.reprice (key ds rs na)(S.toList changed) oldQ
           actual=Q.toList nq
           expected=sortOn(\x->(key ds rs na x,x))ids
       check "same-state full priority overlay" ((PV.toAscList ds,PV.toAscList rs)==let(a,b)=full nd ns new in(M.toAscList a,M.toAscList b))
       check "exact pending request order" (actual==expected)
       whenMetadata n $ do
         let (truthD,truthR)=full nd ns new
         check "view count/keys" (PV.size ds==M.size truthD && PV.keysSet ds==M.keysSet truthD)
         check "view lookup/member" (all(\v->PV.lookup v ds==M.lookup v truthD &&
                PV.findWithDefault 7 v rs==M.findWithDefault 7 v truthR &&
                PV.member v ds==M.member v truthD)ids)

       let (_,_,prices,_)=mergeTexturePublication(od,os,oa,old) oldMerged nd ns na [(u,next)] new
           (_,known)=Q.modeKnown True(key ds rs na)[] prices oldQ
       check "production direct/class-token path" (Q.toList known==expected)
       case Q.pop nq of
         Nothing->fail "lost pending queue"
         Just(first,tailq)->check "pop and membership" (first==head expected && Q.size tailq==7999)
       go (n-1) nd ns na new (PV.overrides ds) nq
 go (1200::Int) d s av demand override0 q
 let changed=uuid 7999;new=M.insert changed (0,20) demand
     ((ds,rs),ks)=mergeTexturePriorities(d,s,av,demand)override0 d s av[(changed,Just(0,20))]new
     exact=Q.reprice (key ds rs av)(S.toList ks)q
 check "stale-queue negative" (Q.toList q/=Q.toList exact)
 let allPinned=Q.fromList(Just(key(fst merged)(snd merged)av)) pinned ids
 check "reprice retains protected sticky order" (take 7(Q.toList(Q.reprice(key ds rs av)ids allPinned))==pinned)
 let removes=[(u,Nothing)|u<-M.keys demand]
     ((rd,rs'),_)=mergeTexturePriorities(d,s,av,demand)override0 d s av removes M.empty
 check "epoch reset" ((PV.toAscList rd,PV.toAscList rs')==(M.toAscList d,M.toAscList s))
 putStrLn "RICH tailbudget Haskell PASS 1200 exact overlay/request-order frames; plain/sticky/pop/stale-negative/epoch"

 -- Real mode policy: active -> empty -> changed ordinary caller order. A stale
 -- Just key deliberately produces the old ordering and falsifies the control.
 let oldKey u=(0,fromIntegral u::Float)
     (armed,activeQ)=Q.mode True oldKey [2] [] (Q.fromList Nothing [] [1,2,3::Int])
     (offKey,offQ)=Q.mode False oldKey [] [] activeQ
     future=Q.fromList offKey [] [3,2,1::Int]
 check "last legacy clears key" (isNothing offKey)
 check "leave preserves pending/sticky" (Q.toList offQ==Q.toList activeQ)
 check "future ordinary order uses new publication" (Q.toList future==[3,2,1])
 check "stale key negative" (Q.toList(Q.fromList armed [] [3,2,1]) /= Q.toList future)
 -- Same-pubGen memo retirement; shared ordinary UUID remains in wanted.
 memo<-newIORef [1,2,3::Int]
 initial<-readIORef memo
 let removed=Q.retainMembers True(S.fromList[2,3])initial
 writeIORef memo removed
 saved<-readIORef memo
 let later=Q.retainMembers False(S.fromList[2,3])saved
 check "retirement persists same pubGen" (later==[2,3])
 check "unmemoed retirement negative" (Q.retainMembers False(S.fromList[2,3])initial/=later)
 putStrLn "Lifecycle PASS active-empty-new ordinary order; memo removal/shared-owner/same-pubGen"
 forM_ [1,31,32,33,63,64,65,257] $ \count->do
   let us=take count ids
       price u=(if S.member u av then 1 else 0,
                case mod(B.last(uuidBytes u))7 of
                  0->0;1->(-0);2->(-2);3->1/0;4->(-1/0);_->3)
       ref=sortOn(\u->(price u,u))us
       queue=Q.fromList(Just price)[] (reverse us)
       drain x=case Q.pop x of Nothing->[];Just(u,rest)->u:drain rest
   check "chunk boundary/negative zero/infinity/tie/pop order" (Q.toList queue==ref && drain queue==ref)
   let reversePrices=[(u,(0,fromIntegral i))|(i,u)<-zip[0..](reverse us)]
       (_,repriced)=Q.modeKnown True price [] reversePrices queue
   check "unordered input fallback" (Q.toList repriced==reverse us)


 -- Reused slots deliberately REVERSE UUID rank. Slot-index ordering is a
 -- falsified implementation, including within a single 32-slot page.
 let lo=uuid 90001;mid=uuid 90002;hi=uuid 90003
     eq _=(0,1::Float)
     beforeQ=Q.fromList(Just eq)[][lo,mid]
     reusedQ=Q.publish(Just eq)[][mid,hi]beforeQ
     owner0=M.fromList[(lo,(1,1)),(mid,(1,1))]
     page0=PV.seed M.empty M.empty owner0
     page1=PV.patchPages M.empty M.empty
       [(lo,False,0,0,False,False),(hi,True,1,1,False,False)]page0
     oldViews=PV.fromPages M.empty M.empty page0
     newViews=PV.fromPages M.empty M.empty page1
 check "queue stable reused slot" (Q.slotOf hi reusedQ==Q.slotOf lo beforeQ && Q.slotOf hi reusedQ<Q.slotOf mid reusedQ)
 check "UUID tie beats slot order" (Q.toList reusedQ==[mid,hi] && Q.toList reusedQ/=[hi,mid])
 check "old queue snapshot retained" (Q.toList beforeQ==[lo,mid])
 check "priority slot reused" (PV.slotOf hi page1==PV.slotOf lo page0)
 check "priority old snapshot retained" (PV.toAscList(fst oldViews)==[(lo,1),(mid,1)] &&
       PV.toAscList(fst newViews)==[(mid,1),(hi,1)] &&
       PV.size(fst newViews)==2 && PV.keysSet(fst newViews)==S.fromList[mid,hi])
 let prepared=[(lo,(0,0)),(mid,(0,9)),(hi,(0,1))]
 case Q.pop beforeQ of
  Nothing->fail "late-pop setup"
  Just(popped,lateQ)->do
   let (_,after)=Q.modeKnown True eq[] prepared lateQ
       (_,stale)=Q.modeKnown True eq[] prepared beforeQ
   check "late pop never resurrected" (popped==lo && Q.toList after==[mid] && Q.slotOf lo after==Nothing)
   check "stale prepared membership negative" (Q.toList stale/=Q.toList after)
   let replacement=Q.publish(Just eq)[][mid,hi]lateQ
       (_,afterReuse)=Q.modeKnown True eq[][(lo,(0,0))]replacement
   check "late price cannot hit reused UUID slot" (Q.toList afterReuse==[mid,hi])
 -- Force new snapshots, retain old queue/page objects, read them AFTER churn.
 let churn 0 _ _ _ kept=forM_ kept $ \(queue,pages,want)->do
       check "retained queue lifetime" (Q.toList queue==want)
       let(v,_)=PV.fromPages M.empty M.empty pages
       check "retained page lifetime" (map fst(PV.toAscList v)==want && PV.size v==2)
     churn n prev pages queue kept=do
       let a=uuid(100000+n*2);b=uuid(100001+n*2);want=[a,b]
           rows=[(u,False,0,0,False,False)|u<-prev]++[(a,True,1,1,False,False),(b,True,1,1,False,False)]
           p'=PV.patchPages M.empty M.empty rows pages
           q'=Q.publish(Just eq)[] [b,a]queue
           (_,np,cap)=PV.pageStats p'
           (_,nq,qcap)=Q.queueStats q'
       check "bounded reused page slots" (np==1 && cap<=2 && nq==1 && qcap<=2)
       check "churn UUID order" (Q.toList q'==want)
       churn(n-1)want p' q' ((q',p',want):kept)
 churn (256::Int)[] PV.empty Q.empty []
 let zd=M.fromList[(lo,-0),(mid,0)]
     zr=M.fromList[(lo,0),(mid,1/0)]
     zo=M.fromList[(lo,(0,-0)),(mid,(-0,1/0))]
     zp=PV.seed zd zr zo
     (zv,zs)=PV.fromPages zd zr zp
     (truthD,truthS)=full zd zr zo
 check "base-first Float bits" (all(\u->fmap castFloatToWord32(PV.lookup u zv)==fmap castFloatToWord32(M.lookup u truthD) &&
    fmap castFloatToWord32(PV.lookup u zs)==fmap castFloatToWord32(M.lookup u truthS))[lo,mid])
 nanResult<-try(evaluate(Q.size(Q.fromList(Just(\_ ->(0,0/0)))[][lo])))::IO(Either ErrorCall Int)
 check "NaN policy remains refusal" (case nanResult of Left _->True;Right _->False)
 let replacement=M.insert lo(7,3)owner0
     ((dupD,dupR),_)=mergeTexturePriorities(M.empty,M.empty,S.empty,owner0)page0 M.empty M.empty S.empty
        [(lo,Nothing),(lo,Just(7,3))]replacement
 check "epoch duplicate UUID reduces before page mutation" ((PV.toAscList dupD,PV.toAscList dupR)==let(a,b)=full M.empty M.empty replacement in(M.toAscList a,M.toAscList b))
 putStrLn "Paged generations PASS reused reverse UUID ties / retained snapshots / late pops / bounded churn"

 enabled<-getRTSStatsEnabled
 check "profile RTS statistics enabled (-T)" enabled
 forM_ [("prefix",ids,q),("scattered",[ids!!mod(i*37)8000|i<-[0..7999]],q),
         ("all-ready",ids,Q.fromList(Just(key(fst merged)(snd merged)av))[][])] $ \(shape,inputIds,inputQ)->
  forM_ [152,1465] $ \count->do
   pub<-newTVarIO merged
   queueRef<-newTVarIO inputQ
   samples<-mapM (\n->do
     before<-getRTSStats
     bytesBefore<-getAllocationCounter
     t0<-getMonotonicTimeNSec
     let changes=[(u,Just(fromIntegral(n+i),fromIntegral(mod i 19)))|(i,u)<-zip[1..](take count inputIds)]
     _<-evaluate(foldl'(\a(u,v)->a+B.length(uuidBytes u)+maybe 0(\(x,y)->truncate(x+y))v)0 changes)
     t1<-getMonotonicTimeNSec
     newD<-evaluate(applyPriorityDelta changes demand)
     t2<-getMonotonicTimeNSec
     let ((!a,!b),!ks,prices,stamps)=mergeTexturePublication(d,s,av,demand)override0 d s av changes newD
     _<-evaluate(PV.overrideSize(PV.overrides a)+PV.overrideSize(PV.overrides b)+S.size ks)
     t3<-getMonotonicTimeNSec
     let (_,!next)=Q.modeKnown True(key a b av)[] prices inputQ
     _<-evaluate(Q.size next)
     t4<-getMonotonicTimeNSec
     atomically $ do
       writeTVar pub(a,b)
       writeTVar queueRef next
     withTextureDistances stamps $ \pu pd len->do
       -- Actual serializer, CPU callback only. Native mutex/update cost remains
       -- an explicitly unmeasured runtime addition, never charged zero.
       firstByte<-peekElemOff pu 0
       lastDistance<-peekElemOff pd(len-1)
       check "POD publication" (len==S.size ks && firstByte==0 && lastDistance>=0)
     t5<-getMonotonicTimeNSec
     bytesAfter<-getAllocationCounter
     after<-getRTSStats
     let times=map(\x->fromIntegral x/1000::Double)[t1-t0,t2-t1,t3-t2,t4-t3,t5-t4,t5-t1,t5-t0]
         gc=gcs after-gcs before
     putStrLn("PROFILE,"++shape++","++show count++","++show n++","++show gc++","++show(bytesBefore-bytesAfter)++","++concatMap(\x->show x++",")times)
     pure times) [1..300::Int]
   forM_ (zip[0..]["fixture","applyDemand","overlay","reprice","publish+POD","production-Haskell","with-fixture"]) $ \(column,name)->do
     let sorted=sortOn id [xs!!column|xs<-samples]
     putStrLn("STAGE shape="++shape++" changed="++show count++" queue="++show(Q.size inputQ)++" n=300 "++name++" p50us="++show(sorted!!150)++" p99us="++show(sorted!!296))
