module Viewer.ReflectionLedger
 ( API(..), Ledger(..), emptyLedger, reconcile, Desired(..), Outcome(..) ) where
import qualified Data.Map.Strict as M
import qualified Data.ByteString as B
import Data.Word
import Data.Int
import LLCommon.UUID(LLUUID)
import Renderer.ReflectionLayout
data API=API {apiReset::Word64->IO Int32,apiUpsert::Probe->IO Int32
 ,apiRemove::ProbeKey->IO Int32,apiCommit::Word64->Revisions->Word64->IO Int32
 ,apiQuery::ProbeKey->IO(Either Int32 Observation)}
data Desired=Desired !Word32 !LLUUID !Word64 !(Float,Float,Float) !Float !B.ByteString deriving(Eq,Show)
data Outcome=Outcome !String !Int32 deriving(Eq,Show)
data Ledger=Ledger
 { ledgerEpoch:: !Word64,ledgerResetOK:: !Bool,ledgerNextGeneration:: !Word64
 ,ledgerNextRevision:: !Word64,ledgerPublication:: !Word64
 ,ledgerActive:: !(M.Map Word32 Probe)
 ,ledgerAttempt:: !(Maybe (Revisions,[Desired]))
 ,ledgerCommitOK:: !Bool,ledgerOutcomes:: ![Outcome]
 ,ledgerObservations:: ![(ProbeKey,Either Int32 Observation)] } deriving Show
emptyLedger=Ledger 0 False 0 0 0 M.empty Nothing False [] []
increment n | n==maxBound=ioError(userError "reflection monotonic counter exhausted")
            | otherwise=pure(n+1)
-- Every successful effect is checkpointed immediately via save; a later failure
-- cannot erase the exact identity needed for retirement. Unchanged rejected
-- input is not reissued each frame. Query alone is observational.
reconcile api epoch rev desired initial save=do
 s<-if ledgerEpoch initial/=epoch then do
      rc<-apiReset api epoch
      let t=emptyLedger {ledgerEpoch=epoch,ledgerResetOK=rc==0,ledgerOutcomes=[Outcome "reset" rc]}
      save t;pure t
    else pure initial
 if not(ledgerResetOK s) then pure s else do
  t<-if ledgerAttempt s==Just(rev,desired) then pure s else do
      let a=s {ledgerAttempt=Just(rev,desired),ledgerCommitOK=False,ledgerOutcomes=[]}
      save a
      b<-retireMissing a (M.toList(ledgerActive a))
      c<-applyAll b desired
      if any (\(Outcome _ rc)->rc/=0) (ledgerOutcomes c) then pure c else do
       pub<-increment(ledgerPublication c)
       rc<-apiCommit api epoch rev pub
       let d=c {ledgerPublication=pub,ledgerCommitOK=rc==0,ledgerOutcomes=ledgerOutcomes c++[Outcome "commit" rc]}
       save d;pure d
  observations<-mapM (\p->do q<-apiQuery api (probeKey p);pure(probeKey p,validate p q)) (M.elems(ledgerActive t))
  let final=t {ledgerObservations=observations}
  save final;pure final
 where
 matches p (Desired lid u incarnation center radius raw)=probeLID p==lid && keyUUID(probeKey p)==u
                                            && keyGeneration(probeKey p)==incarnation && probeCenter p==center && probeRadius p==radius && probeRaw p==raw
 hasIdentity p (Desired lid u incarnation _ _ _)=probeLID p==lid && keyUUID(probeKey p)==u && keyGeneration(probeKey p)==incarnation
 retireMissing s []=pure s
 retireMissing s ((lid,p):xs)
  | any(hasIdentity p) desired=retireMissing s xs
  | otherwise=do
    rc<-apiRemove api (probeKey p)
    let t=s {ledgerActive=if rc==0 then M.delete lid(ledgerActive s) else ledgerActive s
            ,ledgerOutcomes=ledgerOutcomes s++[Outcome "remove" rc]}
    save t;retireMissing t xs
 applyAll s []=pure s
 applyAll s (d@(Desired lid u incarnation center radius raw):ds)=do
  let old=M.lookup lid(ledgerActive s)
  if maybe False (\p->matches p d && probeRevisions p==rev) old then applyAll s ds
   else if maybe False (\p->keyUUID(probeKey p)/=u || keyGeneration(probeKey p)/=incarnation) old then pure s
   else do
    let gen=incarnation
    revision<-increment(ledgerNextRevision s)
    let p=Probe (ProbeKey epoch gen u) revision lid center radius raw rev
    rc<-if supportedProbe p then apiUpsert api p else pure 2
    let t=s {ledgerNextGeneration=max gen(ledgerNextGeneration s),ledgerNextRevision=revision
            ,ledgerActive=if rc==0 then M.insert lid p(ledgerActive s) else ledgerActive s
            ,ledgerOutcomes=ledgerOutcomes s++[Outcome "upsert" rc]}
    save t
    -- A failed changed input must not leave an incompatible old identity selected.
    v<-case (rc,old) of
     (0,_)->pure t
     (_,Nothing)->pure t
     (_,Just prior)->do
      rr<-apiRemove api(probeKey prior)
      let w=t {ledgerActive=if rr==0 then M.delete lid(ledgerActive t) else ledgerActive t
              ,ledgerOutcomes=ledgerOutcomes t++[Outcome "withdraw-after-rejection" rr]}
      save w;pure w
    applyAll v ds
 validate p (Right o)
  | obsEpoch o/=keyEpoch(probeKey p) || obsObject o/=keyGeneration(probeKey p) || obsSource o/=probeSource p=Left 3
  | obsState o>6 || obsStatus o>7 || obsMask o>63=Left 1
  | obsState o==4 && (obsReady o==0 || obsStatus o/=0 || obsMask o/=63)=Left 6
  | otherwise=Right o
 validate _ e=e
