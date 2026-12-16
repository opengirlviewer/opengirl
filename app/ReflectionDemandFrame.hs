{-# LANGUAGE OverloadedStrings #-}
module ReflectionDemandFrame (collect,generateVolumes,flush) where
import qualified ReflectionDemand as D
import qualified Renderer.ReflectionLayout as L
import Viewer.ReflectionFrame(readReflectionNativeLedger)
import Viewer.ReflectionActivation(localProbesEnabled)
import qualified Viewer.ReflectionLedger as G
import Viewer.ReflectionDelivery(readReflectionDelivery)
import Viewer.ReflectionPublication(readReflectionMutation)
import Viewer.SceneFFI
import Viewer.SceneTypes
import LLCommon.UUID
import qualified Viewer.NetworkReplay as Replay
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Data.Aeson
import Data.IORef
import Data.Word(Word32,Word64)
import qualified Viewer.Frame.DrawLoopBody as DLB
import Renderer.FFI(engineRegisterVolume)
import Foreign.Marshal.Utils(with)
import Foreign.Ptr(castPtr)
import Control.Concurrent(isCurrentThreadBound)
import System.Environment(lookupEnv)
import System.IO.Unsafe(unsafePerformIO)
import System.Directory(renameFile)
import Control.Monad

{-# NOINLINE enabled #-}
enabled :: Bool
enabled=localProbesEnabled
{-# NOINLINE latest #-}
latest :: IORef (Maybe Value)
latest=unsafePerformIO(newIORef Nothing)

{-# NOINLINE volumePending #-}
volumePending :: IORef (Maybe (Int,D.Header,[SceneObject]))
volumePending=unsafePerformIO(newIORef Nothing)
{-# NOINLINE volumeLatest #-}
volumeLatest :: IORef (Maybe Value)
volumeLatest=unsafePerformIO(newIORef Nothing)

-- Bounded retained actual registration observations, keyed by epoch/full shape.
-- These are historical calls, never proof of current residency or native readiness.
{-# NOINLINE volumeRegistered #-}
volumeRegistered :: IORef (M.Map (Word64,String) Value,Bool)
volumeRegistered=unsafePerformIO(newIORef(M.empty,False))

-- Latest complete attempt only, not a history of every native preparation.
-- The caller invokes the ordinary pumps immediately with these sets. No cache
-- survives this call; failed/stale copies return empty sets on this same frame.
collect :: Int -> IO Integer -> IO (S.Set LLUUID,S.Set LLUUID)
collect frame clock
 | not enabled=pure(S.empty,S.empty)
 | otherwise=do
  writeIORef volumePending Nothing
  boundSource<-Replay.replayCurrentFrameIdx
  before<-clock
  barrier<-readReflectionMutation
  scene<-sceneGetGeneration
  transform<-sceneGetTransformGeneration
  (material,environment,delivered)<-readReflectionDelivery
  ledger<-readReflectionNativeLedger
  if not(delivered && G.ledgerCommitOK ledger && G.ledgerResetOK ledger) || snd barrier/=0
   then save before boundSource "UncommittedOrMutatingSource" Null [] (S.empty,S.empty)
   else do
    (rc,raw,result)<-D.snapshot (G.ledgerEpoch ledger) 0
    case result of
     Left why->save before boundSource why (object["returnStatus".=rc,"rawHeader".=B.unpack raw]) [] (S.empty,S.empty)
     Right(h,rows)->do
      let matching=[p|p<-M.elems(G.ledgerActive ledger),L.keyUUID(L.probeKey p)==D.hProbe h]
          expected p=D.Expected (G.ledgerEpoch ledger) 0 (G.ledgerPublication ledger)
            (L.keyGeneration(L.probeKey p)) (L.probeSource p) scene transform material environment (D.hProbe h)
          checked=case matching of
           [p]->D.validate (expected p) h rows
           _->Left "ProbeNotInCommittedLedger"
      currentObjects<-mapM (sceneGetObject . D.rLocalID) rows
      let identityOK _ Nothing = False
          identityOK r (Just c) =
            let o=cToSceneObject c
            in soFullID o==D.rObject r &&
               (D.rReason r/=20 || soMeshID o==Just(D.rAsset r)) &&
               (D.rReason r/=53 || (soPCode o==9 && soMeshID o==Nothing && not(soIsSculpt o)))
          identities=zipWith identityOK rows currentObjects
      sceneAfter<-sceneGetGeneration
      transformAfter<-sceneGetTransformGeneration
      barrierAfter<-readReflectionMutation
      deliveryAfter<-readReflectionDelivery
      let stable=scene==sceneAfter && transform==transformAfter && barrier==barrierAfter
                  && deliveryAfter==(material,environment,delivered)
          details=object["returnStatus".=rc,"rawHeader".=B.unpack raw,"header".=show h
                         ,"attempt".=D.hAttempt h,"ticketSerial".=D.hTicket h
                         ,"nativeFrame".=D.hFrame h,"nativeQPC".=D.hQpc h
                         ,"stableSource".=stable,"rowIdentityChecks".=identities]
      case checked of
       Left why->save before boundSource why details rows (S.empty,S.empty)
       Right requests | not stable || not(and identities)->save before boundSource "SceneIdentityOrRevisionChanged" details rows (S.empty,S.empty)
       Right requests->do
        let volumes=[cToSceneObject o|(row,Just o)<-zip rows currentObjects,(D.rKind row,D.rReason row)==(5,53)]
        writeIORef volumePending(Just(frame,h,volumes))
        save before boundSource "ValidatedDemandNotResourceReadiness" details rows (D.textureRequests requests,D.meshRequests requests)
 where
  save :: Integer -> Word32 -> String -> Value -> [D.Row] -> (S.Set LLUUID,S.Set LLUUID) -> IO (S.Set LLUUID,S.Set LLUUID)
  save before source why details rows sets=do
   after<-clock
   writeIORef latest(Just(object["schema".=("oa-reflection-demand1013-v1"::String)
       ,"applicationIteration".=frame,"replaySource".=source,"appQPCBefore".=before,"appQPCAfter".=after
       ,"outcome".=why,"snapshot".=details,"rows".=map show rows
       ,"texturePumpCandidates".=map uuidToString(S.toList(fst sets))
       ,"meshPumpCandidates".=map uuidToString(S.toList(snd sets))
       ,"scope".=("Latest snapshot/candidate admission only; inspection rows never fetched. API success is not readiness; app QPC and native preparation QPC remain separate."::String)]))
   pure sets

-- Consume only this frame's full validated copy, never a retained partial queue.
-- Shared generation budget was reset by the caller once; this function does not reset it.
generateVolumes :: DLB.DrawLoopBodyCtx -> Int -> IO ()
generateVolumes ctx frame=when enabled $ do
 batch<-atomicModifyIORef' volumePending(\x->(Nothing,x))
 case batch of
  Nothing->pure()
  Just(at,h,objects)->do
   bound<-isCurrentThreadBound
   unless bound(fail "volume generation requires bound render thread")
   barrier<-readReflectionMutation
   scene<-sceneGetGeneration
   transform<-sceneGetTransformGeneration
   delivered<-readReflectionDelivery
   ledger<-readReflectionNativeLedger
   current<-mapM (sceneGetObject . soLocalID) objects
   let same a (Just c)=let b=cToSceneObject c in soFullID a==soFullID b && soLocalID a==soLocalID b &&
                         soVolume a==soVolume b && soPCode b==9 && soMeshID b==Nothing && not(soIsSculpt b)
       same _ Nothing=False
       probes=[p|p<-M.elems(G.ledgerActive ledger),L.keyUUID(L.probeKey p)==D.hProbe h]
       probeOK=case probes of
        [p]->L.keyGeneration(L.probeKey p)==D.hGeneration h && L.probeSource p==D.hSource h
        _->False
   sceneAfter<-sceneGetGeneration
   transformAfter<-sceneGetTransformGeneration
   barrierAfter<-readReflectionMutation
   deliveryAfter<-readReflectionDelivery
   let stable=at==frame && snd barrier==0 && barrierAfter==barrier &&
         scene==D.hScene h && sceneAfter==scene && transform==D.hTransform h && transformAfter==transform &&
         delivered==(D.hMaterial h,D.hEnvironment h,True) && deliveryAfter==delivered &&
         G.ledgerEpoch ledger==D.hEpoch h && G.ledgerPublication ledger==D.hPublication h &&
         G.ledgerCommitOK ledger && G.ledgerResetOK ledger && probeOK && and(zipWith same objects current)
   if not stable then writeIORef volumeLatest(Just(object["outcome".=("StaleVolumeDemand"::String),"attempt".=D.hAttempt h]))
   else do
    let unique=M.elems(M.fromList[(soVolume o,o)|o<-objects])
    results<-forM unique $ \o->do
     let vp=soVolume o
     prior<-M.lookup vp <$> readIORef(DLB.dlbVolCacheRef ctx)
     DLB.ensureVolumeCached ctx (soLocalID o) vp
     cached<-M.lookup vp <$> readIORef(DLB.dlbVolCacheRef ctx)
     case cached of
      Nothing->pure(object["localID".=soLocalID o,"uuid".=uuidToString(soFullID o),"outcome".=("DeferredOrGenerationFailed"::String)])
      Just(vb,ib,count,faces)->do
       with (volumeToC vp) $ \key->engineRegisterVolume (castPtr key) vb ib count (fromIntegral(length faces))
                                    (map (fromIntegral . fst) faces) (map (fromIntegral . snd) faces)
       let observed=object["epoch".=D.hEpoch h,"frame".=frame,"attempt".=D.hAttempt h,"ticket".=D.hTicket h,
             "scene".=scene,"transform".=transform,"localID".=soLocalID o,"uuid".=uuidToString(soFullID o),"volumeParams".=show vp,
             "wasCached".=maybe False(const True)prior,"vertexBuffer".=vb,"indexBuffer".=ib,"indexCount".=count,
             "faces".=faces,"outcome".=("RegistrationCallReturned; native preparation readiness pending"::String)]
       atomicModifyIORef' volumeRegistered $ \ (records,overflow)->
        let key=(D.hEpoch h,show vp) in
        if M.member key records || M.size records<2048 then ((M.insert key observed records,overflow),())
        else ((records,True),())
       pure observed
    unless(null unique)$writeIORef volumeLatest(Just(object["frame".=frame,"attempt".=D.hAttempt h,"ticket".=D.hTicket h,
      "scene".=scene,"transform".=transform,"uniqueShapes".=length unique,"results".=results,
      "scope".=("Generation/registration calls only; no draw submission or native readiness inferred"::String)]))

flush :: IO ()
flush=when enabled$do
 volume<-atomicModifyIORef' volumeLatest(\x->(Nothing,x))
 volumePath<-lookupEnv "OPENGIRL_REFLECTION_READINESS"
 case (volumePath,volume) of
  (Just file,Just row)->do
   let out=file++".volume.json"
   (registered,overflow)<-readIORef volumeRegistered
   let payload=object["latest".=row,"registeredByEpochAndShape".=M.elems registered,
         "observationOverflow".=overflow,"observationCapacity".=(2048::Int),
         "scope".=("Bounded historical registration calls, not current native readiness; overflow leaves observation coverage unavailable"::String)]
   BL.writeFile(out++".tmp")(encode payload)
   renameFile(out++".tmp")out
  _->pure()
 path<-lookupEnv "OPENGIRL_REFLECTION_READINESS"
 value<-atomicModifyIORef' latest(\x->(Nothing,x))
 case (path,value) of
  (Just file,Just row)->do
   let out=file++".demand.json"
   BL.writeFile(out++".tmp")(encode row)
   renameFile(out++".tmp")out
  _->pure()
