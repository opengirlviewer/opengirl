{-# LANGUAGE OverloadedStrings, ForeignFunctionInterface #-}
-- In-process, default-off held2499 fixture. All mutations use scene-success
-- publication; all observations call the real native query at the named seam.
module ReflectionLifecycle (Session,newSession,drive,cameraApplied,beforeEndFrame,afterEndFrame) where
import Control.Concurrent(isCurrentThreadBound)
import Control.Exception(mask_,onException,try,SomeException)
import Control.Monad(unless,when,forM,forM_)
import qualified LifecyclePublication as Publication
import qualified WalkCapture
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson
import Data.IORef
import Data.List(nub)
import qualified Data.Map.Strict as M
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import System.Environment(lookupEnv)
import System.Directory(doesFileExist)
import System.IO(withBinaryFile,IOMode(ReadMode))
import LLCommon.UUID(uuidToString)
import LLMessage.ReflectionProbe90(probeRaw90)
import LLMessage.PackedParticle86(encodedBytes)
import Viewer.SceneTypes
import qualified Viewer.SceneFFI as S
import qualified Viewer.SceneBuffer as SB
import qualified Viewer.ParticlePublication as PP
import qualified Viewer.ReflectionPublication as RP
import qualified Viewer.ReflectionFrame as RF
import qualified Viewer.ReflectionLedger as G
import qualified Viewer.NetworkReplay as Replay
import qualified Renderer.ReflectionLayout as R
import qualified Renderer.ReflectionWire as W
import Renderer.Types(CameraParams(..))
import Data.Word(Word32)
import qualified Data.Text as T
import ReflectionLifecycleProtocol
foreign import stdcall unsafe "GetCurrentThreadId" currentThreadId :: IO Word32

data State=State
 { current::Maybe Command, complete::Bool, firstIteration::Int
 , originals::[SceneObject], target::Maybe SceneObject
 , oldKeys::[R.ProbeKey], initialKey::Maybe R.ProbeKey, priorProbe::Maybe R.Probe
 , records::[Value], recordBytes::Integer, recordCount::Int, frequency::Integer, cameraState::Maybe(Int,Value), fixedCamera::Maybe Value, latest::Maybe Value, originalWalk::Maybe B.ByteString, cameraCommand::Maybe B.ByteString }
data Session=Off | Session FilePath FilePath String (IORef State)
newSession :: IO Integer -> IO Session
newSession qpf=do
 enabled<-lookupEnv "OA1_REFLECTION_LIFECYCLE"
 case enabled of
  Nothing->pure Off
  Just "0"->pure Off
  Just "1"->do
   _<-Publication.publicationMutex
   path<-required "OA1_REFLECTION_LIFECYCLE_COMMAND"
   output<-required "OA1_REFLECTION_LIFECYCLE_OUTPUT"
   n<-required "OPENGIRL_WALK_NONCE"
   _<-required "OPENGIRL_WALK_COMMAND"
   exists<-doesFileExist output
   unless(not exists) $ fail "lifecycle output must be fresh"
   f<-qpf
   unless(f>0) $ fail "lifecycle QPC frequency"
   Session path output n <$> newIORef(State Nothing False 0 [] Nothing [] Nothing Nothing [] 0 0 f Nothing Nothing Nothing Nothing Nothing)
  _->fail "invalid lifecycle opt-in"
 where required name=lookupEnv name >>= maybe (fail("missing "++name)) (\s->if null s then fail name else pure s)

guardHeld :: IO ()
guardHeld=do
 bound<-isCurrentThreadBound
 active<-Replay.isReplayActive
 f<-Replay.replayCurrentFrameIdx
 unless(bound && active && f==2499) $ fail "lifecycle bound thread/replay boundary"
finite :: Float -> Bool
finite x=not(isNaN x || isInfinite x)
strip :: SceneObject -> SceneObject
strip o=o{soReflectionExtraParams=Nothing,soParticleBlock=Nothing}
sceneObject :: Integral a => a -> IO SceneObject
sceneObject lid=S.sceneGetObject(fromIntegral lid) >>= maybe (fail "lifecycle scene identity absent") (pure.S.cToSceneObject)
apply :: Session -> SceneObject -> IO ()
apply sess o=do
 append sess(object["phase".=("scene-input"::String),"payload".=show o])
 SB.applySceneInsert o
 actual<-sceneObject(soLocalID o)
 unless(show(strip actual)==show(strip o)) $ fail "lifecycle scene insertion/readback mismatch"
 append sess(object["phase".=("scene-readback"::String),"payload".=show actual])
-- The counted list below preserves the exact published nine bytes, not a claim
-- that unrelated raw ExtraParams survived the native SceneObject conversion.
bindRoles :: IO [SceneObject]
bindRoles=do
 r<-RP.readReflectionPublication
 p<-PP.readParticlePublication
 g<-S.sceneGetGeneration
 let ids=nub(M.keys(RP.probeSources r)++M.keys(PP.publicationSources p))
 unless(length ids<=320) $ fail "lifecycle role snapshot capacity"
 rows<-forM ids $ \lid->do
  o<-sceneObject lid
  let rr=M.lookup lid(RP.probeSources r);pp=M.lookup lid(PP.publicationSources p)
  forM_ rr $ \x->unless(RP.reflectionUUID x==soFullID o) $ fail "reflection role UUID mismatch"
  forM_ pp $ \x->unless(PP.ppUUID x==soFullID o) $ fail "particle role UUID mismatch"
  pure o{soReflectionExtraParams=(\x->B.pack[1,144,0,9,0,0,0]<>probeRaw90(RP.reflectionParams x)) <$> rr
        ,soParticleBlock=encodedBytes.PP.ppDecoded <$> pp}
 g2<-S.sceneGetGeneration
 r2<-RP.readReflectionPublication
 p2<-PP.readParticlePublication
 unless(g==g2 && RP.probeRevision r==RP.probeRevision r2 && RP.probeEpoch r==RP.probeEpoch r2 &&
        PP.publicationRevision p==PP.publicationRevision p2 && PP.publicationEpoch p==PP.publicationEpoch p2) $
  fail "lifecycle role snapshot changed"
 pure rows

drive :: Session -> Int -> IO Integer -> IO ()
drive Off _ _=pure ()
drive sess@(Session path _ expected ref) iteration clock=do
 acquired<-Publication.readCommand 4096 path
 forM_ acquired $ \bytes->do
  cmd<-either fail pure(eitherDecodeStrict' bytes)
  s<-readIORef ref
  fresh<-either fail pure(acceptCommand expected(current s)(complete s) cmd)
  when fresh $ mask_ $ do
   guardHeld
   ledger<-RF.readReflectionNativeLedger
   let keys=map R.probeKey(M.elems(G.ledgerActive ledger))
       remembered=nub(oldKeys s++keys)
   unless(length remembered<=64) $ fail "lifecycle key history capacity"
   writeIORef ref s{current=Just cmd,complete=False,firstIteration=iteration,oldKeys=remembered,priorProbe=M.lookup 4050(G.ledgerActive ledger)}
   observe sess iteration clock "before-operation" False
   persist sess
   actionBefore<-clock
   (case step cmd of
    0->do
     rows<-bindRoles
     o<-maybe (fail "captured4050 role absent") pure (lookup 4050[(soLocalID x,x)|x<-rows])
     unless(uuidToString(soFullID o)=="93ffa1f7-5890-c12c-5486-e9fdc48f0ef6" &&
            soParentID o==0 && soScaleX o==256 && soScaleY o==256 && soScaleZ o==256 &&
            all finite[soPosX o,soPosY o,soPosZ o] &&
            soReflectionExtraParams o==Just(B.pack[1,144,0,9,0,0,0]<>B.replicate 9 0)) $
       fail "lifecycle target not declared captured static probe"
     modifyIORef' ref(\x->x{originals=rows,target=Just o})
     append sess (object["phase".=("bound-role-inputs"::String),"sceneObjects".=map show rows,
                         "rawRoleScope".=("native scene readback plus exact published role bytes"::String)])
    1->do o<-getTarget ref;apply sess o{soPosX=soPosX o+1}
    2->do
     -- Existing global publication epoch primitive. Preserve/reapply every
     -- non-target role through ordinary successful scene application.
     rows<-bindRoles
     let ids=map soLocalID rows
     baseline<-originals <$> readIORef ref
     unless(ids==map soLocalID baseline) $ fail "lifecycle role membership changed before reset"
     append sess(object["phase".=("pre-reset-role-inputs"::String),"sceneObjects".=map show rows])
     RP.withReflectionMutation $ do
      SB.applySceneKill[4050]
      PP.resetParticlePublication
      mapM_ (apply sess) [o|o<-rows,soLocalID o/=4050]
     absent<-S.sceneGetObject 4050
     unless(maybe True (const False) absent) $ fail "lifecycle target kill not applied"
    3->do o<-getTarget ref;apply sess o{soPosX=soPosX o+1}
    4->getTarget ref >>= apply sess
    5->transitionCamera sess cmd iteration False
    6->transitionCamera sess cmd iteration True
    _->fail "unreachable lifecycle step") `onException` (try(persist sess) >>= \r -> pure (r :: Either SomeException ()))
   actionAfter<-clock
   append sess(object["phase".=("source-action-returned"::String),"step".=step cmd,"nonce".=nonce cmd,"QPCBefore".=actionBefore,"QPCAfter".=actionAfter,"applicationIteration".=iteration])
   observe sess iteration clock "after-source-application" False
   persist sess
 where getTarget ref=target <$> readIORef ref >>= maybe (fail "lifecycle unbound target") pure

keyJSON k=object["epoch".=R.keyEpoch k,"incarnation".=R.keyGeneration k,"uuid".=uuidToString(R.keyUUID k)]
revJSON (R.Revisions s m e)=object["scene".=s,"material".=m,"environment".=e]
probeJSON p=object["key".=keyJSON(R.probeKey p),"source".=R.probeSource p,
 "localID".=R.probeLID p,"center".=R.probeCenter p,"radius".=R.probeRadius p,
 "rawParams".=B.unpack(R.probeRaw p),"revisions".=revJSON(R.probeRevisions p)]
obsJSON (Left rc)=object["callStatus".=rc]
obsJSON (Right o)=object["callStatus".=(0::Int),"epoch".=R.obsEpoch o,
 "incarnation".=R.obsObject o,"source".=R.obsSource o,"readyGeneration".=R.obsReady o,
 "capturedRevisions".=revJSON(R.obsCaptured o),"state".=R.obsState o,
 "status".=R.obsStatus o,"faceMask".=R.obsMask o,"publication".=R.obsPublication o]

observe :: Session -> Int -> IO Integer -> String -> Bool -> IO ()
observe Off _ _ _ _=pure ()
observe sess@(Session _ _ _ ref) iteration clock phase mayComplete=do
 s<-readIORef ref
 case current s of
  Nothing->pure ()
  Just cmd->do
   guardHeld
   unless(iteration-firstIteration s<=12000) $ fail "lifecycle phase iteration bound"
   ledger<-RF.readReflectionNativeLedger
   publication<-RP.readReflectionPublication
   sceneGen<-S.sceneGetGeneration
   let selected=M.lookup 4050(G.ledgerActive ledger)
       keys=nub(oldKeys s++maybe [] (\p->[R.probeKey p]) selected)
   qs<-forM keys $ \k->do
    t0<-currentThreadId
    q0<-clock
    result<-W.queryProbe k
    q1<-clock
    t1<-currentThreadId
    unless(t0==t1) $ fail "lifecycle query thread changed"
    pure(k,result,q0,q1)
   let resetGone=step cmd==2 && selected==Nothing && G.ledgerResetOK ledger &&
                 G.ledgerCommitOK ledger && maybe False((/=G.ledgerEpoch ledger).R.keyEpoch)(initialKey s)
       oldGone=all(\(_,o,_,_)->either (\rc->rc==3 || rc==5) (\x->R.obsState x==6 || (R.obsState x==0 && R.obsReady x==0)) o) qs
       expectedCenter=do
        o<-target s
        let x=soPosX o + (if step cmd==1 || step cmd==3 then 1 else 0)
        pure(negate(soPosY o),soPosZ o,negate x)
       freshSource p=if step cmd>=5
         then maybe False (\old->R.probeKey old==R.probeKey p && R.probeSource old==R.probeSource p)(priorProbe s)
         else step cmd==0 || step cmd==3 || maybe False ((<R.probeSource p).R.probeSource)(priorProbe s)
       ready=case selected of
        Nothing->False
        Just p->Just(R.probeCenter p)==expectedCenter && freshSource p && any(\(k,o,_,_)->k==R.probeKey p && either (const False)(readyMatches p)o) qs &&
          G.ledgerCommitOK ledger && G.ledgerResetOK ledger &&
          (step cmd<3 || maybe False(\old->R.keyEpoch old/=R.keyEpoch(R.probeKey p))(initialKey s))
       done=mayComplete && (step cmd<5 || iteration>firstIteration s) && (if step cmd==2 then resetGone && oldGone && not(null qs) else ready)
   when mayComplete $ unless(maybe False ((==iteration).fst)(cameraState s)) $ fail "lifecycle missing same-frame camera application"
   now<-clock
   thread<-currentThreadId
   let value=object["phase".=phase,"command".=show cmd,"nonce".=nonce cmd,"step".=step cmd,
        "operation".=operation cmd,"cameraBoundary".=(if step cmd<5 then "original-fixed" else operation cmd),"QPC".=now,"OSThreadID".=thread,"boundOSThread".=True,"applicationIteration".=iteration,"replayFrame".=(2499::Int),
        "QPCFrequency".=frequency s,"cameraApplication".=fmap (\(i,v)->object["iteration".=i,"parameters".=v])(cameraState s),
        "sceneGeneration".=sceneGen,"publicationEpoch".=RP.probeEpoch publication,
        "publicationRevision".=RP.probeRevision publication,"nativeEpoch".=G.ledgerEpoch ledger,
        "nativePublication".=G.ledgerPublication ledger,"resetOK".=G.ledgerResetOK ledger,
        "commitOK".=G.ledgerCommitOK ledger,"expected".=fmap probeJSON selected,
        "outcomes".=[object["operation".=name,"status".=rc]|G.Outcome name rc<-G.ledgerOutcomes ledger],
        "queries".=[object["key".=keyJSON k,"QPCBefore".=a,"QPCAfter".=b,"actual".=obsJSON o]|(k,o,a,b)<-qs],
        "nativePhaseComplete".=done,"scope".=("Fresh native query; renderer frame/resource witness remains separate"::String)]
   -- Retain every incomplete/transition row. Stable held phases keep a fresh
   -- latest ACK every frame plus a declared periodic history sample, not a
   -- claim that every held query was retained in history. No history eviction.
   when(not(complete s) || not done || phase/="after-EndFrame" || iteration `mod` 120==0) $ append sess value
   modifyIORef' ref(\x->x{latest=Just value})
   when mayComplete $ modifyIORef' ref(\x->x{complete=done,
     initialKey=if done && step cmd==0 then R.probeKey <$> selected else initialKey x})
append :: Session -> Value -> IO ()
append Off _=pure ()
append (Session _ _ _ ref) value=do
 s<-readIORef ref
 let bytes=toInteger(L.length(encode value));total=recordBytes s+bytes
 unless(recordCount s<8192 && total<=16*1024*1024) $ fail "lifecycle observation cap"
 writeIORef ref s{records=value:records s,recordBytes=total,recordCount=recordCount s+1}
beforeEndFrame :: Session -> Int -> IO Integer -> IO ()
beforeEndFrame Off _ _=pure ()
beforeEndFrame sess@(Session _ _ _ ref) i clock=do
 s<-readIORef ref
 when(current s/=Nothing && not(complete s)) $ observe sess i clock "before-EndFrame" False
afterEndFrame :: Session -> Int -> IO Integer -> IO ()
afterEndFrame Off _ _=pure ()
afterEndFrame sess@(Session _ output _ ref) i clock=do
 s<-readIORef ref
 when(current s/=Nothing) $ do
  observe sess i clock "after-EndFrame" True
  persist sess
persist :: Session -> IO ()
persist Off=pure ()
persist (Session _ output _ ref)=do
  new<-readIORef ref
  let payload=object["schema".=("oa-reflection-lifecycle-observations-v1"::String),
       "nativePhaseComplete".=complete new,"command".=fmap show(current new),
       "step".=fmap step(current new),"nonce".=fmap nonce(current new),
       "records".=reverse(records new),"latest".=latest new,"historyPolicy".=("all incomplete/transition rows; stable held sample each120 iterations; fresh latest each frame"::String),"scope".=("native observations only; no presented acceptance"::String)]
  Publication.publish output (encode payload)

cameraApplied :: Session -> Word32 -> Word32 -> Int -> CameraParams -> IO ()
cameraApplied Off _ _ _ _=pure ()
cameraApplied (Session _ _ _ ref) w h iteration cp=do
 s<-readIORef ref
 when(current s/=Nothing) $ do
  let value=object["extent".=[w,h],"eyeEngine".=cpPosition cp,
        "viewMatrix".=cpViewMatrix cp,"projectionMatrix".=cpProjMatrix cp]
  case cameraCommand s of
   Nothing->do
    unless(maybe True (==value)(fixedCamera s)) $ fail "lifecycle CPU camera/projection changed"
    writeIORef ref s{cameraState=Just(iteration,value),fixedCamera=Just value}
   Just bytes | iteration==firstIteration s->do
    -- drive publishes after ordinary WalkCapture.drive this iteration.
    -- The old pose is required here and cannot produce an outside ACK.
    unless(Just value==fixedCamera s) $ fail "outside transition old camera changed before application"
    writeIORef ref s{cameraState=Just(iteration,value)}
   Just bytes->do
    let extentOf (Object o)=KM.lookup "extent" o
        extentOf _=Nothing
    unless((fixedCamera s >>= extentOf)==Just(toJSON [w,h])) $ fail "outside extent changed"
    expected<-either fail pure(WalkCapture.cameraBinding bytes w h)
    unless(value==expected) $ fail "outside bound CPU camera/projection mismatch"
    writeIORef ref s{cameraState=Just(iteration,value),fixedCamera=Just value}


-- No scene/epoch mutation: publish a separately named ordinary WalkCapture
-- command only after acceptCommand has required the fresh completed predecessor.
transitionCamera :: Session -> Command -> Int -> Bool -> IO ()
transitionCamera Off _ _ _=fail "outside transition requires lifecycle"
transitionCamera sess@(Session _ _ expected ref) cmd iteration restoring=do
 s<-readIORef ref
 path<-lookupEnv "OPENGIRL_WALK_COMMAND" >>= maybe (fail "outside walk path") pure
 previous<-Publication.readCommand 8192 path >>= maybe (fail "outside walk command missing") pure
 when restoring $ unless(cameraCommand s==Just previous) $ fail "outside camera command replaced"
 let base=if restoring then originalWalk s else Just previous
 bytes<-maybe (fail "outside original camera absent") pure base
 value<-either fail pure(eitherDecodeStrict' bytes :: Either String Value)
 fields<-case value of Object o->pure o;_->fail "outside walk object"
 let required k v=unless(KM.lookup k fields==Just v) $ fail "outside walk identity"
 required "schema" (String "oa-walk-command-v1")
 required "nonce" (String (T.pack expected))
 required "frame" (Number 2499)
 let overrides=if restoring
       then ["sampleId".=("reflection4050-restored-original"::String)]
       else ["sampleId".=("reflection4050-outside-root618"::String),
             "eye".=([176.82533264160156,139.560791015625,1562.1898193359375]::[Double]),
             "lookAt".=([176.82533264160156,145.560791015625,1559.1898193359375]::[Double]),
             "up".=([0,0,1]::[Int]),"verticalFovRadians".=(1.0471975511965976::Double)]
     additions=case object (("settleFrames".=(300::Int)):overrides) of Object x->x;_->KM.empty
     next=L.toStrict(encode(Object(KM.union additions fields)))
 unless(B.length next<=8192) $ fail "outside camera command cap"
 append sess(object["phase".=("camera-expectation-retired"::String),
   "step".=step cmd,"applicationIteration".=iteration,"priorCPUParameters".=fixedCamera s,
   "walkCommand".=Object(KM.union additions fields),
   "scope".=("configured root618 camera; fresh application and native result required"::String)])
 Publication.publish path (L.fromStrict next)
 modifyIORef' ref(\x->x{originalWalk=if restoring then originalWalk x else Just previous,
   cameraCommand=Just next})
