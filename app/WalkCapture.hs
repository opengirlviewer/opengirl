{-# LANGUAGE OverloadedStrings #-}
-- Opt-in screenshot walk adapter. No native recorder or material mutation.
module WalkCapture (Session,newSession,drive,projection,publish,publishReflection,cameraBinding) where
import Control.Monad (unless,when,forM_)
import qualified LifecyclePublication as Publication
import Data.Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import Data.IORef
import Data.Word
import System.Environment (lookupEnv)
import System.IO (withBinaryFile,IOMode(ReadMode))
import System.Directory (doesFileExist,renameFile)
import Viewer.Camera
import Renderer.Types (CameraParams(..))
import qualified Viewer.NetworkReplay as Replay
import qualified Viewer.ReflectionFrame as RF
import qualified Viewer.ReflectionLedger as RL
import qualified Renderer.ReflectionLayout as RP
import qualified Data.Map.Strict as M
import LLCommon.UUID(uuidToString)
import Control.Concurrent(isCurrentThreadBound)

data Command = Command String String Word32 Vec3 Vec3 Vec3 Float Int deriving (Eq,Show)
instance FromJSON Command where
 parseJSON = withObject "walk command" $ \o -> do
  schema <- o .: "schema"
  unless (schema == ("oa-walk-command-v1" :: String)) $ fail "walk schema"
  Command <$> o .: "nonce" <*> o .: "sampleId" <*> o .: "frame" <*> o .: "eye" <*> o .: "lookAt" <*> o .: "up" <*> o .: "verticalFovRadians" <*> o .: "settleFrames"
data Session = Off | Session FilePath FilePath String (IORef (Maybe (Command,Int)))
newSession :: IORef Bool -> IO Session
newSession paused = do
 p <- lookupEnv "OPENGIRL_WALK_COMMAND"
 case p of
  Nothing -> pure Off
  Just path -> do
   out <- lookupEnv "OPENGIRL_WALK_OBSERVATION"
   nonce <- lookupEnv "OPENGIRL_WALK_NONCE"
   writeIORef paused True
   case (out,nonce) of
    (Just target,Just n) | not (null n) -> Session path target n <$> newIORef Nothing
    _ -> fail "walk output/nonce missing"

validate :: Command -> IO ()
validate (Command _ sid _ e t up f settle) = do
 let coords (a,b,c)=[a,b,c]
     delta=vSub t e
     finite x=not (isNaN x || isInfinite x)
 unless (not(null sid) && all finite (f:coords e++coords t++coords up) && f>0 && f<pi && vDot delta delta>0.0001 && settle>=0 && settle<=300) $ fail "invalid walk pose/FOV/settle"
 -- Region Z-up only; near-vertical look cannot define this roll convention.
 let (dx,dy,_)=delta
 unless (dx*dx+dy*dy>0.0001 && vDot (vCross delta up) (vCross delta up)>0.0001) $ fail "walk degenerate up/look"

camera :: Command -> CameraState -> CameraState
camera (Command _ _ _ eye target _ _ _) c =
 let e=slToEnginePos eye; t=slToEnginePos target
     (dx,dy,dz)=vSub t e; d=sqrt(dx*dx+dy*dy+dz*dz)
 in c {camPos=e,camFocus=Just t,camDist=d,camYaw=atan2 dz dx*180/pi,camPitch=asin((-dy)/d)*180/pi,camPanX=0,camPanY=0,camPanZ=0,camFirstPerson=False,camLocked=True}

drive :: Session -> IORef Bool -> IORef CameraState -> Int -> IO ()
drive Off _ _ _ = pure ()
drive (Session path _ nonce ref) paused cam iteration = do
 active <- Replay.isReplayActive
 unless active $ fail "walk requires replay"
 writeIORef paused True
 acquired <- Publication.readCommandOptional 8192 path
 forM_ acquired $ \bytes -> do
  cmd@(Command n sid frame _ _ _ _ _) <- either fail pure (eitherDecodeStrict' bytes)
  unless (n==nonce) $ fail "walk nonce mismatch"
  validate cmd
  old <- readIORef ref
  case old of
   Just (prior@(Command _ oldId _ _ _ _ _ _),_) | oldId==sid -> unless (prior==cmd) $ fail "walk sample mutated"
   _ -> do
    current <- Replay.replayCurrentFrameIdx
    unless (frame>=current) $ fail "walk backward seek prohibited"
    Replay.advanceReplayToFrame frame
    actual <- Replay.replayCurrentFrameIdx
    unless (actual==frame) $ fail "walk frame not reached"
    writeIORef ref (Just(cmd,iteration))
  modifyIORef' cam (camera cmd)

projection :: Session -> Word32 -> Word32 -> CameraParams -> IO CameraParams
projection Off _ _ cp = pure cp
projection (Session _ _ _ ref) w h cp = do
 x<-readIORef ref
 case x of
  Nothing -> pure cp
  Just (Command _ _ _ e t up f _,_) -> pure cp {cpViewMatrix=mat4LookAt (slToEnginePos e) (slToEnginePos t) (slToEnginePos up),cpProjMatrix=mat4Perspective f (fromIntegral w/fromIntegral h) 0.1 1000}

publish :: Session -> Word32 -> Word32 -> Int -> CameraParams -> IO ()
publish Off _ _ _ _ = pure ()
publish (Session _ output _ ref) w h iteration cp = do
 x<-readIORef ref
 case x of
  Nothing -> pure ()
  Just (Command nonce sid frame eye target up f settle,first) -> when (iteration==first || iteration==first+settle) $ do
   actual<-Replay.replayCurrentFrameIdx
   unless (actual==frame) $ fail "walk replay moved during held sample"
   let payload=object ["schema" .= ("oa-walk-camera-application-v1"::String),"nonce" .= nonce,"sampleId" .= sid,"requestedFrame" .= frame,"actualReplayFrame" .= actual,"applicationIteration" .= first,"observedIteration" .= iteration,"settledIterations" .= (iteration-first),"eyeRegionRequested" .= eye,"lookAtRegionRequested" .= target,"upRegionRequested" .= up,"eyeEngineApplied" .= cpPosition cp,"verticalFovRadians" .= f,"configuredExtent" .= [w,h],"viewMatrixApplied" .= cpViewMatrix cp,"projectionMatrixApplied" .= cpProjMatrix cp,"scope" .= ("CPU camera parameters; not GPU readback or completed present"::String)]
   Publication.publishOptional output (encode payload)

-- Two bounded snapshots per fixed hold, after EndFrame returns. The ledger's
-- actual query was taken before EndFrame; this is not a fence/present assertion.
publishReflection :: Session -> Int -> IO ()
publishReflection Off _ = pure ()
publishReflection (Session _ output _ ref) iteration = do
 held<-readIORef ref
 case held of
  Just(Command nonce sid frame _ _ _ _ settle,first) | iteration==first || iteration==first+settle -> do
   actual<-Replay.replayCurrentFrameIdx
   unless(actual==frame) $ fail "reflection held frame moved"
   bound<-isCurrentThreadBound
   unless bound $ fail "reflection observation requires bound render thread"
   ledger<-RF.readReflectionNativeLedger
   let key k=object["epoch".=RP.keyEpoch k,"incarnation".=RP.keyGeneration k,"uuid".=uuidToString(RP.keyUUID k)]
       revisions (RP.Revisions s m e)=object["scene".=s,"material".=m,"environment".=e]
       probe p=object["key".=key(RP.probeKey p),"sourceRevision".=RP.probeSource p,"localID".=RP.probeLID p,"centerEngine".=RP.probeCenter p,"radius".=RP.probeRadius p,"rawParams".=B.unpack(RP.probeRaw p),"revisions".=revisions(RP.probeRevisions p)]
       outcome (RL.Outcome name rc)=object["operation".=name,"status".=rc]
       observation (k,Left rc)=object["key".=key k,"callStatus".=rc]
       observation (k,Right o)=object["key".=key k,"callStatus".=(0::Int),"state".=RP.obsState o,"status".=RP.obsStatus o,"sourceRevision".=RP.obsSource o,"readyGeneration".=RP.obsReady o,"capturedRevisions".=revisions(RP.obsCaptured o),"faceMask".=RP.obsMask o,"publication".=RP.obsPublication o]
       payload=object["schema".=("oa-reflection-held-v1"::String),"nonce".=nonce,"sampleId".=sid,"actualReplayFrame".=actual,"applicationIteration".=iteration,"boundOSThread".=bound,"epoch".=RL.ledgerEpoch ledger,"resetOK".=RL.ledgerResetOK ledger,"commitOK".=RL.ledgerCommitOK ledger,"publication".=RL.ledgerPublication ledger,"sources".=map probe(M.elems(RL.ledgerActive ledger)),"outcomes".=map outcome(RL.ledgerOutcomes ledger),"queries".=map observation(RL.ledgerObservations ledger),"scope".=("Native query sampled before EndFrame; exported after its return. No completed-present claim."::String)]
   let target=output++".reflection.json"
   Publication.publishOptional target (encode payload)
  _->pure ()

-- The same parser and projection math used by ordinary application, for the
-- explicitly bound post-lifecycle camera. This is CPU intent, not a present.
cameraBinding :: B.ByteString -> Word32 -> Word32 -> Either String Value
cameraBinding bytes w h = do
 Command _ _ _ e t up f _ <- eitherDecodeStrict' bytes
 pure $ object ["extent".=[w,h],"eyeEngine".=slToEnginePos e,
   "viewMatrix".=mat4LookAt (slToEnginePos e) (slToEnginePos t) (slToEnginePos up),
   "projectionMatrix".=mat4Perspective f (fromIntegral w/fromIntegral h) 0.1 1000]
