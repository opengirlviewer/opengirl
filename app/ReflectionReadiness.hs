{-# LANGUAGE OverloadedStrings #-}
-- Removable, default-off target observation. No requests or residency mutation.
module ReflectionReadiness (sample,flush) where
import Data.Aeson
import Data.IORef
import Data.Word
import System.Environment(lookupEnv)
import System.IO.Unsafe(unsafePerformIO)
import System.Directory(renameFile)
import Control.Monad
import Control.Concurrent(isCurrentThreadBound)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import qualified Data.Set as S
import Foreign
import LLCommon.UUID
import Viewer.SceneFFI
import Viewer.SceneTypes
import Viewer.ReflectionPublication
import Viewer.ParticlePublication(particleEnqueueEpoch)
import Viewer.ReflectionDelivery
import qualified Viewer.NetworkReplay as Replay
import Viewer.MeshCache(MeshCache,peekMesh,inFrustumResidentSet)
import Renderer.MeshBuffersFFI
import Renderer.FFI(rendererLookupTexture,rendererGetTextureResolution,rendererSnapshotResolvedTextures,rendererSnapshotInFlightTextures,rendererSnapshotFailedTextures,rendererSnapshotPermanentlyDropped)

{-# NOINLINE config #-}
config :: Maybe FilePath
config=unsafePerformIO(lookupEnv "OPENGIRL_REFLECTION_READINESS")
{-# NOINLINE history #-}
history :: IORef (Maybe Int,[Value],Bool)
history=unsafePerformIO(newIORef(Nothing,[],False))
u s=maybe(error "fixed readiness UUID")id(uuidFromString s)

-- Bounded raw parent records; no inferred native world transform.
parentRecords :: [Word32] -> Word32 -> IO Value
parentRecords seen lid
 | lid==0 = pure(object["end".=("root"::String)])
 | lid `elem` seen = pure(object["unavailable".=("parent-cycle"::String),"localID".=lid])
 | length seen>=8 = pure(object["unavailable".=("parent-depth-cap"::String),"localID".=lid])
 | otherwise = do
    found<-sceneGetObject lid
    case found of
     Nothing->pure(object["unavailable".=("missing-parent"::String),"localID".=lid])
     Just native->do
      let o=cToSceneObject native
      rest<-parentRecords(lid:seen)(soParentID o)
      pure(object["localID".=lid,"uuid".=uuidToString(soFullID o),"parentLocalID".=soParentID o
          ,"positionSL".=[soPosX o,soPosY o,soPosZ o]
          ,"rotationSL".=[soRotX o,soRotY o,soRotZ o,soRotW o]
          ,"scaleSL".=[soScaleX o,soScaleY o,soScaleZ o],"parent".=rest])

-- The QPC action runs only for an admitted, enabled observation.
-- Candidate sets are exactly the arguments' source sets, not proof of a worker claim.
sample :: Int -> IO Integer -> MeshCache -> S.Set LLUUID -> S.Set LLUUID -> IO ()
sample frame getQpc cache textureCandidates meshCandidates = case config of
 Nothing->pure()
 Just _->do
  source<-Replay.replayCurrentFrameIdx
  active<-Replay.isReplayActive
  when(active && source==2499)$do
   (initial,old,_)<-readIORef history
   let first=maybe frame id initial;offset=frame-first
   when(offset `elem` [0,1,5,30,60,120,180,240,300] && length old<9)$do
    qpc<-getQpc
    bound<-isCurrentThreadBound
    unless bound(fail "readiness requires bound render thread")
    epoch<-particleEnqueueEpoch
    mutation0<-readReflectionMutation
    scene0<-sceneGetGeneration
    transform0<-sceneGetTransformGeneration
    publication<-readReflectionPublication
    (material,environment,delivered)<-readReflectionDelivery
    uploaded<-S.fromList.map LLUUID <$> rendererSnapshotResolvedTextures
    inflight<-S.fromList.map LLUUID <$> rendererSnapshotInFlightTextures
    failed<-S.fromList.map LLUUID <$> rendererSnapshotFailedTextures
    dropped<-S.fromList.map LLUUID <$> rendererSnapshotPermanentlyDropped
    let texture uuid=do
         handle<-B.useAsCString(uuidBytes uuid)(rendererLookupTexture.castPtr)
         resolution<-B.useAsCString(uuidBytes uuid)(rendererGetTextureResolution.castPtr)
         pure(object["uuid".=uuidToString uuid,"candidateSetMember".=S.member uuid textureCandidates
                    ,"nativeHandle".=handle,"nativeResolution".=resolution
                    ,"uploadedSet".=S.member uuid uploaded,"inflightSet".=S.member uuid inflight
                    ,"failedSet".=S.member uuid failed,"permanentlyDroppedSet".=S.member uuid dropped])
    rows<-forM [(3282,u "e1de7c2b-6a18-b78e-3339-feb0dfb4361d"),(7394,u "963717f1-65b0-e068-55c4-6748087dc3bd")] $ \(lid,expected) -> do
     found<-sceneGetObject lid
     case found of
      Nothing->pure(object["localID".=lid,"expectedUUID".=uuidToString expected,"scenePresent".=False])
      Just native->do
       let obj=cToSceneObject native
       parents<-parentRecords [lid] (soParentID obj)
       textures<-mapM texture(take 32(soTextureIDs obj))
       mesh<-case soMeshID obj of
        Nothing->pure Null
        Just mid->do
         admitted<-inFrustumResidentSet mid
         mb<-peekMesh cache mid
         fields<-case mb of
          Nothing->pure["registered".=False,"stateQualification".=("Absent does not distinguish never-requested/downloading/failed."::String)]
          Just(MeshBuffersH ptr)->do
           tier<-c_mesh_buffers_get_tier ptr
           indices<-c_mesh_buffers_get_index_count ptr
           rigged<-c_mesh_buffers_is_rigged ptr
           pure["registered".=True,"nativeHandle".=toInteger(ptrToWordPtr ptr),"tier".=tier,"indexCount".=indices,"rigged".=rigged]
         pure(object(["uuid".=uuidToString mid,"candidateSetMember".=S.member mid meshCandidates,"mainFrustumAdmission".=admitted
                     ,"selectedLOD".=Null,"selectedLODQualification".=("Requires matching native preparation, no selection call made."::String)]++fields))
       pure(object["localID".=lid,"expectedUUID".=uuidToString expected,"actualUUID".=uuidToString(soFullID obj)
                  ,"identityMatches".=(soFullID obj==expected),"scenePresent".=True
                  ,"parentLocalID".=soParentID obj,"pcode".=soPCode obj
                  ,"positionSL".=[soPosX obj,soPosY obj,soPosZ obj],"scaleSL".=[soScaleX obj,soScaleY obj,soScaleZ obj]
                  ,"rotationSL".=[soRotX obj,soRotY obj,soRotZ obj,soRotW obj],"parents".=parents
                  ,"textures".=textures,"mesh".=mesh])
    scene1<-sceneGetGeneration
    transform1<-sceneGetTransformGeneration
    mutation1<-readReflectionMutation
    let row=object["applicationIteration".=frame,"holdOffset".=offset,"actualReplayFrame".=source,"qpcBeforeSample".=qpc
          ,"sceneBefore".=scene0,"sceneAfter".=scene1,"transformBefore".=transform0,"transformAfter".=transform1
          ,"mutationBefore".=mutation0,"mutationAfter".=mutation1,"stableSceneSample".=(scene0==scene1&&transform0==transform1&&mutation0==mutation1&&snd mutation0==0)
          ,"sceneEpoch".=epoch,"probePublicationEpoch".=probeEpoch publication,"probeSourceRevision".=probeRevision publication
          ,"materialDeliveryRevision".=material,"environmentDeliveryRevision".=environment,"environmentDelivered".=delivered
          ,"nativePreparationTicket".=Null,"targets".=rows]
    writeIORef history(Just first,old++[row],True)
flush :: IO ()
flush=case config of
 Nothing->pure()
 Just path->do
  (first,rows,dirty)<-readIORef history
  when dirty$do
   nonce<-lookupEnv "OPENGIRL_WALK_NONCE"
   let payload=object["schema".=("oa-reflection-readiness1011-v1"::String),"nonce".=nonce,"firstIteration".=first
          ,"samples".=rows,"scope".=("Actual bounded app/native resource snapshots after asset request phase. No worker-completion chronology, native preparation-ticket or GPU readiness inference."::String)]
   L.writeFile(path++".tmp")(encode payload)
   renameFile(path++".tmp")path
   writeIORef history(first,rows,False)
