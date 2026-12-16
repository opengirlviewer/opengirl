module Viewer.ReflectionFrame
 ( PreparedReflection(..), prepareReflectionFrame, readPreparedReflections, readReflectionNativeLedger ) where
import qualified Data.Map.Strict as M
import qualified Data.ByteString
import Data.IORef
import Data.Word (Word64)
import System.IO.Unsafe (unsafePerformIO)
import Viewer.ReflectionActivation (localProbesEnabled)
import Control.Monad (foldM,forM)
import Control.Concurrent (isCurrentThreadBound)
import Control.Exception (mask_)
import Linear (V3(..))
import TransformModel (Pos(..),slToEngine)
import Viewer.ReflectionPublication
import Viewer.ParticleParent (resolveParticleParent)
import Viewer.SceneTypes
import Viewer.SceneFFI (sceneGetObject,sceneGetGeneration,cToSceneObject)
import LLMessage.ReflectionProbe90
import qualified Renderer.ReflectionWire as W
import qualified Renderer.ReflectionLayout as L
import qualified Viewer.ReflectionLedger as G
import Renderer.ParticleWire (wireEngineEpoch)
import Viewer.ReflectionDelivery

data PreparedReflection = PreparedReflection
 { preparedProbe :: !PublishedReflection
 , preparedProbeCenterEngine :: !(Maybe (Float,Float,Float))
 , preparedProbeScaleSL :: !(Maybe (Float,Float,Float))
 , preparedProbeUnavailable :: !String } deriving Show
{-# NOINLINE prepared #-}
prepared :: IORef [PreparedReflection]
prepared=unsafePerformIO (newIORef [])
readPreparedReflections :: IO [PreparedReflection]
readPreparedReflections=readIORef prepared
-- Independent of surface visibility, face alpha and main-view cull results.
-- Native admission/publication is added against OA2's exact ABI, not guessed.
prepareReflectionFrame :: IO ()
prepareReflectionFrame=if not localProbesEnabled then pure () else mask_ $ do
 bound<-isCurrentThreadBound
 if not bound then ioError (userError "probe preparation requires bound OS thread") else pure ()
 barrier<-readReflectionMutation
 snapshot<-readReflectionPublication
 before<-sceneGetGeneration
 objects<-foldM (\m e->gather 64 (reflectionLocalID e) m) M.empty (M.elems (probeSources snapshot))
 rows<-forM (M.elems (probeSources snapshot)) $ \entry->do
  let found=M.lookup (reflectionLocalID entry) objects
      matching=maybe False ((==reflectionUUID entry).soFullID) found
      position=if matching then do
        o<-found
        (pos,_)<-resolveParticleParent objects o
        let Pos (V3 x y z)=slToEngine pos
        if all finite [x,y,z] then Just (x,y,z) else Nothing
       else Nothing
      scales=do
        o<-found
        let xyz=(soScaleX o,soScaleY o,soScaleZ o)
        if all (\x->finite x && x>0) [soScaleX o,soScaleY o,soScaleZ o] then Just xyz else Nothing
      params=reflectionParams entry
      why | reflectionGeneration entry<=0 || reflectionGeneration entry>toInteger(maxBound::Word64) = "ProbeIncarnationOverflow"
          | not matching = "MissingOrReusedSceneIdentity"
          | position==Nothing = "UnresolvedParentTransform"
          | scales==Nothing = "InvalidProbeScale"
          | probeFlags params/=0 = "UnsupportedProbeFlags"
          | probeRaw90 params/=Data.ByteString.replicate 9 0 = "UnsupportedNonzeroProbeParameter"
          | maybe False (\(x,y,z)->x/=y || y/=z) scales = "UnsupportedNonsphericalScale"
          | otherwise = ""
  pure (PreparedReflection entry position scales why)
 after<-sceneGetGeneration
 current<-readReflectionPublication
 barrierAfter<-readReflectionMutation
 let stable=barrier==barrierAfter && snd barrier==0 && before==after
             && probeEpoch snapshot==probeEpoch current && probeRevision snapshot==probeRevision current
 let finalRows=if stable then rows else
       [r {preparedProbeCenterEngine=Nothing,preparedProbeScaleSL=Nothing,preparedProbeUnavailable="SceneOrPublicationChanged"}|r<-rows]
 writeIORef prepared finalRows
 -- An unstable gather is not authoritative deletion. Wait for a coherent
 -- publication rather than withdrawing valid sources because of contention.
 delivery@(matRev,envRev,envDelivered)<-readReflectionDelivery
 if not stable || not envDelivered then pure () else do
  rendererEpoch<-wireEngineEpoch
  (token,epoch)<-readIORef nativeEpoch
  epochNow<-if token==Just(probeEpoch snapshot,rendererEpoch) then pure epoch else do
   if epoch==maxBound then ioError(userError "reflection epoch exhausted") else pure ()
   let e=epoch+1
   writeIORef nativeEpoch (Just(probeEpoch snapshot,rendererEpoch),e)
   pure e
  barrierFinal<-readReflectionMutation
  genFinal<-sceneGetGeneration
  deliveryFinal<-readReflectionDelivery
  if barrierFinal/=barrierAfter || genFinal/=after || deliveryFinal/=delivery then pure () else do
   oldLedger<-readIORef nativeLedger
   let desired=[G.Desired (reflectionLocalID entry) (reflectionUUID entry) (fromInteger(reflectionGeneration entry)) center (x/2) (probeRaw90(reflectionParams entry))
               |row<-finalRows, preparedProbeUnavailable row==""
               ,Just center<-[preparedProbeCenterEngine row],Just(x,_,_)<-[preparedProbeScaleSL row]
               ,let entry=preparedProbe row]
       api=G.API W.resetProbe W.upsertProbe W.removeProbe W.commitProbes W.queryProbe
   _<-G.reconcile api epochNow (L.Revisions after matRev envRev) desired oldLedger (writeIORef nativeLedger)
   pure ()
 where
 finite x=not (isNaN x || isInfinite x)
 gather fuel lid objects
  | lid==0 || fuel<=0 || M.member lid objects = pure objects
  | otherwise=do
     found<-sceneGetObject lid
     case found of
      Nothing->pure objects
      Just c->let o=cToSceneObject c in gather (fuel-1) (soParentID o) (M.insert lid o objects)

{-# NOINLINE nativeEpoch #-}
nativeEpoch :: IORef (Maybe(Integer,Integer),Word64)
nativeEpoch=unsafePerformIO(newIORef(Nothing,0))
{-# NOINLINE nativeLedger #-}
nativeLedger :: IORef G.Ledger
nativeLedger=unsafePerformIO(newIORef G.emptyLedger)

readReflectionNativeLedger :: IO G.Ledger
readReflectionNativeLedger=readIORef nativeLedger

-- Incomplete activation/input semantics stay explicitly opt-in at application startup.
