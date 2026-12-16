{-# LANGUAGE ForeignFunctionInterface #-}
module Renderer.ParticleWire
 ( Wire(..), supportedWire, enginePose, mkWire, withWire, createWire, destroyWire, statusWire
 , invalidateWireEngine, wireEngineEpoch ) where
import Foreign
import Data.Int
import Data.IORef
import qualified Data.ByteString as B
import System.IO.Unsafe (unsafePerformIO)
import LLCommon.UUID (LLUUID,uuidBytes,nullUUID)
import LLMessage.PartData

-- Position and pose are engine world; the pose is a unit quaternion (w,x,y,z) taking the
-- emitter's local axes (in the engine basis) to engine world. Both are static per wire.
data Wire = Wire !LLUUID !Word64 !(Float,Float,Float) !(Float,Float,Float,Float) !PartSysData deriving (Eq,Show)
-- Source flag 2 (USE_NEW_ANGLE) is accepted: it does not change DROP/EXPLODE, and the
-- ANGLE_CONE band below follows the public LSL reading (angles from the emitter's local +Z).
-- OBJ_REL (1) stays out: acceleration is applied in world space only.
supportedWire :: PartSysData -> Bool
supportedWire s = psFlags s .&. complement 2 == 0 && psPattern s `elem` [1,2,8]
 && pdFlags p<=3 && psTargetUUID s==nullUUID
 && all (==0) [psAngularVelX s,psAngularVelY s,psAngularVelZ s,pdStartGlow p,pdEndGlow p]
 && pdBlendFuncSrc p==7 && pdBlendFuncDst p==9
 where p=psPartData s

-- SL world pose (w,x,y,z) -> the wire's engine-basis pose. The axis map below is engine =
-- (-y, z, -x), a proper rotation M, so M q M^-1 keeps w and maps the vector part by M.
-- Normalized here (the engine refuses |q| off 1 by > 1e-3); a degenerate pose is identity.
enginePose :: (Float,Float,Float,Float) -> (Float,Float,Float,Float)
enginePose (w,x,y,z)
 | n > 1e-6 && not (isNaN n || isInfinite n) = (w/n, negate y/n, z/n, negate x/n)
 | otherwise = (1,0,0,0)
 where n = sqrt (w*w+x*x+y*y+z*z)

-- A source's Wire. The pose is carried only where it is used: ANGLE_CONE (pattern 8) is the one pattern
-- whose burst direction reads the emitter rotation (particle_sim.comp). Every other pattern carries
-- identity, so its pose is not part of its Wire key: the ledger reads a key position/pose change within one
-- publication as a MOVING source (destroy, Left 2), and a DROP/EXPLODE source whose parent only rotates
-- must keep its wire, as it did before wire v2.
mkWire :: LLUUID -> Word64 -> (Float,Float,Float) -> (Float,Float,Float,Float) -> PartSysData -> Wire
mkWire uuid texture pos pose s = Wire uuid texture pos (if psPattern s==8 then pose else (1,0,0,0)) s

-- Wire vectors are engine world. With OBJ_REL clear, acceleration is SL
-- world (not prim-local); apply the same axis basis as position, no translation.
-- Version 2: the pose goes in the first four v1 reserved words (offset 164).
withWire :: Wire -> (Ptr () -> IO a) -> IO a
withWire (Wire uuid texture (x,y,z) (rw,rx,ry,rz) s) action = allocaBytesAligned 192 8 $ \q -> do
 fillBytes q 0 192
 let u off v=pokeByteOff q off (v::Word32)
     f off v=pokeByteOff q off (v::Float)
     p=psPartData s
 u 0 2; u 4 192; u 8 (fromIntegral (psPattern s));u 12 (pdFlags p)
 B.useAsCString (uuidBytes uuid) $ \src -> copyBytes (q `plusPtr` 16) src 16
 pokeByteOff q 32 texture
 sequence_ [f off v | (off,v)<-zip [40,44..]
  [x,y,z, negate (psPartAccelY s),psPartAccelZ s,negate (psPartAccelX s)
  ,pdStartColorR p,pdStartColorG p,pdStartColorB p,pdStartColorA p
  ,pdEndColorR p,pdEndColorG p,pdEndColorB p,pdEndColorA p
  ,pdStartScaleX p,pdStartScaleY p,pdEndScaleX p,pdEndScaleY p
  ,psMaxAge s,psStartAge s,pdMaxAge p,psBurstRate s,psBurstRadius s
  ,psBurstSpeedMin s,psBurstSpeedMax s]]
 u 140 (fromIntegral (psBurstPartCount s))
 f 156 (psInnerAngle s);f 160 (psOuterAngle s)
 f 164 rw;f 168 rx;f 172 ry;f 176 rz
 action q
foreign import ccall safe "renderer_particle_wire_create_v1"
 rawCreate :: Ptr () -> Ptr Word64 -> IO Int32
foreign import ccall safe "renderer_particle_wire_destroy_v1"
 destroyWire :: Word64 -> IO Int32
foreign import ccall safe "renderer_particle_wire_status_v1"
 statusWire :: Word64 -> IO Int32
createWire :: Wire -> IO (Either Int32 Word64)
createWire w = withWire w $ \q -> alloca $ \out -> do
 code <- rawCreate q out
 if code==0 then Right <$> peek out else pure (Left code)
{-# NOINLINE engineEpoch #-}
engineEpoch :: IORef Integer
engineEpoch=unsafePerformIO (newIORef 0)
invalidateWireEngine :: IO ()
invalidateWireEngine=atomicModifyIORef' engineEpoch (\n -> (n+1,()))
wireEngineEpoch :: IO Integer
wireEngineEpoch=readIORef engineEpoch
