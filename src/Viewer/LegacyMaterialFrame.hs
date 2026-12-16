{-# LANGUAGE BangPatterns, ForeignFunctionInterface #-}
-- RICH2: the render frame passes scalar POD only. Protocol work and POD
-- serialization live in a transport service; it never reads scene/renderer state.
module Viewer.LegacyMaterialFrame
  ( LegacyMaterialFrame, newLegacyMaterialFrame, setLegacyMaterialRegion
  , pumpLegacyMaterials, finishLegacyMaterials ) where
import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread, newEmptyMVar, putMVar, takeMVar, MVar)
import Control.Exception (finally, mask_, onException, evaluate)
import Control.DeepSeq (force)
import Control.Monad (forM_, unless, when, void)
import Data.IORef
import Data.Word
import Foreign hiding (void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import System.IO (hPutStrLn, stderr)
import LLCommon.UUID (uuidBytes, uuidFromBytes, nullUUID)
import LLPrimitive.Material (LLMaterial(..))
import Viewer.MaterialCache
import Viewer.HttpThrottle (HttpThrottle)

foreign import ccall unsafe "rich_material_create" c_create :: IO (Ptr ())
foreign import ccall safe "rich_material_stop" c_stop :: Ptr () -> IO ()
foreign import ccall unsafe "rich_material_destroy" c_destroy :: Ptr () -> IO ()
foreign import ccall safe "rich_material_epoch" c_epoch :: Ptr () -> Word64 -> IO ()
foreign import ccall safe "rich_material_requests"
  c_requests :: Ptr () -> Word64 -> Ptr Word64 -> Ptr Word8 -> Word32 -> IO Word32
foreign import ccall safe "rich_material_submit"
  c_submit :: Ptr () -> Word64 -> Ptr Word8 -> Ptr Word8 -> Word32 -> IO Word32
-- [REVIEW-FIX-1 R2b] safe: the pump takes the runtime mutex the service thread also takes
-- and waits on the caller-mutation barrier; an unsafe call blocked there stalls every GC.
foreign import ccall safe "rich_material_pump"
  c_pump :: Ptr () -> Float -> Float -> Float -> Word32 -> Ptr Word64 -> IO Word32

data LegacyMaterialFrame = LegacyMaterialFrame
  { lfNative :: !(Ptr ())
  , lfCapability :: !(IORef String)
  , lfService :: !(Maybe ThreadId)
  , lfDone :: !(MVar ())
  , lfClosed :: !(IORef Bool)
  , lfFailed :: !(IORef Bool)
  }

{-# NOINLINE legacyEnabled #-}
legacyEnabled :: Bool
legacyEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_LEGACY_MATERIALS"

{-# INLINE newLegacyMaterialFrame #-}
newLegacyMaterialFrame :: HttpThrottle -> IO LegacyMaterialFrame
newLegacyMaterialFrame throttle = mask_ $ do
  cap <- newIORef ""
  done <- newEmptyMVar
  closed <- newIORef False
  failed <- newIORef False
  let disabled = LegacyMaterialFrame nullPtr cap Nothing done closed failed
  if not legacyEnabled then pure disabled else do
    native <- c_create
    if native==nullPtr then do
      writeIORef failed True
      hPutStrLn stderr "[LEGACY-RUNTIME-DISABLED] allocation refused; legacy publication off"
      pure disabled
    else do
      cache <- onException (newMaterialDataCache throttle) (c_destroy native)
      tid <- onException (forkIOWithUnmask (\unmask -> finally (unmask (service native cache cap failed)) (putMVar done ()))) (c_destroy native)
      pure (LegacyMaterialFrame native cap (Just tid) done closed failed)

-- Capability callback, not a frame traversal. Fully force the String before
-- publishing it to the transport lane: no shared lazy caps-map value crosses.
{-# INLINE setLegacyMaterialRegion #-}
setLegacyMaterialRegion :: LegacyMaterialFrame -> String -> IO ()
setLegacyMaterialRegion lane cap = do
  strictCap <- evaluate (force cap)
  writeIORef (lfCapability lane) $! strictCap

-- PIN_SOLE_FORCER(legacy-material-transport). Members: this service thread and
-- the <=2 fetch workers it forks (Viewer.MaterialCache.requestMaterials); no other
-- viewer code calls the cache, and its TVar is not exported. Why no DATA thunk is
-- forced by two of them [REVIEW-FIX-1 R2-1]:
--   * Shared values are NF before they are published: every CacheState write is
--     `$!` over strict fields, Data.Map.Strict only, keys/values whose WHNF is NF;
--     every event is enqueued `$!` with strict NF fields (MaterialCache "Strictness
--     contract"). STM commits only after that forcing, so a reader never sees a
--     thunk from another member.
--   * Thread-local values stay local: a worker's decode list/batch is forced in its
--     own transaction; the service's drained event spine, the `wanted` list and the
--     80-byte POD serialization are built and consumed here only. Admission forces
--     a POST batch (foldl' over it) and returns the job `$!`, before forkIO hands
--     it to a worker.
--   * Inputs from the render thread are NF: the capability String is `force`d by
--     setLegacyMaterialRegion; lfFailed carries a Bool constructor. Scene/renderer
--     values never enter this domain.
-- The one value CAF a worker reads (matCacheCap) is forced in newMaterialDataCache.
-- OUT of scope, stated rather than hidden: PURE constant CAFs only. String literals
-- (LLSD map keys, log text) and pure library constants (http-client headers) have
-- lazy tails that both workers may walk on first use, exactly as every other
-- fetch-worker pool in the viewer already does with its own literals. They carry no
-- per-frame or per-region data; this claim covers the data the domain owns. No
-- unsafePerformIO CAF belongs to that class: matCacheCap is covered by the line above.
service :: Ptr () -> MaterialDataCache -> IORef String -> IORef Bool -> IO ()
service native cache capRef failed = alloca $ \serial -> allocaBytes 1600 $ \ids -> do
  poke serial (0 :: Word64)
  let loop = do
        disabled <- readIORef failed
        unless disabled $ do
          cap <- readIORef capRef
          epoch <- setMaterialRegion cache cap
          c_epoch native (fromIntegral epoch)
          events <- drainMaterialEvents cache
          forM_ events $ \event -> do
            let (uuid,flags) = case event of
                  MaterialReady u _ -> (u,1)
                  MaterialRemoved u -> (u,2)
                  MaterialEligibility u eligible owned ->
                    (u,16+(if owned then 32 else 0)+(if eligible then 12 else 4))
                  MaterialCompleted -> (nullUUID,64)
            BSU.unsafeUseAsCString (uuidBytes uuid) $ \idp -> allocaBytes 80 $ \p -> do
              fillBytes p 0 80
              case event of
                MaterialReady _ m -> do
                  BSU.unsafeUseAsCString (uuidBytes (matNormalID m)) $ \q -> copyBytes p (castPtr q) 16
                  BSU.unsafeUseAsCString (uuidBytes (matSpecularID m)) $ \q -> copyBytes (plusPtr p 16) (castPtr q) 16
                  let values=[matNormalOffsetX m,matNormalOffsetY m,matNormalRepeatX m,
                              matNormalRepeatY m,matNormalRotation m,matSpecularOffsetX m,
                              matSpecularOffsetY m,matSpecularRepeatX m,matSpecularRepeatY m,matSpecularRotation m]
                      bytes=[matSpecularColorR m,matSpecularColorG m,matSpecularColorB m,
                             matSpecularColorA m,matSpecularExponent m,matEnvIntensity m,matDiffuseAlphaMode m,matAlphaMaskCutoff m]
                  forM_ (zip [0..] values) $ \(i,v) -> pokeByteOff p (32+i*4) v
                  forM_ (zip [0..] bytes) $ \(i,v) -> pokeByteOff p (72+i) v
                _ -> pure ()
              void $ c_submit native (fromIntegral epoch) (castPtr idp) p flags
          count <- c_requests native (fromIntegral epoch) serial ids 100
          when (count/=maxBound) $ do
            copied <- BS.packCStringLen (castPtr ids,fromIntegral count*16)
            let wanted=[u | i<-[0..fromIntegral count-1],
                          Just u<-[uuidFromBytes (BS.take 16 (BS.drop (i*16) copied))]]
            _ <- requestMaterials cache cap wanted
            _ <- requestMaterials cache cap wanted
            pure ()
          loop
  loop

-- PIN_RENDER/PIN_SEQ(before ready fan): scalar input plus one native call.
-- On refusal native publication latches off and logs once. Continue its bounded
-- retirement calls; the Bool ends transport, and no exception is raised here.
{-# INLINE pumpLegacyMaterials #-}
pumpLegacyMaterials :: LegacyMaterialFrame -> Int -> Int -> (Float,Float,Float) -> Int -> IO ()
pumpLegacyMaterials lane _frame _pubGen (x,y,z) depth = do
  -- [REVIEW-FIX-1 R2-2] finishLegacyMaterials destroys the Runtime: a pump after it (one more
  -- frame at logout, a re-login reusing this frame) would hand c_pump a freed pointer.
  closed <- readIORef (lfClosed lane)
  unless closed $ do
    ok <- c_pump (lfNative lane) x y z (fromIntegral depth) nullPtr
    when (ok/=1) (writeIORef (lfFailed lane) True)

{-# INLINE finishLegacyMaterials #-}
finishLegacyMaterials :: LegacyMaterialFrame -> IO ()
finishLegacyMaterials lane = mask_ $ do
  already <- atomicModifyIORef' (lfClosed lane) (\v -> (True,v))
  unless already $ do
    c_stop (lfNative lane)
    case lfService lane of
      Nothing -> pure ()
      Just tid -> killThread tid >> takeMVar (lfDone lane)
    c_destroy (lfNative lane)
