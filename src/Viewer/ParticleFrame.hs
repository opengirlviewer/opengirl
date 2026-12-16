{-# LANGUAGE BangPatterns #-}
module Viewer.ParticleFrame
 ( prepareParticleFrame, readPreparedParticles, PreparedParticle(..)
 , particleSpriteProtect, particleCensus ) where
import qualified Data.Map.Strict as M
import qualified Data.ByteString as BS
import Data.IORef
import Data.Int (Int32)
import Data.List (nub)
import Data.Word
import Foreign.Ptr (castPtr)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Control.Monad (foldM,forM,forM_,unless,when)
import Control.Exception (mask_)
import Control.Concurrent (isCurrentThreadBound)
import Renderer.ParticleWire
import Viewer.ParticleWireLedger
import Viewer.ParticlePublication
import Viewer.SceneTypes
import Viewer.SceneFFI (sceneGetObject,sceneGetGeneration,cToSceneObject,sceneWithObject,peekParentView)
import Viewer.ParticleParent (parentViewOf,resolveParentView)
import Viewer.TextureCache (TextureCache, requestTexturesPrio, prioRequestLapsed, frameSnapshotsWarm)
import Renderer.FFI (rendererLookupTexture)
import LLMessage.PackedParticle86
import LLMessage.PartData
import LLCommon.UUID (LLUUID,uuidBytes,uuidToString)
import TransformModel (Pos(..),Rot(..),slToEngine)
import Linear (V3(..),Quaternion(..))

data PreparedParticle = PreparedParticle
 { preparedIdentity :: !PublishedParticle, preparedPosition :: !(Maybe (Float,Float,Float))
 , preparedTexture :: !Word64, preparedUnavailable :: !String
 , preparedPose :: !(Maybe (Float,Float,Float,Float)) } deriving (Show)
{-# NOINLINE prepared #-}
prepared :: IORef [PreparedParticle]
prepared = unsafePerformIO (newIORef [])
readPreparedParticles :: IO [PreparedParticle]
readPreparedParticles = readIORef prepared

-- Render-thread preparation, independent of ordinary prim visibility/cull lists.
-- Native effects and their success ledger stay in the bound render-thread phase.
{-# NOINLINE nativeLedger #-}
nativeLedger :: IORef WireLedger
nativeLedger=unsafePerformIO (newIORef (emptyLedger (-1)))

-- Sprites of the last stable frame: (pending = only the sprite is missing, active = drawn).
{-# NOINLINE spritesRef #-}
spritesRef :: IORef ([LLUUID],[LLUUID])
spritesRef=unsafePerformIO (newIORef ([],[]))

-- [PARTICLE] lines (default ON, change-driven, no periodic census): one per wire creation and one per reason change,
-- at most 5 of each per source; a 6th would mean that source keeps restarting / flapping.
{-# NOINLINE createdByRef #-}
createdByRef :: IORef (M.Map LLUUID Int)
createdByRef=unsafePerformIO (newIORef M.empty)
{-# NOINLINE reasonsRef #-}
reasonsRef :: IORef (M.Map Word32 String)
reasonsRef=unsafePerformIO (newIORef M.empty)
{-# NOINLINE reasonLinesRef #-}
reasonLinesRef :: IORef (M.Map Word32 Int)
reasonLinesRef=unsafePerformIO (newIORef M.empty)

-- [PARTICLE] unstable-frame count (Envy READ 105a7c23): prepared frames that took the C4 path (a live scene write
-- landed while the frame was prepared; reconcileFrame kept every live wire). Live only: replay applies scene writes
-- in-line and never takes it. One line at counts 1, 2, 4, 8, ... (log-bounded); every create line also carries
-- unstable=<count so far>, so a leg with create lines and no "unstable frame" line had none.
{-# NOINLINE unstableRef #-}
unstableRef :: IORef Int
unstableRef=unsafePerformIO (newIORef 0)
noteUnstable :: IO ()
noteUnstable = do
 n <- atomicModifyIORef' unstableRef (\c -> (c+1,c+1))
 when (n `elem` takeWhile (<=n) (iterate (*2) 1)) $ do
  putStrLn ("[PARTICLE] unstable frame n=" ++ show n ++ ": live wires kept (C4)")
  hFlush stdout

-- [DL-1b] (lane-HPC 2026-11-20; DL-1 paper A0736204, Envy READ 27319e83) slim marshal for the parent walk.
-- Default ON; OPENGIRL_PARTICLE_SLIM=0 = the old full peek + cToSceneObject per hop (the A/B arm).
{-# NOINLINE slimOn #-}
slimOn :: Bool
slimOn = unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_PARTICLE_SLIM")
-- Same test as OpenGirl.hs' perfLogEnabled: the census reads below cost nothing in a default build.
{-# NOINLINE perfLogOn #-}
perfLogOn :: Bool
perfLogOn = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_PERF_LOG")
{-# NOINLINE announcedRef #-}
announcedRef :: IORef Bool
announcedRef=unsafePerformIO (newIORef False)
-- [DL-1b] census: 1 when this frame's sprite requester was the frame's FIRST 'getFrameSnapshots' caller
-- (it paid the snapshot quad), else 0. Written every frame; read by 'particleCensus'.
{-# NOINLINE snapPaidRef #-}
snapPaidRef :: IORef Int
snapPaidRef=unsafePerformIO (newIORef 0)

-- | [DL-1b] perf-trace census (OpenGirl.hs reads it after the frame's work, perf-log builds only):
-- (ppPendN = sprites pending on the last stable frame, ppSnapPaid = 'snapPaidRef').
particleCensus :: IO (Int,Int)
particleCensus = do
 (pending,_) <- readIORef spritesRef
 paid <- readIORef snapPaidRef
 pure (length pending, paid)

-- One hop of the parent walk. Slim (default): the 'ParentView' fields straight from the scene buffer.
-- Opt-out: the old full peek + cToSceneObject.
fetchView :: Word32 -> IO (Maybe ParentView)
fetchView lid
 | slimOn = sceneWithObject lid peekParentView
 | otherwise = fmap (parentViewOf . cToSceneObject) <$> sceneGetObject lid

b01 :: Bool -> String
b01 x = if x then "1" else "0"

-- The texture cache + GetTexture cap feed the sprite requester ('requestParticleSprites', stable frames only).
prepareParticleFrame :: TextureCache -> String -> IO ()
prepareParticleFrame tc getTexCap = mask_ $ do
 bound<-isCurrentThreadBound
 if not bound then ioError (userError "particle phase requires bound OS thread") else pure ()
 announced <- readIORef announcedRef
 unless announced $ do
  writeIORef announcedRef True
  putStrLn ("[DL1B] slim=" ++ b01 slimOn)
  hFlush stdout
 snapshot <- readParticlePublication
 before <- sceneGetGeneration
 objects <- foldM (\m entry -> gather 64 (ppLocalID entry) m) M.empty (M.elems (publicationSources snapshot))
 rows <- forM (M.elems (publicationSources snapshot)) $ \entry -> do
  let obj = M.lookup (ppLocalID entry) objects
      matching = case obj of Just o -> pvFullID o==ppUUID entry; _ -> False
      pose = if matching then do
        o <- obj
        (Pos (V3 x y z),Rot (Quaternion rw (V3 rx ry rz))) <- resolveParentView objects o
        let Pos (V3 a b c)=slToEngine (Pos (V3 x y z))
        if all (\v -> not (isNaN v || isInfinite v)) [a,b,c] then Just ((a,b,c),enginePose (rw,rx,ry,rz)) else Nothing
       else Nothing
      sys = decodedSystem (ppDecoded entry)
      tex = psPartImageID sys
      supported = supportedWire sys
      eligible = particleRowReason matching (pose/=Nothing) supported tex 1 == ""
  -- The sprite lookup is the only FFI per source; skip it for rows that cannot draw anyway.
  handle <- if eligible then BS.useAsCString (uuidBytes tex) (rendererLookupTexture . castPtr) else pure 0
  pure (PreparedParticle entry (fst <$> pose) handle
         (particleRowReason matching (pose/=Nothing) supported tex handle) (snd <$> pose))
 after <- sceneGetGeneration
 current <- readParticlePublication
 let stable=before==after && publicationEpoch current==publicationEpoch snapshot && publicationRevision current==publicationRevision snapshot
 let finalRows=if stable then rows else [r {preparedPosition=Nothing,preparedPose=Nothing,preparedTexture=0,preparedUnavailable="SceneOrPublicationChanged"} | r<-rows]
 writeIORef prepared finalRows
 unless stable noteUnstable
 -- An unstable frame (a scene write landed while this frame was prepared; live scene writes run on the
 -- consumer thread) used to reconcile an EMPTY desired set and destroy every wire, so a busy live scene
 -- restarted its particles from age 0. Now it changes nothing (reconcileFrame, lane-GRATE C4): live wires
 -- keep running and this frame's changes land on the next stable frame.
 -- Sprites, reasons and sprite requests come from STABLE frames only (an unstable frame's rows are all
 -- "SceneOrPublicationChanged"); replay applies scene writes in-line and is never unstable.
 paid <- if not stable then pure 0 else do
  let pending=nub [psPartImageID (decodedSystem (ppDecoded (preparedIdentity r))) | r<-finalRows, preparedUnavailable r=="SpriteNotPublished"]
  writeIORef spritesRef
   ( pending
   , nub [psPartImageID (decodedSystem (ppDecoded (preparedIdentity r))) | r<-finalRows, preparedUnavailable r==""] )
  noteReasons finalRows
  requestParticleSprites tc getTexCap pending
 writeIORef snapPaidRef paid
 epoch<-wireEngineEpoch
 old<-readIORef nativeLedger
 let desired=M.fromList [(ppLocalID entry,WireKey (ppEpoch entry) (ppRevision entry)
                          (mkWire (ppUUID entry) (preparedTexture row) pos rot (decodedSystem (ppDecoded entry))))
                         | row<-finalRows, preparedUnavailable row=="", Just pos<-[preparedPosition row],
                           Just rot<-[preparedPose row], let entry=preparedIdentity row]
 _<-reconcileFrame stable loggedCreate destroyWire statusWire epoch desired old (writeIORef nativeLedger)
 pure ()
 where
  gather fuel lid objects
   | lid==0 || fuel<=0 || M.member lid objects = pure objects
   | otherwise = do
      found <- fetchView lid
      case found of
       Nothing -> pure objects
       Just v -> gather (fuel-1) (pvParentID v) (M.insert lid v objects)

-- One line per wire creation (success or refusal), at most 5 per source uuid.
loggedCreate :: Wire -> IO (Either Int32 Word64)
loggedCreate w@(Wire uuid _ _ _ s) = do
 r <- createWire w
 u <- readIORef unstableRef
 n <- atomicModifyIORef' createdByRef $ \m -> let k=M.findWithDefault 0 uuid m+1 in (M.insert uuid k m, k)
 when (n<=5) $ do
  putStrLn ("[PARTICLE] create uuid=" ++ uuidToString uuid ++ " pattern=" ++ show (psPattern s)
            ++ either (\code -> " rc=" ++ show code) (\h -> " handle=" ++ show h ++ " n=" ++ show n) r
            ++ " unstable=" ++ show u)
  hFlush stdout
 pure r

-- One line per source whose reason changed (stable frames only), at most 5 per source.
noteReasons :: [PreparedParticle] -> IO ()
noteReasons rows = do
 old <- readIORef reasonsRef
 let now=M.fromList [(ppLocalID (preparedIdentity r),preparedUnavailable r) | r<-rows]
     changed=[(lid,M.lookup lid old,why) | (lid,why)<-M.toList now, M.lookup lid old/=Just why]
 writeIORef reasonsRef now
 unless (null changed) $ do
  counts <- readIORef reasonLinesRef
  let counts'=foldr (\(lid,_,_) m -> M.insertWith (+) lid 1 m) counts changed
      shown=[c | c@(lid,_,_)<-changed, M.findWithDefault 0 lid counts'<=5]
  writeIORef reasonLinesRef counts'
  forM_ shown $ \(lid,was,why) ->
   putStrLn ("[PARTICLE] lid=" ++ show lid ++ " " ++ maybe "new" showWhy was ++ " -> " ++ showWhy why)
  unless (null shown) (hFlush stdout)
 where showWhy w=if null w then "active" else w

-- | The sprite requester (lane-PARTICLES 2026-11-15; GRATE C3 retargeted per Envy READ 94fb3b89). Called from the
-- stable branch of 'prepareParticleFrame' (render thread, PIN_RENDER, an existing node) with the sprite of every
-- source that lacks ONLY its sprite. It issues a priority request ('requestTexturesPrio', like terrain detail, so
-- the scene's full republish cannot starve it) only for what 'prioRequestLapsed' returns: sprites not asked for
-- yet, or whose request the texture cache itself let go of (a failed fetch whose backoff ended, a stuck claim the
-- reaper released, a 30 s sticky expiry without a fetch, a TP clear). There is no frame-count retry: when nothing
-- has lapsed it issues nothing. Cost while sprites are pending = the cache's per-pass snapshot (no new FFI) and a
-- few set lookups; nothing at all when no sprite is pending.
-- [DL-1b] Returns ppSnapPaid (perf-log builds only, else 0): 1 when the frame's snapshot cache was cold before
-- 'prioRequestLapsed' and warm after it, i.e. this call was the frame's first 'getFrameSnapshots' caller.
requestParticleSprites :: TextureCache -> String -> [LLUUID] -> IO Int
requestParticleSprites tc getTexCap pending
 | null pending || null getTexCap = pure 0
 | otherwise = do
  warm0 <- if perfLogOn then frameSnapshotsWarm tc else pure True
  lapsed <- prioRequestLapsed tc pending
  paid <- if warm0 then pure 0 else (\w -> if w then 1 else 0) <$> frameSnapshotsWarm tc
  unless (null lapsed) $ do
   _ <- requestTexturesPrio tc getTexCap lapsed 4
   putStrLn ("[PARTICLE] sprite request: " ++ show (length lapsed) ++ " of " ++ show (length pending) ++ " pending: "
             ++ unwords (map uuidToString (take 8 lapsed)))
   hFlush stdout
  pure paid

-- | Sprites to keep resident (pending + drawn): folded in wherever terrain detail textures are protected.
particleSpriteProtect :: IO [LLUUID]
particleSpriteProtect = do
 (pending,active) <- readIORef spritesRef
 pure (pending ++ active)
