{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Teleport handler — C++ state machine backend.
-- The engine owns TP phase state, timeout tracking, and cache clearing.
-- Haskell handles thread lifecycle, UDP reconnection, EQG restart, and loading screen.
module Viewer.TeleportHandler
  ( TeleportContext(..)
  , TeleportRetryController
  , TeleportFailureDecision(..)
  , newTeleportRetryController
  , teleportRetryWithHooks
  , teleportStartRequest
  , teleportRequestSucceeded
  , teleportRequestFailed
  , teleportFailureDecision
  , TeleportFailureKind(..)
  , classifyTeleportFailure
  , teleportFailureDecisionFor
  , handlePendingTeleport
  ) where

import Foreign (Ptr, free)
import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Control.Concurrent (forkIO, threadDelay, killThread, ThreadId)
import Control.Concurrent.MVar (MVar, swapMVar, newEmptyMVar, newMVar, putMVar, takeMVar, withMVar)
import System.Timeout (timeout)
import Control.Concurrent.STM (atomically, writeTVar)
import System.IO (hFlush, stdout)
import System.Mem (performMajorGC)
import qualified GHC.Stats as RTS
import GHC.Stats (RTSStats(..), GCDetails(..))
import Data.Time.Clock (getCurrentTime, addUTCTime, UTCTime)
import GHC.Clock (getMonotonicTimeNSec)
import qualified Data.IntSet as IntSet
import qualified Data.IntMap.Strict as IntMap  -- Dirty-set Stage 4: useLOD-prev map reset on TP
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString as BS
-- Data.Vector no longer needed (frameAnimCacheRef changed from Vector to Bool)
import Control.Exception (try, SomeException)
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS
import Linear (M44, V3(..))

import LLCommon.UUID (LLUUID, notNull)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import Renderer.Types (TextureHandle, MaterialHandle, BufferHandle)
import Renderer.FFI (rendererPaletteClear, rendererSceneClear, rendererSceneSetEnabled, rendererTextureClearAll)
import Viewer.Materials (queueMatCacheDestroy)
import Viewer.HudMove (HudMaterialKey)
import Viewer.Login (SimConnection(..), openUdpCircuit, sendCompleteAgentMovement)
import Viewer.UdpCircuit (UdpConfig(..), arriveByTeleport, resetForTeleport, resetSceneStateForTeleport, runReceiveLoop, receiveLoopLastResort, animCarryMark)
import Viewer.Capabilities (capsTeleportDeadlineUs, requestCapabilitiesBounded)
import Viewer.EventQueue (EQCallback(..), runEventQueue)
import Viewer.TextureCache (TextureCache, clearTextureCache)
import Viewer.MeshCache (MeshCache, MeshBuffersH, resetBufferSwapped)
import qualified Viewer.Frame.AvatarResidency as AR
import qualified Viewer.Frame.TpShed as TpShed
import Viewer.Skinning.PaletteEngine (PalEntry, FrameAvatarCtx)  -- Stage B
import Viewer.SceneTypes (SceneObject(..), VolumeParams)
import Viewer.SceneFFI (sceneGetCount, sceneGetAvatars, cToSceneObject)
import Viewer.SceneCullFFI (sceneCullResetLastVisible)
import qualified Viewer.SceneDoubleBuffer as SDB
import Viewer.AvatarAttachmentCache (AttachmentCache, snapshotAll, restoreCached, clearRestored, expireStale, enforceCap, drainExpireQueue)
import Viewer.SelfAvatarShelter (shelterSelf)
import Viewer.Camera (Vec3)
import Viewer.Avatar.RootLift (RootLift)
import Viewer.VisualParams (AvatarDistortions)
import Viewer.AnimationState (AvatarAnimState(..))
import Viewer.StrictPublish (atomicModifyIORefForced)   -- sweep batch 2: the TP anim wipe is one CAS
import qualified Viewer.AnimeshAnim as AA
import Viewer.AnimationCache (AnimCache, animCacheCensus, retireAnimCacheAssets)
import Viewer.PrimMesh (FaceRange)
import Viewer.GUI.PanelState (GUIState(gsParcelMusicURL, gsMusicPlaying), guiForgetObjects, guiLogInfo)
import Viewer.TeleportFailurePolicy
import Viewer.TeleportFFI
import Viewer.AutoRun (stopAutoRun)
import Viewer.UiHidden (showUi)
import qualified Viewer.NetworkReplay as NetReplay
import Audio.WorkerClient (AudioWorker, workerKill)
import Audio.SoundCache (ActiveSounds, stopAllActiveSounds)
import Viewer.Frame.DrawCacheBuilt (invalidateDrawCacheBuilt)
import Viewer.ILDelete (ilDeleteOn)
import Viewer.ChildRegions (retireDestChild)  -- [SEED404] C2
import qualified Control.Monad as ILM

-- ---------------------------------------------------------------------------
-- Request-side failure budget
-- ---------------------------------------------------------------------------

-- | State shared by every TP request surface (map, search, landmark, AutoTP).
-- The stored action is the exact original send, so retries cannot lose the
-- destination coordinates or silently switch to the next AutoTP destination.
data TeleportRetryController = TeleportRetryController
  { trcStateLock    :: !(MVar ())
  , trcAttemptsRef  :: !(IORef Int)
  , trcGenerationRef :: !(IORef Word64)
  , trcRequestRef   :: !(IORef (Maybe (Word64, IO ())))
  , trcRetryPendingRef :: !(IORef (Maybe Word64))
  , trcIsRunning    :: !(IO Bool)
  , trcOnTerminal   :: !(String -> Int -> IO ())
  , trcOnNewRequest :: !(IO ())   -- ^ before each new request (never before a retry)
  , trcOnArrived    :: !(IO ())   -- ^ after each arrival, asked for by us or not
  }

-- | Default-ON bounded failure handling. @=0@ is the exact retreat to the old
-- callback behavior: log the failure and reset the C++ TP state, with no resend
-- and no splash error state.
{-# NOINLINE tpFailureBoundedEnabled #-}
tpFailureBoundedEnabled :: Bool
tpFailureBoundedEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_TPFAIL_BOUNDED"
  pure (v /= Just "0")

-- | Delay between server-directed retries. Kept short enough to feel like one
-- operation, but off the EQG/UDP callback thread so event processing never
-- sleeps behind the retry policy.
tpFailureRetryDelayMicros :: Int
tpFailureRetryDelayMicros = 1000000

newTeleportRetryController :: IO Bool -> (String -> Int -> IO ()) -> IO TeleportRetryController
newTeleportRetryController isRunning onTerminal = do
  stateLock <- newMVar ()
  attempts <- newIORef 0
  generation <- newIORef 0
  request <- newIORef Nothing
  retryPending <- newIORef Nothing
  pure TeleportRetryController
    { trcStateLock = stateLock
    , trcAttemptsRef = attempts
    , trcGenerationRef = generation
    , trcRequestRef = request
    , trcRetryPendingRef = retryPending
    , trcIsRunning = isRunning
    , trcOnTerminal = onTerminal
    , trcOnNewRequest = pure ()
    , trcOnArrived = pure ()
    }

-- | The same controller with something to do at each new request and at each arrival. Both run outside the state
-- lock, on the caller's thread (render, UDP or event queue): they must not block.
teleportRetryWithHooks :: IO () -> IO () -> TeleportRetryController -> TeleportRetryController
teleportRetryWithHooks onNew onArrived ctrl = ctrl { trcOnNewRequest = onNew, trcOnArrived = onArrived }

-- | Register and issue a new user/automation request as attempt 1. Incrementing
-- the generation invalidates any delayed retry belonging to an older request.
teleportStartRequest :: TeleportRetryController -> IO () -> IO ()
teleportStartRequest ctrl request = do
  trcOnNewRequest ctrl
  withMVar (trcStateLock ctrl) $ \_ -> do
    generation <- atomicModifyIORef' (trcGenerationRef ctrl) $ \g ->
      let !g' = g + 1 in (g', g')
    writeIORef (trcAttemptsRef ctrl) 1
    writeIORef (trcRequestRef ctrl) (Just (generation, request))
    writeIORef (trcRetryPendingRef ctrl) Nothing
    request

-- | A finish/local event commits the request and invalidates pending retries.
teleportRequestSucceeded :: TeleportRetryController -> IO ()
teleportRequestSucceeded ctrl = do
  withMVar (trcStateLock ctrl) $ \_ -> invalidateTeleportRequest ctrl
  trcOnArrived ctrl

invalidateTeleportRequest :: TeleportRetryController -> IO ()
invalidateTeleportRequest ctrl = do
  atomicModifyIORef' (trcGenerationRef ctrl) $ \g ->
    let !g' = g + 1 in (g', ())
  writeIORef (trcAttemptsRef ctrl) 0
  writeIORef (trcRequestRef ctrl) Nothing
  writeIORef (trcRetryPendingRef ctrl) Nothing

-- | Apply one TeleportFailed event. Attempts 2/3 are delayed on a helper thread;
-- the generation check immediately before send is the stale-retry NEGCTL guard.
-- A replay or late event has no generation-owned live action and is suppressed:
-- it must not paint a terminal splash over a world that already completed TP.
-- The kind gates any re-send: a refused failure (anything but a known transient
-- token) is terminal at the attempt that failed (teleportFailureDecisionFor).
teleportRequestFailed :: TeleportRetryController -> TeleportFailureKind -> String -> IO ()
teleportRequestFailed ctrl kind reason =
  withMVar (trcStateLock ctrl) $ \_ ->
    if not tpFailureBoundedEnabled
      then do
        putStrLn $ "[TP-FAIL] bounded handling disabled; old reset path reason=" ++ show reason
        hFlush stdout
        teleportReset
      else do
        mRequest <- readIORef (trcRequestRef ctrl)
        attempts <- readIORef (trcAttemptsRef ctrl)
        retryPending <- readIORef (trcRetryPendingRef ctrl)
        case (mRequest, retryPending) of
          (Just (generation, _), Just pendingGeneration)
            | generation == pendingGeneration -> do
                putStrLn $ "[TP-FAIL] duplicate failure ignored while retry attempt "
                        ++ show attempts ++ "/3 is pending"
                hFlush stdout
          _ -> applyFailure mRequest attempts
  where
    applyFailure mRequest attempts =
      case (mRequest, teleportFailureDecisionFor kind attempts) of
        (Just (generation, request), RetryTeleport nextAttempt) -> do
          duplicate <- atomicModifyIORef' (trcRetryPendingRef ctrl) $ \pending ->
            if pending == Just generation
              then (pending, True)
              else (Just generation, False)
          if duplicate
            then do
              putStrLn $ "[TP-FAIL] duplicate failure ignored while retry attempt "
                      ++ show nextAttempt ++ "/3 is pending"
              hFlush stdout
            else do
              writeIORef (trcAttemptsRef ctrl) nextAttempt
              teleportReset
              putStrLn $ "[TP-FAIL] attempt " ++ show attempts ++ "/3 failed; retrying attempt "
                      ++ show nextAttempt ++ "/3 reason=" ++ show reason
              hFlush stdout
              _ <- forkIO $ do
                threadDelay tpFailureRetryDelayMicros
                withMVar (trcStateLock ctrl) $ \_ -> do
                  running <- trcIsRunning ctrl
                  currentGeneration <- readIORef (trcGenerationRef ctrl)
                  currentRequest <- readIORef (trcRequestRef ctrl)
                  let clearOwnPending = atomicModifyIORef' (trcRetryPendingRef ctrl) $ \pending ->
                        (if pending == Just generation then Nothing else pending, ())
                  if not running
                    then do
                      clearOwnPending
                      putStrLn $ "[TP-FAIL] retry attempt " ++ show nextAttempt
                              ++ "/3 suppressed by shutdown"
                      hFlush stdout
                    else case currentRequest of
                      Just (registeredGeneration, _)
                        | currentGeneration == generation
                        , registeredGeneration == generation -> do
                            clearOwnPending
                            putStrLn $ "[TP-FAIL] issuing retry attempt " ++ show nextAttempt ++ "/3"
                            hFlush stdout
                            request
                      _ -> do
                        clearOwnPending
                        putStrLn $ "[TP-FAIL] stale retry attempt " ++ show nextAttempt
                                ++ "/3 suppressed by generation change"
                        hFlush stdout
              pure ()
        (Just (generation, _), decision) -> do
          currentGeneration <- readIORef (trcGenerationRef ctrl)
          let terminalAttempts = case decision of
                TerminalTeleportFailure n -> n
                RetryTeleport _           -> attempts
          if currentGeneration /= generation
            then suppressLateFailure
            else do
              -- Generation ownership is claimed and invalidated while holding
              -- trcStateLock. A successful TP that won this lock first leaves
              -- no live request, and a second terminal failure cannot fire the
              -- splash callback after the first clears the token.
              invalidateTeleportRequest ctrl
              teleportReset
              putStrLn $ "[TP-FAIL] terminal attempts=" ++ show terminalAttempts
                      ++ " kind=" ++ teleportFailureKindLabel kind
                      ++ " reason=" ++ show reason
              hFlush stdout
              trcOnTerminal ctrl reason terminalAttempts
        (Nothing, _) -> do
          suppressLateFailure
          -- [TPLOCAL] a failure no live request owns can still leave the AutoTP harness's C++
          -- 'Requested' phase (no TeleportFinish follows). Read and reset under trcStateLock,
          -- so a retry's `request` (issued under the same lock) cannot interleave.
          tpPhFail <- teleportGetPhase
          if tpPhFail == tpRequested then teleportReset else pure ()

    suppressLateFailure = do
      putStrLn $ "[TP-FAIL] late failure suppressed; no live request owns reason="
              ++ show reason
      hFlush stdout

-- | All IORefs/state captured by the TP handler.
-- TP phase state + params are now in C++ (TeleportFFI).
-- This context holds only Haskell-side state that needs clearing or management.
data TeleportContext = TeleportContext
  { -- Core
    tcUdpCfg               :: !UdpConfig
  , tcGuiState             :: !GUIState
  , tcSimConn              :: !SimConnection
  , tcHttpMgr              :: !HC.Manager
  -- BUG-A5-008 fix: long-poll manager for EQG, distinct from short-burst tcHttpMgr.
  , tcHttpMgrLong          :: !HC.Manager
  , tcCapsMVar             :: !(MVar (Map.Map String String))
  , tcCapNames             :: ![String]
    -- Current region's seed-cap URL. Written at login and at every TP Phase 4;
    -- the EQG health checker re-POSTs it to mint a fresh EventQueueGet URL
    -- when the cached one is dead (2026-08-02 wedge recovery).
  , tcSeedCapRef           :: !(IORef String)
  , tcApplyCaps            :: !(Map.Map String String -> IO (String, String))
  , tcEqCb                 :: !EQCallback
    -- Thread refs
  , tcEqgStopRef           :: !(IORef (Maybe (IORef Bool)))
  , tcEqgTidRef            :: !(IORef (Maybe ThreadId))
  , tcRecvTidRef           :: !(IORef ThreadId)
  , tcParcelStreamRef      :: !(IORef (Maybe String))  -- active music URL
  , tcAudioWorker          :: !(Maybe AudioWorker)
  , tcActiveSoundsRef      :: !ActiveSounds
    -- Palette/animation caches
  , tcPerMeshPaletteCache  :: !(IORef (Map.Map (MeshBuffersH, LLUUID) PalEntry))
  , tcShoulderAnimCache    :: !(IORef (Map.Map (MeshBuffersH, LLUUID) [(Int, M44 Float)]))
  , tcPaletteInvalidQueueRef :: !(IORef [LLUUID])
  , tcDedupRemovalQueueRef  :: !(IORef [Word32])
  , tcAvatarAnimStateRef   :: !(IORef (Map.Map LLUUID AvatarAnimState))
  , tcAnimatedAvatarSetRef :: !(IORef (Set.Set LLUUID))
    -- The decoded-animation-asset cache. Threaded in 2026-07-28: before that
    -- this module did not import "Viewer.AnimationCache" at all, and a repo-wide
    -- grep for @acEntries@ outside its own module returned zero hits — so the
    -- map accumulated across every region visited for the entire process
    -- lifetime, ratcheting straight through a ~120-TP circuit. It is here for
    -- the @[TP-CLEAR]@ pre-clear rows and for the Phase-2 retire below.
  , tcAnimCache            :: !AnimCache
  , tcAvatarDistortionsRef :: !(IORef (Map.Map LLUUID AvatarDistortions))
    -- [ROOTLIFT] Height numbers of the avatars whose shape is in an engine slot. Render thread only; emptied in the
    -- same breath as the slots.
  , tcAvatarRootLiftRef    :: !(IORef (Map.Map LLUUID RootLift))
    -- OPENGIRL_GPU_SKIN_SPLIT off-heap per-avatar buffers (Ptr Float). Freed
    -- ONLY via the palette-invalidation queue on appearance change; on a
    -- cross-region TP old-region avatars never invalidate, so these LEAK every
    -- hop without an explicit TP free (TP-chain memory creep, task #20).
  , tcAvatarRestWPaletteRef :: !(IORef (Map.Map LLUUID (Ptr Float)))
  , tcAvatarWorldMatsBufRef :: !(IORef (Map.Map LLUUID (Ptr Float)))
    -- Draw caches
  , tcDrawCacheCountRef    :: !(IORef Int)
  , tcDrawCacheSkinnedRef  :: !(IORef Int)
  , tcDrawCacheVisFPRef    :: !(IORef Word64)
  , tcDrawCacheGenRef      :: !(IORef Word64)
  , tcResolvedCacheFPRef   :: !(IORef Word64)
  , tcResolvedCacheDataRef :: !(IORef ([(SceneObject, M44 Float, Vec3, Float)],
                                       [(SceneObject, M44 Float, Vec3, Float)]))
  , tcResolveWorker        :: !SDB.ResolveWorker   -- scene double-buffer (TP-clear)
    -- Stage B: per-avatar frame contexts (cache raw worldMatsBuf Ptrs — MUST
    -- be cleared on TP alongside the world-mat buffer wipe).
  , tcFrameAvatarCtxRef    :: !(IORef (Map.Map LLUUID FrameAvatarCtx))
  , tcFrameAnimCacheRef    :: !(IORef (Map.Map LLUUID Bool))
    -- HUD caches
  , tcHudCacheCountRef     :: !(IORef Int)
  , tcHudCacheGenRef       :: !(IORef Word64)
  , tcHudMatCacheRef       :: !(IORef (Map.Map HudMaterialKey MaterialHandle))
  , tcHudTexCacheRef       :: !(IORef (Map.Map LLUUID TextureHandle))
    -- Asset caches
  , tcMeshCache            :: !MeshCache
  , tcTexCache             :: !TextureCache
  , tcMatCacheRef          :: !(IORef (Map.Map TextureHandle MaterialHandle))
  , tcUuidMatCacheRef      :: !(IORef (Map.Map BS.ByteString MaterialHandle))
  , tcUvMatCacheRef        :: !(IORef (Map.Map BS.ByteString MaterialHandle))
  , tcVolCacheRef          :: !(IORef (Map.Map VolumeParams (BufferHandle, BufferHandle, Word32, [FaceRange])))
  , tcMeshLashMatRef       :: !(IORef (Map.Map BS.ByteString MaterialHandle))
    -- Asset collection cache (force recollection after TP)
  , tcCollectCacheRef      :: !(IORef (Int, Int, Set.Set LLUUID, Set.Set LLUUID, Set.Set LLUUID,
                                       [(LLUUID, Word8)], [SceneObject], Set.Set LLUUID))
    -- Avatar tracking
  , tcMyAvatarLocalIDRef   :: !(IORef Word32)
    -- Avatar prediction (must reset on TP — stale coords cause nearby filter to reject objects)
  , tcPredInitRef          :: !(IORef Bool)
  , tcPredictedPosRef      :: !(IORef (Float, Float, Float))
  , tcLastServerPosRef     :: !(IORef (Float, Float, Float))
    -- TP destination coordinates (stored at request time, consumed here)
  , tcTpDestPosRef         :: !(IORef (Maybe (Float, Float, Float)))
    -- Scene graph state (must be cleared on TP to prevent accumulation)
  , tcSgPaletteIdCacheRef  :: !(IORef (Map.Map (MeshBuffersH, LLUUID) Word32))
  , tcSgLastGenRef         :: !(IORef Word64)
  , tcSgPopulatedRef       :: !(IORef Bool)
    -- 2026-06-13 AutoTP dead-pid fix: the C++ TP path must clear the SAME state
    -- the interactive wipe does (app/OpenGirl.hs ~4714) — split avatar pids +
    -- the 2C-v2 prior-frame LID set + stand-in forcings. Missing these left
    -- retained records referencing a cleared PaletteManager (palMgr=0,
    -- pidDead=all → garbage skinning oscillation at every auto-TP arrival).
  , tcSgAvatarPidRef       :: !(IORef (Map.Map LLUUID Word32))
  , tcLastVisibleLIDsRef   :: !(IORef IntSet.IntSet)
  , tcVolPendingRef        :: !(IORef IntSet.IntSet)
  -- [OFFDUE-CARRY] FIX-1: DLB's off-due readiness carry (dlbReadyCarryRef); LIDs are per region.
  , tcReadyCarryRef        :: !(IORef IntSet.IntSet)
  -- Dirty-set Stage 4 (eviction delta): per-object useLOD memory (lid -> last
  -- frame's useLOD bool). Reset on TP (the new region's distances are unrelated).
  , tcUseLODPrevRef        :: !(IORef (IntMap.IntMap Bool))
    -- TP control (Haskell-side flags only)
  , tcTpClearPalettesRef   :: !(IORef Bool)
  , tcTpClearGpuCachesRef  :: !(IORef Bool)
  , tcTpTexSkipRef         :: !(IORef Int)
  , tcTpDiagCountdownRef   :: !(IORef Int)
  , tcTpCompletedTimeRef   :: !(IORef (Maybe UTCTime))
  , tcTpPostFiredRef       :: !(IORef (Set.Set String))
  -- Post-TP movement-nudge (2026-06-17) — reset at TP-start so an in-flight
  -- nudge burst from the prior TP cannot survive into the new region.
  , tcTpNudgeActiveRef     :: !(IORef Bool)
  , tcTpNudgeStartRef      :: !(IORef (Maybe UTCTime))
  , tcTpNudgeCyclesRef     :: !(IORef Int)
  -- audioCooldownRef removed — worker is a separate process, no crash risk
  , tcRunningRef           :: !(IORef Bool)
  , tcAttachCache          :: !(Maybe AttachmentCache)
  -- Vector 2 (g/iii): loadingLoop now takes an ilDone MVar that the async
  -- IL forkIO fills on success/failure/timeout. loadingLoop's exit condition
  -- gates on ilDone (zero first-TP-empty-world regression) without blocking
  -- the main thread on the IL HTTP wait.
  , tcLoadingLoop          :: !(MVar () -> IO ())
  -- TELEPORT LOADING SCREEN progress (2026-08-12, owner-requested): drives the
  -- SAME splash the launch screen uses — OpenGirl artwork + turquoise/pink bar
  -- + "LOADING" dots — across the region-change handshake. Passed as a plain
  -- callback rather than importing Viewer.Splash directly, because the splash
  -- is a Win32/GDI module (Windows-only exposed-module) while this one builds
  -- on every platform. OpenGirl.hs wires it to splashTeleportStage; the Float
  -- is the milestone's fraction, and progress is monotonic on the splash side.
  , tcSplashBegin          :: !(IO ())
  , tcSplashProgress       :: !(Float -> IO ())
  }

-- | Teleport splash milestones, as fractions of the region-change handshake.
-- These mirror 'Viewer.Splash.TeleportStage' — kept as named constants here so
-- the call sites read as milestones rather than magic numbers.
tpSplashThreadsStopped, tpSplashCachesCleared, tpSplashReconnecting :: Float
tpSplashConnected, tpSplashCapsApplied, tpSplashInterestList, tpSplashILDone :: Float
tpSplashThreadsStopped = 0.12
tpSplashCachesCleared  = 0.22
tpSplashReconnecting   = 0.34
tpSplashConnected      = 0.48
tpSplashCapsApplied    = 0.60
tpSplashInterestList   = 0.68
tpSplashILDone         = 0.76

-- | ANIM-RESTART: keep self's animation state across the cross-region TP wipe.
-- DEFAULT ON — this is a bug fix, not a feature flag (CLAUDE.md
-- features-ship-default-on). @OPENGIRL_ANIM_KEEPSELF=0@ restores the pre-fix
-- teardown VERBATIM (`Map.empty` / `Set.empty`, the exact prior expressions),
-- so the opt-out is the old behaviour rather than an approximation of it — the
-- A/B the owner's evening gate needs if the fix has to be falsified on the spot.
{-# NOINLINE animKeepSelfEnabled #-}
animKeepSelfEnabled :: Bool
animKeepSelfEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIM_KEEPSELF"
  pure (v /= Just "0")

-- | How many animations self is still PLAYING after the TP anim-state wipe.
-- Printed by the `[RESTART] TP anim-state wipe:` line so the log says, at the
-- teleport itself, whether there is a pose to carry — a zero here predicts a
-- REST frame at arrival and a non-zero one predicts none, which makes the
-- teardown line and the arrival line falsify each other.
selfPlayingN :: Map.Map LLUUID AvatarAnimState -> LLUUID -> Int
selfPlayingN m u = maybe 0 (Map.size . asPlaying) (Map.lookup u m)

-- ============================================================
-- Attachment-cache bound (per-TP leak fix, 2026-06-18)
-- ============================================================

-- | LRU count cap for the avatar attachment cache. Default-ON (opt-out value
-- only, per FEATURES-SHIP-DEFAULT-ON): 256 comfortably holds a dense region
-- (~50-80 avatars) PLUS several recently-crossed neighbours, but hard-stops the
-- multi-region flood (300-600+ distinct avatars/hr) the old 3600s-only TTL let
-- accumulate to GBs. Tune with OPENGIRL_ATTACH_CACHE_CAP without a rebuild;
-- erring high is safe (a missed avatar just re-arrives via ObjectUpdate).
attachCacheCap :: IO Int
attachCacheCap = do
  mv <- lookupEnv "OPENGIRL_ATTACH_CACHE_CAP"
  pure $ case mv >>= readMaybe of
    Just k | k > 0 -> k
    _              -> 256

-- | Secondary TTL bound for the attachment cache (seconds). Default 600 (10 min,
-- down from the old 3600), env-tunable opt-out via OPENGIRL_ATTACH_CACHE_TTL.
-- The count cap is the primary bound; this evicts long-idle avatars that sit
-- under the cap. Present avatars are protected by UUID regardless of TTL, so a
-- normal human-paced TP sequence never loses a crossing avatar.
attachCacheTtlSecs :: IO Double
attachCacheTtlSecs = do
  mv <- lookupEnv "OPENGIRL_ATTACH_CACHE_TTL"
  pure $ case mv >>= readMaybe of
    Just s | s > 0 -> s
    _              -> 600

-- ============================================================
-- [TP-HEAP] phase brackets (CENSUS-V2, 2026-07-27)
-- ============================================================
--
-- WHAT IT IS FOR. The soak measured GHC LIVE heap taking a DISCRETE STEP of
-- +2.86 GB in ~48 s, and the window that contains the step also contains a full
-- teleport — "[TP] Phase 2: clearing caches" is inside it. After the step the
-- heap settles onto a NEW, HIGHER plateau which then keeps climbing, and the step
-- survives subsequent major GCs, so it is genuine RETENTION, not allocation
-- noise. What no existing instrument can say is WHERE INSIDE THE TELEPORT the
-- step lands: the per-frame CSV's ghcLiveMB column is sampled from the frame
-- loop, and the whole teleport happens between two frames of it. These brackets
-- put a live-heap reading at each phase boundary of the TP itself, so the step
-- is attributable to a phase rather than to "a teleport happened".
--
-- ⚠ CAVEAT — THE NUMBERS UPDATE AT GC TIME, NOT AT CALL TIME. 'gcdetails_*' is a
-- snapshot of the LAST completed collection, so a reading taken between two GCs
-- repeats the previous one. Consequences, which must be applied when reading the
-- log: (1) two adjacent phases printing the SAME ghcLiveMB means no GC ran
-- between them, NOT that no memory was retained; (2) the reading immediately
-- after 'performMajorGC' (phase=2gc) is the only one guaranteed FRESH, and it is
-- therefore the load-bearing one on the clear path; (3) phase=done is a
-- best-effort read whose staleness depends on where the last GC fell. This is
-- exactly why the CONVICTING read is the SETTLED one emitted ~600 frames after
-- TP completion (see app/OpenGirl.hs, tag "heap-settled"), by which point many
-- GCs have run and the new plateau is real rather than transient.
--
-- UNCONDITIONAL — no env gate, matching [RETAINER-CENSUS]. Three gated witnesses
-- failed this week by being off in the arm that mattered. Cost is one
-- 'getRTSStats' per teleport phase.
{-# INLINE tpHeapLine #-}
tpHeapLine :: String -> IO ()
tpHeapLine phase = do
  rtsOn <- RTS.getRTSStatsEnabled
  if not rtsOn
    then putStrLn $ "[TP-HEAP] phase=" ++ phase ++ " ghcLiveMB=-1 ghcMemMB=-1 (+RTS -T off)"
    else do
      st <- RTS.getRTSStats
      let d = gc st
          liveMB = gcdetails_live_bytes d `div` (1024 * 1024)
          memMB  = gcdetails_mem_in_use_bytes d `div` (1024 * 1024)
      putStrLn $ "[TP-HEAP] phase=" ++ phase
              ++ " ghcLiveMB=" ++ show liveMB
              ++ " ghcMemMB=" ++ show memMB
  hFlush stdout

{-# INLINE handlePendingTeleport #-}
handlePendingTeleport :: TeleportContext -> IO ()
handlePendingTeleport ctx = do
  pending <- teleportHasPending
  if not pending then pure ()
  else do
    -- [UIHIDDEN] A teleport brings a hidden UI back: its screen, and whatever it has to say.
    _ <- showUi "teleport"
    -- Auto-run ends at a teleport (owner 11-10: after a map TP he kept walking). The movement
    -- block's own teleport check never sees one: this handler runs the whole TP inside one
    -- render-thread call and returns with the engine phase back at Idle.
    autoWas <- stopAutoRun
    ILM.when autoWas $ do
      putStrLn "[AUTORUN] OFF (teleport)"
      hFlush stdout
    replayActive <- NetReplay.isReplayActive
    if replayActive
      then do
        putStrLn "[REPLAY-EGRESS-BLOCK] site=teleport.handoff"
        hFlush stdout
        -- F1 (lane A 2026-09-29): a replayed teleport runs the LIVE local teardown (Phase 2 + the scene half of
        -- resetForTeleport) with no egress, so the scene, terrain and camera move to the new region like a live TP.
        -- Before F1 a TP replay kept every earlier region in the lid-keyed home scene: later regions' updates and
        -- kills hit reused localIDs and the camera never left the first region (pizza-floor triage). Default ON;
        -- OPENGIRL_REPLAY_TP_TEARDOWN=0 restores the old keep-everything replay (the NEGCTL arm).
        teardownOn <- (/= Just "0") <$> lookupEnv "OPENGIRL_REPLAY_TP_TEARDOWN"
        if teardownOn
          then do
            putStrLn "[REPLAY-TP] local teardown: live Phase 2 + scene reset (no egress)"
            hFlush stdout
            teleportLocalTeardown ctx
            resetSceneStateForTeleport (tcUdpCfg ctx)
          else do
            putStrLn "[REPLAY-TP] teardown OFF (OPENGIRL_REPLAY_TP_TEARDOWN=0): earlier regions stay in the scene"
            hFlush stdout
        teleportReset
      else handleLivePendingTeleport ctx

{-# INLINE handleLivePendingTeleport #-}
handleLivePendingTeleport :: TeleportContext -> IO ()
handleLivePendingTeleport ctx = do
    -- Read TP params from C++ state machine
    tpSimIp  <- teleportGetSimIp
    tpSimPort <- teleportGetSimPort
    tpSeedCap <- teleportGetSeedCap

    putStrLn $ "[TP] Teleport to " ++ tpSimIp ++ ":" ++ show tpSimPort
    hFlush stdout
    guiLogInfo (tcGuiState ctx) "Teleporting..."
    -- Region-change handshake begins: raise the loading screen (same artwork,
    -- bar and dots as the launch splash) and reset the bar to 0.
    tcSplashBegin ctx

    -- === PHASE 1: Stop all background threads ===
    putStrLn "[TP] Phase 1: stopping threads"
    hFlush stdout
    tpHeapLine "1"
    -- [SEED404] C2 (lane-GUI 2026-12-17, Envy decision 20:45): FIRST, before anything stops, retire the child
    -- we hold to the DESTINATION sim (an ADJ teleport into an admitted neighbour). The circuit-alive flip below
    -- starts every child dying, and a child's event queue sends its done=true from a finally as it dies; the
    -- destination's must never send one (it is the agent's queue at the sim the root is about to own). One
    -- circuit to the destination, as the LL viewer keeps. v2 (12-18): two IORef writes, the TP does NOT wait for
    -- the child's worker (v1's 6 s-bounded join ran out on 14/15 TPs: a blocked Windows UDP read); logs retireUs.
    -- PIN_SEQ(tp-dest-retire < "[TP] Phase 3: connected"): gate row tp_dest_retire (test/Gate/Main.hs).
    retireDestChild tpSimIp tpSimPort
    -- Stop old recv thread
    atomically $ writeTVar (ucCircuitAlive (tcUdpCfg ctx)) False
    -- Stop old EQG — flag AND async kill. The flag alone is cooperative: a
    -- loop blocked in a long-poll on the ORIGIN sim notices it only at
    -- poll-return, up to 60s later — which left a live poll riding through
    -- the arrival handshake and wedged the session on 2026-08-02 (sim
    -- invalidated the fresh queue; grid presence died; IMs went to email).
    -- killThread interrupts the in-flight HTTP; the loop's exit path sends
    -- the done=true release so the origin tears the queue down promptly.
    -- (When the EQ itself delivered TeleportFinish it has ALREADY
    -- self-released and exited — the kill is then a no-op.)
    curEqgStop <- readIORef (tcEqgStopRef ctx)
    case curEqgStop of
      Just ref -> writeIORef ref False
      Nothing -> pure ()
    -- [TPFIX] 2026-11-08 (rowe2 TP 2 hang): the kill runs on its OWN thread. killThread blocks its
    -- caller until the exception is delivered, and a poll inside a blocking foreign recv takes it only
    -- when the call returns (src/Audio/Stream.hs:241-242) — on hs-render that froze the frame loop
    -- here, before Phase 2. The stop flag above already ends a poll that returns on its own.
    -- "eqg kill delivered ms=N" is the per-TP witness. PIN class FREE (ThreadId in, nothing out).
    curEqgTid <- readIORef (tcEqgTidRef ctx)
    case curEqgTid of
      Just t  -> do
        t0 <- getMonotonicTimeNSec
        _ <- forkIO $ do
          killThread t
          t1 <- getMonotonicTimeNSec
          putStrLn $ "[TP] Phase 1: eqg kill delivered ms=" ++ show ((t1 - t0) `div` 1000000)
          hFlush stdout
        putStrLn "[TP] Phase 1: eqg kill forked"
        hFlush stdout
      Nothing -> pure ()
    -- Kill audio worker entirely — it respawns fresh on next parcel music.
    -- This gives a clean engine identical to first startup (no stale state).
    case tcAudioWorker ctx of
      Just worker -> workerKill worker
      Nothing -> pure ()
    writeIORef (tcParcelStreamRef ctx) Nothing
    -- The old land's address is over too: music switched on before the new land's address is here must not connect to it.
    writeIORef (gsParcelMusicURL (tcGuiState ctx)) ""
    writeIORef (gsMusicPlaying (tcGuiState ctx)) False
    -- Stop active sounds
    stopAllActiveSounds (tcActiveSoundsRef ctx)
    -- Wait for old recv thread to die
    threadDelay 200000  -- 200ms

    -- Phase 2 (the LOCAL teardown) lives in teleportLocalTeardown so the replay TP path can run it too.
    teleportLocalTeardown ctx

    -- === PHASE 3: Reconnect to new sim ===
    teleportAdvancePhase tpReconnecting
    putStrLn "[TP] Phase 3: reconnecting"
    hFlush stdout
    tcSplashProgress ctx tpSplashReconnecting
    tpHeapLine "3"
    let sc = tcSimConn ctx
    -- forkIO + MVar gives us a 10s deadline on the blocking socket connect.
    connectResult <- newEmptyMVar
    _ <- forkIO $ do
      r <- openUdpCircuit tpSimIp (fromIntegral tpSimPort)
             (scAgentId sc) (scSessionId sc) (scCircuitCode sc)
      putMVar connectResult r
    tpResult <- timeout 10000000 (takeMVar connectResult)
    case tpResult of
      Nothing -> do
        putStrLn "[TP] Connection timed out (10s)"
        hFlush stdout
        teleportAdvancePhase tpFailed
        teleportReset
      Just (Left err) -> do
        putStrLn $ "[TP] Connection failed: " ++ err
        hFlush stdout
        teleportAdvancePhase tpFailed
        teleportReset
      Just (Right newSock) -> do
        resetForTeleport (tcUdpCfg ctx) newSock
        byTeleport <- teleportGetRegionHandle >>= arriveByTeleport (tcUdpCfg ctx)
        putStrLn $ "[TP] arrived " ++ (if byTeleport then "by teleport: the first update says stand up" else "over a border: no word about standing")
        sendCompleteAgentMovement newSock (scAgentId sc) (scSessionId sc) (scCircuitCode sc)
        putStrLn "[TP] Phase 3: connected, starting recv thread"
        hFlush stdout
        tcSplashProgress ctx tpSplashConnected

        -- Start new recv thread
        newRecvTid <- forkIO $ receiveLoopLastResort (tcUdpCfg ctx) $
                                 runReceiveLoop (tcUdpCfg ctx) Nothing Nothing   -- [NO-END] no limit: people stay for days
        writeIORef (tcRecvTidRef ctx) newRecvTid

        -- === PHASE 4: Caps + EQG restart (SYNCHRONOUS) ===
        -- EQG must be alive before loading screen exits, otherwise the
        -- next TP's TeleportFinish (EQG-only) never arrives.
        teleportAdvancePhase tpLoading

        -- Fetch caps synchronously, for at most capsTeleportDeadlineUs (S1-1): the fetch is on a worker, so a sim
        -- that stalls it can no longer hold hs-render past that. No caps = an empty map, as when every try
        -- failed; the EQG health worker then re-fetches from the seed banked below.
        capsResult <- requestCapabilitiesBounded capsTeleportDeadlineUs (tcHttpMgr ctx) tpSeedCap (tcCapNames ctx)
        let newCaps = either (const Map.empty) id capsResult
        _ <- swapMVar (tcCapsMVar ctx) newCaps
        _ <- tcApplyCaps ctx newCaps
        -- Bank the seed for the EQG health checker's fresh-URL recovery path.
        writeIORef (tcSeedCapRef ctx) tpSeedCap
        putStrLn "[TP] New caps applied"
        hFlush stdout
        tcSplashProgress ctx tpSplashCapsApplied
        tpHeapLine "4"

        -- Restart EQG immediately (before loading screen)
        case Map.lookup "EventQueueGet" newCaps of
          Nothing -> putStrLn "[TP-EQG] No EventQueueGet cap"
          Just eqgUrl -> do
            eqgAlive' <- newIORef True
            writeIORef (tcEqgStopRef ctx) (Just eqgAlive')
            -- BUG-A5-008 fix: reuse shared long-poll manager instead of leaking.
            tid <- forkIO $ runEventQueue (tcHttpMgrLong ctx) "tp" eqgUrl eqgAlive'
                              (ucCircuitHealth (tcUdpCfg ctx)) (tcEqCb ctx)
            writeIORef (tcEqgTidRef ctx) (Just tid)
            putStrLn "[TP-EQG] Restarted for new sim"
        hFlush stdout

        -- Vector 2 (g/iii) InterestList reset: async forkIO + ilDone MVar.
        -- Reverts (e)'s main-thread sync block (which caused yeuph's 5x TP
        -- latency regression for heavy sims) while preserving the
        -- first-TP-empty-world defense by having loadingLoop gate on the
        -- ilDone MVar in its exit condition. Best of both: main thread
        -- never blocks on IL HTTP (loading screen pumps frames + opengirl
        -- logo throughout), and loadingLoop won't exit until IL is acked
        -- or the 10s ceiling fires.
        ilDone <- newEmptyMVar
        tcSplashProgress ctx tpSplashInterestList
        _ <- forkIO $ do
          case Map.lookup "InterestList" newCaps of
            Nothing -> do
              putStrLn "[TP-IL] No InterestList cap"
              hFlush stdout
            Just ilUrl -> do
              putStrLn "[TP-IL] Resetting InterestList (async, loadingLoop gates on completion, 10s timeout)..."
              hFlush stdout
              ilResult <- timeout 10000000 $ do  -- 10s timeout
                reqDel <- HC.parseRequest ilUrl
                let reqDel' = reqDel { HC.method = "DELETE" }
                ILM.when ilDeleteOn $ do { _ <- try (HC.httpNoBody reqDel' (tcHttpMgr ctx)) :: IO (Either SomeException (HC.Response ())); pure () }  -- ILDELETE: POST only by default
                reqPost <- HC.parseRequest ilUrl
                let body = "<llsd><map><key>mode</key><string>default</string></map></llsd>"
                    reqPost' = reqPost
                      { HC.method = "POST"
                      , HC.requestBody = HC.RequestBodyBS body
                      , HC.requestHeaders = [("Content-Type", "application/llsd+xml")]
                      }
                resp <- try (HC.httpNoBody reqPost' (tcHttpMgr ctx)) :: IO (Either SomeException (HC.Response ()))
                case resp of
                  Right r -> putStrLn $ "[TP-IL] Reset OK (HTTP " ++ show (HC.responseStatus r) ++ ")"
                  Left e -> putStrLn $ "[TP-IL] Reset failed: " ++ take 100 (show e)
                hFlush stdout
              case ilResult of
                Nothing -> do
                  putStrLn "[TP-IL] Reset TIMEOUT (10s) — loadingLoop unblocked"
                  hFlush stdout
                Just () -> pure ()
          -- Signal completion (success, failure, OR timeout) so loadingLoop
          -- can exit. Always fires within ≤10s from this forkIO start.
          tcSplashProgress ctx tpSplashILDone
          putMVar ilDone ()

        -- Loading screen until scene populates AND IL completion signalled
        tcLoadingLoop ctx ilDone

        -- Post-loading-screen diagnostics: scene state summary
        -- Note: Haskell TVar is empty since C++ scene migration; use C++ count
        do cppCount <- sceneGetCount
           putStrLn $ "[TP-DIAG] Post-loading: " ++ show cppCount ++ " C++ objects"
           hFlush stdout
           -- Vector 2 (d) recovery polling (defense-in-depth on top of (e)
           -- sync hoist). If loading screen timed out onto empty scene
           -- (cppCount=0 after the 30s ceiling), sim never delivered
           -- ObjectUpdate. Fire a background InterestList re-POST so the
           -- subsequent UDP stream populates the scene as the frame loop runs.
           if cppCount == 0
             then case Map.lookup "InterestList" newCaps of
                    Nothing -> putStrLn "[TP-IL-RECOVERY] No InterestList cap; cannot recover"
                    Just ilUrl -> do
                      putStrLn "[TP-IL-RECOVERY] Empty scene after loading screen — re-poking InterestList"
                      hFlush stdout
                      _ <- forkIO $ do
                        reqPost <- HC.parseRequest ilUrl
                        let body = "<llsd><map><key>mode</key><string>default</string></map></llsd>"
                            reqPost' = reqPost
                              { HC.method = "POST"
                              , HC.requestBody = HC.RequestBodyBS body
                              , HC.requestHeaders = [("Content-Type", "application/llsd+xml")]
                              }
                        resp <- try (HC.httpNoBody reqPost' (tcHttpMgr ctx)) :: IO (Either SomeException (HC.Response ()))
                        case resp of
                          Right r -> putStrLn $ "[TP-IL-RECOVERY] Recovery POST OK (HTTP " ++ show (HC.responseStatus r) ++ ")"
                          Left e -> putStrLn $ "[TP-IL-RECOVERY] Recovery POST failed: " ++ take 100 (show e)
                        hFlush stdout
                      pure ()
             else pure ()

        -- Disable scene graph before returning to frame loop.
        -- Loading screen's endFrame() committed empty lists (scene was cleared).
        -- Without this, first frame sees active=true + committed=true with empty
        -- committed lists → clearDrawLists resizes to 0 → stale state.
        rendererSceneSetEnabled 0

        -- B4 (scene-graph → C++ migration, 2026-06-17): the post-loading C++→TVar
        -- restore-sync was DELETED with the ucSceneGraph TVar. It existed only to
        -- feed 'restoreCached', which (B3) now sources the destination-scene avatar
        -- set directly from the C++ store ('sceneGetAvatars'). No TVar to repopulate.

        -- Restore cached avatar attachments
        case tcAttachCache ctx of
          Just ac -> do
            n <- restoreCached ac (ucAgentId (tcUdpCfg ctx))
            putStrLn $ "[TP-ATTACH] Restored " ++ show n ++ " cached attachments"
            hFlush stdout
            -- H17+CAP (per-TP leak fix 2026-06-18): the 3600s TTL alone failed
            -- for short busy multi-region sessions — they never reach the 1-hour
            -- window, so acAllRef accumulated EVERY distinct avatar (8.9GB → 20GB
            -- across TPs). Bound by BOTH a much shorter TTL (long-idle holds) AND
            -- a hard LRU count cap (the multi-region flood, the load-bearing
            -- bound).
            --
            -- ⚠ Run on the DESTINATION side, AFTER restoreCached, protected by the
            -- DESTINATION present-avatar set (sceneGetAvatars now returns the new
            -- region's avatars). This fixes the destination-but-not-source case: an
            -- avatar cached on a prior visit, present here but absent from the
            -- source region, would have been unprotected by a source-side protect
            -- set and evicted before it could be restored. Protecting the
            -- destination set makes "evicted ⇒ not present at arrival" true by
            -- construction (their acAllRef timestamp is NOT reliably `now`:
            -- snapshotAll's merge can keep an older one — so we protect by UUID,
            -- not by timestamp). Cap/TTL are env-tunable but ON by default
            -- (opt-out value only, per FEATURES-SHIP-DEFAULT-ON).
            sweepNow <- getCurrentTime
            cAvatars <- sceneGetAvatars 1024
            let presentAvatars = Set.insert (ucAgentId (tcUdpCfg ctx)) $ Set.fromList
                  [ soFullID so
                  | c <- cAvatars
                  , let so = cToSceneObject c
                  , notNull (soFullID so) ]
            ttl <- attachCacheTtlSecs
            cap <- attachCacheCap
            _ <- expireStale ac sweepNow ttl presentAvatars
            _ <- enforceCap ac cap presentAvatars
            pure ()
          Nothing -> pure ()

        -- M76 arrival wake.  The destination simulator's object stream can sit
        -- behind an unchanged AgentUpdate until the first movement/camera key.
        -- Give every successful cross-region arrival one bounded, default-ON
        -- camera-claim edge instead.  The heartbeat already reads this mailbox;
        -- the existing +1.0s "nudge-init" event clears it back to Nothing, so
        -- this adds no extra packet, thread, worker wake, or per-frame node.
        --
        -- PIN_SEQ(tp-completion -> arrival-wake -> tpComplete): publish only
        -- after the destination circuit/heartbeat and loading gate are ready,
        -- but before the frame loop observes completion.  Producer stays on
        -- hs-render.  The cross-thread payload is an evaluated POD Double, so
        -- the existing heartbeat consumer is FREE and no PIN_SOLE_FORCER thunk
        -- domain is introduced.
        let arrivalWakeYaw = 0.35 :: Double
        arrivalWakeYaw `seq`
          atomically (writeTVar (ucNudgeYaw (tcUdpCfg ctx)) (Just arrivalWakeYaw))
        putStrLn "[TP-NUDGE] arrival wake armed: yaw=0.35rad hold<=1.0s pin=PIN_SEQ(tp-completion)"
        hFlush stdout

        -- Record TP completion time for time-based post-TP events
        now <- getCurrentTime
        writeIORef (tcTpCompletedTimeRef ctx) (Just now)
        writeIORef (tcTpPostFiredRef ctx) Set.empty
        -- State reset complete / TeleportFinish equivalent. Best-effort read (see
        -- the GC-time caveat on 'tpHeapLine'); the CONVICTING read is the
        -- "[TP-HEAP] settled" line the frame loop emits ~600 frames from here.
        tpHeapLine "done"

        -- TP complete
        teleportAdvancePhase tpComplete

-- | The LOCAL half of a cross-region teleport = live Phase 2 (every cache clear + teleportClearEngineState + the
-- prediction/self-avatar reset). No network: live runs it between stopping the old circuit (Phase 1) and connecting
-- to the new sim (Phase 3); a REPLAY runs it on the replayed TeleportFinish (F1, lane A 2026-09-29), because a replay
-- that skips it keeps every earlier region in a scene keyed by bare localID: later regions overwrite and kill those
-- lids and the camera never leaves the first region (P/_PIZZA_FLOOR_DROPOUT_TRIAGE_2026-09-29.md). PIN_RENDER.
{-# INLINE teleportLocalTeardown #-}
teleportLocalTeardown :: TeleportContext -> IO ()
teleportLocalTeardown ctx = do
    -- === PHASE 2: Clear caches ===
    putStrLn "[TP] Phase 2: clearing caches"
    hFlush stdout
    guiForgetObjects (tcGuiState ctx)   -- [OBJECT-NUMBER] the menu and the Inspector name objects of the old region
    tcSplashProgress ctx tpSplashThreadsStopped
    tpHeapLine "2"

    -- ---------------------------------------------------------------------
    -- [TP-CLEAR] PRE-CLEAR SIZES (CENSUS-V2, 2026-07-27)
    -- ---------------------------------------------------------------------
    -- Emitted HERE, before the first 'writeIORef … Map.empty' below, so every
    -- number is what the container HELD at the instant the clear began.
    --
    -- WHAT IT CONVICTS. The retention hypothesis under test is that a TP
    -- cache-clear installs a fresh structure while something still roots the OLD
    -- generation — the clear drops the last reference to something that is then
    -- rebuilt LARGER, or the rebuild retains both. Under that hypothesis the
    -- clear itself still "succeeds" (the ref now points at an empty map), so no
    -- assertion at the clear site can see the defect. What CAN see it is the
    -- pairing: this line's pre-clear size for a container, against that same
    -- container's row in the NEXT [RETAINER-CENSUS] window. A container that
    -- refills to a comparable size is behaving normally AND proves both
    -- instruments are live. A container whose census size never drops across a
    -- TP that claims to clear it did not actually lose its old generation — that
    -- is the conviction, and it is readable from an arm log with Select-String
    -- and no other tooling.
    --
    -- The worker rows come from 'SDB.resolveWorkerCensus', read BEFORE
    -- 'SDB.resolveWorkerClear' runs below — they are the largest per-object
    -- record collections in the viewer and the ones the gcLargeMB evidence
    -- (retention is in SMALL objects, <3.3 KB) points at hardest.
    --
    -- attachBridge-class containers are deliberately NOT in this list: they live
    -- in "Viewer.UdpCircuit" and are logged by that module's own
    -- @[TP-CLEAR] site=reset@ line at 'resetForTeleport' (Phase 3), where their
    -- clears actually happen.
    do preWk       <- SDB.resolveWorkerCensus (tcResolveWorker ctx)
       prePal      <- Map.size <$> readIORef (tcPerMeshPaletteCache ctx)
       preSgPal    <- Map.size <$> readIORef (tcSgPaletteIdCacheRef ctx)
       preSgPid    <- Map.size <$> readIORef (tcSgAvatarPidRef ctx)
       preAnim     <- Map.size <$> readIORef (tcAvatarAnimStateRef ctx)
       preDist     <- Map.size <$> readIORef (tcAvatarDistortionsRef ctx)
       preAnimSet  <- Set.size <$> readIORef (tcAnimatedAvatarSetRef ctx)
       preShoulder <- Map.size <$> readIORef (tcShoulderAnimCache ctx)
       preRestW    <- Map.size <$> readIORef (tcAvatarRestWPaletteRef ctx)
       preWorldM   <- Map.size <$> readIORef (tcAvatarWorldMatsBufRef ctx)
       preFrameCtx <- Map.size <$> readIORef (tcFrameAvatarCtxRef ctx)
       preFrameAnm <- Map.size <$> readIORef (tcFrameAnimCacheRef ctx)
       preHudMat   <- Map.size <$> readIORef (tcHudMatCacheRef ctx)
       preHudTex   <- Map.size <$> readIORef (tcHudTexCacheRef ctx)
       preMat      <- Map.size <$> readIORef (tcMatCacheRef ctx)
       preUuidMat  <- Map.size <$> readIORef (tcUuidMatCacheRef ctx)
       preUvMat    <- Map.size <$> readIORef (tcUvMatCacheRef ctx)
       preMLashMat <- Map.size <$> readIORef (tcMeshLashMatRef ctx)
       preVol      <- Map.size <$> readIORef (tcVolCacheRef ctx)
       prePalQ     <- length   <$> readIORef (tcPaletteInvalidQueueRef ctx)
       preDedupQ   <- length   <$> readIORef (tcDedupRemovalQueueRef ctx)
       preLastVis  <- IntSet.size  <$> readIORef (tcLastVisibleLIDsRef ctx)
       preVolPend  <- IntSet.size  <$> readIORef (tcVolPendingRef ctx)
       preUseLOD   <- IntMap.size  <$> readIORef (tcUseLODPrevRef ctx)
       -- The animation cache's rows, carried here for the SAME pairing this
       -- block exists to enable: pre-clear size here vs. that container's row
       -- in the next [RETAINER-CENSUS] window. Before 2026-07-28 this container
       -- had no clear to pair against at all — its census value simply never
       -- dropped across a TP, which under the rule stated above IS the
       -- conviction rather than a null result. Now that Phase 2 retires it, a
       -- pre-clear animReady/animKeysK here that does NOT reappear as a fall in
       -- the next census window says the retire did not reach the generation the
       -- census counts, which is the next thing to convict.
       preAnimRows <- animCacheCensus (tcAnimCache ctx)
       putStrLn $ "[TP-CLEAR] site=phase2"
               ++ concatMap (\(n, v) -> ' ' : n ++ '=' : show v) preWk
               ++ concatMap (\(n, v) -> ' ' : n ++ '=' : show v) preAnimRows
               ++ " palCache=" ++ show prePal
               ++ " sgPalIdCache=" ++ show preSgPal
               ++ " sgAvatarPid=" ++ show preSgPid
               ++ " avAnimState=" ++ show preAnim
               ++ " avDistort=" ++ show preDist
               ++ " animatedAvSet=" ++ show preAnimSet
               ++ " shoulderAnim=" ++ show preShoulder
               ++ " restWPal=" ++ show preRestW
               ++ " worldMatsBuf=" ++ show preWorldM
               ++ " frameAvCtx=" ++ show preFrameCtx
               ++ " frameAnimCache=" ++ show preFrameAnm
               ++ " hudMatCache=" ++ show preHudMat
               ++ " hudTexCache=" ++ show preHudTex
               ++ " matCache=" ++ show preMat
               ++ " uuidMatCache=" ++ show preUuidMat
               ++ " uvMatCache=" ++ show preUvMat
               ++ " meshLashMat=" ++ show preMLashMat
               ++ " volCache(KEPT)=" ++ show preVol
               ++ " palInvalidQ=" ++ show prePalQ
               ++ " dedupRemovalQ=" ++ show preDedupQ
               ++ " lastVisibleLIDs=" ++ show preLastVis
               ++ " volPending=" ++ show preVolPend
               ++ " useLODPrev=" ++ show preUseLOD
       hFlush stdout

    -- B4 (scene-graph → C++ migration, 2026-06-17): the C++→TVar pre-sync that
    -- used to run here was DELETED. It existed only to populate the (now retired)
    -- ucSceneGraph TVar so 'snapshotAll' could read it. 'snapshotAll' (B3) now
    -- sources its object map directly from the C++ store ('sceneGetNearbyObjects'
    -- via buildSceneMapCpp) — the exact same query the pre-sync ran — so the TVar
    -- round-trip is pure dead weight. Removing it kills the last shared-SceneObject
    -- publish on the TP path. See [[project_scenegraph_cpp_migration_scope_2026-06-16]].

    -- Shelter self-avatar appearance BEFORE clearing scene.
    -- B2: queries the C++ scene store directly (no TVar dependency).
    shelterSelf (ucSelfShelter (tcUdpCfg ctx))

    -- Snapshot avatar attachments BEFORE clearing scene graph
    now <- getCurrentTime
    case tcAttachCache ctx of
      Just ac -> do
        -- B3: drain any pending deferred synthetic removals on THIS (render)
        -- thread before the scene is cleared, so a KillObject-queued removal
        -- can't carry across the TP onto a reassigned localId.
        _ <- drainExpireQueue ac
        clearRestored ac
        n <- snapshotAll ac now
        putStrLn $ "[TP-ATTACH] Cached " ++ show n ++ " avatar attachments"
        hFlush stdout
        -- NOTE (per-TP leak fix 2026-06-18): the cache-bounding sweep
        -- (expireStale + enforceCap) does NOT run here. It is DEFERRED to the
        -- DESTINATION side, right after 'restoreCached' (see Phase-4 below),
        -- and protected against the DESTINATION present-avatar set. Reason: an
        -- avatar cached on a prior visit, present at the DESTINATION but absent
        -- from THIS (source) region, would be unprotected by a source-side
        -- protect set and could be evicted here — then 'restoreCached' could no
        -- longer re-inject it on arrival → a visible attachment re-fetch on the
        -- avatar standing next to you. Evicting on the destination side, against
        -- the destination protect set, makes "evicted ⇒ not present at arrival"
        -- true by construction, so restore-after-TP is never broken. The cap is
        -- still enforced exactly once per TP (no leak regression — just later in
        -- the same TP), on the render thread.
        pure ()
      Nothing -> pure ()

    -- Engine-side: scene graph + palettes (C++ direct, no FFI round-trip)
    teleportClearEngineState

    -- B4: the Haskell ucSceneGraph/ucSceneGen TVar clear+bump was DELETED with the
    -- TVar itself. The authoritative scene clear is teleportClearEngineState (C++),
    -- and the render cache invalidates on the C++ generation (sceneGetGeneration),
    -- not the old Haskell counter.

    -- Haskell-side caches
    writeIORef (tcPerMeshPaletteCache ctx) Map.empty
    writeIORef (tcShoulderAnimCache ctx) Map.empty
    writeIORef (tcPaletteInvalidQueueRef ctx) []
    writeIORef (tcDedupRemovalQueueRef ctx) []
    -- AVLOAD (2026-09-03): clear the off-frustum avatar admit set + scores so the
    -- destination region is admitted fresh (no old-venue admits carried across TP).
    -- Publishes an EMPTY admit set through the render-thread setter — no palette
    -- frees, no texture-manager lock touch. Render-thread (teleport_clear path).
    AR.resetAvatarResidency
    -- TP_SHED (lane B 09-29): arm the departed-region shed. It acts on the first main-loop frames after
    -- arrival, so AVLOAD's admission band is not held shut by the region we just left (Viewer.Frame.TpShed).
    TpShed.armTpShed
    -- ★ ANIM-RESTART FIX (2026-08-06) — self's animation state SURVIVES the TP.
    --
    -- THE DEFECT THIS CLOSES. `writeIORef ... Map.empty` here used to take the
    -- self avatar's 'asPlaying' with it. Empty 'asPlaying' is `hasAnims' =
    -- False` at the skinning site (app/OpenGirl.hs:15463) which solves a
    -- REST-kind palette — i.e. it IS the T-pose, by construction. The owner's
    -- 2026-08-06 session timestamps it 2-for-2: the first [SELFMOTION] line
    -- after self re-enters the scene reads `anim=0/5` at BOTH teleports, with
    -- five animations signaled and zero playing, recovering to 5/5 one second
    -- later. "My avatar returns from every teleport T-posed" is this line.
    --
    -- WHY THE HOLE TAKES A WHOLE SECOND TO CLOSE. Recovery requires
    -- re-PROMOTION, and 'promoteOne' (OpenGirl.hs:13385) can only promote an
    -- animation whose decoded asset is already resident — its 'assetMap' comes
    -- from 'lookupAnimation', which is a pure read that never triggers a fetch.
    -- The retire 60 lines below drops every ACEReady entry in the same breath as
    -- this wipe, so at the destination NOTHING is resident and every animation
    -- has to come back through 'requestAnimation' -> HTTPS GET on the
    -- ViewerAsset cap (or a static_assets disk read) before a single frame can
    -- be posed. The two clears compose into "tear down the state AND the only
    -- thing that could rebuild it without the network".
    --
    -- WHY KEEPING SELF IS CORRECT AND NOT MERELY CONVENIENT. The wipe exists to
    -- drop OLD-REGION AVATARS — entries keyed by avatars that are not at the
    -- destination. Self is the one avatar guaranteed to be at the destination:
    -- that is what a teleport IS. The departure prune at OpenGirl.hs:11607
    -- already reached this conclusion for the same ref and protects self with
    -- the identical `Set.insert (ucAgentId udpCfg)`, and its comment says why in
    -- as many words: "losing self's anim state on a transient miss would T-pose
    -- the user's own avatar." The TP path was the one writer that had not been
    -- given that treatment.
    --
    -- WHAT SURVIVING BUYS, MECHANICALLY. 'apAsset' is a STRICT field holding the
    -- whole decoded 'AnimAsset', so a surviving 'asPlaying' keeps its animations
    -- alive by ordinary GC reachability and the retire below cannot take them
    -- (it filters 'acEntries', not the heap). Self therefore keeps ANIMATING
    -- across the entire gap with no lookup, no promotion and no network. When
    -- the destination's AvatarAnimation lands, 'updateSignaledAnims' does the
    -- rest: animations common to both regions stay playing (unmarkStopping
    -- cancels any ease-out), region-A-only animations ease out, region-B-only
    -- animations promote when their assets arrive. In the owner's session three
    -- of the four wanted UUIDs are common to both teleports (the standing set),
    -- so 'asPlaying' goes 4 -> 3, never 0.
    --
    -- AND IN THE DISJOINT CASE IT STILL HOLDS. If the destination signaled a
    -- COMPLETELY different set, every surviving animation would be marked
    -- stopping at once — which is exactly the state the 2026-08-06 latch fix's
    -- freeze guard was built for: `allStopping && hasPending` at
    -- OpenGirl.hs:13382 freezes the tick and holds the last pose until a
    -- replacement promotes. That guard is UNREACHABLE when 'asPlaying' is empty
    -- (`allStopping` requires `not (Map.null playing)`), which is precisely why
    -- the wipe defeated it. Keeping self is what puts the case back inside the
    -- guard's domain.
    --
    -- COST. Self's ~5 playing animations stay pinned across the hop (~40-160 KB
    -- each). That is one avatar's worth of the same pinning the departure prune
    -- already grants self permanently inside a region, and it is three orders
    -- below the cross-region ratchet the 2026-07-28 retire was written to stop
    -- (which was the whole cache, every region, for the process lifetime).
    do let selfAv  = ucAgentId (tcUdpCfg ctx)
           selfSet = if animKeepSelfEnabled then Set.singleton selfAv else Set.empty
       -- Sweep batch 2: ONE CAS for the read and the write. The old readIORef / writeIORef $! pair lost any
       -- AvatarAnimation the UDP writer published between them (self's included). preMap / keptMap are the
       -- values the CAS that won saw and stored, so the log lines below print what really happened.
       (preMap, keptMap) <- atomicModifyIORefForced (tcAvatarAnimStateRef ctx) $ \pm ->
         let km = Map.restrictKeys pm selfSet in (km, (pm, km))
       modifyIORef' (tcAnimatedAvatarSetRef ctx) (`Set.intersection` selfSet)
       -- Animesh senders (lane-PET-B H2): the old region's sender -> owner registry goes in the
       -- same breath. Owners were already dropped above (only self is kept). Yeuph's own worn
       -- pet is NOT carried (PETB-STEP1 R3, accepted as a listed risk by Envy [dfb5ba]).
       AA.objAnimWipe
       -- Publish what the wipe left self with, so the ARRIVAL readout can say
       -- "carried across the teleport" as a fact rather than as an inference
       -- from "self is animating". 0 here (the opt-out path) is what the
       -- pre-fix build would have published.
       animCarryMark (selfPlayingN keptMap selfAv)
       putStrLn $ "[RESTART] TP anim-state wipe: dropped "
               ++ show (Map.size preMap - Map.size keptMap)
               ++ " old-region avatars, self "
               ++ (if not animKeepSelfEnabled
                     then "DROPPED (OPENGIRL_ANIM_KEEPSELF=0 -- pre-fix behaviour)"
                     else if Map.member selfAv keptMap
                       then "KEPT (playing=" ++ show (selfPlayingN keptMap selfAv) ++ ")"
                       else "absent (nothing to keep)")
       hFlush stdout
    writeIORef (tcAvatarDistortionsRef ctx) Map.empty
    -- ★ ANIMATION-ASSET RETIRE (2026-07-28) — the TP-surviving half of the
    -- Haskell live-heap ratchet.
    --
    -- WHAT WAS WRONG. Until this commit the decoded-animation cache was cleared
    -- by NOTHING. This module did not import "Viewer.AnimationCache"; there was
    -- no clearAnimationCache; a repo-wide grep for @acEntries@ outside its own
    -- module returned zero hits. So the map accumulated every distinct animation
    -- from every region visited, for the entire process lifetime, ratcheting
    -- straight through a ~120-teleport circuit. Its own cap comment (raised
    -- 512 -> 8192 on 2026-06-19) says the cap exists to "bound CROSS-REGION
    -- session accumulation" — but the cap has fired ZERO times in every captured
    -- viewer stdout, so in practice the container was in monotone fill for the
    -- whole of every window that produced the ratchet, and the only bound that
    -- ever applied was 8192 x 40-160 KB = 0.33-1.3 GB of ceiling nobody reached.
    --
    -- WHY RETIRING THE WHOLE DECODED SET IS RIGHT, NOT JUST CHEAP. Entries are
    -- content-addressed by animation-asset UUID and are region-independent, so
    -- "keep the destination's set" is not expressible here — we do not know the
    -- destination's set until its avatars arrive and signal. What we DO know:
    --
    --  (a) The line above this one wipes avatarAnimStateRef, and the line below
    --      wipes animatedAvatarSetRef. Every avatar in the destination therefore
    --      re-signals from empty and re-promotes from scratch REGARDLESS of what
    --      this cache holds. The cache's cross-region value is confined to the
    --      anims SHARED between source and destination — which is exactly the
    --      set that gets re-requested within seconds of arrival anyway, so the
    --      cost is a re-fetch of a subset, not of the whole working set.
    --  (b) The most-shared animations are the ~129 built-in SL defaults (stand,
    --      walk, run, sit, typing, the stock AO set) and those do NOT go to the
    --      network at all: 'requestAnimation' tries @static_assets/<uuid>.animatn@
    --      on local disk FIRST and only falls back to the asset cap. The
    --      highest-frequency half of the working set therefore repopulates at
    --      disk-read speed with zero HTTP.
    --  (c) The remainder repopulates through the ordinary cold-miss fetch — the
    --      SAME path the FIFO cap's eviction has always depended on ("an evicted
    --      anim re-arrives via the normal cold-miss fetch (same HTTP) the next
    --      time it is requested"). It runs on forkIO workers behind the
    --      16-concurrent limit and the global HttpThrottle, never on the render
    --      thread.
    --
    -- This is NOT the 2026-06-19 thrash regime that forced 512 -> 8192. That was
    -- evict-then-immediately-re-decode INSIDE one region, a livelock driven by a
    -- cap below the region's working set (365 cap-evictions in a single cold
    -- load). A retire cannot livelock: it happens once per teleport, and every
    -- fill after it is a first-time fill for the new region.
    --
    -- SAFETY. Nothing is freed — these are GC-managed Haskell values, so this
    -- drops references, not memory. An asset still reachable from a live
    -- avatar's asPlaying keeps animating correctly; it simply stops being
    -- reachable from here. In-flight ACEDownloading and retry-budget ACEFailed
    -- entries are deliberately PRESERVED (see 'retireAnimCacheAssets').
    do (preN, preR, preK) <- retireAnimCacheAssets (tcAnimCache ctx)
       putStrLn $ "[ANIM] TP retire: dropped " ++ show preR
               ++ " decoded anims (" ++ show (preK `div` 1000) ++ "k keyframes, "
               ++ show (preN - preR) ++ " in-flight/failed kept)"
       hFlush stdout
    -- OPENGIRL_GPU_SKIN_SPLIT (2026-06-13 stranded-clear fix): FREE the off-heap
    -- per-avatar rest-pose palettes (restW) + world-matrix buffers. Their only
    -- other free path is the appearance-invalidation queue, which a cross-region
    -- TP never triggers for old-region avatars → they leaked every hop (a TP-chain
    -- memory-creep contributor, task #20). handlePendingTeleport runs on the render
    -- thread, so freeing palette Ptrs directly here is safe (the render-thread-only
    -- palette-free rule). Self-avatar re-registers post-TP → re-allocated. invBind
    -- (meshInvBindRef) is mesh-keyed/reusable across regions → intentionally kept.
    -- ★ HEAP-CORRUPTION FIX (2026-07-15): the immediate `mapM_ free` here was a
    -- USE-AFTER-FREE under engthr depth-2 — an in-flight async EngineFrameJob (submitted
    -- pre-TP) still deep-copies from these worldMatsBuf/restW Ptrs (vk_engine.cpp:4867/4872,
    -- gather map + per-job job.palGatherSrc copies) AFTER the render thread frees them here,
    -- before the engine refs are cleared (rendererPaletteClear @:379). Under cold-load GHC
    -- re-allocates the freed page as a fresh RotKey/Quaternion during anim re-decode → the
    -- engine's copy corrupts it → the GC faults walking it (the TestVenue cold-load crash;
    -- symbolized to AnimDecode.evalRotation + the GC-mark thread). The 2026-06-13 "safe on
    -- render thread" note predates engthr's async jobs. LEAK them for now — like invBind
    -- (kept at :304) and exactly as OpenGirl.hs:7802-7814 documents — to close the UAF; the
    -- #20 TP-chain leak returns until a FIF-deferred free lands. Crash >> leak.
    writeIORef (tcAvatarRestWPaletteRef ctx) Map.empty
    writeIORef (tcAvatarWorldMatsBufRef ctx) Map.empty
    writeIORef (tcDrawCacheCountRef ctx) 0
    writeIORef (tcDrawCacheSkinnedRef ctx) 0
    invalidateDrawCacheBuilt   -- the counts are zeroed as an invalidation: the gates read this flag
    writeIORef (tcDrawCacheVisFPRef ctx) 0
    writeIORef (tcDrawCacheGenRef ctx) (maxBound :: Word64)
    writeIORef (tcResolvedCacheFPRef ctx) 0
    writeIORef (tcResolvedCacheDataRef ctx) ([], [])
    -- Scene double-buffer: drop the in-flight + published lag-1 bundle and bump
    -- the epoch, so a worker output computed from pre-TP data is ignored when it
    -- lands (guards against a stale old-region bundle surviving the TP).
    SDB.resolveWorkerClear (tcResolveWorker ctx)
    writeIORef (tcFrameAvatarCtxRef ctx) Map.empty  -- Stage B: drop cached worldMatsBuf Ptrs
    writeIORef (tcFrameAnimCacheRef ctx) Map.empty
    writeIORef (tcHudCacheCountRef ctx) 0
    writeIORef (tcHudCacheGenRef ctx) (maxBound :: Word64)
    -- Session-17 Option E: MaterialHandle cache clears now drain via
    -- queueMatCacheDestroy → engine queue → render-thread FIF-deferred free.
    -- Non-MaterialHandle caches (hudTex, vol) still use plain writeIORef.
    queueMatCacheDestroy (tcHudMatCacheRef ctx)
    writeIORef (tcHudTexCacheRef ctx) Map.empty
    _ <- clearTextureCache (tcTexCache ctx)
    -- GPU textures + draw_builder caches are now cleared inside
    -- teleportClearEngineState (C++).  The old restriction against
    -- rendererTextureClearAll no longer applies because the draw_builder
    -- g_textureCache/g_materialCache are also flushed in the same call,
    -- preventing stale handle references.
    queueMatCacheDestroy (tcMatCacheRef ctx)
    queueMatCacheDestroy (tcUuidMatCacheRef ctx)
    queueMatCacheDestroy (tcUvMatCacheRef ctx)
    -- Ship-of-Theseus item 6B: do NOT wipe the prim VOLUME cache on TP. It is
    -- content-addressed by CVolumeParams (the prim SHAPE) and region-independent
    -- (generateVolume is a pure function of the shape), exactly like the mesh cache
    -- (preserved across TP — UUID content-addressed) and SculptCache (never wiped).
    -- Retaining it mirrors the engine's now-retained g_volRegistry (6B) so the two
    -- stay in lock-step: a wipe-then-regenerate minted NEW buffers for an unchanged
    -- shape-key while the engine kept the OLD (valid, identical-geometry, never-freed)
    -- handle — a needless buffer churn + a feed desync (handleDiff). Keeping both
    -- sides retained eliminates the regeneration entirely (TP-back reuses the cache).
    -- (The buffers were never freed here anyway — this was a plain Map.empty, not a
    -- queueMatCacheDestroy — so retaining adds no GPU memory; it leaks LESS.)
    queueMatCacheDestroy (tcMeshLashMatRef ctx)
    -- Force asset UUID recollection on next frame (sentinel frame -99 ensures staleness)
    writeIORef (tcCollectCacheRef ctx) ((-99), 0, Set.empty, Set.empty, Set.empty, [], [], Set.empty)
    writeIORef (tcMyAvatarLocalIDRef ctx) 0
    -- Reset avatar prediction from TP destination coords (option c).
    -- If destination was stored at request time, use it as initial prediction.
    -- Otherwise fall back to (0,0,0) — loading screen covers the gap.
    mDestPos <- readIORef (tcTpDestPosRef ctx)
    let resetPos = case mDestPos of
          Just pos -> pos
          Nothing  -> (0, 0, 0)
    writeIORef (tcPredInitRef ctx) False
    writeIORef (tcPredictedPosRef ctx) resetPos
    writeIORef (tcLastServerPosRef ctx) resetPos
    writeIORef (tcTpDestPosRef ctx) Nothing  -- consumed
    putStrLn $ "[TP] Prediction reset to " ++ show resetPos
    hFlush stdout
    -- Scene graph palette + generation state — was missing from C++ TP rewrite.
    -- Without this, PaletteManager accumulates across TPs (159 joints × palettes
    -- from all previous sims → SSBO overflow after ~20 TPs) and sgLastGenRef
    -- holds stale generation values.
    -- 2026-06-13 AutoTP dead-pid fix (the "split×TP mutation" that parked #18):
    -- SceneClear must happen IN THE SAME BREATH as the palette clear — the
    -- interactive TP path got this in 065db40e but the C++ path kept the hole:
    -- retained skinned records survived rendererPaletteClear and committed with
    -- dead pids ([SkinFlap] photographed it: palMgr=0, pidDead=38, 3000 frames
    -- with zero re-registrations because the surviving avatar-pid map made
    -- every dispatch HIT a dead pid instead of re-registering). Clear the
    -- records, the pid map, and the 2C-v2 carry-state together.
    rendererSceneClear
    rendererPaletteClear  -- Free C++ palette memory (safe: we're on render thread)
    writeIORef (tcAvatarRootLiftRef ctx) Map.empty  -- the call above also empties the appearance slots
    writeIORef (tcSgPaletteIdCacheRef ctx) Map.empty
    writeIORef (tcSgAvatarPidRef ctx) Map.empty
    writeIORef (tcSgLastGenRef ctx) 0
    writeIORef (tcSgPopulatedRef ctx) False
    writeIORef (tcLastVisibleLIDsRef ctx) IntSet.empty
    -- SLICE 3 GAP-3 parity (BLOCKER-1 fix): this is the LIVE cross-region TP
    -- reset path. The Haskell prev-frame set is emptied directly above; mirror
    -- it to the ENGINE-owned prev-frame set (g_lastVisible) in the SAME breath so
    -- after a real TP the engine does NOT keep the OLD region's lids while Haskell
    -- is empty (that asymmetry departed-storms / pops-off the whole old region on
    -- frame 1 of the new region). The prior slice-3 placement at OpenGirl.hs:5195
    -- sat under `when shouldClearPalettes` (tpClearPalettesRef) which is DEAD on
    -- this C++ TP path — it never fired. Called UNCONDITIONALLY: the FFI is just
    -- `g_lastVisible.clear()`, a cheap no-op when the cull feature is off.
    sceneCullResetLastVisible
    writeIORef (tcVolPendingRef ctx) IntSet.empty
    writeIORef (tcReadyCarryRef ctx) IntSet.empty  -- [OFFDUE-CARRY] per-region part LIDs
    -- Dirty-set Stage 4 (eviction delta): drop the engine warm-release accumulator
    -- (the old region's evicts are irrelevant to the new region) + clear the useLOD
    -- prev-map so frame 1 of the new region sees no spurious band-crossing flips.
    resetBufferSwapped
    writeIORef (tcUseLODPrevRef ctx) IntMap.empty
    writeIORef (tcTpClearPalettesRef ctx) False
    writeIORef (tcTpClearGpuCachesRef ctx) False
    writeIORef (tcTpTexSkipRef ctx) 0  -- was 60; textures now processed during loading screen
    writeIORef (tcTpDiagCountdownRef ctx) 1800  -- 30s at 60fps (draw suppression + diagnostics)
    -- [TP-NUDGE] reset nudge state at TP-START so a burst in-flight from the
    -- prior TP cannot carry stale active/cycle/start state into the new region
    -- (pairs with the ucNudgeYaw clear in resetForTeleport). The post-TP driver
    -- re-inits these at +1.0s; this just guarantees a clean slate until then.
    writeIORef (tcTpNudgeActiveRef ctx) False
    writeIORef (tcTpNudgeStartRef ctx) Nothing
    writeIORef (tcTpNudgeCyclesRef ctx) 0
    -- Audio cooldown removed — worker is a separate process, no crash risk.
    -- Music restarts as soon as new parcel sends its URL.

    -- Single GC pass to collect dead closures from cleared Maps.
    -- The old code did two passes, but one suffices — finalizers aren't
    -- involved (palette Ptrs are raw, not ForeignPtr).
    performMajorGC
    -- The ONLY guaranteed-fresh reading on the TP path: 'gcdetails_*' is a
    -- snapshot of the last completed collection, and one just completed. Every
    -- other [TP-HEAP] phase may be repeating an older GC's numbers.
    tpHeapLine "2gc"
    tcSplashProgress ctx tpSplashCachesCleared
