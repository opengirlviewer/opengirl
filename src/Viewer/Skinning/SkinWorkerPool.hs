{-# LANGUAGE BangPatterns #-}
-- | Viewer.Skinning.SkinWorkerPool
--
-- Render-path de-thread ARC — Brick 0 (infra, inert) + the Phase-B worker
-- entry point consumed by Brick 1.
--
-- == What this module is
--
-- A fixed, persistent Haskell worker pool that the render thread drives with
-- a strict drain → dispatch → join-within-the-frame helper. The pool exists
-- to offload the per-avatar skinning world-matrix solve
-- ('PaletteEngine.computeAndPokeWorldMatrices' /
-- 'computeDistortedRestDirect') off the render-critical path. The pool is
-- INERT on its own (Brick 0): allocating it and warming the CAFs changes
-- nothing until the palette pre-pass actually dispatches jobs (Brick 1).
--
-- == The AV-safe threading boundary (CLAUDE.md + _RENDER_DETHREAD_SCOPE §1)
--
-- A worker thread may ONLY read data the render thread already evaluated to
-- the depth the worker touches. The render thread does the forcing; the
-- worker does the math. Concretely, a 'SkinJob' carries ONLY:
--
--   * strict primitives (Bool / Int) and off-heap @Ptr Float@ buffers
--     (the avatar's world-mats buffer, allocated render-side), and
--   * the solve inputs — 'AvatarDistortions', @V.Vector JointPose@,
--     @Map.Map Int (V3 Float)@ — which the render thread MUST have
--     @deepseq@'d to /NF/ (spine AND elements) before constructing the job
--     (Blocker A). A spine-strict boxed Vector/Map still holds lazy element
--     thunks; a worker forcing those is the cross-HEC force the @-xn@
--     optimistic-blackholing AV rule forbids.
--
-- A worker NEVER: forces a lazy @SceneObject@ collection field, runs scene
-- resolution, or touches GPU/handle/FFI/log/IORef/cache state. It writes
-- ONLY into the job's own output buffer (a per-avatar buffer not shared with
-- any concurrent job) using ITS OWN pool-slot scratch (Blocker C — the
-- scratch is per-worker and pool-lifetime, NOT per-job and NOT shared).
--
-- == Per-worker scratch (Blocker C)
--
-- 'PaletteEngineCtx' owns a single 'peWmScratchPos'/'peWmScratchRot' pair
-- reused by every synchronous solve. Off-thread, concurrent solves sharing
-- one scratch silently corrupt the skin. This pool gives EACH worker its own
-- pool-lifetime off-heap scratch ('ScratchSlot'), covering all three solve
-- entry points (animated / distorted-rest / plain-rest).
--
-- == CAF warm-up (Blocker D)
--
-- 'warmSkinCAFs' force-evaluates 'defaultSkeleton' / 'cvBaseScales' /
-- 'defaultRestWorldMatrices' to NF on the render thread BEFORE the first
-- dispatch, so N workers never race to force the same skeleton/rest CAF on
-- frame 1.
--
-- == INLINE discipline (CLAUDE.md)
--
-- Exported functions carry @{-# INLINE #-}@ except the worker loop itself
-- ('skinWorker'), which is a self-recursive 'forever' loop GHC cannot inline
-- — and is module-internal, never part of the TP-sensitive exported surface
-- (mirrors 'meshLodWorker' in @Viewer.MeshCache@).
--
-- No new lazy @SceneObject@ ever enters worker scope. No @forkIO@ is used
-- for scene resolution.
module Viewer.Skinning.SkinWorkerPool
  ( SkinWorkerPool
  , ScratchSlot(..)
  , SkinJob(..)
  , SkinKind(..)
  , newSkinWorkerPool
  , warmSkinCAFs
  , skinPoolWorkers
  , forceJobInputs
  , forceJobInputsMemo
  , runSkinJobs
  , solveWorldMatsInto
  ) where

import Foreign (Ptr, mallocBytes, sizeOf)
import Data.IORef
import Control.Monad (forM, forM_, replicateM, when)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
  ( MVar, newEmptyMVar, takeMVar, putMVar )
import Control.Exception (SomeException, try, evaluate)
import Linear (V3(..), V4(..), M44, Quaternion(..))
import qualified Data.Vector as V
import qualified Data.Map.Strict as Map
import GHC.Conc (getNumCapabilities)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem.StableName (StableName, makeStableName, eqStableName)
import GHC.Exts.Heap (getClosureData, GenClosure(..))
import LLCommon.UUID (LLUUID)

import qualified Viewer.PoolSizing as PS   -- C3: the ONE sizing authority
import Viewer.AnimationState
  ( JointPose(..), resolveJointPosesTPose, animPoseFastEnabled, defaultJointPose )
import Viewer.VisualParams (AvatarDistortions(..), emptyDistortions)
import Viewer.Skeleton (JointDef(..), defaultSkeleton, defaultRestWorldMatrices, defaultRestWorldMatricesCvScaled, cvBaseScales, skeletonBoneCount)
import Viewer.Skinning.PaletteEngine
  ( computeAndPokeWorldMatrices, computeDistortedRestDirect, pokeWorldMats )

-- ----------------------------------------------------------------------------
-- Per-worker, pool-lifetime off-heap scratch (Blocker C)
-- ----------------------------------------------------------------------------

-- | One worker's private scratch buffers, reused for every job that worker
-- runs. NEVER shared between workers. Sized for the full skeleton, covering
-- all three solve entry points: the animated path needs both pos+rot
-- scratch; the distorted-rest path needs pos scratch; the plain-rest path
-- ('pokeWorldMats') needs no scratch at all.
data ScratchSlot = ScratchSlot
  { ssPos :: !(Ptr Float)   -- ^ per-joint worldPos scratch (numBones × 3)
  , ssRot :: !(Ptr Float)   -- ^ per-joint worldRot scratch (numBones × 4)
  }

-- ----------------------------------------------------------------------------
-- Job description (strict, NF-forced render-side; NO SceneObject, NO lazy field)
-- ----------------------------------------------------------------------------

-- | Which solve a job runs. Mirrors the three pre-pass entry points.
data SkinKind
  = -- | Animated solve: 'computeAndPokeWorldMatrices'. Produces a
    -- "substantial pose" 'Bool' (any joint weight > 0.01).
    KAnimated
      !AvatarDistortions
      !(V.Vector JointPose)
      !(Map.Map Int (V3 Float))   -- ^ joint-position overrides
  | -- | Distorted rest solve: 'computeDistortedRestDirect'. substantial=False.
    KDistortedRest
      !AvatarDistortions
      !(Map.Map Int (V3 Float))
  | -- | Plain rest: poke 'defaultRestWorldMatricesCvScaled' (CV slots MUST
    -- carry their fitted-mesh base scales — unscaled rest = giant CV-rigged
    -- vertices). No scratch, substantial=False.
    KPlainRest

-- | A unit of work handed to a worker. The output 'sjBuf' is the avatar's
-- render-thread-allocated world-mats buffer; no two concurrently-dispatched
-- jobs ever share a 'sjBuf' (the pre-pass dispatches one job per avatar and
-- 'getOrAllocWorldMatsBuf' returns a distinct buffer per avatar UUID).
-- 'sjSubstantialRef' is the job's PRIVATE result cell — the worker writes the
-- substantial flag, the render thread reads it AFTER join.
data SkinJob = SkinJob
  { sjBuf            :: !(Ptr Float)    -- ^ output: numBones × 16 floats, render-owned
  , sjKind           :: !SkinKind
  , sjSubstantialRef :: !(IORef Bool)   -- ^ worker-write / render-read result cell
  }

-- ----------------------------------------------------------------------------
-- The pool
-- ----------------------------------------------------------------------------

-- | A persistent pool of @N@ workers, each parked on its own request MVar.
-- The render thread fills the request MVars (dispatch), runs one job inline
-- on its own thread, then waits on the done MVars (join). All within one
-- frame.
data SkinWorkerPool = SkinWorkerPool
  { swpReq    :: ![MVar (SkinJob, ScratchSlot)]  -- ^ render → worker (one per worker)
  , swpDone   :: ![MVar ()]                      -- ^ worker → render (one per worker)
  , swpScratch:: ![ScratchSlot]                  -- ^ per-worker scratch (pool-lifetime)
  , swpN      :: !Int                            -- ^ worker count
  }

-- | Workers in the pool (cores − reserved). Exposed for diagnostics.
{-# INLINE skinPoolWorkers #-}
skinPoolWorkers :: SkinWorkerPool -> Int
skinPoolWorkers = swpN

-- | Allocate one worker scratch slot (pos + rot, full skeleton).
{-# INLINE newScratchSlot #-}
newScratchSlot :: IO ScratchSlot
newScratchSlot = do
  let !nb = skeletonBoneCount
      !posSz = nb * 3 * sizeOf (undefined :: Float)
      !rotSz = nb * 4 * sizeOf (undefined :: Float)
  p <- mallocBytes posSz
  r <- mallocBytes rotSz
  pure (ScratchSlot p r)

-- | Construct the worker pool. Size = @max 1 (cores − reserved)@ where
-- reserved covers the render/UDP/GC threads (3). The pool is INERT until
-- 'runSkinJobs' dispatches — Brick 0 only allocates threads + scratch + MVars.
-- Each worker is a 'forever' loop parked on its request MVar (zero CPU idle).
{-# INLINE newSkinWorkerPool #-}
newSkinWorkerPool :: IO SkinWorkerPool
newSkinWorkerPool = do
  -- RC3 (2026-07-06, _PALETTE_DEFORCE_DESIGN): force the shared 'defaultJointPose'
  -- CAF to NF HERE, before any worker is forkIO'd, so the first-frame N-worker
  -- force-race on it stays closed even under a future eager-pool / init reorder.
  -- 'defaultJointPose' fills every UNWRITTEN pose slot (AnimationState.hs:199,248);
  -- with the Stage-2 de-force armed, 'warmSkinCAFs'/'forcePoses' no longer re-force
  -- it every frame, so THIS pool-construction force becomes the load-bearing closer
  -- of that CAF race. Must precede the forkIO loop below (it does).
  forcePoses (V.singleton defaultJointPose)
  -- C3 2026-08-13: sized by the ONE authority (Viewer.PoolSizing / engine
  -- job_system.cpp). Pre-C3 this was `max 1 (getNumCapabilities - 3)` computed here,
  -- which is what silently took this pool from 9 workers to 3 when -N12 became -N6:
  -- the pool tracked a capability count it did not choose and nobody re-read the
  -- consequence. The authority reproduces `max 1 (caps-3)` exactly, but off the
  -- capability count it DERIVED, so the two can no longer drift apart.
  caps <- getNumCapabilities
  let !nWant = PS.psSkinWorkers PS.poolSizing
      -- NEGCTL (diagnostic, default-off): build one worker short so
      -- [POOLSIZE-AUDIT-HS] MUST report a mismatch. A mismatches=0 on a production
      -- leg means nothing unless this can make it non-zero.
      !n     = max 1 (if PS.psNegctl PS.poolSizing /= 0 then nWant - 1 else nWant)
  reqs    <- replicateM n newEmptyMVar
  dones   <- replicateM n newEmptyMVar
  scratch <- replicateM n newScratchSlot
  -- Spawn one persistent worker per (req,done,scratch) triple.
  forM_ (zip3 reqs dones scratch) $ \(req, done, _slot) ->
    forkIO (skinWorker req done)
  -- Report what was CONSTRUCTED, not what was intended (request-vs-outcome).
  PS.reportSkinActual n
  putStrLn $ "[SKINPOOL] workers=" ++ show n ++ " (intent=" ++ show nWant
          ++ ", caps=" ++ show caps ++ ")"
  pure SkinWorkerPool
    { swpReq = reqs, swpDone = dones, swpScratch = scratch, swpN = n }

-- | A persistent worker. Parks on its request MVar; on a request, runs the
-- solve into the job's buffer using the SCRATCH CARRIED IN THE REQUEST (its
-- own pool-slot), then signals done. A per-iteration exception guard keeps
-- the pool at full strength for the whole session (an unexpected throw must
-- never kill a worker — it still signals done so the render-thread join does
-- not hang). No FFI / log / IORef-shared / GPU work; the only IORef written
-- is the job's PRIVATE substantial cell inside 'solveWorldMatsInto'.
--
-- NOT inlined: self-recursive loop, module-internal (mirrors 'meshLodWorker').
skinWorker :: MVar (SkinJob, ScratchSlot) -> MVar () -> IO ()
skinWorker req done = go
 where
  go = do
    (job, slot) <- takeMVar req
    _ <- (try (solveWorldMatsInto slot job) :: IO (Either SomeException ()))
    putMVar done ()
    go

-- ----------------------------------------------------------------------------
-- CAF warm-up (Blocker D)
-- ----------------------------------------------------------------------------

-- | Force the skeleton / rest CAFs to NF on the render thread before the
-- first worker dispatch, so N workers never race the first force under @-xn@.
-- Idempotent and cheap after first call (CAFs stay forced).
--
-- TWO parts (both render-thread, both pre-dispatch):
--
--   1. Force the DATA CAFs to NF WITHOUT depending on @linear@'s / 'JointDef''s
--      NFData — walking the concrete shapes explicitly down to their strict
--      'Float' / 'Int' fields ('jdParent'/'jdRestPos', 'cvBaseScales' elements,
--      'defaultRestWorldMatrices' matrices).
--
--   2. FIX A (the @-xn@ first-force race kill): run ONE real solve of EACH of
--      the three 'SkinKind's into a THROWAWAY buffer + scratch. A real solve
--      forces every COMPUTATION-INTERNAL CAF/thunk inside
--      'computeAndPokeWorldMatrices' / 'computeDistortedRestDirect' /
--      'pokeWorldMats' that the workers will later hit — so no worker is ever
--      the FIRST to force them under optimistic blackholing. Step 1 alone only
--      warms the DATA CAFs, NOT the solve-internal ones; concurrent first-force
--      of a solve-internal thunk by N workers at a dense crowd is the confirmed
--      garbage-producing race (one corrupted world matrix → one stretched black
--      triangle). The 'KAnimated' warm uses 'resolveJointPosesTPose' (a valid,
--      NON-EMPTY full-skeleton t-pose of length 'skeletonBoneCount', from
--      "Viewer.AnimationState") so the animated branch is genuinely exercised
--      rather than taking the degenerate empty-pose path. Each solve is wrapped
--      defensively in 'try'; the throwaway buffers are one-time setup leaks.
{-# INLINE warmSkinCAFs #-}
warmSkinCAFs :: IO ()
warmSkinCAFs = do
  -- (1) Data CAFs.
  V.mapM_ forceJointDef defaultSkeleton
  V.mapM_ forceV3       cvBaseScales
  V.mapM_ forceM44      defaultRestWorldMatrices
  V.mapM_ forceM44      defaultRestWorldMatricesCvScaled
  -- (2) Solve-internal CAFs: run one real solve of EACH SkinKind on the render
  -- thread. Throwaway buffer (boneCount × 16) + scratch (pos boneCount × 3, rot
  -- boneCount × 4) — sized identically to the real per-avatar buffers/scratch.
  let !nb     = skeletonBoneCount
      !fSz    = sizeOf (undefined :: Float)
      !outSz  = nb * 16 * fSz
      !posSz  = nb * 3  * fSz
      !rotSz  = nb * 4  * fSz
  warmBuf <- mallocBytes outSz
  warmPos <- mallocBytes posSz
  warmRot <- mallocBytes rotSz
  warmRef <- newIORef False
  let !slot = ScratchSlot warmPos warmRot
      warm1 kind =
        (try (solveWorldMatsInto slot (SkinJob warmBuf kind warmRef))
          :: IO (Either SomeException ())) >> pure ()
  -- A real, valid t-pose for the animated branch: full-skeleton, non-empty.
  tpose <- evaluate resolveJointPosesTPose
  warm1 KPlainRest
  warm1 (KDistortedRest emptyDistortions Map.empty)
  warm1 (KAnimated emptyDistortions tpose Map.empty)

-- | Force one 'JointDef' to NF (name spine + parent + rest position).
{-# INLINE forceJointDef #-}
forceJointDef :: JointDef -> IO ()
forceJointDef (JointDef nm !_p rp) = do
  forceStr nm
  forceV3 rp
  where
    forceStr s = case s of { [] -> pure (); (c:cs) -> c `seq` forceStr cs }

-- | Force a row-major 'M44 Float' to NF (all 16 strict floats).
{-# INLINE forceM44 #-}
forceM44 :: M44 Float -> IO ()
forceM44 (V4 (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)
             (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)) = pure ()

-- ----------------------------------------------------------------------------
-- Phase A helper: deepseq the job inputs to NF render-side (Blocker A)
-- ----------------------------------------------------------------------------

-- | Force the lazy ELEMENTS of a job's solve inputs to NF on the RENDER
-- thread, before the job crosses to a worker. @V.Vector JointPose@,
-- @Map Int (V3 Float)@ and 'AvatarDistortions''s vectors are spine-strict but
-- element-LAZY; a worker forcing an element thunk is the cross-HEC force the
-- AV rule forbids. We force without depending on @linear@'s NFData instances
-- by walking the concrete @V3 Float@ / @Quaternion Float@ / @Maybe (V3 Float)@
-- shapes explicitly down to their strict 'Float' fields.
--
-- Returns its argument so it can be used as @forceJobInputs k `seq`@ at a
-- bang-pattern bind. The forcing itself is what matters (the @evaluate@ chain
-- below drives it on the render thread).
{-# INLINE forceJobInputs #-}
forceJobInputs :: SkinKind -> IO ()
forceJobInputs k = case k of
  KAnimated dist poses ovr -> do
    forceDistortions dist
    forcePoses poses
    forceOverrides ovr
  KDistortedRest dist ovr -> do
    forceDistortions dist
    forceOverrides ovr
  KPlainRest -> pure ()

-- ----------------------------------------------------------------------------
-- Distortion NF-force memo (palette reduction, 2026-07-05)
-- ----------------------------------------------------------------------------

-- | 'AvatarDistortions' is rebuilt as a WHOLE fresh value only on an appearance
-- update (CallbackWiring's @Map.insert@); between updates every recompute frame
-- re-walks the SAME already-NF heap object (2×159 'V3's) for nothing. Memo the
-- last-forced object per avatar by 'StableName': equal names ⇒ same object ⇒
-- its elements were already forced to NF on the render thread on a prior frame
-- (forced elements stay forced) ⇒ the skip preserves the Blocker-A guarantee.
-- Unequal or unseen ⇒ force (conservative both directions). The 'SkinKind'
-- field is strict, so the name is taken on the evaluated constructor, never a
-- thunk. Map is bounded by distinct avatars seen (StableNames don't retain the
-- distortions themselves); leak-don't-free class, no prune needed.
-- Opt-out OPENGIRL_SKIN_DIST_MEMO=0 restores the unconditional walk
-- (byte-identical solve inputs either way — only the redundant re-force skips).
{-# NOINLINE skinDistMemoEnabled #-}
skinDistMemoEnabled :: Bool
skinDistMemoEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SKIN_DIST_MEMO"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

{-# NOINLINE skinDistMemoRef #-}
skinDistMemoRef :: IORef (Map.Map LLUUID (StableName AvatarDistortions))
skinDistMemoRef = unsafePerformIO (newIORef Map.empty)

-- ----------------------------------------------------------------------------
-- Stage 2 (2026-07-06, _PALETTE_DEFORCE_DESIGN): poses / overrides DE-FORCE.
-- ----------------------------------------------------------------------------

-- | De-force kill-switch. When ON, the redundant render-side NF re-walk of the
-- NF-by-construction poses (Fast arm only, via C1) and overrides is skipped in
-- 'forceJobInputsMemo'.
--
-- DEFAULT-ON opt-out (flipped 2026-07-07 ~00:07Z, yeuph-delegated decision on
-- construction-proof + evidence — his stated alternative to the RC4 2h soak):
-- canary walked ~385k cumulative jobs across 6 runs with thunks=0 (incl. 64.7k
-- jobs dfsoak5 same night); C1 made the fill sites NF-by-construction; the AVs
-- that truncated the soaks are the two PRE-EXISTING lineages (arena 0x7ffX +
-- near-NULL write), both also firing on de-force-OFF arms (pgf1 2026-07-06) —
-- de-force's own failure signature (a thunk reaching a worker) never fired.
-- OPENGIRL_SKIN_DEFORCE=0 restores the full-force behaviour (the bisect lever).
{-# NOINLINE skinDeforceEnabled #-}
skinDeforceEnabled :: Bool
skinDeforceEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SKIN_DEFORCE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON (flip 2026-07-07)

-- | RC2 heap canary arm/period. @OPENGIRL_SKIN_DEFORCE_CANARY=N@ (N>=1) scans the
-- WHOLE poses vector + each Just payload on every Nth recompute job via
-- 'getClosureData', asserting every closure is already a constructor (not a
-- thunk). @=1@ (the default when armed) scans EVERY job — the red-team rejected
-- sparse element sampling. @0@ / unset = disarmed. Render-thread only (forcing is
-- always safe there); on a thunk hit it prints and falls back to full 'forcePoses'.
{-# NOINLINE skinDeforceCanaryN #-}
skinDeforceCanaryN :: Int
skinDeforceCanaryN = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SKIN_DEFORCE_CANARY"
  pure $! case v of
    Just s -> case reads s of
                [(n, "")] | n >= 1 -> n
                _ | s `elem` ["true", "yes", "on"] -> 1
                  | otherwise                      -> 0
    Nothing -> 0

-- | Total jobs the canary has inspected (heartbeat every ~256).
{-# NOINLINE skinCanaryJobCountRef #-}
skinCanaryJobCountRef :: IORef Int
skinCanaryJobCountRef = unsafePerformIO (newIORef 0)

-- | Total thunk hits the canary has caught (should stay 0 across the soak).
{-# NOINLINE skinCanaryThunkCountRef #-}
skinCanaryThunkCountRef :: IORef Int
skinCanaryThunkCountRef = unsafePerformIO (newIORef 0)

-- | One-shot guard for the @[DEFORCE-CANARY] armed@ print.
{-# NOINLINE skinCanaryArmedPrintedRef #-}
skinCanaryArmedPrintedRef :: IORef Bool
skinCanaryArmedPrintedRef = unsafePerformIO (newIORef False)

-- | 'forceJobInputs' with the per-avatar distortion memo. Poses and overrides
-- are still forced unconditionally (poses are freshly built every recompute;
-- overrides are small).
{-# INLINE forceJobInputsMemo #-}
forceJobInputsMemo :: LLUUID -> SkinKind -> IO ()
forceJobInputsMemo avU k = case k of
  KAnimated dist poses ovr -> do
    forceDistortionsMemo avU dist                      -- UNCHANGED (belt; O(1) steady-state)
    -- RC2 canary (Stage 2 instrument, opt-in OPENGIRL_SKIN_DEFORCE_CANARY): classify
    -- the poses closures BEFORE any force; on a thunk hit it prints + fail-safe forces
    -- and returns True so the gate below doesn't double-force.
    canaryForced <- if skinDeforceCanaryN >= 1 then runPoseCanary poses else pure False
    -- Poses DE-FORCE: skip the redundant NF re-walk ONLY on the Fast arm AND with the
    -- kill-switch armed (OPENGIRL_SKIN_DEFORCE=1, HELD default-OFF). The Ref/opt-out
    -- arm has NO construction proof (V.generate lookup thunks) -> always full-force
    -- there. When de-force is off (default), poses are fully forced exactly as today.
    when ((not skinDeforceEnabled || not animPoseFastEnabled) && not canaryForced) $
      forcePoses poses
    -- Overrides: NF-by-construction from the producer (peAvatarJointOverridesRef);
    -- skip only when de-force is armed. RC-free — usually a Map.empty no-op.
    when (not skinDeforceEnabled) $ forceOverrides ovr
  KDistortedRest dist ovr -> do
    forceDistortionsMemo avU dist                      -- UNCHANGED
    when (not skinDeforceEnabled) $ forceOverrides ovr
  KPlainRest -> pure ()

-- ----------------------------------------------------------------------------
-- RC2 heap canary — the load-bearing Stage-2 instrument
-- ----------------------------------------------------------------------------

-- | Inspect the poses vector's closures (render-thread, pre-force) to assert C1
-- really made every element NF-by-construction. Runs only when armed
-- (OPENGIRL_SKIN_DEFORCE_CANARY=N). One-shot @armed@ print, heartbeat every ~256
-- jobs (positive proof it ran — cohort rule), whole-vector scan every Nth job,
-- and a fail-safe full 'forcePoses' on ANY thunk hit. Returns True iff it already
-- force-recovered poses (thunk hit) so the caller skips a redundant re-force.
runPoseCanary :: V.Vector JointPose -> IO Bool
runPoseCanary poses = do
  armedPrinted <- readIORef skinCanaryArmedPrintedRef
  when (not armedPrinted) $ do
    writeIORef skinCanaryArmedPrintedRef True
    putStrLn ("[DEFORCE-CANARY] armed N=" ++ show skinDeforceCanaryN
              ++ " deforce=" ++ show skinDeforceEnabled
              ++ " fast=" ++ show animPoseFastEnabled)
  jc <- atomicModifyIORef' skinCanaryJobCountRef (\n -> let n' = n + 1 in (n', n'))
  when (jc `mod` 256 == 0) $ do
    tk <- readIORef skinCanaryThunkCountRef
    putStrLn ("[DEFORCE-CANARY] jobs=" ++ show jc ++ " thunks=" ++ show tk)
  if jc `mod` skinDeforceCanaryN == 0
    then do
      thunks <- canaryScanPoses poses
      if thunks > 0
        then do
          modifyIORef' skinCanaryThunkCountRef (+ thunks)
          forcePoses poses   -- fail-safe: force render-side on any thunk hit
          pure True
        else pure False
    else pure False

-- | Walk the WHOLE poses vector; for each element assert its top-level closure is
-- a constructor, then (only if so) descend into its 'jpPosition' 'Just' payload.
-- Returns the number of thunks found (0 = clean). Uses 'V.indexM' to extract each
-- element WITHOUT forcing it (the indexing box is forced, the element is not), so
-- a surviving thunk is observed in its natural state.
canaryScanPoses :: V.Vector JointPose -> IO Int
canaryScanPoses poses = go 0 0
  where
    !n = V.length poses
    go !i !acc
      | i >= n    = pure acc
      | otherwise = do
          x  <- V.indexM poses i               -- extract element, NOT forced
          ce <- getClosureData x
          if closureIsThunk ce
            then do
              putStrLn ("[DEFORCE-CANARY] THUNK elem idx=" ++ show i
                        ++ " closure=" ++ closureTag ce)
              go (i + 1) (acc + 1)
            else do
              -- element is a constructor (WHNF); its strict jpPosition is Nothing
              -- or Just <payload>. Descend into the payload (the RC1 hole).
              hit <- case jpPosition x of
                       Nothing -> pure 0
                       Just p  -> do
                         cp <- getClosureData p  -- inspect payload, NOT forced
                         if closureIsThunk cp
                           then do
                             putStrLn ("[DEFORCE-CANARY] THUNK payload idx=" ++ show i
                                       ++ " closure=" ++ closureTag cp)
                             pure 1
                           else pure 0
              go (i + 1) (acc + hit)

-- | True iff the closure is unevaluated / under-evaluation (the exact states a
-- worker forcing it under -xn would race). Constructors/functions/PAPs are WHNF.
closureIsThunk :: GenClosure b -> Bool
closureIsThunk c = case c of
  ThunkClosure{}     -> True
  SelectorClosure{}  -> True
  APClosure{}        -> True
  APStackClosure{}   -> True
  BlackholeClosure{} -> True
  _                  -> False

-- | Short closure tag for the THUNK log line (avoids 'show'ing the whole closure).
closureTag :: GenClosure b -> String
closureTag c = case c of
  ThunkClosure{}     -> "Thunk"
  SelectorClosure{}  -> "Selector"
  APClosure{}        -> "AP"
  APStackClosure{}   -> "APStack"
  BlackholeClosure{} -> "Blackhole"
  ConstrClosure{}    -> "Constr"
  _                  -> "Other"

forceDistortionsMemo :: LLUUID -> AvatarDistortions -> IO ()
forceDistortionsMemo avU dist
  | not skinDistMemoEnabled = forceDistortions dist
  | otherwise = do
      sn <- makeStableName dist
      m  <- readIORef skinDistMemoRef
      case Map.lookup avU m of
        Just sn' | eqStableName sn sn' -> pure ()
        _ -> do
          forceDistortions dist
          modifyIORef' skinDistMemoRef (Map.insert avU sn)

-- | Force a 'V3 Float' to NF (its three strict 'Float' fields).
{-# INLINE forceV3 #-}
forceV3 :: V3 Float -> IO ()
forceV3 (V3 !_ !_ !_) = pure ()

-- | Force a 'Quaternion Float' to NF (scalar + vector parts).
{-# INLINE forceQuat #-}
forceQuat :: Quaternion Float -> IO ()
forceQuat (Quaternion !_ v) = forceV3 v

-- | Force every element of an 'AvatarDistortions' (both vectors, spine + elems; the two hover fields are strict).
{-# INLINE forceDistortions #-}
forceDistortions :: AvatarDistortions -> IO ()
forceDistortions (AvatarDistortions scales offsets _ _) = do
  V.mapM_ forceV3 scales
  V.mapM_ forceV3 offsets

-- | Force every 'JointPose' element of the pose vector to NF.
{-# INLINE forcePoses #-}
forcePoses :: V.Vector JointPose -> IO ()
forcePoses = V.mapM_ forceOnePose
  where
    forceOnePose (JointPose rot mpos !_prio !_w) = do
      forceQuat rot
      case mpos of
        Just p  -> forceV3 p
        Nothing -> pure ()

-- | Force every value of the joint-override map to NF (keys are strict 'Int').
{-# INLINE forceOverrides #-}
forceOverrides :: Map.Map Int (V3 Float) -> IO ()
forceOverrides = mapM_ forceV3 . Map.elems

-- ----------------------------------------------------------------------------
-- Phase B: the worker math (pure-over-NF, render-thread-allocated buffer)
-- ----------------------------------------------------------------------------

-- | Run one skinning solve into the job's output buffer using the worker's
-- own scratch slot. The ONLY thing this writes besides 'sjBuf' (+ its private
-- scratch) is the job's PRIVATE 'sjSubstantialRef' result cell. No FFI / log /
-- shared-IORef / GPU. Safe to run on any worker thread PROVIDED the render
-- thread already NF-forced the job inputs (Blocker A) — which the pre-pass
-- guarantees via 'forceJobInputs' before constructing the job.
{-# INLINE solveWorldMatsInto #-}
solveWorldMatsInto :: ScratchSlot -> SkinJob -> IO ()
solveWorldMatsInto (ScratchSlot posScr rotScr) (SkinJob buf kind substRef) =
  case kind of
    KAnimated dist poses ovr -> do
      !subst <- computeAndPokeWorldMatrices buf posScr rotScr dist poses ovr
      writeIORef substRef subst
    KDistortedRest dist ovr -> do
      computeDistortedRestDirect buf posScr dist ovr
      writeIORef substRef False
    KPlainRest -> do
      pokeWorldMats buf defaultRestWorldMatricesCvScaled
      writeIORef substRef False

-- ----------------------------------------------------------------------------
-- The drain → dispatch → join helper (render thread)
-- ----------------------------------------------------------------------------

-- | Dispatch a batch of jobs across the pool and JOIN within the frame.
-- Round-robins jobs onto workers (a worker can run several jobs serially if
-- there are more jobs than workers). The render thread blocks until every
-- dispatched job has completed, so on return every 'sjBuf' is written and
-- every 'sjSubstantialRef' is set — all subsequent reads happen-after the
-- join (single-threaded render thread). With zero jobs this is a no-op.
--
-- IMPORTANT (correctness): each worker runs its assigned jobs SEQUENTIALLY on
-- ITS OWN scratch slot, so two jobs sharing a scratch never run concurrently;
-- distinct workers have distinct scratch (Blocker C). No two concurrently
-- running jobs share an output buffer either (one job per avatar).
{-# INLINE runSkinJobs #-}
runSkinJobs :: SkinWorkerPool -> [SkinJob] -> IO ()
runSkinJobs _    []   = pure ()
runSkinJobs pool jobs = do
  let !n      = swpN pool
      reqs    = swpReq pool
      dones   = swpDone pool
      scratch = swpScratch pool
      -- Partition jobs round-robin into per-worker buckets (each ≤ n long).
      -- bucket i = jobs [i, i+n, i+2n, …]. Workers run their bucket SERIALLY on
      -- their OWN scratch slot (Blocker C — no two jobs on one slot concurrently).
      buckets = bucketize n jobs
      -- One (jobs, req, done, slot) tuple per worker; drop workers with no jobs.
      active  = [ t | t@(b,_,_,_) <- zip4 buckets reqs dones scratch, not (null b) ]
  -- Round-by-round dispatch: each round issues the head job of every still-busy
  -- worker (parallel ACROSS workers), then joins all of them, then recurses on
  -- the tails. Feeding one-job-then-join per worker keeps the single-scratch
  -- invariant; the round structure preserves cross-worker parallelism.
  goRound active
 where
  goRound act
    | null act  = pure ()
    | otherwise = do
        -- Issue this round's head job to each worker; carry the tails forward.
        rest <- forM act $ \(bucket, req, done, slot) ->
          case bucket of
            (j:tl) -> do putMVar req (j, slot)
                         pure (tl, req, done, slot)
            []     -> pure ([], req, done, slot)  -- unreachable (active is non-empty buckets)
        -- Join: wait the done for every worker issued this round.
        forM_ act $ \(_, _, done, _) -> takeMVar done
        -- Recurse on workers that still have jobs.
        goRound [ t | t@(b,_,_,_) <- rest, not (null b) ]

-- | Round-robin jobs into @n@ buckets (bucket @i@ gets jobs @i, i+n, …@).
{-# INLINE bucketize #-}
bucketize :: Int -> [a] -> [[a]]
bucketize n xs = [ everyNth n (drop i xs) | i <- [0 .. n-1] ]
  where everyNth k ys = case ys of
          []       -> []
          (y:rest) -> y : everyNth k (drop (k-1) rest)

-- | Local zip4 (avoid a Data.List import churn).
{-# INLINE zip4 #-}
zip4 :: [a] -> [b] -> [c] -> [d] -> [(a,b,c,d)]
zip4 (a:as) (b:bs) (c:cs) (d:ds) = (a,b,c,d) : zip4 as bs cs ds
zip4 _ _ _ _ = []
