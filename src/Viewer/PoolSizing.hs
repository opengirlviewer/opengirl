{-# LANGUAGE BangPatterns #-}

-- | C3 — THE POOL-SIZING AUTHORITY, Haskell side.
--
-- Rung C3 of @_RENDERTHREAD_CAMPAIGN_2026-08-12.md@. Before this, sixteen places in
-- this process chose a concurrency number and six of them independently re-derived the
-- same clamp shape. The RTS was a hardcoded @-N6@ against five native pools sized off
-- LOGICAL processors, and 'Viewer.MeshCache' budgeted @nproc-12@ against capabilities
-- the RTS would never hand it. @job_budget_publish()@ already /printed/ that
-- disagreement in every log; this module retires it.
--
-- This module owns NO derivation. The single derivation lives in @engine/job_system.cpp@
-- (@pool_sizing()@) and is forwarded here through @renderer_pool_sizing@ — deliberately,
-- and for the reason the fleet has banked twice: a second copy of a derivation is a
-- wrong-copy-at-birth waiting to drift, and the fix for one is "delete the copy and
-- import the original", never "keep them in sync".
--
-- == The RTS half
--
-- @opengirlH.cabal@ bakes @-N6@ into @-with-rtsopts@. C3 does __not__ edit that string:
--
--   * @-xn@ is INVIOLABLE (CLAUDE.md) and the safest way to not remove it is to not
--     touch the line it lives on;
--   * a @ghc-options@ edit is the banked build-lie — @cabal@ reports "Up to date" and
--     no-ops it even after both cache purges;
--   * @GHCRTS@ is not an alternative: @tools\/agent_leg_launch.ps1@ scrubs @GHCRTS@
--     before arming every leg, so a @GHCRTS@-based authority would be provably inert in
--     every measurement this project takes.
--
-- So @-N6@ stays as the /link-time bootstrap default/ and 'applyPoolSizing' overrides the
-- effective capability count IN PROCESS via 'setNumCapabilities', guarded by
-- @when (target \/= current)@. On a 6-physical-core box the target IS 6 and the call
-- never fires — which is exactly why 'OPENGIRL_POOLSIZE_FORCE_CAPS' exists (see below).
--
-- The mechanism was witnessed before the design was written, not assumed:
-- @_c3_setcaps_probe.hs@, compiled with this project's exact linked RTS string
-- (@-N6 -qn6 -A256m -xn -qg0 -T -kc3k@, verified present in the probe binary), moved
-- capabilities 6→2→4→6→8→12→16→2→6 with a @4×caps@ allocating fan-out plus
-- 'performGC' and two 'performMajorGC' at every step. Readback == request on all nine
-- transitions. In particular __lowering below @-qn6@'s six parallel-GC threads does not
-- fault__ (the 2-core row) and __raising above the linked @-N6@ under @-xn@ does not
-- fault__ (the 32-thread row).
--
-- == Ordering is load-bearing
--
-- 'applyPoolSizing' must run at the TOP of @main@. 'Viewer.SceneDoubleBuffer.worker2Threads'
-- is a @NOINLINE unsafePerformIO@ CAF; forcing it before the capability count is applied
-- would bake the pre-authority value. That is why the audit reads each pool's ACTUAL
-- constructed count (reported at construction, below) rather than re-evaluating the CAF:
-- a mis-ordering then shows up as @intent \/= actual@ instead of hiding.
module Viewer.PoolSizing
  ( PoolSizing(..)
  , poolSizing
  , applyPoolSizing
    -- * Actual-count reporting (request-vs-outcome)
  , reportSkinActual
  , reportWorker2Actual
  , reportMeshLodActual
  , poolSizingAudit
  ) where

import           Control.Monad       (when)
import           Data.IORef          (IORef, newIORef, readIORef, writeIORef)
import           Data.Word           (Word32)
import           Foreign.Marshal.Array (allocaArray, peekArray)
import           Foreign.Ptr         (Ptr)
import           GHC.Conc            (getNumCapabilities, getNumProcessors,
                                      setNumCapabilities)
import           System.IO           (hFlush, stdout)
import           System.IO.Unsafe    (unsafePerformIO)

-- | Field order is fixed by @engine/renderer_c_api.h@ and must not be reordered.
data PoolSizing = PoolSizing
  { psLogical        :: !Int   -- ^ engine's @hardware_concurrency()@ (0 → 2 fallback applied)
  , psPhysical       :: !Int   -- ^ @job_physical_core_count()@; __0 == unavailable, never faked__
  , psPhysEff        :: !Int   -- ^ physical, or @max 1 (logical\/2)@ when unavailable
  , psLegacy         :: !Int   -- ^ 1 when @OPENGIRL_POOL_SIZING=legacy@
  , psRtsCaps        :: !Int
  , psJobWorkers     :: !Int
  , psVkCmdWorkers   :: !Int
  , psOcclWorkers    :: !Int
  , psJ2cThreads     :: !Int
  , psLaneShards     :: !Int
  , psSkinWorkers    :: !Int
  , psWorker2Threads :: !Int
  , psMeshLodWorkers :: !Int
  , psVkCmdDesired   :: !Int   -- ^ what the derivation wanted before @MT_MAX_WORKERS@
  , psNegctl         :: !Int   -- ^ 1 when @OPENGIRL_POOLSIZE_NEGCTL=1@
  } deriving (Show, Eq)

-- | How many fields THIS build expects. The engine returns how many it HAS, so a
-- DLL/exe skew is detectable instead of silently truncating.
psFieldCount :: Int
psFieldCount = 15

-- | The authority, read once. A CAF by design: the derivation is @std::call_once@-cached
-- on the engine side, so repeated reads cannot diverge, and this is called from pool
-- constructors that must not pay an FFI hop each time.
{-# NOINLINE poolSizing #-}
poolSizing :: PoolSizing
poolSizing = unsafePerformIO $
  allocaArray psFieldCount $ \p -> do
    have <- c_renderer_pool_sizing p (fromIntegral psFieldCount)
    vs   <- peekArray psFieldCount p
    let g i = fromIntegral (vs !! i) :: Int
        ps  = PoolSizing
                { psLogical        = g 0,  psPhysical       = g 1
                , psPhysEff        = g 2,  psLegacy         = g 3
                , psRtsCaps        = g 4,  psJobWorkers     = g 5
                , psVkCmdWorkers   = g 6,  psOcclWorkers    = g 7
                , psJ2cThreads     = g 8,  psLaneShards     = g 9
                , psSkinWorkers    = g 10, psWorker2Threads = g 11
                , psMeshLodWorkers = g 12, psVkCmdDesired   = g 13
                , psNegctl         = g 14
                }
    -- A skew is a loud line, not a silent short read. It is emitted unconditionally
    -- because a gated witness's silence means nothing.
    when (fromIntegral have /= psFieldCount) $ do
      putStrLn $ "[POOLSIZE-HS] ⚠ FIELD-COUNT SKEW: exe expects " ++ show psFieldCount
              ++ " fields, DLL has " ++ show (fromIntegral have :: Int)
              ++ " — exe and engine DLL are from different builds"
      hFlush stdout
    pure ps

-- | Apply the authority's capability count. __Call at the top of @main@__, before any
-- pool or pool-sizing CAF can be forced.
--
-- Guarded by @target \/= current@ for two reasons: on this box the two are equal and a
-- no-op is the correct behaviour, and 'setNumCapabilities' is not free (it stops the
-- world to grow or shrink the capability array). The legacy arm never calls it at all,
-- so its retreat path is the literal pre-C3 behaviour.
applyPoolSizing :: IO ()
applyPoolSizing = do
  let ps = poolSizing
  cur   <- getNumCapabilities
  nproc <- getNumProcessors
  let tgt     = psRtsCaps ps
      legacy  = psLegacy ps /= 0
      willSet = not legacy && tgt >= 1 && tgt /= cur
  when willSet $ setNumCapabilities tgt
  after <- getNumCapabilities
  -- READBACK, not the request. The whole rung is about that distinction.
  putStrLn $ "[POOLSIZE-HS] mode=" ++ (if legacy then "legacy" else "authority")
          ++ " engineL=" ++ show (psLogical ps)
          ++ " engineP=" ++ (if psPhysical ps == 0 then "?" else show (psPhysical ps))
          ++ " physEff=" ++ show (psPhysEff ps)
          ++ " hsNumProcessors=" ++ show nproc
          ++ " | caps: linked=" ++ show cur
          ++ " target=" ++ show tgt
          ++ " applied=" ++ (if willSet then "YES" else "no-op(equal)")
          ++ " readback=" ++ show after
          ++ (if after == tgt || legacy then "" else "  ⚠ READBACK/=TARGET")
          ++ " | skin=" ++ show (psSkinWorkers ps)
          ++ " worker2=" ++ show (psWorker2Threads ps)
          ++ " meshLod=" ++ show (psMeshLodWorkers ps)
          ++ " nursery=" ++ show (after * 256) ++ "MB(caps x -A256m)"
          ++ " negctl=" ++ show (psNegctl ps)
  -- The engine's view of the logical count and Haskell's getNumProcessors are printed
  -- side by side, never one instead of the other: if they ever disagree (affinity mask,
  -- container, >64-logical processor groups) the disagreement IS the finding, and it is
  -- only visible if both are on the line. Same discipline as A2's [PROV] topology pair.
  when (nproc /= psLogical poolSizing) $
    putStrLn $ "[POOLSIZE-HS] ⚠ LOGICAL DISAGREEMENT: engine="
            ++ show (psLogical poolSizing) ++ " hs=" ++ show nproc
  hFlush stdout

-- ---------------------------------------------------------------------------
-- Actual-count reporting: what was CONSTRUCTED, never what was intended.
-- ---------------------------------------------------------------------------
-- (-1) == UNCREATED, which is a different statement from 0 and is printed as such.

{-# NOINLINE actualSkinRef #-}
actualSkinRef :: IORef Int
actualSkinRef = unsafePerformIO (newIORef (-1))

{-# NOINLINE actualWorker2Ref #-}
actualWorker2Ref :: IORef Int
actualWorker2Ref = unsafePerformIO (newIORef (-1))

{-# NOINLINE actualMeshLodRef #-}
actualMeshLodRef :: IORef Int
actualMeshLodRef = unsafePerformIO (newIORef (-1))

-- | Called by 'Viewer.Skinning.SkinWorkerPool' with the number of workers it forked.
reportSkinActual :: Int -> IO ()
reportSkinActual !n = writeIORef actualSkinRef n

-- | Called by 'Viewer.SceneDoubleBuffer' with the ConsumerPool's constructed helper count.
reportWorker2Actual :: Int -> IO ()
reportWorker2Actual !n = writeIORef actualWorker2Ref n

-- | Called by 'Viewer.MeshCache' with the number of LOD decode workers it forked.
reportMeshLodActual :: Int -> IO ()
reportMeshLodActual !n = writeIORef actualMeshLodRef n

-- | @[POOLSIZE-AUDIT-HS]@ — intent vs live readback for the four Haskell rows
-- (capabilities, skin, worker2, meshLod), then the engine's own five-row audit.
--
-- Emitted UNCONDITIONALLY and exactly once; call it from the frame loop late enough that
-- the lazily-constructed pools exist. @mismatches=0@ means something only because
-- @OPENGIRL_POOLSIZE_NEGCTL=1@ can make it non-zero — the skin pool builds one worker
-- short under that flag, so this audit and the engine's are both proven to have power in
-- the same leg set.
poolSizingAudit :: IO ()
poolSizingAudit = do
  let ps = poolSizing
  caps <- getNumCapabilities
  sk   <- readIORef actualSkinRef
  w2   <- readIORef actualWorker2Ref
  ml   <- readIORef actualMeshLodRef
  let rows = [ ("caps",    psRtsCaps ps,        caps)
             , ("skin",    psSkinWorkers ps,    sk)
             , ("worker2", psWorker2Threads ps, w2)
             , ("meshLod", psMeshLodWorkers ps, ml)
             ]
      -- The caps row is scored in BOTH arms, deliberately. In the legacy arm the intent
      -- is the hardcoded 6 that -N6 bakes in, so intent==actual documents that legacy
      -- pins six capabilities regardless of the hardware under it. It also means a
      -- GHCRTS -N override would surface here as a MISMATCH rather than silently
      -- rewriting the arm — which is the correct behaviour, not a false positive.
      score (nm, i, a)
        | a < 0     = (nm ++ " intent=" ++ show i ++ " actual=UNCREATED | ", 0, 1)
        | a /= i    = (nm ++ " intent=" ++ show i ++ " actual=" ++ show a ++ " MISMATCH | ", 1, 0)
        | otherwise = (nm ++ " intent=" ++ show i ++ " actual=" ++ show a ++ " | ", 0, 0)
      scored = map score rows
      txt    = concatMap (\(t, _, _) -> t) scored
      mism   = sum (map (\(_, m, _) -> m) scored) :: Int
      unc    = sum (map (\(_, _, u) -> u) scored) :: Int
  putStrLn $ "[POOLSIZE-AUDIT-HS] mode=" ++ (if psLegacy ps /= 0 then "legacy" else "authority")
          ++ " " ++ txt ++ "mismatches=" ++ show mism
          ++ " uncreated=" ++ show unc ++ " negctl=" ++ show (psNegctl ps)
  hFlush stdout
  c_renderer_pool_sizing_audit

-- ---------------------------------------------------------------------------
-- FFI
-- ---------------------------------------------------------------------------

-- | Forwards @job_system.h@'s @PoolSizing@. Returns the field count the ENGINE has.
-- Valid before the engine exists — it depends only on @hardware_concurrency()@ and
-- @job_physical_core_count()@, which is what lets 'applyPoolSizing' run at the top of
-- @main@.
foreign import ccall unsafe "renderer_pool_sizing"
  c_renderer_pool_sizing :: Ptr Word32 -> Word32 -> IO Word32

-- | @[POOLSIZE-AUDIT-ENG]@: intent vs live readback for the five engine pools.
foreign import ccall unsafe "renderer_pool_sizing_audit"
  c_renderer_pool_sizing_audit :: IO ()
