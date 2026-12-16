{-# LANGUAGE BangPatterns #-}
-- | Viewer.Frame.RetainedDraw
--
-- Stage-2 "retained-draw" incremental dispatcher — STATE + classification.
-- See @memory/project_retained_draw_dispatcher_SPEC_2026-06-08.md@ (the
-- authoritative, finalizer-certified build spec) and
-- @memory/project_cpu_fps_drawloop_arc_PLAN_2026-06-08.md@ (the arc plan).
--
-- == What this is (Stage 2A — TELEMETRY ONLY)
--
-- This module currently implements ONLY Stage 2A: a read-only, per-frame
-- per-object classifier that mirrors the proven 'Viewer.Frame.DrawLoopParity'
-- predicate ('objectMaterialFingerprint' xor buffer-identity hash) and
-- reports, on EVERY rebuild frame (standing AND moving — unlike the parity
-- harness which is standing-only), how many visible non-skinned objects would
-- be classified New / Changed / Departed / Kept by the future live dispatcher.
--
-- The single most important number it measures is the per-frame
-- @|New| + |Changed|@ budget on a WALK / TURN: the acceptance criterion
-- (yeuph) is that the FPS win must hold while moving, which requires the
-- moving-frame new/changed delta to be BOUNDED (a gradual spin loads objects
-- gradually; only a hard cut / TP blink-loads a full fresh set). If that
-- delta is small, the live dispatcher (Stage 2B+) routes the kept bulk to the
-- cheap @rendererSceneUpdateTransform@ path and skips the per-object Haskell
-- emit; if a hard fast turn legitimately replaces the whole visible set, that
-- frame correctly full-rebuilds (correct, just not faster).
--
-- It changes NOTHING the engine sees (no FFI, no skip-emit): the existing
-- @sgRebuilding@ full-rebuild path still runs verbatim. Gated entirely on
-- @OPENGIRL_RETAINED_DRAW=1@ (default OFF for this telemetry increment — it
-- is diagnostic scaffolding; the SHIPPED feature flips default-ON only at
-- Stage 2E per the spec + CLAUDE.md features-default-on rule).
--
-- == A/B variants logged
--
--   * tierIn  — fpAug INCLUDES the distance-band LOD tier (today's behaviour,
--               matches the visFP fold + the parity harness).
--   * noTier  — fpAug DROPS the tier (spec correction #2): when
--               @riggedDistanceLod@ is OFF (the default) resident buffers do
--               not change with distance, so a band crossing during a walk is
--               pure tier-jitter that would manufacture spurious Changed
--               classifications. Logging both empirically confirms how much
--               the tier inflates the moving-frame budget.
--
--   * keptEligRaw / keptEligCls — the kept-and-unchanged count under the RAW
--               @prevGpuUploads==0@ frame gate (conservative, what the harness
--               uses) vs the CLASSIFIED @prevVisibleUploads==0@ frame gate
--               (Stage-1; spec correction #1). Frame-level approximations —
--               the live dispatcher's per-object classified gate is strictly
--               better, so these are LOWER bounds on the real cheap-path count.
--
-- Every exported function carries @{-# INLINE #-}@ per the project-wide
-- GHC-layout rule (CLAUDE.md).
module Viewer.Frame.RetainedDraw
  ( RetainedDrawCtx(..)
  , newRetainedDrawCtx
  , resetRetainedDraw
  , bufHashFromEmittedPtr
  , recordRetainedClassify
  , recordPreEmitBlocks
  , checkPreEmitMatch
  , resetPreEmitFrame
  , logPreEmitSummary
  , runRetainedTelemetry
    -- Stage 2B-step-2 (pure-kept-frame skip, static lane).
  , staticPreEmitBlocks
  , staticFpAugNoTier
  , recordRetainSkipShadow
  , logRetainSkip
  ) where

import Data.IORef
import Data.Bits (xor)
import Control.Monad (when)
import Data.Word (Word8, Word32, Word64)
import Data.Map.Strict (Map)
import qualified Data.IntMap.Strict as IntMap
import Data.IntMap.Strict (IntMap)
import qualified Data.IntSet as IntSet
import Foreign.Ptr (Ptr, plusPtr, castPtr)
import qualified Data.ByteString as BS
import Numeric (showHex)
import System.IO (hFlush, stdout)

import LLCommon.UUID (LLUUID)
import Renderer.Types (BufferHandle)
import Viewer.Frame.DrawLoopParity
  ( prefixBufferHash, bufferHashFromLOD, objectMaterialFingerprint )

-- ---------------------------------------------------------------------------
-- State
-- ---------------------------------------------------------------------------

-- | Retained-draw context. Allocated ONCE in @app\/OpenGirl.hs@ main (next to
-- the parity ctx, the proven once-per-program borrow pattern); reset on TP via
-- 'resetRetainedDraw'. Kept STRICTLY SEPARATE from
-- 'Viewer.Frame.DrawLoopParity.ParityCtx' so the parity harness remains an
-- independent oracle.
--
-- @rdcCommitted*@ carry the LAST rebuild frame's classification forward (the
-- "shadow"); @rdcFrame*@ are this-frame accumulators written by
-- 'recordRetainedClassify' during the per-object loop and folded + cleared by
-- 'runRetainedTelemetry' after it. LIDs are keyed as 'Int' (from 'Word32').
--
-- @rdcCommittedAge@ + @rdcReconcileEpoch@ are allocated now for forward
-- compatibility with Stage 2B (the age>=31 handle-lifetime invariant and the
-- full-reconcile epoch); Stage 2A does not yet read them.
data RetainedDrawCtx = RetainedDrawCtx
  { rdcCommittedFpAug :: !(IORef (IntMap Word64))  -- ^ LID -> last fpAug (tier INCLUDED)
  , rdcCommittedFpNoT :: !(IORef (IntMap Word64))  -- ^ LID -> last fpAug (tier DROPPED)
  , rdcCommittedLIDs  :: !(IORef IntSet.IntSet)    -- ^ non-skinned LIDs classified last rebuild
  , rdcCommittedAge   :: !(IORef (IntMap Int))     -- ^ LID -> frame of last (re)commit (2B)
  , rdcFrameFpAug     :: !(IORef (IntMap Word64))  -- ^ this-frame accumulator (tier INCLUDED)
  , rdcFrameFpNoT     :: !(IORef (IntMap Word64))  -- ^ this-frame accumulator (tier DROPPED)
  , rdcReconcileEpoch :: !(IORef Word64)           -- ^ bumped on every reset (2B)
    -- == Stage 2B-step-1 PRE-EMIT byte-equivalence proof (§3.4, telemetry-only).
    -- @rdcPreBlocks@ is written by the dispatcher (per-kind) with the block list
    -- the emit WOULD produce, BEFORE comparing to the POST-emit hash; the four
    -- counters accumulate across an AUTO_ORBIT soak so 'logPreEmitSummary' can
    -- report covered/matched/diff/skipped without per-frame log spam.
  , rdcPreBlocks      :: !(IORef (IntMap [(BufferHandle, BufferHandle, Word32, Word32)]))
                                                   -- ^ this-frame LID -> pre-emit blocks (covered kinds only)
  , rdcPreCovered     :: !(IORef Int)              -- ^ # classified objects with a pre-emit block list (covered)
  , rdcPreMatched     :: !(IORef Int)              -- ^ # covered objects whose pre==post buffer hash
  , rdcPreDiff        :: !(IORef Int)              -- ^ # covered objects whose pre/=post (the FINDING)
  , rdcPreSkipped     :: !(IORef Int)              -- ^ # classified objects with NO pre-emit replication (honest gap)
  , rdcPreDiffSpan    :: !(IORef Int)              -- ^ per-frame [PREEMIT-DIFF] line budget (reset each frame)
    -- == Stage 2B-step-2 PURE-KEPT-FRAME SKIP (static lane) accumulators.
    -- Soak counters for the @[RETAIN-SKIP]@ summary: how many rebuild-eligible
    -- frames took the cheap UpdateTransform skip path vs the full re-emit
    -- (fullReconcile) path, and a coarse frame-time accounting so the small
    -- idle-churn win is honestly measurable. RESET by 'logRetainSkip'.
  , rdcSkipFrames     :: !(IORef Int)              -- ^ # frames that took the static skip path
  , rdcFullFrames     :: !(IORef Int)              -- ^ # rebuild frames that fell back to full re-emit
  , rdcSkipMsAcc      :: !(IORef Double)           -- ^ Σ frame-loop ms over skip frames
  , rdcFullMsAcc      :: !(IORef Double)           -- ^ Σ frame-loop ms over full-reemit frames
  }

-- | Allocate a fresh retained-draw context (all maps empty).
newRetainedDrawCtx :: IO RetainedDrawCtx
newRetainedDrawCtx =
  RetainedDrawCtx
    <$> newIORef IntMap.empty
    <*> newIORef IntMap.empty
    <*> newIORef IntSet.empty
    <*> newIORef IntMap.empty
    <*> newIORef IntMap.empty
    <*> newIORef IntMap.empty
    <*> newIORef 0
    <*> newIORef IntMap.empty   -- rdcPreBlocks
    <*> newIORef 0              -- rdcPreCovered
    <*> newIORef 0              -- rdcPreMatched
    <*> newIORef 0              -- rdcPreDiff
    <*> newIORef 0              -- rdcPreSkipped
    <*> newIORef 0              -- rdcPreDiffSpan
    <*> newIORef 0              -- rdcSkipFrames
    <*> newIORef 0              -- rdcFullFrames
    <*> newIORef 0              -- rdcSkipMsAcc
    <*> newIORef 0              -- rdcFullMsAcc
{-# INLINE newRetainedDrawCtx #-}

-- | Drop all carried-forward + per-frame state on teleport (new region is a
-- fresh scene; stale committed LIDs would spuriously classify the new region's
-- objects as "kept" against the OLD region). Mirrors 'resetParityShadow'.
resetRetainedDraw :: RetainedDrawCtx -> IO ()
resetRetainedDraw pc = do
  writeIORef (rdcCommittedFpAug pc) IntMap.empty
  writeIORef (rdcCommittedFpNoT pc) IntMap.empty
  writeIORef (rdcCommittedLIDs pc) IntSet.empty
  writeIORef (rdcCommittedAge pc) IntMap.empty
  writeIORef (rdcFrameFpAug pc) IntMap.empty
  writeIORef (rdcFrameFpNoT pc) IntMap.empty
  writeIORef (rdcPreBlocks pc) IntMap.empty
  modifyIORef' (rdcReconcileEpoch pc) (+ 1)
{-# INLINE resetRetainedDraw #-}

-- ---------------------------------------------------------------------------
-- Per-object capture (read-only)
-- ---------------------------------------------------------------------------

-- | Buffer-identity hash from the JUST-EMITTED DrawCommand bytes
-- @[startIdx, startIdx+count)@ in the bump array (128B stride). Packs the
-- range and folds it through 'prefixBufferHash' — byte-identical to the path
-- the parity harness validated ('recordNonSkinnedEmit' packs the same range,
-- 'runParityCheck' applies 'prefixBufferHash'), so the telemetry's fpAug
-- equals the harness's @gtFpAug@ by construction. Strictly read-only.
bufHashFromEmittedPtr :: Ptr () -> Int -> Int -> IO Word64
bufHashFromEmittedPtr base startIdx count = do
  bs <- BS.packCStringLen (castPtr (base `plusPtr` (startIdx * 128)), count * 128)
  pure $! prefixBufferHash bs
{-# INLINE bufHashFromEmittedPtr #-}

-- | Record one non-skinned object's classification fingerprints into this
-- frame's accumulators. @matFpTier@ / @matFp0@ are the material fingerprints
-- WITH / WITHOUT the LOD tier folded in; @bufHash@ is the buffer-identity hash
-- ('bufHashFromEmittedPtr'). The augmented fpAug (the eligibility predicate) is
-- @matFp `xor` bufHash@ — computed here so the caller never imports 'xor'.
recordRetainedClassify
  :: RetainedDrawCtx
  -> Word32   -- ^ object LID
  -> Word64   -- ^ material fingerprint, tier INCLUDED
  -> Word64   -- ^ material fingerprint, tier DROPPED
  -> Word64   -- ^ buffer-identity hash from the emitted bytes
  -> IO ()
recordRetainedClassify pc lid matFpTier matFp0 bufHash = do
  let !k = fromIntegral lid :: Int
      !fpTier   = matFpTier `xor` bufHash
      !fpNoTier = matFp0    `xor` bufHash
  modifyIORef' (rdcFrameFpAug pc) (IntMap.insert k fpTier)
  modifyIORef' (rdcFrameFpNoT pc) (IntMap.insert k fpNoTier)
{-# INLINE recordRetainedClassify #-}

-- ---------------------------------------------------------------------------
-- Stage 2B-step-1 — PRE-EMIT byte-equivalence proof (§3.4)
-- ---------------------------------------------------------------------------
--
-- The dispatcher records, per COVERED object kind, the EXACT block list its
-- emit WOULD produce — visible faces only, after the per-face-invisible
-- predicate + the single-vs-per-face collapse + dropping the faces the emit
-- helper skips. 'checkPreEmitMatch' then computes
-- @bufferHashFromLOD blocks@ (the PRE-emit hash the live dispatcher will use to
-- skip the emit in 2B-step-2) and asserts it equals the POST-emit
-- 'bufHashFromEmittedPtr' value over the same emitted range. A match proves the
-- pre-emit block determination is byte-faithful to the emit; a mismatch is the
-- FINDING (the replication is wrong, or the emit is non-deterministic) and is
-- logged verbatim — NEVER hidden by loosening the compare.

-- | Record the PRE-emit block list the dispatcher determined for one covered
-- object (e.g. a @dispatchStatic@ object). @blocks@ is exactly what
-- 'bufferHashFromLOD' will fold:
-- @(vertexBuffer, indexBuffer, firstIndex, indexCount)@ per draw the emit would
-- produce, in emit order. Objects with NO entry are reported as
-- @[PREEMIT-SKIP]@ by 'checkPreEmitMatch' (honest coverage — kinds whose
-- pre-emit blocks cannot yet be faithfully reproduced are excluded, not faked).
recordPreEmitBlocks
  :: RetainedDrawCtx
  -> Word32   -- ^ object LID
  -> [(BufferHandle, BufferHandle, Word32, Word32)]
  -> IO ()
recordPreEmitBlocks pc lid blocks =
  modifyIORef' (rdcPreBlocks pc) (IntMap.insert (fromIntegral lid) blocks)
{-# INLINE recordPreEmitBlocks #-}

-- | For one classified non-skinned object, compare the PRE-emit buffer hash
-- (from the dispatcher-recorded blocks, via 'bufferHashFromLOD') against the
-- POST-emit hash (@postBufHash@, from 'bufHashFromEmittedPtr' over the emitted
-- range). Accumulates covered/matched/diff/skipped counters. Logs a capped
-- @[PREEMIT-DIFF]@ line per mismatch (first few per frame). Objects without a
-- recorded pre-emit block list count as skipped (logged once-per-frame-budget
-- as @[PREEMIT-SKIP]@). Call inside the per-object loop, AFTER the emit, when
-- @dlfRetainedOn@ is set.
checkPreEmitMatch
  :: RetainedDrawCtx
  -> Int      -- ^ frame count (for logging)
  -> Word32   -- ^ object LID
  -> Word64   -- ^ POST-emit buffer hash (bufHashFromEmittedPtr)
  -> IO ()
checkPreEmitMatch pc frame lid postBufHash = do
  pre <- readIORef (rdcPreBlocks pc)
  case IntMap.lookup (fromIntegral lid) pre of
    Nothing -> do
      -- Kind whose pre-emit blocks we do NOT yet reproduce (rigged/sculpt/
      -- volume). Honest gap, not a failure.
      modifyIORef' (rdcPreSkipped pc) (+ 1)
      span' <- readIORef (rdcPreDiffSpan pc)
      when (span' < 3) $ do
        modifyIORef' (rdcPreDiffSpan pc) (+ 1)
        putStrLn $ "[PREEMIT-SKIP] f=" ++ show frame ++ " lid=" ++ show lid
          ++ " kind=non-static (no pre-emit replication)"
        hFlush stdout
    Just blocks -> do
      modifyIORef' (rdcPreCovered pc) (+ 1)
      let preBufHash = bufferHashFromLOD blocks
      if preBufHash == postBufHash
        then modifyIORef' (rdcPreMatched pc) (+ 1)
        else do
          modifyIORef' (rdcPreDiff pc) (+ 1)
          span' <- readIORef (rdcPreDiffSpan pc)
          when (span' < 3) $ do
            modifyIORef' (rdcPreDiffSpan pc) (+ 1)
            putStrLn $ "[PREEMIT-DIFF] f=" ++ show frame ++ " lid=" ++ show lid
              ++ " pre=0x"  ++ showHex preBufHash ""
              ++ " post=0x" ++ showHex postBufHash ""
              ++ " nBlocks=" ++ show (length blocks)
            hFlush stdout
{-# INLINE checkPreEmitMatch #-}

-- | Clear the per-frame pre-emit accumulators (the recorded block map + the
-- per-frame [PREEMIT-DIFF] line budget). Call at the TOP of the per-frame loop
-- region (before any object records blocks) when @dlfRetainedOn@ is set, so a
-- stale previous-frame block list can never be matched against this frame's
-- emit. The cross-soak counters (covered/matched/diff/skipped) are NOT cleared
-- here — 'logPreEmitSummary' reads + resets those periodically.
resetPreEmitFrame :: RetainedDrawCtx -> IO ()
resetPreEmitFrame pc = do
  writeIORef (rdcPreBlocks pc) IntMap.empty
  writeIORef (rdcPreDiffSpan pc) 0
{-# INLINE resetPreEmitFrame #-}

-- | Log the accumulated @[PREEMIT-OK]@ summary (covered/matched/diff/skipped)
-- and RESET the soak counters. Call periodically (e.g. every 120 frames). This
-- is the deliverable signal: @diff=0@ over the soak proves §3.4 for the covered
-- kinds.
logPreEmitSummary :: RetainedDrawCtx -> Int -> IO ()
logPreEmitSummary pc frame = do
  cov <- readIORef (rdcPreCovered pc)
  mat <- readIORef (rdcPreMatched pc)
  dif <- readIORef (rdcPreDiff pc)
  skp <- readIORef (rdcPreSkipped pc)
  putStrLn $ "[PREEMIT-OK] f=" ++ show frame
    ++ " covered=" ++ show cov
    ++ " matched=" ++ show mat
    ++ " diff=" ++ show dif
    ++ " skipped=" ++ show skp
  hFlush stdout
  writeIORef (rdcPreCovered pc) 0
  writeIORef (rdcPreMatched pc) 0
  writeIORef (rdcPreDiff pc) 0
  writeIORef (rdcPreSkipped pc) 0
{-# INLINE logPreEmitSummary #-}

-- ---------------------------------------------------------------------------
-- Per-frame telemetry + writeback
-- ---------------------------------------------------------------------------

-- | After the per-object loop, classify this frame's accumulated set against
-- the carried shadow, log the @[RETAIN]@ line, and carry this frame forward as
-- the next shadow. Call ONLY when the loop actually ran
-- (@not (null dlfDrawLoopList)@) — never on a cache-hit / sgWalking frame
-- (an empty accumulator would clobber the shadow), exactly like
-- 'runParityCheck'.
runRetainedTelemetry
  :: RetainedDrawCtx
  -> Int      -- ^ frame count
  -> Bool     -- ^ avatarMoving (the frame is part of a walk/move)
  -> Word32   -- ^ prevGpuUploads (RAW upload gate)
  -> Word32   -- ^ prevVisibleUploads (CLASSIFIED upload gate, Stage-1)
  -> IO ()
runRetainedTelemetry pc frame moving prevGpuUploads prevVisibleUploads = do
  frameT  <- readIORef (rdcFrameFpAug pc)
  frame0  <- readIORef (rdcFrameFpNoT pc)
  commitT <- readIORef (rdcCommittedFpAug pc)
  commit0 <- readIORef (rdcCommittedFpNoT pc)
  commitL <- readIORef (rdcCommittedLIDs pc)

  let curLIDs     = IntMap.keysSet frameT
      newSet      = IntSet.difference curLIDs commitL
      keptSet     = IntSet.intersection curLIDs commitL
      departedSet = IntSet.difference commitL curLIDs
      nNew        = IntSet.size newSet
      nDeparted   = IntSet.size departedSet
      nKept       = IntSet.size keptSet
      -- A kept object is "changed" when its fpAug differs from the committed
      -- fpAug; "unchanged" otherwise. Counted both ways (tier in / dropped).
      changedT    = length [ () | lid <- IntSet.toList keptSet
                                , IntMap.lookup lid frameT /= IntMap.lookup lid commitT ]
      changed0    = length [ () | lid <- IntSet.toList keptSet
                                , IntMap.lookup lid frame0 /= IntMap.lookup lid commit0 ]
      unchangedT  = nKept - changedT
      unchanged0  = nKept - changed0
      budgetT     = nNew + changedT   -- the acceptance-critical |New|+|Changed| (tier in)
      budget0     = nNew + changed0   -- ... with tier dropped (spec correction #2)
      -- Frame-level cheap-path lower bounds under each upload gate.
      keptEligRaw = if prevGpuUploads    /= 0 then 0 else unchanged0
      keptEligCls = if prevVisibleUploads /= 0 then 0 else unchanged0

  putStrLn $ "[RETAIN] f=" ++ show frame
    ++ " mov=" ++ show moving
    ++ " vis=" ++ show (IntMap.size frameT)
    ++ " new=" ++ show nNew
    ++ " dep=" ++ show nDeparted
    ++ " | tierIn chg=" ++ show changedT
    ++ " kept=" ++ show unchangedT
    ++ " budget=" ++ show budgetT
    ++ " | noTier chg=" ++ show changed0
    ++ " kept=" ++ show unchanged0
    ++ " budget=" ++ show budget0
    ++ " | keptEligRaw=" ++ show keptEligRaw
    ++ " keptEligCls=" ++ show keptEligCls
    ++ " | gpuUp=" ++ show prevGpuUploads
    ++ " visUp=" ++ show prevVisibleUploads
  hFlush stdout

  -- Carry this frame forward as the next shadow; clear the accumulators.
  writeIORef (rdcCommittedFpAug pc) frameT
  writeIORef (rdcCommittedFpNoT pc) frame0
  writeIORef (rdcCommittedLIDs pc) curLIDs
  writeIORef (rdcFrameFpAug pc) IntMap.empty
  writeIORef (rdcFrameFpNoT pc) IntMap.empty
{-# INLINE runRetainedTelemetry #-}

-- ---------------------------------------------------------------------------
-- Stage 2B-step-2 — PURE-KEPT-FRAME SKIP (static lane)
-- ---------------------------------------------------------------------------
--
-- These helpers let the call-site (app\/OpenGirl.hs) run a CONSERVATIVE
-- static-only classification PRE-PASS and, when EVERY visible covered object
-- is committed + fpAug-unchanged, take a cheap @rendererSceneUpdateTransform@
-- path for the kept static set and SKIP the per-object emit entirely (the
-- engine retains last frame's draws). 'staticPreEmitBlocks' +
-- 'staticFpAugNoTier' reproduce the §3.4-PROVEN block determination from
-- 'Viewer.Frame.DrawLoopBody.dispatchStatic' byte-faithfully, so the PRE-emit
-- fpAug the skip decision compares is the SAME value 'runRetainedTelemetry'
-- carries in the @noTier@ committed shadow (@rdcCommittedFpNoT@).

-- | Reproduce the EXACT block list 'dispatchStatic' emits (§3.4), given the
-- already-resolved LOD buffers + the single-vs-per-face decision + the
-- per-face-invisible predicate. MUST stay byte-identical to the
-- @dispatchStatic@ @preBlocks@ let-binding (DrawLoopBody.hs):
--
--   * single draw  : one block @(vb, ib, 0, ic)@ emitted ONLY when face 0 is
--                    visible (@not (faceInvisible 0)@);
--   * per-face draw: one block @(vb, ib, startIdx, idxCount)@ per range @fi@
--                    where @not (faceInvisible fi)@ (invisible faces dropped;
--                    @idxCount==0@ ranges are NOT dropped — the static lane has
--                    no rigged @idxCount > 0@ guard).
staticPreEmitBlocks
  :: Bool                                  -- ^ singleDraw?
  -> BufferHandle                          -- ^ lodVB
  -> BufferHandle                          -- ^ lodIB
  -> Word32                                -- ^ lodIC
  -> [(Int, Int)]                          -- ^ lodRanges
  -> (Int -> Bool)                         -- ^ faceInvisible
  -> [(BufferHandle, BufferHandle, Word32, Word32)]
staticPreEmitBlocks singleDraw lodVB lodIB lodIC lodRanges faceInvisible
  | singleDraw = [ (lodVB, lodIB, 0, lodIC) | not (faceInvisible 0) ]
  | otherwise  =
      [ (lodVB, lodIB, fromIntegral startIdx, fromIntegral idxCount)
      | (fi, (startIdx, idxCount)) <- zip [(0 :: Int) ..] lodRanges
      , not (faceInvisible fi)
      ]
{-# INLINE staticPreEmitBlocks #-}

-- | PRE-emit @noTier@ fpAug for a static object: the material fingerprint with
-- the LOD tier DROPPED (@tier=0@, spec correction #2 — the default
-- @riggedDistanceLod=OFF@ case, distance-invariant buffers) XOR the
-- buffer-identity hash of the PRE-emit blocks. By construction this equals the
-- value 'runRetainedTelemetry' writes into @rdcCommittedFpNoT@ for the SAME
-- object on a full-emit frame (the @[PREEMIT-OK]@ proof certifies
-- @bufferHashFromLOD blocks == bufHashFromEmittedPtr@ for the static lane).
staticFpAugNoTier
  :: Map Word8 LLUUID                      -- ^ soGLTFOverrides
  -> Map Word8 LLUUID                      -- ^ soRenderMaterials
  -> [LLUUID]                              -- ^ texIDs (POST face-data fallback)
  -> [(BufferHandle, BufferHandle, Word32, Word32)]  -- ^ pre-emit blocks
  -> Word64
staticFpAugNoTier gltfOverrides renderMats texIDs blocks =
  objectMaterialFingerprint gltfOverrides renderMats texIDs 0
    `xor` bufferHashFromLOD blocks
{-# INLINE staticFpAugNoTier #-}

-- | After a SKIP-path frame, carry the committed shadow forward UNCHANGED in
-- fpAug (the kept set + their fpAug are identical to the prior committed frame
-- by construction — that is what made the frame skip-eligible) but advance the
-- committed LID set to this frame's classified LID set so a subsequent
-- full-rebuild frame's New/Departed diff is computed against the correct
-- membership. The @noTier@ shadow ('rdcCommittedFpNoT') is the one the skip
-- decision reads; the tier-in shadow is left as-is (telemetry-only). The
-- per-frame accumulators are cleared (a skip frame ran NO 'recordRetainedClassify').
recordRetainSkipShadow
  :: RetainedDrawCtx
  -> [(Word32, Word64)]  -- ^ this frame's classified static (LID, noTier fpAug) pairs
  -> IO ()
recordRetainSkipShadow pc pairs = do
  let !frame0  = IntMap.fromList [ (fromIntegral lid, fp) | (lid, fp) <- pairs ]
      !curLIDs = IntMap.keysSet frame0
  writeIORef (rdcCommittedLIDs pc) curLIDs
  writeIORef (rdcCommittedFpNoT pc) frame0
  -- A skip frame does not touch the tier-in shadow or the per-frame
  -- accumulators (they are empty — no recordRetainedClassify ran).
  writeIORef (rdcFrameFpAug pc) IntMap.empty
  writeIORef (rdcFrameFpNoT pc) IntMap.empty
{-# INLINE recordRetainSkipShadow #-}

-- | Accumulate one rebuild-eligible frame's outcome (skip vs full re-emit) +
-- its loop ms, and emit the @[RETAIN-SKIP]@ summary (skip-frame count, mean
-- skip ms, mean full-reemit ms — the honest idle-churn delta) once every 120
-- ACCUMULATED rebuild-eligible frames (self-triggered, so the cadence does not
-- depend on whether @frameCount mod 120@ lands on a skip/full frame). Resets
-- the soak accumulators on each emitted summary. Call ONLY on rebuild-eligible
-- frames (retainStill OR a genuine full rebuild) — a cache-hit / sgWalking frame
-- is neither and must not be accounted.
logRetainSkip
  :: RetainedDrawCtx
  -> Int        -- ^ frame count
  -> Bool       -- ^ did this frame take the skip path?
  -> Double     -- ^ this frame's loop ms
  -> IO ()
logRetainSkip pc frame tookSkip loopMs = do
  if tookSkip
    then do modifyIORef' (rdcSkipFrames pc) (+ 1)
            modifyIORef' (rdcSkipMsAcc pc) (+ loopMs)
    else do modifyIORef' (rdcFullFrames pc) (+ 1)
            modifyIORef' (rdcFullMsAcc pc) (+ loopMs)
  sf  <- readIORef (rdcSkipFrames pc)
  ff  <- readIORef (rdcFullFrames pc)
  when (sf + ff >= 120) $ do
    sms <- readIORef (rdcSkipMsAcc pc)
    fms <- readIORef (rdcFullMsAcc pc)
    let meanSkip = if sf > 0 then sms / fromIntegral sf else 0
        meanFull = if ff > 0 then fms / fromIntegral ff else 0
    putStrLn $ "[RETAIN-SKIP] f=" ++ show frame
      ++ " skipFrames=" ++ show sf
      ++ " fullFrames=" ++ show ff
      ++ " meanSkipMs=" ++ showF2 meanSkip
      ++ " meanFullMs=" ++ showF2 meanFull
    hFlush stdout
    writeIORef (rdcSkipFrames pc) 0
    writeIORef (rdcFullFrames pc) 0
    writeIORef (rdcSkipMsAcc pc) 0
    writeIORef (rdcFullMsAcc pc) 0
{-# INLINE logRetainSkip #-}

-- | 2-dp Double formatter (avoids dragging in 'Numeric.showFFloat' here).
showF2 :: Double -> String
showF2 x = let n = round (x * 100) :: Int in show (n `div` 100) ++ "." ++ pad (abs n `mod` 100)
  where pad m = let s = show m in if length s < 2 then '0' : s else s
{-# INLINE showF2 #-}
