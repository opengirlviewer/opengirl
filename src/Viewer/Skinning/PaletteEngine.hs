{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}
-- | Viewer.Skinning.PaletteEngine
--
-- Phase 0F Wave 1 extraction (2026-05-27) — surgical reduction of the
-- 9000-line @main@ do-block in @app\/OpenGirl.hs@ so that the BoxName
-- envelope can compile. The module owns:
--
--   * The bone palette buffer (159 joints × 16 floats) used by the
--     skinned rendering path.
--   * The two scratch buffers (@wmScratchPos@, @wmScratchRot@) consumed
--     by 'computeAndPokeWorldMatrices' / 'computeDistortedRestDirect'.
--   * Four palette-engine-local IORefs:
--       - @frameUpdatedPalettesRef@
--       - @frameAnimCacheRef@
--       - @avatarJointOverridesRef@
--       - @overrideDiagLoggedRef@
--   * Views into pre-existing IORefs created earlier in @main@
--     (@avatarWorldMatsBufRef@, @perMeshPaletteCache@, @shoulderAnimCache@,
--     @avatarDistortionsRef@, @animatedAvatarSetRef@, @avatarAnimStateRef@).
--     These are bundled — not owned — by 'PaletteEngineCtx'.
--
-- == /Critical landmine — DO NOT RE-INTRODUCE/
--
-- > **`paletteInvalidQueueRef` queue pattern — palette buffers freed on
-- > the RENDER THREAD ONLY, never the UDP callback.**
--
-- This module does NOT read or write @paletteInvalidQueueRef@; that
-- queue is consumed in @app\/OpenGirl.hs@ on the render thread. If a
-- future change moves the consumer code into this module, the consumer
-- MUST stay on the render thread. Freeing palette buffers from the UDP
-- thread causes use-after-free crashes (see
-- @<repo>\/CLAUDE.md@ "CRITICAL — Do NOT reintroduce these bugs").
--
-- No 'forkIO' is permitted inside this module's code paths.
--
-- == GHC INLINE discipline
--
-- Every exported function carries @{-# INLINE #-}@. This is required by
-- the project-wide module extraction rule
-- (@<repo>\/CLAUDE.md@): @"Module extraction REQUIRES INLINE pragmas on
-- all exported functions — GHC binary layout sensitivity breaks TP
-- without them."@
--
module Viewer.Skinning.PaletteEngine
  ( -- * Context
    PaletteEngineCtx(..)
  , newPaletteEngineCtx
  , destroyPaletteEngine
  , PalEntry(..)            -- Stage B (2026-06-10): stamp-carrying cache entry
  , FrameAvatarCtx          -- Stage B: opaque per-avatar frame context (ref type only)

    -- * World-matrix computation
  , computeAndPokeWorldMatrices
  , computeDistortedRestDirect
  , pokeWorldMats
  , peekWorldMat
  , getOrAllocWorldMatsBuf
  , lookupWorldMatsBuf     -- S1 hold-path: resident-buffer probe (no alloc)
  , computeDistortedRest

    -- * Palette builders
  , resolveJointPairs
  , writePaletteFast
  , writePaletteRestOnly   -- GPU-skin split: per-avatar restW palette
  , palCrumbPtr            -- AV-lineage crash breadcrumb (off-heap section id; addr logged at startup)
  , writeInvBind159        -- GPU-skin split: per-mesh invBind SSBO source
  , pokeM44ColMajor        -- GPU-skin split: shared column-major poke (B6)
  , getOrBuildPalette
  , getOrBuildSplitPalettes  -- GPU-skin split: per-avatar restW + per-mesh invBind
  , ensureAvatarRestW        -- STEP-7 #6 re-home: per-avatar restW alloc+birth-fill (pre-loop mint)
  , ensureMeshInvBind        -- STEP-7 full-delete D re-home: per-mesh invBind build-once (pre-loop)
  , extractFirstSeenOverrides -- STEP-7 full-delete N2 re-home: joint-pos overrides (pre-loop)
  , petAnimPosEnabled         -- [PET-ANIMPOS] pets: anim-keyed joint position beats the override
  , petAnimPosApply           -- [PET-ANIMPOS] render thread, change-driven (pure core: Viewer.PetAnimPos)
  , hashJointNames

    -- * S1 palette-delta hold path (OPENGIRL_PALSKIN_HOLD default-ON opt-out)
  , palSkinHoldEnabled
  , palSkinHoldOracleEnabled

    -- * S2 sparse palette push (OPENGIRL_PAL_SPARSE_PUSH default-ON opt-out)
  , palSparsePushEnabled
  , palSparseOracleEnabled

    -- * S1a engine-side gather (OPENGIRL_PALGATHER_CPP default-ON opt-out)
  , palGatherCppEnabled
  , palGatherOracleEnabled

    -- * S3 dirty-set producer (OPENGIRL_PALDIRTY default-ON opt-out)
  , palDirtyEnabled
  , palDirtyOracleEnabled
  , computeDirtyJoints        -- bitwise world-mat compare → dirty joint slots
  , lookupPriorPushWM         -- probe the per-avatar last-pushed world-mats snapshot
  , seedPriorPushWMFull       -- alloc/refresh the snapshot with a full world-mats copy
  , updatePriorPushWMDirty    -- copy only the dirty slots into the snapshot

    -- * palMs breakdown instrumentation (OPENGIRL_PAL_BREAKDOWN, default-OFF)
  , palBreakdownEnabled
  , PalBreakdown(..)
  , readResetPalBreakdown
  , palTimePreWm           -- pre-pass world-mats timer (wrapped in app/OpenGirl.hs)
  , palTimePreBake         -- pre-pass bake timer (wrapped in app/OpenGirl.hs)

    -- * PALRHSPLIT — the interior split of palRehomeMs (OPENGIRL_PALRHSPLIT,
    -- default-ON, opt-out =0). Prereg: _PALREHOME_PREREG_2026-08-18.md.
  , palRhSplitOn
    -- palRehome-2 candidate-set skip (2026-08-19). Prereg: _PALREHOME2_PREREG_2026-08-19.md.
  , palRehomeFastPathOn, palRehomeVerifyOn
  , prGate, prPre, prSpine, prInv, prOv, prPost, prRest
  , prNExam, prNMesh, prNInv, prNOv
  , prNSkip, prNMiss, readPalRh2
  , prNow, prAcc, prInc, prSetCause, prSetResid
  , palRhLeafName
  , takePalRhSplit

    -- * JOINTPUBSPLIT — the three-way split of the joint-snapshot publish span
    -- (OPENGIRL_JOINTPUBSPLIT, default-ON, opt-out =0).
    -- Prereg: _JOINTPUBSPLIT_PREREG_2026-08-19.md
    -- Result: _JOINTPUBSPLIT_RESULT_2026-08-19.md
  , jpSplitOn
  , jpTot, jpWalk, jpFfi
  , jpNow, jpAcc, jpAccFrom
  , takeJointPubSplit

    -- * Snapshots
  , snapshotJointLookup
  , snapshotJointLookupFor -- lane-PET H1: wearer-restricted twin (animesh owner roots)
  , packJointMats        -- cpp-scene-graph SLICE 2: pack avatar joint mats for C++
  , publishJointSnapshot   -- RESOLVE RELOCATION INC-1: engine-owned joint snapshot
  , numAttachJoints        -- NJ (= length attachmentJointIndices)
  , attachmentJointIndicesV -- the registered NJ joint indices (boot handshake)

    -- * Shoulder subtree (used by Step 12.5B animation cache)
  , shoulderIdx
  , shoulderDescendants
  ) where

import Viewer.LaunchManifest (maskAvatarId)
import Foreign (Ptr, nullPtr, mallocBytes, free, peek, peekElemOff, pokeElemOff, sizeOf, castPtr, plusPtr, copyBytes)
import Foreign.C.String (peekCString)
import Foreign.Marshal.Alloc (callocBytes)   -- PALRHSPLIT slab (2026-08-18)
import Data.IORef
import Data.Int (Int64)                      -- PALRHSPLIT slab (2026-08-18)
import Data.Word (Word64, Word32)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import GHC.Clock (getMonotonicTimeNSec)
import Data.List (foldl', intercalate)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Control.Monad (when, unless, forM_, forM, foldM)
import Linear (V3(..), V4(..), M44, Quaternion(..), (!*!))

import LLCommon.UUID (LLUUID, nullUUID, uuidToString)
import Renderer.MeshBuffersFFI (c_skin_info_get_joint_name, SkinInfoC)
import Viewer.AnimationState
  ( AnimPlayback(..), AvatarAnimState(..), JointPose(..), emptyAnimState, resolveJointPoses )
import Viewer.AnimDecode (AnimAsset(..))   -- [PET-ANIMPOS] pose stamp: aaEaseIn (already below us)
import Viewer.Avatar.RootLift (raiseZ)
import Viewer.PetAnimPos (petAnimPosAll)   -- [PET-ANIMPOS] pure core (pure leaf module, no cycle)
import Viewer.MeshCache
  ( MeshBuffersH, mbGetSkinInfo, mbGetSkinJointCount
  , buildPalettePairsFromSkinPtr, extractJointPosOverridesFromSkinPtr )
import qualified Viewer.NetworkReplay as NetReplay
import Viewer.PrimGeom (JointLookup, noJointLookup)
import Viewer.SceneTypes (SceneObject)   -- S1 palRehome parent-resolution cache (value type only)
-- RESOLVE RELOCATION INC-1: the joint-snapshot publish export. SceneFFI's Viewer
-- closure is SceneTypes only, so this adds no cycle and no new module (CLAUDE.md
-- module-extraction / binary-layout rule).
import Viewer.SceneFFI (c_scene_joint_snapshot_publish)
import Viewer.Skeleton
  ( defaultSkeleton, defaultRestWorldMatricesCvScaled
  , JointDef(..), cvBaseScales, cvBaseStart, cvRestRot
  , skeletonBoneCount, lookupJointIndex, attachmentJointIndices )
import Viewer.VisualParams (AvatarDistortions(..), emptyDistortions)
-- PALRHSPLIT (2026-08-18): the same clock DLBSPLIT/EVICTSPLIT stamp with.
-- Viewer.Win32 imports nothing from Viewer.*, so this adds no cycle.
import Viewer.Win32 (queryPerformanceCounter, queryPerformanceFrequency)

-- ----------------------------------------------------------------------------
-- palMs breakdown instrumentation (OPENGIRL_PAL_BREAKDOWN, default-OFF)
--
-- DrawLoopBody times the WHOLE 'getOrBuildPalette' call as one number
-- ("palMs"). This block splits that wall-time into its sub-costs so we can
-- see WHERE the ~100ms/frame at a crowded sim actually goes:
--
--   * worldMats — the per-avatar world-matrix compute (the @animCache'@
--                 cache-miss branch; cached per avatar per frame → runs
--                 ONCE per avatar/frame; the prime suspect).
--   * bake      — 'writePaletteFast' (restW × invBind per (avatar,mesh)).
--   * split     — 'writePaletteRestOnly' (the GPU-skin-split per-frame
--                 restW refill, only when OPENGIRL_GPU_SKIN_SPLIT is on).
--
-- Accumulators are global CAF IORefs (nanoseconds + call counts), read +
-- reset every N frames by the main loop and emitted as a [palBreakdown]
-- stdout line. Zero overhead when the env gate is off ('palTime' short-
-- circuits before touching the clock).
-- ----------------------------------------------------------------------------

{-# NOINLINE palBreakdownEnabled #-}
palBreakdownEnabled :: Bool
palBreakdownEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_PAL_BREAKDOWN")

-- ----------------------------------------------------------------------------
-- PALRHSPLIT (2026-08-18) — the interior split of 'palRehomeMs'.
-- Prereg: _PALREHOME_PREREG_2026-08-18.md. Pattern: DLBSPLIT
-- (DrawLoopBody.hs:595-762) and EVICTSPLIT (MeshEviction.hs), verbatim.
--
-- WHY: the two-sided board carried palRehomeMs as "2.06 ms, 1.74x over-
-- representation, 35 % of palMs, unexamined". That mean is a lie of shape, not
-- of arithmetic. Measured on four banked legs BEFORE this instrument existed:
-- p50 = 0.001 ms because the 2026-07-05 quiesce gate skips ~89 % of frames, and
-- the other ~11 % pay a p50 of 12 ms / p90 of 18 ms of serial hs-render time
-- (main's orbit leg tops out at 305 ms). The row is a STUTTER ENGINE, and its
-- summed mass is 24-48 % of palMs. Only 13 % of walks are the mod-64 safety
-- walk; the other 87 % are triggered by one of four other disjuncts and nobody
-- has ever known which.
--
-- The pass already counts walks/skips/invMiss/ovMiss in 'palRehomeStatRef', but
-- those print ONLY under OPENGIRL_PAL_BREAKDOWN=1 and have never reached the
-- CSV. Verified dark in every banked strain816 leg.
--
-- Accumulation is into a raw 'Ptr Int64' slab — one peek + one poke per touch,
-- no boxing, no GC traffic on the render thread. Read-and-zero once per frame at
-- the CSV build ('takePalRhSplit'), so at the readout site the slab holds exactly
-- THIS frame's values.
--
-- ⚠ NOTHING HERE TOUCHES THE PALETTE LIFECYCLE. No palette buffer is freed,
-- created, registered or invalidated by this instrument; 'paletteInvalidQueueRef'
-- is neither read nor written. The pass stays PIN_RENDER; these brackets are FREE
-- (POD in, POD out). No PIN_SOLE_FORCER claim is engaged — see prereg §2.
-- ----------------------------------------------------------------------------

-- | @OPENGIRL_PALRHSPLIT@ — default-ON, opt-OUT @=0@ (project HARD RULE: a flag
-- may only ever be an opt-out). Under @=0@ every column is 0 and no QPC syscall
-- is issued, so the byte-path is the old code.
{-# NOINLINE palRhSplitOn #-}
palRhSplitOn :: Bool
palRhSplitOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALRHSPLIT"
  pure (v /= Just "0")

-- | @OPENGIRL_PALREHOME_FASTPATH@ — palRehome-2 (2026-08-19), default-ON, opt-OUT
-- @=0@ (project HARD RULE: a flag may only ever be an opt-out). ON = the palRehome
-- walk skips already-inert entries via the 'palRehomeDoneRef' candidate/done-set
-- (see prereg _PALREHOME2_PREREG_2026-08-19.md). Under @=0@ the done-set stays
-- empty, nothing is skipped or marked, and the walk is byte-legacy — this is the
-- ABAB control arm A.
{-# NOINLINE palRehomeFastPathOn #-}
palRehomeFastPathOn :: Bool
palRehomeFastPathOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALREHOME_FASTPATH"
  pure (v /= Just "0")

-- | @OPENGIRL_PALREHOME_VERIFY@ — default-OFF diagnostic scaffolding for the
-- decision-invariance gate. When on, the full walk body ALSO runs for entries the
-- fast-path would skip; if such an "inert" entry would actually feed, 'prNMiss' is
-- bumped AND the feed is performed (VERIFY never breaks correctness). The kill bar
-- requires 'prNMiss' == 0 across a dense leg. Gate-only.
{-# NOINLINE palRehomeVerifyOn #-}
palRehomeVerifyOn :: Bool
palRehomeVerifyOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALREHOME_VERIFY"
  pure (v == Just "1")

-- | Leaf slots. Ids in 'palRhLeafName' are @slot + 1@ (1-based, matching the
-- 'dlSplitLeafName' / 'evSplitLeafName' convention). APPEND ONLY — a corpus query
-- joins on the id.
prGate, prPre, prSpine, prInv, prOv, prPost, prRest :: Int
prGate  = 0   -- quiesce read + struct-gen + Map.size + the doWalk decision
prPre   = 1   -- the three hoisted readIORefs + three newIORefs
prSpine = 2   -- forcing the spine of visibleAvParents  (hypothesis H1c)
prInv   = 3   -- mbGetIsRigged + ensureMeshInvBind + engineRiggedMeshSetInvbind (H1a)
prOv    = 4   -- extractFirstSeenOverrides                                     (H1a)
prPost  = 5   -- closing reads + the three writeIORefs + the stat fold
-- ★ The residual, and the point of the whole instrument: the pure-lookup
-- enumeration (H1b) — O(entries) Map.lookup + Map.member + Set.member spent
-- discovering there is nothing to do. Computed by SUBTRACTION from palRehomeMs
-- so the seven leaves tile the pass exactly. Signed on purpose: a negative
-- residual means double-counted brackets, which the reader must SEE rather than
-- have clamped away.
prRest  = 6

-- Counter slots (same slab, same read-and-zero; counts, not ticks).
prNExam, prNMesh, prNInv, prNOv, prNCause :: Int
prNExam  = 7   -- pairs enumerated (spine length)
prNMesh  = 8   -- pairs that resolved to a live handle in meshSnapshot
prNInv   = 9   -- invBind feeds performed
prNOv    = 10  -- override feeds performed
-- ★ The highest-value column here: WHY this frame walked. The five disjuncts at
-- the call site have never been distinguished. Priority-ordered, one id/frame.
--   0 = cadence gate closed   1 = quiesce skip        2 = not lastClean
--   3 = struct-gen bump       4 = snapshot-size change 5 = prevVisibleUploads>0
--   6 = mod-64 safety walk    7 = frameCount < 600
prNCause = 11

-- palRehome-2 (2026-08-19) candidate-set counters. Spare slots, NOT read/zeroed by
-- 'takePalRhSplit' (they carry LEG-CUMULATIVE totals, surfaced by the throttled
-- [PALRH2] stdout line, not a per-frame CSV column — so no CSV index shifts).
prNSkip, prNMiss :: Int
prNSkip = 12  -- entries skipped via palRehomeDoneRef (fast-path hits, cumulative)
prNMiss = 13  -- VERIFY: skipped entries that WOULD have fed (invariance breaks) — must be 0

prLeafCount, prSlots :: Int
prLeafCount = 7
prSlots     = 16

-- | Read the two palRehome-2 cumulative counters (skips, verify-misses) without
-- zeroing — they are leg-cumulative running totals for the throttled [PALRH2] log.
{-# INLINE readPalRh2 #-}
readPalRh2 :: IO (Int64, Int64)
readPalRh2 = (,) <$> peekElemOff prSlab prNSkip <*> peekElemOff prSlab prNMiss

-- | The accumulator slab.
{-# NOINLINE prSlab #-}
prSlab :: Ptr Int64
prSlab = unsafePerformIO (callocBytes (prSlots * 8))

-- | QPC read only when the split is armed; otherwise 0 and no syscall — the
-- 'dsNow' / 'esNow' idiom.
{-# INLINE prNow #-}
prNow :: IO Int64
prNow = if palRhSplitOn then queryPerformanceCounter else pure 0

-- | Add a span to a leaf. One peek + one poke, no allocation.
{-# INLINE prAcc #-}
prAcc :: Int -> Int64 -> Int64 -> IO ()
prAcc slot t0 t1 = when palRhSplitOn $ do
  v <- peekElemOff prSlab slot
  pokeElemOff prSlab slot (v + (t1 - t0))

-- | Bump a counter slot.
{-# INLINE prInc #-}
prInc :: Int -> Int -> IO ()
prInc slot n = when palRhSplitOn $ do
  v <- peekElemOff prSlab slot
  pokeElemOff prSlab slot (v + fromIntegral n)

-- | Publish this frame's walk cause (absolute set, not accumulate).
{-# INLINE prSetCause #-}
prSetCause :: Int -> IO ()
prSetCause c = when palRhSplitOn $ pokeElemOff prSlab prNCause (fromIntegral c)

-- | Close the residual leaf: @palRehome's own span - the six named leaves@.
{-# INLINE prSetResid #-}
prSetResid :: Int64 -> IO ()
prSetResid parentSpan = when palRhSplitOn $ do
  s <- foldM (\a i -> (a +) <$> peekElemOff prSlab i) 0 [prGate .. prPost]
  pokeElemOff prSlab prRest (parentSpan - s)

-- | Fixed leaf-id table (id = slot + 1). Stable across commits; APPEND, never
-- renumber.
{-# INLINE palRhLeafName #-}
palRhLeafName :: Int -> String
palRhLeafName i = case i of
  1 -> "prGate";  2 -> "prPre";  3 -> "prSpine"; 4 -> "prInv"
  5 -> "prOv";    6 -> "prPost"; 7 -> "prRest"
  _ -> "none"

-- | Read + zero the seven leaf spans, the four counters, the cause id, and the
-- frame's worst leaf. Called once per frame by the CSV builder in @main@, exactly
-- where 'takeDlbSplit' is — a separate take rather than a widened tuple so a
-- stale caller fails to COMPILE. Every value is 0 under @OPENGIRL_PALRHSPLIT=0@.
takePalRhSplit :: IO ([Int64], [Int64], Int64, Int64, Int)
takePalRhSplit = do
  leaves <- forM [0 .. prLeafCount - 1] $ \i -> do
              v <- peekElemOff prSlab i; pokeElemOff prSlab i 0; pure v
  cnts   <- forM [prNExam .. prNOv] $ \i -> do
              v <- peekElemOff prSlab i; pokeElemOff prSlab i 0; pure v
  cause  <- do v <- peekElemOff prSlab prNCause
               pokeElemOff prSlab prNCause 0; pure v
  -- Worst leaf. Seeded at 0, not minBound: under OPENGIRL_PALRHSPLIT=0 every leaf
  -- is exactly 0, and a minBound seed would still name leaf 1 as "worst" — a
  -- NEGCTL deviation invented by the reporting rather than by the measurement.
  -- id 0 = none.
  let (wTk, wIx) = foldl' (\acc@(bt, _) (t, ix) -> if t > bt then (t, ix) else acc)
                          (0, -1) (zip leaves [0 ..])
  pure (leaves, cnts, cause, wTk, wIx + 1)
{-# INLINE takePalRhSplit #-}

-- ----------------------------------------------------------------------------
-- JOINTPUBSPLIT (2026-08-19) — attribute the joint-snapshot publish span
-- Prereg: _JOINTPUBSPLIT_PREREG_2026-08-19.md
-- ----------------------------------------------------------------------------
--
-- After AVIDX (_AVIDX_RESULT_2026-08-18.md §6.1) deleted the 19,100-object nearby
-- walk, 'scResolveMs' still carries 0.3842 ms/frame and that residue is ONE timer
-- (OpenGirl.hs tJs0->tJs1) over THREE different things:
--
--   1. the call site's @Map.fromList (Map.elems avIdxNow)@ — rebuilding a ~97-entry
--      @Map LLUUID Word32@ every publish frame;
--   2. this function's candidate walk + poke fold;
--   3. @c_scene_joint_snapshot_publish@, where the engine does n * NJ 64-byte memcpys.
--
-- Nothing distinguished them, so nobody could tell an optimisable Haskell walk from
-- an irreducible engine memcpy. These three brackets do, and they TILE: leaf 1 is
-- computed by SUBTRACTION at the CSV builder (@tot - walk - ffi@) and is SIGNED, so
-- double-counted brackets show up as a negative column instead of being clamped
-- away — the 'prRest' / 'scResidMs' proof-obligation convention.
--
-- ⚠ 'OpenGirl.hs:6566' asserts "the dominant term is NOT the memcpy; it is the
-- candidate walk over every nearby object below". That claim was about the walk
-- AVIDX has since DELETED. It is not evidence about what remains, and this
-- instrument deliberately does not inherit it.
--
-- Same idiom as 'palRhSplit' above: one off-heap Int64 slab, QPC ticks, read-and-zero
-- once per frame, no allocation on the hot path, no syscall at all under =0.

-- | @OPENGIRL_JOINTPUBSPLIT@ — default-ON, opt-OUT @=0@ (project HARD RULE: a flag
-- may only ever be an opt-out). Under @=0@ every column is 0 and no QPC syscall is
-- issued, so the byte-path is the old code.
{-# NOINLINE jpSplitOn #-}
jpSplitOn :: Bool
jpSplitOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_JOINTPUBSPLIT"
  pure (v /= Just "0")

-- WARNING: THE MERGE-JOIN FAST PATH THAT USED TO LIVE HERE WAS MEASURED AND KILLED
-- (2026-08-19, _JOINTPUBSPLIT_RESULT_2026-08-19.md section 4). The idea was sound on
-- paper: swap ~97 independent 'Map.lookup's (~97*log2 97 ~ 680 'LLUUID' memcmps, since
-- LLUUID is a newtype over ByteString, LLCommon/UUID.hs:71) for a linear merge-join of
-- the two ascending assoc lists (<= 194 comparisons). It was built, shipped default-ON
-- behind an opt-out, and A/B'd in ONE binary over 6 x 300 s legs.
--
-- It moved 'jspWalkMs' by 0.0009 ms/frame against a within-arm range of 0.0011, and the
-- arms OVERLAPPED (worst B leg 0.0153 above best A leg 0.0151). It failed the prereg's
-- own bar and was REVERTED rather than shipped as a flag that does nothing.
--
-- DO NOT REBUILD IT without reading section 4 first. The walk is 20% of a 0.077 ms/frame
-- span; even a PERFECT walk is worth 0.015 ms/frame, i.e. 0.06% of a 27 ms frame. The
-- comparison-count cost model is not wrong, it is aimed at a leaf too small to matter.
-- Its 1-in-64 sequence oracle went with it: with one walk there is nothing to compare,
-- and the pre-existing [JOINTSNAP] EPS=0 oracle already covers the published snapshot.

-- | Slab slots. APPEND ONLY — a corpus query joins on the column position. Slots 4-6
-- are RETIRED (they were the killed fast path's oracle counters) and are deliberately
-- NOT reused: a corpus row from an 08-19 leg carries them, and silently rebinding an
-- index is how two different quantities end up in one column.
jpTot, jpWalk, jpFfi, jpNPub :: Int
jpTot     = 0  -- the WHOLE span, bracketed at the call site (includes 1 + 2 + 3)
jpWalk    = 1  -- candidate build + poke fold, inside publishJointSnapshot
jpFfi     = 2  -- c_scene_joint_snapshot_publish + the reuse peek (engine memcpy)
jpNPub    = 3  -- 1 on a frame that published, 0 on a paced skip (per-frame, zeroed)

jpSlots :: Int
jpSlots = 8

{-# NOINLINE jpSlab #-}
jpSlab :: Ptr Int64
jpSlab = unsafePerformIO (callocBytes (jpSlots * 8))

-- | QPC read only when the split is armed; otherwise 0 and no syscall.
{-# INLINE jpNow #-}
jpNow :: IO Int64
jpNow = if jpSplitOn then queryPerformanceCounter else pure 0

-- | Add a closed span to a leaf. One peek + one poke, no allocation.
{-# INLINE jpAcc #-}
jpAcc :: Int -> Int64 -> Int64 -> IO ()
jpAcc slot t0 t1 = when jpSplitOn $ do
  v <- peekElemOff jpSlab slot
  pokeElemOff jpSlab slot (v + (t1 - t0))

-- | Close a span whose END is "now" — the call-site form, so the caller needs one
-- added line rather than three.
{-# INLINE jpAccFrom #-}
jpAccFrom :: Int -> Int64 -> IO ()
jpAccFrom slot t0 = when jpSplitOn $ do
  t1 <- queryPerformanceCounter
  v  <- peekElemOff jpSlab slot
  pokeElemOff jpSlab slot (v + (t1 - t0))

{-# INLINE jpInc #-}
jpInc :: Int -> Int64 -> IO ()
jpInc slot n = when jpSplitOn $ do
  v <- peekElemOff jpSlab slot
  pokeElemOff jpSlab slot (v + n)

-- | Read + zero the three spans and the per-frame publish flag. Called once per frame
-- by the CSV builder, exactly where 'SeMax.semaxCsvTriple' is — and deliberately
-- OUTSIDE the trace-handle guard, so an untraced stretch cannot accumulate a backlog
-- and dump it into the first traced row. Every value is 0 under
-- @OPENGIRL_JOINTPUBSPLIT=0@.
takeJointPubSplit :: IO (Int64, Int64, Int64, Int64)
takeJointPubSplit = do
  let takeZ i = do { v <- peekElemOff jpSlab i; pokeElemOff jpSlab i 0; pure v }
  tot  <- takeZ jpTot
  walk <- takeZ jpWalk
  ffi  <- takeZ jpFfi
  pubN <- takeZ jpNPub
  pure (tot, walk, ffi, pubN)
{-# INLINE takeJointPubSplit #-}

-- | OPENGIRL_PAL_FASTPATH (default-OFF): when a (avatar,mesh) palette has
-- already been first-seen (overrides extracted) AND refreshed this frame
-- (by the pre-pass or an earlier draw), return the cached ptr immediately,
-- skipping the per-call distortion/override/animated bookkeeping +
-- world-mats/cache traversal that dominates palMs at crowd scale. Default-OFF
-- ⇒ byte-identical to the legacy per-draw path (the regression gate).
{-# NOINLINE palFastPathEnabled #-}
palFastPathEnabled :: Bool
palFastPathEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_PAL_FASTPATH")

-- | OPENGIRL_CHEST_DIAG (default-OFF): the per-call [ChestHeadDiag]
-- uuidToString check. Off by default so the hot path skips a per-call String
-- allocation; turn on only when debugging the chest/head mesh routing.
{-# NOINLINE chestHeadDiagEnabled #-}
chestHeadDiagEnabled :: Bool
chestHeadDiagEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_CHEST_DIAG")

-- | @OPENGIRL_JOINT_OVERRIDE_DIAG=1@ restores the verbose first-seen joint
-- metadata audit.  The audit performs a second full joint-name pass and emits
-- one line per accepted override; it is diagnostic work, not part of the
-- override decision or publication path.  Keep it default-OFF so an arrival
-- burst cannot turn required first-seen work into a render-thread log storm.
--
-- PIN_RENDER by residence: when armed it reads the same borrowed skin metadata
-- as the load-bearing decode immediately below.  It creates/frees no palette
-- buffer and does not touch @paletteInvalidQueueRef@ or the erase->free->prune
-- chain.
{-# NOINLINE jointOverrideDiagEnabled #-}
jointOverrideDiagEnabled :: Bool
jointOverrideDiagEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_JOINT_OVERRIDE_DIAG")

-- | OPENGIRL_PALSKIN_HOLD (default-ON, opt-OUT =0): the S1 palette-delta hold
-- path. Two levers, both gated here:
--
--   * HOLD fast-path — a throttled-out ("held") avatar pays ~0 in the per-avatar
--     gather: it never reads the frame anim-cache, never resolves joint poses,
--     never rebuilds a SkinKind/job; it reuses its resident world-mats buffer and
--     re-seeds the frame anim-cache (load-bearing so the retained-transform block
--     does not stomp the held pose with distorted-rest).
--   * palRehome parent cache — the up-to-64-deep findAvatarParent walk over every
--     visible object is served from a scene-struct-generation-keyed cache instead
--     of re-walking every frame; the walk runs only on a structural bump.
--
-- =0 restores the exact per-frame gather + walk (byte-identical palettes on
-- recompute frames). Read ONCE (memoized CAF), never per frame.
{-# NOINLINE palSkinHoldEnabled #-}
palSkinHoldEnabled :: Bool
palSkinHoldEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALSKIN_HOLD"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | OPENGIRL_PALSKIN_ORACLE (opt-IN =1, verification harness — NOT a shipped
-- feature): on a safety-net frame re-run the FULL per-avatar gather for every
-- held avatar into an independent buffer and compare it against the held buffer
-- that was served. Prints [PALHOLD-ORACLE] driftN=<n>/<checked>. driftN counts
-- held avatars whose fresh solve differs (the throttle's intended pose staleness;
-- a truly static avatar drifts 0 = lossless hold). Zero cost when off.
{-# NOINLINE palSkinHoldOracleEnabled #-}
palSkinHoldOracleEnabled :: Bool
palSkinHoldOracleEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_PALSKIN_ORACLE")

-- | OPENGIRL_PAL_SPARSE_PUSH (S2, default-ON opt-out). When ON, the primary palette
-- push routes through 'rendererPaletteUpdateRange' (S2 interim: full range ≡ legacy;
-- S3 narrows to the coalesced dirty range). The engine's persistent-slot decision is
-- owned SOLELY by its own _palSparse env-read — this CAF only picks the Haskell
-- entrypoint. Both read the SAME env var so they agree. =0 → legacy 'rendererPaletteUpdate'
-- + engine bump path (byte-identical). Read ONCE (memoized CAF), never per frame.
{-# NOINLINE palSparsePushEnabled #-}
palSparsePushEnabled :: Bool
palSparsePushEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PAL_SPARSE_PUSH"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | OPENGIRL_PAL_SPARSE_ORACLE (opt-IN =1). The sparse-push oracle is engine-side
-- (shadow A/B byte-compare in updateJointSSBO); this CAF mirrors the env for
-- Haskell-side symmetry / future use. Zero cost when off.
{-# NOINLINE palSparseOracleEnabled #-}
palSparseOracleEnabled :: Bool
palSparseOracleEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_PAL_SPARSE_ORACLE")

-- | OPENGIRL_PALGATHER_CPP (S1a, default-ON opt-out). When ON, per-recompute
-- avatar the split palette push routes through 'rendererPaletteUpdateGather'
-- (feed the row-major worldMats ptr; the ENGINE transposes it col-major straight
-- into the SSBO staging slot) instead of the Haskell 'writePaletteRestOnly' bake +
-- 'rendererPaletteUpdateRange' heap memcpy. Structurally bit-identical (pure byte
-- permutation d[c*4+r]=w[r*4+c] == pokeM44ColMajor). =0 → the exact legacy bake+push
-- (byte-identical). Also gates OFF getOrBuildSplitPalettes part-B restW refill
-- (that per-frame writePaletteRestOnly into the shared restPtr is DEAD WORK once the
-- engine gathers worldMats directly; the birth-fill in ensureAvatarRestW is kept for
-- the register/cold-fill fallback). Read ONCE (memoized CAF), never per frame.
{-# NOINLINE palGatherCppEnabled #-}
palGatherCppEnabled :: Bool
palGatherCppEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALGATHER_CPP"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | OPENGIRL_PALGATHER_ORACLE (S1a, opt-IN =1, verification harness — NOT a shipped
-- feature). On a 1/240 cadence the push ALSO writes the PaletteManager heap via the
-- legacy writePaletteRestOnly+updateRange (ground truth) alongside the gather call,
-- so the engine can byte-compare its transpose against the Haskell bake
-- ([PALGATHER-ORACLE] driftN/maxAbsDiff, both must be 0). Every 4th oracle frame
-- forces the FULL joint range through both paths (exercises the full-fill/cold-fill
-- transpose lane; F2). Zero cost when off.
{-# NOINLINE palGatherOracleEnabled #-}
palGatherOracleEnabled :: Bool
palGatherOracleEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_PALGATHER_ORACLE")

-- | OPENGIRL_PALDIRTY (S3, default-ON opt-out). When ON (and S2 sparse-push is
-- also ON, since narrowing needs the ranged entrypoint), the primary per-avatar
-- palette push emits ONLY the joint slots whose world matrix changed bitwise vs
-- the prior-pushed frame: a zero-dirty avatar uploads nothing, an avatar that
-- moved a narrow band uploads just that band's bounding range. =0 → full-range
-- behavior EXACTLY as S2 shipped (writePaletteRestOnly [0..numBones-1] + full
-- rendererPaletteUpdateRange). Read ONCE (memoized CAF), never per frame.
{-# NOINLINE palDirtyEnabled #-}
palDirtyEnabled :: Bool
palDirtyEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALDIRTY"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | OPENGIRL_PALDIRTY_ORACLE (S3, opt-IN =1, verification harness — NOT a shipped
-- feature). After the incremental (dirty-only) bake+push, run a shadow FULL bake
-- of the freshly-solved world mats into an independent scratch palette and compare
-- it against the incrementally-maintained restW palette over the whole range. A
-- nonzero drift means the dirty-set UNDER-reported (a changed slot was left stale)
-- — the ONE failure class the S2 staging-vs-heap oracle structurally cannot catch
-- once the bake goes subset. Prints [PALDIRTY-ORACLE] driftN=<n>/<checked>; target
-- 0. Zero cost when off.
{-# NOINLINE palDirtyOracleEnabled #-}
palDirtyOracleEnabled :: Bool
palDirtyOracleEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_PALDIRTY_ORACLE")

-- getOrBuildPalette-internal accumulators (per draw-loop call site).
{-# NOINLINE palWmNsRef #-}
palWmNsRef :: IORef Word64
palWmNsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palWmCountRef #-}
palWmCountRef :: IORef Int
palWmCountRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palBakeNsRef #-}
palBakeNsRef :: IORef Word64
palBakeNsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palBakeCountRef #-}
palBakeCountRef :: IORef Int
palBakeCountRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palSplitNsRef #-}
palSplitNsRef :: IORef Word64
palSplitNsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palSplitCountRef #-}
palSplitCountRef :: IORef Int
palSplitCountRef = unsafePerformIO (newIORef 0)
-- getOrBuildPalette TOTAL call count (the per-call-overhead denominator:
-- palMs/callCount = average cost of one getOrBuildPalette call).
{-# NOINLINE palCallCountRef #-}
palCallCountRef :: IORef Int
palCallCountRef = unsafePerformIO (newIORef 0)
-- Palette PRE-PASS accumulators (app/OpenGirl.hs:4988-5031 — the REAL
-- per-avatar world-mats compute + bake for animated avatars, which is
-- OUTSIDE the palMs window). Without these the pre-pass cost is invisible.
{-# NOINLINE palPreWmNsRef #-}
palPreWmNsRef :: IORef Word64
palPreWmNsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palPreWmCountRef #-}
palPreWmCountRef :: IORef Int
palPreWmCountRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palPreBakeNsRef #-}
palPreBakeNsRef :: IORef Word64
palPreBakeNsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palPreBakeCountRef #-}
palPreBakeCountRef :: IORef Int
palPreBakeCountRef = unsafePerformIO (newIORef 0)
-- getOrBuildPalette HEAD segment: entry → end of per-avatar bookkeeping
-- (uuidToString diag, distortions/animated/override reads, firstSeen check),
-- i.e. everything BEFORE the world-mats case. Localizes the per-call overhead:
-- head vs tail (tail = palMs/call - head - wm - bake = the cache lookups).
{-# NOINLINE palHeadNsRef #-}
palHeadNsRef :: IORef Word64
palHeadNsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE palHeadCountRef #-}
palHeadCountRef :: IORef Int
palHeadCountRef = unsafePerformIO (newIORef 0)

-- | Time an IO action and accumulate ns + a call count, gated on the env
-- flag so it is a no-op (no clock read) when breakdown is disabled.
{-# INLINE palTime #-}
palTime :: IORef Word64 -> IORef Int -> IO a -> IO a
palTime nsRef cntRef act
  | not palBreakdownEnabled = act
  | otherwise = do
      !t0 <- getMonotonicTimeNSec
      r <- act
      !t1 <- getMonotonicTimeNSec
      modifyIORef' nsRef (+ (t1 - t0))
      modifyIORef' cntRef (+ 1)
      pure r

{-# INLINE palTimeWm #-}
palTimeWm :: IO a -> IO a
palTimeWm = palTime palWmNsRef palWmCountRef

{-# INLINE palTimeBake #-}
palTimeBake :: IO a -> IO a
palTimeBake = palTime palBakeNsRef palBakeCountRef

{-# INLINE palTimeSplit #-}
palTimeSplit :: IO a -> IO a
palTimeSplit = palTime palSplitNsRef palSplitCountRef

-- | Pre-pass timers (called from app/OpenGirl.hs around the pre-pass
-- world-mats compute + bake). Exported so the main loop can wrap them.
{-# INLINE palTimePreWm #-}
palTimePreWm :: IO a -> IO a
palTimePreWm = palTime palPreWmNsRef palPreWmCountRef

{-# INLINE palTimePreBake #-}
palTimePreBake :: IO a -> IO a
palTimePreBake = palTime palPreBakeNsRef palPreBakeCountRef

-- | Count one getOrBuildPalette call (gated). The denominator for the
-- per-call overhead = palMs / callCount.
{-# INLINE palBumpCall #-}
palBumpCall :: IO ()
palBumpCall
  | not palBreakdownEnabled = pure ()
  | otherwise = modifyIORef' palCallCountRef (+ 1)

-- | Read the monotonic clock (or 0 when breakdown is off) — paired with
-- 'palAccumFrom' to time a code segment that can't be wrapped as a thunk.
{-# INLINE palClockStart #-}
palClockStart :: IO Word64
palClockStart = if palBreakdownEnabled then getMonotonicTimeNSec else pure 0

-- | Accumulate (now - t0) ns + a count into the given refs (gated).
{-# INLINE palAccumFrom #-}
palAccumFrom :: IORef Word64 -> IORef Int -> Word64 -> IO ()
palAccumFrom nsRef cntRef t0
  | not palBreakdownEnabled = pure ()
  | otherwise = do
      t1 <- getMonotonicTimeNSec
      modifyIORef' nsRef (+ (t1 - t0))
      modifyIORef' cntRef (+ 1)

-- | One window's accumulated palMs-breakdown counters.
data PalBreakdown = PalBreakdown
  { pbWmNs        :: !Word64, pbWmCount      :: !Int   -- getOrBuildPalette world-mats compute
  , pbBakeNs      :: !Word64, pbBakeCount    :: !Int   -- getOrBuildPalette writePaletteFast bake
  , pbSplitNs     :: !Word64, pbSplitCount   :: !Int   -- split restW refill
  , pbCallCount   :: !Int                              -- total getOrBuildPalette calls
  , pbHeadNs      :: !Word64, pbHeadCount    :: !Int   -- getOrBuildPalette per-avatar bookkeeping head
  , pbPreWmNs     :: !Word64, pbPreWmCount   :: !Int   -- pre-pass world-mats compute
  , pbPreBakeNs   :: !Word64, pbPreBakeCount :: !Int   -- pre-pass writePaletteFast bake
  }

-- | Read all breakdown accumulators and reset them to zero. Called by the
-- main loop every N frames.
{-# INLINE readResetPalBreakdown #-}
readResetPalBreakdown :: IO PalBreakdown
readResetPalBreakdown = do
  wm   <- readIORef palWmNsRef;        wmc  <- readIORef palWmCountRef
  bk   <- readIORef palBakeNsRef;      bkc  <- readIORef palBakeCountRef
  sp   <- readIORef palSplitNsRef;     spc  <- readIORef palSplitCountRef
  cc   <- readIORef palCallCountRef
  hd   <- readIORef palHeadNsRef;      hdc  <- readIORef palHeadCountRef
  pwm  <- readIORef palPreWmNsRef;     pwmc <- readIORef palPreWmCountRef
  pbk  <- readIORef palPreBakeNsRef;   pbkc <- readIORef palPreBakeCountRef
  mapM_ (`writeIORef` 0) [palWmCountRef, palBakeCountRef, palSplitCountRef, palCallCountRef, palHeadCountRef, palPreWmCountRef, palPreBakeCountRef]
  mapM_ (`writeIORef` 0) [palWmNsRef, palBakeNsRef, palSplitNsRef, palHeadNsRef, palPreWmNsRef, palPreBakeNsRef]
  pure PalBreakdown
    { pbWmNs = wm, pbWmCount = wmc, pbBakeNs = bk, pbBakeCount = bkc
    , pbSplitNs = sp, pbSplitCount = spc, pbCallCount = cc
    , pbHeadNs = hd, pbHeadCount = hdc
    , pbPreWmNs = pwm, pbPreWmCount = pwmc, pbPreBakeNs = pbk, pbPreBakeCount = pbkc }

-- ----------------------------------------------------------------------------
-- Shoulder subtree (Step 12.5B helper; lives here because the palette
-- builder is its only consumer).
-- ----------------------------------------------------------------------------

-- | Index of @mShoulderRight@ in the 133-bone skeleton.
shoulderIdx :: Int
shoulderIdx = 78

-- | All descendant bone indices of @mShoulderRight@ (inclusive).
-- Since parents always have lower indices, a single left fold builds
-- the full subtree.
shoulderDescendants :: Set.Set Int
shoulderDescendants =
  foldl' step (Set.singleton shoulderIdx) (zip [0::Int ..] (V.toList defaultSkeleton))
  where
    step acc (i, j)
      | jdParent j >= 0 && Set.member (jdParent j) acc = Set.insert i acc
      | otherwise = acc

-- ----------------------------------------------------------------------------
-- PaletteEngineCtx
-- ----------------------------------------------------------------------------

-- | One per-(mesh,avatar) palette-cache entry. 'palStampRef' holds the frame
-- stamp ('peFrameStampRef' value) at which the palette was last baked; "baked
-- this frame" is @stamp == current@. Replaces the old per-frame
-- @Set (mesh,avatar)@ whose ~5-7k allocating inserts/frame (plus a deep
-- member probe per draw call) were a measured palMs cost — Stage B 2026-06-10.
-- Invalidate one entry by writing stamp 0; invalidate ALL by bumping
-- 'peFrameStampRef' (the per-frame "clear" — O(1), no Set rebuild).
data PalEntry = PalEntry
  { palPtr      :: !(Ptr Float)
  , palPairs    :: [(Int, M44 Float)]
  , palStampRef :: !(IORef Int)
  }

-- | Per-avatar per-frame context resolved ONCE per avatar per frame (Stage B).
-- The draw loop calls 'getOrBuildPalette' per skinned draw (~5-7k/frame at a
-- crowded club); before Stage B each call independently probed 5 LLUUID-keyed
-- structures (distortions, animatedSet, overrides, animCache, worldMatsBuf) —
-- cache-miss-bound tree walks that dominated palMs (the key-reorder alone did
-- NOT move per-call cost: 25.3µs vs 24.1µs baseline, measured 2026-06-10).
-- One small-map lookup now replaces all five.
data FrameAvatarCtx = FrameAvatarCtx
  { facIsAnimated       :: !Bool
  , facPosesSubstantial :: !Bool
  , facWorldMatsBuf     :: !(Ptr Float)
  }

-- | Bundle of the palette-engine state. The Ptr fields and the four
-- @frame*@ \/ @avatar*\/Override*@ IORefs are owned by this Ctx (created
-- in 'newPaletteEngineCtx', freed in 'destroyPaletteEngine'). The other
-- IORefs are /views/ into state owned elsewhere in @main@ — do not
-- reallocate them here.
data PaletteEngineCtx = PaletteEngineCtx
  { -- Owned, off-heap, freed by 'destroyPaletteEngine'
    peBonePalettePtr           :: !(Ptr Float)
  , peWmScratchPos             :: !(Ptr Float)
  , peWmScratchRot             :: !(Ptr Float)
    -- Constants
  , peNumBones                 :: !Int
  , peBonePaletteSize          :: !Int
  , peWorldMatsBufSize         :: !Int
    -- Owned local IORefs
    --
    -- KEY ORDER (palMs lever #1, 2026-06-10): every (mesh,avatar)-keyed Map/Set
    -- here is keyed (MeshBuffersH, LLUUID) — handle FIRST. Data.Map/Set compare
    -- fst before snd; MeshBuffersH is one machine-word Ptr compare while LLUUID
    -- is a 16-byte ByteString memcmp behind two more dependent loads. At ~5k
    -- lookups/frame across multi-thousand-entry trees the UUID-first order
    -- measured ~38µs/call (palMs 110-120ms/frame). Do NOT flip back.
    -- Stage B: the per-frame "palette baked" tracking lives in each PalEntry's
    -- 'palStampRef' compared against this counter. Bump = O(1) frame clear.
  , peFrameStampRef            :: !(IORef Int)
    -- Stage B: per-avatar per-frame resolved context (see 'FrameAvatarCtx').
    -- Cleared each frame BEFORE any palette-invalidation/free runs — entries
    -- cache raw worldMatsBuf Ptrs, so a stale map across frees = use-after-free.
  , peFrameAvatarCtxRef        :: !(IORef (Map.Map LLUUID FrameAvatarCtx))
    -- OPENGIRL_GPU_SKIN_SPLIT: per-frame "restW refilled" set, keyed
    -- (mesh,avatar). Kept as a Set (default-OFF path, cold). Cleared each frame.
  , peFrameUpdatedRestWRef     :: !(IORef (Set.Set (MeshBuffersH, LLUUID)))
  , peFrameAnimCacheRef        :: !(IORef (Map.Map LLUUID Bool))
  , peAvatarJointOverridesRef  :: !(IORef (Map.Map LLUUID (Map.Map Int (V3 Float))))
  , peOverrideDiagLoggedRef    :: !(IORef (Set.Set (MeshBuffersH, LLUUID)))
    -- Borrowed views into IORefs owned by main
  , peAvatarWorldMatsBufRef    :: !(IORef (Map.Map LLUUID (Ptr Float)))
    -- OPENGIRL_GPU_SKIN_SPLIT: per-AVATAR restW-only palette (shares the per-avatar
    -- lifecycle of peAvatarWorldMatsBufRef → freed at the same render-thread sites, B3).
  , peAvatarRestWPaletteRef    :: !(IORef (Map.Map LLUUID (Ptr Float)))
    -- per-MESH invBind159 palette + its paired skeleton globalIdxs (build-once; the
    -- cached idxs let the per-frame restW refill skip the skin FFI). Pure mesh data.
    -- KEYED BY MESH UUID (2026-06-21 off-heap-leak fix): the invBind matrices are
    -- ASSET-level data (shared across LODs and across all avatars wearing the mesh),
    -- so the natural identity is the content-addressed mesh UUID, NOT the raw engine
    -- MeshBuffersH pointer. Keying by the pointer was the bug: mesh evict→alloc
    -- RECYCLES addresses, so under atlas-eviction churn a re-decode handed back a NEW
    -- pointer → a NEW map key → a fresh ~10KB mallocBytes buffer while the old one was
    -- orphaned (never freed; the TP-wipe is dead-gated) = the 26-50GB off-heap leak.
    -- Keying by UUID makes a re-decode HIT the existing entry → reuse the buffer in
    -- place → bounded by the region's distinct mesh assets, zero per-re-decode orphan.
    -- This also SUBSUMES the old #18 handle-recycling guard (the [SPLIT-STALE] heal):
    -- a recycled pointer can no longer collide because the key is the true mesh
    -- identity, so the "avatar mutation × TP" wrong-bind-pose class is structurally
    -- impossible here (no stale-on-hit possible — a UUID hit is always the right mesh).
  , peMeshInvBindRef           :: !(IORef (Map.Map LLUUID (Ptr Float, [Int])))
  , pePerMeshPaletteCache      :: !(IORef (Map.Map (MeshBuffersH, LLUUID) PalEntry))
  , peShoulderAnimCache        :: !(IORef (Map.Map (MeshBuffersH, LLUUID) [(Int, M44 Float)]))
  , peAvatarDistortionsRef     :: !(IORef (Map.Map LLUUID AvatarDistortions))
  , peAnimatedAvatarSetRef     :: !(IORef (Set.Set LLUUID))
  , peAvatarAnimStateRef       :: !(IORef (Map.Map LLUUID AvatarAnimState))
    -- === S1 palette-delta (OPENGIRL_PALSKIN_HOLD) owned state ===
    -- palRehome parent-resolution cache: soLocalID -> resolved avatar parent
    -- (Nothing = no avatar parent). Cleared WHOLESALE when the scene CONTENT
    -- generation (curGen, a strict superset of struct-gen, read at the frame-top
    -- objectsRaw snapshot so the tag never leads the data) bumps — NOT keyed per
    -- avatar, so it needs NO pruning at the three render-thread wmBuf free sites
    -- (it holds no off-heap Ptrs; the SceneObject values are pure GC'd data,
    -- retained at most one content-gen epoch and read only for their identity-
    -- stable soFullID).
  , peParentCacheRef           :: !(IORef (Map.Map Word32 (Maybe SceneObject)))
  , peParentGenRef             :: !(IORef Word64)   -- content-gen (curGen) the cache was built for
    -- [PALHOLD] telemetry accumulators (per 60-frame window; reset in main loop).
  , peHoldCountRef             :: !(IORef Int)      -- held avatar-frames served
  , peMemoHitRef               :: !(IORef Int)      -- held frames reusing a resident wmBuf
  , peRehomeHitRef             :: !(IORef Int)      -- parent-cache hits
  , peRehomeInvalRef           :: !(IORef Int)      -- parent-cache invalidations (content-gen bumps)
    -- [PALHOLD-ORACLE] harness state (OPENGIRL_PALSKIN_ORACLE=1). The buffers are
    -- an independent full-solve target compared against the held buffer.
  , peHoldOracleBuf            :: !(Ptr Float)      -- numBones × 16 (owned, freed on destroy)
  , peHoldOraclePos            :: !(Ptr Float)      -- numBones × 3  scratch
  , peHoldOracleRot            :: !(Ptr Float)      -- numBones × 4  scratch
  , peHoldOracleDriftRef       :: !(IORef Int)      -- held avatars whose fresh solve differed
  , peHoldOracleCheckedRef     :: !(IORef Int)      -- held avatars oracle-checked
  , peHoldOracleMaxDiffRef     :: !(IORef Float)    -- max abs element diff
    -- === S3 palette-dirty producer (OPENGIRL_PALDIRTY) owned state ===
    -- Per-avatar last-PUSHED world-mats snapshot (numBones × 16 floats, row-major).
    -- Render-thread-owned; the bitwise dirty compare reads it, and it is updated at
    -- the dirty slots ONLY on frames that actually push. Off-heap Ptrs → freed at the
    -- same three render-thread B3 sites as peAvatarWorldMatsBufRef (TP / appearance-
    -- invalidation / departed-prune). MUST reset on avatar re-add: a missing entry ⇒
    -- first-frame all-dirty (conservative). NOT freed by destroyPaletteEngine.
  , pePriorPushWMRef           :: !(IORef (Map.Map LLUUID (Ptr Float)))
    -- [PALDIRTY] telemetry accumulators (per 60-frame window; reset in main loop).
  , pePalDirtyAvatarsRef       :: !(IORef Int)      -- pushed avatar-frames through the dirty producer
  , pePalDirtyJointsRef        :: !(IORef Int)      -- Σ dirty joint slots
  , pePalDirtyTotalRef         :: !(IORef Int)      -- Σ numBones (denominator for the win)
  , pePalDirtyRangesRef        :: !(IORef Int)      -- Σ contiguous dirty runs
    -- [PALDIRTY-ORACLE] harness (OPENGIRL_PALDIRTY_ORACLE=1). Independent full-bake
    -- target compared against the incrementally-maintained restW palette.
  , pePalDirtyOracleBuf        :: !(Ptr Float)      -- numBones × 16 shadow palette (owned, freed on destroy)
  , pePalDirtyOracleDriftRef   :: !(IORef Int)      -- avatars whose incremental palette drifted
  , pePalDirtyOracleCheckedRef :: !(IORef Int)      -- avatars oracle-checked
  , pePalDirtyOracleMaxDiffRef :: !(IORef Float)    -- max abs element diff
    -- [ROOTLIFT] This frame's root lift of every avatar, dz in metres ('Viewer.Avatar.RootLift'). Written once per
    -- frame by the main loop right after the appearance-slot drain, before the pose solve. The joint packers below
    -- add it, so an attachment stands as high as the body. Empty = no lifts. PIN_RENDER.
  , peAvatarRootDzRef          :: !(IORef (Map.Map LLUUID Float))
  }

-- | Construct the palette engine context. Allocates the off-heap bone
-- palette buffer (identity-initialized), the two scratch buffers, and
-- the four local IORefs. The borrowed IORefs are supplied by the
-- caller (created earlier in @main@).
{-# INLINABLE newPaletteEngineCtx #-}
newPaletteEngineCtx
  :: IORef (Map.Map LLUUID (Ptr Float))
     -- ^ avatarWorldMatsBufRef (borrowed)
  -> IORef (Map.Map (MeshBuffersH, LLUUID) PalEntry)
     -- ^ perMeshPaletteCache (borrowed)
  -> IORef (Map.Map (MeshBuffersH, LLUUID) [(Int, M44 Float)])
     -- ^ shoulderAnimCache (borrowed)
  -> IORef (Map.Map LLUUID AvatarDistortions)
     -- ^ avatarDistortionsRef (borrowed)
  -> IORef (Set.Set LLUUID)
     -- ^ animatedAvatarSetRef (borrowed)
  -> IORef (Map.Map LLUUID AvatarAnimState)
     -- ^ avatarAnimStateRef (borrowed)
  -> IORef (Map.Map LLUUID (Ptr Float))
     -- ^ avatarRestWPaletteRef (borrowed, OPENGIRL_GPU_SKIN_SPLIT)
  -> IORef (Map.Map LLUUID (Ptr Float, [Int]))
     -- ^ meshInvBindRef (borrowed, OPENGIRL_GPU_SKIN_SPLIT; keyed by mesh UUID)
  -> IO PaletteEngineCtx
newPaletteEngineCtx avatarWorldMatsBufRef perMeshPaletteCache
                    shoulderAnimCache avatarDistortionsRef
                    animatedAvatarSetRef avatarAnimStateRef
                    avatarRestWPaletteRef meshInvBindRef = do
  let !numBones        = skeletonBoneCount
      !bonePaletteSize = numBones * 16 * sizeOf (undefined :: Float)
      !worldMatsBufSize = numBones * 16 * sizeOf (undefined :: Float)
      !wmScratchPosSize = numBones * 3 * sizeOf (undefined :: Float)
      !wmScratchRotSize = numBones * 4 * sizeOf (undefined :: Float)
  bonePalettePtr <- mallocBytes bonePaletteSize :: IO (Ptr Float)
  -- Identity-initialize bone palette
  forM_ [0..numBones-1] $ \bi -> do
    let base = bi * 16
    forM_ [0..15] $ \j -> pokeElemOff bonePalettePtr (base + j) 0.0
    pokeElemOff bonePalettePtr (base + 0)  1.0
    pokeElemOff bonePalettePtr (base + 5)  1.0
    pokeElemOff bonePalettePtr (base + 10) 1.0
    pokeElemOff bonePalettePtr (base + 15) 1.0
  wmScratchPos <- mallocBytes wmScratchPosSize :: IO (Ptr Float)
  wmScratchRot <- mallocBytes wmScratchRotSize :: IO (Ptr Float)
  frameStampRef           <- newIORef (1 :: Int)  -- Stage B: 0 = "never baked" sentinel
  frameAvatarCtxRef       <- newIORef (Map.empty :: Map.Map LLUUID FrameAvatarCtx)
  frameUpdatedRestWRef    <- newIORef (Set.empty :: Set.Set (MeshBuffersH, LLUUID))  -- OPENGIRL_GPU_SKIN_SPLIT
  frameAnimCacheRef       <- newIORef (Map.empty :: Map.Map LLUUID Bool)
  avatarJointOverridesRef <- newIORef (Map.empty :: Map.Map LLUUID (Map.Map Int (V3 Float)))
  overrideDiagLoggedRef   <- newIORef (Set.empty :: Set.Set (MeshBuffersH, LLUUID))
  -- S1 palette-delta owned state (OPENGIRL_PALSKIN_HOLD). All render-thread owned.
  parentCacheRef          <- newIORef (Map.empty :: Map.Map Word32 (Maybe SceneObject))
  parentGenRef            <- newIORef (0 :: Word64)   -- 0 = unpopulated; first frame builds
  holdCountRef            <- newIORef (0 :: Int)
  memoHitRef              <- newIORef (0 :: Int)
  rehomeHitRef            <- newIORef (0 :: Int)
  rehomeInvalRef          <- newIORef (0 :: Int)
  holdOracleBuf           <- mallocBytes (numBones * 16 * sizeOf (undefined :: Float)) :: IO (Ptr Float)
  holdOraclePos           <- mallocBytes (numBones * 3  * sizeOf (undefined :: Float)) :: IO (Ptr Float)
  holdOracleRot           <- mallocBytes (numBones * 4  * sizeOf (undefined :: Float)) :: IO (Ptr Float)
  holdOracleDriftRef      <- newIORef (0 :: Int)
  holdOracleCheckedRef    <- newIORef (0 :: Int)
  holdOracleMaxDiffRef    <- newIORef (0.0 :: Float)
  -- S3 palette-dirty producer owned state (OPENGIRL_PALDIRTY). All render-thread owned.
  priorPushWMRef          <- newIORef (Map.empty :: Map.Map LLUUID (Ptr Float))
  palDirtyAvatarsRef      <- newIORef (0 :: Int)
  palDirtyJointsRef       <- newIORef (0 :: Int)
  palDirtyTotalRef        <- newIORef (0 :: Int)
  palDirtyRangesRef       <- newIORef (0 :: Int)
  palDirtyOracleBuf       <- mallocBytes (numBones * 16 * sizeOf (undefined :: Float)) :: IO (Ptr Float)
  palDirtyOracleDriftRef  <- newIORef (0 :: Int)
  palDirtyOracleCheckedRef <- newIORef (0 :: Int)
  palDirtyOracleMaxDiffRef <- newIORef (0.0 :: Float)
  avatarRootDzRef         <- newIORef (Map.empty :: Map.Map LLUUID Float)
  pure $! PaletteEngineCtx
    { peBonePalettePtr          = bonePalettePtr
    , peWmScratchPos            = wmScratchPos
    , peWmScratchRot            = wmScratchRot
    , peNumBones                = numBones
    , peBonePaletteSize         = bonePaletteSize
    , peWorldMatsBufSize        = worldMatsBufSize
    , peFrameStampRef           = frameStampRef
    , peFrameAvatarCtxRef       = frameAvatarCtxRef
    , peFrameUpdatedRestWRef    = frameUpdatedRestWRef
    , peFrameAnimCacheRef       = frameAnimCacheRef
    , peAvatarJointOverridesRef = avatarJointOverridesRef
    , peOverrideDiagLoggedRef   = overrideDiagLoggedRef
    , peAvatarWorldMatsBufRef   = avatarWorldMatsBufRef
    , peAvatarRestWPaletteRef   = avatarRestWPaletteRef
    , peMeshInvBindRef          = meshInvBindRef
    , pePerMeshPaletteCache     = perMeshPaletteCache
    , peShoulderAnimCache       = shoulderAnimCache
    , peAvatarDistortionsRef    = avatarDistortionsRef
    , peAnimatedAvatarSetRef    = animatedAvatarSetRef
    , peAvatarAnimStateRef      = avatarAnimStateRef
    , peParentCacheRef          = parentCacheRef
    , peParentGenRef            = parentGenRef
    , peHoldCountRef            = holdCountRef
    , peMemoHitRef              = memoHitRef
    , peRehomeHitRef            = rehomeHitRef
    , peRehomeInvalRef          = rehomeInvalRef
    , peHoldOracleBuf           = holdOracleBuf
    , peHoldOraclePos           = holdOraclePos
    , peHoldOracleRot           = holdOracleRot
    , peHoldOracleDriftRef      = holdOracleDriftRef
    , peHoldOracleCheckedRef    = holdOracleCheckedRef
    , peHoldOracleMaxDiffRef    = holdOracleMaxDiffRef
    , pePriorPushWMRef          = priorPushWMRef
    , pePalDirtyAvatarsRef      = palDirtyAvatarsRef
    , pePalDirtyJointsRef       = palDirtyJointsRef
    , pePalDirtyTotalRef        = palDirtyTotalRef
    , pePalDirtyRangesRef       = palDirtyRangesRef
    , pePalDirtyOracleBuf       = palDirtyOracleBuf
    , pePalDirtyOracleDriftRef  = palDirtyOracleDriftRef
    , pePalDirtyOracleCheckedRef = palDirtyOracleCheckedRef
    , pePalDirtyOracleMaxDiffRef = palDirtyOracleMaxDiffRef
    , peAvatarRootDzRef         = avatarRootDzRef
    }

-- | Tear down the off-heap allocations owned by the Ctx. Does NOT
-- free anything reachable through 'peAvatarWorldMatsBufRef' or
-- 'pePerMeshPaletteCache' — those are released by the render-thread
-- TP/cleanup paths (see the @paletteInvalidQueueRef@ landmine above).
{-# INLINE destroyPaletteEngine #-}
destroyPaletteEngine :: PaletteEngineCtx -> IO ()
destroyPaletteEngine PaletteEngineCtx{..} = do
  free peBonePalettePtr
  free peWmScratchPos
  free peWmScratchRot
  free peHoldOracleBuf
  free peHoldOraclePos
  free peHoldOracleRot
  free pePalDirtyOracleBuf

-- ----------------------------------------------------------------------------
-- World-matrix computation
-- ----------------------------------------------------------------------------

-- | Compute animated world matrices directly into off-heap buffer
-- (row-major). Replaces @computeAnimatedWorldMatrices + pokeWorldMats@.
-- Eliminates ~42KB\/avatar of boxed Vector allocation per frame.
-- Scale propagation: @worldPos = parentPos + quatRotate(parentRot, localPos * parentScale)@
-- This matches @computeAnimatedWorldMatrices@ exactly. Returns 'True'
-- if any pose has substantial weight (>0.01).
{-# INLINABLE computeAndPokeWorldMatrices #-}
computeAndPokeWorldMatrices
  :: Ptr Float                 -- ^ output: numBones × 16 floats, row-major
  -> Ptr Float                 -- ^ scratch: per-joint worldPos (3 floats)
  -> Ptr Float                 -- ^ scratch: per-joint worldRot (4 floats)
  -> AvatarDistortions
  -> V.Vector JointPose
  -> Map.Map Int (V3 Float)    -- ^ joint-position overrides
  -> IO Bool
computeAndPokeWorldMatrices outPtr posScrP rotScrP distortions poses jointOverrides = do
  let skel = defaultSkeleton
      n = V.length skel
      distScales = adScales distortions
      distOffsets = adOffsets distortions
  -- chest-above-head fix arc: CV joints (idx >= cvBaseStart=133)
  -- get per-axis base scale from 'cvBaseScales' (canonical SL
  -- collision_volume scales from avatar_skeleton.xml). The CV
  -- invBind has a baked-in 1/cv_scale factor; multiplying by
  -- cv_scale here gives unit net scale → vertices skinned to
  -- CVs render at correct size.
  substantialRef <- newIORef False
  forM_ [0..n-1] $ \i -> do
    let j = skel V.! i
        V3 dx dy dz = distScales V.! i
        V3 bsx bsy bsz =
          if i >= cvBaseStart
            then cvBaseScales V.! (i - cvBaseStart)
            else V3 1.0 1.0 1.0
        !sx = bsx+dx; !sy = bsy+dy; !sz = bsz+dz
        vpOffset = distOffsets V.! i
        jp = poses V.! i
        -- Chest-above-head fix: alt_inverse_bind_matrix LOCAL position
        -- override takes precedence over jpPosition AND jdRestPos+vpOffset.
        -- Mirrors FS LLJoint::setPosition apply_attachment_overrides path
        -- (lljoint.cpp:336-360) where overrides win over animation pos.
        !(V3 lpx lpy lpz) = case Map.lookup i jointOverrides of
              Just override -> override
              Nothing -> case jpPosition jp of
                Just p  -> p
                Nothing -> jdRestPos j + vpOffset
        !(Quaternion aqw (V3 aqx aqy aqz)) = jpRotation jp
        !parentIdx = jdParent j
        !base = i * 16
    when (jpWeight jp > 0.01) $ writeIORef substantialRef True
    if parentIdx < 0
      then do
        -- Root joint: worldPos = localPos, worldRot = animRot
        pokeElemOff posScrP (i*3) lpx
        pokeElemOff posScrP (i*3+1) lpy
        pokeElemOff posScrP (i*3+2) lpz
        pokeElemOff rotScrP (i*4) aqw
        pokeElemOff rotScrP (i*4+1) aqx
        pokeElemOff rotScrP (i*4+2) aqy
        pokeElemOff rotScrP (i*4+3) aqz
        -- Matrix: T * R * S (quat->rot, distortion scale, localPos translation)
        let !x2 = aqx+aqx; !y2 = aqy+aqy; !z2 = aqz+aqz
            !xx = aqx*x2; !xy = aqx*y2; !xz = aqx*z2
            !yy = aqy*y2; !yz = aqy*z2; !zz = aqz*z2
            !wx = aqw*x2; !wy = aqw*y2; !wz = aqw*z2
        pokeElemOff outPtr (base+0) ((1-yy-zz)*sx)
        pokeElemOff outPtr (base+1) ((xy-wz)*sy)
        pokeElemOff outPtr (base+2) ((xz+wy)*sz)
        pokeElemOff outPtr (base+3) lpx
        pokeElemOff outPtr (base+4) ((xy+wz)*sx)
        pokeElemOff outPtr (base+5) ((1-xx-zz)*sy)
        pokeElemOff outPtr (base+6) ((yz-wx)*sz)
        pokeElemOff outPtr (base+7) lpy
        pokeElemOff outPtr (base+8) ((xz-wy)*sx)
        pokeElemOff outPtr (base+9) ((yz+wx)*sy)
        pokeElemOff outPtr (base+10) ((1-xx-yy)*sz)
        pokeElemOff outPtr (base+11) lpz
        pokeElemOff outPtr (base+12) 0
        pokeElemOff outPtr (base+13) 0
        pokeElemOff outPtr (base+14) 0
        pokeElemOff outPtr (base+15) 1
      else do
        -- Child joint: read parent worldPos/worldRot from scratch
        !ppx <- peekElemOff posScrP (parentIdx*3)
        !ppy <- peekElemOff posScrP (parentIdx*3+1)
        !ppz <- peekElemOff posScrP (parentIdx*3+2)
        !prw <- peekElemOff rotScrP (parentIdx*4)
        !prx <- peekElemOff rotScrP (parentIdx*4+1)
        !pry <- peekElemOff rotScrP (parentIdx*4+2)
        !prz <- peekElemOff rotScrP (parentIdx*4+3)
        -- worldRot = quatMul(parentRot, animRot)
        let !wqw = prw*aqw - prx*aqx - pry*aqy - prz*aqz
            !wqx = prw*aqx + prx*aqw + pry*aqz - prz*aqy
            !wqy = prw*aqy - prx*aqz + pry*aqw + prz*aqx
            !wqz = prw*aqz + prx*aqy - pry*aqx + prz*aqw
        pokeElemOff rotScrP (i*4) wqw
        pokeElemOff rotScrP (i*4+1) wqx
        pokeElemOff rotScrP (i*4+2) wqy
        pokeElemOff rotScrP (i*4+3) wqz
        -- worldPos = parentPos + quatRotate(parentRot, localPos * parentScale)
        -- Scale child offset by PARENT's local scale (matches computeAnimatedWorldMatrices)
        let V3 pdx pdy pdz = distScales V.! parentIdx
            !psx = 1+pdx; !psy = 1+pdy; !psz = 1+pdz
            !slpx = lpx*psx; !slpy = lpy*psy; !slpz = lpz*psz
            !tx = 2*(pry*slpz - prz*slpy)
            !ty = 2*(prz*slpx - prx*slpz)
            !tz = 2*(prx*slpy - pry*slpx)
            !wpx = ppx + slpx + prw*tx + (pry*tz - prz*ty)
            !wpy = ppy + slpy + prw*ty + (prz*tx - prx*tz)
            !wpz = ppz + slpz + prw*tz + (prx*ty - pry*tx)
        -- Store SCALED worldPos in scratch (children need it for correct chain)
        pokeElemOff posScrP (i*3) wpx
        pokeElemOff posScrP (i*3+1) wpy
        pokeElemOff posScrP (i*3+2) wpz
        -- Fix R (2026-09-15): collision volumes carry a canonical REST ROTATION
        -- ('Viewer.Skeleton.cvRestRot'). Compose it on the RIGHT of the chain
        -- rotation and BEFORE scale, so the CV's transform is
        --   T(worldPos) * R(chain) * R(rest) * S(scale).
        -- The SCRATCH quaternion above deliberately keeps the UNcomposed chain
        -- value: it is the parent-chain carrier, and no joint is parented to a
        -- collision volume, so nothing reads it. Identity quaternion (the
        -- OPENGIRL_CV_REST_ROT=0 arm, and all 13 canonically-unrotated volumes)
        -- reproduces the pre-Fix-R bytes exactly.
        let !isCvJ = i >= cvBaseStart
            !(V4 crw crx cry crz) =
              if isCvJ then cvRestRot V.! (i - cvBaseStart) else V4 1 0 0 0
            !mqw = if isCvJ then wqw*crw - wqx*crx - wqy*cry - wqz*crz else wqw
            !mqx = if isCvJ then wqw*crx + wqx*crw + wqy*crz - wqz*cry else wqx
            !mqy = if isCvJ then wqw*cry - wqx*crz + wqy*crw + wqz*crx else wqy
            !mqz = if isCvJ then wqw*crz + wqx*cry - wqy*crx + wqz*crw else wqz
        -- Matrix: T(worldPos) * R(worldRot) * S(localScale)
        let !x2 = mqx+mqx; !y2 = mqy+mqy; !z2 = mqz+mqz
            !xx = mqx*x2; !xy = mqx*y2; !xz = mqx*z2
            !yy = mqy*y2; !yz = mqy*z2; !zz = mqz*z2
            !wx = mqw*x2; !wy = mqw*y2; !wz = mqw*z2
        pokeElemOff outPtr (base+0) ((1-yy-zz)*sx)
        pokeElemOff outPtr (base+1) ((xy-wz)*sy)
        pokeElemOff outPtr (base+2) ((xz+wy)*sz)
        pokeElemOff outPtr (base+3) wpx
        pokeElemOff outPtr (base+4) ((xy+wz)*sx)
        pokeElemOff outPtr (base+5) ((1-xx-zz)*sy)
        pokeElemOff outPtr (base+6) ((yz-wx)*sz)
        pokeElemOff outPtr (base+7) wpy
        pokeElemOff outPtr (base+8) ((xz-wy)*sx)
        pokeElemOff outPtr (base+9) ((yz+wx)*sy)
        pokeElemOff outPtr (base+10) ((1-xx-yy)*sz)
        pokeElemOff outPtr (base+11) wpz
        pokeElemOff outPtr (base+12) 0
        pokeElemOff outPtr (base+13) 0
        pokeElemOff outPtr (base+14) 0
        pokeElemOff outPtr (base+15) 1
  readIORef substantialRef

-- | Compute distorted rest-pose matrices directly into off-heap buffer.
-- No rotation chain, just scale+translate (rest pose = identity rotation).
-- Scale propagation: @worldPos = parentPos + localPos * parentScale@.
-- This matches 'computeDistortedRest' exactly.
{-# INLINABLE computeDistortedRestDirect #-}
computeDistortedRestDirect
  :: Ptr Float                 -- ^ output buffer
  -> Ptr Float                 -- ^ scratch worldPos buffer
  -> AvatarDistortions
  -> Map.Map Int (V3 Float)    -- ^ joint-position overrides
  -> IO ()
computeDistortedRestDirect outPtr posScrP distortions jointOverrides = do
  let skel = defaultSkeleton
      n = V.length skel
      distScales = adScales distortions
      distOffsets = adOffsets distortions
  forM_ [0..n-1] $ \i -> do
    let j = skel V.! i
        V3 dx dy dz = distScales V.! i
        V3 bsx bsy bsz =
          if i >= cvBaseStart
            then cvBaseScales V.! (i - cvBaseStart)
            else V3 1.0 1.0 1.0
        !sx = bsx+dx; !sy = bsy+dy; !sz = bsz+dz
        offset = distOffsets V.! i
        -- Chest-above-head fix: per-joint LOCAL override takes precedence.
        !(V3 lpx lpy lpz) = case Map.lookup i jointOverrides of
              Just override -> override
              Nothing -> jdRestPos j + offset
        !parentIdx = jdParent j
        !base = i * 16
    -- worldPos = parentWorldPos + localPos * parentScale (matches computeDistortedRest)
    (!wpx, !wpy, !wpz) <- if parentIdx < 0
      then pure (lpx, lpy, lpz)
      else do
        !px <- peekElemOff posScrP (parentIdx*3)
        !py <- peekElemOff posScrP (parentIdx*3+1)
        !pz <- peekElemOff posScrP (parentIdx*3+2)
        let V3 pdx pdy pdz = distScales V.! parentIdx
            !psx = 1+pdx; !psy = 1+pdy; !psz = 1+pdz
        pure (px+lpx*psx, py+lpy*psy, pz+lpz*psz)
    -- Store SCALED worldPos in scratch (children need it for correct chain)
    pokeElemOff posScrP (i*3) wpx
    pokeElemOff posScrP (i*3+1) wpy
    pokeElemOff posScrP (i*3+2) wpz
    -- Matrix: T(worldPos) * R(cvRest) * S(localScale). The rest POSE rotation is
    -- identity (no animation here), but Fix R (2026-09-15) gives the 13 rotated
    -- collision volumes their canonical REST rotation
    -- ('Viewer.Skeleton.cvRestRot'), applied before scale exactly as in
    -- 'computeAndPokeWorldMatrices'. An identity quaternion -- every standard
    -- bone, the 13 unrotated volumes, and the whole OPENGIRL_CV_REST_ROT=0 arm
    -- -- expands to the old diagonal byte-for-byte.
    let !(V4 crw crx cry crz) =
          if i >= cvBaseStart then cvRestRot V.! (i - cvBaseStart) else V4 1 0 0 0
        !cx2 = crx+crx; !cy2 = cry+cry; !cz2 = crz+crz
        !cxx = crx*cx2; !cxy = crx*cy2; !cxz = crx*cz2
        !cyy = cry*cy2; !cyz = cry*cz2; !czz = crz*cz2
        !cwx = crw*cx2; !cwy = crw*cy2; !cwz = crw*cz2
    pokeElemOff outPtr (base+0) ((1-cyy-czz)*sx)
    pokeElemOff outPtr (base+1) ((cxy-cwz)*sy)
    pokeElemOff outPtr (base+2) ((cxz+cwy)*sz)
    pokeElemOff outPtr (base+3) wpx
    pokeElemOff outPtr (base+4) ((cxy+cwz)*sx)
    pokeElemOff outPtr (base+5) ((1-cxx-czz)*sy)
    pokeElemOff outPtr (base+6) ((cyz-cwx)*sz)
    pokeElemOff outPtr (base+7) wpy
    pokeElemOff outPtr (base+8) ((cxz-cwy)*sx)
    pokeElemOff outPtr (base+9) ((cyz+cwx)*sy)
    pokeElemOff outPtr (base+10) ((1-cxx-cyy)*sz)
    pokeElemOff outPtr (base+11) wpz
    pokeElemOff outPtr (base+12) 0
    pokeElemOff outPtr (base+13) 0
    pokeElemOff outPtr (base+14) 0
    pokeElemOff outPtr (base+15) 1

-- | Poke a 'V.Vector' of @M44 Float@ into an off-heap buffer (row-major).
{-# INLINE pokeWorldMats #-}
pokeWorldMats :: Ptr Float -> V.Vector (M44 Float) -> IO ()
pokeWorldMats ptr mats = V.iforM_ mats $ \i mat -> do
  let V4 (V4 a00 a01 a02 a03) (V4 a10 a11 a12 a13)
         (V4 a20 a21 a22 a23) (V4 a30 a31 a32 a33) = mat
      base = i * 16
  pokeElemOff ptr (base+0)  a00; pokeElemOff ptr (base+1)  a01
  pokeElemOff ptr (base+2)  a02; pokeElemOff ptr (base+3)  a03
  pokeElemOff ptr (base+4)  a10; pokeElemOff ptr (base+5)  a11
  pokeElemOff ptr (base+6)  a12; pokeElemOff ptr (base+7)  a13
  pokeElemOff ptr (base+8)  a20; pokeElemOff ptr (base+9)  a21
  pokeElemOff ptr (base+10) a22; pokeElemOff ptr (base+11) a23
  pokeElemOff ptr (base+12) a30; pokeElemOff ptr (base+13) a31
  pokeElemOff ptr (base+14) a32; pokeElemOff ptr (base+15) a33

-- | Peek a single 'M44' from an off-heap buffer (row-major).
{-# INLINE peekWorldMat #-}
peekWorldMat :: Ptr Float -> Int -> IO (M44 Float)
peekWorldMat ptr idx = do
  let base = idx * 16
  a00 <- peekElemOff ptr (base+0);  a01 <- peekElemOff ptr (base+1)
  a02 <- peekElemOff ptr (base+2);  a03 <- peekElemOff ptr (base+3)
  a10 <- peekElemOff ptr (base+4);  a11 <- peekElemOff ptr (base+5)
  a12 <- peekElemOff ptr (base+6);  a13 <- peekElemOff ptr (base+7)
  a20 <- peekElemOff ptr (base+8);  a21 <- peekElemOff ptr (base+9)
  a22 <- peekElemOff ptr (base+10); a23 <- peekElemOff ptr (base+11)
  a30 <- peekElemOff ptr (base+12); a31 <- peekElemOff ptr (base+13)
  a32 <- peekElemOff ptr (base+14); a33 <- peekElemOff ptr (base+15)
  pure $ V4 (V4 a00 a01 a02 a03) (V4 a10 a11 a12 a13)
            (V4 a20 a21 a22 a23) (V4 a30 a31 a32 a33)

-- | Get or allocate off-heap world matrix buffer for an avatar.
-- Allocates lazily and stores the pointer in
-- 'peAvatarWorldMatsBufRef'. The buffer is initialized to the
-- CV-SCALED rest pose ('defaultRestWorldMatricesCvScaled') on first
-- allocation — NOT identity: any consumer that copies this buffer out
-- before the first real solve (restW birth-fill / engine palette mint)
-- must see a valid rest pose. Identity CV slots render fitted-mesh
-- vertices at the invBind's baked 1/cv_scale ≈ 3-30x = the
-- giant-avatar explosion class (2026-07-02 fix). Buffers are released
-- elsewhere on the render thread (NEVER on the UDP thread — see
-- module-header landmine).
{-# INLINE getOrAllocWorldMatsBuf #-}
getOrAllocWorldMatsBuf :: PaletteEngineCtx -> LLUUID -> IO (Ptr Float)
getOrAllocWorldMatsBuf PaletteEngineCtx{..} avUUID = do
  bufs <- readIORef peAvatarWorldMatsBufRef
  case Map.lookup avUUID bufs of
    Just ptr -> pure ptr
    Nothing  -> do
      ptr <- mallocBytes peWorldMatsBufSize :: IO (Ptr Float)
      pokeWorldMats ptr defaultRestWorldMatricesCvScaled
      modifyIORef' peAvatarWorldMatsBufRef (Map.insert avUUID ptr)
      pure ptr

-- | S1 hold-path: probe the resident world-mats buffer WITHOUT allocating.
-- Returns 'Nothing' when the avatar has no buffer yet (e.g. an appearance
-- invalidation freed it) so the caller can fall back to 'getOrAllocWorldMatsBuf'
-- (which re-allocs the CV-scaled rest exactly as the legacy hold arm did). Same
-- read as 'getOrAllocWorldMatsBuf' minus the miss-path malloc — used so a held
-- avatar's fast-path pays exactly one map read, no CV-rest re-fill on the common
-- (resident) case.
{-# INLINE lookupWorldMatsBuf #-}
lookupWorldMatsBuf :: PaletteEngineCtx -> LLUUID -> IO (Maybe (Ptr Float))
lookupWorldMatsBuf PaletteEngineCtx{..} avUUID =
  Map.lookup avUUID <$> readIORef peAvatarWorldMatsBufRef

-- ----------------------------------------------------------------------------
-- S3 dirty-set producer (OPENGIRL_PALDIRTY)
-- ----------------------------------------------------------------------------
--
-- The palette slot index is 1:1 with the skeleton joint index (both the restW
-- palette and the vertex jointIndices index by skeleton global idx — see
-- 'writePaletteRestOnly'), so a dirty joint index maps DIRECTLY to a dirty
-- palette slot / range. All three helpers run on the RENDER THREAD only (never a
-- SkinWorkerPool worker) — they touch the per-avatar snapshot IORef + off-heap
-- buffers, which the safety rails forbid workers from touching.

-- | S3: probe the per-avatar last-pushed world-mats snapshot. 'Nothing' ⇒ this
-- avatar has no snapshot yet (first frame, or a free site reset it) ⇒ the caller
-- takes the conservative all-dirty path.
{-# INLINE lookupPriorPushWM #-}
lookupPriorPushWM :: PaletteEngineCtx -> LLUUID -> IO (Maybe (Ptr Float))
lookupPriorPushWM PaletteEngineCtx{..} avUUID =
  Map.lookup avUUID <$> readIORef pePriorPushWMRef

-- | S3: seed the snapshot with a FULL copy of the freshly-solved world mats
-- (numBones × 16 floats). Allocates the off-heap buffer on first use for this
-- avatar (recorded in 'pePriorPushWMRef' so the three render-thread B3 free sites
-- release it), else refreshes the existing buffer in place. Called on the
-- conservative all-dirty path (first frame after a (re)registration).
{-# INLINE seedPriorPushWMFull #-}
seedPriorPushWMFull :: PaletteEngineCtx -> LLUUID -> Ptr Float -> IO ()
seedPriorPushWMFull PaletteEngineCtx{..} avUUID wmPtr = do
  m <- readIORef pePriorPushWMRef
  pp <- case Map.lookup avUUID m of
    Just p  -> pure p
    Nothing -> do
      p <- mallocBytes (peNumBones * 16 * sizeOf (undefined :: Float)) :: IO (Ptr Float)
      modifyIORef' pePriorPushWMRef (Map.insert avUUID p)
      pure p
  copyBytes pp wmPtr (peNumBones * 16 * sizeOf (undefined :: Float))

-- | S3: update the snapshot at the DIRTY slots only — the clean slots already
-- equal the current world mats by definition (that is why they are clean), so a
-- 16-word memcpy per dirty joint converges the whole snapshot to @wmPtr@.
{-# INLINE updatePriorPushWMDirty #-}
updatePriorPushWMDirty :: Ptr Float -> Ptr Float -> [Int] -> IO ()
updatePriorPushWMDirty pp wmPtr dirty =
  let !es = sizeOf (undefined :: Float)
  in forM_ dirty $ \gi ->
       copyBytes (pp    `plusPtr` (gi * 16 * es))
                 (wmPtr `plusPtr` (gi * 16 * es))
                 (16 * es)

-- | S3 dirty-joint producer. BITWISE (Word32) compare of each joint's 16-word
-- world matrix in @curPtr@ (freshly solved this frame) vs @priorPtr@ (the
-- last-pushed snapshot). Bitwise per design decision #1: lossless exactly (a
-- truly-static joint is bit-stable ⇒ never dirty; an nlerp-jittering joint is
-- dirty every frame ⇒ correctly re-written). Ancestor propagation is captured for
-- FREE — a child whose local pose is unchanged but whose ancestor moved has a
-- changed world matrix, so it compares dirty automatically (no explicit
-- @OR dirty[parent]@ pass needed on the output). Distortion / override / CV-scale
-- changes are likewise captured, since they all alter the output matrix.
--
-- Returns @(dirty joint indices ASCENDING, lo, hi, contiguous-run count)@. Empty
-- dirty set ⇒ @([], maxBound, -1, 0)@ (the zero-dirty skip — upload nothing).
{-# INLINE computeDirtyJoints #-}
computeDirtyJoints :: Ptr Float -> Ptr Float -> Int -> IO ([Int], Int, Int, Int)
computeDirtyJoints curPtr priorPtr numBones = loop (numBones - 1) [] maxBound (-1) 0 False
  where
    !curW   = castPtr curPtr   :: Ptr Word32
    !priorW = castPtr priorPtr :: Ptr Word32
    -- Does joint gi differ in ANY of its 16 words? Early-exits on the first diff.
    jointDirty !gi = go (gi * 16)
      where !end = gi * 16 + 16
            go !k | k >= end  = pure False
                  | otherwise = do
                      a <- peekElemOff curW k
                      b <- peekElemOff priorW k
                      if a /= b then pure True else go (k + 1)
    -- Iterate high→low; cons builds the list ascending. A new contiguous run
    -- starts at a dirty joint whose higher neighbour (i+1) was NOT dirty.
    loop !i !acc !lo !hi !runs !prevDirty
      | i < 0     = pure (acc, lo, hi, runs)
      | otherwise = do
          d <- jointDirty i
          if d
            then loop (i - 1) (i : acc) (min lo i) (max hi i)
                      (if prevDirty then runs else runs + 1) True
            else loop (i - 1) acc lo hi runs False

-- | Compute distorted rest world matrices from visual param distortions.
-- Matches Firestorm: parent scale propagates to child positions
-- (@mScaleChildOffset = true@ in @LLJoint::init@). Child local offsets
-- are component-wise scaled by parent scale before accumulation.
{-# INLINABLE computeDistortedRest #-}
computeDistortedRest :: AvatarDistortions -> V.Vector (M44 Float)
computeDistortedRest distortions = matrices
  where
    skel = defaultSkeleton
    distScales = adScales distortions
    distOffsets = adOffsets distortions
    -- Local scale for joint at index i: 1 + VP delta
    jointScale i =
      let V3 x y z = distScales V.! i
      in V3 (1+x) (1+y) (1+z)
    -- Matrix-diagonal scale: CV joints get their fitted-mesh base scale
    -- (invBind bakes ~1/cv_scale; see 'cvBaseScales') + VP delta, bones
    -- get 1 + VP delta. Mirrors 'computeDistortedRestDirect' exactly —
    -- child-offset PROPAGATION stays 'jointScale' (1 + delta) in both.
    matScale i =
      let V3 x y z = distScales V.! i
          V3 bx by bz =
            if i >= cvBaseStart
              then cvBaseScales V.! (i - cvBaseStart)
              else V3 1.0 1.0 1.0
      in V3 (bx+x) (by+y) (bz+z)
    -- Step 1: world positions — scaleChildOffset: scale child offset by parent scale
    worldPos = V.generate (V.length skel) $ \i ->
      let j = skel V.! i
          offset = distOffsets V.! i
          localPos = jdRestPos j + offset
      in if jdParent j < 0 then localPos
         else let parentSc = jointScale (jdParent j)
              in (worldPos V.! jdParent j) + (localPos * parentSc)
    -- Step 2: world matrices — T(worldPos) * R(cvRest) * S(matScale).
    -- Fix R (2026-09-15): mirrors 'computeDistortedRestDirect'. Identity
    -- quaternion (every bone, the 13 unrotated volumes, the
    -- OPENGIRL_CV_REST_ROT=0 arm) reproduces the old diagonal exactly.
    matrices = V.generate (V.length skel) $ \i ->
      let V3 sx sy sz = matScale i
          V3 px py pz = worldPos V.! i
          V4 crw crx cry crz =
            if i >= cvBaseStart then cvRestRot V.! (i - cvBaseStart) else V4 1 0 0 0
          x2 = crx+crx; y2 = cry+cry; z2 = crz+crz
          xx = crx*x2; xy = crx*y2; xz = crx*z2
          yy = cry*y2; yz = cry*z2; zz = crz*z2
          wx = crw*x2; wy = crw*y2; wz = crw*z2
      in V4 (V4 ((1-yy-zz)*sx) ((xy-wz)*sy)   ((xz+wy)*sz)   px)
            (V4 ((xy+wz)*sx)   ((1-xx-zz)*sy) ((yz-wx)*sz)   py)
            (V4 ((xz-wy)*sx)   ((yz+wx)*sy)   ((1-xx-yy)*sz) pz)
            (V4 0 0 0 1)

-- ----------------------------------------------------------------------------
-- Palette builders
-- ----------------------------------------------------------------------------

-- | Resolve joint names → @(globalIndex, invBind)@ pairs once, cache for reuse.
{-# INLINE resolveJointPairs #-}
resolveJointPairs :: [String] -> [M44 Float] -> [(Int, M44 Float)]
resolveJointPairs jointNames invBinds =
  [ (globalIdx, invBind)
  | (name, invBind) <- zip jointNames invBinds
  , Just globalIdx <- [lookupJointIndex name]
  , globalIdx < skeletonBoneCount
  ]

-- | Fast palette write using off-heap world matrices and precomputed
-- @(index, invBind)@ pairs. Reads world matrices from off-heap
-- @Ptr Float@ (row-major), no boxed Vector access.
{-# INLINE writePaletteFast #-}
writePaletteFast :: Ptr Float -> Ptr Float -> [(Int, M44 Float)] -> IO ()
writePaletteFast ptr worldMatsPtr pairs =
  forM_ pairs $ \(globalIdx, invBind) -> do
    -- Peek world matrix from off-heap buffer (row-major)
    let wbase = globalIdx * 16
    w00 <- peekElemOff worldMatsPtr (wbase+0)
    w01 <- peekElemOff worldMatsPtr (wbase+1)
    w02 <- peekElemOff worldMatsPtr (wbase+2)
    w03 <- peekElemOff worldMatsPtr (wbase+3)
    w10 <- peekElemOff worldMatsPtr (wbase+4)
    w11 <- peekElemOff worldMatsPtr (wbase+5)
    w12 <- peekElemOff worldMatsPtr (wbase+6)
    w13 <- peekElemOff worldMatsPtr (wbase+7)
    w20 <- peekElemOff worldMatsPtr (wbase+8)
    w21 <- peekElemOff worldMatsPtr (wbase+9)
    w22 <- peekElemOff worldMatsPtr (wbase+10)
    w23 <- peekElemOff worldMatsPtr (wbase+11)
    w30 <- peekElemOff worldMatsPtr (wbase+12)
    w31 <- peekElemOff worldMatsPtr (wbase+13)
    w32 <- peekElemOff worldMatsPtr (wbase+14)
    w33 <- peekElemOff worldMatsPtr (wbase+15)
    let restW = V4 (V4 w00 w01 w02 w03) (V4 w10 w11 w12 w13)
                   (V4 w20 w21 w22 w23) (V4 w30 w31 w32 w33)
        bone = restW !*! invBind
        V4 (V4 a00 a01 a02 a03)
           (V4 a10 a11 a12 a13)
           (V4 a20 a21 a22 a23)
           (V4 a30 a31 a32 a33) = bone
        base = globalIdx * 16
    -- Write column-major to palette buffer
    pokeElemOff ptr (base+0)  a00
    pokeElemOff ptr (base+1)  a10
    pokeElemOff ptr (base+2)  a20
    pokeElemOff ptr (base+3)  a30
    pokeElemOff ptr (base+4)  a01
    pokeElemOff ptr (base+5)  a11
    pokeElemOff ptr (base+6)  a21
    pokeElemOff ptr (base+7)  a31
    pokeElemOff ptr (base+8)  a02
    pokeElemOff ptr (base+9)  a12
    pokeElemOff ptr (base+10) a22
    pokeElemOff ptr (base+11) a32
    pokeElemOff ptr (base+12) a03
    pokeElemOff ptr (base+13) a13
    pokeElemOff ptr (base+14) a23
    pokeElemOff ptr (base+15) a33

-- ----------------------------------------------------------------------------
-- GPU-skinning rework (OPENGIRL_GPU_SKIN_SPLIT) — split scatter functions.
-- The legacy palette bakes bone = restW !*! invBind per (avatar,mesh) on the CPU
-- (writePaletteFast above). The split moves the per-mesh invBind into a separate
-- SSBO the shader reads, so the CPU palette is restW-only + per-AVATAR (shared),
-- killing palMs + the joint-overflow. These two writers produce the inputs; the
-- GPU multiplies restW[j] × invBind[j]. Both poke COLUMN-MAJOR byte-identical to
-- writePaletteFast:559-574 (blocker B6). Non-pair slots are left IDENTITY by the
-- caller's identity-init so restW(=I)×invBind(=I)=I matches legacy (blocker B1).
-- Validated by _gpu_skin_math_check.hs (B1/B6 + discriminating controls).
-- ----------------------------------------------------------------------------

-- | Poke an M44 into a palette buffer slot COLUMN-MAJOR, byte-identical to the
-- writePaletteFast bone-poke (PaletteEngine.hs:559-574): out[base+0]=a00,
-- +1=a10, +2=a20, +3=a30, +4=a01, ... (columns). Shared by both split writers.
{-# INLINE pokeM44ColMajor #-}
pokeM44ColMajor :: Ptr Float -> Int -> M44 Float -> IO ()
pokeM44ColMajor ptr base
  (V4 (V4 a00 a01 a02 a03)
      (V4 a10 a11 a12 a13)
      (V4 a20 a21 a22 a23)
      (V4 a30 a31 a32 a33)) = do
  pokeElemOff ptr (base+0)  a00
  pokeElemOff ptr (base+1)  a10
  pokeElemOff ptr (base+2)  a20
  pokeElemOff ptr (base+3)  a30
  pokeElemOff ptr (base+4)  a01
  pokeElemOff ptr (base+5)  a11
  pokeElemOff ptr (base+6)  a21
  pokeElemOff ptr (base+7)  a31
  pokeElemOff ptr (base+8)  a02
  pokeElemOff ptr (base+9)  a12
  pokeElemOff ptr (base+10) a22
  pokeElemOff ptr (base+11) a32
  pokeElemOff ptr (base+12) a03
  pokeElemOff ptr (base+13) a13
  pokeElemOff ptr (base+14) a23
  pokeElemOff ptr (base+15) a33

-- ----------------------------------------------------------------------------
-- Crash breadcrumb (always-on, cheap) — AV-lineage section attribution
-- ----------------------------------------------------------------------------
-- A single off-heap Int poked at entry/exit of the per-frame restW palette poke
-- loop so a post-mortem AV dump can name the palette-write section. The
-- AV-lineage recon (0x7ffX_c0000000 mapped-arena-boundary class) flags the
-- palette poke loop as a suspect; this mirrors OpenGirl's crashPhasePtr
-- mechanism (an off-heap Int read from a process dump). The pointer address is
-- logged once at startup (palCrumbPtr, from the OpenGirl [ARENA] init log) so a
-- faulting-address dump can locate + read the value; the codes are distinctive
-- magic (0x0DAx) so a dump can also be scanned for the value without the address.
{-# NOINLINE palCrumbPtr #-}
palCrumbPtr :: Ptr Int
palCrumbPtr = unsafePerformIO $ do
  p <- mallocBytes (sizeOf (undefined :: Int))
  pokeElemOff p 0 (0 :: Int)
  pure p

-- ----------------------------------------------------------------------------
-- Fitted-mesh Fix-E diagnostic (OPENGIRL_FITMESH_DIAG=1, default-OFF, THROWAWAY)
-- ----------------------------------------------------------------------------
-- Two READ-ONLY instruments (prints only, NO behavior change) for the
-- fitted-mesh quality arc (_FITTED_MESH_AUDIT_PLAN_2026-07-06.md "Fix E"),
-- each logged ONCE per first-seen mesh UUID (deduped via 'fitMeshDiagSeenRef'):
--
--  (1) [FITMESH-ROUTE] — CV ROUTING ASSERT. For the mesh's joint set: total
--      joint count, how many names resolve into the CV range (133..158 =
--      cvBaseStart..cvBaseStart+25), and which names silently drop to Nothing
--      (a dropped CV name leaves IDENTITY in a slot the shader skins to = the
--      fitted-mesh "rides body not garment" class). Confirms the fixture
--      garment actually rides PEC/BELLY/BUTT before we chase deformation.
--
--  (2) [FITMESH-INVBIND] — * THE B-vs-C DECIDER. For each resolved CV joint,
--      the per-axis column magnitudes (||col0||,||col1||,||col2||) of the
--      upper-left 3x3 of that joint's inverse-bind matrix. Compare the BODY
--      mesh vs a GARMENT mesh on the SAME avatar at the SAME CV:
--        ratio(garment/body) ~= 1.0 for every CV  => both assets authored
--          against the same neutral. Fix B is a NO-OP for this content; the
--          poke-through is the alpha class => Fix C.
--        ratio constant /= 1.0                    => differential-neutral
--          mechanism CONFIRMED. Fix B is the fix AND this ratio IS the
--          per-axis correction factor Fix B applies.
--
-- Env-off => ZERO new work (callers guard with `when fitMeshDiagEnabled`).
-- Bounded: first-seen mesh only. Delete after the fixture session.
-- 2026-09-14 fitted-mesh arc shipped this DEFAULT-ON. 2026-09-19 (round 58): now DEFAULT-OFF,
-- opt-IN @OPENGIRL_FITMESH_DIAG=1@, because it was measured to cost the whole palReHome tail.
-- The instrument is first-seen-deduped in both dimensions (per mesh UUID, per
-- avatar census signature), so a whole session pays it a few hundred times, not
-- per frame. It was shipped default-OFF on 2026-07-07 and consequently NEVER RUN
-- for thirteen months (_VERTEXLANE_NIGHT_2026-08-12.md §2.3 rank 1).
-- MEASURED 2026-09-19 (round 58), four bounded 200 s legs, ONE binary, order-balanced
-- ON/OFF/OFF/ON, cold-path split armed in every leg, equal load (per-leg prInvN 3235/3243 vs
-- 3220/3219, avCount 250132/250250 vs 249940/249986):
--   prInvMs     6726 / 6694 ms  ->  325 / 372 ms      (p99.9 138.0 -> 6.5, max 1305.7 -> 43.6)
--   palRehomeMs 8060 / 8020 ms  -> 1690 / 1758 ms     (p99.9 141.4 -> 16.2, max 1315.5 -> 49.7)
--   totalMs     max 1258 / 1353 ->  284 / 275 ms, mean 33.61 -> 32.97, frames>300ms 4 -> 0
-- The cold-path split says where it goes: this instrument is 5.87-6.05 ms of the 6.0 ms cold
-- build (99.3-99.4 %), i.e. ~160x the 0.037 ms the same block costs without it. It walks every
-- joint of the mesh through FFI (joint-name getter + string map lookup) and emits ~35 lines per
-- mesh -- 39,785 and 39,761 lines, ~4 MB, per 200 s leg -- and the first-seen events land exactly
-- on the avatar-arrival bursts, so it owned EVERY frame over 300 ms.
-- Records: memory/_DC_FITMESH_TAIL_2026-09-19.md, memory/_DC_PALRH_MISS_PRICE_2026-09-19.md.
--
-- Honest note on the history: this was shipped default-OFF on 2026-07-07 and therefore never ran
-- for thirteen months, so the lesson recorded at the time was "make it default-ON". That lesson is
-- overridden here by a measurement, not by preference. Opt-in keeps the instrument reachable and
-- silent. If the fitted-mesh arc resumes, re-arm it deliberately AND move the joint walk plus its
-- printing OFF the render thread -- that is the real fix, and it is the direction the standing
-- directive points at anyway.
{-# NOINLINE fitMeshDiagEnabled #-}
fitMeshDiagEnabled :: Bool
fitMeshDiagEnabled =
  unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_FITMESH_DIAG")

{-# NOINLINE fitMeshDiagSeenRef #-}
fitMeshDiagSeenRef :: IORef (Set.Set LLUUID)
fitMeshDiagSeenRef = unsafePerformIO (newIORef Set.empty)

-- | Per-avatar census dedup: avatar -> last emitted signature. Re-emits only
-- when the avatar's distortion/override census actually changes (appearance
-- arrives late, overrides merge as meshes load), so a standing crowd is silent.
{-# NOINLINE fitMeshAvDiagSeenRef #-}
fitMeshAvDiagSeenRef :: IORef (Map.Map LLUUID (Int, Int, Int, Int, Int, Int))
fitMeshAvDiagSeenRef = unsafePerformIO (newIORef Map.empty)

-- | [FITMESH-AV] — does the wearer's SHAPE reach the collision volumes at all?
--
-- Fitted mesh is the only channel by which an SL shape slider reaches a rigged
-- garment: the 26 collision volumes (skeleton slots 133..158) carry per-axis
-- scale and position deltas decoded from the AvatarAppearance VisualParam array
-- ('Viewer.VisualParams'), and both the body and the clothing are skinned by the
-- SAME palette. If @cvScaled@/@cvMoved@ are 0 the garment cannot stretch to the
-- body, because nothing told it to.
--
-- @cvOvr@ is the count of collision volumes carrying an @alt_inverse_bind_matrix@
-- joint-position override. It matters because an override REPLACES the joint's
-- local position (see 'computeAndPokeWorldMatrices'), discarding that CV's
-- shape-driven @vpOffset@ — so a high @cvOvr@ with a high @cvMoved@ means the
-- shape delta is being computed and then thrown away for those volumes.
-- | The DELIVERED half of the census: read the avatar's actual world-matrix
-- buffer — the exact bytes the GPU skins with — and compare its 26 collision
-- volume slots against the neutral 'defaultRestWorldMatricesCvScaled'.
--
-- This is the measurement that distinguishes "the shape was decoded" from "the
-- shape arrived". @adScales@/@adOffsets@ are the INTENT; this is the RESULT.
-- Returns @(maxScaleRatioDeviation, maxOriginShiftMetres)@ over the CV slots.
--
-- Note it cannot differ between a body and a garment: the buffer is keyed by
-- avatarUUID alone ('getOrAllocWorldMatsBuf'), and every mesh of that avatar
-- multiplies THIS matrix by its own invBind. Shape reaches all of an avatar's
-- rigged meshes identically or not at all.
cvDeliveredDeviation :: Ptr Float -> IO (Float, Float)
cvDeliveredDeviation wmBuf = go cvBaseStart 0 0
  where
    go !i !accS !accD
      | i >= skeletonBoneCount = pure (accS, accD)
      | otherwise = do
          let b = i * 16
              V4 (V4 n00 _ _ n03) (V4 _ n11 _ n13) (V4 _ _ n22 n23) _ =
                defaultRestWorldMatricesCvScaled V.! i
          a00 <- peekElemOff wmBuf (b + 0)
          a11 <- peekElemOff wmBuf (b + 5)
          a22 <- peekElemOff wmBuf (b + 10)
          a03 <- peekElemOff wmBuf (b + 3)
          a13 <- peekElemOff wmBuf (b + 7)
          a23 <- peekElemOff wmBuf (b + 11)
          let nz v = if abs v > 1.0e-9 then v else 1.0
              r0 = abs (a00 / nz n00 - 1); r1 = abs (a11 / nz n11 - 1)
              r2 = abs (a22 / nz n22 - 1)
              dx = a03 - n03; dy = a13 - n13; dz = a23 - n23
              dm = sqrt (dx*dx + dy*dy + dz*dz)
          go (i + 1) (maximum [accS, r0, r1, r2]) (max accD dm)

logFitMeshAvatar :: LLUUID -> AvatarDistortions -> Map.Map Int (V3 Float) -> Ptr Float -> IO ()
logFitMeshAvatar avatarUUID d ovr wmBuf = do
  let ss = adScales d
      os = adOffsets d
      nz (V3 x y z) = abs x > 1.0e-6 || abs y > 1.0e-6 || abs z > 1.0e-6
      cvIdx = [cvBaseStart .. skeletonBoneCount - 1]
      cvScaled  = length [ () | i <- cvIdx, nz (ss V.! i) ]
      cvMoved   = length [ () | i <- cvIdx, nz (os V.! i) ]
      cvTouched = length [ () | i <- cvIdx, nz (ss V.! i) || nz (os V.! i) ]
      boneScaled = length [ () | i <- [0 .. cvBaseStart - 1], nz (ss V.! i) ]
      cvOvr = length [ () | i <- Map.keys ovr, i >= cvBaseStart ]
      amax v = maximum (0 : [ maximum [abs x, abs y, abs z]
                            | i <- cvIdx, let V3 x y z = v V.! i ])
      sig = (cvScaled, cvMoved, cvTouched, boneScaled, Map.size ovr, cvOvr)
  seen <- readIORef fitMeshAvDiagSeenRef
  when (Map.lookup avatarUUID seen /= Just sig) $ do
    modifyIORef' fitMeshAvDiagSeenRef (Map.insert avatarUUID sig)
    (delS, delD) <- if wmBuf == nullPtr then pure (-1, -1)
                                        else cvDeliveredDeviation wmBuf
    putStrLn $ "[FITMESH-AV] av=" ++ maskAvatarId (uuidToString avatarUUID)
            ++ " cvScaled=" ++ show cvScaled
            ++ " cvMoved=" ++ show cvMoved
            ++ " cvIdentity=" ++ show (length cvIdx - cvTouched)
            ++ " boneScaled=" ++ show boneScaled
            ++ " cvSmax=" ++ show (amax ss)
            ++ " cvOmax=" ++ show (amax os)
            ++ " ovr=" ++ show (Map.size ovr)
            ++ " cvOvr=" ++ show cvOvr
            ++ " delivSmax=" ++ show delS
            ++ " delivDmax=" ++ show delD
    hFlush stdout

-- | Emit the two Fix-E instruments for one first-seen mesh. Not exported; only
-- called under `when fitMeshDiagEnabled` at the first-seen invBind-extraction
-- build sites ('getOrBuildPaletteSlow' / 'ensureMeshInvBind'), where 'pairs' is
-- the resolved (globalIdx, invBind) list and 'skinP' is the raw skin info.
logFitMeshDiag :: LLUUID -> MeshBuffersH -> Ptr SkinInfoC -> [(Int, M44 Float)] -> IO ()
logFitMeshDiag meshUUID meshHandle skinP pairs = do
  seen <- readIORef fitMeshDiagSeenRef
  unless (Set.member meshUUID seen) $ do
    writeIORef fitMeshDiagSeenRef (Set.insert meshUUID seen)
    let mu8    = take 8 (uuidToString meshUUID)
        isCV i = i >= 133 && i <= 158   -- cvBaseStart .. cvBaseStart+25
    -- (1) routing assert — iterate the mesh's raw joint names via FFI.
    jcW <- mbGetSkinJointCount meshHandle
    let jc = fromIntegral jcW :: Int
    (cvCount, droppedRev) <- foldM (\(cvc, drp) i -> do
        nPtr <- if skinP == nullPtr
                  then pure nullPtr
                  else c_skin_info_get_joint_name skinP (fromIntegral i)
        if nPtr == nullPtr
          then pure (cvc, drp)
          else do
            nm <- peekCString nPtr
            case lookupJointIndex nm of
              Nothing  -> pure (cvc, nm : drp)
              Just idx -> pure (if isCV idx then cvc + 1 else cvc, drp)
      ) (0 :: Int, []) [0 .. jc - 1]
    putStrLn $ "[FITMESH-ROUTE] mesh=" ++ mu8
            ++ " joints=" ++ show jc
            ++ " cvJoints=" ++ show cvCount
            ++ " dropped=" ++ intercalate "," (take 8 (reverse droppedRev))
    -- (2) invBind CV-column magnitudes — one line per resolved CV joint.
    forM_ pairs $ \(idx, invBind) ->
      when (isCV idx) $ do
        let V4 (V4 a00 a01 a02 _)
               (V4 a10 a11 a12 _)
               (V4 a20 a21 a22 _)
               _ = invBind
            m0 = sqrt (a00*a00 + a10*a10 + a20*a20)
            m1 = sqrt (a01*a01 + a11*a11 + a21*a21)
            m2 = sqrt (a02*a02 + a12*a12 + a22*a22)
        putStrLn $ "[FITMESH-INVBIND] mesh=" ++ mu8
                ++ " joint=" ++ show idx
                ++ " colMags=" ++ show m0 ++ "," ++ show m1 ++ "," ++ show m2
    -- (3) [FITMESH-RES] — THE NEUTRAL-CHAIN RESIDUAL (2026-09-14).
    --
    -- The asset's @inverse_bind_matrix@ is the inverse of that joint's world
    -- matrix in the canonical neutral skeleton the creator authored against.
    -- Our neutral is 'defaultRestWorldMatricesCvScaled'. If the two agree then
    --     restW_neutral[j] * invBind[j] == IDENTITY
    -- exactly, for every joint, in every asset. Whatever it is NOT is the error
    -- our shader applies to every vertex weighted to that joint — no reference
    -- viewer and no oracle needed, because the asset carries the ground truth.
    --
    -- Reported per joint: per-axis scale (want 1,1,1), the residual ROTATION in
    -- DEGREES with its axis (want 0), and the residual TRANSLATION in metres
    -- (want 0). Collision volumes print individually because they are the fitted
    -- -mesh path; the 133 standard bones are aggregated into one CONTROL line,
    -- since a CV-vs-bone DIFFERENTIAL is exactly the mechanism that puts body
    -- through cloth (the fitted-mesh weight slider moves weight between them, so
    -- a garment and a body sample the two classes in different proportions).
    let resid idx invBind =
          let restW = defaultRestWorldMatricesCvScaled V.! idx
              V4 (V4 a00 a01 a02 a03)
                 (V4 a10 a11 a12 a13)
                 (V4 a20 a21 a22 a23)
                 _ = restW !*! invBind
              s0 = sqrt (a00*a00 + a10*a10 + a20*a20)
              s1 = sqrt (a01*a01 + a11*a11 + a21*a21)
              s2 = sqrt (a02*a02 + a12*a12 + a22*a22)
              nzd v = if v > 1.0e-9 then v else 1.0
              r00 = a00 / nzd s0; r10 = a10 / nzd s0; r20 = a20 / nzd s0
              r01 = a01 / nzd s1; r11 = a11 / nzd s1; r21 = a21 / nzd s1
              r02 = a02 / nzd s2; r12 = a12 / nzd s2; r22 = a22 / nzd s2
              cosA = max (-1) (min 1 ((r00 + r11 + r22 - 1) / 2))
              ang  = acos cosA * 180 / pi
              ux = r21 - r12; uy = r02 - r20; uz = r10 - r01
              un = sqrt (ux*ux + uy*uy + uz*uz)
              nu = nzd un
              -- dOrigin: how far the residual moves the JOINT'S OWN ORIGIN.
              -- A pure rotation residual about the joint leaves the origin
              -- fixed (dOrigin == 0) while still displacing every vertex at
              -- radius r by ~2*sin(ang/2)*r; a POSITION-table mismatch moves the
              -- origin. So dOrigin separates "wrong CV rest rotation" (ang>0,
              -- dOrigin~0) from "wrong CV rest position" (dOrigin>0). The raw
              -- translation column is about the WORLD origin and is not a
              -- displacement — do not read it as one.
              V4 (V4 _ _ _ px) (V4 _ _ _ py) (V4 _ _ _ pz) _ = restW
              ox = a00*px + a01*py + a02*pz + a03 - px
              oy = a10*px + a11*py + a12*pz + a13 - py
              oz = a20*px + a21*py + a22*pz + a23 - pz
              dorg = sqrt (ox*ox + oy*oy + oz*oz)
          in (s0, s1, s2, ang, ux/nu, uy/nu, uz/nu, dorg)
    forM_ pairs $ \(idx, invBind) ->
      when (isCV idx) $ do
        let (s0, s1, s2, ang, ux, uy, uz, tmag) = resid idx invBind
        putStrLn $ "[FITMESH-RES] mesh=" ++ mu8
                ++ " joint=" ++ show idx
                ++ " name=" ++ jdName (defaultSkeleton V.! idx)
                ++ " s=" ++ show s0 ++ "," ++ show s1 ++ "," ++ show s2
                ++ " rotDeg=" ++ show ang
                ++ " axis=" ++ show ux ++ "," ++ show uy ++ "," ++ show uz
                ++ " dOrigin=" ++ show tmag
    let boneRes = [ resid i m | (i, m) <- pairs, not (isCV i) ]
        angs    = [ a | (_,_,_,a,_,_,_,_) <- boneRes ]
        dts     = [ t | (_,_,_,_,_,_,_,t) <- boneRes ]
        mx xs   = if null xs then 0 else maximum xs
        mean xs = if null xs then 0 else sum xs / fromIntegral (length xs)
    putStrLn $ "[FITMESH-RES-BONE] mesh=" ++ mu8
            ++ " bones=" ++ show (length boneRes)
            ++ " rotDegMax=" ++ show (mx angs)
            ++ " rotDegMean=" ++ show (mean angs)
            ++ " dOriginMax=" ++ show (mx dts)
            ++ " dOriginMean=" ++ show (mean dts)
    hFlush stdout

{-# INLINE pokePalCrumb #-}
pokePalCrumb :: Int -> IO ()
pokePalCrumb n = pokeElemOff palCrumbPtr 0 n

secPalRestWrite, secPalRestDone :: Int
secPalRestWrite = 0x0DA1   -- inside the writePaletteRestOnly poke loop
secPalRestDone  = 0x0DA0   -- restW poke loop completed

-- | SPLIT restW-only palette write (per-avatar, shared across the avatar's meshes).
-- For each PAIRED globalIdx, read the joint's world (rest) matrix from the off-heap
-- row-major worldMats buffer (same read as writePaletteFast:532-549) and poke it
-- column-major into the palette slot — WITHOUT the invBind multiply. Non-pair slots
-- are left identity by the caller's identity-init (B1). Refilled EVERY frame for
-- animated avatars (B2 — the per-avatar pose animates), keyed by avatarUUID alone.
{-# INLINE writePaletteRestOnly #-}
writePaletteRestOnly :: Ptr Float -> Ptr Float -> [Int] -> IO ()
writePaletteRestOnly ptr worldMatsPtr globalIdxs = do
  pokePalCrumb secPalRestWrite
  forM_ globalIdxs $ \gi -> do
    let wbase = gi * 16
    w00 <- peekElemOff worldMatsPtr (wbase+0)
    w01 <- peekElemOff worldMatsPtr (wbase+1)
    w02 <- peekElemOff worldMatsPtr (wbase+2)
    w03 <- peekElemOff worldMatsPtr (wbase+3)
    w10 <- peekElemOff worldMatsPtr (wbase+4)
    w11 <- peekElemOff worldMatsPtr (wbase+5)
    w12 <- peekElemOff worldMatsPtr (wbase+6)
    w13 <- peekElemOff worldMatsPtr (wbase+7)
    w20 <- peekElemOff worldMatsPtr (wbase+8)
    w21 <- peekElemOff worldMatsPtr (wbase+9)
    w22 <- peekElemOff worldMatsPtr (wbase+10)
    w23 <- peekElemOff worldMatsPtr (wbase+11)
    w30 <- peekElemOff worldMatsPtr (wbase+12)
    w31 <- peekElemOff worldMatsPtr (wbase+13)
    w32 <- peekElemOff worldMatsPtr (wbase+14)
    w33 <- peekElemOff worldMatsPtr (wbase+15)
    let restW = V4 (V4 w00 w01 w02 w03) (V4 w10 w11 w12 w13)
                   (V4 w20 w21 w22 w23) (V4 w30 w31 w32 w33)
    pokeM44ColMajor ptr (gi * 16) restW
  pokePalCrumb secPalRestDone

-- | SPLIT per-mesh invBind159 write — STATIC per mesh (built once, never per-frame).
-- For each (globalIdx, invBind) pair, poke invBind column-major into the slot. Non-pair
-- slots left identity by the caller's identity-init (B1). Indexed by SKELETON globalIdx,
-- the same domain as the restW palette + the vertex jointIndices.
{-# INLINE writeInvBind159 #-}
writeInvBind159 :: Ptr Float -> [(Int, M44 Float)] -> IO ()
writeInvBind159 ptr pairs =
  forM_ pairs $ \(gi, invBind) -> pokeM44ColMajor ptr (gi * 16) invBind

-- | Identity-initialize all @numBones@ mat4 slots of a palette buffer (column-major,
-- diagonal = 1). Same init the legacy palette allocator does inline
-- (newPaletteEngineCtx / getOrBuildPalette cache-miss). Non-pair slots stay identity
-- so restW(=I) × invBind(=I) = I matches the legacy path (B1).
{-# INLINE identityInitPalette #-}
identityInitPalette :: Ptr Float -> Int -> IO ()
identityInitPalette ptr numBones = forM_ [0..numBones-1] $ \bi -> do
  let base = bi * 16
  forM_ [0..15] $ \j -> pokeElemOff ptr (base + j) 0.0
  pokeElemOff ptr (base + 0)  1.0
  pokeElemOff ptr (base + 5)  1.0
  pokeElemOff ptr (base + 10) 1.0
  pokeElemOff ptr (base + 15) 1.0

-- | Hash joint name list for fast cache key comparison.
{-# INLINE hashJointNames #-}
hashJointNames :: [String] -> Int
hashJointNames =
  foldl' (\h s -> h * 31 + foldl' (\h' c -> h' * 31 + fromEnum c) 0 s) 0

-- ----------------------------------------------------------------------------
-- Snapshot for attachment-rotation arc
-- ----------------------------------------------------------------------------

-- | Attachment-rotation generalization arc Piece-2 (2026-05-26):
-- snapshot the live per-avatar joint world matrices into a pure
-- 'JointLookup' for consumption by @resolveWorldTransformAnimated@.
-- Reads from @worldMatsBuf@ (filled by 'computeAndPokeWorldMatrices'
-- \/ 'pokeWorldMats'), limited to 'attachmentJointIndices' so the
-- per-frame cost is bounded (~50 joints × #avatars × 16 floats).
-- Columns of the upper-3x3 carry per-axis scale → carry it in 'JointLookup'
-- and normalize before quaternion conversion. Norms within 1e-6 of unity are
-- canonicalized to exactly 1 so unit-scale attachment placement stays bit-exact.
-- Degenerate matrices (zero-scale) return
-- 'Nothing' so the attachment falls back to the rest-pose offset.
{-# INLINABLE snapshotJointLookup #-}
snapshotJointLookup :: PaletteEngineCtx -> IO JointLookup
snapshotJointLookup PaletteEngineCtx{..} = do
  dzM <- readIORef peAvatarRootDzRef
  readIORef peAvatarWorldMatsBufRef >>= jointLookupFromBufs dzM

-- | SKELETON OWNER (lane-PET H1, S4): 'snapshotJointLookup' restricted to the
-- given avatars -- the WEARERS of worn animesh pets, the only joints an owner
-- root's 'resolveWorldTransformAnimated' reads. O(wearers x NJ) instead of the
-- whole-scene build [JLKILL] took off the shipped path; same values for the
-- avatars it keeps. An empty list costs one IORef read. PIN_RENDER (reads the
-- render-thread-owned world-mat buffers, like 'snapshotJointLookup').
{-# INLINABLE snapshotJointLookupFor #-}
snapshotJointLookupFor :: PaletteEngineCtx -> [LLUUID] -> IO JointLookup
snapshotJointLookupFor _ [] = pure noJointLookup
snapshotJointLookupFor PaletteEngineCtx{..} avs = do
  wmBufs <- readIORef peAvatarWorldMatsBufRef
  dzM    <- readIORef peAvatarRootDzRef
  jointLookupFromBufs dzM (Map.restrictKeys wmBufs (Set.fromList avs))

-- | The lookup over the given buffers. Each avatar's root lift goes into its joints' z: a joint is a point above the
-- root along the avatar's own axes, so the consumer's @root + rot * joint@ puts it at the avatar's own height.
{-# INLINABLE jointLookupFromBufs #-}
jointLookupFromBufs :: Map.Map LLUUID Float -> Map.Map LLUUID (Ptr Float) -> IO JointLookup
jointLookupFromBufs dzM wmBufs =
  if Map.null wmBufs
    then pure noJointLookup
    else do
      perAvatar <- forM (Map.toList wmBufs) $ \(av, ptr) -> do
        let !dz = Map.findWithDefault 0 av dzM
        entries <- forM attachmentJointIndices $ \idx -> do
          let base = idx * 16
          tx <- peekElemOff ptr (base + 3)
          ty <- peekElemOff ptr (base + 7)
          tz0 <- peekElemOff ptr (base + 11)
          m00 <- peekElemOff ptr (base + 0)
          m01 <- peekElemOff ptr (base + 1)
          m02 <- peekElemOff ptr (base + 2)
          m10 <- peekElemOff ptr (base + 4)
          m11 <- peekElemOff ptr (base + 5)
          m12 <- peekElemOff ptr (base + 6)
          m20 <- peekElemOff ptr (base + 8)
          m21 <- peekElemOff ptr (base + 9)
          m22 <- peekElemOff ptr (base + 10)
          let !tz = raiseZ dz tz0
              sx = sqrt (m00*m00 + m10*m10 + m20*m20)
              sy = sqrt (m01*m01 + m11*m11 + m21*m21)
              sz = sqrt (m02*m02 + m12*m12 + m22*m22)
          if sx < 1.0e-6 || sy < 1.0e-6 || sz < 1.0e-6
            then pure (idx, Nothing)
            else
              let r00 = m00 / sx; r01 = m01 / sy; r02 = m02 / sz
                  r10 = m10 / sx; r11 = m11 / sy; r12 = m12 / sz
                  r20 = m20 / sx; r21 = m21 / sy; r22 = m22 / sz
                  tr = r00 + r11 + r22
                  (qw,qx,qy,qz)
                    | tr > 0 =
                        let s = sqrt (tr + 1.0) * 2
                        in (0.25 * s, (r21 - r12)/s, (r02 - r20)/s, (r10 - r01)/s)
                    | r00 > r11 && r00 > r22 =
                        let s = sqrt (1.0 + r00 - r11 - r22) * 2
                        in ((r21 - r12)/s, 0.25 * s, (r01 + r10)/s, (r02 + r20)/s)
                    | r11 > r22 =
                        let s = sqrt (1.0 + r11 - r00 - r22) * 2
                        in ((r02 - r20)/s, (r01 + r10)/s, 0.25 * s, (r12 + r21)/s)
                    | otherwise =
                        let s = sqrt (1.0 + r22 - r00 - r11) * 2
                        in ((r10 - r01)/s, (r02 + r20)/s, (r12 + r21)/s, 0.25 * s)
                  unitSnap s = if abs (s - 1.0) <= 1.0e-6 then 1.0 else s
                  jointScale = V3 (unitSnap sx) (unitSnap sy) (unitSnap sz)
              in pure (idx, Just (V3 tx ty tz, Quaternion qw (V3 qx qy qz), jointScale))
        let !m = Map.fromList [(i, v) | (i, Just v) <- entries]
        pure (av, m)
      let !lookupMap = Map.fromList perAvatar
          lookupFn av idx = Map.lookup av lookupMap >>= Map.lookup idx
      pure (lookupFn :: JointLookup)

-- ----------------------------------------------------------------------------
-- cpp-scene-graph SLICE 2: pack avatar joint world-matrices for the C++ resolve
-- ----------------------------------------------------------------------------

-- | NJ — number of attachment joints (= length 'attachmentJointIndices').
-- The C++ jointMats buffer packs NJ joints per avatar in this exact order.
numAttachJoints :: Int
numAttachJoints = length attachmentJointIndices

-- | The registered NJ joint indices (global 'defaultSkeleton' indices) in the
-- packing order. Passed to the C++ boot handshake (scene_resolve_set_attachment_joints)
-- so C++ can build globalJointIndex -> slot WITHOUT hardcoding.
attachmentJointIndicesV :: [Int]
attachmentJointIndicesV = attachmentJointIndices

-- | SLICE-2 replacement for the per-frame 'snapshotJointLookup' Map-build:
-- pack the live avatar joint world-matrices into two flat off-heap buffers the
-- C++ resolve consumes RAW (PORT-Q — NO matrix->quat decompose here; the C++
-- decomposes verbatim per PaletteEngine.hs:980, the bit-identity gate).
--
--   * @avatarLidsBuf[slot]@  : the avatar localId for each packed slot.
--   * @jointMatsBuf[(slot*NJ + j)*16 .. +16]@ : the 16 row-major floats of the
--     j-th attachment joint (j indexes 'attachmentJointIndices') for that avatar,
--     copied RAW from the avatar's wmBuf (non-contiguous source globalIdx*16 ->
--     per-joint copy), except that the avatar's root lift is added to the z
--     translation (element 11), as in 'jointLookupFromBufs'.
--
-- Only avatars with a LIVE wmBuf in 'peAvatarWorldMatsBufRef' AND a known
-- localId (in @uuidToLid@) are packed. Returns the number of avatars packed.
-- RENDER-THREAD ONLY (wmBuf freed render-thread-only) — same call point as
-- 'snapshotJointLookup' (preserves the one-frame-lag). Caps at @maxAvatars@.
{-# INLINE packJointMats #-}
packJointMats
  :: PaletteEngineCtx
  -> Map.Map LLUUID Word32   -- ^ avatar UUID -> localId (from the nearby avatar set)
  -> Ptr Word32              -- ^ out: avatarLidsBuf (>= maxAvatars elems)
  -> Ptr Float               -- ^ out: jointMatsBuf (>= maxAvatars * NJ * 16 floats)
  -> Int                     -- ^ maxAvatars (buffer capacity)
  -> IO Int                  -- ^ number of avatars packed (nAvatars)
packJointMats PaletteEngineCtx{..} uuidToLid avatarLidsBuf jointMatsBuf maxAvatars = do
  wmBufs <- readIORef peAvatarWorldMatsBufRef
  dzM    <- readIORef peAvatarRootDzRef
  let nj = numAttachJoints
      idxs = attachmentJointIndices
      -- pack only avatars that have BOTH a live wmBuf and a known localId.
      candidates = [ (lid, ptr, Map.findWithDefault 0 av dzM)
                   | (av, ptr) <- Map.toList wmBufs
                   , Just lid <- [Map.lookup av uuidToLid] ]
  foldM (\ !slot (lid, ptr, !dz) ->
            if slot >= maxAvatars
              then pure slot
              else do
                pokeElemOff avatarLidsBuf slot lid
                -- copy 16 floats per attachment joint (non-contiguous source).
                let copyJoint !j [] = pure ()
                    copyJoint !j (gi:rest) = do
                      let srcBase = gi * 16
                          dstBase = (slot * nj + j) * 16
                      forM_ [0..15] $ \k -> do
                        f <- peekElemOff ptr (srcBase + k)
                        pokeElemOff jointMatsBuf (dstBase + k) (if k == 11 then raiseZ dz f else f)
                      copyJoint (j + 1) rest
                copyJoint 0 idxs
                pure (slot + 1))
        0 candidates

-- ----------------------------------------------------------------------------
-- RESOLVE RELOCATION INC-1 — publish the engine-owned joint snapshot
-- ----------------------------------------------------------------------------

-- | RENDER-THREAD-ONLY publish of the per-avatar joint world-matrices into the
-- engine's 3-slot snapshot ring (@scene_joint_snapshot_publish@; contract in
-- engine/scene_resolve.h's INC-1 block).
--
-- This is 'packJointMats' with the COPY MOVED TO C++. Haskell pokes only the two
-- @n@-element index arrays (lids + wmBuf pointers); the engine does the NJ 64-byte
-- @memcpy@s per avatar. packJointMats' Haskell @forM_ [0..15] peek/poke@ per joint
-- is ~49k peek/poke pairs at 85 avatars — the serializer law, applied where it is
-- free.
--
-- CANDIDATE SET IS DELIBERATELY IDENTICAL to 'packJointMats': avatars with BOTH a
-- live wmBuf in 'peAvatarWorldMatsBufRef' AND a known localId. It is NOT identical
-- to 'snapshotJointLookup', which takes every wmBuf regardless of localId — that
-- difference is precisely what the [JOINTSNAP-ORACLE] @missN@ counts, and why the
-- oracle exists.
--
-- WHY THE wmBuf READ HERE IS LEGAL: it happens synchronously on the render thread,
-- at the program point where 'snapshotJointLookup' reads the same buffers today.
-- The render thread cannot free between them. The WORKER never dereferences a
-- palette pointer at all — it reads only the engine's copy — so CLAUDE.md's
-- "palette buffers freed on the render thread only" rule is satisfied vacuously
-- rather than delicately, and the paletteInvalidQueueRef drain is untouched.
--
-- The four scratch buffers are caller-owned and allocated ONCE at boot (next to
-- scResolveAvatarLidsBuf). The engine has deep-copied by the time this returns —
-- the borrowed pointers in @ptrsBuf@ are dead the moment it does, exactly as
-- 'setPaletteGatherSrc' (vk_engine.cpp) treats its borrowed source.
--
-- JOINTPUBSPLIT (2026-08-19): the three timing brackets below are FREE (POD in, POD
-- out) and force nothing the frame did not already force. MEASURED: this whole span is
-- 0.077 ms/frame at ~61 avatars — only 25 % of 'scResolveMs', NOT the "almost entirely"
-- that _AVIDX_RESULT §6.1 predicted — and the walk here is 20 % of that. A merge-join
-- replacement for the walk was built and killed; see the block at 'jpTot' before
-- attempting it again.
--
-- Returns @(nPublished, slot, slotReuseN)@ for the [JOINTSNAP] witness line.
{-# INLINE publishJointSnapshot #-}
publishJointSnapshot
  :: PaletteEngineCtx
  -> Map.Map LLUUID Word32   -- ^ avatar UUID -> localId (from the nearby avatar set)
  -> Ptr Word32              -- ^ scratch: avatar lids (>= maxAvatars elems)
  -> Ptr (Ptr Float)         -- ^ scratch: wmBuf pointers (>= maxAvatars elems)
  -> Ptr Float               -- ^ scratch: root lifts (>= maxAvatars elems)
  -> Ptr Word32              -- ^ scratch: 1 elem, receives the slotReuseN counter
  -> Int                     -- ^ maxAvatars (scratch capacity)
  -> IO (Int, Int, Int)      -- ^ (nPublished, published slot, slotReuseN)
publishJointSnapshot PaletteEngineCtx{..} uuidToLid lidsBuf ptrsBuf dzBuf reuseOut maxAvatars = do
  wmBufs <- readIORef peAvatarWorldMatsBufRef
  dzM    <- readIORef peAvatarRootDzRef
  -- JOINTPUBSPLIT bracket 2 opens AFTER the readIORef so the leaf is the WALK, not
  -- the walk plus an IORef read the frame owes anyway.
  !t0 <- jpNow
  let candidates = [ (lid, ptr, Map.findWithDefault 0 av dzM)
                   | (av, ptr) <- Map.toList wmBufs
                   , Just lid <- [Map.lookup av uuidToLid] ]
  !n <- foldM (\ !slot (lid, ptr, dz) ->
                  if slot >= maxAvatars
                    then pure slot
                    else do pokeElemOff lidsBuf slot lid
                            pokeElemOff ptrsBuf slot ptr
                            pokeElemOff dzBuf slot dz
                            pure (slot + 1))
              0 candidates
  !t1 <- jpNow
  -- n == 0 is a LEGAL snapshot (the engine publishes an empty slot), not a bail:
  -- the worker must be able to tell "no avatars" from "no snapshot".
  slot   <- c_scene_joint_snapshot_publish lidsBuf ptrsBuf dzBuf (fromIntegral n) reuseOut
  reuseN <- peek reuseOut
  !t2 <- jpNow
  jpAcc jpWalk t0 t1
  jpAcc jpFfi  t1 t2
  jpInc jpNPub 1
  -- 0xFFFFFFFF = "the boot handshake has not run, nothing was published". Map it to
  -- -1 rather than letting fromIntegral produce 4294967295, which would read as a
  -- plausible slot index and quietly defeat the oracle's slot pairing.
  let !slotI = if slot == 0xFFFFFFFF then (-1) else fromIntegral slot
  pure (n, slotI, fromIntegral reuseN)

-- ----------------------------------------------------------------------------
-- Variant B Option 1: palette cached by (MeshBuffersH, avatarUUID)
-- ----------------------------------------------------------------------------

-- | OPENGIRL_PAL_FASTPATH fast lookup: return 'Just' the cached palette ptr
-- iff this (mesh,avatar) pair was refreshed this frame (entry stamp == current
-- frame stamp ⇒ the pre-pass \/ an earlier draw already baked the current
-- world-mats into the palette). Stamp currency implies the pair was
-- first-seen (the override extraction runs before the cache insert on the
-- first draw) — so no separate diagSeen check is needed, and the slow path
-- would return this same ptr after doing only redundant work.
{-# INLINE tryFastPalette #-}
tryFastPalette :: PaletteEngineCtx -> (MeshBuffersH, LLUUID) -> IO (Maybe (Ptr Float))
tryFastPalette PaletteEngineCtx{..} cacheKey = do
  cache <- readIORef pePerMeshPaletteCache
  case Map.lookup cacheKey cache of
    Nothing -> pure Nothing
    Just entry -> do
      cur <- readIORef peFrameStampRef
      st  <- readIORef (palStampRef entry)
      pure $! if st == cur then Just (palPtr entry) else Nothing

-- | Cache hit → no FFI (just @Map.lookup@ on the primitive Ptr key).
-- Cache miss → reconstruct 'Viewer.MeshDecode.SkinInfo' from the
-- handle via FFI once per (avatar, mesh) pair, build palette, cache.
--
-- Thin wrapper: counts the call, then tries the FASTPATH short-circuit
-- (default-OFF) before falling to 'getOrBuildPaletteSlow' (the full body).
{-# INLINABLE getOrBuildPalette #-}
getOrBuildPalette
  :: PaletteEngineCtx
  -> LLUUID        -- ^ avatarUUID
  -> LLUUID        -- ^ meshUUID
  -> MeshBuffersH  -- ^ meshHandle
  -> Bool          -- ^ skipBake: OPENGIRL_GPU_SKIN_SPLIT immediate-mode. Compute the
                   --   per-avatar world matrices (cached, needed by the split path) but
                   --   SKIP the per-mesh writePaletteFast restW×invBind bake — the
                   --   dominant palMs cost. getOrBuildSplitPalettes builds the split
                   --   buffers from the same worldMatsBuf. ALWAYS False on the legacy /
                   --   scene-graph path ⇒ byte-identical bake (the OFF regression gate).
  -> IO (Ptr Float)
getOrBuildPalette pe avatarUUID meshUUID meshHandle skipBake = do
  palBumpCall  -- palMs breakdown: count every getOrBuildPalette call (per-call-overhead denominator)
  fast <- if palFastPathEnabled
            then tryFastPalette pe (meshHandle, avatarUUID)
            else pure Nothing
  case fast of
    Just ptr -> pure ptr
    Nothing  -> getOrBuildPaletteSlow pe avatarUUID meshUUID meshHandle skipBake

-- | Full per-(avatar,mesh) palette resolution: per-avatar bookkeeping (override
-- extraction, distortions), world-mats compute (cached per avatar per frame),
-- and the cache-hit-or-build palette bake. This is what the draw loop has always
-- run per skinned draw; 'getOrBuildPalette' now short-circuits it on the fast path.
{-# INLINABLE getOrBuildPaletteSlow #-}
getOrBuildPaletteSlow
  :: PaletteEngineCtx -> LLUUID -> LLUUID -> MeshBuffersH -> Bool -> IO (Ptr Float)
getOrBuildPaletteSlow pe@PaletteEngineCtx{..} avatarUUID meshUUID meshHandle skipBake = do
  palHead0 <- palClockStart  -- palMs breakdown: time the per-avatar bookkeeping head
  let cacheKey = (meshHandle, avatarUUID)  -- Ptr-first key order (see PaletteEngineCtx)
  -- DIAG (OPENGIRL_CHEST_DIAG, default-OFF): one-shot log per mesh UUID. Gated
  -- off the hot path — uuidToString allocates a String on every call.
  when chestHeadDiagEnabled $ do
   let mu8 = take 8 (uuidToString meshUUID)
   when (mu8 == "75fa12d6" || mu8 == "6e345a6a") $ do
    putStrLn $ "[ChestHeadDiag] getOrBuildPalette called for mesh_uuid=" ++ mu8
            ++ " av=" ++ maskAvatarId (uuidToString avatarUUID)
            ++ " mesh=" ++ show meshHandle
  -- Stage B: ONE deep lookup per call. Entry presence ⇒ the pair already went
  -- through the first-seen override extraction (it runs before every insert),
  -- so the diagSeen probe is consulted only on a miss (rare after warmup).
  cache <- readIORef pePerMeshPaletteCache
  let mEntry = Map.lookup cacheKey cache
  case mEntry of
   Just _  -> pure ()
   Nothing -> do
    -- Chest-above-head fix arc: extract alt_inverse_bind_matrix joint-position
    -- overrides ONCE per (avatar, mesh) pair (body hoisted to
    -- 'extractFirstSeenOverrides'). A cache entry can only exist for pairs
    -- that already ran the extraction, so the diagSeen probe — which also
    -- covers no-skin pairs that never get an entry — runs only on a miss.
    diagSeen <- readIORef peOverrideDiagLoggedRef
    unless (Set.member cacheKey diagSeen) $
      extractFirstSeenOverrides pe avatarUUID meshHandle cacheKey
  palAccumFrom palHeadNsRef palHeadCountRef palHead0  -- palMs breakdown: close head segment
  -- Stage B: ONE small-map lookup resolves everything per-avatar.
  fac <- getFrameAvatarCtx pe avatarUUID
  curStamp <- readIORef peFrameStampRef
  case mEntry of
    Just entry | facIsAnimated fac -> do
      -- Animated: update existing buffer in-place (skip if already done this frame)
      st <- readIORef (palStampRef entry)
      unless (st == curStamp) $ do
        -- Only update palette if poses have substantial weight.
        -- When all animations are easing out with near-zero weight,
        -- keep the last good palette data to avoid T-pose flash.
        when (facPosesSubstantial fac && not skipBake) $
          palTimeBake (writePaletteFast (palPtr entry) (facWorldMatsBuf fac) (palPairs entry))
        writeIORef (palStampRef entry) curStamp
      pure (palPtr entry)
    Just entry -> pure (palPtr entry)  -- Static: return cached palette
    Nothing -> do
      -- Cache miss: Fix A — build (globalIdx, invBind) pairs inline
      -- from 'Ptr SkinInfoC' without materializing the intermediate
      -- 'SkinInfo' Haskell record. Joint-index resolution happens
      -- during FFI read; invalid joints are filtered without
      -- allocating Haskell strings / M44s for them.
      skinP <- mbGetSkinInfo meshHandle
      mPairs <- buildPalettePairsFromSkinPtr skinP lookupJointIndex skeletonBoneCount
      case mPairs of
        Nothing -> pure nullPtr  -- no skin info → caller uses identity fallback
        -- 2026-07-02: joints>0 but ZERO resolvable pairs — an all-identity baked
        -- palette skins as world×identity (explosion). Same no-skin routing as
        -- Nothing (see ensureMeshInvBind's guard for the split-lane twin).
        Just (_jointCount, []) -> pure nullPtr
        Just (jointCount, pairs) -> do
          -- First time: allocate and fill
          ptr <- mallocBytes peBonePaletteSize :: IO (Ptr Float)
          -- Initialize to identity
          forM_ [0..peNumBones-1] $ \bi -> do
            let base = bi * 16
            forM_ [0..15] $ \j -> pokeElemOff ptr (base + j) 0.0
            pokeElemOff ptr (base + 0)  1.0
            pokeElemOff ptr (base + 5)  1.0
            pokeElemOff ptr (base + 10) 1.0
            pokeElemOff ptr (base + 15) 1.0
          unless skipBake $ palTimeBake (writePaletteFast ptr (facWorldMatsBuf fac) pairs)
          -- Stamp: current when baked (no redundant same-frame rebake); 0 when
          -- skipBake'd so a later legacy-path call this frame still bakes.
          stampRef <- newIORef (if skipBake then 0 else curStamp)
          modifyIORef' pePerMeshPaletteCache (Map.insert cacheKey (PalEntry ptr pairs stampRef))
          -- Cache invBind matrices for shoulder animation (Step 12.5B)
          let shoulderEntries = filter (\(gi, _) -> Set.member gi shoulderDescendants) pairs
          when (not (null shoulderEntries)) $
            modifyIORef' peShoulderAnimCache (Map.insert cacheKey shoulderEntries)
          putStrLn $ "[Skinning] Built palette for " ++ show jointCount ++ "-joint mesh"
            ++ (if avatarUUID /= nullUUID then " (distorted)" else "")
          -- Fitted-mesh Fix-E diagnostic (throwaway, env-gated, first-seen only).
          when fitMeshDiagEnabled $ logFitMeshDiag meshUUID meshHandle skinP pairs
          pure ptr

-- | Stage B: the first-seen override-extraction block, hoisted verbatim out of
-- 'getOrBuildPaletteSlow' (it now runs only on a palette-cache miss whose pair
-- is not yet in diagSeen — once per (avatar,mesh) lifetime, not per call).
-- Mirrors FS LLVOAvatar::addAttachmentOverridesForObject
-- (llvoavatar.cpp:7720-7820); below-threshold trivial overrides filtered.
{-# INLINABLE extractFirstSeenOverrides #-}
extractFirstSeenOverrides
  :: PaletteEngineCtx -> LLUUID -> MeshBuffersH -> (MeshBuffersH, LLUUID) -> IO ()
extractFirstSeenOverrides pe@PaletteEngineCtx{..} avatarUUID meshHandle cacheKey = do
  skinPtrEarly <- mbGetSkinInfo meshHandle
  overridesRaw <- if avatarUUID /= nullUUID
                    then extractJointPosOverridesFromSkinPtr skinPtrEarly lookupJointIndex skeletonBoneCount
                    else pure []
  modifyIORef' peOverrideDiagLoggedRef (Set.insert cacheKey)
  -- Optional first-seen audit: this is deliberately outside the load-bearing
  -- override extraction above.  It repeats the joint-name traversal solely to
  -- report names that do not resolve, so it must never be paid by a normal
  -- frame.  OPENGIRL_JOINT_OVERRIDE_DIAG=1 restores the old diagnostic.
  when (jointOverrideDiagEnabled && skinPtrEarly /= nullPtr) $ do
    jcW <- mbGetSkinJointCount meshHandle
    let jc = fromIntegral jcW :: Int
    when (jc > 0) $ do
      unmapped <- foldM (\acc i -> do
        nPtr <- c_skin_info_get_joint_name skinPtrEarly (fromIntegral i)
        if nPtr == nullPtr then pure acc
          else do
            nm <- peekCString nPtr
            case lookupJointIndex nm of
              Nothing -> pure (nm : acc)
              Just _  -> pure acc
        ) [] [0..jc-1]
      when (not (null unmapped)) $ do
        putStrLn $ "[JointRemap] av=" ++ maskAvatarId (uuidToString avatarUUID)
                ++ " mesh=" ++ show meshHandle
                ++ " jc=" ++ show jc
                ++ " UNMAPPED=" ++ show (length unmapped)
                ++ " names=" ++ show (reverse unmapped)
  -- FS-equivalent aboveJointPosThreshold filter (lljoint.cpp:398-403):
  -- override is "meaningful" iff |pos - default|^2 > (0.0001)^2.
  -- Without this filter, ALL joints with non-trivial absolute
  -- translation pass (alt_inv_bind almost always stores
  -- effectively-default local positions for non-pelvis joints).
  -- Symptom of skipping: control meshes regressed (e.g.
  -- ed9b28e6 dy -0.185 → +0.846 with iter_002 trial), because
  -- applying override DIRECTLY (without vpOffset) for joints
  -- whose override matches rest still strips the visual-params
  -- distortion contribution.
  let overridesNew =
        [ (gi, ov)
        | (gi, ov) <- overridesRaw
        -- Skip mPelvis (index 0). BG handles pelvis-to-foot height EXTERNALLY
        -- in the avatar root transform (renderZ = pz - 0.5*defaultBodySize
        -- + defaultPelvisToFoot, plus the avatar's own lift,
        -- Viewer.Avatar.RootLift). Standard SL convention bakes the rest
        -- mPelvis local position at (0,0,1.067) into alt_inverse_bind,
        -- which equals the FS convention but differs from BG's
        -- jdRestPos (0,0,0). Applying it as a BG local override would
        -- double-apply the pelvis height. Non-standard pelvis_offset
        -- (giant-avatar use case) is a deferred Iter-2 feature.
        , gi /= 0
        , let !rest = jdRestPos (defaultSkeleton V.! gi)
              !(V3 dx dy dz) = ov - rest
              !magSq = dx*dx + dy*dy + dz*dz
        , magSq > 1.0e-8  -- (0.0001)^2 = FS LL_JOINT_TRESHOLD_POS_OFFSET²
        ]
  when (not (null overridesNew)) $ do
    -- The state mutation below is unconditional and unchanged.  Only the
    -- verbose audit is gated: its formatting/output is not an oracle and was
    -- formerly interleaved with the render-thread feed.
    when jointOverrideDiagEnabled $ do
      putStrLn $ "[JointOverride] av=" ++ maskAvatarId (uuidToString avatarUUID)
              ++ " mesh=" ++ show meshHandle
              ++ " raw=" ++ show (length overridesRaw)
              ++ " filtered=" ++ show (length overridesNew)
      forM_ overridesNew $ \(gi, V3 ox oy oz) -> do
        let nm = jdName (defaultSkeleton V.! gi)
            V3 rx ry rz = jdRestPos (defaultSkeleton V.! gi)
        putStrLn $ "  [" ++ show gi ++ "/" ++ nm ++ "] override=("
                ++ show ox ++ ", " ++ show oy ++ ", " ++ show oz ++ ")"
                ++ " rest=(" ++ show rx ++ ", " ++ show ry ++ ", " ++ show rz ++ ")"
                ++ " delta=(" ++ show (ox-rx) ++ ", " ++ show (oy-ry) ++ ", " ++ show (oz-rz) ++ ")"
    -- Merge into per-avatar override map; last-write wins on per-joint conflict.
    oldAllMap <- readIORef peAvatarJointOverridesRef
    let oldAvMap = Map.findWithDefault Map.empty avatarUUID oldAllMap
        mergedAvMap = Map.union (Map.fromList overridesNew) oldAvMap
        actuallyChanged = mergedAvMap /= oldAvMap
    when actuallyChanged $ do
      writeIORef peAvatarJointOverridesRef
        (Map.insert avatarUUID mergedAvMap oldAllMap)
      dropAvatarOverrideCaches pe avatarUUID

-- | The first-seen merge's invalidation, shared with [PET-ANIMPOS] below. Invalidate the
-- per-frame world-mat cache so the next compute uses the new overrides. Stage B: drop the
-- cached frame context (it pre-dates the change) and zero the stamps of this avatar's
-- already-baked palettes so they get rewritten with new world matrices on next access
-- this frame.
{-# INLINE dropAvatarOverrideCaches #-}
dropAvatarOverrideCaches :: PaletteEngineCtx -> LLUUID -> IO ()
dropAvatarOverrideCaches PaletteEngineCtx{..} avatarUUID = do
  modifyIORef' peFrameAnimCacheRef (Map.delete avatarUUID)
  modifyIORef' peFrameAvatarCtxRef (Map.delete avatarUUID)
  cacheNow <- readIORef pePerMeshPaletteCache
  sequence_ [ writeIORef (palStampRef e) 0
            | ((_, au), e) <- Map.toAscList cacheNow, au == avatarUUID ]

-- ----------------------------------------------------------------------------
-- [PET-ANIMPOS] (lane-PET-B, PETS-ANIMPOS-LANDING-PAGE EDD496A7, Envy READ OK, change-driven).
--
-- For an animesh PET owner only (Viewer.AnimeshAnim's pet set: animesh owners with
-- playing > 0), a mesh joint-position override on a joint that the owner's current resolved
-- pose POSITION-keys is set aside, so the anim's position wins. Every other avatar is
-- untouched. No solve tier changes. Each one (computeAndPokeWorldMatrices here, the engine
-- slot fed from this map, the GPU feed built from that slot, both ANIMUNIT oracles) still
-- applies override, then anim position, then rest. On the set-aside map that order gives
-- anim position > override > rest for those owners only. Set-aside overrides live in a
-- per-owner stash. They go back, with the same invalidation, when the pose stops keying
-- that joint or the owner leaves the pet set (stop-all, KillObject, prune). Without that, a
-- stopped pet would keep a stripped rest shape.
--
-- CHANGE-DRIVEN. Per frame and per pet owner the only work is a compare of two stamps,
-- both read from the data itself, so no writer can be missed:
--   * pose stamp = the owner's asPlaying keys, each with an easing flag ('petPoseStamp').
--     The keyed set is a function of these keys: each key's asset is fixed (an anim id
--     names one asset) and so is every joint's priority. Outside an ease every weight is
--     exactly 1.0 ('easeWeight'). Inside an ease only a same-priority tie between two
--     anims can move with the weights, so an owner easing with >= 2 anims playing
--     re-resolves on each easing frame ('petTieCanMove', counted as work).
--   * override stamp = the size of the owner's override map after the last apply. The
--     map's one other writer, the first-seen merge above (Map.union), only adds keys or
--     rewrites values. After an apply the map holds no keyed joint, so a merge that
--     re-adds one always grows the map, and an equal size means nothing to set aside.
-- A stamp change re-resolves that owner's pose and runs the pure step. Only an owner whose
-- map really changes is written, invalidated and logged. The caller re-feeds the engine
-- slot for exactly those owners. The stamps read the state at the [S2G-PET] hand-off,
-- before this frame's promote and tick, so a change takes effect one frame later (as the
-- first-seen merge's re-adds do).
--
-- Default ON. Opt-out OPENGIRL_PET_ANIMPOS=0 (then no work and no line). Report-only lines:
-- one `[PET-ANIMPOS] f= owner= setAside= restored=` per changed owner, and a census every
-- 1200 frames while a pet or a stash exists (resolveFrames / applyFrames vs f).
{-# NOINLINE petAnimPosEnabled #-}
petAnimPosEnabled :: Bool
petAnimPosEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_PET_ANIMPOS"

-- | Pose stamp: asPlaying keys (ascending) with an easing flag. Flag False means
-- 'easeWeight' is exactly 1.0 for that playback. Spine and flags strict (WHNF = forced).
petPoseStamp :: AvatarAnimState -> [(String, Bool)]
petPoseStamp st = go (Map.toAscList (asPlaying st))
  where
    go [] = []
    go ((k, pb) : rest) =
      let eIn = aaEaseIn (apAsset pb)
          !e  = apStopping pb || (eIn > 0 && apGlobalTime pb < eIn)
          !r  = go rest
      in (k, e) : r

-- | Can the weights move a same-priority tie this frame (>= 2 anims, one easing)?
petTieCanMove :: [(String, Bool)] -> Bool
petTieCanMove stamp = case stamp of
  (_ : _ : _) -> any snd stamp
  _           -> False

-- | The joints the owner's resolved pose position-keys (the same 'resolveJointPoses' the
-- Haskell solve reads).
petPoseKeyed :: AvatarAnimState -> Set.Set Int
petPoseKeyed st
  | Map.null (asPlaying st) = Set.empty
  | otherwise =
      let poses = resolveJointPoses st
      in Set.fromDistinctAscList
           [ i | i <- [0 .. V.length poses - 1]
               , maybe False (const True) (jpPosition (poses V.! i)) ]

-- | Per pet owner: (pose stamp, override-map size) after its last apply.
{-# NOINLINE petPosStampRef #-}
petPosStampRef :: IORef (Map.Map LLUUID ([(String, Bool)], Int))
petPosStampRef = unsafePerformIO (newIORef Map.empty)

-- | Per owner: the overrides set aside (only owners with a non-empty stash).
{-# NOINLINE petPosStashRef #-}
petPosStashRef :: IORef (Map.Map LLUUID (Map.Map Int (V3 Float)))
petPosStashRef = unsafePerformIO (newIORef Map.empty)

-- | (resolveFrames, applyFrames): frames with a stamp change / with a map write.
{-# NOINLINE petPosCountRef #-}
petPosCountRef :: IORef (Int, Int)
petPosCountRef = unsafePerformIO (newIORef (0, 0))

-- | Render thread, once per frame at the [S2G-PET] hand-off. PIN_RENDER: the poses
-- resolve here, and the first-seen merge (the map's other writer) runs on this thread too.
-- Returns the owners whose override map changed. The caller re-feeds their engine slots.
{-# INLINE petAnimPosApply #-}
petAnimPosApply :: PaletteEngineCtx -> Int -> IORef (Map.Map LLUUID AvatarAnimState)
                -> Set.Set LLUUID -> IO [LLUUID]
petAnimPosApply pe@PaletteEngineCtx{..} frame animStRef pets = do
  stamps <- readIORef petPosStampRef
  stash  <- readIORef petPosStashRef
  if Set.null pets && Map.null stamps && Map.null stash then pure [] else do
    states <- readIORef animStRef
    ovAll  <- readIORef peAvatarJointOverridesRef
    let ovSize ou = maybe 0 Map.size (Map.lookup ou ovAll)
        petStamps = [ (ou, st, petPoseStamp st)
                    | ou <- Set.toAscList pets
                    , let st = Map.findWithDefault emptyAnimState ou states ]
        dirty = [ (ou, st, sp)
                | (ou, st, sp) <- petStamps
                , case Map.lookup ou stamps of
                    Just (sp0, n0) -> sp0 /= sp || n0 /= ovSize ou || petTieCanMove sp
                    Nothing        -> True ]
        -- Stamped or stashed owners no longer in the pet set (stash -> restore, stamp -> drop).
        leavers = Set.toList (Set.difference (Set.union (Map.keysSet stamps) (Map.keysSet stash)) pets)
    if null dirty && null leavers
      then do
        when (frame `mod` 1200 == 0) $ petAnimPosCensus frame pets stash
        pure []
      else do
        -- Map.Strict.fromList forces each keyed set here, on this thread. The bang forces
        -- both results (petAnimPosAll's fold returns them WHNF; the maps are spine-strict
        -- and their values already evaluated), so the map the skin workers read is never
        -- a thunk.
        let keyedBy = Map.fromList ([ (ou, Set.empty) | ou <- leavers ]
                                    ++ [ (ou, petPoseKeyed st) | (ou, st, _) <- dirty ])
            !(ovAll', stash') = petAnimPosAll keyedBy ovAll stash
            changed = [ ou | ou <- Map.keys keyedBy
                           , Map.lookup ou ovAll' /= Map.lookup ou ovAll ]
            !stamps' = Map.union
                         (Map.fromList [ (ou, sz `seq` (sp, sz))
                                       | (ou, _, sp) <- dirty
                                       , let sz = maybe 0 Map.size (Map.lookup ou ovAll') ])
                         (Map.restrictKeys stamps pets)
        writeIORef petPosStampRef stamps'
        writeIORef petPosStashRef stash'
        unless (null changed) $ do
          writeIORef peAvatarJointOverridesRef ovAll'
          forM_ changed $ \ou -> do
            dropAvatarOverrideCaches pe ou
            let mOld = Map.findWithDefault Map.empty ou ovAll
                mNew = Map.findWithDefault Map.empty ou ovAll'
            putStrLn $ "[PET-ANIMPOS] f=" ++ show frame
              ++ " owner=" ++ maskAvatarId (uuidToString ou)
              ++ " pet=" ++ (if Set.member ou pets then "1" else "0")
              ++ " setAside=" ++ show (Map.size (Map.difference mOld mNew))
              ++ " restored=" ++ show (Map.size (Map.difference mNew mOld))
              ++ " stashed=" ++ show (maybe 0 Map.size (Map.lookup ou stash'))
              ++ " overrides=" ++ show (Map.size mNew)
        modifyIORef' petPosCountRef (\(r, a) -> let !r' = r + 1
                                                    !a' = if null changed then a else a + 1
                                                in (r', a'))
        when (frame `mod` 1200 == 0) $ petAnimPosCensus frame pets stash'
        unless (null changed) $ hFlush stdout
        pure changed

-- | Report-only census (every 1200 frames while a pet or a stash exists).
petAnimPosCensus :: Int -> Set.Set LLUUID -> Map.Map LLUUID (Map.Map Int (V3 Float)) -> IO ()
petAnimPosCensus frame pets stash = do
  (r, a) <- readIORef petPosCountRef
  putStrLn $ "[PET-ANIMPOS] census f=" ++ show frame ++ " pets=" ++ show (Set.size pets)
    ++ " stashedOwners=" ++ show (Map.size stash)
    ++ " stashedJoints=" ++ show (sum (map Map.size (Map.elems stash)))
    ++ " resolveFrames=" ++ show r ++ " applyFrames=" ++ show a
  hFlush stdout

-- | Stage B: resolve the per-avatar frame context ONCE per avatar per frame
-- (see 'FrameAvatarCtx'). The world-mats compute block is the former
-- getOrBuildPaletteSlow body, verbatim; 'peFrameAnimCacheRef' still dedupes
-- the compute against the pre-pass (app\/OpenGirl.hs), which populates it
-- before the draw loop runs.
{-# INLINABLE getFrameAvatarCtx #-}
getFrameAvatarCtx :: PaletteEngineCtx -> LLUUID -> IO FrameAvatarCtx
getFrameAvatarCtx pe@PaletteEngineCtx{..} avatarUUID = do
  facMap <- readIORef peFrameAvatarCtxRef
  case Map.lookup avatarUUID facMap of
    Just fac -> pure fac
    Nothing -> do
      -- Look up per-avatar distortions for bone shape
      distMap <- readIORef peAvatarDistortionsRef
      animatedSet <- readIORef peAnimatedAvatarSetRef
      -- Read this avatar's current override map (post-merge).
      myOverrides <-
        Map.findWithDefault Map.empty avatarUUID <$>
          readIORef peAvatarJointOverridesRef
      let distortions = case Map.lookup avatarUUID distMap of
            Just d | avatarUUID /= nullUUID -> d
            _ -> emptyDistortions
          isAnimated = Set.member avatarUUID animatedSet
      -- Fitted-mesh arc (2026-09-14): per-avatar shape-reaches-the-CVs census.
      -- Census-signature deduped, so this is a handful of lines per session.
      -- NOTE this is the LEGACY-path site only: 'getOrBuildPalette' short-circuits
      -- through 'tryFastPalette', so under OPENGIRL_GPU_SKIN_SPLIT this function is
      -- not reached and the census fires from 'ensureAvatarRestW' instead. Both
      -- sites share 'fitMeshAvDiagSeenRef', so neither double-prints.
      when (fitMeshDiagEnabled && avatarUUID /= nullUUID) $
        logFitMeshAvatar avatarUUID distortions myOverrides nullPtr
      -- Compute world matrices into off-heap buffer (cached per avatar per frame)
      animCache' <- readIORef peFrameAnimCacheRef
      (posesSubstantial, worldMatsBuf) <- case Map.lookup avatarUUID animCache' of
        Just cached -> do
          buf <- getOrAllocWorldMatsBuf pe avatarUUID
          pure (cached, buf)
        Nothing -> palTimeWm $ do
          animStMap <- readIORef peAvatarAnimStateRef
          -- Patch 93 [AgentName V0.6+ T-pose oracle]: force
          -- hasAnims=False when OPENGIRL_REPLAY_TPOSE=1 → V.empty
          -- → defaultRestWorldMatricesCvScaled path → bind-pose (T-pose).
          tposeMode <- NetReplay.getReplayTPoseMode
          let hasAnims = not tposeMode && case Map.lookup avatarUUID animStMap of
                Just st -> not (Map.null (asPlaying st))
                _ -> False
              poses' = case Map.lookup avatarUUID animStMap of
                Just st | hasAnims -> resolveJointPoses st
                _ -> V.empty
          buf <- getOrAllocWorldMatsBuf pe avatarUUID
          substantial <- if V.null poses'
            then do
              -- No animation: use direct rest-pose computation (no Vector alloc).
              -- When this avatar has joint-position overrides, route through
              -- computeDistortedRestDirect even without distortions so the
              -- override map is honored.
              case Map.lookup avatarUUID distMap of
                Just d | avatarUUID /= nullUUID ->
                  computeDistortedRestDirect buf peWmScratchPos d myOverrides
                _ | not (Map.null myOverrides) ->
                  computeDistortedRestDirect buf peWmScratchPos emptyDistortions myOverrides
                _ -> pokeWorldMats buf defaultRestWorldMatricesCvScaled
              pure False
            else do
              -- Animated: compute directly into off-heap buffer
              computeAndPokeWorldMatrices buf peWmScratchPos peWmScratchRot distortions poses' myOverrides
          modifyIORef' peFrameAnimCacheRef (Map.insert avatarUUID substantial)
          pure (substantial, buf)
      let !fac = FrameAvatarCtx isAnimated posesSubstantial worldMatsBuf
      modifyIORef' peFrameAvatarCtxRef (Map.insert avatarUUID fac)
      pure fac

-- | OPENGIRL_GPU_SKIN_SPLIT: build/return the (per-avatar restW palette, per-mesh
-- invBind159) pair for one rigged draw. The GPU multiplies restW[j] × invBind[j],
-- replacing the per-(avatar,mesh) CPU bake (writePaletteFast) with a per-avatar copy.
--
-- PRECONDITION: 'getOrBuildPalette' has ALREADY run for this (avatar,mesh) THIS frame
-- (DrawLoopBody calls it first), so the per-avatar worldMatsBuf is populated and
-- 'peFrameAnimCacheRef' holds this avatar's posesSubstantial flag — we just read them.
--
-- Returns (nullPtr, nullPtr) when the mesh has no resolvable skin (caller keeps the
-- legacy meshPalettePtr). Render-thread only; the off-heap buffers are freed at the
-- per-avatar lifecycle sites (B3) + invBind at TP-clear (see app/OpenGirl.hs).
-- STEP-7 #6 re-home: ensure the avatar's per-avatar restW palette buffer EXISTS
-- (alloc + identity-init + birth-fill ALL 159 slots from the avatar's world-mats)
-- and return its ptr. Idempotent — returns the existing buffer if already
-- allocated (same peAvatarRestWPaletteRef, avatarUUID-keyed). This is the exact
-- extraction of the restMap-miss branch that used to live inline in
-- 'getOrBuildSplitPalettes' (which now calls this), so the #6 pid-mint pre-pass
-- can obtain an avatar's restW BEFORE the per-object draw loop reaches its meshes
-- — the loop's Map.lookup then finds the pre-pass restW (and its pid) same-frame.
-- PRECONDITION (same as getOrBuildSplitPalettes): the avatar's worldMatsBuf is
-- validly posed. The #6 activeSet widen extends that guarantee to standing
-- avatars so the birth-fill is a real rest pose, not identity×invBind collapse.
{-# INLINABLE ensureAvatarRestW #-}
ensureAvatarRestW :: PaletteEngineCtx -> LLUUID -> IO (Ptr Float)
ensureAvatarRestW pe@PaletteEngineCtx{..} avatarUUID = do
  restMap <- readIORef peAvatarRestWPaletteRef
  case Map.lookup avatarUUID restMap of
    Just p  -> pure p
    Nothing -> do
      p <- mallocBytes peBonePaletteSize :: IO (Ptr Float)
      identityInitPalette p peNumBones
      worldMatsBuf0 <- getOrAllocWorldMatsBuf pe avatarUUID
      palTimeSplit (writePaletteRestOnly p worldMatsBuf0 [0 .. peNumBones - 1])
      modifyIORef' peAvatarRestWPaletteRef (Map.insert avatarUUID p)
      -- Fitted-mesh arc (2026-09-14): the SPLIT-path per-avatar census. This
      -- branch runs once per avatar per restW lifetime, and an appearance change
      -- frees restW — so the census re-fires exactly when the avatar's shape may
      -- have changed, and costs nothing on the (overwhelmingly common) hit path
      -- above. 'worldMatsBuf0' is the buffer the GPU actually skins with, so the
      -- delivered-deviation columns measure the RESULT, not the intent.
      when (fitMeshDiagEnabled && avatarUUID /= nullUUID) $ do
        distMap0 <- readIORef peAvatarDistortionsRef
        ovr0 <- Map.findWithDefault Map.empty avatarUUID <$>
                  readIORef peAvatarJointOverridesRef
        logFitMeshAvatar avatarUUID
          (Map.findWithDefault emptyDistortions avatarUUID distMap0) ovr0 worldMatsBuf0
      -- S3 (OPENGIRL_PALDIRTY): a FRESH restW means the engine palette will be
      -- (re)registered from it (pid mint / re-mint), so any surviving prior-push
      -- world-mats snapshot for this avatar is now STALE and must be dropped —
      -- otherwise S3's first post-rebirth push would compare the fresh solve
      -- against a pre-rebirth snapshot and under-report the dirty set. Dropping
      -- it forces the conservative all-dirty full re-seed (a Nothing lookup in
      -- 'lookupPriorPushWM'). This ties the snapshot's lifetime to restW's
      -- UNIVERSALLY, which is what the lifecycle invariant requires: notably it
      -- covers the LIVE cross-region TP path (TeleportHandler clears restW but
      -- not the snapshot; the OpenGirl TP-site snapshot free sits under the DEAD
      -- tpClearPalettesRef gate that no True writer ever sets), plus any future
      -- restW-rebirth path. The snapshot buffer is pure-Haskell (never handed to
      -- the engine or a worker) and this runs on the render thread → safe to free.
      -- Idempotent with the appearance-invalidation / departed-prune frees (which
      -- already drop the entry → the lookup here is Nothing, a no-op).
      oldPP <- readIORef pePriorPushWMRef
      case Map.lookup avatarUUID oldPP of
        Just stalePP -> do
          free stalePP
          writeIORef pePriorPushWMRef (Map.delete avatarUUID oldPP)
        Nothing -> pure ()
      pure p

-- | STEP-7 full-delete (D re-home): per-MESH invBind159 — BUILD ONCE. Identity-init
-- all 159 slots (B1), scatter only the paired (globalIdx, invBind) slots column-major
-- (B6). Cache the paired globalIdxs alongside the buffer so the per-frame restW refill
-- skips the skin FFI. UUID-keyed (2026-06-21 off-heap-leak fix): a hit is ALWAYS the
-- right mesh (content-addressed identity), so a re-decode under handle-recycling reuses
-- the existing entry instead of orphaning a fresh mallocBytes. Exact extraction of
-- getOrBuildSplitPalettes part (A) (which now calls this) so the pre-loop invBind
-- pre-pass can build the buffer + feed the engine table WITHOUT the draw loop
-- dispatching. Returns (nullPtr, []) when the mesh has no resolvable skin (not cached
-- — the callers gate on rigged/skinned meshes so the retry is cheap and rare).
-- 2026-09-19 (round 58): COLD-PATH SPLIT. A distinct invBind miss costs ~6.5 ms and that is the
-- whole palReHome tail (record: memory/_DC_PALRH_MISS_PRICE_2026-09-19.md), but a miss is three
-- calls plus a buffer fill. Which one it is decides the fix -- cache the skin fetch, amortise the
-- build, or move it off the render thread -- so measure it instead of guessing.
-- DEFAULT OFF: env-off costs one predicate per cold build and emits nothing.
{-# NOINLINE invBindColdOn #-}
invBindColdOn :: Bool
invBindColdOn = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_INVBIND_COLD")

{-# NOINLINE invBindColdFreq #-}
invBindColdFreq :: Double
invBindColdFreq = fromIntegral (unsafePerformIO queryPerformanceFrequency)

{-# INLINE invBindColdNow #-}
invBindColdNow :: IO Int64
invBindColdNow = if invBindColdOn then queryPerformanceCounter else pure 0

{-# INLINE invBindColdMs #-}
invBindColdMs :: Int64 -> Int64 -> Double
invBindColdMs t0 t1 = fromIntegral (t1 - t0) * 1000.0 / max 1.0 invBindColdFreq

-- One line per cold build: the three spans that make up the miss, plus the shape of the work.
invBindColdLog :: Int64 -> Int64 -> Int64 -> Int64 -> Int -> Int -> Int -> IO ()
invBindColdLog t0 t1 t2 t3 npairs nbones nuniq =
  putStrLn $ "[INVBIND-COLD] skin=" ++ show (invBindColdMs t0 t1)
    ++ " pairs=" ++ show (invBindColdMs t1 t2)
    ++ " buf="   ++ show (invBindColdMs t2 t3)
    ++ " tot="   ++ show (invBindColdMs t0 t3)
    ++ " npairs=" ++ show npairs
    ++ " nuniq="  ++ show nuniq
    ++ " bones="  ++ show nbones

{-# INLINABLE ensureMeshInvBind #-}
ensureMeshInvBind :: PaletteEngineCtx -> LLUUID -> MeshBuffersH -> IO (Ptr Float, [Int])
ensureMeshInvBind PaletteEngineCtx{..} meshUUID meshHandle = do
  invMap <- readIORef peMeshInvBindRef
  case Map.lookup meshUUID invMap of
    Just (p, idxs) -> pure (p, idxs)
    Nothing -> do
      cold0  <- invBindColdNow
      skinP  <- mbGetSkinInfo meshHandle
      cold1  <- invBindColdNow
      mPairs <- buildPalettePairsFromSkinPtr skinP lookupJointIndex skeletonBoneCount
      cold2  <- invBindColdNow
      case mPairs of
        Nothing -> pure (nullPtr, [])
        -- 2026-07-02 counter-invisible explosion guard: joints>0 but ZERO
        -- resolvable pairs (e.g. null inv_bind matrices in the asset). Feeding
        -- the identity-init buffer would pass the engine's gate-3
        -- (invBindPtr/=0) and skin as restW(world)×identity = a sim-scale
        -- explosion that NO counter sees (noInvBind=0, UNMAPPED silent).
        -- Treat as no-skin instead → gate-3 holds the mesh (invisible,
        -- counted). Not cached, same as the Nothing arm.
        Just (_jc, []) -> pure (nullPtr, [])
        Just (_jc, pairs) -> do
          p <- mallocBytes peBonePaletteSize :: IO (Ptr Float)
          identityInitPalette p peNumBones
          writeInvBind159 p pairs
          let idxs = map fst pairs
          -- [InvBindDup] detector (2026-07-02): two mesh joints resolving to the
          -- SAME global slot (e.g. "mNeck" + alias "Neck") scatter both invBinds
          -- into one slot, last-wins — vertices weighted to the loser get the
          -- wrong invBind = the bounded "weirdly stretched" class. Slot-level
          -- collapse can't hold both; log the mesh so the class is countable
          -- (fix design = per-mesh-local palette or remap-merge, later).
          let nUniq = Set.size (Set.fromList idxs)
          when (nUniq /= length idxs) $
            putStrLn $ "[InvBindDup] mesh=" ++ show meshUUID
              ++ " dupSlots=" ++ show (length idxs - nUniq)
              ++ " pairs=" ++ show (length idxs)
          -- Fitted-mesh Fix-E diagnostic (throwaway, env-gated, first-seen only).
          when fitMeshDiagEnabled $ logFitMeshDiag meshUUID meshHandle skinP pairs
          cold3 <- invBindColdNow
          when invBindColdOn $
            invBindColdLog cold0 cold1 cold2 cold3 (length pairs) peNumBones nUniq
          modifyIORef' peMeshInvBindRef (Map.insert meshUUID (p, idxs))
          pure (p, idxs)

{-# INLINABLE getOrBuildSplitPalettes #-}
getOrBuildSplitPalettes
  :: PaletteEngineCtx
  -> LLUUID        -- ^ avatarUUID
  -> LLUUID        -- ^ meshUUID (stable identity for the handle-recycling guard)
  -> MeshBuffersH  -- ^ meshHandle
  -> IO (Ptr Float, Ptr Float)   -- ^ (restW palette, invBind159)
getOrBuildSplitPalettes pe@PaletteEngineCtx{..} avatarUUID meshUUID meshHandle = do
  -- (A) per-MESH invBind159 — build-once, extracted to 'ensureMeshInvBind' (STEP-7
  -- full-delete D re-home shares the exact same buffer + peMeshInvBindRef entry).
  (invPtr, pairedIdxs) <- ensureMeshInvBind pe meshUUID meshHandle
  if invPtr == nullPtr
    then pure (nullPtr, nullPtr)
    else do
      -- (B) per-AVATAR restW palette — alloc once (identity-init), REFILL per-frame
      -- (B2: the pose animates). DISTINCT frame-updated set (avatar,mesh) so it does
      -- NOT collide with getOrBuildPalette's peFrameUpdatedPalettesRef (the collapse
      -- blocker). Each mesh writes its own pair-slots once/frame; the union across the
      -- avatar's meshes covers all skinned joints (restW per slot is identical per mesh).
      -- #6 re-home: alloc + BIRTH-FILL-ALL-SLOTS extracted to 'ensureAvatarRestW'
      -- (idempotent, avatarUUID-keyed on peAvatarRestWPaletteRef) so the pre-loop
      -- pid-mint pre-pass shares the SAME restW buffer. Birth-fill rationale
      -- (2026-06-12 #18 transient-distortion): a fresh restW left at IDENTITY makes
      -- the GPU multiply identity×invBind = collapsed skin; worldMatsBuf is validly
      -- posed by the getOrBuildPalette PRECONDITION and filling ALL numBones slots
      -- covers the avatar's other meshes sharing this palette this frame.
      restPtr <- ensureAvatarRestW pe avatarUUID
      alreadyF <- Set.member (meshHandle, avatarUUID) <$> readIORef peFrameUpdatedRestWRef
      unless alreadyF $ do
        -- posesSubstantial guard (mirror getOrBuildPalette:900) — keep the last-good
        -- restW on near-zero-weight ease-out to avoid a T-pose flash. getOrBuildPalette
        -- populated peFrameAnimCacheRef for this avatar this frame.
        substantial <- Map.findWithDefault True avatarUUID <$> readIORef peFrameAnimCacheRef
        -- F1 (S1a): under gather-ON this per-frame restW refill is DEAD WORK — the
        -- engine transposes worldMats straight into staging via the push-site gather
        -- call, and NOTHING reads restPtr between these writes and the next frame's
        -- overwrite (the sole restPtr consumers are the birth register/cold-fill,
        -- served by ensureAvatarRestW's birth-fill, and the push-site legacy write on
        -- oracle frames, which writes restPtr itself). Skipping it also unblocks the
        -- later restPtr-drop (S1c). Gather-OFF ⇒ byte-identical (writes every frame).
        when (substantial && not palGatherCppEnabled) $ do
          worldMatsBuf <- getOrAllocWorldMatsBuf pe avatarUUID
          palTimeSplit (writePaletteRestOnly restPtr worldMatsBuf pairedIdxs)
        modifyIORef' peFrameUpdatedRestWRef (Set.insert (meshHandle, avatarUUID))
      pure (restPtr, invPtr)

