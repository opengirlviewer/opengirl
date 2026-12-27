{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
-- | Viewer.SceneDoubleBuffer
--
-- Persistent double-buffered scene-graph copy (BoxName perf arc, 2026-06-25).
--
-- == What this is
--
-- A persistent worker thread that runs the PURE-HASKELL scene resolve +
-- cull + sort OFF the render thread, publishing a fully-NF-forced 'ResolvedBundle'.
-- The render thread draws from the LAST completed bundle (lag-1) while the worker
-- builds the next — so even a 16ms build never stalls the draw.
--
-- == WORKER #2 (2026-07-12 bottleneck report §5): consumer-stage fan-out
--
-- The SDB worker's stages (resolve → cullSort → ready/palPre/spinners) ran
-- sequentially; at dense venues workerMs (126.9 med) exceeded render p50, so
-- bundleAge climbed to 2–3 and freshness-gated consumers fell back to the render
-- spine. The three INDEPENDENT consumer stages (ready ∥ palPre ∥ spinners) now
-- fan out across a small SDB-worker-DRIVEN pool ('ConsumerPool') after the
-- resolve+cullSort barrier: each forces ONLY its own output (sole-forcer, I1..I8
-- preserved), reads the immutable 'parentCache0' snapshot, and the SDB worker
-- does the deterministic parent-memo merge single-threaded after the join. The
-- resolve+cullSort critical path stays single-threaded (the honest ceiling; a
-- cullSort-internal split is the future stretch goal). Opt-OUT OPENGIRL_WORKER2=0
-- restores the sequential stages byte-identically.
--
-- == Why the worker uses the PURE-HASKELL path (not the C++ resolve)
--
-- The C++ resolve ('c_scene_resolve_transforms') writes the engine global
-- @g_resolvedXform@, which the engine draw pass READS
-- (@scene_resolve_lookup_xform@). Running it on a worker while the render thread
-- draws = a data race on that global → crash. 'resolveTransformsP2' (+ Haskell
-- 'frustumCull') touches NO C++ global, so it is worker-safe. It also skips the
-- Haskell→C++ marshal entirely.
--
-- == The AV-safety contract (the load-bearing part — read DESIGN doc §invariants)
--
-- GHC optimistic blackholing under @-xn@ AVs iff TWO threads force the SAME thunk
-- concurrently. We guarantee that never happens:
--
--   * I1 — the worker's resolve ('resolveWorldTransformAnimatedGo') reads ONLY
--     strict scalar fields (pos/rot/scale/parent/state/pcode/fullid). On a WHNF
--     record those are plain memory reads — not thunk evaluation. The render
--     thread WHNF-forces the snapshot before handoff so every record is WHNF.
--   * I2 — the worker applies angVel ITSELF (here, 'applyAngVelLocal') from the
--     raw snapshot; it NEVER touches the render thread's lazy @objectsAngVel@
--     'Map.map' (whose value-thunks the render thread forces for dcArray pokes).
--   * I3 — before publishing, the worker @deepseq@s the WHOLE bundle including
--     every SceneObject COLLECTION field (textures/faces/materials/overrides/
--     mesh/sculpt). The worker is thus the SOLE forcer of those collection
--     thunks, and it forces them one frame AHEAD of any render read: a carried
--     record (Data.Map structural share / @peekTransformUpdate@ by-ref copy) was
--     already forced when the worker built the PRIOR bundle, so the render
--     thread always reads already-evaluated values. Only NEW/changed records
--     actually compute (cost tracks the change-rate, not the full set). This is
--     BoxName's rec — robust regardless of sharing AND moves collection-forcing
--     off the render thread (worker-side @deepseq@ is the de-thread WIN, the
--     opposite of the render-side forcing tax that sank the eviction brick).
--   * I6 — 'warmResolveCAFs' force-evaluates the skeleton/attachment CAFs the
--     resolve reads, so the worker never races the render thread forcing a cold
--     CAF on frame 1.
--   * I8 — the worker frees no buffer, and calls engine FFI ONLY where the engine
--     owns the memory for the whole process lifetime: INC-5's CullState rows and —
--     RESOLVE RELOCATION INC-1 — 'scene_joint_snapshot_acquire'/'_release'. It
--     never dereferences a PALETTE pointer; the render thread deep-copies the
--     joint mats into the engine's ring, so CLAUDE.md's render-thread-frees rule
--     holds vacuously here rather than delicately.
--
-- == Lifecycle
--
-- Spawn once at login (mirror 'SkinWorkerPool'); survives the session; killed
-- before renderer shutdown. On TP/scene-reset call 'resolveWorkerClear' to drop
-- in-flight work + the stale bundle (an epoch guards against a late stale write).
--
-- == INLINE discipline (CLAUDE.md)
--
-- Exported functions carry @{-# INLINE #-}@ except the worker loop
-- ('resolveWorkerLoop'), a self-recursive 'forever' GHC cannot inline (mirrors
-- 'skinWorker' / 'meshLodWorker').
module Viewer.SceneDoubleBuffer
  ( ResolvedBundle(..)
  , BuildStages(..)            -- rung 0a (2026-07-11 bottleneck report)
  , ReadyGroupPre(..)
  , PalPre(..)
  , ResolveWorker
  , Ent                        -- RESOLVE RELOCATION INC-4: the SHIPPED row (no M44)
  , EntM                       -- RESOLVE RELOCATION INC-4: the four-field row (HUD / oracle / =0 resolve)
  , bindDrawResolveState       -- RESOLVE RELOCATION INC-4: render-thread transform bind
  , drawResolveBindStats       -- RESOLVE RELOCATION INC-4: [ENTSLIM] witness readback
  , resolveBindEnabled         -- [HEALTH] feature-map
  , resolveRowCap              -- C1 ROWCAP: configured whole-domain resolve cap
  , resolveRowCapAllows        -- C1 focused policy witness
  , WorkItem(..)
  , JointSnapPub(..)           -- RESOLVE RELOCATION INC-1: render-side publish stats
  , emptyJointSnapPub
    -- [JLKILL] (2026-07-31) — INC-3's unkept promise. The render thread asks
    -- 'jointLookupNeededOnFrame' whether ANY consumer of the boxed
    -- 'snapshotJointLookup' exists this frame, and skips the O(avatars x NJ) build
    -- when the answer is no. The predicate lives HERE, next to every consumer it
    -- describes, so it cannot drift from them.
  , jointLookupNeededOnFrame
  , resolveWorkerLiveArmed     -- the worker's live-arm predicate, one spelling
  , jlKillEnabled              -- [HEALTH] feature-map
  , newResolveWorker
  , warmResolveCAFs
  , resolveWorkerDispatch
  , resolveWorkerAwait
  , resolveWorkerLatest
  , resolveWorkerClear
  , resolveWorkerEpoch
  , resolveWorkerStats
  , resolveWorkerCensus          -- CENSUS-V2 (2026-07-27): worker-private retention counts
  , neverBlockEnabled            -- [HEALTH] feature-map (NEVER-BLOCK, 2026-08-06)
  , worker2Enabled               -- [HEALTH] feature-map (2026-07-12)
  , cullSortBucketEnabled        -- [HEALTH] feature-map (2026-07-12)
  , workerReadyIncrEnabled       -- [HEALTH] feature-map (READY-INCR, 2026-07-13)
  , palRootsEnabled              -- PALROOTS (2026-09-04): avatar-root dedup on the worker (default-ON)
  , palRootsNegCtlEnabled        -- PALROOTS negctl: worker drops one root => [PALPREP-W] roots= MUST drift
  , palRehomeTabEnabled          -- PALREHOME-TAB (2026-09-04): POD pair table for the palRehome walk (default-ON)
  , palRehomeTabNegCtlEnabled    -- PALREHOME-TAB negctl: reference row perturbed => [PALREHOME-TAB] mism MUST be >=1
    -- [NANHUNT] CATALOG #13 NaN-safety, shared with OpenGirl.hs's copy of the
    -- angVel integrator so the two Haskell guards CANNOT drift apart. The four
    -- copies of this math are the bug's whole surface; one shared predicate.
  , nhBadS                       -- the ONLY admissible non-finite test
  , nanhuntGuardEnabled          -- [HEALTH] feature-map (OPENGIRL_NANHUNT_GUARD)
  , nanhuntGuardSkip             -- the guard's counted witness
  , workerStageSnapshot          -- [BMAP] (2026-08-05): cumulative per-stage worker cost
  , workerStageNames
  ) where

import Data.IORef
import Data.Bits (xor, shiftL, (.|.))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Data.Int (Int64)
import Data.Word (Word8, Word32, Word64)
import Data.List (sortOn, foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Viewer.PoolSizing as PS   -- C3: the ONE sizing authority
import Viewer.CollectJournal (mergeCollectJournal, collectJournalForBuild)
import qualified Data.IntSet as IntSet
import qualified Data.IntMap.Strict as IntMap
import Data.IntMap.Strict (IntMap)
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import Data.Array (accumArray, elems, Array)
import Foreign.Marshal.Alloc (mallocBytes, alloca, allocaBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, nullPtr, castPtr, plusPtr)
import Foreign.Storable (peek, poke, peekElemOff, pokeElemOff, peekByteOff)
-- RIP-OUT #4 [MARSHALINCR-ORACLE]: byte-exact compare of the INCREMENTAL input
-- buffer against a FULL re-marshal of the same rows. memcmp rather than a Haskell
-- loop because the comparison must be over the raw 79-byte rows exactly as the
-- engine reads them, with no Storable re-interpretation in between (a peek-based
-- compare would re-run the very marshal it is auditing).
import Foreign.C.Types (CInt(..), CSize(..))
-- RESOLVE RELOCATION INC-2 (the shadow): selfUUID reaches the engine as 16 raw
-- bytes, exactly as 'SceneResolve.resolveTransformsCpp' passes it.
import qualified Data.ByteString.Unsafe as BSU
-- RESOLVE RELOCATION INC-1 [JOINTSNAP-ORACLE]: EPS=0 means BIT equality, which is
-- also the only NaN-safe way to say it (an identical NaN on both sides must not
-- read as drift — the oracle's-own-NaN-compare trap, banked 2026-07-13 rule 9).
import GHC.Float (castFloatToWord32)
import Control.Monad (when, forM_, foldM, replicateM)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
  ( MVar, newEmptyMVar, newMVar, takeMVar, putMVar, tryPutMVar, withMVar )
import Control.Exception (SomeException, try, evaluate, displayException, toException)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import System.Timeout (timeout)
-- C3: getNumCapabilities is gone from this module — 'worker2Threads' was its only
-- caller, and the capability count is now derived by Viewer.PoolSizing, not re-read here.
import GHC.Conc (getAllocationCounter)
import GHC.Exts (reallyUnsafePtrEquality#, isTrue#)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, RTSStats(..))
import Linear (V3(..), V4(..), M44, Quaternion(..), (!*!))

import LLCommon.UUID (LLUUID(..), uuidToMeshHash, uuidBytes)
import LLPrimitive.TextureEntry (LLTextureEntry)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.Animesh (sculptTypeMarksAnimesh, sculptTypeDrawsOwn, animeshDrawEnabled)
import Viewer.SceneFFI
  ( SlimObj(..)
    -- RESOLVE RELOCATION INC-1: the engine-owned joint snapshot. Added to the
    -- EXISTING FFI module (no new module => no new binary-layout perturbation =>
    -- no TP-breakage class, CLAUDE.md module-extraction rule).
  , c_scene_joint_snapshot_acquire, c_scene_joint_snapshot_release
  , c_scene_joint_snapshot_intent
  , jointSnapTokNone
    -- RESOLVE RELOCATION INC-2: the caller-state resolve surface (the SHADOW).
    -- Same reasoning as INC-1 — the bindings go in the EXISTING FFI module.
  , ResolveInput, OutXform(..), resolveInputSize, outXformSize, sceneObjectToResolveInput
    -- RESOLVE RELOCATION INC-5: the record-free input marshal.
  , pokeResolveInputFrom
  , c_scene_resolve_transforms_ex, c_scene_resolve_get_ordered_visible_ex
  , c_scene_resolve_gen_ex, sceneResolveExAbi, resolveExAbiExpected
  , c_scene_resolve_hud_candidates_ex   -- lane-HPFEED SDBW
  , resolveExBailSentinel
    -- RESOLVE RELOCATION INC-4: the DRAW BIND (the ping-pong read-through).
  , c_scene_resolve_bind_draw_state, c_scene_resolve_draw_bound_state
  , c_scene_resolve_bind_stats, c_scene_resolve_lookup_xform_ex
  , sceneResolveBindAbi, resolveBindAbiExpected
    -- L2-R3: the palPre + spinner lanes over a persistent engine mirror.
  , WorkerLanes(..), sceneWorkerLanes, sceneWorkerLanesPerf
  , sceneWorkerLanesCensus )
import Viewer.SlimSpine (SlimSpine, slimConsumersEnabled)
import Viewer.Camera (Vec3, mat4LookAt, mat4Perspective, setProjLensShift, LensShift(..), columnMajorToM44, radians)
import Viewer.PrimGeom (JointLookup, noJointLookup, llPcodeAvatar)
import Viewer.Avatar.RootLift (rootLiftEnabled)
import Viewer.Skeleton (defaultSkeleton, defaultBodySize, defaultPelvisToFoot, attachmentJointIndices)
import Viewer.SceneResolve
  ( resolveTransformsP2, frustumCull, ResolveP2State(..), initResolveP2State
  -- INC-3: hudRes STAYS Haskell on the engine-driven arm, and it must be the SAME
  -- hudRes the render thread's mBundle==Nothing path builds — a second copy here
  -- would show a different HUD for one frame at every TP/frame-0 boundary.
  , buildHudResolved
  , buildHudResolvedFrom )  -- lane-HPFEED SDBW: the same fold over the engine's candidate lids
-- cullSort RELOCATION INC-1 (shadow measure). SceneCullFFI's closure is
-- Camera/SceneTypes/SceneFFI — none import this module, so no cycle. Added to the
-- EXISTING FFI module rather than a new one: no new module ⇒ no new binary-layout
-- perturbation ⇒ no TP-breakage class (CLAUDE.md module-extraction rule).
import Viewer.SceneCullFFI
  ( normalizeFrustumPlane, extractFrustumPlanes, pokeResolvedCullRow, cullOrderRows
  , cullOrderMaxRows, cullOrderRowBytes, c_scene_cull_order_abi
    -- INC-5: engine-resident rows on a worker-owned CullState.
  , cullStateCreate, cullStateRows, cullStateResident, cullOrderState
  , c_scene_cull_state_abi )
-- S3 Phase-A grouping (worker-side): 'findAvatarParent' lives in Viewer.Frame.DrawLoop,
-- a leaf w.r.t. this module (its closure is SceneTypes/PrimGeom/Skeleton/Camera — none
-- import SceneDoubleBuffer), so this import introduces NO cycle.
import Viewer.Frame.DrawLoop (findAvatarParent)
import Viewer.Frame.AvatarClosure (readyPipeClosureEnabled, readinessPopulation)
import qualified Viewer.Frame.VisCore as VC
import qualified Viewer.Frame.NameTagFast as NTF
import qualified Viewer.Frame.ArrLat as ArrLat
-- RESOLVE RELOCATION INC-2: THE blessed oracle float comparators (rule 9 --
-- "one documented comparator set so future oracles can't recreate ad-hoc IEEE
-- (==)"). A leaf w.r.t. this module (its closure is GHC.Float / Linear /
-- Viewer.Camera), so no cycle. [RESOLVERELOC-SHADOW]'s transform compare uses
-- these rather than a fourth private copy.
import Viewer.OracleCompare
  ( eqFloatBits, eqVec3Bits, eqM44Bits
    -- The IEEE NaN-aware tier. That module keeps these "ONLY for oracles that
    -- deliberately want IEEE tolerance (e.g. two compute paths that may legally
    -- produce -0.0 vs +0.0 or different NaN payloads for the same degenerate
    -- input)" -- which is precisely a Haskell-resolve-vs-C++-resolve compare.
  , eqFloatIEEENaNAware, eqVec3IEEENaNAware, eqM44IEEENaNAware )

-- ---------------------------------------------------------------------------
-- The bundle (what the render thread draws from, lag-1)
-- ---------------------------------------------------------------------------

-- | The fully-NF-forced resolved scene the render thread draws from. Every
-- field — including the SceneObject COLLECTION fields inside the object maps and
-- the resolved tuple lists — is @deepseq@'d on the worker BEFORE this is
-- published (I3). The render thread therefore reads zero thunks.
--
-- visFP / thisVisLIDs / deltas are intentionally NOT in the bundle: the render
-- thread computes them from 'rbVisible' (lag-1) exactly as today, so the whole
-- delta/draw-cache machinery stays render-side and self-consistent over the
-- lag-1 visible set (no split lag-0/lag-1 stream).
-- | Rung 0a (2026-07-11 bottleneck report §3): per-stage buildBundle timers. The
-- Inc-0 'rbBuildUs' total (workerMs 164.5 med @84av) is a 10× overshoot vs the
-- design's 8–15 ms estimate; this splits it into its named suspects so the
-- overshoot is attributable. All microseconds (monotonic-clock deltas); the FIRST
-- SEVEN fields SUM to 'rbBuildUs' by construction (contiguous non-overlapping
-- brackets). All strict ⇒ WHNF == NF, so the field's strictness in 'ResolvedBundle'
-- fully forces it (no extra force needed in 'forceBundle').
--
-- The two trailing fields are SUB-ATTRIBUTIONS OF 'bsCullSortUs', not new stages:
-- they overlap it by design and must never be added to the seven. Added 2026-07-26
-- because a stage total alone cannot distinguish work from a GC pause that landed in
-- the bracket, and the cullSort stage was known to swing >4x at a fixed venue.
data BuildStages = BuildStages
  { bsAngVelUs   :: !Int64   -- ^ Map.map applyAngVelLocal over ALL objects (forced NF)
  , bsResolveUs  :: !Int64   -- ^ resolveTransformsP2 (structural/incremental resolve, spine-forced)
  , bsCullSortUs :: !Int64   -- ^ frustumCull + nearest-first sortOn + rbVisibleIndex build (visible forced NF)
  , bsReadyUs    :: !Int64   -- ^ S3 readyGroups Phase-A grouping walk (+ 1d parent-cache backfill; forced NF)
  , bsPalPreUs   :: !Int64   -- ^ Inc-1 palPre fold + force (0 when wiPalPrepOn=False / gated off)
  , bsSpinnersUs :: !Int64   -- ^ Rung 3a spinner-membership selection walk (Map.elems objAng + 64-deep ancestry) + force (0 when wiSpinnerWorkerOn=False)
  , bsForceUs    :: !Int64   -- ^ residual forceBundle (objRaw/nearbyAll/hud + cheap re-walks)
  , bsCullSortGcUs    :: !Int64  -- ^ SUBSET of bsCullSortUs: RTS gc_elapsed_ns delta across the stage (0 without @-T@)
  , bsCullSortForceUs :: !Int64  -- ^ SUBSET of bsCullSortUs: transform-force sub-bracket (MT: slowest lane's; sequential: its own)
  }

emptyBuildStages :: BuildStages
emptyBuildStages = BuildStages 0 0 0 0 0 0 0 0 0

data ResolvedBundle = ResolvedBundle
  { rbObjectsRaw    :: !(Map.Map Word32 SceneObject)  -- ^ raw snapshot this bundle resolved (lag-1)
  , rbObjectsAngVel :: !(Map.Map Word32 SceneObject)  -- ^ angVel-applied (worker-local, isolated)
  , rbNearbyAll     :: !(Map.Map Word32 SceneObject)  -- ^ nearby set used for the resolve
  , rbCollectDirty  :: !(Maybe (Set.Set Word32))      -- ^ CollectShard dirty journal from the same frame as rbNearbyAll
  , rbCollectArrived :: !(Set.Set Word32)             -- ^ exact cache arrivals from the same frame as rbNearbyAll
  , rbVisible       :: ![Ent]  -- ^ culled + distance-sorted. INC-4: three fields, NOT four — see 'Ent'.
  , rbVisibleIndex  :: !(IntMap Ent)  -- ^ soLocalID -> the SAME entry in rbVisible (delta-build O(change-set) lookup; NF-forced)
  , rbVisAvatars    :: ![Ent]  -- ^ H1 NAMETAG_FAST (lane B, VISPHASE 2026-09-28): the avatar entries of rbVisible, IN rbVisible ORDER, filtered once on the worker (spine forced; entries shared with rbVisible). The render-side name-tag build reads this + the held rows instead of walking ~14k visible rows.
  , rbHud           :: ![EntM]  -- ^ HUD resolved. KEEPS its M44: the HUD resolve stays Haskell (design 7.2), it is never in a CullState, and 'HudRender'/'HUDInteraction' read the matrix directly.
  , rbXformState    :: !(Ptr ())
      -- ^ RESOLVE RELOCATION INC-4: the 'CullState' holding THIS bundle's
      -- transforms — half of the worker's ping-pong pair. 'nullPtr' when the
      -- engine resolve did not produce this bundle (the @=0@ arm, a worker bail,
      -- an empty frame), in which case the render thread binds nothing and the
      -- draw builder recomputes exactly as it did before INC-4.
  , rbXformGen      :: !Word64
      -- ^ INC-4: @st.resolveGen@ at the moment this bundle was published. The
      -- render thread binds it with the pointer and the engine re-checks it on
      -- EVERY lookup, so a worker that has moved on to overwriting this state
      -- turns the read-through off for the rest of the frame instead of handing
      -- back a row from the wrong bundle. THE CROSS-STATE GUARD, not a freshness
      -- field. 0 when 'rbXformState' is 'nullPtr'.
  , rbPrimCount     :: !Int                            -- ^ resolve emitted count (== old length resolved)
  , rbCulled        :: !Int                            -- ^ primCount - length visible
  , rbReadyGroups   :: !(Map.Map Word32 ReadyGroupPre) -- ^ S3: worker-side Phase-A readiness grouping (rootLID -> group)
  , rbSpinners      :: ![SceneObject]                  -- ^ Rung 3a (2026-07-11): the angVel-driven spinner set (self+avatars excluded, 64-deep ancestry-walked over rbObjectsAngVel), moved off the render spine. The render-side transform-poke iterates this + runs buildObjectDraw + the FFI. objAng records (NF via forceSpinners). Empty when wiSpinnerWorkerOn=False (render falls back to a live selection).
  , rbPalPre        :: !(Maybe PalPre)                 -- ^ Inc-1: worker-side palPrep Grade-A products (Nothing if the per-fold try caught an exception)
  , rbFrameStamp    :: !Int                            -- ^ Inc-0: the frame (wiFrameCount) whose input this bundle resolved; render computes bundleAge = frameCount - rbFrameStamp
  , rbBuildUs       :: !Int64                          -- ^ Inc-0: worker buildBundle wall time (microseconds, monotonic-clock delta)
  , rbStageUs       :: !BuildStages                    -- ^ Rung 0a: per-stage split of rbBuildUs (angVel/resolve/cullSort/ready/palPre/force)
  , rbVisLidsAsc    :: !(Maybe VC.VisLids)
      -- ^ VISCORE (CPU arc lane B rung 1, 2026-09-23): the keys of 'rbVisibleIndex' (== the lids of
      -- 'rbVisible'), strictly ascending, in a pinned buffer this bundle owns. The render thread hands it to
      -- the C++ visible-set core instead of re-walking 'rbVisible'. Nothing under OPENGIRL_VISCORE=0.
  }

-- | Worker-precomputed palPrep Grade-A products (WORKER-WIDENING Increment 1,
-- 2026-07-11). ONE @foldl'@ over the worker's own 'rbVisible' (pre-sticky, its
-- culled+sorted output) produces every per-visible product the render-side
-- palette pre-pass needs EXCEPT the camera-dependent d2.
-- The render thread merges the sticky-held residue (@heldRows@) from the SAME
-- fold step (byte-identical by @foldl'@ associativity), then does the O(avatars)
-- d2/budget pass against the CURRENT-frame camera and the gen-gated cache
-- backfill. The worker fold uses a WORKER-PRIVATE 'findAvatarParent' memo
-- ('rwParentCache', gen-gated) over its own NF @objRaw@, so no cross-thread thunk
-- forcing (I8/AV class).
--
-- SLIM-HANDOFF FIX (2026-07-11 #2): this record carries NO full lid->parent map.
-- Materializing a fresh ~O(visible) @Map Word32 (Maybe SceneObject)@ every bundle
-- (+ the deepseq walk over it in 'forcePalPre') was the dominant remaining
-- workerMs term and cost MORE than the render-side fold it replaced (that fold
-- does inline cache lookups and only backfills the MISSES). Instead we ship
-- 'ppInsRev' = ONLY the worker-cache misses this bundle (near-EMPTY at settle;
-- the churned lids during churn) — exactly the render fold's own @insRev@ backfill
-- semantics, worker-side.
data PalPre = PalPre
  { ppPairsRev      :: ![(SceneObject, SceneObject)]          -- ^ (child, avatar-parent), rawVis CONS (reverse) order
  , ppAvatarUUIDs   :: !(Set.Set LLUUID)                      -- ^ accU over rawVis (soFullID of pcode==avatar objects)
  , ppAttachParents :: !(Set.Set Word32)                      -- ^ accP over rawVis (nonzero soParentID)
  , ppAvRowsRev     :: ![(LLUUID, (Float, Float, Float))]     -- ^ avatar (fullID, world center), rawVis CONS order, dups preserved — NO d2 (camera stays render-side)
  , ppInsRev        :: ![(Word32, Maybe SceneObject)]         -- ^ SLIM-HANDOFF: ONLY this bundle's worker-cache MISSES (lid -> resolved parent) for the render peParentCacheRef backfill. Near-empty at settle; NOT the full visible set.
  , ppGen           :: !Word64                                -- ^ wiCurGen the fold ran against (render gen-gates the cache backfill on this)
  , ppAvRoots       :: !(Set.Set LLUUID)                      -- ^ PALROOTS (2026-09-04): { soFullID p | (_, p) <- ppPairsRev } — the ~50 distinct avatar roots of the ~10k pairs, dedup'd HERE (IntSet on soLocalID, then projected through objRaw) so the render thread never rebuilds it from 16-byte LLUUID compares. 'Set.empty' when palRootsEnabled=False.
  , ppPairTab       :: !(Maybe (Int, ForeignPtr Word64))      -- ^ PALREHOME-TAB (2026-09-04): the SAME pairs as a POD table in VISIBLE order — 6 Word64 per entry: [lid | avLid<<32, avHi, avLo, meshHi, meshLo, hasMesh]. Built in IO by 'buildPairTab' inside the palPre job AFTER the fold is forced (worker = sole writer; the render thread only peeks). 'Nothing' when palRehomeTabEnabled=False.
  }

-- | Worker-precomputed Phase-A readiness grouping (S3 increment, 2026-07-10). One
-- entry per avatar root that has visible mesh parts this bundle. Moves the pure
-- 'findAvatarParent' grouping fold (was DrawLoopBody 'computeReadyAvatars' Phase-A)
-- off the render thread onto the already-idle SDB worker. Value-identical because
-- worker and render group the SAME bundle. The render side derives the per-frame
-- 'rgDirty' bit FRESH from 'rgpPartLids' ∩ the frame's readiness-dirty union — the
-- dirty flag is NOT stored here (and NOT a sig input). 'rgpSig' is the FULL folded
-- membership+texture signature (mesh-XOR ⊕ texSig×0xC2B2AE3D27D4EB4F ⊕
-- count×0x9E3779B97F4A7C15), bit-identical to the render-side @finalSig@.
data ReadyGroupPre = ReadyGroupPre
  { rgpRoot     :: !SceneObject               -- ^ avatar-root object (uuid + baked textures)
  , rgpParts    :: ![(SceneObject, LLUUID)]   -- ^ (part, meshID) pairs for the render-side Phase-B fold
  , rgpPartLids :: !IntSet.IntSet             -- ^ part localIDs (render derives rgDirty fresh vs the dirty union)
  , rgpSig      :: !Word64                    -- ^ full membership+texture signature (== render finalSig)
  , rgpCount    :: !Int                       -- ^ part count
  }

-- ---------------------------------------------------------------------------
-- RESOLVE RELOCATION INC-1 — render-side publish stats for the [JOINTSNAP] line
-- ---------------------------------------------------------------------------

-- | What the render thread learned when it published this frame's joint snapshot
-- ('PaletteEngine.publishJointSnapshot'), carried to the worker so the ONE
-- @[JOINTSNAP]@ witness line can be emitted from ONE place with fields that are
-- all from the SAME frame. The alternative — printing render-side fields on the
-- render thread and worker-side fields in the worker — would split the witness
-- across a lag-1 boundary and make @slot@/@claimed@ incomparable.
--
-- The WorkItem is the existing race-free render->worker channel; nothing here is
-- read by anything but the diagnostic print.
-- INTENT PACING: 'jspSlot' / 'jspN' / 'jspMs' are STICKY — they describe the LAST
-- ACTUAL PUBLISH, not necessarily this frame. On a paced-skip frame they carry
-- forward unchanged and 'jspIntent' is 0. That stickiness is what keeps the
-- oracle's slot pairing meaningful once publishes stop happening every frame.
data JointSnapPub = JointSnapPub
  { jspN      :: !Int      -- ^ avatars in the last publish (0 is legal, not a failure)
  , jspSlot   :: !Int      -- ^ ring slot of the LAST publish (-1 = nothing published yet)
  , jspReuseN :: !Int      -- ^ running claim-exclusion count (see engine INC-1 block)
  , jspMs     :: !Double   -- ^ render cost of the last publish, INCLUDING the FFI (0 on a skip frame)
  , jspIntent :: !Int      -- ^ 1 if THIS frame published (intent was outstanding, or eager)
  , jspSkipN  :: !Int      -- ^ running count of frames the pacing skipped
  } deriving (Eq, Show)

-- | The "nothing published yet" value (frame 0, before the first publish).
emptyJointSnapPub :: JointSnapPub
emptyJointSnapPub = JointSnapPub { jspN = 0, jspSlot = -1, jspReuseN = 0, jspMs = 0
                                 , jspIntent = 0, jspSkipN = 0 }

-- ---------------------------------------------------------------------------
-- The work-item (what the render thread hands the worker per frame)
-- ---------------------------------------------------------------------------

-- | Per-frame inputs handed to the worker. The render thread MUST have
-- WHNF-forced @wiObjectsRaw@'s records before dispatch (I1) and the
-- @wiJointLookup@ snapshot's matrices to NF (it reads render-owned palette
-- buffers, so it is snapshotted render-side). All maps are point-in-time
-- immutable snapshots; the worker reads only strict scalar fields from them.
data WorkItem = WorkItem
  { wiObjectsRaw  :: !(Map.Map Word32 SceneObject)  -- ^ raw snapshot (records WHNF-forced render-side)
  , wiNearbyAll   :: !(Map.Map Word32 SceneObject)  -- ^ nearby set (render-computed, same frame)
  , wiCollectDirty :: !(Maybe (Set.Set Word32))     -- ^ dirty journal aligned with wiNearbyAll
  , wiCollectArrived :: !(Set.Set Word32)           -- ^ exact cache arrivals aligned with wiNearbyAll
  , wiCamEng      :: !Vec3
  , wiFocus       :: !Vec3
  , wiLensShift   :: !LensShift  -- ^ FREE: strict POD (two strict Floats, G2) captured with the render camera; never read live by workers.
  , wiWinW        :: !Int
  , wiWinH        :: !Int
  , wiJointLookup :: !JointLookup                    -- ^ NF-forced render-side snapshot. [JLKILL]: only MEANINGFUL when 'wiJointLookupOk'; otherwise it is 'noJointLookup' because no consumer was predicted for this frame.
  , wiJointLookupOk :: !Bool                         -- ^ [JLKILL]: 'wiJointLookup' was actually built this frame. False => the render thread predicted no consumer (see 'jointLookupNeededOnFrame'); any worker path that turns out to need joint data must source it from the ENGINE slot ('jointLookupFromSnap'), never read the placeholder as if it were an empty pose.
  , wiSelfUUID    :: !LLUUID                          -- ^ own avatar (angVel-excluded)
  , wiAngvelTime  :: !Float                           -- ^ monotonic angVel accumulator
  , wiCurGen      :: !Word64
  , wiStructGen   :: !Word64                          -- ^ NEARBYFP-V2 (2026-07-12): sceneGetStructGeneration captured frame-top. Keys resolveTransformsP2's static-membership rebuild (bumps only on add/remove/reparent/clear) instead of the per-frame-churny wiCurGen. Quiet-replace movers are caught by the srcFP-delta in the incremental branch.
  , wiParentGen   :: !Word64                          -- ^ PHASE-2 rung-2a: the gen to key the worker's 'rwParentCache' on (render chooses struct-gen when OPENGIRL_PARENT_GEN_KEY, else curGen). SEPARATE from wiCurGen, which still keys resolveTransformsP2's incremental cache (must stay the content/transform gen).
  , wiTerseMoved  :: !IntSet.IntSet
  , wiForceFresh  :: !(Maybe (Set.Set Word32))       -- ^ force-specific exact-snapshot journal: Nothing = full remarshal; Just = deep-field replacement candidates. Independent of CollectShard's feature gate.
  , wiSlimSpine   :: !(IntMap SlimObj)                -- ^ off-heap S1 Unit-0 (2026-07-16): the SlimObj spine store, keyset-identical to wiObjectsRaw ([SLIMSPINE-KEYS] gate). Spine-only stage DECISIONS (units 1-5) read fields here instead of forcing boxed records; carried SceneObject refs in bundle tuples are unchanged this increment.
  , wiMyAvLID     :: !Word32                          -- ^ own avatar localId (always visible)
  , wiFrameCount  :: !Int                             -- ^ Inc-0: dispatching frame number (stamped into rbFrameStamp for bundleAge)
  , wiPalPrepNegCtl :: !Bool                          -- ^ Inc-1 NEGCTL (gate-leg-only): worker omits one avatar row from ppAvRowsRev → the render-side [PALPREP-W] oracle MUST report drift≥1 (comparator-liveness)
  , wiPalPrepOn   :: !Bool                            -- ^ Inc-1 master gate, threaded from palPrepWorkerEnabled: when False the worker SKIPS the palPre fold entirely (rbPalPre=Nothing). Added 2026-07-11 late-eve: the original build computed the fold unconditionally, so the =0 opt-out never lightened the worker — which Inc-0's own instrumentation then revealed to be ALREADY SATURATED at dense venues (~140-150ms baseline @70-84av, bundleAge 2-3 = the whole viewer on stale culls at exactly the crowds that matter; the "8-15ms worker" was folklore, measured never). The flag must gate BOTH sides.
  , wiJointSnapPub :: !JointSnapPub                 -- ^ RESOLVE RELOCATION INC-1: LAST-publish joint-snapshot stats (diagnostic transport only — the DATA lives in the engine ring, claimed by the worker)
  , wiJointSnapRefOk :: !Bool                       -- ^ [JLKILL]: 'wiJointSnapRef' was pinned by a publish that actually built the lookup. False => the pin is stale (a publish landed outside the [JLKILL] window) and the oracle MUST skip: comparing the engine's current slot against a lookup from a previous 240-frame window would report a whole-pose AGE difference as drift.
  , wiJointSnapRef :: !JointLookup                  -- ^ INC-1 oracle REFERENCE: the boxed 'snapshotJointLookup' taken at the instant of the LAST PUBLISH. Under intent pacing that frame is not always this frame, so the oracle must compare the engine's copy against the lookup from the SAME wmBuf read — comparing it against 'wiJointLookup' would report a one-frame age difference as drift. On an eager/publish frame these are the same value.
  , wiSpinnerWorkerOn :: !Bool                      -- ^ Rung 3a master gate, threaded from spinnerWorkerEnabled: when False the worker SKIPS the spinner-membership fold (rbSpinners=[]) and the render computes it live. Gates BOTH sides (empty => no worker cost AND render fallback).
  }

-- ---------------------------------------------------------------------------
-- WORKER #2 (2026-07-12 bottleneck report §5): consumer-stage fan-out pool
-- ---------------------------------------------------------------------------
--
-- The SDB worker's stages (buildBundle) run sequentially over its own snapshot.
-- The data-dep graph:
--
--   angVel ─┬─────────────────────────────→ spinners   (needs only objAng)
--           └→ resolve → cullSort ─┬→ ready   (both fold over 'visible')
--                                  └→ palPre
--
-- 'ready', 'palPre', 'spinners' are INDEPENDENT consumers of already-forced
-- inputs (objRaw/objAng NF via stage-1 raw force; 'visible' NF via the cullSort
-- stage force — both complete BEFORE fan-out). WORKER #2 runs these three
-- consumers on a small dedicated pool DRIVEN BY THE SDB WORKER THREAD (mirrors
-- 'SkinWorkerPool''s render-driven drain→dispatch→join, but here the SDB worker
-- is the driver + joiner + sole publisher — NOT the render thread; there is no
-- render/worker race by construction).
--
-- == Sole-forcer contract (the load-bearing part)
-- Each consumer forces ONLY its OWN output collections (readyGroups /
-- palPre products / spinner list). Those are FRESH thunks that only THAT
-- consumer touches. The SceneObjects they point at are objRaw/objAng records
-- ALREADY deep-forced by stage 1 (I3) on the SDB thread before dispatch, and
-- 'visible' tuples ALREADY forced by the cullSort stage. So no two threads ever
-- force the same thunk — the exact I1..I8 discipline, satisfied.
--
-- == Cache-merge is SINGLE-THREADED at the barrier (hazards memo #2/#3/#6)
-- 'ready' and 'palPre' each READ the immutable 'parentCache0' snapshot (safe
-- concurrent read) and EMIT their cache-miss list (rgInsRev / ppInsRev0) into
-- their own result slot. They do NOT write 'rwParentCache'. After join, the SDB
-- worker merges parentCache0 ∪ rgInsRev ∪ ppInsRev0 DETERMINISTICALLY (misses
-- for a lid resolve to the identical 'findAvatarParent objRaw' value, so the
-- union is order-independent) and writes the memo ONCE. No worker mutates shared
-- state; outputs land in indexed slots; the merge is deterministic — memo #2/#3/#6.
--
-- == N-selection (hazards memo N-policy)
-- The pool serves TWO consumers: (a) the THREE-job fan-out here (ready ∥ palPre ∥
-- spinners) — the SDB worker runs one job inline, so ≤2 helpers are useful and any
-- extras idle harmlessly ('runConsumerJobs' dispatches min(n, jobs-1) and joins only
-- the dispatched); (b) the CULLSORT-MT partition (k = cpN+1 lanes), where MORE lanes
-- = faster. N = clamp(caps-3, 1, 3), env-overridable OPENGIRL_WORKER2_THREADS
-- (defensively capped at 8; =0 ⇒ all-inline sequential). On caps=6 (-N6): 3 helpers
-- ⇒ 4 cullSort lanes; render thread + SDB worker + 3 helpers ≤ 6 caps, leaving
-- headroom vs the skin pool. This does NOT stack a 4th large pool onto the box:
-- it reuses the same clamp discipline with a hard small ceiling.

-- | A tiny persistent helper pool for the consumer stages, driven by the SDB
-- worker thread. Each helper parks on its request MVar and runs an @IO ()@ job
-- (a closure that writes its own private result IORef), then signals done. The
-- SDB worker fills the request MVars, runs one job inline, and joins. INERT
-- until the first dispatch (mirrors 'SkinWorkerPool').
data ConsumerPool = ConsumerPool
  { cpReq  :: ![MVar (IO ())]   -- ^ SDB-worker → helper (one per helper)
  , cpDone :: ![MVar ()]        -- ^ helper → SDB-worker (one per helper)
  , cpN    :: !Int              -- ^ helper count (0 ⇒ everything runs inline)
  }

-- | OPENGIRL_WORKER2 (default-ON opt-out): fan the independent consumer stages
-- (ready ∥ palPre ∥ spinners) across the 'ConsumerPool'. =0 runs them
-- SEQUENTIALLY on the SDB worker thread (the pre-worker-#2 path), byte-identical.
{-# NOINLINE worker2Enabled #-}
worker2Enabled :: Bool
worker2Enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_WORKER2"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | [WORKER2-ORACLE] (default-ON while worker2 is on, mod-240): run the three
-- consumers SEQUENTIALLY on the SAME input and byte-compare each output vs the
-- parallel arm. driftN MUST be 0. NEGCTL corrupts one parallel slot so driftN
-- MUST be >0 (comparator liveness). OPENGIRL_WORKER2_ORACLE=0 disables.
{-# NOINLINE worker2OracleEnabled #-}
worker2OracleEnabled :: Bool
worker2OracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_WORKER2_ORACLE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

{-# NOINLINE worker2OracleNegCtlEnabled #-}
worker2OracleNegCtlEnabled :: Bool
worker2OracleNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_WORKER2_ORACLE_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Helper-thread count: clamp(caps-3, 1, 3), env-override OPENGIRL_WORKER2_THREADS
-- (explicit value respected, defensively capped at 8; =0 ⇒ no helpers, everything
-- runs inline = the byte-identical sequential path). The pool serves TWO consumers:
--   * the 3-job fan-out (ready ∥ palPre ∥ spinners) — ≤2 helpers useful there;
--     extras idle harmlessly ('runConsumerJobs' dispatches min(n, jobs-1) and
--     joins only the dispatched);
--   * the CULLSORT-MT partition (k = cpN+1 lanes) — more lanes = faster. The old
--     clamp-at-2 (written for the 3-job fan-out) silently starved this to lanes=2.
-- Default caps-3 keeps render thread + SDB worker + helpers ≤ caps with headroom
-- vs the skin pool: on caps=6 (-N6) ⇒ 3 helpers ⇒ 4 cullSort lanes. Never stacks
-- a large pool onto the box (hazards-memo N-policy).
-- C3 2026-08-13: the default is now the ONE authority (Viewer.PoolSizing / engine
-- job_system.cpp), which reproduces clamp(caps-3, 1, 3) exactly on every box with <=6
-- capabilities and lifts the ceiling to max(3, caps/2) above that -- so the CULLSORT-MT
-- partition stops being starved to 4 lanes on a box with sixteen. The explicit env
-- override is UNCHANGED and still outranks the authority.
{-# NOINLINE worker2Threads #-}
worker2Threads :: Int
worker2Threads = unsafePerformIO $ do
  ov <- lookupEnv "OPENGIRL_WORKER2_THREADS"
  case ov of
    Just s | [(n, "")] <- reads s, n >= 0 -> pure (min 8 n)
    _ -> pure $! PS.psWorker2Threads PS.poolSizing

-- ---------------------------------------------------------------------------
-- CULLSORT-SPLIT (2026-07-12 bottleneck report §6): parallelize the cullSort stage
-- ---------------------------------------------------------------------------
--
-- WORKER #2 parallelized the POST-cullSort consumers (ready ∥ palPre ∥ spinners),
-- leaving the resolve→cullSort critical path single-threaded (the worker's ~60ms
-- floor). [CULLSORT-SPLIT] attribution @17.7k visible: touch=17.8 cull=6.4 sort=11.1
-- index=7.3 force=11.3. The stage is 5 sub-stages, NOT one hot loop:
--   * touch/cull/force (≈35ms) are PER-OBJECT, embarrassingly parallel: partition
--     'res' into K CONTIGUOUS chunks; each lane culls+touches+forces ONLY its chunk.
--   * sort (11ms): per-lane LOCAL stable d2-sort, then a deterministic k-way MERGE.
--   * index (7ms): stays SERIAL post-merge (IntMap.fromList over the merged list).
--
-- == Byte-identity (the load-bearing part — output ORDER is a render input)
-- The shipped path is @sortOn d2@ (stable) over the input-order-preserving cull
-- filter. Partitioning 'res' into contiguous chunks c0..ck-1 preserves global input
-- order (c0's entries all precede c1's, etc.). Each lane's cull preserves within-chunk
-- order; each lane's LOCAL sort is stable (ties keep within-chunk order). The k-way
-- merge picks the min d2, breaking ties by LANE INDEX (lowest first) = earliest chunk
-- = earliest global input position — EXACTLY 'sortOn's global tie-break. So the merged
-- list is byte-identical to the sequential 'sortOn'/'bucketSortByDist' output. The
-- [CULLSORT-MT-ORACLE] full-set order compare + NEGCTL prove it every 240 frames.
--
-- == The attachSet subtlety (why cull is chunked, not lane-local)
-- 'strictCullWorker' computes 'attachSet' by scanning ALL of 'res' (@soParentID ==
-- myAvLocalID@) BEFORE the per-entry filter, because 'isMine' tests membership in it.
-- We hoist that scan to a SINGLE serial pass over 'res' (cheap: no thunk forcing, just
-- scalar reads) and pass the shared 'attachSet' + hoisted frustum planes into each
-- lane, so a lane's own-avatar attachment in another chunk is still visible. Then each
-- lane runs ONLY the per-entry keep/isMine filter over its chunk.
--
-- == Sole-forcer (I1..I8)
-- 'res' entries are the resolve's per-object transform thunks (mm/wc/wr), each
-- produced by an independent 'buildObjectDrawAnimated' — no shared thunk between two
-- entries. Contiguous chunks are DISJOINT entry sets ⇒ two lanes never force the same
-- thunk. Each lane touches/culls/forces ONLY its chunk; the SDB worker does the merge
-- + index SERIALLY at the barrier. Reuses the SAME 'ConsumerPool' (idle during
-- cullSort — the ready/palPre/spinner fan-out runs strictly AFTER this stage, so no
-- overlap; the SDB worker is the sole driver of the pool either way).

-- | OPENGIRL_CULLSORT_MT (default-ON opt-out): parallelize the cullSort stage
-- (touch+cull+local-sort+force per lane, then serial k-way merge + index) across
-- the 'ConsumerPool'. =0 runs the stage SEQUENTIALLY on the SDB worker thread (the
-- pre-split path), byte-identical. Only engages when the pool has ≥1 helper AND the
-- resolved set is large enough that partitioning wins (small sets run inline).
{-# NOINLINE cullSortMtEnabled #-}
cullSortMtEnabled :: Bool
cullSortMtEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_MT"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | Is the RTS stats counter block live (@-T@, set in opengirlH.cabal's
-- with-rtsopts)? 'getRTSStats' THROWS when it is not, and this module runs on the
-- SDB worker where an uncaught throw costs a bundle, so the gate is read once.
{-# NOINLINE rtsStatsOn #-}
rtsStatsOn :: Bool
rtsStatsOn = unsafePerformIO getRTSStatsEnabled

-- | (cumulative GC elapsed ns, cumulative GC count). Deltas across a stage bracket
-- separate "the stage did avoidable work" from "a stop-the-world landed inside it"
-- — two diagnoses that call for opposite next moves, and the cheapest measurement
-- that tells them apart. Two counter reads per bundle; (0,0) with @-T@ off, which
-- prints as gcMs=0.0 and is indistinguishable from a clean bracket ONLY on a build
-- that cannot produce the number at all (the whole fleet runs @-T@).
{-# INLINE gcSnapshot #-}
gcSnapshot :: IO (Word64, Word64)
gcSnapshot
  | not rtsStatsOn = pure (0, 0)
  | otherwise = do
      st <- getRTSStats
      pure (fromIntegral (gc_elapsed_ns st), fromIntegral (gcs st))

-- | Minimum resolved-entry count to engage the parallel cullSort. Below this the
-- partition/merge overhead dwarfs the per-object win, so run inline (byte-identical
-- to the =0 path). Opt-tunable OPENGIRL_CULLSORT_MT_MIN (default 512).
{-# NOINLINE cullSortMtMin #-}
cullSortMtMin :: Int
cullSortMtMin = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_MT_MIN"
  pure $! case v of
    Just s | [(n, "")] <- reads s, n >= 0 -> n
    _                                     -> 512

-- | [CULLSORT-MT-ORACLE] (default-ON while MT is on, mod-240): recompute the whole
-- cullSort stage SEQUENTIALLY (strictCullWorker + bucketSortByDist) on the SAME 'res'
-- and FULL-SET lid-sequence compare vs the parallel merged output. driftN MUST be 0
-- (byte-identical by construction). NEGCTL swaps two adjacent entries in ONE lane's
-- sorted output → the merge propagates it → driftN MUST be >0 (comparator liveness).
-- OPENGIRL_CULLSORT_MT_ORACLE=0 disables.
{-# NOINLINE cullSortMtOracleEnabled #-}
cullSortMtOracleEnabled :: Bool
cullSortMtOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_MT_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- diagnostic default-OFF (owner 2026-09-07); opt-in =1

{-# NOINLINE cullSortMtOracleNegCtlEnabled #-}
cullSortMtOracleNegCtlEnabled :: Bool
cullSortMtOracleNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_MT_ORACLE_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | cullSort RELOCATION INC-2 (default-ON opt-out): the ENGINE's cull+order
-- DRIVES the frame. The arm packs 'res' into the worker-owned 'ResolvedCull'
-- buffer, calls 'scene_cull_order_rows', and materializes the shipped @visible@
-- from the returned index permutation — skipping the Haskell cull + sort entirely
-- (the 32-47 ms the stage costs at a crowd venue). The Haskell MT / sequential
-- arms are NOT deleted: they remain the fallback for ANY failure, the A/B control,
-- and — as 'cullChunk' + 'bucketSortByDist' — the [CULLSORT-MT-ORACLE] reference.
--
-- Opt out with @OPENGIRL_CULLRELOC=0@ (== @OPENGIRL_CULLSORT_RELOC=0@; the design
-- doc and the dispatch named it both ways, so BOTH are honoured — a mistyped
-- opt-out during an A/B leg would silently measure the wrong arm, which is the
-- one failure this flag must not have).
{-# NOINLINE cullRelocEnabled #-}
cullRelocEnabled :: Bool
cullRelocEnabled = unsafePerformIO $ do
  v1 <- lookupEnv "OPENGIRL_CULLRELOC"
  v2 <- lookupEnv "OPENGIRL_CULLSORT_RELOC"
  let off v = case v of { Just "0" -> True; Just "false" -> True; _ -> False }
  pure $! not (off v1 || off v2)   -- default-ON opt-out

-- | DLL-skew gate, read ONCE. 'Viewer.SceneFFI.verifySceneSizes' already fails
-- LOUD at boot on a mismatch; this is the second line of the same defence, sited
-- where the wrong permutation would actually be consumed: a skewed DLL that
-- somehow got past boot leaves the arm DISARMED (the proven Haskell path runs)
-- instead of driving the frame from a contract that moved.
{-# NOINLINE relocAbiOk #-}
relocAbiOk :: Bool
relocAbiOk = unsafePerformIO $ do
  abi <- c_scene_cull_order_abi
  when (abi /= 1) $
    hPutStrLn stderr ("[CULLRELOC] ABI SKEW scene_cull_order_abi=" ++ show abi
                   ++ " expected=1 -- relocation arm DISARMED, Haskell cullSort drives")
  -- INC-5: the engine-resident-state contract carries its OWN frozen token. Both
  -- must match: the arm needs 'scene_cull_state_rows' + 'scene_cull_order_state'
  -- (INC-5) AND keeps 'scene_cull_order_rows' (INC-1) as the recovery lane, so a
  -- skew in EITHER contract disarms the whole arm rather than half of it.
  sabi <- c_scene_cull_state_abi
  when (sabi /= 1) $
    hPutStrLn stderr ("[CULLRELOC] ABI SKEW scene_cull_state_abi=" ++ show sabi
                   ++ " expected=1 -- relocation arm DISARMED, Haskell cullSort drives")
  pure $! abi == 1 && sabi == 1

-- | cullSort RELOCATION INC-5 (default-ON opt-out): build @visIndex@ from the
-- engine's LID-ASCENDING @(lid, rowIndex)@ emit via 'IntMap.fromDistinctAscList'
-- instead of 'IntMap.fromList' over the distance-ordered @visible@ list.
--
-- Two costs die together:
--   * @fromList@'s nVis separate inserts become ONE bottom-up O(n) build with no
--     comparisons and no rebalancing;
--   * each key stops coming from @soLocalID so@ — a deref into a ~2.6 KB boxed
--     'SceneObject' per visible row, i.e. nVis cold cache misses — and comes
--     instead from a contiguous @uint32@ array the engine just wrote.
--
-- @OPENGIRL_CULLRELOC_LIDIDX=0@ restores the @fromList@ build for A/B. The
-- ascending precondition is CHECKED per frame by the engine ('lidAscOk'), never
-- assumed: SL localIds recycle after KillObject.
{-# NOINLINE cullRelocLidIdxEnabled #-}
cullRelocLidIdxEnabled :: Bool
cullRelocLidIdxEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLRELOC_LIDIDX"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | INC-5's visIndex-builder oracle (default-ON, mod-240). [CULLSORT-MT-ORACLE]
-- compares the shipped @visible@ SEQUENCE and never inspects the index, so a
-- malformed 'IntMap' from a broken ascending precondition would mis-answer
-- lookups for seven render-side consumers with every existing oracle green. This
-- one rebuilds the index the pre-INC-5 way and compares key sets + per-entry
-- POINTER IDENTITY. Billed to bsReadyUs, outside the stage bracket.
{-# NOINLINE cullRelocIdxOracleEnabled #-}
cullRelocIdxOracleEnabled :: Bool
cullRelocIdxOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLRELOC_IDX_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- diagnostic default-OFF (owner 2026-09-07); opt-in =1

-- | NEGCTL for the visIndex oracle: delete one key from the COMPARATOR'S COPY of
-- the shipped index so mism MUST be > 0. Corrupts the comparator, never the
-- frame — without it a green mism cannot be distinguished from a comparator that
-- is not running.
{-# NOINLINE cullRelocIdxOracleNegCtlEnabled #-}
cullRelocIdxOracleNegCtlEnabled :: Bool
cullRelocIdxOracleNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLRELOC_IDX_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | cullSort RELOCATION NEGCTL (INC-1 shadow → INC-2 LIVE): swap the FIRST two
-- entries of the ENGINE ORDER *before* materialization, so the frame's SHIPPED
-- @visible@ genuinely carries the corrupted permutation and the widened
-- [CULLSORT-MT-ORACLE] full-set lid compare MUST report driftN > 0. Proves the
-- comparator is live end-to-end, not vacuously green. Env-armed because it
-- deliberately breaks the frame it measures — never for a perf leg.
{-# NOINLINE cullRelocNegCtlEnabled #-}
cullRelocNegCtlEnabled :: Bool
cullRelocNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLRELOC_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | RESOLVE RELOCATION INC-1 [JOINTSNAP-ORACLE] (default-ON, opt-OUT
-- @OPENGIRL_JOINTSNAP_ORACLE=0@, mod-240): the worker decomposes the joint slot it
-- CLAIMED with the same arithmetic as 'PaletteEngine.snapshotJointLookup' and
-- compares against the 'wiJointLookup' it was handed for that frame. This is
-- INC-1's ENTIRE acceptance criterion — the increment has no perf claim, so a
-- silent oracle is a silent increment.
{-# NOINLINE jointSnapOracleEnabled #-}
jointSnapOracleEnabled :: Bool
jointSnapOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_JOINTSNAP_ORACLE"
  -- diagnostic default-OFF (owner 2026-09-07); opt-in =1. OFF also drops the
  -- oracle-only forced joint lookup in jointLookupNeededOnFrame (:868) — that
  -- clause exists solely to feed this diagnostic, so removing it removes
  -- diagnostic-induced work, not a feature.
  pure $! v == Just "1"

-- | [JOINTSNAP-ORACLE] NEGCTL (@OPENGIRL_JOINTSNAP_NEGCTL=1@): perturb ONE float of
-- the acquired slot — the translation X of the first compared (avatar, joint) pair
-- — so @driftN@ MUST be > 0. Proves the comparator is live rather than vacuously
-- green (an EPS=0 oracle over an empty candidate set is green forever).
--
-- The perturbation is applied ON THE READ, not by writing the engine's slot: the
-- worker writes NOTHING in the palette lane, and a NEGCTL that had to break that
-- rule to prove liveness would be proving the wrong thing.
{-# NOINLINE jointSnapNegCtlEnabled #-}
jointSnapNegCtlEnabled :: Bool
jointSnapNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_JOINTSNAP_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | The mod-240 phase the [JOINTSNAP-ORACLE] samples on. Was a literal @9@ at the
-- sample site; named here because [JLKILL] now has to know it from the RENDER
-- thread, and a phase that two threads agree on by both spelling @9@ is a phase
-- that drifts the first time one of them is edited.
jointSnapOraclePhase :: Int
jointSnapOraclePhase = 9

-- | [JLKILL] the width of the render-side window in which the boxed lookup is
-- still pinned as the [JOINTSNAP-ORACLE] reference.
--
-- The reference must come from the LAST PUBLISH at or before the sample frame
-- ('jointSnapOraclePhase'), and publishes are INTENT-PACED — one per worker BUILD,
-- i.e. one every @bundleAge@ frames. So the render thread builds+pins on the
-- @jointSnapRefWindow@ frames ENDING AT the sample (wrapping across the mod-240
-- boundary, which is why 'jointLookupNeededOnFrame' measures DISTANCE BACK from
-- the phase rather than writing @<= n@ and quietly assuming the window starts at
-- frame 0). 24 covers a publish at any bundleAge up to 24 — several times the
-- worst bundleAge ever measured at a crowd — and ends at the sample, so not one
-- frame of it is spent building a lookup nothing will read.
--
-- 25 of 240 frames = 10.4%. That is what the oracle costs now, and it is the
-- honest price of keeping INC-1's acceptance test alive after the thing it
-- measures stopped being built every frame.
--
-- It is a WINDOW and not a proof, so it is backed by one: a publish frame on which
-- the lookup was NOT built pins @wiJointSnapRefOk = False@ and the oracle SKIPS
-- (loudly, @JLKILL-NOREF-SKIP@) instead of comparing the engine's current slot
-- against a 240-frame-old lookup and reporting a whole-pose AGE difference as
-- drift. If that tag ever appears, widen this — do not read past it.
jointSnapRefWindow :: Int
jointSnapRefWindow = 24

-- | ══ [JLKILL] — INC-3's UNKEPT PROMISE ═══════════════════════════════════════
--
-- INC-1 shipped the per-frame boxed 'PaletteEngine.snapshotJointLookup' as
-- infrastructure and said in as many words that "INC-3 is what spends it (it
-- deletes 'snapshotJointLookup' and this whole boxed path)". INC-3 relocated the
-- resolve into the engine and never came back for the deletion, so the render
-- thread kept paying an O(avatars x NJ) quaternion decompose plus a two-level Map
-- build EVERY FRAME for a value that, on the shipped arm, nothing reads.
--
-- This gate is the deletion, expressed as a frame predicate rather than a delete:
-- the build happens on the frames a consumer can actually read it, and on no
-- others. Default-ON; @OPENGIRL_JLKILL=0@ restores the unconditional every-frame
-- build (and with it @wiJointLookupOk = wiJointSnapRefOk = True@ on every frame,
-- i.e. byte-for-byte the pre-JLKILL behaviour on every path).
{-# NOINLINE jlKillEnabled #-}
jlKillEnabled :: Bool
jlKillEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_JLKILL"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Is the worker's LIVE engine-resolve arm armed for this session?
--
-- Every term is a session constant (four CAF env gates, two ABI handshakes, and a
-- 'CullState' handle created once at spawn), so the render thread may read it once
-- and cache it — which is exactly what [JLKILL] does. It is the SAME expression
-- 'buildBundle' gates @useResolveReloc@ on, hoisted into one named function so the
-- two can never disagree: if the arm is NOT armed, 'resolveTransformsP2' drives
-- every worker build and the boxed lookup is production input on every frame.
{-# INLINE resolveWorkerLiveArmed #-}
resolveWorkerLiveArmed :: ResolveWorker -> Bool
resolveWorkerLiveArmed rw =
  resolveRelocEnabled && resolveShadowAbiOk
  && cullRelocEnabled && relocAbiOk && cullSortIncrEnabled
  && rwCullState rw /= nullPtr

-- | [JLKILL] THE PREDICATE. Does any consumer of the boxed
-- 'PaletteEngine.snapshotJointLookup' exist on this frame?
--
-- The consumer map it encodes (established by tracing every reader, 2026-07-31):
--
--   PRODUCTION
--     * render thread, 'resolveTransformsP2' at the swap site — reachable only when
--       the Haskell resolve can be selected at all, which is the @renderMayResolve@
--       argument (@OPENGIRL_SCENE_RESOLVE_ORACLE=1@ or
--       @OPENGIRL_SCENE_RESOLVE_CPP=0@). On the shipped arm: FALSE.
--     * worker, 'resolveTransformsP2' in the @mLive == Nothing@ branch. Two ways in:
--       the arm is not armed for the session ('resolveWorkerLiveArmed', a constant,
--       handled here) or the armed arm BAILED this build (dynamic, NOT predictable
--       from here — handled instead by 'jointLookupFromSnap', which rebuilds the
--       lookup worker-side out of the engine-resident slot INC-1 published).
--
--   AUDIT
--     * [RESOLVERELOC-SHADOW]'s Haskell arm reads @wiJointLookup@ on
--       @mod 240 == resolveShadowPhase@ — an EXACT frame match, because
--       @wiFrameCount@ IS the render thread's @frameCountForResolve@.
--     * [JOINTSNAP-ORACLE] reads @wiJointSnapRef@ on @mod 240 == 9@, and that
--       reference is pinned at the LAST PUBLISH — hence the window, see
--       'jointSnapRefWindow'.
--
-- Nothing else reads either field. In particular the LIVE arm
-- ('resolveRelocLiveArm') reads the ENGINE slot (@jsLids@\/@jsMats@), never the
-- boxed lookup — which is the whole reason the deletion is available.
{-# INLINE jointLookupNeededOnFrame #-}
jointLookupNeededOnFrame
  :: ResolveWorker
  -> Bool     -- ^ renderMayResolve: the render thread can select 'resolveTransformsP2'
  -> Int      -- ^ this frame's @frameCountForResolve@ (== @wiFrameCount@)
  -> Bool
jointLookupNeededOnFrame rw renderMayResolve fno =
     not jlKillEnabled
  || renderMayResolve
  || not (resolveWorkerLiveArmed rw)
  || (resolveShadowEnabled    && fno `mod` 240 == resolveShadowPhase)
  || (jointSnapOracleEnabled  && backFromSnapPhase < jointSnapRefWindow)
  where
    -- Frames BACK from the [JOINTSNAP-ORACLE] sample, mod 240. Haskell's 'mod'
    -- takes the sign of the divisor, so this is always in [0, 239] and the window
    -- wraps the boundary correctly — 'fno' one frame before the phase gives 1, not
    -- 239, whatever side of a multiple of 240 the two land on.
    !backFromSnapPhase = (jointSnapOraclePhase - fno) `mod` 240

-- ---------------------------------------------------------------------------
-- RESOLVE RELOCATION — THE SHADOW ORACLE (drives nothing)
-- ---------------------------------------------------------------------------

-- | Shadow-oracle gate (default-ON, opt-OUT @OPENGIRL_RESOLVERELOC_SHADOW=0@).
--
-- ⚠ THE ARMS TRADED PLACES AT INC-3. In INC-2 this gated the ENGINE resolve
-- running in shadow while the Haskell arm drove. Since the cutover it gates the
-- HASKELL resolve running in shadow while the ENGINE arm drives
-- ('resolveShadowSampleLive'). The env var name is deliberately UNCHANGED — it
-- has always meant "run the shadow oracle", and renaming it would silently
-- un-disarm it in every existing harness script that sets it.
--
-- SEPARATE FROM 'resolveRelocEnabled' ON PURPOSE. That one chooses which arm
-- DRIVES; this one chooses whether the oracle RUNS. Being able to turn the oracle
-- off without changing the shipped arm is what makes a clean timing leg possible:
-- the shadow costs a full Haskell resolve + cull + sort once per 240 frames, and
-- although it is billed outside every stage bracket, a leg that wants the arm with
-- literally nothing else in the frame can have it.
--
-- It samples ONLY on a live-armed frame. On a fallback frame the Haskell arm
-- already drove and there are not two answers to compare.
--
-- Default-ON per CLAUDE.md: an oracle gated OFF is an oracle nobody runs, and this
-- one is now guarding production rather than sizing a decision.
{-# NOINLINE resolveShadowEnabled #-}
resolveShadowEnabled :: Bool
resolveShadowEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RESOLVERELOC_SHADOW"
  -- Diagnostic default-OFF (owner directive 2026-09-07). [RESOLVERELOC-SHADOW]
  -- runs the legacy resolve into a shadow + compares every 240th frame, and its
  -- clause in jointLookupNeededOnFrame (:868) force-runs joint lookups purely to
  -- feed it. Byte-identity oracle, not a feature. Opt-IN via OPENGIRL_RESOLVERELOC_SHADOW=1.
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | [RESOLVERELOC-SHADOW] NEGCTL (@OPENGIRL_RESOLVERELOC_NEGCTL=1@): overwrite the
-- FIRST localId of the SHADOW's row list with a sentinel that cannot exist in the
-- reference set, so @driftN@ MUST be > 0 and @missN@ MUST be >= 2.
--
-- Chosen over the more obvious "swap the first two entries" precisely BECAUSE the
-- comparator is tie-gated: two adjacent rows at bit-equal @distSq@ would have
-- their swap FORGIVEN as a tie, and the NEGCTL would pass vacuously on exactly the
-- frames the tie gate exists for. A lid absent from the reference set cannot be
-- forgiven by any tie rule — see 'shadowCompare' for why membership is part of the
-- forgiveness test and not just distance.
--
-- INC-3: the SHADOW is now the HASKELL arm, so the perturbation lands on the
-- Haskell recompute rather than on an engine readback. It still cannot reach a
-- frame — the shadow drives nothing, by construction — and it is applied AFTER the
-- sample's timing brackets close, so it cannot touch a published number either.
{-# NOINLINE resolveShadowNegCtlEnabled #-}
resolveShadowNegCtlEnabled :: Bool
resolveShadowNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RESOLVERELOC_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | DLL-skew gate for the three @_ex@ exports, read ONCE. 'verifySceneSizes'
-- already fails LOUD at boot on a mismatch; this is the second line of the same
-- defence, sited where a moved contract would actually be consumed.
--
-- ⚠ ITS BLAST RADIUS GREW AT INC-3. In INC-2 a skew disarmed a diagnostic — a
-- missing number, never a wrong frame. Now 'useResolveReloc' gates on this too, so
-- a skew disarms THE SHIPPED ARM and the viewer runs the whole Haskell resolve
-- path for the session. That is still the correct direction (fail toward the
-- proven path, loudly) and it is still never a wrong frame — but the boot line has
-- to SAY so, because "shadow disarmed" and "the viewer just lost the increment's
-- entire win" are not the same operational event and must not read alike.
{-# NOINLINE resolveShadowAbiOk #-}
resolveShadowAbiOk :: Bool
resolveShadowAbiOk = unsafePerformIO $ do
  abi <- sceneResolveExAbi
  when (abi /= resolveExAbiExpected) $
    hPutStrLn stderr ("[RESOLVERELOC] ABI SKEW scene_resolve_ex_abi=" ++ show abi
                   ++ " expected=" ++ show resolveExAbiExpected
                   ++ " -- the LIVE engine-resolve arm is DISARMED for this session"
                   ++ " and the Haskell resolve drives every frame; the shadow"
                   ++ " oracle is disarmed with it. Rebuild the DLL and BOTH import"
                   ++ " libs from the same build.")
  pure $! abi == resolveExAbiExpected

-- | The sample phase. Design §2: @frameCount mod 240 == 11@. Phase 11 is free —
-- 3 is [CULLSORT-SPLIT] + [CULL-ORACLE] + [CULLSORT-ORACLE], 5 is
-- [CULLSORT-MT-ORACLE], 9 is [JOINTSNAP]. Landing on an occupied phase would make
-- two full-stage recomputes share one frame and inflate BOTH.
resolveShadowPhase :: Int
resolveShadowPhase = 11

-- | C1 ROWCAP decouples the whole-domain resolve buffers from the separate
-- cull-order output cap. The previous alias to 65536 was correct only as a bail:
-- above it the sample/live arm skipped loudly rather than truncating. It was not
-- a true domain bound — the campaign's measured 4x input is already 65,768-73k.
resolveRowCapDefault, resolveRowCapHardMax :: Int
resolveRowCapDefault = 262144
resolveRowCapHardMax = 1048576

{-# NOINLINE resolveRowCapConfig #-}
resolveRowCapConfig :: (Int, String)
resolveRowCapConfig = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RESOLVE_ROWCAP"
  pure $! case v of
    Nothing -> (resolveRowCapDefault, "default")
    Just s
      | [(n, "")] <- reads s :: [(Integer, String)]
      , n >= 1
      , n <= fromIntegral resolveRowCapHardMax
      -> (fromIntegral n, "env")
    Just _ -> (resolveRowCapDefault, "invalid")

-- | C1 ROWCAP whole-domain limit. The numeric override is the rollback:
-- @OPENGIRL_RESOLVE_ROWCAP=65536@ restores the prior cap and clean-bail behavior.
-- Integer-first parsing prevents a hostile or accidental decimal from wrapping
-- into a small allocation; 1,048,576 rows is the declared 240 MiB hard ceiling.
{-# NOINLINE resolveRowCap #-}
resolveRowCap :: Int
resolveRowCap = fst resolveRowCapConfig

-- | Pure focused-test policy. Zero is a legal LiveNA domain; only a domain
-- strictly above the configured whole-domain cap must bail.
{-# INLINE resolveRowCapAllows #-}
resolveRowCapAllows :: Int -> Bool
resolveRowCapAllows n = n >= 0 && n <= resolveRowCap

-- ---------------------------------------------------------------------------
-- RESOLVE RELOCATION INC-3 — THE LIVE CUTOVER (the engine resolve DRIVES)
-- ---------------------------------------------------------------------------

-- | INC-3 master gate: **default-ON, opt-OUT** @OPENGIRL_RESOLVERELOC=0@.
--
-- ON (the shipped path): the worker marshals @nearbyFresh@, runs
-- 'c_scene_resolve_transforms_ex' into its OWN 'CullState', culls that state with
-- 'cullOrderState', reads the ordered visible rows back, and **that is the
-- frame**. 'resolveTransformsP2' does not run. The Haskell resolve becomes the
-- SHADOW: it runs on one frame in 240 and is compared against what shipped.
--
-- OFF (@=0@): the whole pre-INC-3 path returns wholesale — 'resolveTransformsP2'
-- drives every frame and the cull ladder ('cullSortRelocArm' → MT → sequential) is
-- entered exactly as before. This is the A/B lever, and it is an opt-OUT rather
-- than an opt-IN because a working feature hidden behind a default-off flag is a
-- feature that rots (CLAUDE.md, corrected 5-6 times).
--
-- WHAT THE ARM ACTUALLY DELETES, so nobody has to infer it from a timing:
--   * 'resolveTransformsP2' — 28-38 ms at crowd. avatarDyn is rebuilt from scratch
--     every frame (~84 % of @res@), so this is not a cache that warms; it is a full
--     re-resolve, forever.
--   * the cullreloc PACK PASS — the engine's resolve emit loop already filled
--     @st.resolvedCull@ (strictly inside its @++n@ block), so packing rows into the
--     state's storage is now writing data the engine wrote a microsecond earlier.
--     ~5.3 ms, and it retires the INC-5 pack-guard deviation outright.
--   * 'snapshotJointLookup''s consumer — the worker no longer resolves attachments
--     in Haskell at all. NOTE the render-thread caveat in design 3(c): the render
--     thread still PUBLISHES the joint ring, so the saving lands in render p50 and
--     will NOT appear in @stageMs@.
{-# NOINLINE resolveRelocEnabled #-}
resolveRelocEnabled :: Bool
resolveRelocEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RESOLVERELOC"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | RESOLVE RELOCATION INC-5 gate: **default-ON, opt-OUT**
-- @OPENGIRL_INC5_MARSHAL=0@ restores the unconditional legacy marshal.
--
-- INC-5 is the residual the July arc left on the books. INC-3 moved the resolve
-- into the engine and INC-4 deleted the output boxing, but the arm still pays,
-- every frame, to hand the engine data the engine ALREADY OWNS: @objectsRaw@ is
-- peeked out of the C++ scene store (@OpenGirl.hs:6056-6096@,
-- @sceneGetNearbyObjects@ / @sceneGetObjectsBatch@) and then marshalled straight
-- back into it. Measured cost of that round-trip on the shipped arm:
-- @marshalMs=5.7-7.4@ at @nIn≈21 k@ (@evidence_pp/_eyes5_BEFORE.err.txt@) —
-- comparable to the engine resolve it feeds (@resolveMs=6.8-8.1@).
--
-- ── WHAT THIS GATE DELETES, and why each piece is provably redundant ────────
--
-- (1) **The per-row @objRaw@ lookup.** The legacy marshal walks
--     @Map.elems nearbyFresh@ and, for each element, runs
--     @Map.findWithDefault so (soLocalID so) objRaw@ to recover the RAW record.
--     @objAng@ is a total @Map.map@\/@Map.mapWithKey@ over @objRaw@ (:1871-1881),
--     so @keys objAng == keys objRaw@ EXACTLY, and @applyAngVel@ does not touch
--     @soLocalID@ — therefore the key is always present and the default arm is
--     unreachable. That makes the whole per-row lookup equal to one intersection
--     over @objRaw@ taken up front. At 21 k rows against a 33 k-node tree the
--     lookup is ~21 k × O(log 33 k) pointer-chases through a boxed 'Data.Map'
--     spine — a random-access walk, and the single best candidate for the 6 ms.
--
-- (2) **The intermediate 'ResolveInput' record**, via 'pokeResolveInputFrom'.
--     See its haddock: same bytes, same offsets, no record.
--
-- (3) **The @length cppInputs@ walk.** @nIn@ is @Map.size nearbyFresh@ — O(1)
--     against a 'Data.Map' whose size is stored in the node — and the intermediate
--     cons list it was forcing is gone with it.
--
-- ── THE MARSHAL MAP, by consumer — what this gate does and does NOT touch ───
--
--   * **live frames** — 'resolveRelocLiveArm' → 'c_scene_resolve_transforms_ex',
--     over the WORKER-owned @rwResolveInBuf@. This is the only marshal INC-5
--     changes, and it is the only one that runs 240 times a second.
--   * **shadow-audit frames** (@mod 240 == 11@, 'resolveShadowSampleLive'):
--     UNTOUCHED, and it does not marshal at all. INC-3 swapped the roles, so the
--     audit's reference arm is 'resolveTransformsP2' — the pure-Haskell resolve,
--     a completely different computation from a completely different module. It
--     therefore audits this marshal END-TO-END, by its shipped output, rather
--     than by comparing it against a rival spelling of itself. That is a stronger
--     oracle than INC-5 would have got by keeping a second marshal alive, and it
--     is why @driftN@ staying 0 is a real check on this increment and not a
--     tautology.
--   * **the armed-arm-bail path**: UNTOUCHED, and it does not marshal either —
--     'buildBundle' falls back to 'resolveTransformsP2' plus the Haskell cull
--     ladder for that frame, loudly and counted in @fbN@.
--   * **the render thread's no-bundle path** (frame 0, post-TP, worker disabled;
--     @OpenGirl.hs:7316-7350@ → 'SceneResolve.resolveTransformsCpp' /
--     'resolveTransformsCppFramePrep', :916 / :959): UNTOUCHED. It marshals with
--     the legacy 'sceneObjectToResolveInput' into the RENDER-owned
--     @scResolveInBuf@ — a different buffer on a different thread, reached only
--     when no worker bundle exists. Not a per-frame cost at a settled venue, and
--     changing it would put a marshal edit on the TP path for no measured gain.
--   * **the engine call itself.** The engine still reads @inBuf@ on every live
--     frame, so the marshal is NOT dead code and is NOT gated away — only its
--     Haskell-side waste is. See §"WHY NOT 5a" below.
--
-- ── WHY NOT DESIGN 5a (the engine-side lid gather) ─────────────────────────
--
-- @_RESOLVE_RELOC_DESIGN_2026-07-29.md@ §5 specifies 5a as: poke @n × 4 B@ of
-- lids, let @scene_resolve_snapshot_lids@ gather the rows engine-side under one
-- @shared_lock@, and **gate on @scene_get_transform_generation()@ equality with
-- the gen the bundle was dispatched at**, falling back to the marshal on
-- mismatch. That gate cannot hold: @updateTerse@ bumps @_transformGen@ on EVERY
-- terse update (@scene_object_manager.cpp:392@), and terse updates arrive
-- continuously from the UDP threads at exactly the 60-80-avatar venues this arc
-- targets. The generation is therefore guaranteed to have advanced between
-- dispatch and resolve at a crowd, so @genSkipN@ would sit at ~100 % and 5a
-- would never engage where it is needed. The design anticipated this outcome
-- ("high at a crowd ⇒ 5a is dead and says so") — this is that verdict, reached
-- by reading the bump sites rather than by spending a launch on it. Re-specifying
-- the gate (a per-lid stamp, or accepting fresher rows as an improvement rather
-- than a divergence) is a real option and a separate increment; it is NOT a
-- change to make silently on the way past, because a divergence there means
-- resolving a DIFFERENT object set and shipping it as the frame.
{-# NOINLINE inc5MarshalEnabled #-}
inc5MarshalEnabled :: Bool
inc5MarshalEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_INC5_MARSHAL"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- ---------------------------------------------------------------------------
-- RIP-OUT #4 — THE INCREMENTAL RESOLVE MARSHAL (2026-08-05)
-- ---------------------------------------------------------------------------

-- | Gate: **default-ON, opt-OUT** @OPENGIRL_MARSHAL_INCR=0@ (restores the INC-5
-- full marshal verbatim).
--
-- ── WHAT THE FULL MARSHAL SPENDS, MEASURED ─────────────────────────────────
--
-- @marshalMs@ on [RESOLVERELOC-LIVE] is **4.88–10.04 ms per bundle at
-- @nIn@≈19.3 k** (leg @_legs_rtsattrib\/s2.err.txt@), i.e. **~38 % of the
-- 12.9–27.4 ms resolve stage** — the single largest slice of the DBUF worker's
-- resolve after the engine call itself. The bracket does not measure a poke loop:
-- @tM0@ is taken BEFORE @nearbyFresh@, so it covers
--
--   (1) @Map.intersectionWith objAng nearbyAll@   — a ~19 k-node 'Data.Map' BUILD
--   (2) @Map.intersectionWith objRaw nearbyAll@   — a SECOND ~19 k-node build
--   (3) @Map.elems@ + the 19 k × 19-field 'pokeResolveInputFrom' fold
--
-- ── WHAT ACTUALLY CHANGES BETWEEN BUNDLES ──────────────────────────────────
--
-- The incremental-force pass already ptr-diffs @objRaw@ against the previous
-- bundle's and prints the answer on [DBUF-FORCE]. Settled, at the same venue:
--
-- @
--   forced=2\/18451   forced=0\/18077   forced=0\/18605   forced=3\/18632
--   forced=4\/18796   forced=0\/19504   forced=14\/19538  forced=5\/19156
--   forced=6\/18899   forced=0\/19336   forced=6\/19337   ...
-- @
--
-- **0–14 changed records out of ~19 000 — 0.03 %.** The full marshal therefore
-- re-derives two whole maps and re-pokes ~19 000 identical rows every bundle to
-- publish a handful of genuinely new ones.
--
-- ── THE THREE ARMS (each strictly safe, each with its own telemetry) ────────
--
-- The input buffer @rwResolveInBuf@ is PERSISTENT (one 'mallocBytes' at spawn),
-- WORKER-PRIVATE (sole toucher), and **read-only to the engine**:
-- @scene_resolve_transforms_ex@ takes @const ResolveInput*@ and copies every
-- field into its own @std::vector\<RObj\>@ before touching anything (no
-- @const_cast@ anywhere in @scene_resolve.cpp@). So whatever the marshal wrote
-- last bundle is STILL THERE this bundle — the array the dispatch calls for
-- already exists, and the increment is simply to stop rewriting it.
--
--   * @mreuse=2@ WHOLESALE. @objRaw@ AND @nearbyAll@ are pointer-identical to the
--     ones the cache was built from ⇒ the intersection is the same immutable map
--     ⇒ the rows are the same records ⇒ the buffer is already correct. Nothing is
--     built, nothing is poked. (A 'Data.Map' is immutable: equal roots ⇒ equal
--     maps, so this cannot be subtly wrong.)
--   * @mreuse=1@ ROW-DIFF. Walk @Map.elems nearbyRaw@ in lockstep with the vector
--     of records the PREVIOUS bundle poked, BY ROW INDEX, and poke row @i@ only
--     when @not (ptrEqSO cur prev)@. This is index-aligned, so it needs no
--     key-set-stability assumption at all: if the set shifts, the records at the
--     shifted indices differ and those rows are re-poked. 'reallyUnsafePtrEquality#'
--     cannot false-positive here for the same reason 'ptrEqEntry' cannot at :1414 —
--     the cache keeps the previous records LIVE, so no two distinct live objects
--     can share an address, and TRUE therefore means "the same closure", i.e.
--     byte-identical marshal output.
--   * @mreuse=0@ FULL. First bundle, post-TP, cache-length mismatch, or
--     @OPENGIRL_MARSHAL_INCR=0@.
--
-- ── AND ONE OF THE TWO MAP BUILDS IS DELETED OUTRIGHT ───────────────────────
--
-- @nearbyFresh@ and @nearbyRaw@ have IDENTICAL key sets (the INC-5 lane already
-- bets on this and checks it). Since RIP-OUT #1, @objAng ≡ Map.union angPatch
-- objRaw@ with @keys angPatch ⊆ keys objRaw@, so
--
-- @nearbyFresh = Map.union (Map.intersection angPatch nearbyRaw) nearbyRaw@
--
-- record-for-record — @angPatch@'s value wherever the left-biased union in
-- @objAng@ would have supplied it, @objRaw@'s everywhere else. @angPatch@ is the
-- spinner set (tens of rows), so both operations are O(|patch|·log n) against a
-- SHARED spine instead of a 19 k-node rebuild. The INC-5 size guard becomes
-- @Map.size objAng == Map.size objRaw@ — O(1) on 'Data.Map''s size-annotated
-- root, and it checks the invariant that actually matters rather than a
-- consequence of it. This arm requires 'angVelEngineEnabled'; under
-- @OPENGIRL_ANGVEL_ENGINE=0@ @objAng@ is a total map and the legacy intersection
-- is taken.
{-# NOINLINE marshalIncrEnabled #-}
marshalIncrEnabled :: Bool
marshalIncrEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MARSHAL_INCR"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | [MARSHALINCR-ORACLE] gate: **default-ON, opt-OUT** @OPENGIRL_MARSHAL_ORACLE=0@.
--
-- THE STALENESS NEGATIVE CONTROL. An incremental marshal's failure mode is a
-- DROPPED update: a row whose record changed but whose bytes were not rewritten.
-- That ships a wrong frame silently — the historical failure mode this codebase
-- has paid for before (the marshal-consumer cohort rule).
--
-- On a sample bundle the oracle FULL-marshals the very same @Map.elems nearbyRaw@
-- into a separate buffer and @memcmp@s it against the shipped one, row by row,
-- over @nIn@ × 79 bytes. A skipped-but-changed row is a byte difference at that
-- row's offset, and the oracle prints the row index, its localId and the first
-- differing byte. It cannot go vacuous: the compare COUNT and the byte COUNT are
-- both printed, so a leg that compared nothing is visible as such in a log skim
-- (the [RESOLVERELOC-SHADOW] analyzer obligation, applied here).
--
-- The shadow marshal deliberately uses the OTHER spelling —
-- @poke (sceneObjectToResolveInput so)@, the 'Storable' instance — while the
-- shipped path uses 'pokeResolveInputFrom'. 'SceneFFI' keeps those two
-- independent for exactly this purpose: a divergence would have to be reproduced
-- by hand, in a different module, to escape the audit.
--
-- It also re-derives @nearbyFresh@ the LEGACY way
-- (@Map.intersectionWith objAng nearbyAll@) and checks the derived one against it
-- — key list equality plus per-key value POINTER identity, which is the strongest
-- available statement and the one the derivation argument predicts (both sides
-- must hand back literally the same records).
{-# NOINLINE marshalOracleEnabled #-}
marshalOracleEnabled :: Bool
marshalOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MARSHAL_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- diagnostic default-OFF (owner 2026-09-07); opt-in =1

-- | RIP-OUT #4 oracle phase. Every other mod-240 sampler in this module owns a
-- phase (3 [RESOLVERELOC-LIVE] + the cullSort oracles, 5 worker-2, 7 NF +
-- ready-incr, 9 joint snapshot, 11 shadow + lid-index, 17 incremental-force,
-- 19 [ENTSLIM]); stacking two heavy samples on one bundle makes a spike nobody
-- can attribute afterwards. 23 is free.
marshalOraclePhase :: Int
marshalOraclePhase = 23

-- | RIP-OUT #4: what the previous bundle marshaled, and what it was derived FROM.
--
-- RETENTION, stated plainly: 'mcObjRaw' is the same map object 'rwPrevRaw'
-- already holds for the incremental force, so it costs one pointer, not a map.
-- 'mcNearbyRaw' (~19 k-node spine, ~0.9 MB) and 'mcRows' (~19 k boxed pointers,
-- ~0.15 MB) are genuinely new, and they hold no records that @objRaw@ is not
-- already holding — the SceneObjects are shared, only the spine and the array are
-- additional. ~1 MB resident against a 5.1 MB input buffer it exists to stop
-- rewriting.
data MarshalCache = MarshalCache
  { mcObjRaw    :: !(Map.Map Word32 SceneObject)
      -- ^ the @objRaw@ 'mcNearbyRaw' was intersected from (pointer-compared)
  , mcNearbyAll :: !(Map.Map Word32 SceneObject)
      -- ^ the @nearbyAll@ it was intersected with (pointer-compared)
  , mcNearbyRaw :: !(Map.Map Word32 SceneObject)
      -- ^ the intersection itself, reusable wholesale when both above match
  , mcRows      :: !(V.Vector SceneObject)
      -- ^ EXACTLY the records currently sitting in @rwResolveInBuf@ rows
      -- @0 .. length-1@. This is the buffer's shadow, and the row-diff arm's
      -- whole correctness rests on it being maintained in lockstep with the
      -- pokes — so it is written in the SAME pass that pokes.
  }

-- | The base case: every arm falls back to a FULL marshal, which is what makes
-- an empty cache the safe initial and post-TP state.
emptyMarshalCache :: MarshalCache
emptyMarshalCache = MarshalCache Map.empty Map.empty Map.empty V.empty

-- | Pointer equality on the object maps. Same instrument, same guarantee and same
-- one-sidedness as 'ptrEqSO': FALSE is always safe (rebuild), TRUE means the same
-- immutable 'Data.Map' closure and therefore the same key set AND the same values.
{-# INLINE ptrEqObjMap #-}
ptrEqObjMap :: Map.Map Word32 SceneObject -> Map.Map Word32 SceneObject -> Bool
ptrEqObjMap a b = isTrue# (reallyUnsafePtrEquality# a b)

foreign import ccall unsafe "string.h memcmp"
  c_memcmp :: Ptr Word8 -> Ptr Word8 -> CSize -> IO CInt

-- ---------------------------------------------------------------------------
-- RESOLVE RELOCATION INC-4 — THE DRAW BIND (the ping-pong read-through)
-- ---------------------------------------------------------------------------

-- | INC-4 gate: **default-ON, opt-OUT** @OPENGIRL_RESOLVEBIND=0@.
--
-- ON (the shipped path): the worker takes the half of its 'CullState' PAIR that
-- the render thread is not bound to, publishes that state's identity with the
-- bundle ('rbXformState' \/ 'rbXformGen'), and the render thread binds the pair
-- for the frame it draws them on. The engine's @scene_resolve_lookup_xform@ and
-- @scene_resolve_gen@ then answer from that state, so the C++ draw builder's
-- @xformFresh@ read-through — DEAD since the INC-3 cutover moved the production
-- resolve off @g_render@ — starts consuming the resolve again, from the state
-- that actually produced the frame.
--
-- OFF (@=0@): nothing is ever bound, the worker uses one state, the engine reads
-- @g_render@ exactly as it did before this increment, and the draw builder
-- recomputes every object's transform from the engine-stored rotation — i.e. the
-- INC-3 behaviour, byte-for-byte. It is an opt-OUT rather than an opt-in for the
-- same reason INC-3's is (CLAUDE.md).
--
-- ⚠ THE @=0@ ARM IS AN A\/B LEVER, NOT A SAFETY NET FOR THE DELETION. 'Ent' has
-- lost its M44 on BOTH arms — that is a type change, not a flag — and this lever
-- only chooses where the draw builder reads the transform FROM. There is no arm
-- of this build in which the viewer carries 14 k boxed matrices per frame again.
{-# NOINLINE resolveBindEnabled #-}
resolveBindEnabled :: Bool
resolveBindEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RESOLVEBIND"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | INC-4 [ENTSLIM] witness gate: **default-ON, opt-OUT** @OPENGIRL_ENTSLIM=0@.
--
-- ON: one frame in 240 pays a second, DISCARDED readback in the deleted shape so
-- the increment's before-number and after-number are measured side by side. See
-- the bracket in 'resolveRelocLiveArm' for why that pairing is the only honest
-- way to price a deletion that is a type change rather than a flag.
--
-- OFF: both brackets collapse to a compare against the frame number and the line
-- prints @-1@ placeholders, never 0 — a disarmed witness must not be skim-readable
-- as a clean one.
{-# NOINLINE entSlimWitnessEnabled #-}
entSlimWitnessEnabled :: Bool
entSlimWitnessEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ENTSLIM"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | RENDER-THREAD ONLY. Name the ('CullState', gen) this frame's transforms live
-- in — @rbXformState@ \/ @rbXformGen@ off the bundle being drawn, or
-- @(nullPtr, 0)@ on a frame no bundle drove.
--
-- Called ONCE per frame, at the point the bundle is taken, so every consumer
-- downstream reads the same binding. Under @OPENGIRL_RESOLVEBIND=0@ it is a
-- no-op and nothing is ever bound, which leaves the engine reading @g_render@
-- exactly as it did before INC-4.
{-# INLINE bindDrawResolveState #-}
bindDrawResolveState :: Ptr () -> Word64 -> IO ()
bindDrawResolveState st gen =
  withMVar resolveHandoffLock $ \() -> bindDrawResolveStateUnlocked st gen

-- The engine has one render-thread binding. Serialize its handoff with Latest,
-- publication and writer selection. Never hold this lock during build work.
{-# NOINLINE resolveHandoffLock #-}
resolveHandoffLock :: MVar ()
resolveHandoffLock = unsafePerformIO (newMVar ())

{-# INLINE bindDrawResolveStateUnlocked #-}
bindDrawResolveStateUnlocked :: Ptr () -> Word64 -> IO ()
bindDrawResolveStateUnlocked st gen
  | resolveBindEnabled = c_scene_resolve_bind_draw_state st gen
  | otherwise          = pure ()

-- | INC-4 witness readback: @(staleN, hitN)@.
--
-- @staleN@ = lookups the engine REFUSED because the bound state's generation had
-- already moved on — a worker caught mid-overwrite. Nonzero on a settled leg is
-- the cross-state read the ping-pong exists to prevent, and INC-4's revert
-- condition; the rows involved were recomputed, not read torn, so a nonzero value
-- is a soundness ALARM rather than a corruption report.
--
-- @hitN@ = lookups SERVED from the binding. It is the direct evidence that the
-- read-through — not the pre-INC-4 recompute — is what drew the frame, which is
-- otherwise unobservable from Haskell: the consumer is inside @engine_build_draws@.
{-# INLINE drawResolveBindStats #-}
drawResolveBindStats :: IO (Word64, Word64)
drawResolveBindStats =
  alloca $ \sP -> alloca $ \hP -> do
    c_scene_resolve_bind_stats sP hP
    (,) <$> peek sP <*> peek hP

-- | NJ — the attachment-joint count the snapshot ring is packed at. Same CAF the
-- engine's boot handshake was fed, so the worker's slot addressing
-- @(av*NJ + j)*16@ is the engine's by construction, not by agreement.
{-# NOINLINE jointSnapNJ #-}
jointSnapNJ :: Int
jointSnapNJ = length attachmentJointIndices

-- | [JOINTSNAP-ORACLE] reference decode: turn 16 row-major floats of the CLAIMED
-- engine slot into @(pos, rot, scale)@ using the SAME arithmetic as
-- 'PaletteEngine.snapshotJointLookup' (column-norm scale, 1e-6 degenerate cull,
-- the 4-branch trace quat-from-matrix). Kept a verbatim transcription on purpose:
-- if it were refactored into shared code the oracle would compare a function
-- against itself and pass vacuously.
--
-- @perturb@ is the NEGCTL: it adds 1 to translation-X — ONE float of the acquired
-- slot, read-side only, never a write into engine memory.
{-# INLINE decodeSnapJoint #-}
decodeSnapJoint :: Ptr Float -> Int -> Bool -> IO (Maybe (V3 Float, Quaternion Float, V3 Float))
decodeSnapJoint p base perturb = do
  tx0 <- peekElemOff p (base + 3)
  ty  <- peekElemOff p (base + 7)
  tz  <- peekElemOff p (base + 11)
  m00 <- peekElemOff p (base + 0)
  m01 <- peekElemOff p (base + 1)
  m02 <- peekElemOff p (base + 2)
  m10 <- peekElemOff p (base + 4)
  m11 <- peekElemOff p (base + 5)
  m12 <- peekElemOff p (base + 6)
  m20 <- peekElemOff p (base + 8)
  m21 <- peekElemOff p (base + 9)
  m22 <- peekElemOff p (base + 10)
  let tx = if perturb then tx0 + 1.0 else tx0
      sx = sqrt (m00*m00 + m10*m10 + m20*m20)
      sy = sqrt (m01*m01 + m11*m11 + m21*m21)
      sz = sqrt (m02*m02 + m12*m12 + m22*m22)
  if sx < 1.0e-6 || sy < 1.0e-6 || sz < 1.0e-6
    then pure Nothing
    else do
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
      pure (Just (V3 tx ty tz, Quaternion qw (V3 qx qy qz), jointScale))

-- | ══ [JLKILL] THE FALLBACK'S JOINT SOURCE — this is what "spending INC-1" means ═
--
-- Rebuild a 'JointLookup' from the ENGINE-RESIDENT joint slot this build already
-- holds a claim on, WITHOUT touching a palette buffer. Called on exactly one path:
-- the worker armed the live engine-resolve arm, that arm BAILED, and so
-- 'resolveTransformsP2' has to drive the frame after all — on a frame the render
-- thread had (correctly, from everything predictable) declined to build the boxed
-- lookup for.
--
-- WHY THIS IS THE SAME DATA, not an approximation:
--   * the slot's floats are a RAW memcpy of the same @wmBuf@ rows
--     'snapshotJointLookup' peeks, taken at the co-sited publish point;
--   * 'decodeSnapJoint' is 'snapshotJointLookup''s per-joint arithmetic, character
--     for character — that identity is not asserted here, it is MEASURED every 240
--     frames by [JOINTSNAP-ORACLE] @driftN@, whose kill rule is @driftN /= 0 =>
--     revert@. This function's correctness is that oracle's green.
--
-- THE ONE HONEST DIFFERENCE — AGE. Under INC-1's intent pacing the claimed slot is
-- the LAST PUBLISH's, which on a @bundleAge >= 2@ frame is up to @bundleAge - 1@
-- frames older than the boxed lookup would have been. It is joint data one build
-- stale on a frame that is ALREADY the loud, counted, "this leg is a MIXTURE"
-- fallback — versus the alternative of handing 'resolveTransformsP2' an empty
-- lookup, which is every attachment on every avatar snapping to REST POSE. One
-- frame of attachment lag against a visible whole-pose pop: not a close call.
--
-- THE FILTER. 'publishJointSnapshot' keeps only avatars whose UUID resolves to a
-- known localId; 'snapshotJointLookup' keeps every live @wmBuf@. That divergence is
-- the [JOINTSNAP-ORACLE]'s @missN@, required 0 at settle. An avatar in the lookup
-- but not the slot resolves rest-pose here, and @missN@ is where that would already
-- have been caught.
{-# INLINE jointLookupFromSnap #-}
jointLookupFromSnap
  :: Map.Map Word32 SceneObject   -- ^ wiNearbyAll (localId -> avatar UUID)
  -> Ptr Word32                   -- ^ jsLids  (the claimed slot's avatar localIds)
  -> Int                          -- ^ jsN
  -> Ptr Float                    -- ^ jsMats  (nullPtr => no claim held)
  -> IO JointLookup
jointLookupFromSnap nearby jsLids jsN jsMats
  | jsMats == nullPtr || jsLids == nullPtr || jsN <= 0 = pure noJointLookup
  | otherwise = do
      lids <- peekArray jsN jsLids
      let !nj      = jointSnapNJ
          !avByLid = IntMap.fromList
                       [ (fromIntegral (soLocalID so), soFullID so)
                       | so <- Map.elems nearby, soPCode so == llPcodeAvatar ]
          idxs     = zip [0 :: Int ..] attachmentJointIndices
          -- One packed slot -> (uuid, jointIndex -> (pos, rot, scale)).
          oneAv acc (i, lid) = case IntMap.lookup lid avByLid of
            Nothing   -> pure acc     -- unknown localId: cannot be keyed, so absent
            Just uuid -> do
              m <- foldM (\ !jm (j, gi) -> do
                            mv <- decodeSnapJoint jsMats ((i * nj + j) * 16) False
                            pure $! case mv of
                                      Nothing -> jm
                                      Just v  -> Map.insert gi v jm)
                         Map.empty idxs
              pure $! Map.insert uuid m acc
      !lookupMap <- foldM oneAv Map.empty
                      (zip [0 :: Int ..] (map fromIntegral lids))
      let lookupFn av idx = Map.lookup av lookupMap >>= Map.lookup idx
      pure (lookupFn :: JointLookup)

-- | EPS=0, expressed as BIT equality over all ten floats. Bit equality is the
-- strictest reading of EPS=0 and the only NaN-safe one: two identical NaNs are the
-- same snapshot and must not read as drift.
{-# INLINE trEqBits #-}
trEqBits :: (V3 Float, Quaternion Float, V3 Float)
         -> (V3 Float, Quaternion Float, V3 Float) -> Bool
trEqBits (V3 ax ay az, Quaternion aw (V3 bx by bz), V3 asx asy asz)
         (V3 cx cy cz, Quaternion cw (V3 dx dy dz), V3 csx csy csz) =
     b ax cx && b ay cy && b az cz
  && b aw cw && b bx dx && b by dy && b bz dz
  && b asx csx && b asy csy && b asz csz
  where b u v = castFloatToWord32 u == castFloatToWord32 v

-- | INC-3 escape hatch: restore the relocation arm's transform force pass.
--
-- The pass is ELIDED by default because every row on the reloc path is NF by
-- construction (SceneResolve A1a + A1b — see 'cullSortRelocArm'), which makes it a
-- pure re-walk of already-evaluated values. @OPENGIRL_CULLSORT_RELOC_FORCE=1@ puts
-- it back, unchanged, for bisecting any suspected strictness hole.
--
-- Flag DIRECTION, per CLAUDE.md: this is opt-IN to the OLD behaviour, i.e. an
-- opt-OUT on the new one. The feature ships ON; there is no flag that must be set
-- to get the win.
--
-- ⚠ DO NOT ADJUDICATE INC-3 WITH 'forcedN'. The design's INC-3 block proposed:
-- "with RELOC_FORCE=1, forcedN must be >0 on a fullForce bundle and ~0 otherwise;
-- if forcedN is non-trivially positive at settle, the strictness claim is false and
-- this increment reverts." That rule is UNSOUND and would revert a correct
-- increment. 'forcedN' is the count of ptr-eq MISSES in
-- 'forceResolvedTransformsDelta', not a count of thunks found: avatarDyn rows are
-- rebuilt from scratch every frame, so they are NEVER pointer-equal to the previous
-- bundle's tuples and the delta MISSES on all ~18k of them — at settle, forever,
-- whether or not a single thunk exists. A high settled forcedN is therefore the
-- EXPECTED reading and says nothing about strictness. (It is also the mechanism
-- that made the elided pass pure waste in the first place.)
--
-- Use [CULLRELOC-NF-ORACLE] instead — it measures allocation, which is what
-- entering a thunk actually costs, and it has its own NEGCTL.
{-# NOINLINE cullRelocForceEnabled #-}
cullRelocForceEnabled :: Bool
cullRelocForceEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_RELOC_FORCE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | INC-3's STRICTNESS oracle (default-ON, mod-240). The banked-honest position was
-- that "GHC cannot cheaply detect a leftover thunk" (see [DBUF-FORCE] below), so
-- INC-3's claim would rest on assertion plus an AV-shaped failure mode. It can be
-- detected, indirectly but cheaply: FORCING A THUNK ALLOCATES, and re-walking an
-- already-NF row does not. So run the deleted pass at mod-240 with the thread's
-- allocation counter bracketing it and publish the bytes.
--
--   * rows NF by construction  ⇒ allocB is the loop's own IO overhead, flat in nVis
--   * a class still carrying thunks ⇒ allocB jumps by the composed M44s (hundreds of
--     bytes/row), which is orders of magnitude above that floor
--
-- This measures the elided pass's residual work DIRECTLY, so INC-3's falsifier is
-- empirical rather than asserted. Billed to bsReadyUs (outside the stage bracket).
{-# NOINLINE cullRelocNfOracleEnabled #-}
cullRelocNfOracleEnabled :: Bool
cullRelocNfOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLRELOC_NF_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- diagnostic default-OFF (owner 2026-09-07); opt-in =1

-- | NEGCTL for the NF oracle: probe a list of deliberately-LAZY clones of @visible@
-- instead of @visible@ itself, so the detector MUST fire (allocB per row jumps by the
-- rebuilt tuples + their thunks). Without this a green allocB is vacuous — it cannot
-- distinguish "no thunks" from "the counter is not moving".
{-# NOINLINE cullRelocNfNegCtlEnabled #-}
cullRelocNfNegCtlEnabled :: Bool
cullRelocNfNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLRELOC_NF_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Construct the consumer pool + spawn its helper threads (parked). INERT until
-- a 'runConsumerJobs' dispatch. forkIO is safe: each helper only runs pure-over-NF
-- closures whose thunks are private to that job (sole-forcer contract above).
newConsumerPool :: IO ConsumerPool
newConsumerPool = do
  let !n = worker2Threads
  reqs  <- replicateM n newEmptyMVar
  dones <- replicateM n newEmptyMVar
  forM_ (zip reqs dones) $ \(req, done) -> forkIO (consumerHelper req done)
  -- C3: report what was CONSTRUCTED (request-vs-outcome). Reading `cpN` rather than
  -- re-evaluating the CAF is deliberate: it is what makes a CAF-forced-too-early
  -- ordering bug show up as intent/=actual instead of hiding.
  PS.reportWorker2Actual n
  pure ConsumerPool { cpReq = reqs, cpDone = dones, cpN = n }

-- | A persistent consumer helper. Parks on its request MVar; on a request runs
-- the job (guarded — a throw must never kill the helper or hang the join), then
-- signals done. NOT inlined: self-recursive loop (mirrors 'skinWorker').
consumerHelper :: MVar (IO ()) -> MVar () -> IO ()
consumerHelper req done = go
 where
  go = do
    job <- takeMVar req
    _ <- (try job :: IO (Either SomeException ()))
    putMVar done ()
    go

-- | Dispatch a list of @IO ()@ jobs across the pool and JOIN, running the FIRST
-- job inline on the caller (SDB worker) thread so a pool of N helpers gives N+1
-- lanes. Each job writes its OWN private result IORef; all reads happen-after the
-- join (single caller thread). With no helpers (cpN=0) every job runs inline
-- sequentially (byte-identical to the =0 path). Jobs beyond helper capacity spill
-- inline after the inline job (3-job fan-out spills ≤1 only when N=1; the cullSort
-- partition sizes its job list to N+1 lanes, so it never spills).
runConsumerJobs :: ConsumerPool -> [IO ()] -> IO ()
runConsumerJobs _    []                 = pure ()
runConsumerJobs pool (inlineJob : restJobs) = do
  let !n = cpN pool
      -- Dispatch as many rest-jobs as there are helpers; the remainder run inline.
      (dispatched, spill) = splitAt n restJobs
      pairs = zip3 dispatched (cpReq pool) (cpDone pool)
  forM_ pairs $ \(j, req, _) -> putMVar req j
  inlineJob                                  -- SDB worker runs one lane itself
  forM_ spill id                             -- spillover (3-job fan-out @ N=1 only; cullSort never spills)
  forM_ pairs $ \(_, _, done) -> takeMVar done   -- join the dispatched helpers

-- ---------------------------------------------------------------------------
-- The worker handle
-- ---------------------------------------------------------------------------

-- | Opaque handle to the single persistent resolve worker.
data ResolveWorker = ResolveWorker
  { rwIn      :: !(IORef (Maybe (Word64, WorkItem))) -- ^ latest-wins input mailbox (submission ticket, item)
  , rwSignal  :: !(MVar ())                     -- ^ "new input available" (binary)
  , rwOut     :: !(IORef (Maybe (Int, ResolvedBundle)))  -- ^ (epoch, latest completed bundle)
  , rwEpoch   :: !(IORef Int)                   -- ^ bumped on clear; stale outputs are dropped
  , rwSubmitted :: !(IORef Word64)              -- ^ last render-thread dispatch ticket
  , rwForceCompleted :: !(IORef Word64)         -- ^ greatest ticket whose shared collections are fully forced
  , rwForceDone      :: !(MVar ())              -- ^ force-completion notification for 'resolveWorkerAwait'
  , rwCollectAck :: !(IORef (Int, Int))
      -- ^ (epoch, frame stamp) of the latest bundle consumed by the render thread.
      -- Collect journals are events rather than persistent scene state, so the
      -- worker retains them until a bundle carrying them is acknowledged.
  , rwCollectCarry :: !(IORef (Int, Int, Maybe (Set.Set Word32), Set.Set Word32))
      -- ^ (epoch, frame stamp, cumulative dirty, cumulative arrivals) from the
      -- last published bundle. Epoch tagging prevents a TP clear from reviving
      -- a pre-TP journal if that clear lands during a worker build.
  , rwDisabled       :: !(IORef Bool)            -- ^ sticky fail-open after an await timeout
  , rwP2State :: !(IORef ResolveP2State)        -- ^ worker-PRIVATE P2 incremental cache
  , rwParentCache :: !(IORef (Word64, Map.Map Word32 (Maybe SceneObject)))
      -- ^ Inc-1 FIX (2026-07-11): worker-PRIVATE findAvatarParent memo (gen, lid->parent).
      -- Touched ONLY inside 'buildBundle' (single worker thread — no cross-thread read of
      -- the accumulated map ever) and reset by 'resolveWorkerClear' (TP/epoch). Entries are
      -- built ONLY from the worker's own I3-NF 'objRaw', so no WHNF-poisoning is possible by
      -- construction. Semantics MIRROR the render 'peParentCacheRef'/'peParentGenRef' pair
      -- EXACTLY: whole-map clear when the tagged gen != wiCurGen, then miss->walk+insert,
      -- hit->reuse. Same generation counter (curGen == wiCurGen), so invalidation windows
      -- match the render cache. Value-identical: memoizes 'findAvatarParent' over the SAME
      -- NF objRaw the direct walk would use (topology is gen-invariant, so the parent's
      -- identity-stable soFullID is unchanged within a gen).
  , rwFailCount  :: !(IORef Int)                -- ^ Inc-0 (X3): buildBundle exceptions swallowed by the loop guard
  , rwEpochDrops :: !(IORef Int)                -- ^ Inc-0: bundles dropped at consume because their epoch predates a clear (TP)
  , rwPrevRaw    :: !(IORef (Map.Map Word32 SceneObject))
      -- ^ PHASE-2 B1 (incremental force): the previous bundle's INPUT objRaw. Used
      -- to diff the collection-force change-set via pointer equality — a record
      -- ptr-identical to its previous-bundle counterpart is bit-identical shared
      -- heap structure already deepseq'd by the PRIOR forceBundle (I3), so its
      -- collections are skipped this bundle. Reset to empty on 'resolveWorkerClear'
      -- (TP/epoch), which forces a full re-force (the incremental base case).
  , rwForceCount :: !(IORef Int)                -- ^ B1: bundle counter for the mod-N full-force backstop
  , rwPrevVisIdx :: !(IORef (IntMap Ent))
      -- ^ CULLSORT-INCR ② (2026-07-12): the previous bundle's 'rbVisibleIndex', worker-private
      -- (single writer: buildBundle only; the render thread never reads THIS ref — it reads the
      -- published bundle's own index). Used by 'forceResolvedTransformsDelta' to ptr-skip the
      -- transform-NF walk for entries whose tuple is heap-identical to the previous bundle's
      -- (same B1 induction: ptr-identical ⇒ forced by the PRIOR bundle's force pass; -xn keeps
      -- settled tuples address-stable). Written AFTER the bundle force succeeds (exception ⇒
      -- baseline intact), reset to empty on 'resolveWorkerClear' (TP ⇒ full re-force base case,
      -- kills recycled-LID aliasing), and bypassed entirely on the mod-N 'fullForce' backstop.
      -- ⚠ Accepted race (SAME class as 'rwPrevRaw', :399 vs :783): a TP clear landing mid-build
      -- can be overwritten by this bundle's post-force write, leaving a stale pre-TP baseline.
      -- SOUND because 'ptrEqEntry' cannot false-positive: the stale map keeps its tuples LIVE,
      -- so their addresses cannot be recycled by fresh post-TP allocations ⇒ every fresh tuple
      -- MISSES ⇒ full force. Do NOT weaken this to a key/field compare — the ptr-liveness
      -- argument is the entire safety margin.
  , rwConsumerPool :: !ConsumerPool
      -- ^ WORKER #2 (2026-07-12): the consumer-stage fan-out pool, driven by THIS SDB
      -- worker thread (buildBundle). Persistent + INERT until the first dispatch. Only the
      -- SDB worker ever drives it (single driver), so there is no cross-thread contention
      -- on the request/done MVars. See 'ConsumerPool' + 'runConsumerJobs'.
  , rwReadyIncr :: !(IORef ReadyIncrState)
      -- ^ READY-INCR (2026-07-13): worker-private incremental S3 grouping state
      -- (baseline visIndex + per-root group state + part index + last published map).
      -- Touched ONLY inside 'buildBundle' (single worker thread) and reset by
      -- 'resolveWorkerClear'. Written AFTER the bundle force succeeds (exception ⇒
      -- prior state intact — the delta then diffs against the older-but-consistent
      -- baseline, still exact). ⚠ Same accepted mid-build-TP-clear race class as
      -- 'rwPrevVisIdx': a stale overwrite can never gate-match because wiStructGen
      -- is monotonic and the stale state keeps its records LIVE (ptr-diff misses).
  , rwCullRowsBuf  :: !(Ptr Word8)
      -- ^ cullSort RELOCATION INC-1: the packed 'ResolvedCull' push-down buffer,
      -- 65536 x 28 = 1.75 MB, 'mallocBytes' ONCE at spawn and never freed (the
      -- worker outlives the session). 65536 is a HARD-CORRECT cap, not a guess:
      -- nearbyBufPtr is 65536 ⇒ objectsRaw ≤ 65536 ⇒ nearbyAll ⊆ ⇒ res ⊆.
      -- WORKER-OWNED: the SDB worker thread is the sole toucher, so there is no
      -- cross-thread buffer question at all (the safe direction vs. the render-
      -- owned scResolveInBuf/scResolveJointMatsBuf precedents).
  , rwCullOrderBuf :: !(Ptr Word32)
      -- ^ cullSort RELOCATION INC-1: the uint32 order-index readback, 65536 x 4 =
      -- 256 KB, same lifetime + same sole-toucher rule as 'rwCullRowsBuf'.
  , rwCullState :: !(Ptr ())
      -- ^ cullSort RELOCATION INC-5: the worker's OWN engine 'CullState' handle
      -- ('scene_cull_state_create'), created ONCE at spawn and never destroyed —
      -- the worker is a per-session singleton, and freeing a state the worker
      -- could still be inside is the palette use-after-free shape. It holds the
      -- ENGINE-RESIDENT 'ResolvedCull' rows: the pack pass writes straight into
      -- engine memory (via 'cullStateRows') instead of into 'rwCullRowsBuf'.
      -- SOLE TOUCHER: this worker thread. It shares ZERO bytes with the render
      -- thread's g_render instance; the only process-wide engine state either
      -- reads is the boot attachment-joint handshake, read-only after boot.
      -- 'nullPtr' means creation failed => the arm never arms (relocStateOk).
  , rwCullLidBuf :: !(Ptr Word32)
      -- ^ cullSort RELOCATION INC-5: the INTERLEAVED (lid, rowIndex) readback in
      -- STRICTLY-ASCENDING lid order, 65536 x 2 x 4 = 512 KB. Feeds the O(n)
      -- 'IntMap.fromDistinctAscList' visIndex build; same lifetime + sole-toucher
      -- rule as the two INC-1 buffers.
  , rwRelocLidFb :: !(IORef Int)
      -- ^ cullSort RELOCATION INC-5: cumulative count of frames on which the
      -- engine's lid emit was NOT strictly ascending (or the built index's size
      -- disagreed with nVis) and the visIndex fell back to 'IntMap.fromList'.
      -- This is a CORRECTNESS fallback, not a perf one — the frame is still
      -- byte-identical, only slower — so it gets its own counter rather than
      -- inflating 'rwRelocFallback' (which means "the Haskell arm drove").
      -- Worker-thread-private.
  , rwRelocFallback :: !(IORef Int)
      -- ^ cullSort RELOCATION INC-2: cumulative count of frames on which the
      -- relocation arm ARMED but bailed (cap hit / out-of-range index) and the
      -- proven Haskell arm drove the frame instead. Every increment is also a
      -- per-frame LOUD stderr line; the counter exists so the [CULLRELOC-LIVE]
      -- print can say "this leg had N fallbacks" without the reader having to
      -- grep. Worker-thread-private (buildBundle is the sole toucher).
  , rwCullStateB :: !(Ptr ())
      -- ^ RESOLVE RELOCATION INC-2: the worker's SECOND engine 'CullState' — the
      -- one the SHADOW resolve runs into, and the ping-pong partner INC-4 needs
      -- (worker writes state B while the render thread draws from state A).
      --
      -- IT MUST BE A SECOND STATE, not 'rwCullState'. The shadow's
      -- 'scene_resolve_transforms_ex' CLEARS and re-pushes the state's
      -- resolvedCull, which is the array the LIVE 'cullSortRelocArm' just packed
      -- and whose residency invariant it depends on. Sharing one state would make
      -- a diagnostic that "drives nothing" mutate the arm that drives everything.
      -- Same never-freed rule as 'rwCullState': the worker is a per-session
      -- singleton and freeing a state the worker could still be inside is the
      -- palette use-after-free shape. 'nullPtr' => the shadow never samples.
  , rwCullStateC :: !(Ptr ())
      -- ^ RESOLVE RELOCATION INC-4: the THIRD engine 'CullState'. Design 4 asks
      -- for a pair; a pair cannot cover the case where the render thread is bound
      -- to one state while the worker's just-published bundle occupies the other,
      -- which is reachable through the single-slot dispatch mailbox whenever the
      -- worker completes two builds inside one render frame (design 4's own
      -- trigger (c), bundleAge >= 2). The full derivation is at the creation site
      -- in 'newResolveWorker'. Same never-freed, sole-toucher rules as its
      -- siblings. 'nullPtr' degrades the ring to two and is WARNed at boot.
  , rwLastPubState :: !(IORef (Ptr ()))
      -- ^ INC-4: the 'CullState' the LAST PUBLISHED bundle's transforms live in.
      -- The render thread has not necessarily bound it yet — it binds the latest
      -- bundle at the top of its next frame — so this state is SPOKEN FOR even
      -- though 'scene_resolve_draw_bound_state' does not name it. Excluding both
      -- it and the bound state is what makes the ring sound. Worker-private.
  , rwResolveInBuf :: !(Ptr ResolveInput)
      -- ^ INC-2/C1: the shadow/live 'ResolveInput' marshal buffer, configured
      -- row cap x 79 bytes, 'mallocBytes' ONCE at spawn, never freed. WORKER-OWNED — the SDB worker
      -- thread is the sole toucher, so unlike the render-owned scResolveInBuf
      -- there is no cross-thread buffer question at all. INC-3 consumes this same
      -- buffer every frame; INC-5 is the increment that deletes it.
  , rwResolveOutBuf :: !(Ptr OutXform)
      -- ^ INC-2/C1: the shadow/live 'OutXform' buffer, configured cap x 84, same
      -- lifetime + sole-toucher rule. Used TWICE per sample and deliberately
      -- shared between the two uses: first as the resolve's full emit target
      -- (written, never read — the shadow needs only the row COUNT), then as the
      -- ordered-visible readback target. Safe because
      -- 'scene_resolve_get_ordered_visible_ex' sources its rows from the state's
      -- resolvedXform, not from this buffer, so the second call cannot be
      -- corrupted by overwriting the first call's output.
  , rwShadowStats :: !(IORef (Int, Int))
      -- ^ INC-2: (non-SKIP samples, SKIP samples) since boot, printed on every
      -- [RESOLVERELOC-SHADOW] line. THE ANALYZER OBLIGATION: a leg whose
      -- non-skip count is 0 has measured NOTHING, and every field on every one of
      -- its lines is a placeholder. Without this counter that state is
      -- indistinguishable in a log skim from a clean green run.
      -- Worker-thread-private.
  , rwResolveRelocFb :: !(IORef Int)
      -- ^ RESOLVE RELOCATION INC-3: cumulative count of frames on which the LIVE
      -- engine-resolve arm ARMED but bailed, so 'resolveTransformsP2' + the Haskell
      -- cull ladder drove that frame instead.
      --
      -- SEPARATE from 'rwRelocFallback' on purpose: that one counts a CULL
      -- relocation bail on a Haskell-resolved frame, this one counts a RESOLVE
      -- relocation bail, and a leg that confused them would attribute a timing
      -- mixture to the wrong increment. Printed as @fbN@ on [RESOLVERELOC-LIVE];
      -- @fbN > 0@ on a settled leg makes the leg a MIXTURE and its timings
      -- inadmissible (design 3 INTEGRITY). Worker-thread-private.
  , rwResolveRowHighWater :: !(IORef Int)
      -- ^ C1 ROWCAP: greatest whole-domain nIn observed since worker start.
      -- Updated where nIn is already strict; no extra traversal.
  , rwResolveRowcapBail :: !(IORef Int)
      -- ^ C1 ROWCAP: cumulative subset of rwResolveRelocFb caused specifically
      -- by nIn exceeding the configured whole-domain cap. Kept distinct so a
      -- clean zero is attributable and the forced low-cap control proves power.
  , rwInc5MarshalFb :: !(IORef Int)
      -- ^ RESOLVE RELOCATION INC-5: cumulative count of frames on which the FAST
      -- input marshal declined and the LEGACY marshal drove instead — i.e. the
      -- @objRaw ∩ nearbyAll@ intersection did not have the same row count as
      -- @objAng ∩ nearbyAll@.
      --
      -- That is IMPOSSIBLE by construction (@objAng@ is a total map over
      -- @objRaw@, so their key sets are equal and both intersections against the
      -- same @nearbyAll@ must agree), which is exactly why it is counted rather
      -- than asserted: an invariant nobody can observe failing is an invariant
      -- nobody can trust. A nonzero @i5FbN@ on any leg means the key-set argument
      -- in 'inc5MarshalEnabled' is wrong and INC-5's premise must be re-derived.
      --
      -- DISTINCT from 'rwResolveRelocFb' (@fbN@ — the whole engine arm bailed)
      -- and from 'rwRelocLidFb' (@lidFbN@ — the visIndex lid emit fell back):
      -- this one is a MARSHAL-LANE fallback on a frame the engine arm still
      -- drove, so the frame is byte-identical and only slower. Folding it into
      -- either sibling would attribute the wrong failure to the wrong increment
      -- — the same reasoning those two carry for each other.
      -- Worker-thread-private.
  , rwMarshalCache :: !(IORef MarshalCache)
      -- ^ RIP-OUT #4: the shadow of 'rwResolveInBuf' — what the previous bundle
      -- marshaled and what it derived that from. Worker-thread-private, written
      -- in the same pass that pokes the buffer so the two can never disagree.
      -- CLEARED on TP ('resolveWorkerClear') for the recycled-LID reason its
      -- siblings 'rwPrevRaw' \/ 'rwPrevVisIdx' are cleared, and cleared whenever
      -- the LEGACY marshal lane drives (its provenance is a different expression,
      -- so the next bundle re-establishes the base case rather than diffing
      -- against rows it did not write).
  , rwMarshalOraBuf :: !(Ptr ResolveInput)
      -- ^ RIP-OUT #4/C1 [MARSHALINCR-ORACLE] scratch: a SECOND configured-cap x 79
      -- 'ResolveInput' buffer, 'mallocBytes' ONCE at spawn, never freed, same
      -- sole-toucher rule as 'rwResolveInBuf'. The oracle full-marshals into it
      -- and 'c_memcmp's it against the shipped buffer. It is NEVER handed to the
      -- engine — nothing resolves from it — so a bug here can cost a false alarm
      -- but can never reach a frame.
  , rwMarshalStats :: !(IORef (Int, Int, Int))
      -- ^ RIP-OUT #4: (oracle samples, byte-identical samples, MISMATCHED
      -- samples) since boot, printed on every [MARSHALINCR-ORACLE] line. THE
      -- ANALYZER OBLIGATION, same as 'rwShadowStats': a leg whose sample count is
      -- 0 has proven nothing, and without this counter that is indistinguishable
      -- in a log skim from a clean green run.
  , rwForceLock :: !(MVar ())
      -- ^ NEVER-BLOCK (2026-08-06): THE mutual-exclusion token for the collection
      -- force pass ('forceRawCollectionsIncr' + its 'rwPrevRaw' baseline).
      --
      -- Before this increment the force pass ran ONLY on the worker thread, and
      -- the render thread's 'resolveWorkerAwait' waited for it. That is what makes
      -- the force pass the render thread's only synchronous worker dependency —
      -- and, measured, what makes the render thread eat ~14 ms (≈ one whole worker
      -- bundle) on ~1.1 % of frames, because when the worker is mid-bundle the
      -- pending item's force has not even STARTED: the render thread is queued
      -- behind the whole previous bundle for a pass that itself costs well under
      -- a millisecond.
      --
      -- The increment lets the RENDER thread run that pass itself when the worker
      -- has not got to it yet. The AV contract (module header, I3) is preserved
      -- EXACTLY and by the smallest possible mechanism: a collection thunk is
      -- forced only inside this lock, so at most ONE thread is ever forcing. The
      -- barrier's promise to its caller — "every dispatched item's shared
      -- collection fields are NF when this returns" — is UNCHANGED; only WHO
      -- discharges it changes.
  , rwInFlight :: !(IORef (Maybe (Word64, WorkItem)))
      -- ^ NEVER-BLOCK: the item the worker has TAKEN out of 'rwIn' but not yet
      -- forced. Without it the render thread cannot self-serve during the window
      -- between the worker's mailbox take and its force pass (the angVel patch
      -- build, ~2.4 ms of the angVel stage) — the mailbox is already empty there,
      -- so the barrier would still block for that span. Cleared by the worker once
      -- the force for that ticket is signalled.
  , rwNbLedger :: !(IORef (Word64, Int, Int, Int, Word64))
      -- ^ NEVER-BLOCK oracle ledger:
      -- (lastForcedTicket, doubleForceN, selfServeN, workerForceN, fullOverlapN).
      --
      -- @doubleForceN@ is THE gate. Every force pass records its ticket under
      -- 'rwForceLock'; a ticket recorded twice means two passes forced the same
      -- record set, which is precisely the two-thread-one-thunk condition the
      -- AV contract forbids. It must read 0. @selfServeN@ / @workerForceN@ say
      -- which thread discharged the barrier, so a zero in the gate cannot be
      -- confused with a lane that never fired.
  }

-- | Construct the worker + spawn its thread (parked on 'rwSignal'). INERT until
-- the first 'resolveWorkerDispatch'. forkIO is safe here: a SINGLE worker that
-- only reads strict scalars (I1) + deepseqs its own isolated bundle (I3) never
-- shares an unforced thunk with the render thread — the forkIO AV class is
-- MULTIPLE threads forcing a SHARED lazy SceneObject field, which we forbid.
{-# INLINE newResolveWorker #-}
newResolveWorker :: IO ResolveWorker
newResolveWorker = do
  inRef    <- newIORef Nothing
  sig      <- newEmptyMVar
  outRef   <- newIORef Nothing
  epochRef <- newIORef 0
  submittedRef <- newIORef 0
  completedRef <- newIORef 0
  done     <- newEmptyMVar
  collectAckRef <- newIORef (-1, -1)
  collectCarryRef <- newIORef (-1, -1, Just Set.empty, Set.empty)
  disabledRef <- newIORef False
  p2Ref    <- newIORef initResolveP2State
  -- Inc-1 FIX: worker parent memo starts with a sentinel gen (maxBound) that never matches
  -- any real curGen, so the first build gen-gate clears to empty and walks fresh.
  pcRef    <- newIORef (maxBound, Map.empty)
  failRef  <- newIORef 0
  edropRef <- newIORef 0
  prevRawRef <- newIORef Map.empty    -- B1: empty ⇒ first bundle full-forces (base case)
  fcRef    <- newIORef 0
  prevVisIdxRef <- newIORef IntMap.empty  -- CULLSORT-INCR ②: empty ⇒ first bundle full-forces
  cpool    <- newConsumerPool             -- WORKER #2: consumer fan-out pool (SDB-worker-driven, INERT)
  readyIncrRef <- newIORef emptyReadyIncrState  -- READY-INCR: sentinel gens ⇒ first bundle refolds (base case)
  -- cullSort RELOCATION INC-1: worker-owned relocation buffers, allocated ONCE.
  -- Never freed — the worker is a per-session singleton, and freeing a buffer the
  -- worker could still be inside is the palette use-after-free shape.
  cullRowsBuf  <- mallocBytes (cullOrderMaxRows * cullOrderRowBytes)   -- 1.75 MB
  cullOrderBuf <- mallocBytes (cullOrderMaxRows * 4)                   -- 256 KB
  relocFbRef   <- newIORef 0            -- INC-2: relocation-arm fallback count
  -- cullSort RELOCATION INC-5: the worker's own engine CullState (ENGINE-RESIDENT
  -- rows) + the interleaved (lid, rowIndex) readback. Created/allocated ONCE, same
  -- never-freed rule as the INC-1 buffers. 'rwCullRowsBuf' is deliberately KEPT:
  -- it is the recovery lane's buffer (see 'cullSortRelocArm'), so a state-create
  -- failure or an INC-5 bail still has the INC-1 path to fall back to rather than
  -- collapsing straight to the Haskell arm.
  cullState    <- cullStateCreate
  cullLidBuf   <- mallocBytes (cullOrderMaxRows * 2 * 4)               -- 512 KB
  relocLidFbRef <- newIORef 0           -- INC-5: visIndex lid-emit fallback count
  when (cullState == nullPtr) $
    hPutStrLn stderr ("[CULLRELOC] WARN scene_cull_state_create returned NULL -- "
                   ++ "engine-resident rows UNAVAILABLE; the INC-1 caller-buffer lane drives")
  -- RESOLVE RELOCATION INC-2: the SECOND CullState (the shadow's / INC-4's
  -- ping-pong partner) + the shadow's marshal + readback buffers. Same
  -- allocate-once-never-free rule as everything above, and the same sole-toucher
  -- rule: only this worker thread ever touches them.
  --
  -- C1 sizes the two live/shadow buffers and the independent marshal-oracle
  -- scratch from one checked cap. They are resident from boot because lazy
  -- allocation would put a large malloc inside the bracket being measured.
  cullStateB    <- cullStateCreate
  -- ══ RESOLVE RELOCATION INC-4 — THE THIRD STATE (a declared DEVIATION) ═══════
  --
  -- Design 4 says "ping-pong pair". A PAIR IS NOT SUFFICIENT, and the reason is
  -- mechanical rather than a matter of taste. Three facts, all already true in
  -- this module:
  --
  --   1. 'resolveWorkerDispatch' is a single-slot latest-wins mailbox, so the
  --      worker can finish a build and IMMEDIATELY pick up a queued dispatch
  --      without the render thread running in between.
  --   2. 'resolveWorkerLatest' acquires and binds 'rwOut' under the short
  --      handoff lock, once the preceding frame's last reader has finished.
  --   3. INC-4's rows stay in the state for the WHOLE render frame.
  --
  -- Now the interleaving. Render frame F reads latest = bundle j, in state A, and
  -- binds A for the rest of the frame. Mid-frame the worker completes bundle j+1
  -- into B, publishes it, takes the pending dispatch and starts bundle j+2 — and
  -- with only two states j+2 goes back into A, which the render thread is reading
  -- from right now. Alternation gets this wrong, and so does the seemingly
  -- stronger "take the state the render is not bound to": at that instant A is
  -- bound and B holds the just-published bundle the render will bind next, so
  -- BOTH are spoken for and a pair has nothing left to offer.
  --
  -- That is design 4's own trigger (c) — "ping-pong correctness, only at
  -- bundleAge >= 2, crowd-only" — and its KILL rule already anticipates the
  -- shortfall: "any observed cross-state read in the soak => revert to INC-3 and
  -- re-spec". A third state re-specs it rather than shipping a known-narrow
  -- window and waiting for a soak to find it, and it is not a new idea in this
  -- arc: INC-1 reached for exactly this shape for exactly this reason, an
  -- engine-owned snapshot TRIPLE-buffered with the consumer's slot excluded.
  --
  -- With three, "avoid the bound one AND avoid the last-published one" always
  -- leaves at least one free. The acquisition lock is also necessary: without
  -- it, Latest can return A, publication can advance to B, and a queued build
  -- can select A before the caller's later bind. The lock closes that gap. The
  -- cost is one more CullState resident from boot; the alternative is a torn read
  -- of a std::unordered_map mid-clear, which is the use-after-free shape CLAUDE.md
  -- names first.
  cullStateC    <- cullStateCreate
  lastPubState  <- newIORef nullPtr
  resolveInBuf  <- mallocBytes (resolveRowCap * resolveInputSize)
  resolveOutBuf <- mallocBytes (resolveRowCap * outXformSize)
  shadowStats   <- newIORef (0, 0)      -- INC-2: (non-SKIP, SKIP) sample counts
  resolveFbRef  <- newIORef 0           -- INC-3: LIVE resolve-arm fallback count
  rowHighRef    <- newIORef 0           -- C1: max whole-domain input rows
  rowcapBailRef <- newIORef 0           -- C1: row-cap-only fallbacks
  inc5FbRef     <- newIORef 0           -- INC-5: fast-marshal-lane fallback count
  -- RIP-OUT #4: the incremental marshal's cache + its oracle's scratch buffer.
  -- The cache starts EMPTY, which is the full-marshal base case — the first
  -- bundle after boot writes every row before anything can be reused.
  marshalCache  <- newIORef emptyMarshalCache
  marshalOraBuf <- mallocBytes (resolveRowCap * resolveInputSize)
  marshalStats  <- newIORef (0, 0, 0)   -- (samples, identical, mismatched)
  -- INC-3 note: 'cullStateB' is DORMANT in this increment. INC-2's shadow ran the
  -- engine resolve into it; INC-3's shadow is the HASKELL arm, which needs no
  -- engine state at all, and the LIVE resolve fills 'cullState' (the state the
  -- cull already reads). It is kept created because INC-4's ping-pong is what it
  -- exists for -- the worker writes state B while the render thread draws from
  -- state A -- and deleting it here would mean re-arguing worker-state ownership
  -- one increment later. A NULL here no longer disarms anything in INC-3.
  when (cullStateB == nullPtr) $
    hPutStrLn stderr ("[RESOLVERELOC] WARN scene_cull_state_create returned NULL for "
                   ++ "the SECOND state -- INC-4's transform ring is DEGRADED to one "
                   ++ "state; builds with no unreserved state fail safely")
  when (cullStateC == nullPtr) $
    hPutStrLn stderr ("[RESOLVERELOC] WARN scene_cull_state_create returned NULL for "
                   ++ "the THIRD state -- INC-4's transform ring is DEGRADED to two, "
                   ++ "which may have no unreserved state; such builds fail safely")
  -- NEVER-BLOCK: the force-pass mutex + the in-flight mirror + the oracle ledger.
  forceLock  <- newMVar ()
  inFlightRef <- newIORef Nothing
  nbLedger   <- newIORef (0, 0, 0, 0, 0)
  -- UNION 2026-08-09: BOTH field sets, in declaration order. The neverblock trio
  -- ('forceLock'/'inFlightRef'/'nbLedger', slots 37-39) and the collect-journal
  -- pair ('collectAckRef'/'collectCarryRef', slots 8-9) are disjoint state with
  -- disjoint owners -- the trio guards thunk-forcing exclusion, the pair carries
  -- CollectShard event journals across latest-wins bundle skips. Nothing to
  -- reconcile here beyond positional order.
  let (!rowCapSource, !rowBufferBytes) =
        (snd resolveRowCapConfig,
         resolveRowCap * (2 * resolveInputSize + outXformSize))
  hPutStrLn stderr ("[RESOLVE-ROWCAP] cap=" ++ show resolveRowCap
                 ++ " source=" ++ rowCapSource
                 ++ " legacyCap=" ++ show cullOrderMaxRows
                 ++ " buffersBytes=" ++ show rowBufferBytes)
  let rw = ResolveWorker inRef sig outRef epochRef submittedRef completedRef done collectAckRef collectCarryRef disabledRef p2Ref pcRef failRef edropRef prevRawRef fcRef prevVisIdxRef cpool readyIncrRef cullRowsBuf cullOrderBuf cullState cullLidBuf relocLidFbRef relocFbRef cullStateB cullStateC lastPubState resolveInBuf resolveOutBuf shadowStats resolveFbRef rowHighRef rowcapBailRef inc5FbRef marshalCache marshalOraBuf marshalStats forceLock inFlightRef nbLedger
  _ <- forkIO (resolveWorkerLoop rw)
  pure rw

-- ---------------------------------------------------------------------------
-- CAF warm-up (Blocker D / I6)
-- ---------------------------------------------------------------------------

-- | Force the skeleton/attachment CAFs the resolve reads to NF on the RENDER
-- thread before the first worker dispatch, so the worker never races the render
-- thread forcing a cold CAF under @-xn@ on frame 1. 'defaultSkeleton' covers the
-- JointDef table; the attachment lookup tables are CAFs in PrimGeom — touch a
-- representative key so the table is forced.
{-# INLINE warmResolveCAFs #-}
warmResolveCAFs :: IO ()
warmResolveCAFs = do
  _ <- evaluate defaultBodySize
  _ <- evaluate defaultPelvisToFoot
  _ <- evaluate rootLiftEnabled   -- the attachment rule reads it (PrimGeom rootOnSeat)
  -- Force the JointDef table spine + each element to WHNF on the render thread.
  -- (The attachment lookup tables jointNameIndex/attachmentJointIndices are
  -- forced by the worker's resolve, which is the SOLE caller of attachmentJoint*
  -- — the render-side draw-emit avatar-root path does not call them — so there is
  -- no cross-thread CAF race there; login also forces them long before the first
  -- worker dispatch.)
  V.mapM_ (\ !_jd -> pure ()) defaultSkeleton

-- ---------------------------------------------------------------------------
-- Render-side API
-- ---------------------------------------------------------------------------

-- | Render thread: post the latest work-item (latest-wins, non-blocking). If the
-- worker is mid-frame it will pick up THIS item next and skip any it missed.
{-# INLINE resolveWorkerDispatch #-}
resolveWorkerDispatch :: ResolveWorker -> WorkItem -> IO ()
resolveWorkerDispatch rw !wi = do
  disabled <- readIORef (rwDisabled rw)
  if disabled then pure () else do
    ticket <- atomicModifyIORef' (rwSubmitted rw) (\n -> let !n' = n + 1 in (n', n'))
    -- Inc-0.2 terseMoved MAILBOX-UNION: latest-wins overwrite of an UNCONSUMED item
    -- silently dropped the old item's terse-move hints (the render thread destructively
    -- drains ucTerseMovedRef every frame — a dropped frame's hints vanish forever →
    -- stale transforms until the next invalidation, the vehicle-snap class). UNION the
    -- overwritten item's wiTerseMoved into this one so no hint is lost when the worker
    -- overruns. CollectShard's dirty/arrival journals have the same event semantics,
    -- so union those too; all snapshot/state fields still take THIS frame's value.
    atomicModifyIORef' (rwIn rw) $ \mOld ->
      let !wi' = case mOld of
                   Just (_, old) ->
                     let (!dirty', !arrived') = mergeCollectJournal
                           (wiCollectDirty wi, wiCollectArrived wi)
                           (wiCollectDirty old, wiCollectArrived old)
                     in wi { wiTerseMoved = IntSet.union (wiTerseMoved wi) (wiTerseMoved old)
                           , wiForceFresh = mergeForceFresh
                               (wiForceFresh wi) (wiForceFresh old)
                           , wiCollectDirty = dirty'
                           , wiCollectArrived = arrived' }
                   Nothing  -> wi
      in (Just (ticket, wi'), ())
    _ <- tryPutMVar (rwSignal rw) ()   -- wake the worker if parked (no-op if already signalled)
    pure ()

-- | Latest-wins mailbox union for the force-specific journal. 'Nothing' means
-- the producer performed a full remarshal, so it dominates: the worker must
-- preserve that full-force obligation even if a newer dispatch is sparse.
{-# INLINE mergeForceFresh #-}
mergeForceFresh :: Maybe (Set.Set Word32)
                -> Maybe (Set.Set Word32)
                -> Maybe (Set.Set Word32)
mergeForceFresh (Just a) (Just b) = Just (Set.union a b)
mergeForceFresh _        _        = Nothing

-- | Render thread: wait until every work item dispatched before this call has
-- finished forcing its shared SceneObject collection fields. The worker continues
-- resolve/cull/consumer work after this barrier, preserving bundle-age overlap.
--
-- ══ NEVER-BLOCK (2026-08-06) ═══════════════════════════════════════════════════
--
-- THE CONTRACT IS UNCHANGED. On return, every record of every dispatched work
-- item has NF collection fields — that is the whole promise, and the render
-- thread's scene-cache reuse (@peekTransformUpdate@ copies collection fields BY
-- REFERENCE out of the cached record) depends on it: an unforced field shared
-- between the render cache and a snapshot the worker is still forcing is the
-- two-threads-one-thunk AV the module header's I3 exists to forbid.
--
-- WHAT CHANGES IS WHO DISCHARGES IT. Measured (resolve62, 2026-08-06): the mean
-- wait here is 0.17-0.20 ms, but 72-79 % of ALL wait sits in ~1.1 % of frames at
-- ~13-15 ms each, and the mean block is almost exactly ONE WORKER BUNDLE. The
-- mechanism is queueing, not work: when the render thread arrives while the
-- worker is mid-bundle, the pending item's force pass has not STARTED, so the
-- render thread waits out the entire previous bundle for a pass that costs a
-- fraction of a millisecond. So: if the worker has not got to it, the render
-- thread runs the pass ITSELF and proceeds.
--
-- SAFETY, in one line: a collection thunk is forced only inside 'rwForceLock', so
-- at most one thread is ever forcing. Everything else falls out of that —
--
--   * COVERAGE. The self-serve diffs against 'rwPrevRaw', which the worker
--     updates only at the END of a bundle, so the render thread may read a
--     baseline one bundle STALE. Stale is the SAFE direction: a staler baseline
--     names a SUPERSET of the changed records, so the pass forces MORE, never
--     less. Records ptr-shared with that baseline were forced when it was built
--     (the B1 induction, unchanged).
--   * NO LOST FORCE. 'rwForceCompleted' is monotone-max and is written under the
--     lock together with the pass, so the worker's own force stage sees the
--     ticket already discharged and skips it. A racing 'rwPrevRaw' write between
--     the two threads can only lose an update, which again over-forces.
--   * NO SECOND FORCER. The worker's other deep walks are the LEAN bundle force,
--     which by construction does not re-walk SceneObject collections
--     ('forceReadyGroupsLean' / 'forceResolvedTransformsDelta' touch spines and
--     Vec3/radius only), and the mod-'forceFullEvery' backstop, which runs under
--     the same lock and walks data that is already NF (walking NF data evaluates
--     nothing and cannot race).
--
-- OPENGIRL_NEVERBLOCK=0 restores the pure wait verbatim. The arm additionally
-- requires 'forceIncrEnabled', because the ptr-diff IS the coverage argument.
{-# INLINE resolveWorkerAwait #-}
resolveWorkerAwait :: ResolveWorker -> IO Bool
resolveWorkerAwait rw = do
  disabled <- readIORef (rwDisabled rw)
  if disabled then pure True else do
    -- ══ [AWAIT] — ported VERBATIM from resolve62 (2026-08-06) so the two lanes'
    -- numbers are directly comparable. Unconditional accumulator, per-CALL means,
    -- self-paced window of 251 calls (PRIME ⇒ coprime to the 240/60/30 periods the
    -- module's other instruments occupy, so it walks through them rather than
    -- locking onto one phase). 'blocked' is read ONCE before any wait, so "did
    -- this call actually block?" stays answerable: a 0.2 ms mean over 251 calls
    -- is a completely different fact if it is 251 calls of 0.2 ms than if it is
    -- 3 calls of 17 ms. NEVER-BLOCK adds 'self' — the count of calls the RENDER
    -- thread discharged itself — so a fall in blocked= cannot be confused with a
    -- lane that stopped firing.
    !aw0 <- getMonotonicTimeNSec
    target <- readIORef (rwSubmitted rw)
    !completed0 <- readIORef (rwForceCompleted rw)
    let !blocked = completed0 < target
    !selfNs <- if blocked && neverBlockEnabled && forceIncrEnabled
                 then nbSelfServe rw target
                 else pure 0
    -- ⚠ 'blocked' is an ARRIVAL statistic — "was the ticket still outstanding
    -- when the render thread got here?" — and it is DELIBERATELY the same
    -- question on both arms, which is what makes the two comparable: the
    -- increment does not change how often the render thread arrives early, only
    -- what it does about it. The WAIT statistic is separate and is read HERE,
    -- after the self-serve: 'waited' is the population that still has to enter
    -- 'takeMVar'. Conflating the two would have made the headline bar unpassable
    -- by construction on the F arm (found by audit before any after-leg ran).
    !completed1 <- readIORef (rwForceCompleted rw)
    !awS <- getMonotonicTimeNSec
    let !waited = completed1 < target
        wait = do
          completed <- readIORef (rwForceCompleted rw)
          if completed >= target
            then pure ()
            else takeMVar (rwForceDone rw) >> wait
    -- Above the observed dense-venue ~1.6 s nonmoving-GC maximum: bounded against
    -- worker death without mistaking a legitimate stop-the-world pause for death.
    ready <- timeout 2000000 wait
    !aw1 <- getMonotonicTimeNSec
    accumAwait (aw1 - aw0) blocked waited (aw1 - awS) (selfNs > 0) selfNs
    case ready of
      Just () -> pure True
      Nothing -> do
        writeIORef (rwDisabled rw) True
        n <- atomicModifyIORef' (rwFailCount rw) (\c -> (c + 1, c + 1))
        hPutStrLn stderr ("[DBUF-AWAIT-TIMEOUT] worker disabled fails=" ++ show n)
        resolveWorkerClear rw
        pure False

-- | NEVER-BLOCK: run the pending item's collection-force pass ON THE RENDER
-- THREAD, under 'rwForceLock'. Returns the nanoseconds spent forcing (0 ⇒ did not
-- fire: nothing pending, or the worker discharged the ticket first).
--
-- The item is looked for in the mailbox FIRST and then in 'rwInFlight' (the worker
-- has taken it but not yet forced it — the angVel-patch window). The patch build
-- reads only STRICT scalar fields and shares collection fields by record update,
-- so it forces no collection thunk and cannot race this pass; the lock still
-- serialises us against the worker's force pass proper.
{-# INLINE nbSelfServe #-}
nbSelfServe :: ResolveWorker -> Word64 -> IO Word64
nbSelfServe rw target = do
  mIn <- readIORef (rwIn rw)
  mIt <- case mIn of
           Just it -> pure (Just it)
           Nothing -> readIORef (rwInFlight rw)
  case mIt of
    Just (t, wi) | t >= target -> withMVar (rwForceLock rw) $ \() -> do
      c <- readIORef (rwForceCompleted rw)
      if c >= t then pure 0 else do
        !s0 <- getMonotonicTimeNSec
        let !objRaw = wiObjectsRaw wi
        prev <- readIORef (rwPrevRaw rw)
        !_k <- forceRawCollectionsIncr False prev objRaw
        writeIORef (rwPrevRaw rw) objRaw
        nbLedgerForce rw t True
        atomicModifyIORef' (rwForceCompleted rw) (\d -> (max d t, ()))
        _ <- tryPutMVar (rwForceDone rw) ()
        !s1 <- getMonotonicTimeNSec
        pure (s1 - s0)
    _ -> pure 0

-- | NEVER-BLOCK oracle: record that a force pass for @ticket@ ran, on the
-- render thread (@self@) or the worker. MUST be called holding 'rwForceLock'.
--
-- @doubleForceN@ is the gate: a ticket recorded twice means two passes forced
-- the same record set — the two-threads-one-thunk condition the AV contract
-- forbids. It must read 0 on every admissible leg.
--
-- OPENGIRL_NEVERBLOCK_NEGCTL=1 makes the WORKER record its ticket even when it
-- skipped the pass, so the comparator fires. HONEST LIMIT, stated at the arming
-- site: this injects on the LEDGER, not on the data path — it proves the compare
-- and the counter can fire, not that a real double-force would be caught by
-- anything else. A real data-path injection would have to arm the AV.
{-# INLINE nbLedgerForce #-}
nbLedgerForce :: ResolveWorker -> Word64 -> Bool -> IO ()
nbLedgerForce rw !ticket !self =
  atomicModifyIORef' (rwNbLedger rw) $ \(lastT, dbl, sN, wN, foN) ->
    let !dbl' = if ticket /= 0 && ticket == lastT then dbl + 1 else dbl
        !sN'  = if self then sN + 1 else sN
        !wN'  = if self then wN else wN + 1
    in ((max lastT ticket, dbl', sN', wN', foN), ())

-- | NEVER-BLOCK oracle: count a mod-'forceFullEvery' backstop that ran over a
-- ticket the RENDER thread had already discharged. Safe (every record is NF by
-- then, so the walk evaluates nothing) and therefore NOT a double force — but it
-- IS a second pass, so it is counted rather than made invisible.
{-# INLINE nbLedgerFullOverlap #-}
nbLedgerFullOverlap :: ResolveWorker -> IO ()
nbLedgerFullOverlap rw =
  atomicModifyIORef' (rwNbLedger rw) $ \(lastT, dbl, sN, wN, foN) ->
    ((lastT, dbl, sN, wN, foN + 1), ())

-- | [AWAIT] accumulator: (calls, ns, blockedCalls, blockedNs, maxNs, selfCalls, selfNs).
--
-- @blockedNs@ is kept separate from @ns@ on purpose. The all-call mean is what
-- the FRAME budget sees (it is per-frame time either way); the blocked-only mean
-- is what says whether the render thread is genuinely waiting on the worker or
-- merely paying a few hundred ns for two 'IORef' reads. Reporting only one of
-- them is how a lane gets priced against the wrong ceiling.
--
-- NEVER-BLOCK adds @selfCalls@ / @selfNs@: the self-served pass is REAL WORK the
-- render thread now does, and hiding it inside the same mean the increment is
-- judged on would flatter it. It is printed apart so a reader can add it back.
{-# NOINLINE awaitAccumRef #-}
awaitAccumRef :: IORef (Int64, Word64, Int64, Word64, Word64, Int64, Word64, Int64, Word64)
awaitAccumRef = unsafePerformIO (newIORef (0, 0, 0, 0, 0, 0, 0, 0, 0))

-- | Window length in CALLS. 251, prime ⇒ coprime to 240 / 60 / 30.
awaitWindowCalls :: Int64
awaitWindowCalls = 251

{-# INLINE accumAwait #-}
accumAwait :: Word64 -> Bool -> Bool -> Word64 -> Bool -> Word64 -> IO ()
accumAwait !ns !blocked !waited !waitNs !selfFired !selfNs = do
  mOut <- atomicModifyIORef' awaitAccumRef $ \(c, t, bc, bt, mx, sc, sns, wc, wns) ->
    let !c'  = c + 1
        !t'  = t + ns
        !bc' = if blocked then bc + 1 else bc
        !bt' = if blocked then bt + ns else bt
        !mx' = if ns > mx then ns else mx
        !sc' = if selfFired then sc + 1 else sc
        !sns' = sns + selfNs
        !wc'  = if waited then wc + 1 else wc
        !wns' = if waited then wns + waitNs else wns
    in if c' >= awaitWindowCalls
         then ((0, 0, 0, 0, 0, 0, 0, 0, 0), Just (c', t', bc', bt', mx', sc', sns', wc', wns'))
         else ((c', t', bc', bt', mx', sc', sns', wc', wns'), Nothing)
  case mOut of
    Nothing -> pure ()
    Just (c, t, bc, bt, mx, sc, sns, wc, wns) ->
      hPutStrLn stderr ("[AWAIT] n=" ++ show c
        ++ " awaitMs=" ++ msD t c
        ++ " blocked=" ++ show bc
        ++ " blockedPct=" ++ pct bc c
        ++ " blockedAwaitMs=" ++ msD bt (max 1 bc)
        ++ " waited=" ++ show wc
        ++ " waitedPct=" ++ pct wc c
        ++ " waitedMs=" ++ msD wns (max 1 wc)
        ++ " maxMs=" ++ msD mx 1
        ++ " self=" ++ show sc
        ++ " selfMs=" ++ msD sns c
        ++ " nb=" ++ (if neverBlockEnabled then "1" else "0")
        ++ " w2=" ++ (if worker2Enabled then "1" else "0"))
 where
  msD tot d = show (fromIntegral (round (fromIntegral tot / fromIntegral (max 1 d) / 1000 :: Double) :: Int)
                      / 1000 :: Double)
  pct k n = show (fromIntegral (round (1000 * fromIntegral k
                    / fromIntegral (max 1 n) :: Double) :: Int) / 10 :: Double)

-- | Render thread: read the latest completed bundle (or Nothing if none yet for
-- the current epoch — e.g. on frame 0 or just after a TP clear). The short
-- handoff lock protects the acquisition; it never waits for a worker build.
-- RENDER-THREAD ONLY: the previous frame's last native reader must be finished.
{-# INLINE resolveWorkerLatest #-}
resolveWorkerLatest :: ResolveWorker -> IO (Maybe ResolvedBundle)
resolveWorkerLatest rw = withMVar resolveHandoffLock $ \() -> do
  mOut <- readIORef (rwOut rw)
  case mOut of
    Nothing -> bindDrawResolveStateUnlocked nullPtr 0 >> pure Nothing
    Just (e, b) -> do
      cur <- readIORef (rwEpoch rw)
      if e == cur
        then do
          -- Bind before releasing the acquisition lock. A later publication can
          -- retire this bundle's last-published reservation, but the worker now
          -- sees its bound reservation. The caller's later bind is idempotent.
          -- This releases the preceding frame only after its last reader, at the
          -- same Latest call the sole production caller already uses each frame.
          bindDrawResolveStateUnlocked (rbXformState b) (rbXformGen b)
          -- The caller now owns this immutable bundle. Later publications may
          -- stop carrying its event journals without losing them.
          atomicWriteIORef (rwCollectAck rw) (e, rbFrameStamp b)
          pure (Just b)
        else do modifyIORef' (rwEpochDrops rw) (+1)  -- drop a pre-clear bundle
                bindDrawResolveStateUnlocked nullPtr 0
                pure Nothing

-- | Render thread: current epoch (for diagnostics / wiring assertions).
{-# INLINE resolveWorkerEpoch #-}
resolveWorkerEpoch :: ResolveWorker -> IO Int
resolveWorkerEpoch = readIORef . rwEpoch

-- | Render thread: (buildBundle-exception count, epoch-drop count) — Inc-0
-- availability/health probe. Surfaced periodically as a [DBUF-STATS] crumb.
{-# INLINE resolveWorkerStats #-}
resolveWorkerStats :: ResolveWorker -> IO (Int, Int)
resolveWorkerStats rw = do
  f <- readIORef (rwFailCount rw)
  d <- readIORef (rwEpochDrops rw)
  pure (f, d)

-- | CENSUS-V2 (2026-07-27): ELEMENT COUNTS of the worker's PRIVATE cross-frame
-- state, for the @[RETAINER-CENSUS]@ line in "Viewer.Frame.PerfTrace".
--
-- WHY THESE, AND WHY NOW. The v1 census (2026-07-27) ruled out its 16 candidates
-- BY ARITHMETIC: the largest mover was +2811 entries against a GB-scale climb.
-- The counts were the right instrument; the CANDIDATE SET was wrong. Today's soak
-- narrowed the target hard: a DISCRETE STEP of +2.86 GB live in ~48 s whose window
-- contains a full teleport (including "[TP] Phase 2: clearing caches"), after which
-- a NEW, HIGHER plateau keeps climbing and survives subsequent GCs — while
-- @gcLargeMB@ moved only +158 MB. Large-object allocation NOT moving is the whole
-- finding: >3.3 KB objects (ByteStrings, decoded blobs, mesh payloads) are excluded
-- by that column, so the retained mass is MILLIONS OF SMALL OBJECTS — per-prim,
-- per-object RECORD territory. This module owns the largest per-object record
-- collections in the Haskell viewer, and every one of them is a WHOLE-GENERATION
-- structure: a map of every nearby object, held across frames, replaced wholesale.
-- The hypothesis these five rows test is exactly "a TP installs a fresh structure
-- while something still roots the OLD generation" — clear drops the last reference
-- to something that gets rebuilt larger, or the rebuild retains both.
--
-- WHY IT LIVES HERE: 'ResolveWorker' is exported ABSTRACT (see the export list —
-- @ResolveWorker@, no @(..)@), so no field accessor typechecks outside this
-- module. One read-only reader beside 'resolveWorkerStats' is strictly cheaper
-- than widening the handle's surface, and keeps every field private as before.
-- Same shape as 'textureCacheCensus' / 'meshCacheCensus'.
--
-- THREAD SAFETY: these refs are written ONLY by the worker thread; this reads
-- them from the render thread. A 'readIORef' takes an immutable snapshot pointer,
-- and every structure below is persistent — so a concurrent worker write can make
-- the reading STALE BY ONE BUNDLE, but never torn, and never unsafe. Staleness of
-- one bundle is irrelevant at a 9000-frame cadence.
--
-- COST: four O(1) sizes plus ONE O(n) size. 'Data.Map'/'Data.Set' store their
-- count in the node; 'Data.IntMap' does NOT, so @IntMap.size@ walks the spine.
-- That is a DELIBERATE, documented exception to the v1 rule "no IntMap in the
-- census": 'rwPrevVisIdx' is the previous bundle's whole visible index and is one
-- of the few places a per-object record collection is held across frames, so it is
-- worth one spine walk of ~10^4 nodes once every 9000 frames (~2.5 min).
--
-- WHAT EACH ROW MEANS:
--
--   wkP2Static   'rwP2State' → 'rp2Static'. The worker's incremental static cache:
--                lid -> Ent. The single
--                heaviest-per-entry map in the resolve path (a whole SceneObject
--                record plus 16 floats plus a Vec3 per prim). Reset by
--                'resolveWorkerClear' on TP — so this row and the @[TP-CLEAR]@
--                line are each other's check: a size that does NOT drop across a
--                TP that claims to clear it is the conviction.
--   wkP2SrcFP    'rwP2State' → 'rp2SrcFP'. Per-lid source fingerprint baseline,
--                rolled forward for the WHOLE nearby set every frame. Cheap per
--                entry (Word32 -> Word64) but it is the keyset that decides what
--                the static map is allowed to keep — if THIS keyset ratchets while
--                'nearby' is flat, the static map ratchets with it.
--   wkPrevRaw    'rwPrevRaw'. The PREVIOUS bundle's entire input object map
--                (lid -> SceneObject), retained by design for the B1 pointer-
--                equality force-skip. By construction this holds a full extra
--                generation of every object record at all times; the question the
--                census answers is whether it holds exactly ONE extra generation
--                (correct) or accumulates.
--   wkPrevVisIdx 'rwPrevVisIdx'. The previous bundle's visible index — same tuple
--                payload as 'rp2Static', keyed by lid. Second full generation of
--                resolved records. Reset on TP.
--   wkParentCache 'rwParentCache'. The findAvatarParent memo, lid -> Maybe
--                SceneObject. Whole-map cleared when the tagged gen changes, so it
--                is the closest thing here to a NEGATIVE CONTROL: it should track
--                'nearby' and never exceed it by much. If wkParentCache climbs
--                while 'nearby' is flat, the gen-keyed invalidation itself is
--                broken, and that mechanism is shared with several other caches.
{-# INLINE resolveWorkerCensus #-}
resolveWorkerCensus :: ResolveWorker -> IO [(String, Int)]
resolveWorkerCensus rw = do
  p2      <- readIORef (rwP2State rw)
  prevRaw <- Map.size <$> readIORef (rwPrevRaw rw)
  prevVis <- IntMap.size <$> readIORef (rwPrevVisIdx rw)
  (_, pc) <- readIORef (rwParentCache rw)
  pure [ ("wkP2Static",    Map.size (rp2Static p2))
       , ("wkP2SrcFP",     Map.size (rp2SrcFP p2))
       , ("wkPrevRaw",     prevRaw)
       , ("wkPrevVisIdx",  prevVis)
       , ("wkParentCache", Map.size pc)
       ]

-- | TP / scene-reset: drop any pending input + the published bundle and bump the
-- epoch so a worker output computed from pre-TP data (still in flight) is ignored
-- when it lands. Prevents a stale lag-1 bundle (orphan-storm risk) surviving a TP.
-- Also resets the worker's P2 incremental cache (the static-set rebuild key).
{-# INLINE resolveWorkerClear #-}
resolveWorkerClear :: ResolveWorker -> IO ()
resolveWorkerClear rw = do
  withMVar resolveHandoffLock $ \() -> do
    newEpoch <- atomicModifyIORef' (rwEpoch rw) (\e -> let !e' = e + 1 in (e', e'))
    atomicWriteIORef (rwIn rw) Nothing
    atomicWriteIORef (rwOut rw) Nothing
    atomicWriteIORef (rwCollectAck rw) (newEpoch, -1)
    atomicWriteIORef (rwCollectCarry rw) (newEpoch, -1, Just Set.empty, Set.empty)
  -- A pending latest-wins item was dropped by the clear. Retire every submitted
  -- ticket so a concurrent frame-top await cannot wait for work that no longer exists.
  submitted <- readIORef (rwSubmitted rw)
  atomicModifyIORef' (rwForceCompleted rw) (\done -> (max done submitted, ()))
  _ <- tryPutMVar (rwForceDone rw) ()
  -- NEVER-BLOCK: the mirror names an item that no longer exists after a clear;
  -- drop it so the render thread cannot self-serve a force against a pre-TP
  -- snapshot (harmless — those records are already NF — but the ticket compare
  -- would be meaningless and the ledger would record a phantom pass).
  atomicWriteIORef (rwInFlight rw) Nothing
  writeIORef (rwP2State rw) initResolveP2State
  -- Inc-1 FIX: drop the parent memo across a TP (recycled-LID poisoning, FM-A2) — the next
  -- build's gen-gate would clear it anyway (post-TP curGen differs), this is the explicit
  -- epoch-clear the design mandates. Mirrors the render peParentCacheRef reset lifecycle.
  writeIORef (rwParentCache rw) (maxBound, Map.empty)
  -- B1: drop the incremental-force baseline so the first post-TP bundle full-forces
  -- (a recycled LID could otherwise ptr-alias a pre-TP record from a DIFFERENT object;
  -- an empty prevRaw makes every record "changed" ⇒ full deepseq, re-establishing I3).
  writeIORef (rwPrevRaw rw) Map.empty
  -- CULLSORT-INCR ②: same epoch-clear for the transform-force baseline (recycled-LID
  -- class): empty prevVisIdx ⇒ every visible entry "changed" ⇒ full transform NF walk.
  writeIORef (rwPrevVisIdx rw) IntMap.empty
  -- READY-INCR: drop the incremental grouping state (recycled-LID class); the
  -- sentinel gens force the first post-TP bundle onto the full-refold base case.
  writeIORef (rwReadyIncr rw) emptyReadyIncrState
  -- RIP-OUT #4: same epoch-clear for the marshal cache. Two independent reasons,
  -- either sufficient: (a) across a TP the nearby set turns over wholesale, so a
  -- row-aligned diff against pre-TP rows would re-poke nearly everything anyway;
  -- (b) the recycled-LID class its siblings above are cleared for — an empty
  -- cache makes the first post-TP bundle a FULL marshal, re-establishing the
  -- buffer from scratch rather than trusting rows written for a different region.
  writeIORef (rwMarshalCache rw) emptyMarshalCache

-- ---------------------------------------------------------------------------
-- The worker loop + resolve driver
-- ---------------------------------------------------------------------------

-- | The persistent worker. Parks on 'rwSignal'; on a wake, takes the LATEST
-- input (skipping any it missed), resolves + culls + sorts, deepseqs the bundle,
-- and publishes it tagged with the epoch the input was read under. A per-iteration
-- exception guard keeps the worker alive for the whole session.
--
-- NOT inlined: self-recursive loop (mirrors 'skinWorker').
resolveWorkerLoop :: ResolveWorker -> IO ()
resolveWorkerLoop rw = go
 where
  go = do
    takeMVar (rwSignal rw)                       -- park until dispatch
    epoch <- readIORef (rwEpoch rw)              -- epoch BEFORE reading the item
    mWi <- atomicModifyIORef' (rwIn rw) (\m -> (Nothing, m))
    case mWi of
      Nothing -> go                              -- spurious wake / cleared
      Just (ticket, wi) -> do
        -- NEVER-BLOCK: mirror the taken item so the render thread can still
        -- self-serve its force during the angVel-patch window (the mailbox is
        -- empty from here until buildBundle's force stage signals). Cleared
        -- there; re-cleared below so an exception cannot strand it.
        writeIORef (rwInFlight rw) (Just (ticket, wi))
        r <- try (buildBundle rw ticket wi) :: IO (Either SomeException ResolvedBundle)
        writeIORef (rwInFlight rw) Nothing
        case r of
          Left e  -> do                          -- swallow; keep the worker alive (X3)
            n <- atomicModifyIORef' (rwFailCount rw) (\c -> (c + 1, c + 1))
            when (n `mod` 64 == 1) $              -- rate-limited crumb (no per-frame prints)
              hPutStrLn stderr ("[DBUF-ERR] buildBundle #" ++ show n ++ ": " ++ displayException e)
            -- An exception before the normal force-completion signal still
            -- retires the ticket: the worker has unwound and cannot race reuse.
            atomicModifyIORef' (rwForceCompleted rw) (\done -> (max done ticket, ()))
            _ <- tryPutMVar (rwForceDone rw) ()
            pure ()
          Right b -> do
            -- Publish only if still the same epoch (a TP clear may have bumped it
            -- while we computed; the bundle would be from pre-TP data → drop it).
            -- Serialize publication with Latest's acquire+bind and the writer
            -- pick under the short handoff lock. Never held across build work.
            withMVar resolveHandoffLock $ \() -> do
              cur <- readIORef (rwEpoch rw)
              if cur == epoch
                then do
                  -- INC-4: RESERVE this bundle's transform state BEFORE it becomes
                  -- visible to the render thread. Ordering is the whole point — the
                  -- instant 'rwOut' is written the render thread may read the bundle
                  -- and bind its state, so the next build has to already know that
                  -- state is spoken for. Written first, published second.
                  writeIORef (rwLastPubState rw) (rbXformState b)
                  -- Publish the cumulative event journal before the bundle that
                  -- carries it. If this output is skipped by latest-wins consume,
                  -- the next build inherits the events until one is acknowledged.
                  atomicWriteIORef (rwCollectCarry rw)
                    (epoch, rbFrameStamp b, rbCollectDirty b, rbCollectArrived b)
                  atomicWriteIORef (rwOut rw) (Just (epoch, b))
                else modifyIORef' (rwEpochDrops rw) (+1)  -- Inc-0: built a pre-TP bundle, epoch bumped → drop + count
        go

-- | The actual resolve → cull → sort → deepseq, all on the worker thread.
buildBundle :: ResolveWorker -> Word64 -> WorkItem -> IO ResolvedBundle
buildBundle rw ticket wi = do
  tStart <- getMonotonicTimeNSec                 -- Inc-0: worker build timer (monotonic ns)
  buildEpoch <- readIORef (rwEpoch rw)
  collectAck <- readIORef (rwCollectAck rw)
  collectCarry <- readIORef (rwCollectCarry rw)
  let (!collectDirty, !collectArrived) = collectJournalForBuild buildEpoch
        collectAck collectCarry (wiCollectDirty wi, wiCollectArrived wi)
  -- ── RESOLVE RELOCATION INC-1: CLAIM the joint snapshot for THIS build. ────────
  -- Once per build, released at bundle publish (below). Holding the claim across
  -- the whole build is the point: while it is held the render thread's publish is
  -- EXCLUDED from this slot, which is the only reason the ring has three slots.
  -- At a quiet venue the worker releases before the next publish and the exclusion
  -- never fires (slotReuseN == 0, two slots touched); at a crowd — bundleAge >= 2 —
  -- it fires every frame. That asymmetry is the §1.3c trigger binding.
  --
  -- This is ENGINE-owned memory, never a palette buffer, and the worker only reads
  -- it. An exception mid-build leaks the claim; that is SAFE (publish still has a
  -- free slot) and self-heals on the next acquire, which overwrites the claim.
  (jsMats, jsN, jsLids, jsTok) <-
    alloca $ \nP -> alloca $ \lidsPP -> alloca $ \tokP -> do
      p  <- c_scene_joint_snapshot_acquire nP lidsPP tokP
      n  <- peek nP
      lp <- peek lidsPP
      tk <- peek tokP
      -- INTENT PACING: "I have mine; I will want a fresh one for my NEXT build."
      -- Sited AFTER the acquire, so one declaration buys exactly one publish and the
      -- publish cadence becomes the BUILD cadence: every frame at a quiet venue
      -- (bundleAge 1), once per 2-4 frames at a crowd. The render thread services it
      -- at its next publish site, i.e. this frame or the next.
      c_scene_joint_snapshot_intent
      pure (p, fromIntegral n :: Int, lp, tk)
  let !objRaw = wiObjectsRaw wi
      !selfU  = wiSelfUUID wi
      !atime  = wiAngvelTime wi
      -- Off-heap S1: the slim spine + the per-stage source gate. Stage DECISIONS
      -- read slim when armed; every slim lookup keeps a boxed fallback arm for
      -- totality ([SLIMSPINE-KEYS] proves it unreachable). Oracle REFERENCE legs
      -- below stay on the boxed closures — cross-source by construction.
      !slimSp  = wiSlimSpine wi
      !useSlim = slimConsumersEnabled && not (IntMap.null slimSp)
      !selfUB  = uuidBytes selfU
      -- I2: apply angVel HERE (worker-local, isolated thunks — never the render
      -- thread's lazy objectsAngVel). Mirrors OpenGirl.hs:3280-3303.
      -- S1 Unit-1: self-exclusion + angVel components come from the slim spine
      -- ('applyAngVelFrom' — same math as 'applyAngVelLocal', zero-guard inside);
      -- the carried record and its rot in/out stay boxed. Boxed arm verbatim.
      --
      -- ══ RIP-OUT #1 (2026-08-05, _RTSATTR_RESULT §4): THE PATCHED-MAP FORM ═══
      -- The old default arms below rebuilt objAng as a TOTAL map over ~20k boxed
      -- SceneObjects every bundle (20k closure calls, 20k IntMap lookups + 16-byte
      -- self compares on the slim arm, a full 20k-node spine rebuild) — to update
      -- a handful of actual spinners. The zero-guard in 'applyAngVelFrom'
      -- (@avx==0 && avy==0 && avz==0 = so@) returns the ORIGINAL record, so for
      -- every zero-angVel object the old objAng entry WAS the objRaw record.
      -- Therefore objAng ≡ objRaw patched ONLY at {nonzero-angVel, non-self} lids
      -- — record-for-record, by construction, not by tolerance.
      --
      -- The patched form builds exactly that: one scan of objRaw reading the
      -- three STRICT soAngVel* scalars (candidacy verdict; never mutated by the
      -- integrator), a per-candidate patch whose COMPONENT SOURCE keeps the
      -- slim/boxed arm discipline verbatim (slim components + slFullId self-check
      -- when armed; boxed 'applyAngVelLocal' otherwise), and a left-biased
      -- 'Map.union' (small ∪ big — O(spinners·log n) rebuilt nodes, the rest of
      -- the spine SHARED with objRaw). Every consumer (live-arm nearbyFresh key
      -- set, HUD resolve, the fallback 'resolveTransformsP2', the spinner
      -- selection walk, the resolve shadow's reference arm, the render-side
      -- buildObjectDraw pokes) sees identical records at every key.
      --
      -- KNOWN one-sided corner (documented, oracle-watched): candidacy reads the
      -- BOXED soAngVel* fields; the old slim arm's zero-guard read the SLIM
      -- components. The S0 field-audit proves them byte-identical; a slim≠boxed
      -- angVel would already be a slim-spine defect ([SPINNER-ORACLE]-class).
      -- NaN angVel: NaN /= 0 is True ⇒ candidate ⇒ the NANHUNT guard inside the
      -- integrator returns `so` ⇒ union no-op — same record the old arms shipped.
      --
      -- The ENGINE resolve is untouched: it has applied angVel itself (raw
      -- marshal + wiAngvelTime, self-excluded, bit-faithful port) since INC-3 —
      -- that is what licenses deleting the Haskell total map at all.
      -- OPENGIRL_ANGVEL_ENGINE=0 restores the legacy total-map arms verbatim.
      patchOne lid so = case (if useSlim then IntMap.lookup (fromIntegral lid) slimSp
                                         else Nothing) of
        Just sl | slFullId sl == selfUB -> so
                | otherwise -> applyAngVelFrom (slAngVelX sl) (slAngVelY sl)
                                               (slAngVelZ sl) atime so
        Nothing -> if soFullID so == selfU then so
                   else applyAngVelLocal atime so
      !angPatch = if not angVelEngineEnabled then Map.empty
        else Map.fromDistinctAscList
            [ (lid, patchOne lid so)
            | (lid, so) <- Map.toAscList objRaw
            , soAngVelX so /= 0 || soAngVelY so /= 0 || soAngVelZ so /= 0 ]
      !objAng =
        if angVelEngineEnabled then Map.union angPatch objRaw
        else if useSlim
          then Map.mapWithKey
               (\lid so -> case IntMap.lookup (fromIntegral lid) slimSp of
                   Just sl | slFullId sl == selfUB -> so
                           | otherwise -> applyAngVelFrom (slAngVelX sl) (slAngVelY sl)
                                                          (slAngVelZ sl) atime so
                   Nothing -> if soFullID so == selfU then so
                              else applyAngVelLocal atime so)
               objRaw
          else Map.map (\so -> if soFullID so == selfU then so
                               else applyAngVelLocal atime so) objRaw
  -- ── Rung 0a STAGE 1 (angVel) + PHASE-2 B1 (incremental collection force).
  -- INCREMENTAL PATH (default): deep-force objRaw's collections ONCE, only for the
  -- records that changed vs the previous bundle (ptr-diff); this covers objAng's
  -- collections too (record-update sharing) and every downstream SceneObject. Then
  -- objAng needs only spine + WHNF (its values are already WHNF via Map.Strict.map).
  -- FULL PATH (=0): the legacy 'forceObjMap objAng' deep-walk (byte-identical).
  fcount  <- atomicModifyIORef' (rwForceCount rw) (\c -> (c + 1, c + 1))
  -- NEVER-BLOCK: the force pass is now taken under 'rwForceLock', because the
  -- RENDER thread may run this same pass when it arrives at the barrier while
  -- this worker is mid-bundle. The lock is the ENTIRE safety mechanism: a
  -- collection thunk is forced only inside it, so at most one thread is ever
  -- forcing one. If the render thread already discharged this ticket we skip the
  -- incremental pass (its coverage is a SUPERSET of ours — it diffed against a
  -- baseline at least as stale as this one) but still honour a scheduled
  -- mod-'forceFullEvery' backstop, which walks NF data and evaluates nothing.
  -- OPENGIRL_NEVERBLOCK=0 ⇒ 'nbSelfServe' never fires and this is the old body
  -- with one uncontended MVar take around it.
  prevRaw <- readIORef (rwPrevRaw rw)
  let !fullForce = Map.null prevRaw || (fcount `mod` forceFullEvery == 0)
  -- RIP-OUT #1: the spine-WHNF walk narrows to the PATCH on the patched-map arm.
  -- The union's spine is fully built at the bang (Data.Map spine-strict Bin), its
  -- raw-record values are WHNF (render-side I1 dispatch seq) with collections NF
  -- via the incremental raw force above; only the patch records are NEW, and the
  -- Strict 'fromDistinctAscList' already WHNF'd them (strict soRot* scalars ⇒
  -- integration ran; collection fields SHARED from the raw record). The walk over
  -- the handful re-affirms — the 20k-node walk is the thing deleted. =0 restores
  -- the full-map walk verbatim. forceRawCollectionsIncr is UNTOUCHED: it guards
  -- every objRaw record the render cache shares, not the angVel map (its comment's
  -- "covers objAng's collections too" argument now holds by record identity).
  nRawForced <- if forceIncrEnabled
                  -- ══ UNION 2026-08-09 — THE 7-HUNK RESOLUTION, CORE SITE ═════
                  -- Both branches rewrote THIS block. Master (neverblock) wrapped
                  -- the pass in 'rwForceLock' + moved the ticket retire INSIDE the
                  -- lock; OA1 extracted the pass body into 'runRawForceStage' (the
                  -- freshlids coverage narrowing). They are orthogonal: the lock is
                  -- about WHO may force, the extraction is about WHICH records get
                  -- forced. The union keeps master's lock structure BYTE-FOR-BYTE
                  -- and substitutes OA1's extraction at the single call site where
                  -- the pass is actually taken -- still inside the lock, still with
                  -- the in-lock retire, still with the mod-N backstop and both
                  -- ledger arms. See '_UNION_RESULT_2026-08-09.md' §2 for the
                  -- completeness guard that makes the narrowing admissible.
                  then do
                    !k <- withMVar (rwForceLock rw) $ \() -> do
                      -- Re-read INSIDE the lock: the render thread may have
                      -- discharged this ticket (and advanced the baseline) between
                      -- the read above and here.
                      prevRaw' <- readIORef (rwPrevRaw rw)
                      c <- readIORef (rwForceCompleted rw)
                      let !already = neverBlockEnabled && c >= ticket
                          !full'   = Map.null prevRaw' || (fcount `mod` forceFullEvery == 0)
                      !k' <- if already && not full'
                        then do when neverBlockNegCtl (nbLedgerForce rw ticket False)
                                pure 0
                        -- UNION: 'runRawForceStage' replaces the bare
                        -- 'forceRawCollectionsIncr full' prevRaw' objRaw'. Under
                        -- OPENGIRL_FRESHLIDS_BEHAVIOR=0 it IS that call verbatim;
                        -- under full' it is 'forceRawCollectionsIncr True'; only on
                        -- the narrow arm does it consult 'wiForceFresh'. The
                        -- baseline re-read ('prevRaw'') and the full' recompute
                        -- above are unchanged, so the ptr-diff arms keep S1's
                        -- stale-baseline-is-a-superset argument intact.
                        else do !k'' <- runRawForceStage wi full' prevRaw' objRaw
                                -- A scheduled mod-'forceFullEvery' backstop on a
                                -- ticket the RENDER thread already discharged is a
                                -- second pass over the same record set — but every
                                -- record in it is NF by then, so the walk evaluates
                                -- nothing and cannot race. It is counted APART
                                -- ('fullOverlapN') rather than folded into the
                                -- double-force gate, which would false-positive on
                                -- it roughly once per 256 x (self-serve rate)
                                -- bundles and make a green gate unreadable.
                                if already then nbLedgerFullOverlap rw
                                           else nbLedgerForce rw ticket False
                                pure k''
                      -- ⚠ THE TICKET IS RETIRED INSIDE THE LOCK. Found by
                      -- [NBFORCE-ORACLE] on the first smoke leg (dblN 0 -> 1 at
                      -- f~3200): with the retire left at its original site — after
                      -- 'forceObjMapSpineWHNF', outside the lock — there is a
                      -- window where this worker has FINISHED the pass and released
                      -- the lock but 'rwForceCompleted' still reads < ticket. A
                      -- render thread that acquires the lock in that window sees an
                      -- outstanding ticket and forces the same record set a second
                      -- time. SEQUENTIAL, so it never armed the AV (the lock still
                      -- held; the AV condition is CONCURRENT forcing) — but it is
                      -- wasted work and it is exactly what the gate exists to catch.
                      -- Retiring under the same lock that did the pass closes it.
                      -- The original site below is KEPT: it is idempotent ('max')
                      -- and it is the only retire on the OPENGIRL_FORCE_INCR=0 path,
                      -- which has no lock.
                      atomicModifyIORef' (rwForceCompleted rw) (\done -> (max done ticket, ()))
                      _ <- tryPutMVar (rwForceDone rw) ()
                      pure k'
                    forceObjMapSpineWHNF (if angVelEngineEnabled then angPatch else objAng)
                    pure k
                  else forceObjMap objAng >> pure (Map.size objRaw)
  tAngVel <- getMonotonicTimeNSec
  -- Option B barrier: all SceneObject collection fields shared with the render
  -- cache are now NF. Release frame N+1 while this worker continues the expensive
  -- resolve/cull/consumer stages, so stale-bundle overlap remains observable.
  atomicModifyIORef' (rwForceCompleted rw) (\done -> (max done ticket, ()))
  _ <- tryPutMVar (rwForceDone rw) ()
  -- NEVER-BLOCK: the mirror exists only for the window that just closed.
  writeIORef (rwInFlight rw) Nothing
  -- ══ RESOLVE RELOCATION INC-3 — THE LIVE CUTOVER ═════════════════════════════
  --
  -- The ENGINE resolve drives the bundle. 'resolveRelocLiveArm' spans BOTH the
  -- resolve and the cullSort stage (one uninterrupted run over one CullState — see
  -- its header), so it returns the two stage-boundary timestamps and the cullSort
  -- GC bracket, and this site consumes them instead of taking its own.
  --
  -- 'Nothing' means the arm ARMED and BAILED (null state / empty frame / row cap /
  -- the 0xFFFFFFFF sentinel / a cull cap hit / an out-of-range order index). The
  -- proven Haskell path then drives that frame, loudly, counted. Fail toward the
  -- proven path, never toward a wrong frame -- the cullreloc ladder's rule,
  -- applied one stage earlier.
  -- The arm predicate. It requires the CULL relocation as well as its own gate:
  -- the engine's resolve fills @st.resolvedCull@ and 'cullOrderState' is what
  -- consumes it, so there is no coherent "engine resolve + Haskell cull" arm --
  -- the Haskell cull's input is `res`, which this arm does not build.
  -- 'cullSortIncrEnabled' is required for the same reason the MT and cullreloc arms
  -- require it: OPENGIRL_CULLSORT_INCR=0 must remain a real escape all the way back
  -- to the legacy shared 'frustumCull'.
  -- [JLKILL] hoisted verbatim into 'resolveWorkerLiveArmed' so the RENDER thread
  -- can ask the same question before it decides whether to build the boxed joint
  -- lookup. Two spellings of this predicate is one bug.
  let !useResolveReloc = resolveWorkerLiveArmed rw
  -- ══ RESOLVE RELOCATION INC-4 — THE TRANSFORM RING PICK ══════════════════════
  --
  -- Before INC-4 the worker owned one live state and copied every visible row OUT
  -- of it into boxed Haskell tuples, so it could clear and refill that state the
  -- instant the next build started: nothing else was reading it. INC-4 stops
  -- copying — the rows STAY in the state and the render thread draws the frame
  -- against them — so this build must not clear a state anyone can still read.
  --
  -- Latest binds its selected bundle under the same handoff lock used here.
  -- Bound and last-published are therefore the complete reader reservation set;
  -- a caller-held bundle cannot disappear between the two reservations.
  -- Three live slots leave a free slot. If allocation degraded the ring, fail
  -- this build through the existing exception guard instead of borrowing a
  -- reserved state. No lock spans the native resolve or any consumer jobs.
  !buildSt <- withMVar resolveHandoffLock $ \() -> do
    !boundSt <- if resolveBindEnabled then c_scene_resolve_draw_bound_state
                                      else pure nullPtr
    !lastPub <- readIORef (rwLastPubState rw)
    let !stA = rwCullState rw
        ring = [ s | s <- [stA, rwCullStateB rw, rwCullStateC rw], s /= nullPtr ]
        free = [ s | s <- ring, s /= boundSt, s /= lastPub ]
    if not resolveBindEnabled then pure stA
      else case free of
        (st:_) -> pure st
        [] -> ioError (userError "SDB: no unreserved CullState")
  armRes <- if not useResolveReloc
              then pure LiveNA
              else resolveRelocLiveArm buildSt (rwResolveInBuf rw)
                     (rwResolveOutBuf rw) (rwCullOrderBuf rw) (rwCullLidBuf rw)
                     (rwRelocLidFb rw) (rwInc5MarshalFb rw)
                     (rwResolveRowHighWater rw) (rwResolveRowcapBail rw)
                     (rwMarshalCache rw) (rwMarshalOraBuf rw) (rwMarshalStats rw)
                     wi objAng objRaw angPatch jsMats jsN jsLids
  let mLive = case armRes of { LiveOk lr -> Just lr; _ -> Nothing }
  -- Pure-Haskell resolve (animation-dirty incremental). Worker-private P2 cache.
  -- ── Rung 0a STAGE 2 (resolve): resolveTransformsP2 forces its own list spines
  -- (length res/hudRes, SceneResolve.hs:288-289); the per-element transform thunks
  -- it creates are first forced when 'visible' is forced in the cullSort stage.
  --
  -- INC-3: on the LIVE arm this does not run at all -- that IS the increment. `res`
  -- is not merely unused there, it is NOT BUILT, which is why every consumer of it
  -- below is gated on 'liveDrove' rather than handed an empty list.
  (res, hud, tResolve) <- case mLive of
    Just lr -> pure ([], rlHud lr, rlTResolve lr)
    Nothing -> do
      -- THE P2 CACHE IS RESET WHENEVER THE ARM IS ARMED, bail or not. Under the
      -- armed arm 'resolveTransformsP2' has not run for up to 240 frames, so its
      -- INCREMENTAL branch would apply ONE frame of terse moves to a cache that
      -- stale and produce a WRONG `res` -- a wrong frame, not a slow one. The
      -- sentinel struct key in 'initResolveP2State' forces the self-contained
      -- 'fullRebuild' branch: slower, and correct, which is the only acceptable
      -- direction here.
      --
      -- The WARN and the COUNT are gated on 'LiveBail' alone. 'LiveNA' (an empty
      -- input set: pre-login, or a sparse post-TP frame) is a legal frame, not a
      -- failure, and folding it into fbN would make any leg that started before
      -- login declare itself an inadmissible mixture. See 'LiveArmResult'.
      case armRes of
        LiveBail why -> do
          !n <- atomicModifyIORef' (rwResolveRelocFb rw) (\c -> (c + 1, c + 1))
          hPutStrLn stderr ("[RESOLVERELOC] WARN f=" ++ show (wiFrameCount wi)
            ++ " reason=" ++ why
            ++ " -- LIVE engine-resolve arm FELL BACK to the Haskell resolve this"
            ++ " frame (resolveFallbackN=" ++ show n ++ "); this leg's timings are a"
            ++ " MIXTURE")
        _ -> pure ()
      when useResolveReloc $ writeIORef (rwP2State rw) initResolveP2State
      -- ── [JLKILL] THE JOINT SOURCE FOR THIS FALLBACK ──────────────────────
      -- The render thread builds the boxed lookup only for predicted consumers,
      -- and an armed-arm BAIL is the one consumer that cannot be predicted from
      -- there. So on a bail with no boxed lookup, rebuild it from the ENGINE slot
      -- this build already holds — the same data, proven bit-equal every 240
      -- frames by [JOINTSNAP-ORACLE]. See 'jointLookupFromSnap' for the full
      -- argument (including the honest AGE caveat). Never 'noJointLookup': that
      -- would rest-pose every attachment on the frame.
      !jlFb <- if wiJointLookupOk wi
                 then pure (wiJointLookup wi)
                 else do
                   jlS <- jointLookupFromSnap (wiNearbyAll wi) jsLids jsN jsMats
                   -- Printed on a BAIL only, paired with the WARN above. 'LiveNA' is
                   -- an EMPTY input frame (pre-login, sparse post-TP): there is
                   -- nothing to resolve, so there is nothing joint data could get
                   -- wrong, and a per-frame line there would bury the real event
                   -- under a login's worth of noise -- the same reasoning that keeps
                   -- LiveNA out of fbN.
                   case armRes of
                     LiveBail _ -> hPutStrLn stderr ("[JLKILL] f=" ++ show (wiFrameCount wi)
                       ++ " fallback resolve on a NO-BOXED-LOOKUP frame -- joint data"
                       ++ " sourced from the claimed ENGINE slot (jsN=" ++ show jsN
                       ++ " mats=" ++ (if jsMats == nullPtr then "NULL" else "ok")
                       ++ "); attachments are at most one publish old this frame"
                       ++ (if jsMats == nullPtr then " JLKILL-NO-SLOT" else ""))
                     _ -> pure ()
                   pure jlS
      (r, h) <- resolveTransformsP2 (rwP2State rw) (wiCurGen wi) (wiStructGen wi)
                  (fromIntegral (wiFrameCount wi)) (wiTerseMoved wi)
                  jlFb (wiNearbyAll wi) objAng
      t <- getMonotonicTimeNSec
      -- INC-4: 'resolveTransformsP2' is the ORACLE reference and the @=0@ fallback,
      -- so it keeps producing 'EntM' — four fields, matrix included. What ships is
      -- 'Ent', so the matrix is dropped HERE, at the one boundary where the Haskell
      -- resolve becomes a frame. The cost is one 3-tuple per resolved row on a lane
      -- that has just spent 28-38 ms in the resolve itself, and it is only ever
      -- taken on a bail (loud, counted in @fbN@) or under @OPENGIRL_RESOLVERELOC=0@.
      -- The HUD list is NOT narrowed: 'HudRender' pokes its matrix straight into
      -- @dcModelMatrix@ and that resolve has always been, and stays, Haskell's.
      pure ([ (so, wc, wr) | (so, _mm, wc, wr) <- r ], h, t)
  let !liveDrove = maybe False (const True) mLive
  -- WAIT/WORK/GC SPLIT (2026-07-26): open the cullSort GC bracket. Taken AFTER
  -- tResolve, so its own ~1us counter read bills to cullSort, not to resolve — the
  -- direction that cannot flatter the stage under measurement. On the LIVE arm the
  -- bracket was taken INSIDE the arm (tResolve is a point inside it), so these two
  -- reads are inert and the arm's own numbers are used below.
  (gcNs0, gcCnt0) <- gcSnapshot
  -- Inc-1 FIX (2026-07-11): read the worker-private findAvatarParent memo + gen-gate it
  -- (whole-map clear when the tagged gen /= wiCurGen), MIRRORING the render peParentCacheRef
  -- invalidation. 'parentCache0' is an immutable pure snapshot the palPre fold reads; the
  -- misses it collects are backfilled after the fold. curGen == wiCurGen (dispatch site
  -- OpenGirl.hs:5460), so this cache's invalidation window matches the render cache's exactly.
  (pcGen0, pcMap0) <- readIORef (rwParentCache rw)
  -- PHASE-2 rung-2a: gate on 'wiParentGen' (struct-gen when OPENGIRL_PARENT_GEN_KEY,
  -- else curGen) — the render chose it once and threads the SAME value here, so the
  -- worker cache invalidates in exact lockstep with the render 'peParentCacheRef'.
  let !parentGen0 = wiParentGen wi
      !parentCache0 = if pcGen0 == parentGen0 then pcMap0 else Map.empty
      -- PHASE-2 rung-2a: on a cache HIT, re-fetch the parent's CURRENT record from
      -- objRaw by its (identity-stable) lid. The struct-gen key memoizes the TOPOLOGY
      -- answer (which avatar is the parent — the expensive ≤64-deep walk) but a struct
      -- gen does NOT bump on a baked-texture re-bake (that bumps curGen only), so the
      -- CACHED record could carry stale soTextureIDs; the readyGroups texSig reads
      -- them, so it MUST see the fresh record. objRaw always holds the parent under a
      -- stable struct gen (a departure would have bumped it → cache cleared), so the
      -- av0 default is defensive only. Applied on the HIT path ONLY: under =0 (curGen
      -- key) the cache clears every frame ⇒ every lookup MISSES ⇒ the fresh direct
      -- walk runs and refreshAv is never invoked (byte-identical opt-out).
      refreshAv = fmap (\ !av0 -> Map.findWithDefault av0 (soLocalID av0) objRaw)
  -- Haskell frustum cull (no C++ globals). CULLSORT-INCR ①: the strict worker
  -- clone (identical verdicts; [CULL-ORACLE] below asserts it against the shared
  -- 'frustumCull' every 240 frames); =0 restores the shared call outright.
  let (cSx, cSy, cSz) = wiCamEng wi
      !cam            = (cSx, cSy, cSz)
      -- Nearest-first distance sort (matches the production cull-select+sort).
      -- B2: exact stable distance-bucket sort (O(n)) when OPENGIRL_CULLSORT_BUCKET
      -- (default), else the legacy O(n log n) 'sortOn'. Both produce the identical list.
      sortOnDist = sortOn (\(_, (wx, wy, wz), _) ->
                     let dx = wx - cSx; dy = wy - cSy; dz = wz - cSz
                     in dx*dx + dy*dy + dz*dz :: Float)
      -- CULLSORT-SPLIT engages iff MT is on AND the cull uses the strict clone (the MT
      -- lanes reuse 'cullChunk', which mirrors 'strictCullWorker') AND the pool has ≥1
      -- helper AND res is large enough that partition/merge overhead pays off. Else the
      -- byte-identical sequential path runs (small sets / =0 / no helper / legacy cull).
      -- INC-3: on the LIVE arm `res` does not exist, and nRes's role -- "how many
      -- rows the resolve produced" -- is filled by the ENGINE's emitted row count.
      -- Same meaning (both are the resolve's emit set, skips excluded on both
      -- sides), read from the arm rather than from a list length.
      !nResLen = case mLive of
                   Just lr -> rlNOut lr
                   Nothing -> length res
      -- Both Haskell cull arms are OFF when the engine resolve drove: their input
      -- is `res`. Gating here rather than at each use keeps the two ladders from
      -- ever being simultaneously live.
      !useCullMt = not liveDrove && cullSortMtEnabled && cullSortIncrEnabled
                   && cpN (rwConsumerPool rw) >= 1
                   && nResLen >= cullSortMtMin
      -- ── cullSort RELOCATION INC-2: the arm that makes the ENGINE order drive the
      -- frame, checked FIRST (design §3 INC-2). Requires 'cullSortIncrEnabled' for
      -- the same reason the MT arm does: the engine predicate reproduces the strict
      -- clone ('cullChunk'), so OPENGIRL_CULLSORT_INCR=0 must remain a real escape
      -- to the legacy shared 'frustumCull'. 'nResLen <= cullOrderMaxRows' is in the
      -- PREDICATE rather than the body because the cap is hard-correct (nearbyBufPtr
      -- is 65536 ⇒ res ⊆) — exceeding it means the ghost-growth object leak, which
      -- gets its own loud line below rather than a silent truncation.
      !useCullReloc = not liveDrove && cullRelocEnabled && relocAbiOk
                      && cullSortIncrEnabled
                      && nResLen >= cullSortMtMin
                      && nResLen <= cullOrderMaxRows
  -- Ghost-growth guard: armed but over the hard cap ⇒ LOUD, and the Haskell arm
  -- drives (never a truncated permutation).
  when (not liveDrove && cullRelocEnabled && relocAbiOk && nResLen > cullOrderMaxRows) $
    hPutStrLn stderr ("[CULLRELOC] WARN f=" ++ show (wiFrameCount wi)
      ++ " nRes=" ++ show nResLen ++ " > cap=" ++ show cullOrderMaxRows
      ++ " -- relocation arm SKIPPED this frame (ghost growth?); Haskell cullSort drives")
  -- Read the delta baseline ONCE (immutable snapshot, shared read-only across lanes).
  prevVisIdx0 <- readIORef (rwPrevVisIdx rw)
  -- The relocation attempt. 'Nothing' == the arm bailed (cap hit / out-of-range
  -- index from a skewed DLL) ⇒ fall THROUGH to the proven Haskell arms below,
  -- this frame, loudly. Fail toward the proven path, never toward a wrong frame.
  mReloc <-
    if not useCullReloc
      then pure Nothing
      else do
        r <- cullSortRelocArm buildSt (rwCullRowsBuf rw) (rwCullOrderBuf rw)
               (rwCullLidBuf rw) (rwRelocLidFb rw)
               (wiCamEng wi) (wiFocus wi) (wiWinW wi) (wiWinH wi) (wiLensShift wi) (wiMyAvLID wi)
               fullForce prevVisIdx0 res nResLen
        case r of
          Just _  -> pure ()
          Nothing -> do
            !fb <- atomicModifyIORef' (rwRelocFallback rw) (\c -> (c + 1, c + 1))
            hPutStrLn stderr ("[CULLRELOC] WARN f=" ++ show (wiFrameCount wi)
              ++ " nRes=" ++ show nResLen
              ++ " -- relocation arm FELL BACK to the Haskell cullSort this frame"
              ++ " (relocFallbackN=" ++ show fb ++ ")")
        pure r
  ( visible, visIndex, primCount, culledCount, forcedN, nVisRaw
   ,tSubTouch, tSubCull, tSubSort, tSubIndex, mMtSplit, mRelocSplit ) <-
   case mLive of
    -- ── INC-3 LIVE: the engine resolve already produced the whole stage. ──────
    -- The four sequential-arm sub-timestamps have no meaning here (as on the
    -- cullreloc arm, this arm's sub-attribution rides its 'RelocSplit'), so they
    -- are pinned and [CULLSORT-SPLIT] switches on 'mRelocSplit' -- the pinned
    -- values are never printed as if they were measurements.
    --
    -- 'forcedN' is 'relocForceElided' by construction, not by a flag: the rows
    -- were built NF in the readback bracket, so there is no force pass to run.
    Just lr -> do
      t <- getMonotonicTimeNSec
      pure ( rlVisible lr, rlVisIndex lr
           , rlNOut lr                     -- primCount (the engine's emit set)
           , rlNOut lr - rlNVis lr         -- culledCount
           , relocForceElided, rlNVis lr
           , t, t, t, t, Nothing, Just (rlSplit lr) )
    Nothing ->
     case mReloc of
      Just (rVis, rIdx, rPrim, rCull, rForced, rNVis, rSplit) -> do
        -- The engine order drove the frame. The four sequential-arm sub-timestamps
        -- have no meaning on this arm (its sub-attribution rides 'RelocSplit'), so
        -- they are pinned here and [CULLSORT-SPLIT] switches on 'mRelocSplit' — the
        -- pinned values are never printed as if they were measurements.
        t <- getMonotonicTimeNSec
        pure (rVis, rIdx, rPrim, rCull, rForced, rNVis, t, t, t, t, Nothing, Just rSplit)
      Nothing ->
       if useCullMt
        then do
          -- ── CULLSORT-SPLIT parallel stage (touch+cull+local-sort+force per lane,
          -- then serial k-way merge + index). The four monotonic sub-timestamps stay
          -- pinned to tCullSort here — they are a SEQUENTIAL-arm construct and there is
          -- no single clock on this thread that can bracket concurrent lanes. The MT
          -- arm's real sub-attribution rides the 'MtSplit' instead (per-lane brackets
          -- taken INSIDE each lane + the two serial barrier costs), and the
          -- [CULLSORT-SPLIT] print below switches on it, so the pinned timestamps are
          -- never printed as if they were measurements.
          -- S1 Unit-3: production ctx reads parentId from slim when armed; the
          -- [CULLSORT-MT-ORACLE] reference below keeps the boxed 'mkCullCtx' —
          -- its driftN=0 is the slim-vs-boxed cross-source proof on the MT arm.
          let !ctx = (if useSlim then mkCullCtxSlim slimSp else mkCullCtx)
                       (wiCamEng wi) (wiFocus wi) (wiWinW wi) (wiWinH wi) (wiLensShift wi) (wiMyAvLID wi) res
          (vis, vidx, pc, cc, fN, nvr, mtsp) <-
            cullSortParallel (rwConsumerPool rw) ctx cam fullForce prevVisIdx0 res
          t <- getMonotonicTimeNSec
          pure (vis, vidx, pc, cc, fN, nvr, t, t, t, t, Just mtsp, Nothing)
        else do
          -- ── SEQUENTIAL stage (=0 / small set / no helper): the pre-split path, with
          -- the [CULLSORT-SPLIT] sub-brackets intact for attribution.
          -- S1 Unit-3: the strict clone takes the slim spine (production source);
          -- 'frustumCull' (=0 legacy arm AND the [CULL-ORACLE] reference below)
          -- stays boxed — cross-source proof on the sequential arm.
          let cullFn = if cullSortIncrEnabled
                         then strictCullWorker (if useSlim then Just slimSp else Nothing)
                         else frustumCull
              (visibleRaw, pc, cc) =
                cullFn (wiCamEng wi) (wiFocus wi) (wiWinW wi) (wiWinH wi) (wiLensShift wi) (wiMyAvLID wi) res
          -- TOUCH (post-A/B refinement): the cull predicate demands every resolved
          -- entry's wc/wr; pre-forcing them re-bills that materialization to its own
          -- bracket. Adds one pointer-walk over res (~0.3ms), no new forcing.
          touchResolvedCenters res
          tT <- getMonotonicTimeNSec
          nvr <- evaluate (length visibleRaw)
          tC <- getMonotonicTimeNSec
          let !vis = if cullSortBucketEnabled
                       then bucketSortByDist cam visibleRaw
                       else sortOnDist visibleRaw
          _ <- evaluate (length vis)
          tS <- getMonotonicTimeNSec
          let !vidx = IntMap.fromList
                [ (fromIntegral (soLocalID so), e) | e@(so, _, _) <- vis ]
          tI <- getMonotonicTimeNSec
          -- ── force the culled + sorted list + index to NF (B1 incremental / =0 full).
          fN <- if forceIncrEnabled
            then do n <- if cullSortIncrEnabled && not fullForce
                           then forceResolvedTransformsDelta prevVisIdx0 vis
                           else do forceResolvedTransforms vis
                                   pure (-1)
                    forceVisIndexSpine vidx
                    pure n
            else do forceResolvedList vis
                    forceVisibleIndex vidx
                    pure (-1)
          -- [CULLSORT-ORACLE] (B2, sequential path): bucket sort == reference 'sortOn'.
          when (cullSortBucketEnabled && cullSortOracleEnabled && wiFrameCount wi `mod` 240 == 3) $ do
            let refLids  = map (\(so,_,_) -> soLocalID so) (sortOnDist visibleRaw)
                refLids' = if cullSortOracleNegCtlEnabled
                             then case refLids of (a:b:rest) -> b:a:rest; _ -> refLids
                             else refLids
                gotLids  = map (\(so,_,_) -> soLocalID so) vis
                mism = length (filter id (zipWith (/=) gotLids refLids'))
                         + abs (length gotLids - length refLids')
            hPutStrLn stderr ("[CULLSORT-ORACLE] f=" ++ show (wiFrameCount wi)
              ++ " n=" ++ show (length gotLids) ++ " mism=" ++ show mism
              ++ (if cullSortOracleNegCtlEnabled then " NEGCTL" else ""))
          -- [CULL-ORACLE] (CULLSORT-INCR ①, sequential path): strict clone == 'frustumCull'.
          when (cullSortIncrEnabled && cullOracleEnabled && wiFrameCount wi `mod` 240 == 3) $ do
            let (refVis, _, _) = frustumCull (wiCamEng wi) (wiFocus wi) (wiWinW wi) (wiWinH wi) (wiLensShift wi) (wiMyAvLID wi) res
                refLids0 = map (\(so,_,_) -> soLocalID so) refVis
                refLids  = if cullOracleNegCtlEnabled then drop 1 refLids0 else refLids0
                gotLids  = map (\(so,_,_) -> soLocalID so) visibleRaw
                driftN = length (filter id (zipWith (/=) gotLids refLids))
                           + abs (length gotLids - length refLids)
            hPutStrLn stderr ("[CULL-ORACLE] f=" ++ show (wiFrameCount wi)
              ++ " n=" ++ show (length gotLids) ++ " driftN=" ++ show driftN
              ++ (if cullOracleNegCtlEnabled then " NEGCTL" else ""))
          pure (vis, vidx, pc, cc, fN, nvr, tT, tC, tS, tI, Nothing, Nothing)
  -- INC-3: on the LIVE arm the stage ENDED inside the arm; taking a fresh
  -- timestamp here would bill the intervening binds to cullSort. Both boundaries
  -- come from the arm so 'bsResolveUs' and 'bsCullSortUs' bracket exactly the work
  -- each stage did.
  tCullSort <- case mLive of
                 Just lr -> pure (rlTCullSort lr)
                 Nothing -> getMonotonicTimeNSec
  -- Close the GC bracket (outside the stage clock, same reason as the open).
  (gcNs1, gcCnt1) <- gcSnapshot
  let !csGcNs = case mLive of { Just lr -> rlGcNs lr; Nothing -> gcNs1 - gcNs0 }
      !csGcN  = case mLive of { Just lr -> rlGcN  lr; Nothing -> gcCnt1 - gcCnt0 }
      -- The force sub-bracket, separable on BOTH arms now that the MT lanes carry
      -- their own brackets: MT = the slowest lane's force (lanes are concurrent, so
      -- max is this stage's share), sequential = its own contiguous bracket. This is
      -- the number that says whether cullSort is CULLING or materializing thunks the
      -- resolve deferred.
      -- INC-2: the RELOC arm carries its own force bracket. Without this case the
      -- four pinned timestamps would make 'tCullSort - tSubIndex' ~= 0, and
      -- bsCullSortForceUs would silently read 0 on the shipped arm — which would
      -- ALSO pre-satisfy INC-3's falsifier ("bsCullSortForceUs -> ~0, from 2.6-3.6")
      -- before INC-3 exists. A pinned timestamp must never reach a published field.
      !csForceNs = case mRelocSplit of
                     Just rs -> rsForceNs rs
                     Nothing -> case mMtSplit of
                       Just sp -> maximum (0 : map lsForceNs (mtLanes sp))
                       Nothing -> tCullSort - tSubIndex
  -- [CULLSORT-MT-ORACLE] (MT path AND — INC-2 — the RELOCATION path, mod-240):
  -- recompute the WHOLE cullSort stage SEQUENTIALLY (mkCullCtx→cullChunk over ALL
  -- res, then bucketSortByDist) and FULL-SET lid-sequence compare vs the published
  -- 'visible'. driftN MUST be 0 (byte-identical by construction). NEGCTL swaps the
  -- FIRST two entries of the PARALLEL merged output so driftN MUST be >0 (comparator
  -- liveness end-to-end). The reference recompute lands in bsReadyUs (billed outside
  -- the cullSort bracket), like the sort oracle.
  --
  -- ── INC-2 WIDENING (design §3: "zero new oracle code") ──
  -- The arm predicate gains '|| useCullReloc'. Nothing else changes, and that is
  -- the point: this oracle already recomputes the stage from 'cullChunk' +
  -- 'bucketSortByDist' and compares the FULL lid SEQUENCE against whatever the
  -- stage published, so it covers the engine's order verbatim. It is also why the
  -- Haskell MT machinery must NOT be deleted — cullChunk/bucketSortByDist ARE the
  -- reference. On the reloc arm the two live NEGCTLs are independent and both must
  -- fire: OPENGIRL_CULLRELOC_NEGCTL corrupts the ENGINE order before materialization
  -- (so the published frame is genuinely wrong), OPENGIRL_CULLSORT_MT_ORACLE_NEGCTL
  -- corrupts the comparator's copy.
  --
  -- COST (§5.5 discipline): a full 32-47 ms stage recompute at mod-240 amortizes to
  -- 0.13-0.20 ms/frame ≈ 0.2 % of the worker — under the 5 % bar, and billed outside
  -- the stage bracket, so it cannot flatter the number the A/B is reading.
  --
  -- ── INC-3: THIS ORACLE CANNOT RUN ON THE LIVE ARM, AND THAT IS NOT A GAP ──
  -- Its reference is @cullChunk@ over `res`, and on the live arm `res` is not
  -- built — that IS the increment. It is not "disabled": it is SUBSUMED by
  -- [RESOLVERELOC-SHADOW], which constructs the same boxed 'mkCullCtx' reference
  -- over the same full Haskell recompute and compares the same full lid SEQUENCE,
  -- plus the 20 transform floats per row that this oracle never checked. Strictly
  -- stronger, on phase 11 instead of 5. Both arms of the =0 lever still run this
  -- one, so the cross-arm comparison the A/B needs is intact.
  when (not liveDrove && (useCullMt || useCullReloc) && cullSortMtOracleEnabled
        && wiFrameCount wi `mod` 240 == 5) $ do
    let !refCtx  = mkCullCtx (wiCamEng wi) (wiFocus wi) (wiWinW wi) (wiWinH wi) (wiLensShift wi) (wiMyAvLID wi) res
        !refVis0 = cullChunk refCtx res
        !refSorted = bucketSortByDist cam refVis0
        refLids  = map (\(so,_,_) -> soLocalID so) refSorted
        -- NEGCTL: swap the FIRST two entries of the PARALLEL output so the compare
        -- MUST fire (proves the comparator is live end-to-end, not vacuously green).
        gotLids0 = map (\(so,_,_) -> soLocalID so) visible
        gotLids  = if cullSortMtOracleNegCtlEnabled
                     then case gotLids0 of (a:b:rest) -> b:a:rest; _ -> gotLids0
                     else gotLids0
        driftN = length (filter id (zipWith (/=) gotLids refLids))
                   + abs (length gotLids - length refLids)
    hPutStrLn stderr ("[CULLSORT-MT-ORACLE] f=" ++ show (wiFrameCount wi)
      ++ " arm=" ++ (if useCullReloc then "reloc" else "mt")
      ++ " n=" ++ show (length gotLids) ++ " lanes=" ++ show (cpN (rwConsumerPool rw) + 1)
      ++ " driftN=" ++ show driftN
      -- A nonzero driftN is a FAILING oracle, not a field. Tag it so it cannot be
      -- read past in a log skim (ASCII only — a non-ASCII byte on a cp1252 console
      -- throws out of the worker). This is a formatting change: the comparison
      -- above is INC-1's, unmodified.
      ++ (if driftN > 0 then " ORDER-MISMATCH" else "")
      ++ (if cullSortMtOracleNegCtlEnabled then " NEGCTL" else "")
      ++ (if cullRelocNegCtlEnabled then " RELOC-NEGCTL" else ""))
  -- ══ [JOINTSNAP-ORACLE] — RESOLVE RELOCATION INC-1's ENTIRE acceptance test ═══
  --
  -- INC-1 has NO perf claim (it costs the render thread 0.05-0.20 ms and buys
  -- zero); it exists to make the joint mats worker-consumable. So its acceptance is
  -- CORRECTNESS: the engine's copy must decompose to the SAME attachment transforms
  -- the boxed 'snapshotJointLookup' path produces. Anyone reporting an INC-1 win is
  -- measuring noise.
  --
  -- The compare: decompose every (avatar, joint) of the CLAIMED slot with
  -- snapshotJointLookup's own arithmetic and check it bit-for-bit against the
  -- 'wiJointLookup' handed to this build. EPS=0 both ways.
  --   driftN — a value that differs. MUST be 0. Nonzero with NEGCTL off => the copy
  --            is not the snapshot => revert.
  --   missN  — an (avatar, joint) present on exactly ONE side. 'packJointMats'
  --            (and so 'publishJointSnapshot') keeps only avatars with a KNOWN
  --            localId; 'snapshotJointLookup' keeps every live wmBuf. This oracle
  --            exists to catch exactly that filter divergence. Nonzero at settle
  --            => the candidate sets diverge => revert.
  --
  -- PLACEMENT: after tCullSort, so it bills to bsReadyUs and can never flatter the
  -- stage under measurement — the [CULLSORT-MT-ORACLE] rule, applied verbatim.
  -- COST: ~85 avatars x NJ 36 decodes once per 240 frames.
  --
  -- SLOT-SKEW SKIP: the worker takes the LATEST work item, and publish(f) precedes
  -- dispatch(f), so the claimed slot is normally the one wi's jointLookup was taken
  -- from. If the render thread got all the way to the NEXT publish in the
  -- microseconds between the worker reading rwIn and acquiring, the two are from
  -- different frames and a value compare would report drift that is not drift.
  -- Detect it (published slot /= claimed slot — publish can never re-select the
  -- last-published slot, so one intervening publish is always visible) and SKIP,
  -- printing driftN=-1 missN=-1 so a skipped sample can never be skim-read as a pass.
  --
  -- [JLKILL] SECOND SKIP CONDITION — 'wiJointSnapRefOk'. The reference is only a
  -- reference if the publish that pinned it actually built a lookup. Under
  -- [JLKILL] the render thread builds inside a window around this very phase
  -- ('jointSnapRefWindow'), so a publish outside it pins nothing and says so. A
  -- stale pin would be a lookup from the PREVIOUS 240-frame window, i.e. a
  -- whole-pose age difference reported as EPS=0 drift — the exact false-KILL this
  -- oracle's own header warns about, one window wider.
  when (jointSnapOracleEnabled && wiFrameCount wi `mod` 240 == jointSnapOraclePhase) $ do
    let jsp        = wiJointSnapPub wi
        !claimedIx = if jsTok == jointSnapTokNone then (-1) :: Int else fromIntegral jsTok
        !refOk     = wiJointSnapRefOk wi
        !paired    = jsMats /= nullPtr && claimedIx >= 0 && claimedIx == jspSlot jsp
                     && refOk
    (driftN, missN) <- if not paired then pure (-1 :: Int, -1 :: Int) else do
      snapLids <- peekArray jsN jsLids
      let !nj    = jointSnapNJ
          idxs   = zip [0 :: Int ..] attachmentJointIndices
          -- The reference is the lookup taken at the LAST PUBLISH, not this frame's.
          -- Under intent pacing they differ whenever the worker's build spans more
          -- than one frame; comparing against 'wiJointLookup' there would report a
          -- one-frame AGE difference as drift and trip a KILL rule on correct data.
          -- Both sides still come from ONE wmBuf read at ONE instant, which is
          -- exactly the question EPS=0 is asking. On an eager/publish frame this IS
          -- 'wiJointLookup'.
          jl     = wiJointSnapRef wi
          lidsI  = map fromIntegral snapLids :: [Int]
          !snapSet = IntSet.fromList lidsI
          !avByLid = IntMap.fromList [ (fromIntegral (soLocalID so), soFullID so)
                                     | so <- Map.elems (wiNearbyAll wi)
                                     , soPCode so == llPcodeAvatar ]
          -- One joint: decode the engine slot, look up the boxed reference, classify.
          cmpJoint uuid i (!dr, !ms, !neg) (j, gi) = do
            let !base = (i * nj + j) * 16
                ref   = jl uuid gi
            got <- decodeSnapJoint jsMats base False
            case (got, ref) of
              (Nothing, Nothing) -> pure (dr, ms, neg)          -- degenerate on both sides
              (Just _,  Nothing) -> pure (dr, ms + 1, neg)
              (Nothing, Just _)  -> pure (dr, ms + 1, neg)
              (Just g,  Just r)  -> do
                -- NEGCTL burns itself on the FIRST comparable pair, so it fires even
                -- if slot 0 / joint 0 happens to be degenerate.
                let !useNeg = jointSnapNegCtlEnabled && not neg
                mg <- if useNeg then decodeSnapJoint jsMats base True else pure (Just g)
                let !ok = maybe False (`trEqBits` r) mg
                pure (if ok then dr else dr + 1, ms, neg || useNeg)
          -- SNAPSHOT side: every packed slot. A lid with no nearby-avatar record
          -- cannot be reference-checked at all — that is a miss, not a pass.
          cmpAv acc (i, lid) = case IntMap.lookup lid avByLid of
            Nothing   -> let (dr, ms, neg) = acc in pure (dr, ms + nj, neg)
            Just uuid -> foldM (cmpJoint uuid i) acc idxs
      (d0, m0, _) <- foldM cmpAv (0 :: Int, 0 :: Int, False) (zip [0 :: Int ..] lidsI)
      -- REFERENCE side: a nearby avatar the snapshot's candidate filter dropped but
      -- which still has live joint data in wiJointLookup. The named filter divergence.
      let !m1 = length [ () | (lid, uuid) <- IntMap.toList avByLid
                            , not (IntSet.member lid snapSet)
                            , (_, gi) <- idxs
                            , Just _ <- [jl uuid gi] ]
      pure (d0, m0 + m1)
    hPutStrLn stderr ("[JOINTSNAP] f=" ++ show (wiFrameCount wi)
      ++ " n=" ++ show jsN
      ++ " pubMs=" ++ show (jspMs jsp)
      ++ " slot=" ++ show (jspSlot jsp)
      ++ " claimed=" ++ show claimedIx
      ++ " slotReuseN=" ++ show (jspReuseN jsp)
      -- INTENT PACING witnessed in the same line the mechanism is: intent=1 means
      -- THIS frame published; pacedSkipN is the running skip count, so the delta
      -- across two samples 240 frames apart IS the cadence the pacing bought.
      ++ " intent=" ++ show (jspIntent jsp)
      ++ " pacedSkipN=" ++ show (jspSkipN jsp)
      ++ " driftN=" ++ show driftN
      ++ " missN=" ++ show missN
      -- A nonzero driftN/missN is a FAILING oracle, not a field. Tag both so they
      -- cannot be read past in a log skim (ASCII only - a non-ASCII byte on a cp1252
      -- console throws out of the worker).
      ++ (if driftN > 0 then " SNAP-DRIFT" else "")
      ++ (if missN  > 0 then " CANDIDATE-DIVERGE" else "")
      -- Two skip CAUSES, never merged: SLOT-SKEW is a race the design accepts,
      -- NOREF-SKIP means [JLKILL]'s window failed to cover a publish and the
      -- oracle's coverage is genuinely degraded. They call for different actions.
      ++ (if not paired && refOk then " SLOT-SKEW-SKIP" else "")
      ++ (if not refOk then " JLKILL-NOREF-SKIP" else "")
      ++ (if jointSnapNegCtlEnabled then " NEGCTL" else ""))
  -- ══ [RESOLVERELOC-LIVE] — RESOLVE RELOCATION INC-3's WITNESS ════════════════
  --
  -- The [CULLRELOC-LIVE] format is the house pattern and this follows it: same
  -- mod-240 cadence, same frame as [CULLSORT-SPLIT] (==3) so stageMs and the
  -- sub-brackets describe ONE frame, and the print itself sited AFTER tCullSort so
  -- the ~one line per 4 s cannot inflate the number under measurement.
  --
  -- BILLING. Unlike a shadow, every bracket on this line is INSIDE a stage clock:
  --   marshalMs + resolveMs + hudMs   ARE the resolve stage (tAngVel -> tResolve)
  --   packMs + orderMs + readMs + matMs  ARE the cullSort stage (-> tCullSort)
  -- and each group should account for essentially all of its stage.
  --
  -- HOW TO READ THE HEADLINE NUMBERS:
  --   resolveMs  is `E`, the engine resolve, now on the LIVE path instead of a
  --              discarded copy. It REPLACES resolveTransformsP2's 28-38 ms.
  --   packMs     is what is LEFT of the cullreloc pack after INC-3 deleted the
  --              pass over `res`: the plane derivation and the entVec allocation.
  --              Its collapse from ~5.3 ms IS the pack-deletion measurement, and
  --              it is what retires the INC-5 pack-guard deviation.
  --   matMs      is the visIndex build + the visIndex SPINE walk. The per-row
  --              transform force is elided by construction on this arm (rows are
  --              built NF in the readback bracket), so forced=elided is not a flag
  --              reading -- there is no force body on this path at all.
  --   readMs     is the cost INC-4 deletes (peek + columnMajorToM44 per visible
  --              row). Design 3's HOLD RULE exists because of this term.
  --
  -- fbN IS THE FIRST FIELD TO READ. It is the cumulative count of frames on which
  -- the live arm armed and BAILED, so the Haskell resolve drove. Nonzero on a
  -- settled leg makes the leg a MIXTURE and its timings inadmissible -- printed
  -- here so that fact cannot be missed by a reader who did not grep for the WARN.
  case mLive of
    Just lr | wiFrameCount wi `mod` 240 == 3 -> do
      let msN n = fromIntegral (n `div` 1000) / 1000 :: Double
          rs    = rlSplit lr
      !fb    <- readIORef (rwResolveRelocFb rw)
      !lidFb <- readIORef (rwRelocLidFb rw)
      !i5Fb  <- readIORef (rwInc5MarshalFb rw)
      !rowHi <- readIORef (rwResolveRowHighWater rw)
      !rowcapBailN <- readIORef (rwResolveRowcapBail rw)
      hPutStrLn stderr ("[RESOLVERELOC-LIVE] f=" ++ show (wiFrameCount wi)
        ++ " nIn=" ++ show (rlNIn lr)        -- rows marshaled (== |nearbyFresh|)
        ++ " nOut=" ++ show (rlNOut lr)      -- rows the ENGINE emitted (the `res` analogue)
        ++ " nVis=" ++ show (rlNVis lr)
        ++ " rowCap=" ++ show resolveRowCap
        ++ " rowHi=" ++ show rowHi
        -- ---- resolve stage ----
        ++ " marshalMs=" ++ show (msN (rlMarshalNs lr))
        -- RIP-OUT #4: marshalMs SPLIT. isectMs = the nearbyRaw/nearbyFresh map
        -- builds; pokeMs = the row writes. mreuse names the arm (2 wholesale /
        -- 1 row-diff / 0 full / -1 legacy), poked = rows actually written.
        ++ " isectMs=" ++ show (msN (rlIsectNs lr))
        ++ " pokeMs=" ++ show (msN (rlMarshalNs lr - rlIsectNs lr))
        ++ " mreuse=" ++ show (rlMReuse lr)
        ++ " poked=" ++ show (rlMPoked lr)
        ++ " resolveMs=" ++ show (msN (rlEngResNs lr))   -- `E`, LIVE
        ++ " hudMs="     ++ show (msN (rlHudNs lr))      -- HUD stays Haskell
        ++ " resolveStageMs=" ++ show (fromIntegral ((rlTResolve lr - tAngVel) `div` 1000) / 1000 :: Double)
        -- ---- cullSort stage ----
        ++ " packMs="  ++ show (msN (rsPackNs rs))       -- the pack REMNANT
        ++ " orderMs=" ++ show (msN (rsEngNs  rs))       -- scene_cull_order_state
        ++ " readMs="  ++ show (msN (rsReadNs rs))       -- INC-4 deletes this
        ++ " matMs="   ++ show (msN (rsMatNs  rs))
        ++ " cullStageMs=" ++ show (fromIntegral ((tCullSort - rlTResolve lr) `div` 1000) / 1000 :: Double)
        -- ---- the number the gate is read against (design 3 PRIMARY: <= 22 ms) ----
        ++ " totalMs=" ++ show (fromIntegral ((tCullSort - tAngVel) `div` 1000) / 1000 :: Double)
        ++ " gen=" ++ show (rlGen lr)        -- proof the engine resolve RAN
        ++ " jsN=" ++ show jsN               -- avatars in the claimed joint slot
        ++ " forced=elided"
        ++ " fbN=" ++ show fb                -- >0 => this leg is a MIXTURE
        ++ " rowcapBailN=" ++ show rowcapBailN
        ++ " lidFbN=" ++ show lidFb          -- >0 => visIndex fell back to fromList
        -- INC-5: WHICH input-marshal lane this leg is running, and whether the
        -- fast one ever declined. i5=1 i5FbN=0 is the shipped steady state;
        -- i5=0 means the =0 opt-out is set (the A/B's other arm); i5FbN>0 means
        -- the key-set invariant the increment rests on is WRONG -- see
        -- 'rwInc5MarshalFb'. Printed next to fbN/lidFbN because all three are
        -- leg-admissibility fields and a reader should not have to grep for one.
        ++ " i5=" ++ (if inc5MarshalEnabled then "1" else "0")
        ++ " i5FbN=" ++ show i5Fb
        ++ " gcMs=" ++ show (msN csGcNs) ++ " gcN=" ++ show csGcN
        ++ (if fb    > 0 then " RESOLVERELOC-MIXTURE" else "")
        ++ (if rowcapBailN > 0 then " ROWCAP-FALLBACK" else "")
        ++ (if lidFb > 0 then " LIDIDX-FALLBACK" else "")
        ++ (if i5Fb  > 0 then " INC5-MARSHAL-FALLBACK" else ""))
    _ -> pure ()
  -- ══ [ENTSLIM] — RESOLVE RELOCATION INC-4's WITNESS ══════════════════════════
  --
  -- INC-4 deleted the per-visible-row model matrix from the shipped tuple. That is
  -- an ALLOCATION claim, and this is the line that carries it — measured, in the
  -- same process and the same regime, against the work it replaced.
  --
  -- HOW TO READ IT:
  --   slimB / n   what the shipped readback allocates per visible row NOW.
  --   negB  / n   what the DELETED readback allocated for the same row on the
  --               same frame: the @Storable OutXform@ peek (its @mm@ field is a
  --               @[Float]@ built by @mapM (peekByteOff ...) [0..15]@) plus
  --               'columnMajorToM44'. Re-run and discarded, purely to be measured.
  --   savedB      negB - slimB, and savedB x n is this frame's deletion in bytes.
  --
  -- n == -1 means the sample did not run this window (arm disarmed, or the live arm
  -- did not drive). Every field is -1 in that case, never 0.
  --
  -- WHY THE PAIRING RATHER THAN AN A/B: 'Ent' lost its M44 as a TYPE change. There
  -- is no lever that puts it back, so there is no leg to measure against, so the
  -- before-number would otherwise be an estimate read off GHC's Storable instance.
  -- Estimates of this exact class are what the 07-30 retraction ledger is full of.
  --
  -- The line sits AFTER tCullSort with its siblings, so it can never flatter the
  -- stage under measurement, and on phase 17 rather than 3 so it does not land on
  -- the same frame as [RESOLVERELOC-LIVE] or the shadow.
  case mLive of
    Just lr | rlSlimN lr >= 0 -> do
      let !n     = rlSlimN lr
          !slimB = rlSlimB lr
          !negB  = rlSlimNegB lr
          perRow :: Int64 -> Double
          perRow b = if n <= 0 then 0 else fromIntegral b / fromIntegral n
      hPutStrLn stderr ("[ENTSLIM] f=" ++ show (wiFrameCount wi)
        ++ " n=" ++ show n
        ++ " slimB=" ++ show slimB
        ++ " negB=" ++ show negB
        ++ " slimBPerRow=" ++ show (perRow slimB)
        ++ " negBPerRow="  ++ show (perRow negB)
        ++ " savedBPerRow=" ++ show (perRow (negB - slimB))
        ++ " savedBFrame=" ++ show (negB - slimB)
        -- A negative saving would mean the deleted path allocated LESS than the
        -- shipped one, i.e. the increment's whole premise is inverted. It has
        -- never been observed and it must not be readable past if it ever is.
        ++ (if negB - slimB <= 0 then " ENTSLIM-INVERTED" else ""))
    _ -> pure ()
  -- ══ [RESOLVERELOC-SHADOW] — the oracle, ROLES SWAPPED by INC-3 ══════════════
  --
  -- INC-2 shipped the Haskell arm and ran the engine in shadow. INC-3 SHIPS THE
  -- ENGINE and runs the HASKELL arm in shadow, so the comparator that decided the
  -- cutover keeps guarding it in production rather than being deleted at the
  -- moment it starts mattering. Full contract on 'resolveShadowSampleLive'.
  --
  -- PLACEMENT: here, after tCullSort, so it bills to bsReadyUs and can never
  -- flatter the stage under measurement -- the [CULLSORT-MT-ORACLE] rule applied
  -- verbatim. It samples ONLY on a live-armed frame: on a fallback frame the
  -- Haskell arm already drove and there are not two answers to compare.
  --
  -- COST DISCIPLINE: one full Haskell resolve + cull + sort per 240 frames -- i.e.
  -- the stage this increment deletes, paid once per ~4 s -- billed outside every
  -- stage bracket. That is the INC-2 shadow's profile exactly, with the arms
  -- swapped.
  case mLive of
    Just lr | resolveShadowEnabled
            , wiFrameCount wi `mod` 240 == resolveShadowPhase ->
      resolveShadowSampleLive (rwP2State rw) (rwShadowStats rw) wi objAng objRaw
        prevRaw jsLids jsN jsTok jsMats buildSt (rwResolveOutBuf rw) lr
    _ -> pure ()
  -- [CULLSORT-SPLIT] attribution print (mod-240). BOTH arms now print real numbers.
  -- Sequential: contiguous brackets off one clock. MT: per-lane brackets taken inside
  -- the lanes. The MT sub-brackets are the per-lane MAX, not the sum — lanes run
  -- concurrently and the barrier waits on the slowest, so max is this stage's share
  -- and the four maxima need not come from the same lane (they do not sum to
  -- stageMs; the residue is pool dispatch + lane wait). 'index=' is the only
  -- single-threaded number on the MT arm: merge + IntMap build at the barrier.
  -- laneMs / laneImbMs answer the lane-imbalance question directly (the
  -- "3.5k cheap statics then 18k expensive avatar rows across contiguous chunks"
  -- hypothesis), which no aggregate number can. gcMs/gcN say how much of the stage
  -- was a stop-the-world that landed IN it rather than work it did.
  when (wiFrameCount wi `mod` 240 == 3) $ do
    let msD a b = fromIntegral ((b - a) `div` 1000) / 1000 :: Double
        msN n   = fromIntegral (n `div` 1000) / 1000 :: Double
        maxOf f sp = maximum (0 : map f (mtLanes sp))
        minOf f sp = minimum (0 : map f (mtLanes sp))
        slashed f sp = drop 1 (concatMap (\l -> '/' : show (msN (f l))) (mtLanes sp))
    hPutStrLn stderr ("[CULLSORT-SPLIT] f=" ++ show (wiFrameCount wi)
      -- INC-3 adds a FOURTH arm value. It must be distinguishable from "reloc":
      -- both ride a 'RelocSplit', but on "resolvereloc" the pack pass is DELETED,
      -- so packMs means the plane derivation + entVec alloc rather than a pass over
      -- `res`, and nRes is the ENGINE's emit count rather than `length res`. A log
      -- corpus that spans the cutover must not be readable as one series.
      ++ " arm=" ++ (case (mLive, mRelocSplit, mMtSplit) of
                       (Just _, _, _) -> "resolvereloc"
                       (_, Just _, _) -> "reloc"
                       (_, _, Just _) -> "mt"
                       _              -> "seq")
      ++ " mt=" ++ show useCullMt
      ++ " nRes=" ++ show nResLen ++ " nVis=" ++ show nVisRaw
      ++ " stageMs=" ++ show (msD tResolve tCullSort)
      ++ (case mRelocSplit of
            -- RELOC arm: the four sequential sub-timestamps are PINNED on this arm
            -- (there is no touch/cull/sort to bracket — the engine did them), so
            -- print the relocation's OWN brackets instead. Never print a pinned
            -- timestamp as if it were a measurement (the 2026-07-26 truth-serum
            -- lesson that produced 'LaneSplit').
            Just rs ->
                 " pack="  ++ show (msN (rsPackNs rs))
              ++ " eng="   ++ show (msN (rsEngNs  rs))
              ++ " read="  ++ show (msN (rsReadNs rs))
              -- index=/force= keep the OTHER arms' field names on purpose: those two
              -- sub-stages are unchanged by the relocation, so an arm-vs-arm read of
              -- this log compares them directly. pack+eng+read is what replaced
              -- touch+cull+sort.
              ++ " index=" ++ show (msN (rsIdxNs   rs))
              ++ " force=" ++ show (msN (rsForceNs rs))
            Nothing -> case mMtSplit of
             Nothing ->
                 " touch=" ++ show (msD tResolve tSubTouch)
              ++ " cull="  ++ show (msD tSubTouch tSubCull)
              ++ " sort="  ++ show (msD tSubCull tSubSort)
              ++ " index=" ++ show (msD tSubSort tSubIndex)
              ++ " force=" ++ show (msD tSubIndex tCullSort)
             Just sp ->
                 " touch=" ++ show (msN (maxOf lsTouchNs sp))
              ++ " cull="  ++ show (msN (maxOf lsCullNs sp))
              ++ " sort="  ++ show (msN (maxOf lsSortNs sp))
              ++ " index=" ++ show (msN (mtMergeNs sp + mtIndexNs sp))
              ++ " force=" ++ show (msN (maxOf lsForceNs sp))
              ++ " (maxLane)"
              ++ " mergeMs=" ++ show (msN (mtMergeNs sp))
              ++ " laneMs=" ++ slashed lsTotalNs sp
              ++ " laneImbMs=" ++ show (msN (maxOf lsTotalNs sp - minOf lsTotalNs sp)))
      -- forcedN sentinels: -1 = full-force bundle, -2 = INC-3 elided the pass
      -- (spelled out rather than printed raw — a bare "forced=-2" in a log skim
      -- reads as a bug, and this number is INC-3's headline).
      ++ " forced=" ++ (if forcedN == relocForceElided
                          then "elided" else show forcedN)
      ++ " gcMs=" ++ show (msN csGcNs)
      ++ " gcN=" ++ show csGcN)
  -- ── [CULLRELOC-LIVE] — cullSort RELOCATION INC-2. The INC-1 [CULLRELOC-SHADOW]
  -- line is GONE (deleted with the shadow block it measured); this replaces it, and
  -- it prices the LIVE stage rather than a discarded parallel computation.
  --
  -- Same mod-240 cadence, deliberately on the SAME frame as [CULLSORT-SPLIT]
  -- (==3, not INC-1's ==7): the A/B needs stageMs and pack/eng/read/mat to describe
  -- ONE frame, otherwise the sub-brackets can never be checked against the total.
  --
  -- BILLING: unlike the shadow, every one of these four brackets is INSIDE the
  -- cullSort stage clock (tResolve → tCullSort) — they ARE the stage now, and
  -- pack+eng+read+mat should account for essentially all of stageMs. The print
  -- itself is outside the bracket (this site is post-tCullSort), so the ~one line
  -- per 4 s cannot inflate the number under measurement.
  --
  --   packMs — entVec alloc + plane derivation + the ONE fused pack pass over res
  --   engMs  — the scene_cull_order_rows call (cull + total-order sort, C++)
  --   readMs — order-index peek + entVec read + cons ⇒ the shipped `visible`
  --   matMs  — visIndex build + the force bracket == idxMs + forceMs
  --            INC-3 landed: the transform force pass is ELIDED (rows are NF by
  --            construction), so forceMs is now the visIndex SPINE walk alone and
  --            matMs collapses toward idxMs. 'force=elided|live' says which body
  --            ran, so a matMs read can never be mistaken for the wrong arm.
  --
  -- fbN is the CUMULATIVE fallback count: nonzero means some frames this leg were
  -- driven by the Haskell arm, so the leg's timings are a MIXTURE and the A/B must
  -- be discarded or re-run. It is printed here so that fact cannot be missed.
  --
  -- ── INC-3: SUPPRESSED on the LIVE arm, deliberately ──────────────────────
  -- The live arm rides a 'RelocSplit' too, so without this gate the line would
  -- print with INC-5 FIELD MEANINGS over INC-3 numbers: packMs would name a pass
  -- that no longer exists, deltaN/residentN would describe a residency lane the
  -- live arm does not use (the engine's own resolve fills resolvedCull), and a
  -- reader comparing legs across the cutover would silently compare two different
  -- quantities. [RESOLVERELOC-LIVE] above carries every one of these numbers with
  -- the meanings they actually have on that arm. One line per arm, never two.
  case (if liveDrove then Nothing else mRelocSplit) of
    Just rs | wiFrameCount wi `mod` 240 == 3 -> do
      let msN n = fromIntegral (n `div` 1000) / 1000 :: Double
      !fb <- readIORef (rwRelocFallback rw)
      -- INC-5 fields. 'residentN' is read from the ENGINE (the CullState's own row
      -- vector size), not inferred Haskell-side, so a residency failure shows up as
      -- residentN=0 rather than as a plausible-looking number.
      -- INC-4: read the state THIS BUILD filled, not 'rwCullState' unconditionally.
      -- With the ping-pong live the worker alternates halves, so the fixed read
      -- would report the OTHER half's row count on roughly every second sample —
      -- a telemetry field that silently becomes a coin flip is worse than absent.
      !residentN <- if buildSt == nullPtr then pure 0
                                          else cullStateResident buildSt
      !lidFb <- readIORef (rwRelocLidFb rw)
      hPutStrLn stderr ("[CULLRELOC-LIVE] f=" ++ show (wiFrameCount wi)
        ++ " nRes=" ++ show nResLen
        ++ " nVis=" ++ show nVisRaw
        -- INC-5. residentN = rows the ENGINE currently holds (grows monotonically
        -- to the session's high-water nRes; residentN < nRes would mean the resident
        -- lane is NOT driving). deltaN = rows this frame's pack actually wrote.
        --
        -- deltaN == nRes IS THE HONEST STEADY-STATE READING, not a placeholder and
        -- not a bug: 'res' is ~84 % avatar-subtree rows rebuilt from scratch every
        -- frame (they ARE the delta), and the ~16 % carried statics have no
        -- slot-stable row index to update incrementally into. The full arithmetic —
        -- and why a partial rewrite tops out at ~0.6 ms of a 4.3-5.0 ms marshal —
        -- is in the INC-5 header block on 'cullSortRelocArm'. The field exists so
        -- the day a slot-stable index lands, this line prices it immediately.
        ++ " residentN=" ++ show residentN
        ++ " deltaN=" ++ show nResLen
        ++ " packMs=" ++ show (msN (rsPackNs rs))
        ++ " engMs="  ++ show (msN (rsEngNs  rs))
        ++ " readMs=" ++ show (msN (rsReadNs rs))
        ++ " matMs="  ++ show (msN (rsMatNs  rs))
        -- INC-3 ADDS these three; nothing above is renamed, so the ABAB's existing
        -- reads of packMs/engMs/readMs/matMs/stageMs stay valid across the
        -- increment boundary and matMs's DROP is decomposable in the same line.
        -- matMs == idxMs + forceMs by construction ('rsMatNs'), so the sum is
        -- checkable rather than asserted.
        ++ " idxMs="   ++ show (msN (rsIdxNs   rs))
        ++ " forceMs=" ++ show (msN (rsForceNs rs))
        ++ " force=" ++ (if cullRelocForceEnabled then "live" else "elided")
        -- INC-5: which visIndex builder ran. 'lidasc' = the engine's lid-ascending
        -- emit + fromDistinctAscList (the increment's PRIMARY claim, judged on
        -- idxMs); 'fromlist' = the pre-INC-5 build. An idxMs read is meaningless
        -- without this, exactly as matMs was meaningless without force=.
        ++ " idx=" ++ (if cullRelocLidIdxEnabled then "lidasc" else "fromlist")
        -- Cumulative frames where the lid emit failed its ascending/size gate and
        -- visIndex fell back to fromList. A CORRECTNESS fallback (the frame stays
        -- byte-identical), so it is separate from fbN — but any nonzero makes the
        -- leg's idxMs a MIXTURE and the A/B inadmissible.
        ++ " lidFbN=" ++ show lidFb
        ++ " stageMs=" ++ show (fromIntegral ((tCullSort - tResolve) `div` 1000) / 1000 :: Double)
        ++ " fbN=" ++ show fb
        ++ (if cullRelocNegCtlEnabled then " NEGCTL" else ""))
    _ -> pure ()
  -- ── [CULLRELOC-IDX-ORACLE] — INC-5's visIndex-builder oracle (mod-240, ON).
  --
  -- INC-5 changed HOW @visIndex@ is built (engine lid-ascending emit +
  -- 'IntMap.fromDistinctAscList') without changing WHAT it contains. The existing
  -- [CULLSORT-MT-ORACLE] does NOT cover that: it compares the shipped @visible@
  -- SEQUENCE and never looks at the index. A malformed index from a broken
  -- ascending precondition would answer lookups wrongly for seven render-side
  -- consumers and every existing oracle would stay green — the worst shape a
  -- silent bug can have. So this increment brings its own.
  --
  -- THE REFERENCE IS THE CODE INC-5 REPLACED: 'IntMap.fromList' over the shipped
  -- @visible@, i.e. the pre-INC-5 build, verbatim. Compared on (a) key set and
  -- (b) POINTER IDENTITY of every entry — not field equality, because the whole
  -- claim is that the same heap tuples land under the same keys.
  --
  -- COST: one full fromList at mod-240 == 0.023 ms/frame amortized (~0.03 % of the
  -- worker), and it is sited AFTER tCullSort so it bills to bsReadyUs and can
  -- never flatter the idxMs it audits. Frame 11, not 3/5/7: those are taken by
  -- [CULLSORT-SPLIT]/[CULLRELOC-LIVE], [CULLSORT-MT-ORACLE] and
  -- [CULLRELOC-NF-ORACLE] respectively, and stacking heavy references on one frame
  -- manufactures a hitch none of them causes alone.
  --
  -- NEGCTL (OPENGIRL_CULLRELOC_IDX_NEGCTL=1) deletes one key from the COMPARATOR'S
  -- COPY of the shipped index, so mism MUST be > 0. It corrupts the comparator, not
  -- the frame — the [CULLSORT-MT-ORACLE] construction, for the same reason.
  case mRelocSplit of
    Just _ | cullRelocIdxOracleEnabled && wiFrameCount wi `mod` 240 == 11 -> do
      let !refIdx = IntMap.fromList
            [ (fromIntegral (soLocalID so), e) | e@(so, _, _) <- visible ]
          gotIdx0 = visIndex
          gotIdx  = if cullRelocIdxOracleNegCtlEnabled
                      then case IntMap.lookupMin gotIdx0 of
                             Just (k, _) -> IntMap.delete k gotIdx0
                             Nothing     -> gotIdx0
                      else gotIdx0
          -- Key-set difference in BOTH directions + a per-key pointer-identity
          -- check on the intersection. Summed into one number so a green line is
          -- one token to grep, and any nonzero is a failing oracle.
          !missing = IntMap.size (IntMap.difference refIdx gotIdx)
          !extra   = IntMap.size (IntMap.difference gotIdx refIdx)
          !ptrMism = length
            [ () | (k, re) <- IntMap.toList refIdx
                 , Just ge <- [IntMap.lookup k gotIdx]
                 , not (ptrEqEntry re ge) ]
          !mism = missing + extra + ptrMism
      hPutStrLn stderr ("[CULLRELOC-IDX-ORACLE] f=" ++ show (wiFrameCount wi)
        ++ " nVis=" ++ show nVisRaw
        ++ " idxN=" ++ show (IntMap.size gotIdx0)
        ++ " mism=" ++ show mism
        ++ " missing=" ++ show missing ++ " extra=" ++ show extra
        ++ " ptrMism=" ++ show ptrMism
        ++ " idx=" ++ (if cullRelocLidIdxEnabled then "lidasc" else "fromlist")
        ++ (if mism > 0 then " INDEX-MISMATCH" else "")
        ++ (if cullRelocIdxOracleNegCtlEnabled then " NEGCTL" else ""))
    _ -> pure ()
  -- ── [CULLRELOC-NF-ORACLE] — INC-3's strictness detector (mod-240, default-ON).
  --
  -- INC-3 deletes work on the strength of a CONSTRUCTION argument ("every row is
  -- already NF"), and the banked-honest position (see [DBUF-FORCE] below) is that
  -- GHC cannot cheaply report a leftover thunk — leaving the AV-crash class as the
  -- detector, which is a terrible one: it is delayed, probabilistic, and shaped like
  -- a use-after-free rather than a wrong pixel.
  --
  -- It CAN be detected, indirectly: entering a thunk allocates (the update frame +
  -- the boxed result), and re-walking an NF value does not. So run exactly the pass
  -- INC-3 elided, bracketed by the thread's allocation counter, and publish the
  -- bytes. This measures the elided pass's RESIDUAL WORK directly:
  --
  --   allocB/row at the floor (loop overhead only, flat in nVis) ⇒ claim holds
  --   allocB/row jumping by hundreds of bytes                    ⇒ a class still
  --     carries thunks; name it, narrow the elision, or revert.
  --
  -- Placement, per design §5.5 and the same rules as [CULLSORT-MT-ORACLE]: sited
  -- AFTER tCullSort so it bills to bsReadyUs and can never flatter the stage it
  -- audits; mod-240 so a ~3 ms pass amortizes to ~0.012 ms/frame; NEGCTL-armed so a
  -- low reading is never vacuous. Forcing is idempotent and always safe, so on the
  -- (claim-false) branch this oracle repairs the frame it indicts rather than
  -- corrupting it.
  --
  -- Frame 7, NOT 5: [CULLSORT-MT-ORACLE] above already recomputes the whole stage on
  -- mod-240==5. Landing both on one frame would stack two heavy references into a
  -- single bsReadyUs and manufacture a hitch that neither causes alone.
  when (useCullReloc && cullRelocNfOracleEnabled && wiFrameCount wi `mod` 240 == 7) $ do
    -- NEGCTL: probe deliberately-LAZY clones instead of the real rows, so the
    -- detector MUST fire. '+ 0' on a Float is NOT algebraically removable (-0.0 and
    -- NaN), so GHC cannot fold these away and each row really does carry thunks.
    let negRows = [ (nfSo, (nfX + 0, nfY + 0, nfZ + 0), nfR + 0)
                  | (nfSo, (nfX, nfY, nfZ), nfR) <- visible ]
        probe   = if cullRelocNfNegCtlEnabled then negRows else visible
    a0 <- getAllocationCounter
    forceResolvedTransforms probe
    a1 <- getAllocationCounter
    -- The counter counts DOWN (it is the allocation-limit budget), so bytes
    -- allocated by the bracketed pass = a0 - a1.
    let !allocB  = a0 - a1
        !bPerRow = if nVisRaw > 0
                     then fromIntegral allocB / fromIntegral nVisRaw :: Double
                     else 0
    hPutStrLn stderr ("[CULLRELOC-NF-ORACLE] f=" ++ show (wiFrameCount wi)
      ++ " nVis=" ++ show nVisRaw
      ++ " allocB=" ++ show allocB
      ++ " bPerRow=" ++ show (fromIntegral (round (bPerRow * 100) :: Int) / 100 :: Double)
      ++ " force=" ++ (if cullRelocForceEnabled then "live" else "elided")
      ++ (if cullRelocNfNegCtlEnabled then " NF-NEGCTL" else ""))
  -- S3 increment: Phase-A readiness grouping, moved off the render thread. Byte-identical
  -- legacy semantics: each visible mesh part folds into its avatar root; we accumulate
  -- parts, the part-LID set, the mesh-hash XOR, and the count. The per-frame dirty flag is
  -- NOT computed here (frame-fresh, derived render-side). Mirrors DrawLoopBody's
  -- groupedList/mergeRG/finalSig exactly.
  let hashU64 u = fromIntegral (uuidToMeshHash u) :: Word64
      -- Rung 1d (2026-07-11): share the worker-owned parent memo ('parentCache0') with this
      -- walk — the palPre fold below already reads it; this walk used an un-memoized
      -- 'findAvatarParent objRaw' per mesh part (:428 pre-1d). HIT reuses the gen-gated
      -- cached parent; MISS walks once and records it in 'rgInsRev' for the post-fold
      -- backfill. BYTE-IDENTICAL BY CONSTRUCTION: the gen-gate (pcGen0 == wiCurGen) only
      -- serves the cache when NO object replace happened this gen — every sgReplace bumps
      -- structGen (== the gen key; report §3 3d) — so the cached parent record is
      -- field-identical to a fresh 'findAvatarParent objRaw so' (the SAME within-gen
      -- record-stability invariant the palPre fold relies on, below). 'foldr' + prepend
      -- preserves 'visible' order, so readyAccList — hence Map.fromListWith's ps++ps0 part
      -- order — is unchanged. With Inc-1 HELD (wiPalPrepOn=False) the cache is otherwise
      -- never written; the backfill below warms it regardless (worker-owned state, usable
      -- by any worker-side walk).
      rgStep (so, _, _) (!acc, !ins)
        | Just mid <- soMeshID so =
            let lid = soLocalID so
                (!mpav, !ins') = case Map.lookup lid parentCache0 of
                                   Just m  -> (refreshAv m, ins)  -- rung-2a: fresh record for texSig (soTextureIDs)
                                   Nothing -> let !m = findAvatarParent objRaw so
                                              in (m, (lid, m) : ins)
            in case mpav of
                 Just av -> ( ( soLocalID av
                              , (av, [(so, mid)]
                                   , IntSet.singleton (fromIntegral lid)
                                   , hashU64 mid, 1 :: Int) )
                              : acc, ins' )
                 Nothing -> (acc, ins')
        | otherwise = (acc, ins)
      -- [READY-PIPE-CLOSURE] (item 88): the readiness POPULATION. Under the avatar
      -- closure the render thread groups every object of this bundle's objRaw
      -- (DrawLoopBody 'readinessObjects'), so the worker groups the same set. The
      -- two placeholder Ent fields are never read by the grouping (rgStep and the
      -- detect read only the record). Off: the visible set, as before.
      -- r2 (2026-12-20): the choice is 'readinessPopulation' (AvatarClosure; selftest
      -- readyclosure-selftest holds it to the render side's 'readinessObjects').
      readyPop :: [Ent]
      readyPopIdx :: IntMap Ent
      ~(readyPop, readyPopIdx) =
        readinessPopulation readyPipeClosureEnabled (\so -> (so, (0, 0, 0), 0)) objRaw visible visIndex
      (readyAccList, rgInsRev) = foldr rgStep ([], []) readyPop
      -- Map.fromListWith calls (f new old); take the root from the OLD acc (all parts of
      -- a root share the same root anyway). '++' matches render order; XOR/union/(+) are
      -- order-independent so part order never affects the sig or the verdict.
      mergeReadyAcc (_, ps, ls, m, c) (av0, ps0, ls0, m0, c0) =
        (av0, ps ++ ps0, IntSet.union ls ls0, m `xor` m0, c + c0)
      -- READY-INCR (2026-07-13): the legacy refold is now a LAZY binding — the arm
      -- selection below either forces it ($! — the exact pre-incr forcing point,
      -- byte-identical under =0 / gate-miss) or skips it entirely (incremental arm;
      -- it still serves as the [READY-INCR-ORACLE] reference on oracle frames).
      legacyReadyGroups = Map.map
        (\(av, ps, ls, meshXor, c) ->
           let texSig = foldr (\u a -> hashU64 u `xor` a) 0 (soTextureIDs av)
               sig    = (meshXor `xor` (texSig * 0xC2B2AE3D27D4EB4F))
                          `xor` (fromIntegral c * 0x9E3779B97F4A7C15)
           in ReadyGroupPre av ps ls sig c)
        (Map.fromListWith mergeReadyAcc readyAccList)
  -- ── READY-INCR arm selection (billed to bsReadyUs, like the refold it replaces).
  -- 'readyInsRev' replaces 'rgInsRev' at the single-threaded cache merge below:
  -- the incremental arm only walks ENTERED/CHANGED parts, so its miss list is the
  -- subset the refold would have re-discovered — identical values (same
  -- 'findAvatarParent objRaw'), the cache just warms by need instead of by scan.
  -- [READYLANE] (L2-R1 2026-08-06): the barrier's per-lane attribution. See the
  -- 'laneAccumRef' block comment for WHY this instrument had to exist before any
  -- relocation could be aimed. 'laModeRef' carries (mode, editN) out of the arm
  -- branches; the three lane refs are written by the jobs themselves.
  laModeRef <- newIORef (0 :: Int, -1 :: Int)
  -- L2-R5: the grouping stage's OWN split, on the same (-1) = NOT RECORDED rail
  -- the lane timers use. Only the INCREMENTAL arm stamps these (the refold and
  -- the =0 arm have no detect pass at all), so they carry their own denominator
  -- `grpSplitN` rather than averaging refold bundles in as free ones.
  laGrpDetRef <- newIORef (-1 :: Int64)
  laGrpAppRef <- newIORef (-1 :: Int64)
  !tGrpA <- getMonotonicTimeNSec
  (readyGroups, readyInsRev, mRisNext) <-
    if not workerReadyIncrEnabled
      then do g <- evaluate legacyReadyGroups          -- =0: the pre-incr path, byte-identical
              writeIORef laModeRef (2, -1)             -- 2 = READY-INCR disarmed (=0 arm)
              pure (g, rgInsRev, Nothing)
      else do
        ris0 <- readIORef (rwReadyIncr rw)
        let !gateOk = not fullForce                    -- mod-N backstop re-establishes the base
                   && risStructGen ris0 == wiStructGen wi
                   && risParentGen ris0 == parentGen0
        if gateOk
          then do
            -- ── L2-R5 grp SPLIT. `readyIncrApply` is ONE lazy pipeline that
            -- `evaluate pubI` forces end-to-end, so an inner bracket would
            -- attribute ~0 to the detect and read "detection is free" — R4's
            -- lazy-bracket rule, applied to the stage R4 handed over unexamined.
            -- The split is taken at the SEMANTIC seam (① detect vs ②–⑤ apply)
            -- and the detect verdict is forced HERE. `nDet` is EXACTLY `editN`
            -- (the same three lengths), so this forcing point adds no work the
            -- pipeline was not already going to pay.
            !tDetA <- getMonotonicTimeNSec
            let det = readyIncrDetect readyPopIdx ris0
                (entL, chgL, lftL) = det
            !nDet <- evaluate (length entL + length chgL + length lftL)
            !tDetB <- getMonotonicTimeNSec
            let (pubI, gsI, pidxI, insRevI, editN) =
                  readyIncrApplyFrom objRaw parentCache0 ris0 det
            g <- evaluate pubI
            !tDetC <- getMonotonicTimeNSec
            writeIORef laGrpDetRef $! fromIntegral ((tDetB - tDetA) `div` 1000)
            writeIORef laGrpAppRef $! fromIntegral ((tDetC - tDetB) `div` 1000)
            _ <- evaluate nDet
            -- ── [L2R5-DETECT-ORACLE]. PERIOD 241, COPRIME TO 240 ON PURPOSE.
            -- R4's rule: a 1-in-N comparator that shares a period with a 1-in-N
            -- sampler is measured by that sampler on every single firing. Every
            -- other periodic instrument on this thread ([DBUF-BUILD]'s phase-239
            -- draw, the mod-240 skip window, [READY-INCR-ORACLE] at ==7,
            -- [CULLSORT-MT-ORACLE] at ==5, [CULLRELOC-NF-ORACLE] at ==7) is
            -- mod-240. A coprime period cannot lock to any of them, so this
            -- comparator walks all 240 phases instead of camping on one.
            -- It runs on BOTH arms (ref and got are both computed regardless of
            -- which is live) so its cost is symmetric and cannot flatter either
            -- side of an A/B.
            when (readyDetectOracleEnabled && wiFrameCount wi `mod` 241 == 0) $ do
              let (rE, rC, rL) = readyIncrDetectLookup readyPopIdx ris0
                  (gE, gC, gL0) = readyIncrDetectMerge readyPopIdx ris0
                  -- NEGCTL APPENDS (never drops): at settle the real lists are
                  -- near-empty and a drop-based NEGCTL would prove nothing.
                  gL = if readyDetectNegCtlEnabled then (-1) : gL0 else gL0
                  eqPairs as bs =
                    length as == length bs
                    && and [ la == lb && ptrEqSO sa sb
                           | ((la, sa), (lb, sb)) <- zip as bs ]
                  mism = (if eqPairs rE gE then 0 else 1 :: Int)
                       + (if eqPairs rC gC then 0 else 1)
                       + (if rL == gL then 0 else 1)
              hPutStrLn stderr ("[L2R5-DETECT-ORACLE] f=" ++ show (wiFrameCount wi)
                ++ " mism=" ++ show mism
                ++ " arm=" ++ (if readyDetectMergeEnabled then "merge" else "lookup")
                -- INPUT size: what the two implementations agreed about. The
                -- emitted lists are small at settle; the CLAIM they encode
                -- covers every key in both maps, and these say how many.
                ++ " nVis=" ++ show (IntMap.size readyPopIdx)
                ++ " nPrev=" ++ show (IntMap.size (risPrevVis ris0))
                ++ " nE=" ++ show (length rE)
                ++ " nC=" ++ show (length rC)
                ++ " nL=" ++ show (length rL)
                ++ (if readyDetectNegCtlEnabled then " NEGCTL" else ""))
            writeIORef laModeRef . (,) 1 $! editN     -- 1 = incremental arm engaged
            -- [READY-INCR-ORACLE] (mod-240==7): legacy refold reference. REPOINTED
            -- 2026-07-13 (the 32/32 gate-fail diagnosis — see the flag doc): driftN
            -- now asserts CONSUMED-FIELD content identity — the fields DrawLoopBody's
            -- readiness lane actually reads from these groups (group rgpSig/rgpCount/
            -- rgpPartLids; root soLocalID/soFullID/soTextureIDs = rootLID/rootUUID/
            -- baked-tex resolution 'resolveBakedTexFromAvatar'; per part the meshID
            -- ['peekMesh' key] + the PART record's soTextureIDs ['partTexturesReady'])
            -- — with a PTR-EQ FAST PATH per record (heap identity is SUFFICIENT, no
            -- longer NECESSARY; rule-6: equivalence must test consumed behavior, not
            -- heap identity). No floats are consumed (UUID/Word64/Int/IntSet only), so
            -- the rule-9 bit-exact float comparators ('Viewer.OracleCompare') are not
            -- required here. The old ptr-strict verdict is kept visible as ptrOnlyN
            -- (content-equal-but-ptr-different groups — the artifact class the
            -- pre-repoint comparator conflated with drift); keyDrift/contentDrift
            -- decompose driftN. [READY-INCR-DIFF] (cap 10/window) dumps per-conjunct
            -- verdicts for every group failing EITHER compare, naming which record
            -- class (root vs parts) breaks ptr identity and whether any CONSUMED
            -- field actually differs. driftN MUST be 0; NEGCTL drops the incr arm's
            -- first key from the COMPARE ⇒ driftN MUST be >0 (comparator liveness).
            when (workerReadyIncrOracleEnabled && wiFrameCount wi `mod` 240 == 7) $ do
              let ref = legacyReadyGroups
                  yn b = if b then "Y" else "N"
                  partsIM xs = IntMap.fromList
                    [ (fromIntegral (soLocalID so), (so, mid)) | (so, mid) <- xs ]
                  -- ptr-strict part stats (the pre-repoint comparator, kept for the
                  -- discriminator): (all-eq, nPtrEq, nParts).
                  partsPtrStats as bs =
                    let pa = partsIM as; pb = partsIM bs
                        oks = [ case IntMap.lookup k pb of
                                  Just (sb, mb) -> ptrEqSO sa sb && ma == mb
                                  Nothing       -> False
                              | (k, (sa, ma)) <- IntMap.toList pa ]
                    in ( IntMap.size pa == IntMap.size pb && and oks
                       , length (filter id oks)
                       , IntMap.size pa )
                  -- consumed-field part compare: same lid keyset; per lid same meshID
                  -- + same PART soTextureIDs (ptr-eq fast path skips the list walk).
                  partsContentEq as bs =
                    let pa = partsIM as; pb = partsIM bs
                    in IntMap.size pa == IntMap.size pb
                       && and [ case IntMap.lookup k pb of
                                  Just (sb, mb) ->
                                    ma == mb
                                    && (ptrEqSO sa sb
                                        || soTextureIDs sa == soTextureIDs sb)
                                  Nothing -> False
                              | (k, (sa, ma)) <- IntMap.toList pa ]
                  -- consumed-field root compare (ptr-eq fast path).
                  rootContentEq ra rb =
                    ptrEqSO ra rb
                    || (soLocalID ra == soLocalID rb
                        && soFullID ra == soFullID rb
                        && soTextureIDs ra == soTextureIDs rb)
                  -- pre-repoint ptr-strict group verdict (discriminator only).
                  grpPtrEq rgp gg = rgpSig gg == rgpSig rgp
                              && rgpCount gg == rgpCount rgp
                              && rgpPartLids gg == rgpPartLids rgp
                              && ptrEqSO (rgpRoot gg) (rgpRoot rgp)
                              && (case partsPtrStats (rgpParts gg) (rgpParts rgp) of
                                    (allEq, _, _) -> allEq)
                  -- THE oracle verdict: consumed-field content identity.
                  grpContentEq rgp gg = rgpSig gg == rgpSig rgp
                              && rgpCount gg == rgpCount rgp
                              && rgpPartLids gg == rgpPartLids rgp
                              && rootContentEq (rgpRoot gg) (rgpRoot rgp)
                              && partsContentEq (rgpParts gg) (rgpParts rgp)
                  gotKeys0 = Map.keys g
                  gotKeys  = if workerReadyIncrNegCtlEnabled then drop 1 gotKeys0 else gotKeys0
                  keyDrift = length (filter id (zipWith (/=) gotKeys (Map.keys ref)))
                               + abs (length gotKeys - length (Map.keys ref))
                  rows = [ (k, rgp, Map.lookup k g) | (k, rgp) <- Map.toList ref ]
                  contentDrift = length
                    [ () | (_, rgp, mg) <- rows
                         , maybe True (not . grpContentEq rgp) mg ]
                  ptrOnlyN = length
                    [ () | (_, rgp, Just gg) <- rows
                         , grpContentEq rgp gg, not (grpPtrEq rgp gg) ]
                  driftN = keyDrift + contentDrift
              hPutStrLn stderr ("[READY-INCR-ORACLE] f=" ++ show (wiFrameCount wi)
                ++ " groups=" ++ show (Map.size g)
                ++ " editN=" ++ show editN
                ++ " ins=" ++ show (length insRevI)
                ++ " driftN=" ++ show driftN
                ++ " keyDrift=" ++ show keyDrift
                ++ " contentDrift=" ++ show contentDrift
                ++ " ptrOnlyN=" ++ show ptrOnlyN
                ++ (if workerReadyIncrNegCtlEnabled then " NEGCTL" else ""))
              -- [READY-INCR-DIFF] per-group discriminator (cap 10/window): one line
              -- per group failing EITHER compare. contentEq=N ⇒ REAL divergence in a
              -- consumed field (class-(a) evidence: sig/cnt/lids/rootC/partsC name
              -- it); contentEq=Y with rootPtrEq=N or partsPtrEq<n ⇒ heap-identity
              -- artifact only (class-(b) evidence, counted in ptrOnlyN).
              mapM_ (\(k, rgp, gg) ->
                       let (_, pPtrN, pN) = partsPtrStats (rgpParts gg) (rgpParts rgp)
                       in hPutStrLn stderr ("[READY-INCR-DIFF] f=" ++ show (wiFrameCount wi)
                            ++ " lid=" ++ show k
                            ++ " rootPtrEq=" ++ yn (ptrEqSO (rgpRoot gg) (rgpRoot rgp))
                            ++ " partsPtrEq=" ++ show pPtrN ++ "/" ++ show pN
                            ++ " sigEq=" ++ yn (rgpSig gg == rgpSig rgp)
                            ++ " cntEq=" ++ yn (rgpCount gg == rgpCount rgp)
                            ++ " lidsEq=" ++ yn (rgpPartLids gg == rgpPartLids rgp)
                            ++ " rootCEq=" ++ yn (rootContentEq (rgpRoot gg) (rgpRoot rgp))
                            ++ " partsCEq=" ++ yn (partsContentEq (rgpParts gg) (rgpParts rgp))
                            ++ " contentEq=" ++ yn (grpContentEq rgp gg)))
                (take 10 [ (k, rgp, gg)
                         | (k, rgp, Just gg) <- rows
                         , not (grpPtrEq rgp gg) || not (grpContentEq rgp gg) ])
            pure ( g, insRevI
                 , Just (ReadyIncrState (wiStructGen wi) parentGen0 readyPopIdx gsI pidxI g) )
          else do
            -- gate miss (struct/parent gen bump, backstop, TP base case): full refold
            -- (the legacy fold, forced at the same point) + state rebuild for the
            -- next bundle. [READY-INCR] mode=refold surfaces the refold rate.
            g <- evaluate legacyReadyGroups
            writeIORef laModeRef (0, -1)              -- 0 = gate miss -> full refold
            let (gs0, pidx0) = readyStateFromGroups g
            when (workerReadyIncrOracleEnabled && wiFrameCount wi `mod` 240 == 7) $
              hPutStrLn stderr ("[READY-INCR-ORACLE] f=" ++ show (wiFrameCount wi)
                ++ " groups=" ++ show (Map.size g)
                ++ " editN=-1 ins=" ++ show (length rgInsRev)
                ++ " driftN=0 REFOLD")
            pure ( g, rgInsRev
                 , Just (ReadyIncrState (wiStructGen wi) parentGen0 readyPopIdx gs0 pidx0 g) )
  -- [READYLANE] grouping bracket closes here: everything between tGrpA and tGrpB is
  -- the Phase-A grouping (detect + apply + publish, or the legacy refold) running
  -- INLINE on the SDB worker BEFORE the fan-out. It is therefore on the critical
  -- path in series with whichever lane owns the max — the model the pinned
  -- bsPalPreUs/bsSpinnersUs zeros made impossible to see.
  !tGrpB <- getMonotonicTimeNSec
  -- ================================================================
  -- WORKER-WIDENING Increment 1: palPrep Grade-A worker fold.
  -- ================================================================
      -- ONE foldl' over the worker's own 'visible' (== rbVisible, pre-sticky). A
      -- clone of the render-side fuseAllStep using a WORKER-PRIVATE parent memo (Inc-1
      -- FIX: 'parentCache0'/'rwParentCache' — the render fuseAllStep's cache semantics,
      -- worker-privatized; see below) and MINUS the d2/accD/accB arms (camera stays
      -- render-side = Grade A). The
      -- render thread merges the sticky-held residue from the SAME step (byte-identical
      -- by foldl' associativity) then does the O(avatars) d2/budget pass + gen-gated
      -- cache backfill. Products: parent PAIRS (rawVis cons/reverse order), avatar UUID
      -- set, attach-parent set, avatar (fullID,center) ROWS (rawVis cons order, dups
      -- preserved — NO d2), and 'ppInsRev' = this bundle's worker-cache MISSES only.
      -- Inc-1 FIX: cached findAvatarParent. HIT → reuse the memoized (gen-stable, topology-
      -- invariant → same soFullID) parent; MISS → walk once and record it in 'insRev' for the
      -- post-fold backfill. Byte-identical to the direct walk (the memo only ever returns
      -- 'findAvatarParent objRaw' results over the SAME NF objRaw within a gen — exactly the
      -- render fuseAllStep cache's contract). SLIM-HANDOFF (2026-07-11 #2): NO per-lid map is
      -- built here anymore — the fold emits ONLY 'insRev' (the misses), which both backfills
      -- the worker's own cache (below) and ships to the render side (ppInsRev) for its cache
      -- backfill. At settle 'insRev' is near-empty → O(1) fold overhead beyond the accumulators.
  -- ========================================================================
  -- L2-R3: the engine lane call, over a PERSISTENT engine-side mirror.
  -- ========================================================================
  -- SITED HERE, inline on the SDB worker, BEFORE the fan-out: the call is a
  -- serial gate + a parallel dispatch, so it belongs in series with the lanes
  -- it feeds, and its cost is bracketed into its OWN [READYLANE] term (engMs)
  -- rather than being allowed to sink into residMs.
  --
  -- WHY THIS LOOKS SO MUCH SMALLER THAN R2's. R2 marshalled objAng's WHOLE
  -- keyset (16 440 lids) plus 16 440 angVel-nonzero bytes, EVERY bundle, to
  -- relocate 0.21 ms of compute; it measured the transport at 3.59 ms, ~17x
  -- the compute it enabled, and the wall went UP 1.04 ms. Two facts kill that
  -- transport:
  --
  --   (a) the walk UNIVERSE does not need to be sent. R2 sent it to pin the
  --       ancestry walk to the bundle's own keyset. The spinner set is exactly
  --       "descendants (<=63 hops) of angVel-carrying nodes", and the nearby
  --       set is DESCENDANT-CLOSED (computeNearbySetLocked P2 adds every child
  --       with pcode in {9,47}, recursively, with no distance test), so a walk
  --       DOWN from in-set roots cannot leave the bundle's spine. The engine
  --       BFSes down its own mirror's parentId transpose instead.
  --   (b) the angVel VERDICTS are already materialised. Since RIP-OUT #1,
  --       `angPatch` IS {lid | angVel /= 0} over objRaw -- ~800 entries, built
  --       by the SAME `soAngVel* /= 0` test on the SAME records the reference
  --       fold reads. So the roots ARE the caller's verdicts, at ~1/20th the
  --       bytes, and R2's angVel-provenance fix survives in its strongest form:
  --       the engine no longer reads store angVel AT ALL.
  --
  -- `visible` is poked STRAIGHT into the FFI buffer during the one traversal
  -- this code makes anyway, instead of R2's build-a-list / length-it / poke-it
  -- three-pass over 8.8k.
  --
  -- GATES AND RECOVERY (all counted, because a recovery path nobody counts is
  -- one nobody can prove ran):
  --   * ANGVEL-ENGINE OFF -> `angPatch` is empty by construction, so the roots
  --     would be a lie. Refuse and fall back. This is a real arm
  --     (OPENGIRL_ANGVEL_ENGINE=0) and it must not silently ship empty roots.
  --   * GEN SKEW -> `wlStructGen /= wiStructGen` means the store changed
  --     structurally since the bundle's spine snapshot, so the answer describes
  --     a different scene. Refuse.
  --   * CEILING -> the engine reports the true total; a truncated write is
  --     visible rather than silent. Refuse.
  tEngA <- getMonotonicTimeNSec
  mLanes <- if not (l2r2Enabled && (l2r2PalEnabled || l2r2SpinEnabled))
              then pure Nothing
              else if not angVelEngineEnabled
                then do
                  modifyIORef' l2r2StatRef (\(!c,!e,!g,!h,!rf,!x,!o) -> (c+1,e,g,h,rf+1,x,o))
                  pure Nothing
                else do
                  let !roots = Map.keys angPatch
                      -- BOUNDED at nVisRaw. `nVisRaw` is the sum of the cullSort
                      -- lanes' lengths and `visible` is their k-way merge, so the
                      -- two agree by construction — but this writes into a raw FFI
                      -- buffer sized from nVisRaw, and "agree by construction" is
                      -- not something to hand a pokeElemOff loop unbounded. An
                      -- UNDER-fill would surface as oracle drift; an OVER-fill
                      -- would be memory corruption, so only one of the two failure
                      -- modes is allowed to exist.
                      pokeVis p =
                        let go !i ((so, _, _) : vs)
                              | i < nVisRaw = pokeElemOff p i (soLocalID so)
                                                >> go (i + 1) vs
                            go _ _ = pure ()
                        in go (0 :: Int) visible
                  r <- try (sceneWorkerLanes roots nVisRaw pokeVis)
                         :: IO (Either SomeException (Maybe WorkerLanes))
                  case r of
                    Left _ -> do
                      modifyIORef' l2r2StatRef (\(!c,!e,!g,!h,!rf,!x,!o) -> (c+1,e,g,h,rf,x+1,o))
                      pure Nothing
                    Right Nothing -> do
                      modifyIORef' l2r2StatRef (\(!c,!e,!g,!h,!rf,!x,!o) -> (c+1,e,g,h,rf+1,x,o))
                      pure Nothing
                    Right (Just wl)
                      | wlStructGen wl /= wiStructGen wi -> do
                          modifyIORef' l2r2StatRef (\(!c,!e,!g,!h,!rf,!x,!o) -> (c+1,e,g+1,h,rf,x,o))
                          pure Nothing
                      | wlSpinCeil wl || wlAttachCeil wl -> do
                          modifyIORef' l2r2StatRef (\(!c,!e,!g,!h,!rf,!x,!o) -> (c+1,e,g,h+1,rf,x,o))
                          pure Nothing
                      | otherwise -> do
                          modifyIORef' l2r2StatRef (\(!c,!e,!g,!h,!rf,!x,!o) -> (c+1,e+1,g,h,rf,x,o))
                          pure (Just wl)
  tEngB <- getMonotonicTimeNSec
  writeIORef l2r2EngUsRef (fromIntegral ((tEngB - tEngA) `div` 1000))
  let !palEng  = if l2r2PalEnabled  then mLanes else Nothing
      !spinEng = if l2r2SpinEnabled then mLanes else Nothing
  -- ── Rung 0a STAGE 5 (palPre): the palPre fold + its force live inside the gate below
  -- (wiPalPrepOn); tPalPre is stamped after it, so bsPalPreUs is 0 when Inc-1 is HELD.
  let palPreStep (!pairs, !accU, !accP, !avRows, !insRev) (so', (wcx, wcy, wcz), _) =
        let lid  = soLocalID so'
            pcAv = soPCode so' == llPcodeAvatar
            pid  = soParentID so'
            (!mpav, !insRev') = case Map.lookup lid parentCache0 of
                                  Just m  -> (refreshAv m, insRev)  -- rung-2a: fresh record (identity-only consumer, refreshed for uniformity)
                                  Nothing -> let !m = findAvatarParent objRaw so'
                                             in (m, (lid, m) : insRev)
            pairs' = maybe pairs (\p -> (so', p) : pairs) mpav
            accU'  = if pcAv then Set.insert (soFullID so') accU else accU
            accP'  = if pid /= 0 then Set.insert pid accP else accP
            avRows' = if pcAv then (soFullID so', (wcx, wcy, wcz)) : avRows else avRows
        in (pairs', accU', accP', avRows', insRev')
      -- S1 Unit-4: the slim-decided palPre step. Identity (lid) from the carried
      -- record; pcode/parent/fullId decisions + the avatar-parent walk read the
      -- slim spine; the carried so' and the cached/boxed parent records are
      -- unchanged (values byte-identical per the S0 field-audit). The WORKER2
      -- reference fold below keeps 'palPreStep' (boxed) — cross-source proof,
      -- as is the render-side [PALPREP-W] recompute.
      palPreStepSlim acc5@(!pairs, !accU, !accP, !avRows, !insRev) e@(so', (wcx, wcy, wcz), _) =
        case IntMap.lookup (fromIntegral (soLocalID so')) slimSp of
          Nothing -> palPreStep acc5 e  -- unreachable per [SLIMSPINE-KEYS]; boxed fallback
          Just sl ->
            let lid  = soLocalID so'
                pcAv = slPCode sl == llPcodeAvatar
                pid  = slParentId sl
                (!mpav, !insRev') = case Map.lookup lid parentCache0 of
                                      Just m  -> (refreshAv m, insRev)
                                      Nothing -> let !m = findAvatarParentSlim slimSp objRaw sl
                                                 in (m, (lid, m) : insRev)
                fullU  = LLUUID (slFullId sl)
                pairs' = maybe pairs (\p -> (so', p) : pairs) mpav
                accU'  = if pcAv then Set.insert fullU accU else accU
                accP'  = if pid /= 0 then Set.insert pid accP else accP
                avRows' = if pcAv then (fullU, (wcx, wcy, wcz)) : avRows else avRows
            in (pairs', accU', accP', avRows', insRev')
      -- L2-R2: the ENGINE-FED palPre step. Everything the fold used to compute
      -- per visible object it now READS:
      --   * the avatar-parent walk  -> `apLid` (engine, sharded; 0 == Nothing)
      --   * the accP parent set     -> wlAttach, sorted unique, rebuilt below
      --     with Set.fromDistinctAscList (O(n), ZERO comparisons) instead of
      --     ~8.8k boxed Set.insert
      --   * the slim spine lookup   -> gone entirely; pcode/fullId are read off
      --     the boxed record already in hand (NF via the cullSort stage force)
      -- What REMAINS is one `Map.lookup lid parentCache0` used ONLY as a
      -- membership test, because `ppInsRev` must keep its exact semantics: it
      -- is the render side's parent-cache backfill list, and emitting [] would
      -- silently leave the render cache cold. The VALUE still comes from the
      -- engine; the cache is not consulted for it.
      --
      -- Byte-identity of `mpav` vs the old hit path: the old code returned
      -- `refreshAv m` = the cached parent re-read from objRaw by its own lid;
      -- this returns objRaw at the engine's lid. Those agree because both are
      -- `findAvatarParent` over the same keyset (the ancestor-closure proof).
      -- BLIND WINDOW, stated: if the avatar-parent lid were absent from objRaw
      -- the old path returned the STALE cached record while this returns
      -- Nothing. It cannot happen for an in-set lid (the parent is in the same
      -- ancestor-closed nearby set), and [WORKER2-ORACLE] compares the rows.
      palPreStepEng !apLid (!pairs, !accU, !accP, !avRows, !insRev)
                    (so', (wcx, wcy, wcz), _) =
        let lid  = soLocalID so'
            pcAv = soPCode so' == llPcodeAvatar
            !mpav0 = if apLid == (0 :: Word32) then Nothing else Map.lookup apLid objRaw
            -- ── L2-R5 PRICING DIALS (both OFF by default; see 'l2r5PriceRaw').
            -- The bangs are load-bearing: an unforced duplicate is a thunk
            -- nobody demands, and the arm would price nothing. `&&` /
            -- `apLid /= 0` short-circuit means the default arm pays a branch,
            -- never a lookup. `+ l2r5PriceZ` (a runtime 0) is what stops -fcse
            -- from sharing the duplicate with the original.
            !mpavD = if l2r5PriceRaw && apLid /= 0
                       then Map.lookup (apLid + l2r5PriceZ) objRaw
                       else Nothing
            !mpav  = if l2r5PriceRaw && apLid /= 0 then mpavD else mpav0
            !pcHit0 = case Map.lookup lid parentCache0 of { Just _ -> True; Nothing -> False }
            !pcHitD = l2r5PricePc
                        && case Map.lookup (lid + l2r5PriceZ) parentCache0 of
                             { Just _ -> True; Nothing -> False }
            !pcHit  = if l2r5PricePc then pcHitD else pcHit0
            !insRev' = if pcHit then insRev else (lid, mpav) : insRev
            pairs' = maybe pairs (\p -> (so', p) : pairs) mpav
            accU'  = if pcAv then Set.insert (soFullID so') accU else accU
            avRows' = if pcAv then (soFullID so', (wcx, wcy, wcz)) : avRows else avRows
        in (pairs', accU', accP, avRows', insRev')
      -- Walk `visible` and the engine's 1:1 avParent list together. Written as
      -- an explicit two-list recursion rather than `zip` so no intermediate
      -- pair list is allocated for ~8.8k entries. If the engine list were ever
      -- short (it is 1:1 by construction) the remaining entries fall through to
      -- the VERBATIM boxed step rather than being dropped.
      goPalEng !acc5 (v : vs) (a : as) = goPalEng (palPreStepEng a acc5 v) vs as
      goPalEng !acc5 vs       []       = foldl' palPreStep acc5 vs
      goPalEng !acc5 []       _        = acc5
      (ppPairsRev0, ppU0, ppP0, ppAvRowsRev0, ppInsRev0) =
        case palEng of
          Just wl ->
            let (p, u, _, r, i) = goPalEng ([], Set.empty, Set.empty, [], [])
                                           visible (wlAvParent wl)
                -- accP wholesale from the engine. Sorted + unique by
                -- construction, so this is O(n) with no comparisons and is
                -- SET-EQUAL to the fold's accumulator by definition.
                !atts = if l2r2NegCtlEnabled then drop 1 (wlAttach wl) else wlAttach wl
                !pSet = Set.fromDistinctAscList atts
            in (p, u, pSet, r, i)
          Nothing ->
            foldl' (if useSlim then palPreStepSlim else palPreStep)
                   ([], Set.empty, Set.empty, [], []) visible
      -- NEGCTL (gate-leg-only, default-off): drop ONE avatar row so the render-side
      -- [PALPREP-W] oracle MUST report drift≥1 (comparator-liveness end-to-end).
      -- LAZY on purpose (gate correctness): a bang here would force the fold to WHNF
      -- even when wiPalPrepOn=False (WHNF of a list = the first cons = the whole
      -- foldl'). forcePalPre does ALL the forcing, and it only runs when gated on.
      ppAvRowsRevF = if wiPalPrepNegCtl wi then drop 1 ppAvRowsRev0 else ppAvRowsRev0
      -- PALROOTS (2026-09-04): the avatar-ROOT set the render side used to rebuild every
      -- frame as `Set.fromList [soFullID pav | (_, pav) <- visibleAvParents]` — ~10k
      -- ByteString-keyed inserts on hs-render (the palSkinAMs carrier at a crowd) to
      -- reach ~50 distinct UUIDs. Built HERE on the worker instead, off the same pairs:
      -- dedup on the Int localID first (cheap unboxed compares), then project the ~50
      -- survivors through objRaw. BYTE-IDENTITY: every pair's `p` IS `objRaw ! soLocalID p`
      -- (findAvatarParent / the engine apLid lookup both return the objRaw record at that
      -- lid), so {soFullID p | pairs} == {soFullID (objRaw ! l) | l <- unique lids}. LAZY
      -- on purpose (same reason as ppAvRowsRevF): forcePalPreRest demands it, gated.
      -- NEGCTL (gate-leg-only): drop one root so the render-side [PALPREP-W] `roots=`
      -- comparator MUST report drift — proves the compare is live end-to-end.
      ppAvRoots0
        | not palRootsEnabled = Set.empty
        | otherwise =
            let rootLids = IntSet.fromList
                             [ fromIntegral (soLocalID p) | (_, p) <- ppPairsRev0 ]
                roots    = Set.fromList
                             [ soFullID p | l <- IntSet.toList rootLids
                                          , Just p <- [Map.lookup (fromIntegral l) objRaw] ]
            in if palRootsNegCtlEnabled && not (Set.null roots) then Set.deleteMin roots else roots
      palPreVal = PalPre ppPairsRev0 ppU0 ppP0 ppAvRowsRevF ppInsRev0 parentGen0 ppAvRoots0 Nothing
  -- ================================================================
  -- Rung 3a (2026-07-11 bottleneck report §3): spinner-membership SELECTION.
  -- ================================================================
  -- Moved off the render spine (was OpenGirl.hs:14821 — an unbracketed every-frame
  -- O(Map.size objAng) 'Map.elems objAng' walk + a 64-deep ancestry walk per object,
  -- the feedBuild-median carrier, ~5.5-6 ms @84av). BYTE-IDENTICAL relocation: on a
  -- bundle frame the render post-dispatch body reads 'objectsAngVel' == THIS bundle's
  -- 'objAng' (shadow-let OpenGirl.hs:5890), so the render's live filter ran over the
  -- SAME map this fold uses — the resulting LID set is identical, and NO added lag is
  -- introduced (the render walk already consumed the lag-age bundle map). The
  -- predicate reads soAngVel* (never mutated by 'applyAngVelLocal' — it writes soRot*
  -- only) + parent lookups in objAng; self/avatars excluded (selfU == render's
  -- ucAgentId, wiSelfUUID dispatch site :5458). The transform-poke (buildObjectDraw +
  -- the renderer FFI) stays render-side (I8). A mod-240 render-side oracle re-derives
  -- the reference set and asserts mism==0 (see the render consume site). Empty when
  -- gated off ⇒ the render uses its live selection (frame-0 / post-TP / DBUF-off too).
  let spinAncestryW = goAnc (64 :: Int)
        where goAnc :: Int -> SceneObject -> Bool
              goAnc 0 _   = False
              goAnc n obj
                | soAngVelX obj /= 0 || soAngVelY obj /= 0 || soAngVelZ obj /= 0 = True
                | soParentID obj == 0 = False
                | otherwise = case Map.lookup (soParentID obj) objAng of
                    Just p  -> goAnc (n-1) p
                    Nothing -> False
      -- S1 Unit-5: the slim-decided spinner walk. Membership decisions (angVel
      -- nonzero, self/avatar exclusion, ≤64 parentId ancestry) read the spine;
      -- the OUTPUT still carries the boxed objAng records (rbSpinners shape
      -- unchanged). angVel is never mutated by applyAngVelFrom (writes soRot*
      -- only) so slim angVel == the objAng records' angVel — same verdicts, per
      -- the S0 field-audit. The WORKER2 reference below keeps 'spinAncestryW' +
      -- boxed reads, and the render-side [SPINNER-ORACLE] recomputes boxed —
      -- both remain genuine cross-source gates. Map.toList order == Map.elems
      -- order (toAscList), so output order is unchanged.
      spinAncestrySlim = goAncS (64 :: Int)
        where goAncS :: Int -> SlimObj -> Bool
              goAncS 0 _ = False
              goAncS n sl
                | slAngVelX sl /= 0 || slAngVelY sl /= 0 || slAngVelZ sl /= 0 = True
                | slParentId sl == 0 = False
                | otherwise = case IntMap.lookup (fromIntegral (slParentId sl)) slimSp of
                    Just p  -> goAncS (n-1) p
                    Nothing -> False
      spinnerKeepSlim (lid, so) = case IntMap.lookup (fromIntegral lid) slimSp of
        Just sl -> slFullId sl /= selfUB
                   && slPCode sl /= llPcodeAvatar
                   && spinAncestrySlim sl
        Nothing -> soFullID so /= selfU            -- unreachable per [SLIMSPINE-KEYS];
                   && soPCode so /= llPcodeAvatar  -- boxed fallback for totality
                   && spinAncestryW so
      -- L2-R3: the spinner lane, engine-fed by a DOWN-BFS. The 16.5k-entry walk
      -- with a <=64-hop ancestry chase per object collapses to a BFS over the
      -- few thousand nodes actually below an angVel root, and the 2 x 16.4k
      -- arrays that used to feed it are gone entirely.
      --
      -- ORDER: the engine emits ASCENDING BY LID (its mirror is lid-sorted and
      -- the compact sorts row indices), which is Map.keys objAng order ==
      -- Map.elems objAng order — what [WORKER2-ORACLE] compares element-wise.
      --
      -- SELF-EXCLUSION IS DONE **HERE**, NOT ENGINE-SIDE. The engine excludes
      -- pcode==47 (structural, and gated by _structGen) but knows nothing about
      -- fullId, which is the ONE field a quiet same-lid replace can change
      -- without bumping _structGen — and whose correct provenance is this
      -- bundle's own records, not the live store. R2 memcmp'd 19.5k store rows
      -- against selfFullId every call and had both the cost and the wrong
      -- source; doing it on the ~800-element OUTPUT is exact and ~free. This is
      -- verbatim the reference fold's own test (`soFullID so /= selfU`).
      --
      -- A returned LID absent from objAng would falsify the descendant-closure
      -- argument; `Map.lookup` drops it here and the [L2R3] window PRINTS the
      -- count (oos=) so the silence is never mistaken for a proof.
      -- NEGCTL drops the head so driftSpin MUST be nonzero.
      !spinnersW = if not (wiSpinnerWorkerOn wi) then [] else
                   case spinEng of
                     Just wl ->
                       let lids = if l2r2NegCtlEnabled then drop 1 (wlSpinLids wl)
                                                       else wlSpinLids wl
                       in [ so | l <- lids, Just so <- [Map.lookup l objAng]
                              , soFullID so /= selfU ]
                     Nothing ->
                       if useSlim
                         then [ so | e@(_, so) <- Map.toList objAng, spinnerKeepSlim e ]
                         else [ so | so <- Map.elems objAng
                                   , soFullID so /= selfU
                                   , soPCode so /= llPcodeAvatar
                                   , spinAncestryW so ]
  -- ================================================================
  -- WORKER #2 (2026-07-12 bottleneck report §5): fan the three INDEPENDENT
  -- consumers (ready ∥ palPre ∥ spinners) across the SDB-worker-driven pool.
  -- ================================================================
  -- All three read ALREADY-NF inputs (objRaw/objAng NF via the stage-1 raw force;
  -- 'visible' NF via the cullSort stage force — both completed above on THIS
  -- thread). Each job forces ONLY its own output (sole-forcer). Neither ready nor
  -- palPre writes 'rwParentCache' — they emit their miss-lists (rgInsRev /
  -- ppInsRev0, pure values captured by 'palPreVal'); the SDB worker merges the
  -- memo ONCE after the join (deterministic union; §hazards-memo #2/#3/#6).
  --
  -- Result slots (each written by exactly ONE job, read after join):
  --   readyGroups / spinnersW are pure values shared by reference — the job just
  --     forces them; the SDB thread reads the same thunk (now NF).
  --   palPreRef carries the try-wrapped force result (Either) so a fold/force
  --     exception bounds the blast radius to rbPalPre (X3/R4), as before.
  palPreRef <- newIORef (Left (toException (userError "palPre gated off"))
                          :: Either SomeException PalPre)
  -- [READYLANE] per-lane wall brackets. Each job stamps its OWN start/end, so the
  -- split survives the fan-out (three different threads, one clock — getMonotonic
  -- is process-wide). Initialised to (-1) = NOT RECORDED: 'consumerHelper' wraps
  -- each job in 'try', so a throwing lane would otherwise leave a 0 that reads as
  -- "this lane was free". A negative reading is counted as a LOST bundle and the
  -- whole bundle is dropped from the accumulation rather than averaged in.
  laRdyRef <- newIORef (-1 :: Int64)
  laPalRef <- newIORef (-1 :: Int64)
  laSpnRef <- newIORef (-1 :: Int64)
  -- L2-R4: palMs sub-split. Same (-1) = NOT RECORDED convention as the lanes:
  -- palPre gated off, or a throwing fold, must not read as "the fold was free".
  laPalFoldRef <- newIORef (-1 :: Int64)
  laPalNfRef   <- newIORef (-1 :: Int64)
  -- ── ready job: force the S3 grouping to NF (Rung 0a STAGE 4). B1 INCREMENTAL:
  -- spine + per-group scalars/sub-spines only.
  let readyJob = timeLane laRdyRef $
                   if forceIncrEnabled then forceReadyGroupsLean readyGroups
                                       else forceReadyGroups readyGroups
  -- ── palPre job: Inc-1 PER-FOLD try — force the PalPre so any fold/force
  -- exception is caught (=> render falls back to its own fused fold). The
  -- parent-memo BACKFILL is NOT done here (moved to the single-threaded merge
  -- below); the job only produces the forced products into palPreRef.
      palPreJob = timeLane laPalRef $
        if wiPalPrepOn wi
          then do r <- (try (do !tA <- getMonotonicTimeNSec
                                forcePalPreFold palPreVal
                                !tB <- getMonotonicTimeNSec
                                forcePalPreRest palPreVal
                                !tC <- getMonotonicTimeNSec
                                -- L2-R4: split palMs into "demand the fold" vs
                                -- "NF-walk what the fold already built". Written
                                -- INSIDE the try and AFTER both halves, so a
                                -- throwing fold leaves both at -1 and the bundle
                                -- is excluded from the split means rather than
                                -- averaged in as a free one.
                                writeIORef laPalFoldRef $! fromIntegral ((tB - tA) `div` 1000)
                                writeIORef laPalNfRef   $! fromIntegral ((tC - tB) `div` 1000)
                                -- PALREHOME-TAB (2026-09-04): materialise the POD pair table
                                -- HERE, after the fold is NF (the records are already forced,
                                -- so this is a pointer-walk + 6 pokes per pair). Inside the
                                -- same try: a throwing build drops the whole PalPre => the
                                -- render side runs its legacy walk. Billed to the NF half
                                -- (laPalNf is closed above; it lands in the lane total).
                                pv <- if palRehomeTabEnabled
                                        then do tab <- buildPairTab (ppPairsRev palPreVal)
                                                pure palPreVal { ppPairTab = Just tab }
                                        else pure palPreVal
                                pure pv)
                          :: IO (Either SomeException PalPre))
                  writeIORef palPreRef r
          else pure ()   -- palPreRef stays Left (gated off) => palMs is 0 BY GATE, not by measurement
  -- ── spinner job: I3 NF the spinner list (spine + WHNF per element). objAng
  -- records already deep-forced (stage 1) ⇒ cheap pointer-walk.
      spinnerJob = timeLane laSpnRef (forceSpinners spinnersW)
  -- Fan-out (WORKER #2) or run inline (=0 / oracle reference). The list ORDER is
  -- [ready, palPre, spinner]: 'runConsumerJobs' runs the head inline on the SDB
  -- worker and dispatches the rest — putting the heaviest (ready ~18ms) inline
  -- and the two lighter ones on helpers keeps the SDB thread busy while helpers
  -- absorb palPre/spinners.
  if worker2Enabled
    then runConsumerJobs (rwConsumerPool rw) [readyJob, palPreJob, spinnerJob]
    else do readyJob; palPreJob; spinnerJob   -- =0: sequential on the SDB thread
  mPalPre <- readIORef palPreRef
  -- ── DETERMINISTIC single-threaded cache merge (§hazards-memo #2/#3/#6). Both
  -- ready and palPre read the immutable 'parentCache0' and emitted their misses
  -- (rgInsRev, ppInsRev0). We union them ONCE here on the SDB worker (the sole
  -- writer of 'rwParentCache'), MIRRORING the pre-worker-#2 backfill semantics
  -- EXACTLY: (a) when palPre armed, its ppInsRev0 ⊇ rgInsRev (readyGroups' lids
  -- ⊆ the palPre fold's), so the union parentCache0 ∪ ppInsRev0 is the same map
  -- the old palPre backfill wrote (rgInsRev entries are a subset, identical
  -- values); (b) when palPre gated OFF, only the ready walk ran, so we write
  -- parentCache0 ∪ rgInsRev (the old Rung-1d backfill). Miss lids never overlap
  -- parentCache0 and same-lid misses resolve to the identical 'findAvatarParent
  -- objRaw' value, so the union is order-independent and byte-identical to the
  -- pre-split writes. Forced (Map.size) so the union cost bills to the ready
  -- stage bracket, as before.
  !tMrgA <- getMonotonicTimeNSec
  let !mergedInsRev = if wiPalPrepOn wi then ppInsRev0 else readyInsRev
  when (not (null mergedInsRev)) $ do
    let !newParentCache = Map.union parentCache0 (Map.fromList mergedInsRev)
    _ <- evaluate (Map.size newParentCache)
    writeIORef (rwParentCache rw) (parentGen0, newParentCache)
  !tMrgB <- getMonotonicTimeNSec
  -- [WORKER2-ORACLE] (mod-240): recompute each consumer INDEPENDENTLY via a fresh
  -- sequential fold over the SAME inputs (NOT the parallel arm's shared thunks) and
  -- byte-compare a summary of each vs the parallel-arm output. driftN MUST be 0
  -- (the fan-out only changes WHICH thread forces the fold — the value is identical
  -- by referential transparency; a torn/raced helper output would show here). NEGCTL
  -- corrupts ONE reference slot so driftN MUST be >0 (comparator liveness). The
  -- reference folds are billed OUTSIDE the stage brackets (residual force bracket).
  when (worker2Enabled && worker2OracleEnabled && wiFrameCount wi `mod` 240 == 5) $ do
    -- Independent REFERENCE re-derivation (fresh folds, own accumulators):
    let (refReadyAcc, _) = foldr rgStep ([], []) readyPop   -- same population as the live arm (item 88)
        refReadyMap = Map.map
          (\(av, ps, ls, meshXor, c) ->
             let texSig = foldr (\u a -> hashU64 u `xor` a) 0 (soTextureIDs av)
                 sig    = (meshXor `xor` (texSig * 0xC2B2AE3D27D4EB4F))
                            `xor` (fromIntegral c * 0x9E3779B97F4A7C15)
             in ReadyGroupPre av ps ls sig c)
          (Map.fromListWith mergeReadyAcc refReadyAcc)
        refReadyLids0 = Map.keys refReadyMap
        refSpinLids   = [ soLocalID so | so <- Map.elems objAng
                                       , soFullID so /= selfU
                                       , soPCode so /= llPcodeAvatar
                                       , spinAncestryW so ]
        (refPairsR,_,refPSet,refRowsR,_) = foldl' palPreStep ([],Set.empty,Set.empty,[],[]) visible
        -- L2-R2 identity terms. The reference above is the VERBATIM boxed fold
        -- (own accumulators, own ancestry walk), so when the engine lane is
        -- engaged this is a genuine cross-source comparison, not a self-check.
        -- Both are 0 by construction when the lane fell back.
        l2r2PalOn  = case palEng  of { Just _ -> True; Nothing -> False }
        l2r2SpinOn = case spinEng of { Just _ -> True; Nothing -> False }
        -- accP: set-equality (the engine emits sorted-unique, the fold inserts
        -- in visible order — equal AS SETS is the whole contract, and Data.Set
        -- exposes no shape-observing API through which the build order could
        -- leak).
        driftAttach = if l2r2PalOn
                        then Set.size (Set.difference ppP0 refPSet)
                               + Set.size (Set.difference refPSet ppP0)
                        else 0
        -- pairs: (childLid, parentLid) element-wise and in order. This is the
        -- term that actually audits the sharded ancestry walk against the
        -- Haskell one, per visible object.
        pairIds ps = [ (soLocalID c, soLocalID p) | (c, p) <- ps ]
        gotPairIds = pairIds ppPairsRev0
        refPairIds = pairIds refPairsR
        driftPairs = if l2r2PalOn
                       then length (filter id (zipWith (/=) gotPairIds refPairIds))
                              + abs (length gotPairIds - length refPairIds)
                       else 0
        refPalRows0 = map fst (if wiPalPrepNegCtl wi then drop 1 refRowsR else refRowsR)
        -- Parallel arm's PUBLISHED outputs (the shared thunks the jobs forced):
        gotReadyLids = Map.keys readyGroups
        gotSpinLids  = map soLocalID spinnersW
        gotPalRows   = either (const []) (map fst . ppAvRowsRev) mPalPre
        -- NEGCTL corrupts ONE reference slot (drop the ready-lid list head).
        refReadyLids = if worker2OracleNegCtlEnabled then drop 1 refReadyLids0 else refReadyLids0
        driftReady = length (filter id (zipWith (/=) gotReadyLids refReadyLids))
                       + abs (length gotReadyLids - length refReadyLids)
        driftSpin  = length (filter id (zipWith (/=) gotSpinLids refSpinLids))
                       + abs (length gotSpinLids - length refSpinLids)
        driftPal   = if wiPalPrepOn wi
                       then length (filter id (zipWith (/=) gotPalRows refPalRows0))
                              + abs (length gotPalRows - length refPalRows0)
                       else 0   -- palPre gated off ⇒ gotPalRows empty, nothing to compare
        driftN = driftReady + driftSpin + driftPal + driftAttach + driftPairs
    _ <- evaluate (length refPairsR)   -- force the reference palPre fold spine
    hPutStrLn stderr ("[WORKER2-ORACLE] f=" ++ show (wiFrameCount wi)
      ++ " ready=" ++ show (length gotReadyLids)
      ++ " spin=" ++ show (length gotSpinLids)
      ++ " palRows=" ++ show (length gotPalRows)
      ++ " driftN=" ++ show driftN
      -- L2-R2: per-term split so a nonzero driftN names its lane, and the
      -- NON-VACUOUS COUNTS (pairs=, att=) prove the comparator compared
      -- something. A zero drift beside pairs=0 att=0 would be vacuous.
      ++ " | l2r2 pal=" ++ (if l2r2PalOn then "1" else "0")
      ++ " spin=" ++ (if l2r2SpinOn then "1" else "0")
      ++ " dSpin=" ++ show driftSpin
      ++ " dPairs=" ++ show driftPairs ++ " pairs=" ++ show (length gotPairIds)
      ++ " dAtt=" ++ show driftAttach ++ " att=" ++ show (Set.size ppP0)
      ++ " threads=" ++ show (cpN (rwConsumerPool rw))
      ++ (if worker2OracleNegCtlEnabled then " NEGCTL" else "")
      ++ (if l2r2NegCtlEnabled then " L2R2NEGCTL" else ""))
  -- ── [L2R2] census + the engine call's OWN serial/parallel split. Offset 13
  -- is inside [READYLANE]'s skip window (mod 240 < 24), so this print can never
  -- be averaged into a lane. `snap` is the SERIAL snapshot under the scene
  -- shared_lock and is reported beside `par` on purpose — the snapshot is real
  -- cost and hiding it would flatter the relocation it pays for.
  when (l2r2Enabled && wiFrameCount wi `mod` 240 == 13) $ do
    (calls, eng, gskew, ceil_, refused, exc, _) <- readIORef l2r2StatRef
    (snapMs, mirMs, parMs, cmpMs, nCalls) <- sceneWorkerLanesPerf True
    cen <- sceneWorkerLanesCensus True
    -- OUT-OF-SPINE CHECK. Every engine-returned spinner LID must be in objAng;
    -- if one is not, the descendant-closure argument in the engine header is
    -- WRONG and this rung's spinner lane is quietly under-reporting. Sampled at
    -- the same mod-240 cadence as every other oracle here, and printed with its
    -- count so a zero is never read as "the check was there".
    let !oos = case mLanes of
                 Just wl -> length [ () | l <- wlSpinLids wl, not (Map.member l objAng) ]
                 Nothing -> -1
        cAt i = if i < length cen then cen !! i else 0
        per x = if nCalls > 0 then x / fromIntegral nCalls else 0
    hPutStrLn stderr ("[L2R3] f=" ++ show (wiFrameCount wi)
      ++ " calls=" ++ show calls ++ " engaged=" ++ show eng
      ++ " | RECOVERY genSkew=" ++ show gskew ++ " ceilHit=" ++ show ceil_
      ++ " refused=" ++ show refused ++ " exc=" ++ show exc
      ++ " | engine n=" ++ show nCalls
      ++ " snapMs=" ++ show (per snapMs) ++ " mirMs=" ++ show (per mirMs)
      ++ " parMs="  ++ show (per parMs)  ++ " cmpMs=" ++ show (per cmpMs)
      ++ " | roots=" ++ show (Map.size angPatch)
      ++ " nb=" ++ show (Map.size objAng) ++ " vis=" ++ show nVisRaw
      ++ " spin=" ++ show (length spinnersW) ++ " oos=" ++ show oos)
    -- MIRROR census on its own line: the whole rung rests on the mirror being
    -- valid, so its counters are printed in full rather than summarised. cold/
    -- gen/reuse is the delta rate; dropEmpty/dropClear are the two EXPLICIT
    -- invalidation channels (count==0 edge and the clear()/TP edge); oraChk/
    -- oraMism is the 1-in-N full-shadow staleness gate (mism MUST be 0, and
    -- OPENGIRL_L2R3_MIRNEG=1 is its positive control); edit/editN is the
    -- MEASURED bundle-to-bundle change rate this rung's premise rests on.
    hPutStrLn stderr ("[L2R3-MIRROR] f=" ++ show (wiFrameCount wi)
      ++ " cold=" ++ show (cAt 0) ++ " gen=" ++ show (cAt 1)
      ++ " reuse=" ++ show (cAt 2)
      ++ " | INVALID dropEmpty=" ++ show (cAt 3) ++ " dropClear=" ++ show (cAt 4)
      ++ " | ORACLE chk=" ++ show (cAt 5) ++ " mism=" ++ show (cAt 6)
      ++ " editSum=" ++ show (cAt 7) ++ " editN=" ++ show (cAt 8)
      ++ " | rootMiss=" ++ show (cAt 9) ++ " visMiss=" ++ show (cAt 10)
      ++ " attOrphan=" ++ show (cAt 11)
      ++ " | rows=" ++ show (cAt 12) ++ " bfsNodes=" ++ show (cAt 13)
      ++ " depthMax=" ++ show (cAt 14)
      ++ (if cAt 15 /= 0 then " L2R3MIRNEG" else ""))
  tSpinners <- getMonotonicTimeNSec
  -- ── [READYLANE] (L2-R1) accumulate. Sited AFTER tSpinners so the whole barrier is
  -- closed and every lane has stamped. CLEAN-BUNDLE PREDICATE: `mod 240 >= 24`. Every
  -- mod-240 oracle sited inside this bracket uses an offset in 0..23 (3, 5, 7, 11,
  -- jointSnapOraclePhase=9, resolveShadowPhase=11), and each of them recomputes a
  -- heavy reference INSIDE bsReadyUs by design. Averaging them in would attribute the
  -- oracles' cost to the lanes. They are EXCLUDED and COUNTED (`skip=`) rather than
  -- silently dropped — an instrument that stops watching must say when.
  do
    laRdy <- readIORef laRdyRef
    laPal <- readIORef laPalRef
    laSpn <- readIORef laSpnRef
    laPalFold <- readIORef laPalFoldRef
    laPalNf   <- readIORef laPalNfRef
    laGrpDet  <- readIORef laGrpDetRef
    laGrpApp  <- readIORef laGrpAppRef
    engUs <- readIORef l2r2EngUsRef   -- L2-R2: the engine lane call, in series
    (laMode, laEdit) <- readIORef laModeRef
    let !clean   = wiFrameCount wi `mod` 240 >= 24
        !stamped = laRdy >= 0 && laPal >= 0 && laSpn >= 0
        !palSplitOk = laPalFold >= 0 && laPalNf >= 0
        !grpSplitOk = laGrpDet >= 0 && laGrpApp >= 0
        !grpUs   = fromIntegral ((tGrpB - tGrpA) `div` 1000) :: Int64
        !mrgUs   = fromIntegral ((tMrgB - tMrgA) `div` 1000) :: Int64
        !wallUs  = fromIntegral ((tSpinners - tCullSort) `div` 1000) :: Int64
        !maxLane = max laRdy (max laPal laSpn)
        -- The critical path THROUGH the barrier: the grouping runs inline BEFORE the
        -- fan-out (serial with every lane), then the fan-out costs its slowest lane,
        -- then the merge runs inline after the join. With WORKER2 off the three lanes
        -- are sequential on this thread, so the model is their SUM, not their max.
        -- L2-R2: the engine lane call is INLINE and IN SERIES with the lanes it
        -- feeds, so it enters the critical-path model as its OWN term. Leaving
        -- it out would let the relocation pay for itself out of residMs — the
        -- exact self-flattery the L2-R1 instrument was built to prevent.
        !critUs  = grpUs + mrgUs + engUs
                     + (if worker2Enabled then maxLane else laRdy + laPal + laSpn)
    accumLanes clean stamped $ LaneAccum
      { lcN = 1, lcSkip = 0, lcLost = 0
      , lcWall = wallUs, lcGrp = grpUs, lcRdy = laRdy, lcPal = laPal
      , lcSpn = laSpn, lcMrg = mrgUs, lcCrit = critUs
      , lcOwnR = if maxLane == laRdy then 1 else 0
      , lcOwnP = if maxLane /= laRdy && maxLane == laPal then 1 else 0
      , lcOwnS = if maxLane /= laRdy && maxLane /= laPal then 1 else 0
      , lcIncr   = if laMode == 1 then 1 else 0
      , lcRefold = if laMode == 0 then 1 else 0
      , lcOff    = if laMode == 2 then 1 else 0
      , lcEditS  = if laEdit > 0 then fromIntegral laEdit else 0
      , lcPalOff = if wiPalPrepOn wi then 0 else 1
      , lcVis    = fromIntegral nVisRaw
      , lcEng    = engUs
        -- L2-R4: per-bundle carriers; the accumulator routes `lcWall` into
        -- whichever excluded pool applies, so these are 0 on the way in.
      , lcSkipWall = 0, lcLostWall = 0
        -- L2-R4 palMs split. Both halves must have stamped, or the bundle
        -- contributes nothing AND does not bump the split's denominator.
      , lcPalFold   = if palSplitOk then laPalFold else 0
      , lcPalNf     = if palSplitOk then laPalNf   else 0
      , lcPalSplitN = if palSplitOk then 1 else 0
        -- L2-R5 grpMs split. Stamped by the INCREMENTAL arm only; refold /
        -- =0 bundles leave both at -1 and contribute nothing AND no denominator.
      , lcGrpDet    = if grpSplitOk then laGrpDet else 0
      , lcGrpApp    = if grpSplitOk then laGrpApp else 0
      , lcGrpSplitN = if grpSplitOk then 1 else 0
      }
  -- Rung 0a stage split: with WORKER #2 the ready/palPre/spinners stages RUN IN
  -- PARALLEL between tCullSort and the fan-out JOIN (tSpinners), so their
  -- individual brackets can no longer be read off one monotonic clock on the SDB
  -- thread. We pin tReady=tPalPre=tSpinners: the WHOLE parallel consumer slice is
  -- billed to bsReadyUs (usDelta tCullSort tSpinners = wall time of the fan-out,
  -- which is max(consumer)+barrier, NOT the sum), and bsPalPreUs/bsSpinnersUs
  -- report 0 (the split is intra-parallel and unattributable from here). Under =0
  -- (worker2 off) the three run sequentially inline so bsReadyUs is their sum —
  -- honest either way; the pre-worker-#2 per-stage timers are superseded by the
  -- WORKER2-ORACLE frame + the [DBUF-BUILD] totalMs. The seven brackets still SUM
  -- to rbBuildUs by construction (contiguous), so the invariant in 'BuildStages'
  -- holds.
  let tReady   = tSpinners
      tPalPre  = tSpinners
  let !rbPalPreVal = either (const Nothing) Just mPalPre
  -- VISCORE: pack the visible lids here, on the worker, from the index whose spine it already forced.
  !visLidsAsc <- VC.packVisLids nVisRaw visIndex
  -- H1 NAMETAG_FAST (VISPHASE): the avatar subsequence of 'visible', in order, filtered once here on the worker (the
  -- bundle's sole forcer); the render thread's name-tag build no longer walks 'visible'.
  -- Built only when a consumer is on (H1 or the leg-only [ARRLAT]), so OPENGIRL_VISPHASE=0 is the Monday path exactly.
  let !visAvs = if NTF.nameTagFastOn || ArrLat.arrLatOn
                  then [ e | e@(so, _, _) <- visible, soPCode so == llPcodeAvatar ] else []
  _ <- evaluate (length visAvs)
  let bundle = ResolvedBundle
        { rbObjectsRaw    = objRaw
        , rbObjectsAngVel = objAng
        , rbNearbyAll     = wiNearbyAll wi
        , rbCollectDirty  = collectDirty
        , rbCollectArrived = collectArrived
        , rbVisible       = visible
        , rbVisibleIndex  = visIndex
        , rbVisAvatars    = visAvs
        , rbHud           = hud
          -- INC-4: the transform identity this bundle is drawn against. On the
          -- LIVE arm it is the ping-pong half the engine resolve just filled plus
          -- the gen it filled it at; on EVERY other lane (worker bail, =0, empty
          -- frame) it is (nullPtr, 0), the render thread binds nothing, and the
          -- draw builder recomputes exactly as it did before this increment.
          -- There is no third case and no "stale but probably fine" case.
        , rbXformState    = maybe nullPtr rlState mLive
        , rbXformGen      = maybe 0       rlGen   mLive
        , rbPrimCount     = primCount
        , rbCulled        = culledCount
        , rbReadyGroups   = readyGroups
        , rbSpinners      = spinnersW              -- Rung 3a: worker-computed spinner set
        , rbPalPre        = rbPalPreVal
        , rbFrameStamp    = wiFrameCount wi        -- Inc-0: bundleAge = frameCount - rbFrameStamp render-side
        , rbBuildUs       = 0                      -- filled after forceBundle (below)
        , rbStageUs       = emptyBuildStages       -- Rung 0a: filled after forceBundle (below)
        , rbVisLidsAsc    = visLidsAsc
        }
  -- I3: deepseq the WHOLE bundle (collections included) BEFORE it can be read by
  -- the render thread. Hand-written (Linear M44/V4 + LLTextureEntry lack NFData).
  -- ── Rung 0a STAGE 6 (force). B1 INCREMENTAL: the residual is ONLY rbHud (transforms
  -- + spine) + the strict scalars — objRaw/objAng/nearbyAll collections were forced ONCE
  -- (raw incremental, stage 1; nearbyAll IS objRaw) and visible/index/ready/palPre were
  -- forced spine/transform-only in their stages. FULL (=0): the legacy forceBundle
  -- re-walks EVERY structure deep (belt-and-suspenders).
  if forceIncrEnabled then forceBundleLean bundle else forceBundle bundle
  -- B1: publish this bundle's objRaw as the next bundle's incremental-force baseline.
  -- Written AFTER forcing so an exception (caught by the loop guard) leaves the prior
  -- baseline intact ⇒ the retry re-diffs safely. Every record here is now NF.
  when forceIncrEnabled $ writeIORef (rwPrevRaw rw) objRaw
  -- CULLSORT-INCR ②: publish this bundle's visIndex as the next delta-force baseline
  -- (same post-force exception-safety argument; its values ARE the forced rbVisible
  -- tuples, so every baseline entry is NF — the single-writer/-xn invariants hold).
  when (forceIncrEnabled && cullSortIncrEnabled) $ writeIORef (rwPrevVisIdx rw) visIndex
  -- READY-INCR: publish this bundle's grouping state as the next delta baseline
  -- (post-force write ⇒ exception leaves the prior consistent baseline; $! collapses
  -- the record thunk so no chain builds across bundles).
  case mRisNext of
    Just ris' -> writeIORef (rwReadyIncr rw) $! ris'
    Nothing   -> pure ()
  tEnd <- getMonotonicTimeNSec
  let !buildUs = fromIntegral ((tEnd - tStart) `div` 1000) :: Int64
      -- Rung 0a: the seven contiguous non-overlapping stage brackets. usDelta sums to
      -- buildUs by construction (tStart → tAngVel → tResolve → tCullSort → tReady →
      -- tPalPre → tSpinners → tEnd), so bsAngVel+..+bsForce == rbBuildUs.
      usDelta a b = fromIntegral ((b - a) `div` 1000) :: Int64
      !stages = BuildStages
        { bsAngVelUs   = usDelta tStart    tAngVel
        , bsResolveUs  = usDelta tAngVel   tResolve
        , bsCullSortUs = usDelta tResolve  tCullSort
        , bsReadyUs    = usDelta tCullSort tReady
        , bsPalPreUs   = usDelta tReady    tPalPre
        , bsSpinnersUs = usDelta tPalPre   tSpinners
        , bsForceUs    = usDelta tSpinners tEnd
          -- Sub-attributions of bsCullSortUs (overlapping — excluded from the sum).
        , bsCullSortGcUs    = fromIntegral (csGcNs `div` 1000)
        , bsCullSortForceUs = fromIntegral (csForceNs `div` 1000)
        }
  -- B1 oracle (documented-honest): GHC cannot cheaply detect a leftover thunk, and
  -- the real detector for a coverage hole is the AV-crash class + the =0 escape hatch.
  -- What we CAN surface is the change-set trend: at settle 'nRawForced' collapses to
  -- the moved/arrived record count (≪ objRaw size); a full-force backstop frame shows
  -- forced==size = the legacy cost, so the delta between them IS the win. Rate-limited
  -- (mod-240, offset from the render [DBUF-STATS] cadence).
  when (forceIncrEnabled && wiFrameCount wi `mod` 240 == 17) $
    hPutStrLn stderr ("[DBUF-FORCE] f=" ++ show (wiFrameCount wi)
      ++ " forced=" ++ show nRawForced ++ "/" ++ show (Map.size objRaw)
      ++ (if fullForce then " FULL" else "")
      ++ " angVelMs=" ++ show (fromIntegral (bsAngVelUs stages) / 1000 :: Double)
      ++ " forceMs=" ++ show (fromIntegral (bsForceUs stages) / 1000 :: Double))
  -- ── [NBFORCE-ORACLE] — NEVER-BLOCK's gate. Period 241, PRIME and coprime to the
  -- 240 the crumb above (and every mod-240 sampler in this module) sits on, so it
  -- walks the phases instead of locking onto one.
  --
  -- 'dblN' IS THE GATE and it must read 0: a ticket whose force pass was recorded
  -- twice means two passes forced the same record set — the two-threads-one-thunk
  -- condition the AV contract forbids. 'selfN'/'wkrN' say WHICH thread discharged
  -- the barrier, so a zero in the gate cannot be confused with a lane that never
  -- fired (the vacuity obligation): selfN==0 means the render thread never once
  -- self-served and the leg proves reachability only.
  when (wiFrameCount wi `mod` 241 == 0) $ do
    (lastT, dbl, sN, wN, foN) <- readIORef (rwNbLedger rw)
    hPutStrLn stderr ("[NBFORCE-ORACLE] f=" ++ show (wiFrameCount wi)
      ++ " lastTicket=" ++ show lastT
      ++ " dblN=" ++ show dbl
      ++ " selfN=" ++ show sN ++ " wkrN=" ++ show wN
      ++ " fullOverlapN=" ++ show foN
      ++ " nb=" ++ (if neverBlockEnabled then "1" else "0")
      ++ (if neverBlockNegCtl then " NEGCTL" else "")
      ++ (if dbl == 0 then " OK" else " DOUBLE-FORCE"))
  -- RESOLVE RELOCATION INC-1: release the joint-snapshot claim at bundle publish.
  -- After this point the render thread may overwrite that slot again; nothing
  -- below reads 'jsMats'. CAS inside, so this can never clear a newer claim.
  c_scene_joint_snapshot_release jsTok
  -- [BMAP] (2026-08-05): fold this bundle's stage split into the process-cumulative
  -- worker accumulator. Sited HERE — at the end of buildBundle, on the worker thread —
  -- rather than at the render-side [DBUF-BUILD] print, because the render thread can
  -- re-serve the SAME bundle on a later frame (bundleAge>1) and would then double-count
  -- a build that only happened once. One build, one fold, by construction.
  accumWorkerStages stages
  -- RESOLVE-62: the resolve stage's sub-split, folded on the SAME principle and at
  -- the SAME site (one build, one fold — the render thread can re-serve a bundle,
  -- so a render-side fold would double-count a build that happened once).
  accumRStage mLive tAngVel
  pure bundle { rbBuildUs = buildUs, rbStageUs = stages }

-- ---------------------------------------------------------------------------
-- [BMAP] worker-stage accumulator (2026-08-05)
-- ---------------------------------------------------------------------------
-- The scene double-buffer worker is a GHC green thread that migrates across
-- capability OS threads (the resolve stage makes a synchronous FFI call, which
-- releases the capability), so the engine's per-tid ledger can never NAME it — it
-- lands in the anonymous `tid-*` pool that is ~48% of settled process CPU. These
-- counters are what lets [BMAP] name it: cumulative microseconds per stage, folded
-- once per built bundle. Every field is strict, so `atomicModifyIORef'` forcing the
-- record to WHNF forces all of them — no thunk chain can build across bundles.
--
-- UNIT HONESTY: these are the existing WALL brackets ([DBUF-BUILD]'s), not thread
-- CPU. [BMAP] reconciles them against the directly-measured anonymous CPU pool and
-- says so on its own line; it never lets them inflate the process total.

-- ---------------------------------------------------------------------------
-- [READYLANE] — the barrier's per-lane attribution (L2-R1, 2026-08-06)
-- ---------------------------------------------------------------------------
-- WHY THIS EXISTS. `bsReadyUs` is NOT the ready fold. It is
-- @usDelta tCullSort tSpinners@ — the wall of a three-lane fan-out
-- (@ready ∥ palPre ∥ spinners@) — and `tReady`/`tPalPre` are pinned to `tSpinners`
-- UNCONDITIONALLY (:3668-3669), so `bsPalPreUs` and `bsSpinnersUs` print 0.00 in
-- BOTH arms, `OPENGIRL_WORKER2=0` included. Those zeros are STRUCTURAL, not
-- measurements: the 2026-08-06 W2OFF attribution leg read them as "palPre/spinners
-- cost nothing at this venue" and concluded the ready fold owns the wall. It cannot
-- have shown that. Under WORKER2=0 the three lanes run sequentially and
-- `bsReadyUs` is their SUM — so 11.3-12.6 ms is the sum of the WHOLE consumer
-- slice, attributable to no lane in particular.
--
-- Relocating one lane out of a max() barrier moves the wall by ZERO unless that
-- lane owns the max. So the wall had to be split before any relocation could be
-- aimed, and this is the split:
--
--   grpMs  Phase-A grouping (READY-INCR detect+apply+publish, or the legacy
--          refold). INLINE on the SDB worker, BEFORE the fan-out ⇒ in SERIES with
--          every lane. This is the term the "ready fold" name usually means.
--   rdyMs  the readyJob NF force. Runs INLINE (head of 'runConsumerJobs').
--   palMs  the palPre fold + force. Helper thread (or inline under WORKER2=0).
--   spnMs  spinner selection + force. Helper thread (ditto).
--   mrgMs  the single-threaded parent-memo merge, after the join.
--   crit   grp + mrg + (max lane | sum of lanes under WORKER2=0) — the modelled
--          critical path. `wall - crit` is the residual (barrier + scheduling +
--          anything else sited in the bracket) and is printed, never hidden.
--
-- HONESTY RAILS BUILT IN:
--   * `skip=` counts bundles dropped from the average because a mod-240 oracle was
--     sited inside the bracket that bundle (offsets 0..23). A guard that closes an
--     instrument's window makes its zeros vacuous unless the closed time is counted.
--   * L2-R4: `skip=` counted WHEN the instrument stopped watching but never HOW
--     MUCH it stopped watching, and that hole cost R3 a verdict.
--
--     `[DBUF-BUILD]` prints ONE bundle's stage split at render-frame `mod 240 == 0`.
--     It brackets the IDENTICAL interval this line calls `wallMs`: `bsReadyUs` ==
--     `usDelta tCullSort tReady` and `tReady` is pinned to `tSpinners`, so
--     `bsReadyUs == wallUs` BY CONSTRUCTION. Two numbers over one interval can only
--     disagree by the POPULATION each averages, and R3 read their 2.4 ms
--     disagreement as ~2.0 ms of work "relocating past `tSpinners`". It cannot have
--     been that: work past `tSpinners` lands in `bsForceUs`, and `force=` reads
--     ~0.00 on all four of R3's arms and 0.06 ms all-bundle here.
--
--     MEASURED, not assumed: `phase=` on the [DBUF-BUILD] line reads **239** in
--     every window of every leg (age=1 ⇒ `rbFrameStamp = renderFrame - 1`). Phase
--     239 is CLEAN by this instrument's own predicate (`>= 24`), so the bias is NOT
--     skip-window contamination — that was R4's first guess and the log refuted it.
--     What it IS: a deterministic FIXED-PHASE single-bundle sample that sits ~2.0 ms
--     above the all-bundle mean. The sub-cause of phase 239's expense is NOT
--     identified here and is not claimed.
--
--     `dirtyWallMs=`/`allWallMs=` close the reporting hole regardless: the excluded
--     population now states its own cost, and `allWallMs` is the population-weighted
--     mean that a stage line may legitimately be compared against.
--   * `lost=` counts bundles where a lane never stamped its end (the job threw and
--     'consumerHelper' swallowed it). Those bundles are dropped, not averaged as 0.
--   * `palOff=` counts bundles where `wiPalPrepOn` was False — `palMs` is then 0 BY
--     GATE and reading it as "palPre is cheap" would be exactly the error above.
--   * every mean prints with its denominator `n=`, so a vacuous window reads as one.
data LaneAccum = LaneAccum
  { lcN      :: !Int64, lcSkip   :: !Int64, lcLost  :: !Int64
  , lcWall   :: !Int64, lcGrp    :: !Int64, lcRdy   :: !Int64
  , lcPal    :: !Int64, lcSpn    :: !Int64, lcMrg   :: !Int64
  , lcCrit   :: !Int64
  , lcOwnR   :: !Int64, lcOwnP   :: !Int64, lcOwnS  :: !Int64
  , lcIncr   :: !Int64, lcRefold :: !Int64, lcOff   :: !Int64
  , lcEditS  :: !Int64, lcPalOff :: !Int64, lcVis   :: !Int64
  , lcEng    :: !Int64   -- ^ L2-R2: the engine lane call (serial, in series)
    -- L2-R4: the EXCLUDED populations' own bracket cost. Same `wallUs` term as
    -- `lcWall`, accumulated over the bundles this instrument refuses to average.
    -- Without these, `skip=`/`lost=` say an exclusion happened but not what it
    -- was worth, and a reader has no way to reconstruct the all-bundle mean that
    -- `[DBUF-BUILD]`/`[BSTAGE]` actually report.
  , lcSkipWall :: !Int64, lcLostWall :: !Int64
    -- L2-R4: palMs sub-split. `lcPalSplitN` is their OWN denominator — palPre can
    -- be gated off or throw, and those bundles are excluded here while still
    -- counting in `lcN`. Dividing these by `lcN` would silently deflate both.
  , lcPalFold :: !Int64, lcPalNf :: !Int64, lcPalSplitN :: !Int64
    -- L2-R5: grpMs sub-split, same OWN-DENOMINATOR discipline. `lcGrpSplitN`
    -- counts only bundles the INCREMENTAL arm served — the refold arm has no
    -- detect pass, so dividing by `lcN` would deflate both halves by the
    -- refold rate (~1-13 per 240 window) and hide it.
  , lcGrpDet :: !Int64, lcGrpApp :: !Int64, lcGrpSplitN :: !Int64
  }

emptyLaneAccum :: LaneAccum
emptyLaneAccum = LaneAccum 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0

{-# NOINLINE laneAccumRef #-}
laneAccumRef :: IORef LaneAccum
laneAccumRef = unsafePerformIO (newIORef emptyLaneAccum)

-- | Bracket one consumer lane. Writes ELAPSED µs into the lane's private ref.
-- Initialised to (-1) by the caller: 'consumerHelper' runs each job under 'try',
-- so an exception would skip the end-stamp — leaving 0 (reads as "free") unless
-- the un-stamped case is distinguishable. It is: the caller drops the bundle.
{-# INLINE timeLane #-}
timeLane :: IORef Int64 -> IO () -> IO ()
timeLane ref act = do
  !t0 <- getMonotonicTimeNSec
  act
  !t1 <- getMonotonicTimeNSec
  writeIORef ref $! fromIntegral ((t1 - t0) `div` 1000)

-- | Fold one bundle's lane split into the window accumulator and print every
-- 'laneWindowBundles' CLEAN bundles. Bundle-paced, not frame-paced: bundles are
-- what carries the cost, and the render thread can re-serve one bundle for
-- several frames.
laneWindowBundles :: Int64
laneWindowBundles = 240

accumLanes :: Bool -> Bool -> LaneAccum -> IO ()
accumLanes clean stamped one
  | not readyLaneEnabled = pure ()
  | otherwise = do
      mOut <- atomicModifyIORef' laneAccumRef $ \a ->
        let bump | not clean   = a { lcSkip = lcSkip a + 1
                                   , lcSkipWall = lcSkipWall a + lcWall one }
                 | not stamped = a { lcLost = lcLost a + 1
                                   , lcLostWall = lcLostWall a + lcWall one }
                 | otherwise = a
                     { lcN     = lcN a     + 1
                     , lcWall  = lcWall a  + lcWall one , lcGrp   = lcGrp a   + lcGrp one
                     , lcRdy   = lcRdy a   + lcRdy one  , lcPal   = lcPal a   + lcPal one
                     , lcSpn   = lcSpn a   + lcSpn one  , lcMrg   = lcMrg a   + lcMrg one
                     , lcCrit  = lcCrit a  + lcCrit one
                     , lcOwnR  = lcOwnR a  + lcOwnR one , lcOwnP  = lcOwnP a  + lcOwnP one
                     , lcOwnS  = lcOwnS a  + lcOwnS one
                     , lcIncr  = lcIncr a  + lcIncr one , lcRefold = lcRefold a + lcRefold one
                     , lcOff   = lcOff a   + lcOff one  , lcEditS = lcEditS a + lcEditS one
                     , lcPalOff= lcPalOff a+ lcPalOff one, lcVis  = lcVis a   + lcVis one
                     , lcEng   = lcEng a   + lcEng one
                     , lcSkipWall = lcSkipWall a, lcLostWall = lcLostWall a
                     , lcPalFold   = lcPalFold a   + lcPalFold one
                     , lcPalNf     = lcPalNf a     + lcPalNf one
                     , lcPalSplitN = lcPalSplitN a + lcPalSplitN one
                     , lcGrpDet    = lcGrpDet a    + lcGrpDet one
                     , lcGrpApp    = lcGrpApp a    + lcGrpApp one
                     , lcGrpSplitN = lcGrpSplitN a + lcGrpSplitN one
                     }
        in if lcN bump >= laneWindowBundles
             then (emptyLaneAccum, Just bump)
             else (bump, Nothing)
      case mOut of
        Nothing -> pure ()
        Just a  -> do
          hPutStrLn stderr (renderLaneWindow a)
          -- ── [BSTAGE] (L2-R4): the UNBIASED per-bundle stage split.
          --
          -- WHY THIS EXISTS. The ladder A/B'd worker stages on `[DBUF-BUILD]`,
          -- which prints ONE bundle's `rbStageUs` at render-frame `mod 240 == 0`.
          -- That bundle is drawn at a FIXED phase (measured: `phase=239`, every
          -- window, every leg), and a fixed-phase sample of one bundle in 240 is
          -- not the mean of 240 bundles: it reads ~2.0 ms above the all-bundle
          -- mean here. R3's `totalMs` bar failed on exactly that artefact.
          --
          -- `workerStageAccumRef` already folds EVERY bundle (`accumWorkerStages`,
          -- unconditional, on the worker thread, one build one fold). This is a
          -- pure read of it, differenced per window and divided by the BUNDLE
          -- count — not by frames, which is what `[BMAP]` divides by (correct for
          -- a CPU-share map, wrong for a per-bundle stage mean; they coincide only
          -- while bundles == frames, and `nB=` below is printed so that assumption
          -- is never silent).
          --
          -- `ready` here and `[READYLANE] allWallMs` are the SAME interval over the
          -- SAME population and must agree; that equality is this instrument's own
          -- self-check, and it is what makes the stage-minus-bracket gap meaningful.
          (bNow, sNow) <- workerStageSnapshot
          (bOld, sOld) <- readIORef bstageBaseRef
          writeIORef bstageBaseRef (bNow, sNow)
          let sub x y = if x >= y then x - y else x   -- monotone counters; never negative
              !dB = sub bNow bOld
              !dS = if null sOld then sNow else zipWith sub sNow sOld
          when (dB > 0) $ hPutStrLn stderr (renderBStage dB dS)
          -- RESOLVE-62: the resolve stage's own split, on the SAME window, so
          -- [RSTAGE] stage= and [BSTAGE] resolve= are two readings of one interval
          -- and their disagreement is this instrument's self-check.
          mRS <- renderRStage
          case mRS of { Just s -> hPutStrLn stderr s; Nothing -> pure () }

renderLaneWindow :: LaneAccum -> String
renderLaneWindow a =
  "[READYLANE] n=" ++ show n ++ " skip=" ++ show (lcSkip a)
    ++ " lost=" ++ show (lcLost a)
    ++ " w2=" ++ (if worker2Enabled then "1" else "0")
    ++ " | wallMs=" ++ ms (lcWall a) ++ " critMs=" ++ ms (lcCrit a)
    ++ " residMs=" ++ ms (lcWall a - lcCrit a)
    -- L2-R4: what the exclusions were WORTH, and the all-bundle mean they imply.
    -- `dirtyWallMs` is the mean bracket cost of the skip+lost bundles (the mod-240
    -- oracle window). `allWallMs` is the population-weighted mean over EVERY
    -- bundle -- the only [READYLANE] number directly comparable to a stage line
    -- like [BSTAGE]/[DBUF-BUILD], which never filter. Printed with `dirtyN=` so a
    -- vacuous denominator reads as one.
    ++ " | dirtyN=" ++ show nDirty ++ " dirtyWallMs=" ++ msD dirtyWall nDirty
    ++ " allWallMs=" ++ msD (lcWall a + dirtyWall) (lcN a + nDirty)
    ++ " | grpMs=" ++ ms (lcGrp a)
    -- L2-R5 grpMs split, on its OWN denominator (`grpSplitN` = incremental-arm
    -- bundles only). `grpDetMs` is the O(vis) diff of this bundle's visIndex
    -- against the previous bundle's; `grpAppMs` is everything that follows it,
    -- and `editN` above says how many entries that apply actually touches.
    ++ " grpSplitN=" ++ show (lcGrpSplitN a)
    ++ " grpDetMs=" ++ msD (lcGrpDet a) (lcGrpSplitN a)
    ++ " grpAppMs=" ++ msD (lcGrpApp a) (lcGrpSplitN a)
    ++ " rdyMs=" ++ ms (lcRdy a)
    ++ " palMs=" ++ ms (lcPal a) ++ " spnMs=" ++ ms (lcSpn a)
    -- L2-R4 palMs split, on its OWN denominator. palFoldMs is "demand the lazy
    -- fold + walk the pairs spine" (the fold is billed HERE because goPairs is
    -- what forces it); palNfMs is the deep-force walk over structure already
    -- built. R2 hypothesised ~1.3 ms of palMs is the surviving
    -- `Map.lookup lid parentCache0`; that lookup lives INSIDE the fold, so it can
    -- only be in palFoldMs -- this split bounds it without moving anything.
    ++ " palSplitN=" ++ show (lcPalSplitN a)
    ++ " palFoldMs=" ++ msD (lcPalFold a) (lcPalSplitN a)
    ++ " palNfMs=" ++ msD (lcPalNf a) (lcPalSplitN a)
    ++ " mrgMs=" ++ ms (lcMrg a) ++ " engMs=" ++ ms (lcEng a)
    ++ " | owner rdy=" ++ show (lcOwnR a) ++ " pal=" ++ show (lcOwnP a)
    ++ " spn=" ++ show (lcOwnS a)
    ++ " | incr=" ++ show (lcIncr a) ++ " refold=" ++ show (lcRefold a)
    ++ " incrOff=" ++ show (lcOff a)
    ++ " editN=" ++ avg (lcEditS a) (max 1 (lcIncr a))
    ++ " palOff=" ++ show (lcPalOff a)
    ++ " vis=" ++ show (lcVis a `div` n)
 where
  !n = max 1 (lcN a)
  !nDirty    = lcSkip a + lcLost a
  !dirtyWall = lcSkipWall a + lcLostWall a
  ms tot = show (fromIntegral (round (fromIntegral tot / fromIntegral n / 10 :: Double) :: Int)
                   / 100 :: Double)
  -- Same rounding as 'ms' but with an EXPLICIT denominator, so the two new means
  -- divide by their own populations rather than by the clean-bundle count.
  msD tot d = show (fromIntegral (round (fromIntegral tot / fromIntegral (max 1 d) / 10 :: Double) :: Int)
                      / 100 :: Double)
  avg tot d = show (fromIntegral (round (fromIntegral tot * 100 / fromIntegral d :: Double) :: Int)
                      / 100 :: Double)

-- | [BSTAGE] window base — the previous window's @workerStageSnapshot@. Kept here
-- rather than shared with [BMAP]'s base, because [BMAP] is frame-paced and
-- opt-outable (@OPENGIRL_BMAP=0@) while this line is bundle-paced and rides the
-- [READYLANE] window; two consumers differencing one base would each see half the
-- deltas. Cumulative counters, so a private base costs one tuple.
{-# NOINLINE bstageBaseRef #-}
bstageBaseRef :: IORef (Int64, [Int64])
bstageBaseRef = unsafePerformIO (newIORef (0, []))

-- | Render the unbiased per-bundle stage split. @nB@ is the bundle count the means
-- divide by and is printed FIRST: every mean here is vacuous without it, and the
-- whole reason this instrument exists is that a stage number was read for two rungs
-- without its denominator. The seven stages are contiguous and non-overlapping, so
-- @total@ is their sum by construction (the 'BuildStages' invariant) and any drift
-- between @total@ and the seven is an accumulator bug, not a measurement.
renderBStage :: Int64 -> [Int64] -> String
renderBStage nB ss =
  "[BSTAGE] nB=" ++ show nB ++ " | total=" ++ msB (sum ss)
    ++ concat [ " " ++ nm ++ "=" ++ msB v | (nm, v) <- zip workerStageNames ss ]
 where
  msB tot = show (fromIntegral (round (fromIntegral tot / fromIntegral (max 1 nB) / 10 :: Double) :: Int)
                    / 100 :: Double)

-- | [READYLANE] opt-out (**default ON**, @OPENGIRL_READYLANE=0@). Two
-- 'getMonotonicTimeNSec' per lane per bundle + one 'atomicModifyIORef'' — the
-- same shape and the same cost class as the [BMAP] stage accumulator that already
-- runs unconditionally on this thread.
{-# NOINLINE readyLaneEnabled #-}
readyLaneEnabled :: Bool
readyLaneEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READYLANE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- ===========================================================================
-- RESOLVE-62: [RSTAGE] — the UNBIASED per-bundle split of the RESOLVE stage.
-- ===========================================================================
--
-- WHY THIS EXISTS. [BSTAGE] says @resolve=6.20@ and nothing else in the tree says
-- what is inside it. The only split that existed — [RESOLVERELOC-LIVE]'s
-- marshalMs\/resolveMs\/hudMs — is a SPOT SAMPLE of one bundle at frame
-- @mod 240 == 3@, i.e. exactly the instrument class L2-R4 convicted. Its stage
-- total read 5.63-6.94 across four master-equivalent legs against a [BSTAGE]
-- mean of 6.37-6.53: it brackets the truth, it does not measure it.
--
-- This accumulates the SAME three brackets the arm already takes, on EVERY
-- LiveOk bundle, and prints per-bundle means on the [READYLANE]\/[BSTAGE] window.
-- No new timestamps are taken: 'ResolveLive' already carries all four values, so
-- the instrument's own cost is one 'atomicModifyIORef'' per bundle.
--
-- OWN DENOMINATOR (@n=@): only LiveOk bundles carry a split, so a leg with
-- fallbacks divides by the LiveOk count and prints it. Dividing by the [BSTAGE]
-- bundle count would deflate every term by the fallback rate and hide it.
--
-- RESID is printed rather than assumed zero. It is
-- @stage - (marshal + eng + hud)@ — the arm-entry work outside all three
-- brackets (the ring pick, the force-release handshake). Measured at 0.004 ms; if
-- it ever grows, that growth is visible here instead of silently inflating the
-- reader's mental model of one of the three named terms.
--
-- TRAIN NOTE (2026-08-09): ported from resolve62 WITHOUT the HUDPRUNE increment,
-- which is PARKED (3 versions, 3 non-results, v3 CFFC confounded). The upstream
-- line carried a @hudPrune=@ arm label; it is dropped here because the lever it
-- named does not exist in this tree.
data RStageAccum = RStageAccum
  { raN      :: !Int64   -- ^ LiveOk bundles folded (the denominator, printed)
  , raStage  :: !Int64   -- ^ tResolve - tAngVel, the whole [BSTAGE] `resolve` term
  , raMarsh  :: !Int64   -- ^ rlMarshalNs   (maps + poke)
  , raIsect  :: !Int64   -- ^ rlIsectNs     (the map-construction half of marsh)
  , raEng    :: !Int64   -- ^ rlEngResNs    (scene_resolve_transforms_ex)
  , raHud    :: !Int64   -- ^ rlHudNs       (buildHudResolved)
  , raNIn    :: !Int64   -- ^ rows marshaled, so a crowd-drift read is on the line
  , raNOut   :: !Int64   -- ^ rows the engine emitted
  , raSkipN  :: !Int64   -- ^ non-LiveOk bundles seen in this window (bail / NA / =0)
  }

emptyRStage :: RStageAccum
emptyRStage = RStageAccum 0 0 0 0 0 0 0 0 0

{-# NOINLINE rstageAccumRef #-}
rstageAccumRef :: IORef RStageAccum
rstageAccumRef = unsafePerformIO (newIORef emptyRStage)

-- | Fold one bundle. Called UNCONDITIONALLY from 'buildBundle' — including on the
-- bundles [READYLANE] excludes as "dirty", because the resolve stage's oracles are
-- not the ones that make a bundle dirty and dropping them here would re-introduce
-- exactly the population mismatch [BSTAGE] exists to remove.
{-# INLINE accumRStage #-}
accumRStage :: Maybe ResolveLive -> Word64 -> IO ()
accumRStage mlr tAngVel = case mlr of
  Nothing -> atomicModifyIORef' rstageAccumRef $ \a -> (a { raSkipN = raSkipN a + 1 }, ())
  Just lr -> atomicModifyIORef' rstageAccumRef $ \a ->
    let us t = fromIntegral (t `div` 1000) :: Int64
    in ( a { raN     = raN a     + 1
           , raStage = raStage a + us (rlTResolve lr - tAngVel)
           , raMarsh = raMarsh a + us (rlMarshalNs lr)
           , raIsect = raIsect a + us (rlIsectNs lr)
           , raEng   = raEng a   + us (rlEngResNs lr)
           , raHud   = raHud a   + us (rlHudNs lr)
           , raNIn   = raNIn a   + fromIntegral (rlNIn lr)
           , raNOut  = raNOut a  + fromIntegral (rlNOut lr)
           }
       , () )

-- | Drain + render. Called from the [BSTAGE] print site so the two lines describe
-- the same window and can be read against each other.
renderRStage :: IO (Maybe String)
renderRStage = do
  a <- atomicModifyIORef' rstageAccumRef (\x -> (emptyRStage, x))
  if raN a == 0 && raSkipN a == 0
    then pure Nothing
    else do
      let !n = max 1 (raN a)
          ms t = show (fromIntegral (round (fromIntegral t / fromIntegral n / 10 :: Double) :: Int)
                         / 100 :: Double)
          cnt t = show (t `div` n)
          !resid = raStage a - raMarsh a - raEng a - raHud a
      pure $ Just $
        "[RSTAGE] n=" ++ show (raN a) ++ " skip=" ++ show (raSkipN a)
          ++ " | stage=" ++ ms (raStage a)
          ++ " marshal=" ++ ms (raMarsh a) ++ " isect=" ++ ms (raIsect a)
          ++ " poke=" ++ ms (raMarsh a - raIsect a)
          ++ " eng=" ++ ms (raEng a) ++ " hud=" ++ ms (raHud a)
          ++ " resid=" ++ ms resid
          ++ " | nIn=" ++ cnt (raNIn a) ++ " nOut=" ++ cnt (raNOut a)

-- ===========================================================================
-- L2-R2 (2026-08-06): the palPre + spinner lanes, relocated engine-side and
-- SHARDED across the job pool from the SDB worker's FFI call.
--
-- L2-R1 measured the barrier as a three-lane max(): palPre 5.78 ms owns it in
-- 95% of settled bundles, spinners 4.65 ms in the other 5%, ready 0 of 2640.
-- Cutting either ALONE is worth ~1.2 ms because the other becomes the new max;
-- the PAIR is worth ~5.5 ms. Hence one rung, both lanes.
--
-- PER-LANE OPT-OUTS (default ON per CLAUDE.md; each restores the Haskell fold
-- VERBATIM — the folds are not deleted, they are the else-branch and the
-- oracle's reference):
--   OPENGIRL_L2R2=0        both lanes off (the A/B control arm)
--   OPENGIRL_L2R2_PAL=0    palPre lane only -> Haskell fold
--   OPENGIRL_L2R2_SPIN=0   spinner lane only -> Haskell fold
--   OPENGIRL_L2R2_NEGCTL=1 POSITIVE CONTROL: corrupt one engine spinner LID and
--                          one attach entry so [WORKER2-ORACLE] driftN MUST be
--                          nonzero. Proves the comparator is live end-to-end.
-- Engine side: OPENGIRL_L2R2_LANES=0 forces the serial arm inside the kernel,
-- OPENGIRL_L2R2_SHARDS=<n> sets the shard count.
{-# NOINLINE l2r2Enabled #-}
l2r2Enabled :: Bool
l2r2Enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_L2R2"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

{-# NOINLINE l2r2PalEnabled #-}
l2r2PalEnabled :: Bool
l2r2PalEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_L2R2_PAL"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

{-# NOINLINE l2r2SpinEnabled #-}
l2r2SpinEnabled :: Bool
l2r2SpinEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_L2R2_SPIN"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

{-# NOINLINE l2r2NegCtlEnabled #-}
l2r2NegCtlEnabled :: Bool
l2r2NegCtlEnabled = unsafePerformIO $
  (== Just "1") <$> lookupEnv "OPENGIRL_L2R2_NEGCTL"

-- | PALROOTS (2026-09-04) — DEFAULT-ON opt-out (@OPENGIRL_PALROOTS=0@): the SDB worker
-- publishes 'ppAvRoots' (the dedup'd avatar-root set of its palPre pairs) and the render
-- side builds @skinAvSet@ from it instead of a per-frame ~10k-element LLUUID
-- @Set.fromList@. =0 => 'ppAvRoots' is 'Set.empty' and the render side runs the exact
-- legacy lazy expression (byte-identical, unforced until @Set.toList activeSet@).
{-# NOINLINE palRootsEnabled #-}
palRootsEnabled :: Bool
palRootsEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALROOTS"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | PALROOTS NEGATIVE CONTROL (@OPENGIRL_PALROOTS_NEGCTL=1@, gate-leg-only, default-OFF):
-- the worker drops ONE root from 'ppAvRoots' so the render-side @[PALPREP-W]@ oracle's
-- @roots=@ arm MUST report drift every oracle frame. A green oracle is trusted only after
-- this has been seen to fire.
{-# NOINLINE palRootsNegCtlEnabled #-}
palRootsNegCtlEnabled :: Bool
palRootsNegCtlEnabled = unsafePerformIO $
  (== Just "1") <$> lookupEnv "OPENGIRL_PALROOTS_NEGCTL"

-- | PALREHOME-TAB (2026-09-04) — DEFAULT-ON opt-out (@OPENGIRL_PALREHOME_TAB=0@): the
-- SDB worker ships 'ppPairTab' and the render-side palRehome walk enumerates that
-- POD table (peeks + Word64 compares) instead of pointer-chasing ~10k boxed
-- (SceneObject, SceneObject) pairs. =0 => 'ppPairTab' is 'Nothing' and the render
-- side runs the verbatim legacy walk.
{-# NOINLINE palRehomeTabEnabled #-}
palRehomeTabEnabled :: Bool
palRehomeTabEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALREHOME_TAB"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | PALREHOME-TAB NEGATIVE CONTROL (@OPENGIRL_PALREHOME_TAB_NEGCTL=1@, gate-leg-only,
-- default-OFF): the render-side @[PALREHOME-TAB]@ oracle perturbs ONE legacy row
-- of its reference derivation, so the positional table-vs-legacy compare MUST
-- report mism>=1 on every oracle walk. Perturbs the REFERENCE, never the live table.
{-# NOINLINE palRehomeTabNegCtlEnabled #-}
palRehomeTabNegCtlEnabled :: Bool
palRehomeTabNegCtlEnabled = unsafePerformIO $
  (== Just "1") <$> lookupEnv "OPENGIRL_PALREHOME_TAB_NEGCTL"

-- ────────────────────────────────────────────────────────────────────────────
-- L2-R5 — PRICING THE palPre FOLD'S TWO Map.lookups (MEASUREMENT DIAL, OFF).
-- ────────────────────────────────────────────────────────────────────────────
-- R4 split `palMs` into `palFoldMs` 2.30 + `palNfMs` 0.01 and handed Rung 5 a
-- 2.30 ms traversal with the instruction: PRICE IT BEFORE MOVING IT. R2's
-- hypothesis ("~1.3 ms is the surviving `Map.lookup lid parentCache0`") has
-- never been measured by anyone, and R1 already lost a rung to moving something
-- whose cost had been assumed.
--
-- WHY NOT A SUB-BRACKET. R4's own rule: the five accumulators come out of ONE
-- lazy traversal, so whichever force lands first pays for all of it. Bracketing
-- "the lookup" inside the step would need a per-object timer call — 9 700
-- `getMonotonicTimeNSec` pairs per bundle, which costs far more than the thing
-- being measured and changes the loop it measures.
--
-- THE METHOD — DOUBLE THE WORK, NOT SPLIT IT. Each arm runs ONE of the two
-- lookups a SECOND time and uses the second result. Because both lookups are
-- pure functions of the same key over the same map, the second result is EQUAL
-- to the first by construction:
--
--     palFoldMs(dup X) - palFoldMs(default)  ==  the cost of ONE X lookup
--
-- Two properties make this honest where a bracket would lie:
--   * it is SEMANTICS-PRESERVING. No product changes, so [WORKER2-ORACLE],
--     [PALPREP-W] and [SPINNER-ORACLE] must stay clean on the priced arms —
--     and that cleanliness is the proof the arm added WORK and nothing else.
--     A drifting oracle on a priced leg falsifies the measurement outright.
--   * it needs no new bracket. The number comes out of `palFoldMs`, the same
--     already-validated timer R4 shipped, on its own `palSplitN` denominator.
--
-- DEFEATING CSE. `-fcse` would happily share two textually identical
-- `Map.lookup k m` calls and the arm would measure nothing. The duplicate
-- therefore looks up `k + l2r5PriceZ`, where 'l2r5PriceZ' is a NOINLINE
-- runtime value the optimiser cannot prove is zero. It IS zero unless the
-- NEGCTL below sets it.
--
--   OPENGIRL_L2R5_PRICE=raw   duplicate `Map.lookup apLid objRaw`   (~19 k rows)
--   OPENGIRL_L2R5_PRICE=pc    duplicate `Map.lookup lid parentCache0` (~9.7 k rows)
--   OPENGIRL_L2R5_PRICEZ=<n>  ⚠ NEGCTL ONLY. Nonzero perturbs the DUPLICATE's
--                             key, so the priced arm's products really do
--                             change and [WORKER2-ORACLE] MUST drift. It exists
--                             so "the oracles were clean on the priced arms"
--                             is a non-vacuous statement. NEVER a shipping value.
--
-- Both dials are OFF by default and the default arm pays only two predictable
-- branches per visible object. That perturbation is NOT assumed to be free —
-- it is measured against R4's own pre-change `palFoldMs` and reported.
{-# NOINLINE l2r5PriceRaw #-}
l2r5PriceRaw :: Bool
l2r5PriceRaw = unsafePerformIO $
  (\v -> v == Just "raw" || v == Just "both") <$> lookupEnv "OPENGIRL_L2R5_PRICE"

{-# NOINLINE l2r5PricePc #-}
l2r5PricePc :: Bool
l2r5PricePc = unsafePerformIO $
  (\v -> v == Just "pc" || v == Just "both") <$> lookupEnv "OPENGIRL_L2R5_PRICE"

-- | The optimiser-opaque ZERO. Read from the environment so GHC cannot see it
-- is a constant; 0 unless the NEGCTL above deliberately sets it.
-- | OPENGIRL_L2R5_GRPDIFF — **DEFAULT-ON opt-OUT.** @=0@ restores
-- 'readyIncrDetectLookup' (the per-key `IntMap.lookup` detect) verbatim; it is
-- not deleted, it is the else-branch AND the [L2R5-DETECT-ORACLE] reference.
{-# NOINLINE readyDetectMergeEnabled #-}
readyDetectMergeEnabled :: Bool
readyDetectMergeEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_L2R5_GRPDIFF"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | OPENGIRL_L2R5_GRPDIFF_ORACLE — default-ON. Period 241, COPRIME to 240 by
-- design (R4's sampler/oracle phase-lock rule, applied up front).
{-# NOINLINE readyDetectOracleEnabled #-}
readyDetectOracleEnabled :: Bool
readyDetectOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_L2R5_GRPDIFF_ORACLE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | OPENGIRL_L2R5_GRPDIFF_NEGCTL — gate-leg only. APPENDS a bogus lid to the
-- comparator's copy (never drops: the real lists can be empty at settle and a
-- drop would silently no-op) ⇒ [L2R5-DETECT-ORACLE] mism MUST be > 0.
{-# NOINLINE readyDetectNegCtlEnabled #-}
readyDetectNegCtlEnabled :: Bool
readyDetectNegCtlEnabled = unsafePerformIO $
  (== Just "1") <$> lookupEnv "OPENGIRL_L2R5_GRPDIFF_NEGCTL"

{-# NOINLINE l2r5PriceZ #-}
l2r5PriceZ :: Word32
l2r5PriceZ = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_L2R5_PRICEZ"
  pure $! case v >>= \s -> case reads s of { [(n, "")] -> Just n; _ -> Nothing } of
            Just n  -> n
            Nothing -> 0

-- | L2-R2/R3 recovery + engagement census, printed by [L2R3] each window.
-- (calls, engaged, genSkew, ceilHit, refused, exception, spare).
-- A recovery path that never counts its activations is a recovery path nobody
-- can prove ran, so every fallback arm bumps exactly one of these.
-- T2 (2026-10-27): every bump bangs the old fields, so at most one thunk per field is pending
-- (modifyIORef' alone forces only the tuple). Here the [L2R3] print already bounds the chains.
{-# NOINLINE l2r2StatRef #-}
l2r2StatRef :: IORef (Int64, Int64, Int64, Int64, Int64, Int64, Int64)
l2r2StatRef = unsafePerformIO (newIORef (0,0,0,0,0,0,0))

-- | Wall time (us) of the engine lane call, INCLUDING the Haskell-side key
-- marshal. This is serial cost on the SDB worker and is reported as its own
-- [READYLANE] term (@engMs@) so it can never hide inside @residMs@.
{-# NOINLINE l2r2EngUsRef #-}
l2r2EngUsRef :: IORef Int64
l2r2EngUsRef = unsafePerformIO (newIORef 0)

data StageAccum = StageAccum
  { saBundles  :: !Int64
  , saAngVel   :: !Int64
  , saResolve  :: !Int64
  , saCullSort :: !Int64
  , saReady    :: !Int64
  , saPalPre   :: !Int64
  , saSpinners :: !Int64
  , saForce    :: !Int64
  }

{-# NOINLINE workerStageAccumRef #-}
workerStageAccumRef :: IORef StageAccum
workerStageAccumRef = unsafePerformIO (newIORef (StageAccum 0 0 0 0 0 0 0 0))

{-# INLINE accumWorkerStages #-}
accumWorkerStages :: BuildStages -> IO ()
accumWorkerStages bs = atomicModifyIORef' workerStageAccumRef $ \a ->
  ( StageAccum
      { saBundles  = saBundles  a + 1
      , saAngVel   = saAngVel   a + bsAngVelUs   bs
      , saResolve  = saResolve  a + bsResolveUs  bs
      , saCullSort = saCullSort a + bsCullSortUs bs
      , saReady    = saReady    a + bsReadyUs    bs
      , saPalPre   = saPalPre   a + bsPalPreUs   bs
      , saSpinners = saSpinners a + bsSpinnersUs bs
      , saForce    = saForce    a + bsForceUs    bs
      }
  , () )

-- | Stage labels, index-aligned with the list 'workerStageSnapshot' returns.
-- The seven are contiguous and non-overlapping, so they sum to the worker's total
-- build wall time (the 'BuildStages' invariant).
workerStageNames :: [String]
workerStageNames = ["angVel", "resolve", "cullSort", "ready", "palPre", "spinners", "force"]

-- | @(bundles built since process start, cumulative microseconds per stage)@.
-- Cumulative and monotone; callers keep their own base and subtract.
{-# INLINE workerStageSnapshot #-}
workerStageSnapshot :: IO (Int64, [Int64])
workerStageSnapshot = do
  a <- readIORef workerStageAccumRef
  pure ( saBundles a
       , [ saAngVel a, saResolve a, saCullSort a
         , saReady a, saPalPre a, saSpinners a, saForce a ] )

-- | Local copy of OpenGirl.hs's angVel quaternion integration. Reads ONLY strict
-- scalar fields (soRot*/soAngVel*), writes soRot* — never a collection field.
{-# INLINE applyAngVelLocal #-}
applyAngVelLocal :: Float -> SceneObject -> SceneObject
applyAngVelLocal !angvelTime' !so =
  applyAngVelFrom (soAngVelX so) (soAngVelY so) (soAngVelZ so) angvelTime' so

-- | S1 Unit-4/5: the ≤64 avatar-parent walk with DECISIONS over the slim spine
-- (slParentId chain + slPCode==avatar verdicts). The RETURNED record is fetched
-- boxed from objRaw by the found avatar's lid — the palPre carry stays boxed,
-- and it is the same record 'findAvatarParent objRaw' returns (keysets equal
-- per [SLIMSPINE-KEYS]; field verdicts equal per the S0 field-audit). Every
-- miss arm returns Nothing exactly like the boxed walk.
-- ANIMESH (lane D): a marked attachment root (the hop below the avatar) is
-- 'Nothing', exactly as in 'findAvatarParent'.
-- SKELETON OWNER (lane-PET H1): with 'animeshDrawEnabled' (default) a non-avatar
-- input takes 'goOwn', the twin of 'findAvatarParent's owner walk: the marked
-- root (worn: the hop below the avatar; unattached: the parentId-0 root) is the
-- answer, fetched boxed from objRaw by its own lid. 'go' below is unchanged.
-- THE MARK is the hop's own record field (slIsSculpt/slSculptType of the work
-- item's wiSlimSpine; soIsSculpt/soSculptType of wiObjectsRaw), both captured by
-- the render thread at dispatch -- the same fields master's hide already reads. No
-- separate map, no new cross-thread read. A late mark bumps the C++ struct gen
-- (scene_object_manager.cpp insert, replaceStructural), which keys every memo of
-- this walk (wiParentGen / wiStructGen).
{-# INLINE findAvatarParentSlim #-}
findAvatarParentSlim :: SlimSpine -> Map.Map Word32 SceneObject -> SlimObj -> Maybe SceneObject
findAvatarParentSlim sp objMap sl0
  | animeshDrawEnabled && slPCode sl0 /= llPcodeAvatar = goOwn (64 :: Int) sl0
  | otherwise = go (64 :: Int) sl0
  where
    marked sl = sculptTypeMarksAnimesh (slIsSculpt sl /= 0) (slSculptType sl)
    -- CLASS HIDE (lane-PET 11-04): only a DRAW-class root owns; a HIDE-class
    -- marked root answers exactly as 'go' does (Nothing), per object.
    draws sl = sculptTypeDrawsOwn (slIsSculpt sl /= 0) (slSculptType sl)
    goOwn :: Int -> SlimObj -> Maybe SceneObject
    goOwn 0 _ = Nothing
    goOwn n sl =
      let pid = slParentId sl
      in if pid == 0
           then if draws sl then Map.lookup (slLocalId sl) objMap else Nothing
           else case IntMap.lookup (fromIntegral pid) sp of
             Just p | slPCode p == llPcodeAvatar ->
                        if marked sl
                          then (if draws sl then Map.lookup (slLocalId sl) objMap else Nothing)
                          else Map.lookup pid objMap
             Just p -> goOwn (n - 1) p
             Nothing -> Nothing
    go :: Int -> SlimObj -> Maybe SceneObject
    go 0 _ = Nothing
    go n sl =
      let pid = slParentId sl
      in if pid == 0 then Nothing
         else case IntMap.lookup (fromIntegral pid) sp of
           Just p | slPCode p == llPcodeAvatar ->
                      if sculptTypeMarksAnimesh (slIsSculpt sl /= 0) (slSculptType sl)
                        then Nothing
                        else Map.lookup pid objMap
           Just p -> go (n - 1) p
           Nothing -> Nothing

-- | S1 Unit-1: the same quaternion integration with the angVel components
-- supplied by the caller (slim spine or boxed record — values byte-identical
-- per the S0 field-audit). Zero-guard inside, so callers need no pre-check.
-- ---------------------------------------------------------------------------
-- [NANHUNT] CATALOG #13 -- birth-vs-propagation detector for the angular
-- velocity integrator. See the long note at UdpCircuit.parseOneObjectBlock.
-- ---------------------------------------------------------------------------
-- 'applyAngVelFrom' is the ONLY mutator of a scene object's rotation on the
-- live prim path ('signorm'/'normalizeRot' appear only in QuickCheck props and
-- FFI helpers), so if a rotation goes non-finite AFTER the wire, it goes
-- non-finite here.
--
-- The zero-guard below is 'avx == 0 && avy == 0 && avz == 0', which is False
-- when avx is NaN. A NaN angular velocity is therefore NOT skipped: it reaches
-- 's = sin halfA / speed' with speed = sqrt(NaN) = NaN, and poisons all four
-- output quaternion components at once -- which produces exactly the
-- 9-elements-of-the-3x3 NaN signature that CATALOG #13 reports, while leaving
-- translation untouched. This probe reports which side of the integrator the
-- NaN was already on, so 'born here' and 'arrived and passed through' cannot be
-- confused for one another.
{-# NOINLINE nanhuntSdbEnabled #-}
nanhuntSdbEnabled :: Bool
nanhuntSdbEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_NANHUNT"

{-# NOINLINE nanhuntSdbCountRef #-}
nanhuntSdbCountRef :: IORef Int
nanhuntSdbCountRef = unsafePerformIO (newIORef 0)

-- | The ONLY admissible non-finite test. Never '== NaN' -- that is always False.
{-# INLINE nhBadS #-}
nhBadS :: Float -> Bool
nhBadS x = isNaN x || isInfinite x

-- | Fires only when the integrator's OUTPUT is non-finite, and states whether
-- the inputs already were. verdict=BORN-HERE is the localising result;
-- verdict=PROPAGATED means the NaN was already upstream.
nanhuntAngVel :: Word32 -> [(String, Float)] -> [(String, Float)] -> a -> a
nanhuntAngVel lid ins outs k
  | not nanhuntSdbEnabled          = k
  | not (any (nhBadS . snd) outs)  = k
  | otherwise = unsafePerformIO $ do
      n <- atomicModifyIORef' nanhuntSdbCountRef (\c -> (c + 1, c))
      if n >= 200
        then return k
        else do
          hPutStrLn stderr
            ("[NANHUNT] site=angvel lid=" ++ show lid
             ++ " verdict=" ++ (if any (nhBadS . snd) ins
                                  then "PROPAGATED" else "BORN-HERE")
             ++ " badIn=" ++ show [nm | (nm, v) <- ins, nhBadS v]
             ++ " badOut=" ++ show [nm | (nm, v) <- outs, nhBadS v]
             ++ " in=" ++ show ins)
          return k
{-# NOINLINE nanhuntAngVel #-}

-- ---------------------------------------------------------------------------
-- [NANHUNT] the GUARD -- the fix half of CATALOG #13 (2026-07-31).
-- ---------------------------------------------------------------------------
-- This integrator has FOUR copies (here, OpenGirl.applyAngVel,
-- engine/scene_resolve.cpp applyAngVel, engine/draw_builder.cpp applyAngVel).
-- All four carried the identical NaN-unsafe zero-guard, which is exactly why
-- both resolve arms agreed at nanRef=9 nanShd=9 -- the bit-faithful C++ port
-- faithfully reproduced the poisoning. All four now carry the identical FIX.
-- Any future copy that omits it re-opens this bug silently.
--
-- Ships default-ON. @OPENGIRL_NANHUNT_GUARD=0@ restores the pre-fix behaviour
-- across all four copies. DIAGNOSTIC-ONLY: it re-enables the poison so the
-- original detectors can prove themselves. Not a supported configuration.
{-# NOINLINE nanhuntGuardEnabled #-}
nanhuntGuardEnabled :: Bool
nanhuntGuardEnabled =
  unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_NANHUNT_GUARD"

{-# NOINLINE nanhuntGuardCountRef #-}
nanhuntGuardCountRef :: IORef Int
nanhuntGuardCountRef = unsafePerformIO (newIORef 0)

-- | The guard's WITNESS. Skipping is only half the job: a silent skip would be
-- a NEW evidence-eater of exactly the class this arc is here to kill, and the
-- 'nanhuntAngVel' probe above goes quiet by construction once the poison never
-- reaches the output it tests. So every refusal is counted and named, and the
-- guard is the detector once it is armed.
nanhuntGuardSkip :: String -> Word32 -> [(String, Float)] -> a -> a
nanhuntGuardSkip site lid ins k = unsafePerformIO $ do
  n <- atomicModifyIORef' nanhuntGuardCountRef (\c -> (c + 1, c))
  when (n < 400) $
    hPutStrLn stderr
      ("[NANHUNT-GUARD] site=" ++ site ++ " lid=" ++ show lid
       ++ " reason=" ++ (if any (nhBadS . snd) ins
                           then "non-finite-angvel" else "degenerate-speed")
       ++ " bad=" ++ show [nm | (nm, v) <- ins, nhBadS v]
       ++ " in=" ++ show ins
       ++ " -> SKIPPED (object keeps its last-good rotation)")
  return k
{-# NOINLINE nanhuntGuardSkip #-}

-- | NaN-SAFE angular-velocity integration.
--
-- WHAT THE GUARD ORDER BUYS. The original first test was
-- @avx == 0 && avy == 0 && avz == 0@. Every comparison against NaN is False, so
-- a NaN omega was NOT skipped: it reached @s = sin halfA / speed@ with
-- @speed = sqrt NaN = NaN@ and poisoned all four output quaternion components
-- at once — the 9-NaN-in-the-3x3 signature CATALOG #13 reports, with
-- translation and scale untouched. The finite check therefore has to come
-- FIRST; putting it anywhere after the @== 0@ test leaves the hole open.
--
-- CONSERVATIVE BEHAVIOUR, STATED PLAINLY. A non-finite angular velocity is
-- treated as "no rotation this frame": the object renders at its LAST-GOOD
-- rotation instead of poisoning its model matrix. That is a visible, bounded,
-- recoverable wrongness (a spinning prim stops) in place of an unbounded one (a
-- NaN matrix, which propagates through every child transform, breaks culling
-- comparisons because NaN compares False, and silently corrupts the drift
-- oracle's tie test). It never invents motion and never freezes a healthy
-- object — a finite omega takes exactly the path it always did.
--
-- Byte-identical on the clean path: for finite, non-zero, non-degenerate
-- inputs, every guard falls through to the original arithmetic unchanged.
{-# INLINE applyAngVelFrom #-}
applyAngVelFrom :: Float -> Float -> Float -> Float -> SceneObject -> SceneObject
applyAngVelFrom !avx !avy !avz !angvelTime' !so
  -- (1) NaN-SAFETY FIRST. Must precede the '== 0' test.
  | nanhuntGuardEnabled
  , nhBadS avx || nhBadS avy || nhBadS avz || nhBadS angvelTime' =
      nanhuntGuardSkip "angvel" (soLocalID so)
        [("avx", avx), ("avy", avy), ("avz", avz), ("dt", angvelTime')] so
  -- (2) the original zero-guard, unchanged.
  | avx == 0 && avy == 0 && avz == 0 = so
  -- (3) DEGENERATE SPEED. 'avx*avx' underflows to 0 for |avx| < ~1.1e-19, so a
  -- tiny-but-non-zero omega passes (2) and then divides by a zero speed:
  -- sin 0 / 0 = 0/0 = NaN. Wire omegas cannot reach here (the decoder's noise
  -- gate zeroes anything under 0.01 rad/s) but the TargetOmega override BYPASSES
  -- that gate, so this is reachable in production. 'not (speed > 0)' is
  -- NaN-safe by construction.
  | nanhuntGuardEnabled, not (speed > 0) =
      nanhuntGuardSkip "angvel-underflow" (soLocalID so)
        [("avx", avx), ("avy", avy), ("avz", avz), ("speed", speed)] so
  | otherwise =
      let angle = speed * angvelTime'
          halfA = angle * 0.5
          s = sin halfA / speed
          dqx = avx * s; dqy = avy * s; dqz = avz * s
          dqw = cos halfA
          qx = soRotX so; qy = soRotY so
          qz = soRotZ so; qw = soRotW so
          nx = dqw*qx + dqx*qw + dqy*qz - dqz*qy
          ny = dqw*qy - dqx*qz + dqy*qw + dqz*qx
          nz = dqw*qz + dqx*qy - dqy*qx + dqz*qw
          nw = dqw*qw - dqx*qx - dqy*qy - dqz*qz
      in nanhuntAngVel (soLocalID so)
           [ ("avx", avx), ("avy", avy), ("avz", avz), ("dt", angvelTime')
           , ("qx", qx), ("qy", qy), ("qz", qz), ("qw", qw) ]
           [ ("nx", nx), ("ny", ny), ("nz", nz), ("nw", nw) ]
           -- (4) OUTPUT GUARD — the one that actually closes CATALOG #13.
           -- Measured 2026-07-31 at TestVenue: the specimens (lid 1991, 12123, ...)
           -- reach here with FINITE inputs of absurd magnitude (avy = -4.7e30),
           -- so guards (1) and (3) both pass — and then 'avy*avy' overflows
           -- float32 INSIDE the sqrt, making speed = Infinity, halfA = Infinity
           -- and sin/cos of Infinity = NaN in all four components at once.
           -- Guarding the INPUTS cannot catch that: the inputs are finite. Only
           -- checking what came OUT does. This is exhaustive by construction —
           -- it does not care where in the arithmetic the poison was born, and
           -- it makes a NaN rotation unreachable from this function regardless
           -- of what the wire, the TargetOmega decode, or the clock supply.
           (if nanhuntGuardEnabled
               && (nhBadS nx || nhBadS ny || nhBadS nz || nhBadS nw)
              then nanhuntGuardSkip "angvel-output" (soLocalID so)
                     [ ("avx", avx), ("avy", avy), ("avz", avz)
                     , ("dt", angvelTime'), ("speed", speed)
                     , ("nx", nx), ("ny", ny), ("nz", nz), ("nw", nw) ] so
              else so { soRotX = nx, soRotY = ny, soRotZ = nz, soRotW = nw })
  where
    -- Hoisted out of the old 'let' so guard (3) can test it. Lazy, so the
    -- still-object path (guard 2) never forces it — no per-object cost added.
    speed = sqrt (avx*avx + avy*avy + avz*avz)

-- ---------------------------------------------------------------------------
-- Hand-written NF forcing (I3) — no reliance on NFData
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- PHASE-2 B1 — incremental collection forcing (the worker DIET)
-- ---------------------------------------------------------------------------

-- | RIP-OUT #1 (2026-08-05): OPENGIRL_ANGVEL_ENGINE (default-ON opt-out). When ON
-- (the shipped path), 'buildBundle' builds objAng as objRaw PATCHED at the
-- nonzero-angVel lids only ('angPatch' ∪ objRaw) instead of the legacy total
-- @Map.map@/@mapWithKey@ over every boxed SceneObject, and the stage's spine-WHNF
-- walk narrows to the patch. Record-identical at every key by the
-- 'applyAngVelFrom' zero-guard (@so@ returned unchanged for zero angVel) — see
-- the long note at the objAng binding. The name says where the INTEGRATION
-- authority lives: the ENGINE resolve has applied angVel per row itself since
-- INC-3 (scene_resolve.cpp applyAngVel over the RAW marshal, self-excluded,
-- wiAngvelTime), so the Haskell map is mirror maintenance for the boxed
-- consumers (spinner poke parent-compose, HUD resolve, fallback/oracle arms),
-- and those only ever READ the spinner-closure entries the patch provides.
-- =0 restores the legacy total-map arms verbatim (A/B lever + escape hatch).
{-# NOINLINE angVelEngineEnabled #-}
angVelEngineEnabled :: Bool
angVelEngineEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANGVEL_ENGINE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | OPENGIRL_FORCE_INCR (default-ON opt-out). When ON, the bundle's SceneObject
-- COLLECTION fields (soTextureIDs / soFaceData / soRenderMaterials / soGLTFOverrides
-- / soMeshID / soSculptID / soSoundUUID) are deep-forced ONCE per bundle, and ONLY
-- for records that CHANGED since the previous bundle (pointer-inequality vs
-- 'rwPrevRaw'); every other bundle structure is forced spine/transform-only. =0
-- restores the full every-structure deepseq ('forceBundle' + the per-stage full
-- forces), byte-identical.
--
-- ⛔ COVERAGE (the I3 sole-forcer contract): EVERY SceneObject reachable from the
-- bundle is either (a) an objRaw record, (b) an objAng record — @Map.Strict.map@ of
-- a per-object record-update that SHARES objRaw's collection fields, or (c) a
-- 'findAvatarParent objRaw' result (an objRaw record). @rbNearbyAll@ IS objRaw
-- (OpenGirl.hs:5323) and the resolve passes the objAng record THROUGH into the
-- visible/hud tuples (SceneResolve resolveOne = @(so, mm, wc, wr)@). So deep-forcing
-- objRaw's collections makes EVERY bundle SceneObject's collections NF; the lean
-- passes below then only add the genuinely-new-per-bundle allocations (map/list/set
-- spines, the resolve M44/Vec3/radius, sig/count/gen scalars, Float centers).
-- A record ABSENT from the change-set is pointer-identical to a previous-bundle
-- record that the PRIOR forceBundle already deepseq'd (induction from the empty-map
-- base case set at spawn / 'resolveWorkerClear'; the mod-N backstop re-establishes
-- the base periodically). The AV-crash class is this contract's real detector; =0 is
-- the escape hatch.
{-# NOINLINE forceIncrEnabled #-}
forceIncrEnabled :: Bool
forceIncrEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FORCE_INCR"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | NEVER-BLOCK (2026-08-06), default-ON opt-out @OPENGIRL_NEVERBLOCK=0@.
--
-- When the render thread reaches 'resolveWorkerAwait' and the worker has not yet
-- forced the pending item's collections, the render thread runs that pass ITSELF
-- (under 'rwForceLock') instead of waiting out the worker's whole in-flight
-- bundle. The barrier's contract is unchanged — see 'resolveWorkerAwait'.
--
-- It is deliberately NOT independent of 'forceIncrEnabled': the ptr-diff against
-- 'rwPrevRaw' IS the coverage argument, so with @OPENGIRL_FORCE_INCR=0@ this arm
-- stays inert and the pure wait drives.
{-# NOINLINE neverBlockEnabled #-}
neverBlockEnabled :: Bool
neverBlockEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_NEVERBLOCK"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | NEVER-BLOCK comparator liveness, default OFF. Makes the WORKER record its
-- ticket in the oracle ledger even on the bundles where it correctly SKIPPED the
-- force pass, so @doubleForceN@ fires. HONEST LIMIT, stated where it is armed:
-- this injects on the LEDGER, not the data path. It proves the compare and the
-- counter can fire; it does not prove a real double-force is detectable by any
-- other means. A data-path injection would have to arm the AV itself.
{-# NOINLINE neverBlockNegCtl #-}
neverBlockNegCtl :: Bool
neverBlockNegCtl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_NEVERBLOCK_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Full-force backstop cadence (bundles). Belt-and-suspenders: the coverage
-- argument above needs no backstop, but a periodic full deepseq bounds any
-- hypothetical hole (and doubles as the B1 timing oracle when it lands on a
-- mod-240 print frame). Opt-tunable via OPENGIRL_FORCE_FULL_EVERY.
{-# NOINLINE forceFullEvery #-}
forceFullEvery :: Int
forceFullEvery = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FORCE_FULL_EVERY"
  pure $! case v of
    Just s | [(n, "")] <- reads s, n >= 1 -> n
    _                                     -> 256

-- | Exact-snapshot force journal. Default ON; =0 restores the prior full-map
-- pointer-diff probe. Full/backstop and remarshal bundles retain the old path.
{-# NOINLINE freshLidsBehaviorEnabled #-}
freshLidsBehaviorEnabled :: Bool
freshLidsBehaviorEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRESHLIDS_BEHAVIOR"
  pure $! case v of { Just "0" -> False; _ -> True }

-- ---------------------------------------------------------------------------
-- PHASE-2 B2 — exact distance-bucket sort (the cullSort DIET)
-- ---------------------------------------------------------------------------

-- | OPENGIRL_CULLSORT_BUCKET (default-ON opt-out). Replaces the O(n log n) 'sortOn'
-- distance sort with an O(n) distance-bucket + short within-bucket stable sorts.
-- BYTE-IDENTICAL to @sortOn d2@ (stable) BY CONSTRUCTION — see 'bucketSortByDist'.
-- =0 restores the exact 'sortOn'. Order is load-bearing (the render avatar-budget
-- fold consumes rbVisible order-sensitively), so this is EXACT, not approximate.
{-# NOINLINE cullSortBucketEnabled #-}
cullSortBucketEnabled :: Bool
cullSortBucketEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_BUCKET"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | [CULLSORT-ORACLE] order-identity assert (default-ON when bucketing is on, mod-240).
-- Recomputes the reference @sortOn d2@ and asserts the bucket output is lid-for-lid
-- IDENTICAL ([CULLSORT-ORACLE] mism MUST be 0 — the bucket sort is exact-by-construction,
-- this proves it). @OPENGIRL_CULLSORT_ORACLE=0@ disables. NEGCTL swaps two adjacent
-- entries in the REFERENCE so mism MUST be >0 (comparator liveness).
{-# NOINLINE cullSortOracleEnabled #-}
cullSortOracleEnabled :: Bool
cullSortOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- diagnostic default-OFF (owner 2026-09-07); opt-in =1

{-# NOINLINE cullSortOracleNegCtlEnabled #-}
cullSortOracleNegCtlEnabled :: Bool
cullSortOracleNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_ORACLE_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | The nearest-first squared-distance sort as a STABLE distance-bucket sort.
--
-- Contract: produces the IDENTICAL list to
--   @sortOn (\\(_,_,wc,_) -> dist2 cam wc) visibleRaw@   (Data.List.sortOn is stable)
-- BY CONSTRUCTION:
--   * buckets are CONTIGUOUS d2 ranges — @bkt d = floor (d * nb / maxD2)@, and @floor@
--     is monotonic non-decreasing, so d1<d2 ⇒ bkt d1 <= bkt d2 (global order =
--     bucket-index order, then within-bucket order); no tie can straddle a boundary
--     (equal d2 ⇒ identical bkt ⇒ same bucket).
--   * within a bucket, input order is preserved (accumArray conses ⇒ reversed, then
--     'reverse' restores it) and the final @sortOn fst@ is STABLE, so equal-d2 ties
--     keep visibleRaw order — exactly 'sortOn's tie-break.
-- Cost: O(n) decorate + O(n) max + O(n) bucket + Σ O(b_i log b_i) ≪ O(n log n) at
-- density. Empty / singleton short-circuit. maxD2 is the ACTUAL max (no clamp loss).
bucketSortByDist :: (Float, Float, Float)
                 -> [Ent]
                 -> [Ent]
bucketSortByDist (cSx, cSy, cSz) xs =
  case xs of
    []      -> []
    (_:[])  -> xs
    _       ->
      let d2 (_, (wx, wy, wz), _) =
            let dx = wx - cSx; dy = wy - cSy; dz = wz - cSz
            in dx*dx + dy*dy + dz*dz :: Float
          !decorated = [ (d2 e, e) | e <- xs ]
          !maxD2 = foldl' (\ !m (d, _) -> max m d) 0 decorated
          nb = 1024 :: Int
          !scale = if maxD2 <= 0 then 0 else fromIntegral nb / maxD2
          bkt !d = let i = floor (d * scale) :: Int
                   in if i < 0 then 0 else if i >= nb then nb - 1 else i
          arr :: Array Int [(Float, Ent)]
          arr = accumArray (flip (:)) [] (0, nb - 1)
                  [ (bkt d, p) | p@(d, _) <- decorated ]
      in [ e | bucket <- elems arr, (_, e) <- sortOn fst (reverse bucket) ]

-- ---------------------------------------------------------------------------
-- CULLSORT-INCR (2026-07-12) — strict worker cull ① + ptr-skip transform force ②
-- ---------------------------------------------------------------------------
-- The [CULLSORT-SPLIT] attribution (live FSI, settled): cull=43% / sort=18% /
-- index=14% / force=16% of the cullSort stage — the frustum PREDICATE, not the
-- sort, is the stage's cost. ① replaces the worker's frustumCull call with a
-- strictified clone (identical Float ops ⇒ identical verdicts; hoisted unpacked
-- plane scalars, IntSet attach membership, strict accumulator walks — no per-test
-- V4-list traversal). The SHARED 'frustumCull' (render fallback paths) is
-- untouched; [CULL-ORACLE] re-runs it mod-240 and asserts lid-SEQUENCE identity
-- (order matters — visibleRaw feeds the STABLE distance sort, ties break by input
-- order) + NEGCTL. ② skips the per-entry transform-NF walk for entries whose
-- tuple is ptr-identical to the previous bundle's (see 'rwPrevVisIdx').

-- | OPENGIRL_CULLSORT_INCR (default-ON opt-out). =0 restores the shared
-- 'frustumCull' call AND the full 'forceResolvedTransforms' walk, byte-identical.
{-# NOINLINE cullSortIncrEnabled #-}
cullSortIncrEnabled :: Bool
cullSortIncrEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULLSORT_INCR"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | [CULL-ORACLE] (default-ON while ① is on, mod-240): recompute the SHARED
-- 'frustumCull' on the same inputs and assert the strict clone's output is
-- lid-for-lid IDENTICAL (driftN MUST be 0). NEGCTL drops the reference's first
-- entry so driftN MUST be >0 (comparator liveness). OPENGIRL_CULL_ORACLE=0 disables.
{-# NOINLINE cullOracleEnabled #-}
cullOracleEnabled :: Bool
cullOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULL_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- diagnostic default-OFF (owner 2026-09-07); opt-in =1

{-# NOINLINE cullOracleNegCtlEnabled #-}
cullOracleNegCtlEnabled :: Bool
cullOracleNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CULL_ORACLE_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- ---------------------------------------------------------------------------
-- READY-INCR (2026-07-13) — incremental S3 readiness grouping (the READY diet)
-- ---------------------------------------------------------------------------
-- [DBUF-BUILD] ready=11-14ms at 83-nearby: the S3 Phase-A grouping fold re-walks
-- EVERY visible mesh part every bundle (2 balanced-tree lookups + per-part alloc +
-- fromListWith merge + per-root texSig), even when ~nothing changed.
--
-- FALSIFIER RESULT (recon 2026-07-13, _ready_sig_bench.hs @ V=17k/P=6k/A=83):
--   * sig-gated whole-map reuse (render readiness-sig-V2 pattern, worker-side) is
--     DEAD: the V2-literal sig re-folds the root texSig PER PART = 6.4× the fold
--     it would skip (27.1ms vs 4.2ms); the cheapest sound-ish sig (per-part
--     cache-hit + FNV, texSig per root) is still 43% of the fold — above the 30%
--     build bar — AND all-or-nothing (the render V1/V2 history: skipRate ~0% at
--     churn venues, [READY-SIG-TERMS] struct term flips 76-93%). It ALSO has a
--     soundness hole: the render readiness verdict reads the PART's soTextureIDs
--     ('partTexturesReady av so'), which no lid+mesh+rootTexSig term covers — a
--     reused bundle could serve stale part records indefinitely.
--   * the INCREMENTAL fold's detection pass (IntMap so-ptr diff vs the previous
--     bundle's visIndex) measured 19% of the fold, and its APPLY cost scales with
--     the per-bundle change set instead of all-or-nothing. So we build THAT.
--
-- MECHANISM: worker-private state ('rwReadyIncr') carries the previous bundle's
-- visIndex + per-root group state (parts as an IntMap keyed by part lid, meshXor,
-- texSig, root record) + a part-lid → root-lid index + the previously PUBLISHED
-- groups map. Per bundle:
--   ① detect entered / left / record-changed (so-ptr diff — 'ptrEqSO'; ptr-eq TRUE
--     ⇒ identical record, FALSE ⇒ maybe-changed ⇒ safe re-process) parts;
--   ② remove left+changed-old contributions (IntMap.delete, meshXor ⊕ h — XOR is
--     self-inverse), add entered+changed-new via the SAME parentCache0-or-walk
--     attribution 'rgStep' uses (misses emitted for the single-threaded backfill);
--   ③ refresh EVERY group's root record from this bundle's objRaw (ptr-changed
--     root ⇒ re-fold texSig — a re-bake lands here), value-identical to rgStep's
--     per-part 'refreshAv' (same objRaw, same identity-stable lid, once per ROOT
--     instead of once per part);
--   ④ republish ONLY dirty groups; untouched groups alias the previous published
--     'ReadyGroupPre' (already NF ⇒ the readyJob force is a pointer walk).
--
-- IDENTITY TO THE REFOLD (per bundle, given the gate below): same keyset; per
-- root: same root RECORD (ptr), same texSig/meshXor/count ⇒ same rgpSig, same
-- part-lid set, and per part the same (so record ptr, meshID). The ONLY divergence
-- is rgpParts list ORDER (ascending lid vs visible order) — order is NOT
-- load-bearing: 'foldPartsReady' is a non-short-circuiting AND (order-independent
-- verdict; its side-effect maps are unions), 'foldReasonMask' is a bit-OR, and the
-- project's own oracles ([READY-PIPE-SHADOW], [WORKER2-ORACLE]) compare part-lid
-- SETS / keysets, never order.
--
-- GATE (any miss ⇒ full refold + state rebuild): wiStructGen unchanged AND
-- wiParentGen unchanged (add/remove/reparent/clear ⇒ topology may shift under an
-- unchanged part record — e.g. a MID-CHAIN reparent; the struct-gen skew window is
-- identical to the refold's own parentCache0 window, so incr==refold holds through
-- it) AND not a 'fullForce' backstop bundle (mod-'forceFullEvery' re-establishes
-- the base like B1) AND the state is non-empty (TP/'resolveWorkerClear' resets to
-- the sentinel ⇒ base case; structGen is monotonic so a stale mid-build overwrite
-- can never gate-match — same accepted-race class as 'rwPrevVisIdx').
--
-- ORACLE: [READY-INCR-ORACLE] (mod-240==7, default-ON while incr is on): run the
-- LEGACY refold on the same inputs and assert CONSUMED-FIELD content identity
-- (sig/count/lid-set; root soLocalID/soFullID/soTextureIDs; per-part meshID +
-- part soTextureIDs — exactly what DrawLoopBody's readiness lane reads) with a
-- per-record ptr-eq fast path — driftN MUST be 0. REPOINTED 2026-07-13 from
-- ptr-level identity (root ptr, part record ptrs by lid), which conflated heap
-- identity with consumed behavior (rule-6) — the old verdict stays visible as
-- ptrOnlyN, and [READY-INCR-DIFF] (cap 10/window) dumps per-conjunct verdicts
-- for drifting groups. NEGCTL (OPENGIRL_WORKER_READY_INCR_NEGCTL=1,
-- gate-leg-only) drops the incr arm's first key from the COMPARE (published
-- output untouched) ⇒ driftN MUST be >0 (comparator liveness).
-- OPENGIRL_WORKER_READY_INCR=0 restores the legacy every-bundle refold
-- byte-identically (same fold, same forcing point).

-- | OPENGIRL_WORKER_READY_INCR — **DEFAULT-ON opt-OUT** (=0 restores the legacy
-- every-bundle refold). DOC-ROT FIXED 2026-08-06 (L2-R1; found by util1-2026-08-06
-- honest-miss #7): this header read "⚠ DEFAULT-OFF opt-IN (=1)" for three weeks
-- after the re-land bar was met and the code at :4301 went opt-out. The history
-- below is why the exception was ever needed, and it is kept — but the FIRST LINE
-- of a flag's doc is what a reader trusts, and this one was lying to exactly the
-- lane that would come back to this code.
--
-- HISTORY (2026-07-13 gate leg _rdyincr_*): its own [READY-INCR-ORACLE] read driftN==groups
-- (32/32) on the REAL arm at a record-churning venue, and the render-side [DLB-READY]
-- caught valDiff=1 the same cycle. DIAGNOSIS (2026-07-13 code-read + leg-log
-- arithmetic): the 32/32 decomposes as keyDrift=0 + grpDrift==groups — EVERY group
-- failed the PTR-strict grpEq while the key SET was proven identical by the same
-- leg's [WORKER2-ORACLE] driftN=0 (positional keys compare vs a fresh refold) and
-- the NEGCTL leg's driftN=2×groups (= keyDrift N + 1 missing + N−1 grpEq fails)
-- confirms all-found-groups-fail. Consumed behavior stayed clean ([DLB-READY]
-- valDiff=1 once in ~7000f) ⇒ the systematic signal is class (b): the comparator
-- asserted HEAP identity (root ptr + every part ptr vs a fresh refold), not
-- consumed content (rule-6). Class (a) as stated (quiet-replace slipping the
-- visIndex ptr-diff) CANNOT produce this oracle's drift at all: a record the
-- detect pass misses is served stale to BOTH arms (the refold reference reads the
-- same 'visible' tuples), so it is invisible to an incr-vs-refold compare — and
-- roots are re-fetched from the same objRaw by both arms every bundle. FIX
-- SHIPPED: the oracle is repointed at consumed-field content equality (sig/count/
-- lid-set; root soLocalID/soFullID/soTextureIDs; per-part meshID + part
-- soTextureIDs) with a per-record ptr-eq fast path; the old ptr-strict verdict is
-- kept as ptrOnlyN and a capped [READY-INCR-DIFF] per-group dump (rootPtrEq,
-- nPartsPtrEq/nParts, per-conjunct contentEq) names which record class breaks ptr
-- identity. Re-land bar: driftN=0 on the real arm + NEGCTL fires (driftN>0,
-- expected ≈groups from keyDrift) + [DLB-READY] clean across a full cycle; expect
-- ptrOnlyN==groups (names the (b) mechanism); any contentDrift>0 line = REAL
-- staleness — read the [READY-INCR-DIFF] conjuncts before re-landing. Prize
-- measured this leg: ready 8-10ms on-arm vs 12-15 off-arm.
-- RE-LAND BAR MET (2026-07-13 re-gate _rdyincr2_leg): c1 real arm driftN=0
-- keyDrift=0 contentDrift=0 every window; ptrOnlyN==groups with the DIFF dump
-- naming the (b) mechanism outright — rootPtrEq=N partsPtrEq=0/N with ALL content
-- conjuncts Y (per-frame re-resolved avatar tuples: fresh heap objects, identical
-- consumed content — the same property the 07-13 forced≈nVis analysis named);
-- c2 NEGCTL driftN==keyDrift as predicted; [DLB-READY] clean both full cycles.
-- DEFAULT-ON per ship-default-on; =0 restores the legacy every-bundle refold.
{-# NOINLINE workerReadyIncrEnabled #-}
workerReadyIncrEnabled :: Bool
workerReadyIncrEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_WORKER_READY_INCR"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out (re-land bar met)

-- | [READY-INCR-ORACLE] opt-out (default-ON while READY-INCR is on, mod-240==7).
{-# NOINLINE workerReadyIncrOracleEnabled #-}
workerReadyIncrOracleEnabled :: Bool
workerReadyIncrOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_WORKER_READY_INCR_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- diagnostic default-OFF (owner 2026-09-07); opt-in =1

-- | NEGCTL (gate-leg-only, default-off): corrupt the ORACLE COMPARE input (drop the
-- incr arm's first key) so driftN MUST report >0 — comparator liveness end-to-end.
{-# NOINLINE workerReadyIncrNegCtlEnabled #-}
workerReadyIncrNegCtlEnabled :: Bool
workerReadyIncrNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_WORKER_READY_INCR_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | One contributing mesh part: the part record (kept FRESH — a record-changed
-- part is re-processed, so downstream readers never see a stale part record), its
-- meshID, and the memoized mesh hash (so removal can XOR it back out).
data ReadyPartRec = ReadyPartRec
  { rprSo   :: !SceneObject
  , rprMid  :: !LLUUID
  , rprHash :: !Word64
  }

-- | Per-root incremental group state. 'rgsMeshXor' + 'rgsTexSig' + part count
-- reproduce 'rgpSig' via 'readyFinalSig' (identical formula to the refold).
data ReadyGroupState = ReadyGroupState
  { rgsRoot    :: !SceneObject
  , rgsTexSig  :: !Word64
  , rgsMeshXor :: !Word64
  , rgsParts   :: !(IntMap ReadyPartRec)   -- ^ keyed by part lid
  }

-- | The worker-private READY-INCR state (single writer: 'buildBundle'; reset by
-- 'resolveWorkerClear' — same lifecycle/accepted-race class as 'rwPrevVisIdx').
data ReadyIncrState = ReadyIncrState
  { risStructGen :: !Word64                -- ^ gate: wiStructGen the state was built under (maxBound = empty sentinel)
  , risParentGen :: !Word64                -- ^ gate: wiParentGen ditto (cache-lockstep with the refold's parentCache0)
  , risPrevVis   :: !(IntMap Ent)  -- ^ the state's visIndex baseline (so-ptr diff)
  , risGroups    :: !(Map.Map Word32 ReadyGroupState)
  , risPartIdx   :: !(IntMap Word32)       -- ^ contributing part lid -> root lid
  , risPub       :: !(Map.Map Word32 ReadyGroupPre)  -- ^ last published groups (untouched entries are aliased)
  }

emptyReadyIncrState :: ReadyIncrState
emptyReadyIncrState =
  ReadyIncrState maxBound maxBound IntMap.empty Map.empty IntMap.empty Map.empty

{-# INLINE readyHashU64 #-}
readyHashU64 :: LLUUID -> Word64
readyHashU64 u = fromIntegral (uuidToMeshHash u)

-- | The root texture signature — IDENTICAL shape to the refold's per-root texSig
-- (foldr XOR over soTextureIDs; XOR is commutative so direction is cosmetic).
{-# INLINE readyTexSig #-}
readyTexSig :: SceneObject -> Word64
readyTexSig av = foldr (\u a -> readyHashU64 u `xor` a) 0 (soTextureIDs av)

-- | The published group signature — IDENTICAL formula to the refold / render
-- finalSig (mesh-XOR ⊕ texSig×0xC2B2AE3D27D4EB4F ⊕ count×0x9E3779B97F4A7C15).
{-# INLINE readyFinalSig #-}
readyFinalSig :: Word64 -> Word64 -> Int -> Word64
readyFinalSig meshXor texSig c =
  (meshXor `xor` (texSig * 0xC2B2AE3D27D4EB4F))
    `xor` (fromIntegral c * 0x9E3779B97F4A7C15)

-- | Derive a published 'ReadyGroupPre' from group state. Parts list is ascending
-- part-lid ('IntMap.elems') — content-identical to the refold (same records, same
-- meshIDs), order relaxed (see the ORDER note in the block comment).
{-# INLINE readyPreFromState #-}
readyPreFromState :: ReadyGroupState -> ReadyGroupPre
readyPreFromState g =
  let !c   = IntMap.size (rgsParts g)
      !sig = readyFinalSig (rgsMeshXor g) (rgsTexSig g) c
  in ReadyGroupPre (rgsRoot g)
       [ (rprSo p, rprMid p) | p <- IntMap.elems (rgsParts g) ]
       (IntMap.keysSet (rgsParts g)) sig c

-- | Rebuild the incremental state from a freshly-refolded published map (the
-- gate-miss / base-case path). O(parts): one hash + two inserts per part + one
-- texSig per root (cheap post-getCRC32-fix).
readyStateFromGroups :: Map.Map Word32 ReadyGroupPre
                     -> (Map.Map Word32 ReadyGroupState, IntMap Word32)
readyStateFromGroups pub =
  let gs = Map.map
        (\rgp ->
           let parts = IntMap.fromList
                 [ (fromIntegral (soLocalID so), ReadyPartRec so mid (readyHashU64 mid))
                 | (so, mid) <- rgpParts rgp ]
               meshXor = IntMap.foldl' (\ !a p -> a `xor` rprHash p) 0 parts
           in ReadyGroupState (rgpRoot rgp) (readyTexSig (rgpRoot rgp)) meshXor parts)
        pub
      pidx = IntMap.fromList
        [ (lid, rootLid)
        | (rootLid, g) <- Map.toList gs
        , lid <- IntMap.keys (rgsParts g) ]
  in (gs, pidx)

-- | The incremental apply: diff this bundle's visIndex against the state baseline
-- and edit the groups. Returns (published, new group state, new part index,
-- parent-cache misses for the single-threaded backfill, edit count).
readyIncrApply
  :: Map.Map Word32 SceneObject                        -- ^ objRaw (NF)
  -> Map.Map Word32 (Maybe SceneObject)                -- ^ parentCache0 (immutable snapshot)
  -> IntMap Ent      -- ^ this bundle's visIndex
  -> ReadyIncrState                                    -- ^ previous state (gate-checked by the caller)
  -> ( Map.Map Word32 ReadyGroupPre
     , Map.Map Word32 ReadyGroupState
     , IntMap Word32
     , [(Word32, Maybe SceneObject)]
     , Int )
readyIncrApply objRaw parentCache0 visIdx ris =
  readyIncrApplyFrom objRaw parentCache0 ris (readyIncrDetect visIdx ris)

-- | ① DETECT, split out of 'readyIncrApply' (L2-R5) so its cost can be bracketed
-- at a SEMANTIC seam rather than guessed. Pure and byte-identical to the
-- in-line version it replaces: same three lists, same ascending-key order
-- (`IntMap.foldrWithKey` conses smallest-key-outermost, as does `toList`).
--
-- WHY IT HAD TO COME OUT. `[READYLANE] editN` reads **6.3 against vis = 9 738**:
-- the incremental arm edits ~0.06 % of the visible set per bundle, yet `grpMs`
-- is 1.33 ms. The apply is O(editN) + O(groups = 38); the detect is O(vis). So
-- the stage's whole cost is DETECTING THAT NOTHING CHANGED — but that is an
-- arithmetic argument, and this ladder measures. Splitting the function gives
-- the caller a forcing point between the two halves, which is the only way to
-- time them separately: the whole thing is one lazy pipeline that
-- `evaluate pub` forces end-to-end (R4's rule — sub-bracket at semantic seams
-- or the bracket lies).
readyIncrDetect
  :: IntMap Ent                                        -- ^ this bundle's visIndex
  -> ReadyIncrState
  -> ([(Word32, SceneObject)], [(Word32, SceneObject)], [Int])  -- ^ (entered, changed, lefts)
readyIncrDetect visIdx ris
  | readyDetectMergeEnabled = readyIncrDetectMerge  visIdx ris
  | otherwise               = readyIncrDetectLookup visIdx ris

-- | The PRE-L2-R5 detect, kept VERBATIM as the =0 arm and as the
-- [L2R5-DETECT-ORACLE] reference. One traversal of @visIdx@ plus a **per-key
-- `IntMap.lookup` into @prevVis@** — the root-to-leaf descent that
-- 'readyIncrDetectMerge' deletes.
readyIncrDetectLookup
  :: IntMap Ent -> ReadyIncrState
  -> ([(Word32, SceneObject)], [(Word32, SceneObject)], [Int])
readyIncrDetectLookup visIdx ris =
  let prevVis = risPrevVis ris
      -- ptr-eq TRUE ⇒ same heap record (never false-positives); a GC-copy
      -- FALSE only re-processes one part (safe). Records already NF (stage-1 force).
      detect !k (so, _, _) (!ent, !chg) =
        case IntMap.lookup k prevVis of
          Nothing -> ((fromIntegral k, so) : ent, chg)
          Just (soOld, _, _)
            | ptrEqSO soOld so -> (ent, chg)
            | otherwise        -> (ent, (fromIntegral k, so) : chg)
      (entered, changed) = IntMap.foldrWithKey detect ([], []) visIdx
      lefts = IntMap.keys (IntMap.difference prevVis visIdx)
  in (entered, changed, lefts)

-- | L2-R5 — THE SAME VERDICT, ONE STRUCTURAL PASS (DEFAULT ON, @=0@ opt-out).
--
-- WHAT THE MEASUREMENT SAID. `editN` is **6.3 against `vis` 9 738** at settle:
-- the incremental arm changes 0.06 % of the visible set per bundle, and
-- `grpDetMs`/`grpAppMs` price how that 1.33 ms splits. Detection, not editing,
-- is what the stage buys.
--
-- WHAT WAS COSTING. 'readyIncrDetectLookup' walks @visIdx@ (~9.7 k) and pays an
-- `IntMap.lookup` **per key** into @prevVis@ — a fresh root-to-leaf descent
-- (~14-17 levels at this size) for every single entry, ~9.7 k times, plus a
-- separate `IntMap.difference` for the lefts. The two maps are almost the same
-- map; the per-key descent re-derives that fact from scratch 9 738 times.
--
-- WHAT REPLACES IT. ONE `IntMap.mergeWithKey` over both maps. Keys present in
-- both are compared in place (`ptrEqSO`, exactly as before). Maximal subtrees
-- present in only ONE map are handed to @only1@/@only2@ WHOLE — so the entered
-- and left sets are produced by the same pass, and the `IntMap.difference` for
-- the lefts is gone as well. The result map holds only the emitted entries
-- (entered + changed + lefts ≈ 6 at settle), so the allocation is bounded by
-- the CHANGE SET and not by @vis@.
--
-- IDENTITY. Same three lists, same contents, same ASCENDING key order
-- (`foldrWithKey` conses smallest-key-outermost in both implementations), and
-- the same `ptrEqSO` predicate on the same records. Nothing downstream is
-- reordered: the fold order into `addOne` only affects `insRev`'s list order
-- (distinct lids ⇒ `Map.fromList` is order-independent) and an `IntSet` of
-- dirty roots (order-independent by construction).
--
-- ORACLES.
--   * [L2R5-DETECT-ORACLE] runs BOTH implementations and compares all three
--     lists exactly. Its period is **241 — deliberately COPRIME to 240** so it
--     can never phase-lock with `[DBUF-BUILD]`'s fixed-phase draw, the mod-240
--     oracle window, or any other mod-240 comparator on this thread. That is
--     R4's rule ("a 1-in-N comparator phase-locked to a 1-in-N sampler is
--     measured by that sampler every time") applied at design time instead of
--     discovered afterwards. It runs on BOTH arms, so its ~1-in-241 cost is
--     symmetric and cannot flatter either side.
--   * The lists it compares are small at settle, but the comparator is NOT
--     vacuous: everything the two implementations do NOT emit is a claim that
--     those ~9.7 k keys are unchanged, and any disagreement anywhere in the key
--     space changes one of the three lists. `nVis=`/`nPrev=` print the input
--     size so that is checkable from the log.
--   * NEGCTL (`OPENGIRL_L2R5_GRPDIFF_NEGCTL=1`) appends a bogus lid to the
--     COMPARATOR's copy of the merge verdict ⇒ `mism` MUST be > 0. It appends
--     rather than drops precisely because the real lists can be EMPTY at
--     settle, and a NEGCTL that no-ops on an empty list proves nothing.
--   * [READY-INCR-ORACLE] (mod-240==7) remains the end-to-end check: it
--     compares the PUBLISHED groups against a full legacy refold, so a detect
--     bug that both implementations somehow shared would still surface as
--     `driftN > 0` there.
readyIncrDetectMerge
  :: IntMap Ent -> ReadyIncrState
  -> ([(Word32, SceneObject)], [(Word32, SceneObject)], [Int])
readyIncrDetectMerge visIdx ris =
  let prevVis = risPrevVis ris
      -- 0 = entered (only in visIdx), 1 = changed (in both, ptr-different),
      -- 2 = left (only in prevVis). Small Ints, so the tag allocates nothing.
      encM = IntMap.mergeWithKey
               (\_ (so, _, _) (soOld, _, _) ->
                  if ptrEqSO soOld so then Nothing else Just (1 :: Int, so))
               (IntMap.map (\(so, _, _) -> (0 :: Int, so)))
               (IntMap.map (\(so, _, _) -> (2 :: Int, so)))
               visIdx prevVis
      split !k (!t, so) (!ent, !chg, !lft)
        | t == (0 :: Int) = ((fromIntegral k, so) : ent, chg, lft)
        | t == 1          = (ent, (fromIntegral k, so) : chg, lft)
        | otherwise       = (ent, chg, k : lft)
  in IntMap.foldrWithKey split ([], [], []) encM

-- | ②–⑤, given ① 's verdict. Byte-identical to the pre-split 'readyIncrApply'.
readyIncrApplyFrom
  :: Map.Map Word32 SceneObject                        -- ^ objRaw (NF)
  -> Map.Map Word32 (Maybe SceneObject)                -- ^ parentCache0 (immutable snapshot)
  -> ReadyIncrState                                    -- ^ previous state (gate-checked by the caller)
  -> ([(Word32, SceneObject)], [(Word32, SceneObject)], [Int])
  -> ( Map.Map Word32 ReadyGroupPre
     , Map.Map Word32 ReadyGroupState
     , IntMap Word32
     , [(Word32, Maybe SceneObject)]
     , Int )
readyIncrApplyFrom objRaw parentCache0 ris (entered, changed, lefts) =
  let
      -- ② removals: left parts + the OLD side of changed parts.
      removeOne (!gs, !pidx, !dirty) lidI =
        case IntMap.lookup lidI pidx of
          Nothing -> (gs, pidx, dirty)
          Just rootLid ->
            let pidx' = IntMap.delete lidI pidx
                dirty' = IntSet.insert (fromIntegral rootLid) dirty
            in case Map.lookup rootLid gs of
                 Nothing -> (gs, pidx', dirty')      -- defensive; invariant keeps it present
                 Just g  ->
                   let !h      = maybe 0 rprHash (IntMap.lookup lidI (rgsParts g))
                       !parts' = IntMap.delete lidI (rgsParts g)
                   in if IntMap.null parts'
                        then (Map.delete rootLid gs, pidx', dirty')
                        else ( Map.insert rootLid
                                 g { rgsParts = parts', rgsMeshXor = rgsMeshXor g `xor` h } gs
                             , pidx', dirty' )
      st1 = foldl' removeOne (risGroups ris, risPartIdx ris, IntSet.empty) lefts
      st2 = foldl' (\acc (lid, _) -> removeOne acc (fromIntegral (lid :: Word32))) st1 changed
      -- ③ additions: entered parts + the NEW side of changed parts. SAME attribution
      -- as 'rgStep': parentCache0 hit, else 'findAvatarParent objRaw' + emit the miss.
      addOne (!gs, !pidx, !dirty, !ins) (!lid, so) =
        case soMeshID so of
          Nothing  -> (gs, pidx, dirty, ins)
          Just mid ->
            let (mpav, ins') = case Map.lookup lid parentCache0 of
                                 Just m  -> (m, ins)
                                 Nothing -> let !m = findAvatarParent objRaw so
                                            in (m, (lid, m) : ins)
            in case mpav of
                 Nothing  -> (gs, pidx, dirty, ins')
                 Just av0 ->
                   let !rootLid = soLocalID av0
                       !h  = readyHashU64 mid
                       !pr = ReadyPartRec so mid h
                       !lidI = fromIntegral lid
                       gs' = case Map.lookup rootLid gs of
                               Just g  -> Map.insert rootLid
                                            g { rgsParts   = IntMap.insert lidI pr (rgsParts g)
                                              , rgsMeshXor = rgsMeshXor g `xor` h } gs
                               -- new group: the (possibly stale) cached root record is
                               -- normalized by the ④ refresh below (same objRaw, same lid).
                               Nothing -> Map.insert rootLid
                                            (ReadyGroupState av0 (readyTexSig av0) h
                                               (IntMap.singleton lidI pr)) gs
                   in (gs', IntMap.insert lidI rootLid pidx,
                       IntSet.insert (fromIntegral rootLid) dirty, ins')
      (gsR, pidxR, dirtyR, insRev) =
        let (gA, pA, dA) = st2
        in foldl' addOne (foldl' addOne (gA, pA, dA, []) entered) changed
      -- ④ root refresh (once per ROOT — the refold does this once per PART via
      -- 'refreshAv'; same objRaw, same identity-stable lid ⇒ same record).
      refreshRoot (!gs, !dirty) rootLid g =
        let fresh = Map.findWithDefault (rgsRoot g) rootLid objRaw
        in if ptrEqSO fresh (rgsRoot g)
             then (gs, dirty)
             else ( Map.insert rootLid g { rgsRoot = fresh, rgsTexSig = readyTexSig fresh } gs
                  , IntSet.insert (fromIntegral rootLid) dirty )
      (gsF, dirtyF) = Map.foldlWithKey' (\acc k g -> refreshRoot acc k g) (gsR, dirtyR) gsR
      -- ⑤ publish: alias untouched entries; rebuild dirty; drop emptied roots.
      pubBase = Map.intersection (risPub ris) gsF
      pub = IntSet.foldl'
        (\ !pm rl ->
           let rw32 = fromIntegral rl :: Word32
           in case Map.lookup rw32 gsF of
                Just g  -> Map.insert rw32 (readyPreFromState g) pm
                Nothing -> Map.delete rw32 pm)
        pubBase dirtyF
      !editN = length entered + length changed + length lefts
  in (pub, gsF, pidxR, insRev, editN)

-- | ① Strictified clone of 'Viewer.SceneResolve.frustumCull' — IDENTICAL results
-- by construction:
--   * plane values: same 'mat4LookAt'/'mat4Perspective'/'columnMajorToM44'/(!*!)
--     pipeline, same r3±rN sums — unpacked ONCE to 24 strict scalars (the original
--     re-traverses a 6-element boxed [V4] per entry via 'all').
--   * per-entry test: same products, same left-assoc addition order, same @>= negate r@
--     comparison, same plane order with && short-circuit (== 'all' short-circuit).
--     Float ops bit-identical ⇒ verdicts bit-identical (NaN compares False in both).
--   * attach set: same @soParentID so == myAvLocalID@ membership over ALL resolved;
--     IntSet vs Set.Set Word32 changes lookup COST only (Word32→Int is injective).
--   * output: same comprehension order (input-order-preserving filter), same
--     primCount/culledCount thunk shape (billed to the bundle-force stage, as before).
strictCullWorker
  :: Maybe SlimSpine -> Vec3 -> Vec3 -> Int -> Int -> LensShift -> Word32
  -> [Ent]
  -> ([Ent], Int, Int)
strictCullWorker mSlim actualCamEng focus winW winH lensShift myAvLocalID resolved =
  -- The serial path (=0 opt-out): compute the shared cull context (planes +
  -- attachSet over ALL resolved), then filter the WHOLE list in one lane. The
  -- CULLSORT-SPLIT parallel path (below) reuses the SAME 'mkCullCtxWith'/'cullChunk'
  -- so both arms are byte-identical by construction. S1 Unit-3: mSlim selects the
  -- parentId source (production passes the spine; oracle refs pass Nothing).
  let !ctx = mkCullCtxWith mSlim actualCamEng focus winW winH lensShift myAvLocalID resolved
      visible = cullChunk ctx resolved
      primCount = length resolved
      culledCount = primCount - length visible
  in (visible, primCount, culledCount)

-- | The shared cull context: the 24 unpacked frustum-plane scalars + the own-avatar
-- attachment membership set + the own-avatar localID. Computed ONCE (planes = a pure
-- matrix pipeline; attachSet = a scalar-only scan over ALL resolved, no thunk forcing)
-- and reused across every lane so a lane's attachment in a DIFFERENT chunk is still
-- recognized by 'isMine'. Identical values to 'strictCullWorker's inline let-block.
data CullCtx = CullCtx
  { ccPlanes    :: !(Float,Float,Float,Float, Float,Float,Float,Float, Float,Float,Float,Float
                    ,Float,Float,Float,Float, Float,Float,Float,Float, Float,Float,Float,Float)
  , ccAttachSet :: !IntSet.IntSet
  , ccMyAvLID   :: !Word32
  , ccSlim      :: !(Maybe SlimSpine)  -- ^ S1 Unit-3: Just => isMine/attachSet parentId reads come from the slim spine (boxed fallback per miss); Nothing => boxed reads (oracle references + the =0 arm)
  }

-- | Build the shared cull context. Pure; the attachSet scan reads only scalar
-- fields (soParentID/soLocalID) so it forces NO transform thunk (safe to run
-- serially before the lane fan-out).
mkCullCtx
  :: Vec3 -> Vec3 -> Int -> Int -> LensShift -> Word32
  -> [Ent] -> CullCtx
mkCullCtx = mkCullCtxWith Nothing

-- | S1 Unit-3: slim-sourced ctx — attachSet scan + cullChunk isMine read
-- parentId from the spine. Same planes, same semantics (values byte-identical
-- per the S0 field-audit); the oracle references keep calling 'mkCullCtx'.
mkCullCtxSlim
  :: SlimSpine -> Vec3 -> Vec3 -> Int -> Int -> LensShift -> Word32
  -> [Ent] -> CullCtx
mkCullCtxSlim sp = mkCullCtxWith (Just sp)

mkCullCtxWith
  :: Maybe SlimSpine -> Vec3 -> Vec3 -> Int -> Int -> LensShift -> Word32
  -> [Ent] -> CullCtx
mkCullCtxWith mSlim actualCamEng focus winW winH lensShift myAvLocalID resolved =
  let aspect = fromIntegral winW / max 1.0 (fromIntegral winH) :: Float
      vpView = columnMajorToM44 (mat4LookAt actualCamEng focus (0, 1, 0))
      vpProj = columnMajorToM44 (setProjLensShift lensShift (mat4Perspective (radians 60) aspect 0.1 1000))
      V4 r0 r1 r2 r3 = vpProj !*! vpView  -- rows of VP (== frustumCull)
      -- S1 Unit-3: the one field this stage decides on. Slim when armed;
      -- boxed on ctx=Nothing (oracle refs / =0) or spine miss (unreachable
      -- per [SLIMSPINE-KEYS], kept for totality).
      parentOf so = case mSlim of
        Just sp -> case IntMap.lookup (fromIntegral (soLocalID so)) sp of
                     Just sl -> slParentId sl
                     Nothing -> soParentID so
        Nothing -> soParentID so
  -- Project #28: normalize the six equations once per worker context. The
  -- per-entry predicate remains unchanged and now spends its full world-space
  -- sphere radius at every screen edge.
  in case ( normalizeFrustumPlane (r3 + r0), normalizeFrustumPlane (r3 - r0)
          , normalizeFrustumPlane (r3 + r1), normalizeFrustumPlane (r3 - r1)
          , normalizeFrustumPlane (r3 + r2), normalizeFrustumPlane (r3 - r2)) of
       ( V4 lA lB lC lD, V4 rA rB rC rD, V4 bA bB bC bD
        ,V4 tA tB tC tD, V4 nA nB nC nD, V4 fA fB fC fD ) ->
         let goAttach !acc [] = acc
             goAttach !acc ((so, _, _):rest)
               | parentOf so == myAvLocalID
                   = goAttach (IntSet.insert (fromIntegral (soLocalID so)) acc) rest
               | otherwise = goAttach acc rest
             !attachSet = if myAvLocalID == 0 then IntSet.empty
                          else goAttach IntSet.empty resolved
         in CullCtx ( lA,lB,lC,lD, rA,rB,rC,rD, bA,bB,bC,bD
                    , tA,tB,tC,tD, nA,nB,nC,nD, fA,fB,fC,fD )
                    attachSet myAvLocalID mSlim

-- | Cull ONE chunk of resolved entries with a shared 'CullCtx'. Preserves input
-- order (an input-order-preserving filter), so concatenating cullChunk over
-- contiguous chunks == the whole-list cull (byte-identical to 'strictCullWorker's
-- goVis over all resolved). Forces each kept/tested entry's wc/wr (the predicate),
-- which for CONTIGUOUS chunks are disjoint thunk sets across lanes (sole-forcer).
cullChunk :: CullCtx -> [Ent]
          -> [Ent]
cullChunk (CullCtx planes attachSet myAvLocalID mSlim) = goVis
 where
  ( lA,lB,lC,lD, rA,rB,rC,rD, bA,bB,bC,bD
   ,tA,tB,tC,tD, nA,nB,nC,nD, fA,fB,fC,fD ) = planes
  keep !cx !cy !cz !wr =
    let nr = negate (wr * 1.5)  -- same generous 50% margin
    in  lA*cx + lB*cy + lC*cz + lD >= nr
     && rA*cx + rB*cy + rC*cz + rD >= nr
     && bA*cx + bB*cy + bC*cz + bD >= nr
     && tA*cx + tB*cy + tC*cz + tD >= nr
     && nA*cx + nB*cy + nC*cz + nD >= nr
     && fA*cx + fB*cy + fC*cz + fD >= nr
  -- S1 Unit-3: parentId decision from the ctx's source (slim when armed, boxed
  -- for oracle refs / =0 / spine-miss). lid stays a boxed identity read — the
  -- tuple's carrier handle; S2 changes the carrier, not this increment.
  parentOf so = case mSlim of
    Just sp -> case IntMap.lookup (fromIntegral (soLocalID so)) sp of
                 Just sl -> slParentId sl
                 Nothing -> soParentID so
    Nothing -> soParentID so
  isMine so =
    myAvLocalID /= 0 &&
      (soLocalID so == myAvLocalID ||
       let !pid = parentOf so
       in pid == myAvLocalID || IntSet.member (fromIntegral pid) attachSet)
  goVis [] = []
  goVis (x@(so, (wx, wy, wz), wr):rest)
    | isMine so || keep wx wy wz wr = x : goVis rest
    | otherwise                     = goVis rest

-- | [CULLSORT-SPLIT] touch pass: force every resolved entry's world-center + radius
-- (NOT the M44 — the cull never demands it). Exactly the forcing the frustum
-- predicate performs anyway (sphereInFrustum's products demand all three center
-- components; own-avatar entries' centers are NF-forced downstream regardless), so
-- this changes WHERE the materialization is billed, never WHAT is computed.
touchResolvedCenters :: [Ent] -> IO ()
touchResolvedCenters [] = pure ()
touchResolvedCenters ((_so, wc, wr):rest) = do
  forceVec3 wc
  _ <- evaluate wr
  touchResolvedCenters rest

-- ---------------------------------------------------------------------------
-- CULLSORT-SPLIT parallel stage: partition → per-lane (touch+cull+local-sort+force)
--                                → deterministic k-way merge → serial index
-- ---------------------------------------------------------------------------

-- | A resolved tuple type alias (matches rbVisible's element).
--
-- ══ RESOLVE RELOCATION INC-4 — THE M44 IS GONE ═══════════════════════════════
--
-- It used to be @Ent@. The matrix was produced
-- by the ENGINE (as 16 column-major floats in an off-heap 'OutXform' row),
-- un-transposed by 'columnMajorToM44', and re-boxed into five constructors —
-- @V4 (V4 ...) (V4 ...) (V4 ...) (V4 ...)@ — for EVERY visible row, EVERY frame.
-- At ~14 k visible that is ~280 k allocations per frame, and the enumeration of
-- who actually READ it came back with exactly one production consumer in the
-- world-render path: 'computeAvatarRootM44'\'s no-avatar-parent fallback, which
-- is a per-object recompute of the object's OWN matrix and is now computed there,
-- lazily, only when that branch is taken.
--
-- Everything else either ignored it (the cull predicate, the distance sort,
-- 'touchResolvedCenters', 'ObjectPicking', 'HudCache', @dispatchFoliage@,
-- @dispatchRigged@), forced it purely to keep it off the render thread's
-- critical path (the @forceM44@ passes, which now have nothing to force), or
-- consumed it from a DIFFERENT list — the HUD, which keeps its matrix ('EntM').
--
-- The frame's transforms have not moved and have not changed: they are the
-- engine-resident @st.resolvedXform@ rows the resolve already wrote, which the
-- draw builder now reads through the bundle's ('rbXformState', 'rbXformGen')
-- binding. What died is the Haskell COPY of them.
type Ent = (SceneObject, Vec3, Float)

-- | The four-field row: object, model matrix, world center, world radius.
--
-- Still the shape of the HUD resolve ('rbHud' — Haskell-owned, never engine-
-- resident, and 'HudRender' pokes its matrix straight into @dcModelMatrix@), of
-- the pure-Haskell 'resolveTransformsP2' output (the @=0@ fallback and the
-- shadow ORACLE's reference), and of every oracle row that compares matrices.
-- 'Ent' is what SHIPS; 'EntM' is what RECOMPUTES and what the HUD draws.
type EntM = (SceneObject, M44 Float, Vec3, Float)

-- | One lane's sub-bracket wall times, in nanoseconds (2026-07-26 truth serum).
-- Before this the MT arm published NO sub-attribution at all: 'cullSortParallel'
-- returned one timestamp and the caller pinned touch/cull/sort/index/force to it,
-- so [CULLSORT-SPLIT] printed five 0.0s that read as measurements. Every cull/sort/
-- force share ever quoted for this stage came from the SEQUENTIAL arm, which has
-- not been the shipped arm at a crowd venue since the split landed.
--
-- The lanes run CONCURRENTLY, so these do not sum to the stage: the barrier waits
-- on the slowest lane, hence the stage's share of each sub-bracket is the per-lane
-- MAX, and max−min of 'lsTotalNs' is the lane-imbalance number (the direct test of
-- the "statics ++ avatarDyn ⇒ lane 0 idles" hypothesis, which no aggregate can
-- answer). Cost: 5 clock reads per lane on a path that already takes ~10 per bundle.
data LaneSplit = LaneSplit
  { lsTouchNs :: !Word64   -- ^ cullChunk WHNF + touchResolvedCenters (wc/wr materialization, ALL rows)
  , lsCullNs  :: !Word64   -- ^ driving the frustum predicate over the chunk (values already forced by touch)
  , lsSortNs  :: !Word64   -- ^ decorate + local stable sort by d2
  , lsForceNs :: !Word64   -- ^ per-lane transform force (delta ptr-skip, or full on the backstop)
  }

-- | 'lsTouchNs' + 'lsCullNs' + 'lsSortNs' + 'lsForceNs' — this lane's wall time.
{-# INLINE lsTotalNs #-}
lsTotalNs :: LaneSplit -> Word64
lsTotalNs l = lsTouchNs l + lsCullNs l + lsSortNs l + lsForceNs l

-- | The MT arm's honest sub-attribution: per-lane splits (fan-out order) plus the
-- two SERIAL barrier costs the SDB worker pays alone after the join.
data MtSplit = MtSplit
  { mtLanes   :: ![LaneSplit]
  , mtMergeNs :: !Word64   -- ^ serial k-way merge + spine force of the merged list
  , mtIndexNs :: !Word64   -- ^ serial IntMap.fromList + forceVisIndexSpine
  }

-- | The RELOCATION arm's sub-attribution (INC-2). Four contiguous brackets off ONE
-- clock on ONE thread — no concurrency caveat, so unlike 'MtSplit' these DO sum to
-- (essentially) the whole cullSort stage, which is exactly what makes the A/B
-- checkable: if pack+eng+read+mat is far below stageMs, something un-bracketed is
-- hiding in the stage and the projection is wrong.
data RelocSplit = RelocSplit
  { rsPackNs  :: !Word64  -- ^ entVec alloc + plane derivation + the fused pack pass over res
  , rsEngNs   :: !Word64  -- ^ scene_cull_order_rows (the C++ cull + total-order sort)
  , rsReadNs  :: !Word64  -- ^ order-index peek + entVec read + cons ⇒ the shipped `visible`
  , rsIdxNs   :: !Word64  -- ^ IntMap.fromList over the materialized visible (the serial index)
  , rsForceNs :: !Word64  -- ^ the force bracket — SEPARATE because it feeds
                          --   'bsCullSortForceUs', which is INC-3's own falsifier.
                          --   POST-INC-3 this is the visIndex SPINE walk alone: the
                          --   per-row transform force is elided (rows NF by
                          --   construction), so the field is expected to collapse
                          --   from 2.6-3.6 ms toward ~0. It is still a REAL bracket
                          --   around real work, never a pinned timestamp — which is
                          --   what keeps the falsifier honest.
  }

-- | @rsIdxNs + rsForceNs@ — the post-order residue the relocation did NOT remove
-- (printed as @matMs@). INC-3 attacks 'rsForceNs'; INC-5 removes the rest.
{-# INLINE rsMatNs #-}
rsMatNs :: RelocSplit -> Word64
rsMatNs rs = rsIdxNs rs + rsForceNs rs

-- | 'forcedN' sentinel for "the reloc arm ELIDED its force pass" (INC-3).
--
-- The field already carries @-1@ = "full-force bundle, count not meaningful", so a
-- second negative sentinel keeps the existing convention rather than overloading
-- @0@ — which is a legitimate delta count and would make @forced=0@ ambiguous
-- between "the delta found nothing to force" and "no delta ran at all". That
-- distinction is precisely INC-3's claim, so it must not be printed ambiguously.
relocForceElided :: Int
relocForceElided = -2

-- | Split a list into K CONTIGUOUS chunks of near-equal length, in order.
-- Chunk i precedes chunk i+1 globally (⇒ global input order is preserved when the
-- k-way merge breaks ties by chunk index). Uses ceil-div so the first chunks carry
-- the remainder; empties are dropped so 'kWayMerge' sees only non-empty lanes.
splitChunks :: Int -> [a] -> [[a]]
splitChunks k xs
  | k <= 1    = [xs]
  | otherwise =
      let !n     = length xs
          !sz    = (n + k - 1) `div` k     -- ceil-div ⇒ ≤ k chunks
          go [] = []
          go ys = let (h, t) = splitAt sz ys in h : go t
      in go xs

-- | Squared distance from the camera to a resolved entry's world center.
{-# INLINE entD2 #-}
entD2 :: (Float, Float, Float) -> Ent -> Float
entD2 (cSx, cSy, cSz) (_, (wx, wy, wz), _) =
  let dx = wx - cSx; dy = wy - cSy; dz = wz - cSz
  in dx*dx + dy*dy + dz*dz

-- | Deterministic STABLE k-way merge of per-lane DECORATED sorted sublists
-- (@[(d2, entry)]@, each already ascending-by-d2, ties in within-chunk input order).
-- Repeatedly emits the entry with the minimum d2; on a d2 TIE the LOWER lane index
-- wins (lanes are ordered by chunk = global input order), exactly reproducing the
-- global stable @sortOn d2@ tie-break. O(total · lanes); trivial at the small lane
-- counts in play (default 4 lanes ⇒ ≤4 head comparisons per emit; hard env cap 8
-- helpers ⇒ ≤9). The merge is lane-count-agnostic — no correctness assumption on k.
-- Returns the merged UNdecorated entry list.
kWayMerge :: [[(Float, Ent)]] -> [Ent]
kWayMerge lanes0 = go (filter (not . null) lanes0)
 where
  go [] = []
  go lanes =
    let -- pick the lane whose HEAD has the minimum d2; ties → earliest lane (first
        -- in the list, which is the lowest chunk index = earliest input position).
        (bestIdx, (bd, be)) = pickMin 0 (-1) (1/0) (error "kWayMerge: empty") lanes
        lanes' = dropOne bestIdx lanes
    in bd `seq` be `seq` (be : go lanes')
  -- pickMin: scan lanes, track (index, head) of the strictly-smallest d2. STRICT
  -- '<' ⇒ the FIRST lane achieving the min wins ⇒ lowest-index tie-break.
  pickMin !_i !bi !_bd bh [] = (bi, bh)
  pickMin !i  !bi !bd  bh (l:ls) =
    case l of
      ((d, e):_) | d < bd    -> pickMin (i+1) i d (d, e) ls
                 | otherwise -> pickMin (i+1) bi bd bh   ls
      []                     -> pickMin (i+1) bi bd bh   ls   -- (filtered out, defensive)
  -- drop the emitted head from lane 'idx', dropping the lane if it empties.
  dropOne _   []     = []
  dropOne 0   (l:ls) = case l of { (_:t@(_:_)) -> t : ls; _ -> ls }
  dropOne idx (l:ls) = l : dropOne (idx - 1) ls

-- | The PARALLEL cullSort stage. Partitions 'res' across K = (helpers+1) lanes,
-- each lane doing touch+cull+local-decorate-sort+force over ITS chunk, then the SDB
-- worker merges (k-way, deterministic) + builds the index SERIALLY at the barrier.
--
-- Returns (visible, visIndex, primCount, culledCount, forcedN, nVisRaw). Reuses the
-- shared 'ConsumerPool' (idle here). Sole-forcer: contiguous chunks ⇒ disjoint entry
-- thunk sets ⇒ two lanes never force the same tuple. prevVisIdx is read ONCE (an
-- immutable snapshot) and shared read-only across lanes.
cullSortParallel
  :: ConsumerPool
  -> CullCtx
  -> (Float, Float, Float)                          -- ^ camera (for d2)
  -> Bool                                           -- ^ fullForce (skip the delta ptr-skip)
  -> IntMap Ent                                     -- ^ prevVisIdx snapshot (delta baseline)
  -> [Ent]                                          -- ^ res (resolve output)
  -> IO ([Ent], IntMap Ent, Int, Int, Int, Int, MtSplit)
cullSortParallel pool ctx cam fullForce prevVisIdx res = do
  -- Force the 'res' SPINE (cons cells) SERIALLY on the SDB worker thread BEFORE any
  -- fan-out. The 'splitAt' boundaries then partition already-forced cons cells, so a
  -- helper walking 'drop sz res' never RE-forces a spine thunk another helper touches
  -- (AV-class: two threads forcing the same spine thunk). Each helper then forces only
  -- its chunk's ELEMENT thunks (SceneObject fields + wc/wr), which are disjoint.
  !nRes <- evaluate (length res)
  let !k       = cpN pool + 1                       -- helpers + the inline SDB lane
      !chunks  = splitChunks k res
      !nLanes  = length chunks
  -- Per-lane result slots (decorated-sorted sublist + forced count + sub-brackets).
  slots <- replicateM nLanes (newIORef ([], 0 :: Int, LaneSplit 0 0 0 0))
  let laneJob chunk slot = do
        t0 <- getMonotonicTimeNSec
        let !visRaw = cullChunk ctx chunk           -- input-order-preserving filter (forces wc/wr)
        touchResolvedCenters chunk                  -- touch ALL chunk entries (culled too) — matches serial
        t1 <- getMonotonicTimeNSec
        -- Drive the (lazy) cull filter over the whole chunk so the predicate's cost
        -- lands in its OWN bracket instead of being pulled in by the sort below.
        -- Not new work: 'sortOn' demands this whole spine one line later either way.
        _ <- evaluate (length visRaw)
        t2 <- getMonotonicTimeNSec
        -- decorate + LOCAL stable sort by d2 (ties keep within-chunk input order).
        let !decorated = [ (entD2 cam e, e) | e <- visRaw ]
            !localSorted = sortOn fst decorated     -- Data.List.sortOn is STABLE
        _ <- evaluate (length localSorted)          -- spine to WHNF (moved ABOVE the
                                                    -- force so sort and force bill
                                                    -- separately; same total work,
                                                    -- the force pass walked it anyway)
        t3 <- getMonotonicTimeNSec
        -- force this lane's VISIBLE transforms (disjoint from other lanes).
        fn <- if fullForce
                then do forceDecoratedTransforms localSorted; pure (-1)
                else forceDecoratedTransformsDelta prevVisIdx localSorted
        t4 <- getMonotonicTimeNSec
        writeIORef slot (localSorted, fn, LaneSplit (t1 - t0) (t2 - t1) (t3 - t2) (t4 - t3))
  -- Fan out: job i on lane i; job 0 runs inline on the SDB worker (runConsumerJobs).
  let jobs = zipWith laneJob chunks slots
  runConsumerJobs pool jobs
  -- Barrier: read the per-lane sorted sublists + merge (k-way, deterministic).
  tJoin <- getMonotonicTimeNSec
  laneOuts <- mapM readIORef slots
  let !laneSorted = map (\(s, _, _) -> s) laneOuts
      !visible    = kWayMerge laneSorted
      !nVisRaw    = sum (map (\(s, _, _) -> length s) laneOuts)
      !forcedN    = if fullForce then (-1) else sum (map (\(_, n, _) -> n) laneOuts)
      !lanes      = map (\(_, _, l) -> l) laneOuts
  _ <- evaluate (length visible)                    -- spine (values already forced per-lane)
  tMerge <- getMonotonicTimeNSec
  -- SERIAL index build over the merged list (cheap; 7ms — kept single-threaded).
  let !visIndex = IntMap.fromList
        [ (fromIntegral (soLocalID so), e) | e@(so, _, _) <- visible ]
  forceVisIndexSpine visIndex
  tIndex <- getMonotonicTimeNSec
  let !primCount   = nRes                           -- forced above (== length res)
      !culledCount = primCount - nVisRaw
      -- tJoin is taken AFTER 'runConsumerJobs' returns, so the merge bracket is
      -- barrier-exclusive (lane wait is already spent). The fan-out wall itself is
      -- max(lane) + pool overhead, recoverable as stageMs − merge − index.
      !split = MtSplit lanes (tMerge - tJoin) (tIndex - tMerge)
  pure (visible, visIndex, primCount, culledCount, forcedN, nVisRaw, split)

-- ---------------------------------------------------------------------------
-- cullSort RELOCATION INC-2 — the ENGINE order drives the frame.
-- ---------------------------------------------------------------------------

-- | THE relocation arm. Replaces the Haskell cull + sort (32-47 ms at a crowd
-- venue) with pack → 'scene_cull_order_rows' → materialize, and hands the EXISTING
-- downstream consumer ('rbVisible' / 'rbVisibleIndex') byte-identical products in
-- byte-identical order — proven live by INC-1's shadow (driftN=0 on 52 prints at
-- 21-25k rows, both regimes) and re-proven every 240 frames by the widened
-- [CULLSORT-MT-ORACLE].
--
-- Returns @Nothing@ to mean "I did not drive this frame; run the Haskell arm".
-- That is the ONLY failure mode: there is no partial result and no truncation.
-- Both bail paths are structural, not advisory —
--
--   * CAP HIT (@nVis > maxOut@): the engine left orderOut UNWRITTEN by contract
--     ('cullOrderCore' :877 returns the count without writing), so there is nothing
--     to read and 'cullOrderRows' already printed [CULLRELOC] WARN.
--   * OUT-OF-RANGE INDEX: every index is range-checked against nRes BEFORE it
--     reaches 'MV.unsafeRead'. A skewed DLL emitting a wild index therefore yields
--     a fallback, never a heap read. (The check is not an extra cost: bounds-checked
--     'MV.read' pays the same compare, but THROWS — and a throw inside 'buildBundle'
--     costs the whole bundle (the :809 try), which is worse than the fallback.)
--
-- SOLE-FORCER / AV SAFETY: single-threaded on the SDB worker. The pack pass reads
-- each row's wc/wr (the bangs in 'pokeResolvedCullRow') — exactly the values
-- 'touchResolvedCenters' touches on the Haskell arms, over the same rows. No thread
-- ever shares a thunk with another, and the relocation REMOVES a fan-out.
--
-- INC-3 (2026-07-27): the arm no longer FORCES anything per row — every row is NF
-- by construction before it arrives (SceneResolve A1a + A1b), so the transform force
-- pass was re-walking evaluated values. See the elision note at the pass site below;
-- the claim is audited live by [CULLRELOC-NF-ORACLE].
--
-- 'entVec' is sized to THIS frame and dropped with it: a retained 65536-slot boxed
-- vector would pin every previous bundle's rows (the duplicate-retained-heap failure
-- that parked A2).
--
-- ══ INC-5 (2026-07-28) — ENGINE-RESIDENT ROWS, and the DELTA ARITHMETIC ══════
--
-- TWO mechanisms land here.
--
-- (1) THE ROWS ARE NOW ENGINE-RESIDENT. The pack pass writes into a pointer the
--     engine hands back ('cullStateRows' -> the worker CullState's own
--     'std::vector<ResolvedCull>' storage), not into the Haskell-owned
--     'rwCullRowsBuf'. Same 28-byte rows, same offsets, same 'pokeResolvedCullRow'.
--     What changes is OWNERSHIP: the array the cull reads persists in the engine
--     across frames, so the endgame consumer
--     ('scene_resolve_get_ordered_visible_ex') can be bound with no further
--     plumbing, and a delta-update lane has somewhere to update INTO.
--
--     HONEST ACCOUNTING, stated so nobody reads a win into it: residency does NOT
--     by itself shrink the marshal. The same bytes are written. 'packMs' must come
--     out UNCHANGED — that is this mechanism's own falsifier, pre-registered below.
--
-- (2) THE visIndex BUILD COLLAPSES. Design §1.2 lists @visIndex@ as the structure
--     that "dies only in increment 5"; the interim's honest cap was
--     "visIndex + force = 8-10 ms, a 17-30 % floor". INC-3 killed the force half.
--     This kills most of the other half WITHOUT changing the structure any
--     consumer sees: the engine emits the visible set a SECOND time, as
--     interleaved @(lid, rowIndex)@ pairs in STRICTLY-ASCENDING lid order, and the
--     index is built with 'IntMap.fromDistinctAscList' — one bottom-up O(n) build,
--     no comparisons, no rebalancing — reading each key from a contiguous uint32
--     array instead of dereferencing a ~2.6 KB boxed 'SceneObject' per visible row.
--     Same keys, same values, same 'IntMap'. Opt out: @OPENGIRL_CULLRELOC_LIDIDX=0@.
--
-- ══ WHY THERE IS NO DELTA LANE — the arithmetic, so it is not re-proposed ═════
--
-- The obvious use of residency is "only rewrite the rows that CHANGED". It cannot
-- pay at a crowd venue with the current shape of 'res', and the reason is
-- structural, not an implementation detail:
--
--   res = Map.elems (rp2Static st') ++ avatarDyn        (SceneResolve.hs:854)
--
--   * 'avatarDyn' is REBUILT FROM SCRATCH every frame (SceneResolve.hs:826) and is
--     ~84 % of 'res' at a crowd venue (~18 k of ~21-25 k rows; the figure is that
--     module's own, SceneResolve.hs:805). Every one of those rows is a fresh tuple
--     with a freshly-composed transform — an animating avatar's attachments move
--     every frame BY DEFINITION. They ARE the delta. Re-pushing them is not waste.
--   * The remaining ~16 % are carried statics, and their per-frame churn
--     ('refreshSet') is tens-to-hundreds of rows. But their ROW INDEX is
--     'Map.elems' position, which renumbers on ANY static insert/delete — and
--     inserts/deletes are routine (a full rebuild fires whenever structGen or
--     nearbyFP moves, i.e. whenever anything enters or leaves draw distance). With
--     no slot-stable index there is nothing to update incrementally INTO.
--
--   CEILING, with the numbers sourced: INC-1's live verdict measured the whole
--   marshal (pack+read) at 4.3-6.6 ms over 21-25 k rows — call it ~200 ns/row.
--   The static class is ~16 % of the rows, so a PERFECT static-delta — one that
--   skips every unrefreshed static's pokes with zero detection cost — saves at
--   most ~0.7-1.0 ms. It buys that with a slot allocator, a keyset-epoch
--   invariant, a resync path, and a recycled-localId hazard (SL reuses localIds
--   after KillObject, so a stale slot can alias a DIFFERENT object) — and it must
--   STILL walk every row to write 'entVec'. REJECTED on arithmetic. A target of
--   "delta-pack < 1.5 ms" is not reachable by ANY delta scheme over this 'res';
--   it is reachable only by the design's own INC-5 endgame, where the ENGINE
--   produces the rows and there is no Haskell-side walk at all (BLOCKER below).
--
--   The one variant that looked cheap — ptr-equality against a retained
--   previous-frame boxed vector — is DOUBLE-forbidden: it is the retained
--   65536-slot boxed vector design §5.6 rules out (it pins every previous bundle's
--   rows: the duplicate-retained-heap failure that parked A2), and its hit rate is
--   the same ~16 % anyway.
--
-- ══ WHAT IS NOT DONE HERE, AND WHY (flagged, not silently skipped) ═══════════
--
-- Design §3 INC-5 specifies the endgame as: the worker calls the ENGINE's resolve
-- against its own CullState, so the engine's emit loop stashes the rows and the
-- Haskell marshal disappears entirely. That is the mechanism that actually deletes
-- the marshal, and this increment builds its substrate — but it is BLOCKED on a
-- lifetime problem that is not this arc's to solve:
--
--   'scene_resolve_transforms' needs the avatar joint world-matrices, packed by
--   'PaletteEngine.packJointMats', which reads each avatar's wmBuf out of
--   'peAvatarWorldMatsBufRef'. Those buffers are FREED ON THE RENDER THREAD ONLY
--   (PaletteEngine.hs:1484, and the call site is render-thread-gated at
--   OpenGirl.hs:6726 for exactly this reason). Reading them from the SDB worker is
--   the palette use-after-free shape CLAUDE.md names by hand. Moving the resolve
--   to the worker therefore requires a joint-mat ownership/lifetime change FIRST.
--
-- So: substrate + the visIndex collapse ship here; the resolve move is a separate,
-- named increment behind a named blocker.
--
-- ══ PRE-REGISTERED PREMISE-FAILURE THRESHOLD (published BEFORE the A/B) ══════
--
-- Judged at ~21-26 k resident rows / ~14 k visible, settled, p99-first, matched
-- avCount, >=2 repeats (roadmap §4 ABAB discipline), from [CULLRELOC-LIVE]:
--
--   * PRIMARY:   'idxMs' must fall to <= 2.0 ms (from the 5.5-6 ms the design
--                attributes to the IntMap build + spine force). If 'idxMs' > 3.0 ms
--                the fromDistinctAscList claim has FAILED and mechanism (2) reverts.
--   * GUARD:     'packMs' must NOT rise by more than 0.3 ms. Residency moves bytes
--                to a different owner; if it costs more than that, the engine's
--                vector is doing something the Haskell buffer was not, and
--                mechanism (1) reverts.
--   * INTEGRITY: 'lidFbN' == 0 and 'fbN' == 0 and [CULLSORT-MT-ORACLE] driftN == 0
--                on every print of the leg. Any nonzero makes the leg a MIXTURE
--                and the timings inadmissible.
--
-- The INC-1/2 rule this succeeds ("pack+read > 6 ms => STOP") is retired as
-- adjudicated (INC-1 verdict: 5.04 ms worse-arm, GO) and is NOT re-run: this
-- increment does not claim to move pack+read, and pretending otherwise would be
-- pre-satisfying a falsifier.
cullSortRelocArm
  :: Ptr ()                     -- ^ rwCullState (worker's engine CullState; may be null)
  -> Ptr Word8                  -- ^ rwCullRowsBuf (INC-1 recovery lane, worker-owned)
  -> Ptr Word32                 -- ^ rwCullOrderBuf (worker-owned, persistent)
  -> Ptr Word32                 -- ^ rwCullLidBuf (worker-owned, 2*maxOut uint32s)
  -> IORef Int                  -- ^ rwRelocLidFb (visIndex lid-emit fallback count)
  -> (Float, Float, Float)      -- ^ wiCamEng (planes + distSq origin + d2)
  -> (Float, Float, Float)      -- ^ wiFocus
  -> Int -> Int                 -- ^ wiWinW / wiWinH
  -> LensShift                  -- ^ wiLensShift (render-side snapshot, G2: X and Y)
  -> Word32                     -- ^ wiMyAvLID
  -> Bool                       -- ^ fullForce (bypass the delta ptr-skip)
  -> IntMap Ent                 -- ^ prevVisIdx snapshot (delta baseline)
  -> [Ent]                      -- ^ res
  -> Int                        -- ^ nRes (== length res, already forced)
  -> IO (Maybe ([Ent], IntMap Ent, Int, Int, Int, Int, RelocSplit))
cullSortRelocArm cullSt rowsBufFb orderBuf lidBuf lidFbRef camEng focus winW winH lensShift myAvLid
                 fullForce prevVisIdx res !nRes = do
  tP0 <- getMonotonicTimeNSec
  -- INC-5: ask the engine for its OWN row storage and pack straight into it. A
  -- null return is a BAIL signal (null state / over the engine's hard cap), NOT
  -- "skip" — we degrade to the INC-1 caller-buffer lane, which is proven and still
  -- compiled, rather than to the much slower Haskell arm. That keeps a DLL-skew or
  -- ghost-growth frame on the fast path whenever it possibly can be.
  residentPtr <- if cullSt == nullPtr then pure nullPtr else cullStateRows cullSt nRes
  let !useResident = residentPtr /= nullPtr
      !rowsBuf     = if useResident then residentPtr else rowsBufFb
  entVec <- MV.unsafeNew nRes
  -- The plane derivation REPLACES 'mkCullCtxSlim' wholesale — including the serial
  -- attachSet scan over all ~26k rows, which the engine now rebuilds itself. Forced
  -- here (the list is lazy) so its cost bills to packMs and cannot leak into engMs.
  planes <- mapM evaluate (extractFrustumPlanes camEng focus winW winH lensShift)
  -- ONE traversal of res: 7 pokeByteOffs + one boxed pointer store per row. Both are
  -- stores of ALREADY-NF values (A1a: avatarDyn strict at construction; A1b:
  -- rp2Static likewise, both build sites), so this pass creates no thunk. parentId
  -- comes from the BOXED 'soParentID' (not the slim spine) — the source INC-1 proved
  -- driftN=0 against a slim-sourced production ctx.
  --
  -- INC-3 note on WHICH field the strictness argument actually load-bears: the bangs
  -- in 'pokeResolvedCullRow' force wc and wr for EVERY row right here, visible or
  -- culled, independently of A1a/A1b. So of the four tuple fields, only 'mm' reaches
  -- the elided force pass unforced-by-this-arm — and 'so' is NF via the raw
  -- collection force (the Option B barrier, stage 1). A1b's real job is therefore
  -- narrow and nameable: guarantee a STATIC row's mm is NF even on the frames where
  -- that row is culled, which is exactly the hole the old force pass could not cover
  -- (it ran over 'visible' only).
  let packGo !_i []                                   = pure ()
      packGo  !i (e@(so, (wx, wy, wz), wr) : rest) = do
        pokeResolvedCullRow rowsBuf i
          (soLocalID so) (soParentID so) (soPCode so) wx wy wz wr
        MV.unsafeWrite entVec i e
        packGo (i + 1) rest
  packGo 0 res
  tP1 <- getMonotonicTimeNSec
  -- INC-5: on the resident lane the engine reads its OWN rows, so nothing is
  -- passed down but the count. 'lidBuf' is passed only when the lid-ascending
  -- index build is armed — a null there skips the engine's lid sort entirely, so
  -- the =0 opt-out really is an opt-out of the WORK, not just of the consumption.
  -- The INC-1 lane (caller buffer, no lid emit) is the recovery path and is
  -- byte-identical in what it returns.
  (nVis, capHit, lidAscOk) <-
    if useResident
      then cullOrderState cullSt nRes planes camEng myAvLid orderBuf
             (if cullRelocLidIdxEnabled then lidBuf else nullPtr) cullOrderMaxRows
      else do (n, ch) <- cullOrderRows rowsBuf nRes planes camEng myAvLid
                           orderBuf cullOrderMaxRows
              pure (n, ch, False)
  tE <- getMonotonicTimeNSec
  if capHit || nVis < 0 || nVis > nRes
    then pure Nothing        -- loud-warned by the FFI wrapper; caller falls back
    else do
      -- LIVE NEGCTL: swap the FIRST two ENGINE indices *before* materialization, so
      -- the frame's SHIPPED `visible` really is out of order and the widened
      -- [CULLSORT-MT-ORACLE] full-set lid compare MUST report driftN > 0. Arming this
      -- and seeing driftN=0 would mean the oracle is not reading this arm's output.
      when (cullRelocNegCtlEnabled && nVis >= 2) $ do
        a <- peekElemOff orderBuf 0
        b <- peekElemOff orderBuf 1
        pokeElemOff orderBuf 0 b
        pokeElemOff orderBuf 1 a
      -- Readback: built head-first by DESCENDING index so the result list is
      -- index-ascending == the engine's nearest-first order. Every index is checked
      -- against nRes before 'MV.unsafeRead' (see the bail-path note above).
      let goRead i acc
            | i < 0     = pure (Just acc)
            | otherwise = do
                !j <- peekElemOff orderBuf i
                let !jj = fromIntegral j :: Int
                if jj < 0 || jj >= nRes
                  then pure Nothing
                  else do !e <- MV.unsafeRead entVec jj
                          goRead (i - 1) (e : acc)
      mVis <- goRead (nVis - 1) []
      case mVis of
        Nothing -> pure Nothing
        Just visible -> do
          _ <- evaluate (length visible)
          tR <- getMonotonicTimeNSec
          -- ── INC-5: the visIndex build ──────────────────────────────────────
          --
          -- SAME KEYS, SAME VALUES, SAME 'IntMap' — every downstream consumer
          -- ('OpenGirl.hs' :3750/:6738/:6777/:13601/:13623/:16009) is untouched.
          -- Only the CONSTRUCTION changes:
          --
          --   OLD  IntMap.fromList over the DISTANCE-ordered `visible` — nVis
          --        separate inserts into a growing PATRICIA trie, and each key is
          --        'soLocalID so', a deref into a ~2.6 KB boxed SceneObject that
          --        the distance order guarantees is in no useful cache order.
          --   NEW  IntMap.fromDistinctAscList over the engine's LID-ASCENDING
          --        (lid, rowIndex) emit — ONE bottom-up O(n) build, no comparisons
          --        and no rebalancing, with every key read from a contiguous
          --        uint32 array the engine wrote microseconds ago.
          --
          -- THE PRECONDITION IS CHECKED, NOT ASSUMED. 'fromDistinctAscList' on a
          -- non-ascending or duplicated key list builds a MALFORMED IntMap that
          -- then silently mis-answers lookups — the worst possible failure shape
          -- for a structure seven render-side consumers index. Two independent
          -- gates stand in front of it:
          --   1. 'lidAscOk' — the ENGINE verified strict ascent while emitting
          --      (it has the lids in hand; the check is one compare per row).
          --      SL localIds recycle after KillObject, so this is a real risk, not
          --      a theoretical one.
          --   2. 'IntMap.size == nVis' — a post-build count check. A duplicate key
          --      that somehow reached the builder collapses two entries into one
          --      and shows up here.
          -- Either gate failing => rebuild with 'fromList' from `visible` (the
          -- proven path, byte-identical, only slower), bump 'lidFbN', warn LOUD.
          -- The frame is never wrong; at worst it is the old speed.
          --
          -- The out-of-range index check is the SAME one the readback does and for
          -- the same reason: a skewed DLL must yield a fallback, never a heap read.
          -- DELIBERATELY UNBANGED: this is the FALLBACK build. A bang here would
          -- force it to WHNF on every frame — and 'IntMap.fromList''s root depends
          -- on the whole input, so WHNF is the ENTIRE nVis-insert build. That would
          -- run both builds every frame and silently delete the increment's win
          -- while still reporting a green oracle. Both consuming branches force it.
          let visIndexOld = IntMap.fromList
                [ (fromIntegral (soLocalID so), e) | e@(so, _, _) <- visible ]
              -- Head-first by DESCENDING pair index => the built list is
              -- lid-ASCENDING, which is exactly fromDistinctAscList's contract.
              goLid i acc
                | i < 0     = pure (Just acc)
                | otherwise = do
                    !lid <- peekElemOff lidBuf (2 * i)
                    !j   <- peekElemOff lidBuf (2 * i + 1)
                    let !jj = fromIntegral j :: Int
                    if jj < 0 || jj >= nRes
                      then pure Nothing
                      else do !e <- MV.unsafeRead entVec jj
                              goLid (i - 1) ((fromIntegral lid, e) : acc)
          !visIndex <-
            if not (cullRelocLidIdxEnabled && useResident && lidAscOk)
              then pure visIndexOld
              else do
                mPairs <- goLid (nVis - 1) []
                case mPairs of
                  Nothing -> do
                    !n <- atomicModifyIORef' lidFbRef (\c -> (c + 1, c + 1))
                    hPutStrLn stderr ("[CULLRELOC] WARN lid-index emit carried an"
                      ++ " OUT-OF-RANGE row index (nRes=" ++ show nRes
                      ++ " nVis=" ++ show nVis ++ ") -- visIndex rebuilt from"
                      ++ " visible via fromList (lidFbN=" ++ show n ++ ")")
                    pure visIndexOld
                  Just pairs -> do
                    let !ix = IntMap.fromDistinctAscList pairs
                    if IntMap.size ix == nVis
                      then pure ix
                      else do
                        !n <- atomicModifyIORef' lidFbRef (\c -> (c + 1, c + 1))
                        hPutStrLn stderr ("[CULLRELOC] WARN lid-index size="
                          ++ show (IntMap.size ix) ++ " /= nVis=" ++ show nVis
                          ++ " (duplicate localId in the visible set) -- visIndex"
                          ++ " rebuilt from visible via fromList (lidFbN="
                          ++ show n ++ ")")
                        pure visIndexOld
          tI <- getMonotonicTimeNSec
          -- ── INC-3: the transform force pass is ELIDED on this arm ──────────
          -- Every row here is NF BY CONSTRUCTION, so forcing is a re-walk of
          -- already-evaluated values. The argument, exhaustively:
          --
          --   'visible' ⊆ 'res', and 'res' has exactly two classes
          --   (SceneResolve 'resolveTransformsP2', the worker's ONLY resolve entry
          --   point — 'resolveTransformsCpp' is render/oracle side and is not even
          --   imported here):
          --     · avatarDyn  — A1a: strict at construction, forced with the 'res'
          --                    spine inside the resolve bracket.
          --     · rp2Static  — A1b (INC-3): strict at construction at BOTH sites
          --                    ('fullRebuild' + the incremental 'staticMap''), so
          --                    new/refreshed rows are NF on the frame that builds
          --                    them and carried rows are NF by induction.
          --   The relocation adds nothing: the engine returns INDICES, the readback
          --   conses existing tuples, and the pack pass only READS wc/wr. No row
          --   reaches this point through any other path.
          --
          -- Why this was pure waste rather than a small win: avatarDyn is rebuilt
          -- every frame, so its rows are NEVER pointer-equal to the previous
          -- bundle's — the delta pass's ptr-eq skip MISSES on all ~18k of them and
          -- re-forces every one, every frame, finding nothing. That is the whole of
          -- the 2.6-3.6 ms 'bsCullSortForceUs'.
          --
          -- What is NOT elided: 'forceVisIndexSpine'. The IntMap is genuinely NEW
          -- each frame and '!visIndex' pins only its root, so the render thread
          -- would meet an unforced spine. Its VALUES are the same NF tuples, which
          -- is why the cheap spine walk suffices where 'forceVisibleIndex' (a full
          -- re-walk of values) does not.
          --
          -- The claim is MEASURED, not asserted: [CULLRELOC-NF-ORACLE] below runs
          -- the elided pass at mod-240 under an allocation-counter bracket.
          fN <- if not cullRelocForceEnabled
            then do forceVisIndexSpine visIndex
                    pure relocForceElided
            else if forceIncrEnabled
              -- OPENGIRL_CULLSORT_RELOC_FORCE=1 — the pre-INC-3 body, verbatim.
              then do n <- if not fullForce
                             then forceResolvedTransformsDelta prevVisIdx visible
                             else do forceResolvedTransforms visible
                                     pure (-1)
                      forceVisIndexSpine visIndex
                      pure n
              else do forceResolvedList visible
                      forceVisibleIndex visIndex
                      pure (-1)
          tM <- getMonotonicTimeNSec
          -- The force bracket is SEPARATE from the index build (not merged into one
          -- "mat") because it is published as bsCullSortForceUs and is INC-3's
          -- falsifier. matMs in the print is the sum ('rsMatNs').
          let !split = RelocSplit (tP1 - tP0) (tE - tP1) (tR - tE) (tI - tR) (tM - tI)
          pure (Just ( visible, visIndex
                     , nRes                -- primCount (== length res)
                     , nRes - nVis         -- culledCount
                     , fN, nVis, split ))

-- ===========================================================================
-- RESOLVE RELOCATION INC-3 — THE LIVE ARM
-- ===========================================================================

-- | Everything 'resolveRelocLiveArm' hands back. It spans BOTH stages (resolve
-- and cullSort) because the engine does not respect the Haskell stage boundary:
-- the marshal + resolve are the resolve stage and the cull + readback + index are
-- the cullSort stage, but they are one uninterrupted run of engine calls over one
-- 'CullState' and splitting them across two call sites would mean publishing the
-- state half-filled. So the arm takes BOTH stage boundary timestamps itself and
-- returns them, and 'buildBundle' uses those instead of taking its own.
--
-- The GC bracket travels with it for the same reason: 'buildBundle' opens the
-- cullSort GC bracket immediately after @tResolve@, which on this arm is a point
-- INSIDE the arm. Snapshotting outside would attribute the cull's GC to the wrong
-- stage — so the arm takes it, and the caller reads it off the record.
data ResolveLive = ResolveLive
  { rlVisible   :: ![Ent]              -- ^ the frame's shipped visible, nearest-first
  , rlVisIndex  :: !(IntMap Ent)       -- ^ lid -> Ent (same keys/values as ever)
  , rlNIn       :: !Int                -- ^ rows marshaled (== Map.size nearbyFresh)
  , rlNOut      :: !Int                -- ^ rows the ENGINE emitted (the `res` analogue)
  , rlNVis      :: !Int                -- ^ visible count
  , rlHud       :: ![EntM]             -- ^ hudRes (STAYS Haskell — 'buildHudResolved'; INC-4 keeps its M44)
  , rlTResolve  :: !Word64             -- ^ stage boundary: end of the resolve stage
  , rlTCullSort :: !Word64             -- ^ stage boundary: end of the cullSort stage
  , rlGcNs      :: !Word64             -- ^ GC ns inside the cullSort bracket
  , rlGcN       :: !Word64             -- ^ GC count inside the cullSort bracket
  , rlMarshalNs :: !Word64             -- ^ WHOLE marshal stage (maps + poke) — the historical bracket
  , rlIsectNs   :: !Word64
      -- ^ RIP-OUT #4 sub-bracket: the MAP-CONSTRUCTION half of 'rlMarshalNs'
      -- (@nearbyRaw@ + @nearbyFresh@). Split out because the un-split bracket had
      -- everyone reading @marshalMs@ as a poke loop when two ~19 k-node
      -- 'Data.Map' builds were sitting inside it. @pokeMs = marshalMs - isectMs@.
  , rlMReuse    :: !Int
      -- ^ RIP-OUT #4: which marshal arm drove. 2 = wholesale (pointer-identical
      -- inputs: no map built, no row walked, no row poked), 1 = row-aligned
      -- ptr-diff, 0 = full poke (first bundle / post-TP / row-count change),
      -- -1 = the INC-5 legacy lane drove.
  , rlMPoked    :: !Int
      -- ^ RIP-OUT #4: rows actually poked this bundle, against @nIn@. THE
      -- INCREMENT'S HEADLINE NUMBER — the ratio to @nIn@ is the claim, and it is
      -- measured per bundle rather than inferred from [DBUF-FORCE]'s @forced=@
      -- (which counts @objRaw@ changes, a different set: it does not see the
      -- nearby-set churn that shifts row indices).
  , rlEngResNs  :: !Word64             -- ^ scene_resolve_transforms_ex  (`E`)
  , rlHudNs     :: !Word64             -- ^ the Haskell HUD resolve
  , rlSplit     :: !RelocSplit         -- ^ cullSort-stage split (pack/eng/read/idx/force)
  , rlGen       :: !Word64             -- ^ st.resolveGen — PROOF the resolve ran
  , rlSlimB     :: !Int64
      -- ^ INC-4 [ENTSLIM]: bytes allocated by the SHIPPED readback over @nVis@
      -- rows, on the sample frame. -1 off-sample.
  , rlSlimNegB  :: !Int64
      -- ^ INC-4 [ENTSLIM]: bytes allocated by the DELETED readback — the
      -- @Storable OutXform@ peek plus 'columnMajorToM44' — re-run over the SAME
      -- rows on the SAME frame and thrown away. This is the increment's own
      -- before-number, measured in the same process, the same regime and the same
      -- object set as the after-number, which is the only way it is comparable:
      -- there is no @=0@ arm that puts the matrix back in 'Ent'. -1 off-sample.
  , rlSlimN     :: !Int
      -- ^ INC-4 [ENTSLIM]: rows both brackets covered (== nVis). -1 off-sample.
  , rlState     :: !(Ptr ())
      -- ^ INC-4: WHICH half of the ping-pong pair holds this bundle's transforms.
      -- Travels into 'rbXformState' with 'rlGen' into 'rbXformGen', and the render
      -- thread binds the pair for the frame it draws them on. Before INC-4 the
      -- caller passed the state in and never needed it back, because the rows were
      -- copied out into boxed M44s; now the rows STAY in the state and the state's
      -- identity is what the frame is drawn against.
  }

-- | What the live arm decided. THREE outcomes, not two, and the third one is the
-- difference between a trustworthy @fbN@ and a useless one.
--
-- @fbN@ is the leg-admissibility gate: nonzero on a settled leg means some frames
-- were driven by the Haskell arm, so the leg is a timing MIXTURE and inadmissible.
-- That only works if @fbN@ counts FAILURES. An EMPTY input set is not a failure —
-- it is a legal frame (pre-login, or the first frames after a cross-region TP into
-- a sparse region, where @objectsAngVel ∩ nearbyAll@ is momentarily empty). Folding
-- it into the bail count would make any leg that started before login declare
-- itself a mixture, and the gate would be read as failed for a reason that has
-- nothing to do with the increment. The INC-2 shadow drew the same line
-- (@emitSkip "empty"@ was a SKIP, never a sample).
data LiveArmResult
  = LiveOk   !ResolveLive   -- ^ the engine drove this frame
  | LiveNA                  -- ^ empty input set: legal, silent, NOT counted in fbN
  | LiveBail !String        -- ^ a genuine bail: LOUD, counted, and the leg is a mixture

-- | INC-3: the ENGINE resolve drives the bundle.
--
-- ── THE PIPELINE, AND WHY EACH STEP IS THE ONE IT IS ────────────────────────
--
--   marshal   @Map.elems nearbyFresh@ -> ResolveInput[], from the RAW rotations,
--             BYTE-IDENTICAL to 'SceneResolve.resolveTransformsCpp' and to the
--             INC-2 shadow. Same set, same order, same 79 B/row. That identity is
--             what lets INC-2's measured @marshalMs@ carry over unmodified.
--   resolve   'c_scene_resolve_transforms_ex' into the worker's OWN 'CullState'.
--             Joints come from INC-1's CLAIMED ring slot — engine-resident memory
--             the render thread's publish is excluded from for this whole build.
--             The worker never dereferences a palette @wmBuf@, so CLAUDE.md's
--             render-thread-frees rule is satisfied VACUOUSLY.
--   cull      'cullOrderState' over that same state. NO PACK PASS: the resolve's
--             emit loop already filled @st.resolvedCull@, strictly inside its
--             @++n@ block, so @resolvedCull.size() == nOut@ exactly and the rows
--             the cull reads ARE the rows the resolve just wrote. This deletion is
--             the increment's second headline (~5.3 ms) and it retires the INC-5
--             pack-guard deviation.
--   readback  @orderBuf[k]@ -> @outBuf[idx]@ -> re-zip against @nearbyFresh@.
--
-- ── DEVIATION (declared, with its proof): the readback does NOT call
--    scene_resolve_get_ordered_visible_ex ───────────────────────────────────
--
-- Design 3 specifies the readback as @scene_resolve_get_ordered_visible_ex@ +
-- 'peekRows'. This arm reads @outBuf@ directly at the order indices instead. The
-- two are PROVABLY the same rows in the same order, and the direct read is a
-- strict subset of the work:
--
--   * @out[k]@ and @st.resolvedCull[k]@ are written in the SAME @++n@ block of the
--     resolve emit loop (@scene_resolve.cpp@), with a FATAL asserting
--     @resolvedCull.size() == n@. So emit index @k@ names the same row in both,
--     and @out[k].mm/wc/wr@ is the same data @resolvedXform[out[k].localId]@ holds.
--   * 'cullOrderState' fills @orderOut@ with INPUT INDICES into @resolvedCull@,
--     nearest-first under the total order @(distSq, inputIndex)@ — and the
--     engine's own header states that this is exactly the permutation
--     @scene_resolve_get_ordered_visible_ex@ recomputes.
--
-- ⇒ Calling the export would re-run a @stable_sort@ over nVis and do nVis hash
-- lookups into @resolvedXform@ to arrive at rows we can index directly. At ~14 k
-- visible that is a sort plus 14 k hash probes per frame, bought for nothing. The
-- export is NOT deleted: it is the shadow's readback and INC-4's, and the
-- deviation-1 consolidation means it and its lid-shaped sibling now share one
-- body, so it cannot rot.
--
-- ── FAIL TOWARD THE PROVEN PATH ─────────────────────────────────────────────
-- Every bail returns 'Nothing', and 'buildBundle' then runs the FULL Haskell path
-- for that frame — loudly, counted in @fbN@. A leg with @fbN > 0@ is a MIXTURE and
-- its timings are inadmissible; that is why the count is printed on the witness
-- line rather than left to a grep. Bail classes: null state, row cap (ghost
-- growth — never a truncated marshal), the @0xFFFFFFFF@ resolve/cull sentinel, a
-- cull cap hit, an out-of-range order index (skewed DLL).
{-# INLINE resolveRelocLiveArm #-}
resolveRelocLiveArm
  :: Ptr ()                        -- ^ rwCullState (the state the resolve fills AND the cull reads)
  -> Ptr ResolveInput              -- ^ rwResolveInBuf
  -> Ptr OutXform                  -- ^ rwResolveOutBuf
  -> Ptr Word32                    -- ^ rwCullOrderBuf
  -> Ptr Word32                    -- ^ rwCullLidBuf
  -> IORef Int                     -- ^ rwRelocLidFb (visIndex lid-emit fallback count)
  -> IORef Int                     -- ^ rwInc5MarshalFb (INC-5 fast-marshal-lane fallback count)
  -> IORef Int                     -- ^ rwResolveRowHighWater (C1 max nIn)
  -> IORef Int                     -- ^ rwResolveRowcapBail (C1 row-cap subset of fbN)
  -> IORef MarshalCache            -- ^ RIP-OUT #4: rwMarshalCache (the input buffer's shadow)
  -> Ptr ResolveInput              -- ^ RIP-OUT #4: rwMarshalOraBuf (oracle scratch; never resolved from)
  -> IORef (Int, Int, Int)         -- ^ RIP-OUT #4: rwMarshalStats (samples, identical, mismatched)
  -> WorkItem
  -> Map.Map Word32 SceneObject    -- ^ objAng (angVel-applied; the re-zip record)
  -> Map.Map Word32 SceneObject    -- ^ objRaw (raw rotations; the marshal source)
  -> Map.Map Word32 SceneObject    -- ^ RIP-OUT #4: angPatch (the spinner patch objAng is objRaw ∪ this)
  -> Ptr Float -> Int -> Ptr Word32
                                   -- ^ INC-1 claimed slot: mats, n, lids
  -> IO LiveArmResult
resolveRelocLiveArm st inBuf outBuf orderBuf lidBuf lidFbRef inc5FbRef
                    rowHighRef rowcapBailRef
                    mcRef oraBuf mStatsRef wi objAng objRaw angPatch
                    jsMats jsN jsLids
  | st == nullPtr = pure (LiveBail "nullstate")
  | otherwise = do
      -- ── RESOLVE STAGE ────────────────────────────────────────────────────
      -- INC-4 [ENTSLIM] sample phase. 19, chosen because it is the first mod-240
      -- phase in this module nothing else samples on: 3 is [RESOLVERELOC-LIVE] +
      -- the cullSort oracles, 5 the worker-2 oracle, 7 the NF + ready-incr ones,
      -- 9 the joint snapshot, 11 the shadow + the lid-index oracle, 17 the
      -- incremental-force oracle. Stacking heavy samples on one frame makes that
      -- frame a spike whose attribution nobody can unpick afterwards, which is
      -- the reason 'resolveShadowPhase' exists as a named constant at all.
      let !entSlimSample = entSlimWitnessEnabled && wiFrameCount wi `mod` 240 == 19
          -- RIP-OUT #4's oracle phase. 23, and the separation is LOAD-BEARING
          -- rather than tidy: [RESOLVERELOC-LIVE] prints its timings on phase 3,
          -- so the oracle's full re-marshal + memcmp can never land on a frame
          -- whose marshalMs/resolveMs anybody reads. No printed number in this
          -- module includes oracle work.
          !marshalSample = marshalOracleEnabled
                        && wiFrameCount wi `mod` 240 == marshalOraclePhase
      tM0 <- getMonotonicTimeNSec
      mc0 <- readIORef mcRef
      let !nearbyAllW = wiNearbyAll wi
          -- ══ RIP-OUT #4 (a): ONE INTERSECTION, NOT TWO ══════════════════════
          -- @nearbyFresh@ is derivable from @nearbyRaw@ because RIP-OUT #1 made
          -- @objAng@ a PATCH over @objRaw@ (@Map.union angPatch objRaw@, left
          -- biased, @keys angPatch ⊆ keys objRaw@). So at every key, @objAng@
          -- hands back @angPatch@'s record if it has one and @objRaw@'s
          -- otherwise — which is exactly what a left-biased union of the patch
          -- RESTRICTED to the nearby set over @nearbyRaw@ hands back, the same
          -- record objects, not merely equal ones. @angPatch@ is the spinner set,
          -- so both ops are O(|patch|·log n) with the 19 k-node spine SHARED.
          --
          -- The restriction is 'Map.intersection' (small ∩ big, values from the
          -- LEFT = the patched records) rather than 'Map.restrictKeys' over
          -- @Map.keysSet nearbyRaw@ — that would build a 19 k-node 'Data.Set' to
          -- avoid building a 19 k-node 'Data.Map', which is not an improvement.
          --
          -- The INC-5 key-set premise is now checked in O(1) on 'Data.Map''s
          -- size-annotated roots instead of by comparing two intersections that
          -- each cost 19 k nodes to produce. A failure means @objAng@ is NOT a
          -- total map over @objRaw@ — INC-5's premise — so it takes the legacy
          -- two-intersection path AND counts into @i5FbN@, the counter whose
          -- documented meaning is precisely "the key-set argument is wrong".
          !keySetOk  = Map.size objAng == Map.size objRaw
          !deriveNF  = marshalIncrEnabled && angVelEngineEnabled && keySetOk
          -- ══ RIP-OUT #4 (c): WHOLESALE REUSE ════════════════════════════════
          -- 'Data.Map' is immutable, so pointer-equal roots mean the same key set
          -- AND the same values — there is no weaker reading of a TRUE here. If
          -- both inputs to the intersection are the same closures the previous
          -- bundle used, the intersection is the same map, its rows are the same
          -- records, and the persistent buffer already holds their bytes.
          !reuseIsect = marshalIncrEnabled
                     && not (V.null (mcRows mc0))
                     && ptrEqObjMap (mcObjRaw mc0)    objRaw
                     && ptrEqObjMap (mcNearbyAll mc0) nearbyAllW
          !nearbyRawD
            | reuseIsect = mcNearbyRaw mc0
            | otherwise  = Map.intersectionWith (\raw _old -> raw) objRaw nearbyAllW
          !nearbyFresh
            | deriveNF   = Map.union (Map.intersection angPatch nearbyRawD) nearbyRawD
            | otherwise  = Map.intersectionWith (\fresh _old -> fresh) objAng nearbyAllW
          -- INC-5: O(1) against 'Data.Map''s size-annotated root. This replaces a
          -- @length@ walk over a 21 k-cons list that was materialised only to be
          -- counted and then walked a second time by the marshal.
          !nIn         = Map.size nearbyFresh
      -- Sub-bracket: everything above is MAP CONSTRUCTION, everything below is
      -- the row poke. The pre-RIP-OUT-#4 @marshalMs@ conflated the two, which is
      -- why "the marshal" was read as a poke loop when two 19 k-node map builds
      -- were sitting inside the same bracket. Both halves are now printed.
      tMI <- getMonotonicTimeNSec
      !rowHi <- atomicModifyIORef' rowHighRef $ \hi ->
        let !hi' = max hi nIn in (hi', hi')
      when (marshalIncrEnabled && angVelEngineEnabled && not keySetOk) $
        modifyIORef' inc5FbRef (+1)
      if nIn == 0
        -- LEGAL, not a failure -- see 'LiveArmResult'. Counting this in fbN would
        -- make every leg that started before login declare itself a mixture.
        then pure LiveNA
        else if not (resolveRowCapAllows nIn)
        -- Ghost growth. NEVER a truncated marshal: that would resolve a DIFFERENT
        -- object set and ship it as though it were the frame.
        then do
          !rowcapN <- atomicModifyIORef' rowcapBailRef
            (\n -> let !n' = n + 1 in (n', n'))
          pure (LiveBail ("rowcap:" ++ show nIn
                       ++ ":cap=" ++ show resolveRowCap
                       ++ ":hi=" ++ show rowHi
                       ++ ":rowcapBailN=" ++ show rowcapN))
        else do
          -- ══ INC-5: THE INPUT MARSHAL ═══════════════════════════════════════
          --
          -- FAST LANE (default; 'inc5MarshalEnabled' documents the full argument):
          -- the raw records arrive from ONE intersection over @objRaw@ rather than
          -- @nIn@ lookups into it, and each row is written straight into @inBuf@
          -- with no intermediate 'ResolveInput' record. Key set and iteration
          -- order are identical to the legacy lane — @keys objAng == keys objRaw@
          -- because @objAng@ is a total map over @objRaw@, both intersections take
          -- the same @nearbyAll@ key filter, and 'Data.Map' enumerates ascending —
          -- so the bytes reaching the engine are the same bytes in the same slots.
          --
          -- The size equality is CHECKED, not assumed. It cannot fail; that is the
          -- point of measuring it. If it ever does, the frame silently takes the
          -- legacy lane and @i5FbN@ says so on the next witness line, because the
          -- alternative — marshalling a row count that disagrees with @nIn@ —
          -- would hand the engine a DIFFERENT object set and ship the result as
          -- the frame. That is the one failure this arm never tolerates, and it is
          -- why the row cap above bails rather than truncating.
          --
          -- ══ RIP-OUT #4 (b): THE ROW-ALIGNED PTR-DIFF ═══════════════════════
          --
          -- @mcRows@ is the buffer's shadow: the record that produced row @i@ last
          -- bundle. Walk this bundle's rows against it BY INDEX and poke row @i@
          -- only when the record differs. Three properties make this sound
          -- without any assumption about set stability:
          --
          --   * The buffer PERSISTS. It is one 'mallocBytes' at spawn, this
          --     thread is its only writer, and @scene_resolve_transforms_ex@
          --     takes it @const@ and copies every field into its own @RObj@
          --     vector before touching anything. Last bundle's bytes are still
          --     there, unmodified, byte for byte.
          --   * INDEX ALIGNMENT, not key alignment. If the nearby set shifts, the
          --     records sitting at the shifted indices are different records, the
          --     ptr test fails there, and those rows are re-poked. Nothing has to
          --     be true about the key set for this to be correct.
          --   * 'ptrEqSO' cannot FALSE-POSITIVE. @mcRows@ keeps every previous
          --     record LIVE, so no distinct live object can occupy that address;
          --     TRUE means literally the same closure, hence the same 19 fields,
          --     hence bytes 'pokeResolveInputFrom' would have written unchanged.
          --     (The same argument :1414 and 'forceRawCollectionsIncr' already
          --     rest on.) FALSE is always safe — it just re-pokes.
          --
          -- The shadow vector is written in the SAME pass that pokes, so the two
          -- cannot drift apart under a later edit: there is no second loop to
          -- forget to update.
          --
          -- @mreuse@: 2 = wholesale (no map built, no row walked, no row poked),
          -- 1 = row-diff, 0 = full poke (first bundle / post-TP / length change).
          (!i5fast, !mMode, !mPoked, !mVec) <-
            if not inc5MarshalEnabled
              then pure (False, -1, 0, V.empty)
              else if Map.size nearbyRawD /= nIn
                then do modifyIORef' inc5FbRef (+1)
                        pure (False, -1, 0, V.empty)
                else if not marshalIncrEnabled
                  -- @OPENGIRL_MARSHAL_INCR=0@: the INC-5 fast lane VERBATIM. Not
                  -- "the increment with its arms disabled" — the shadow vector is
                  -- not built either, because a control arm that pays for
                  -- bookkeeping the baseline never had would flatter the flag arm
                  -- by exactly the cost of that bookkeeping.
                  then do
                    _ <- foldM (\ !i so -> do
                                   pokeResolveInputFrom
                                     (castPtr inBuf `plusPtr` (i * resolveInputSize)) so
                                   pure (i + 1))
                               (0 :: Int) (Map.elems nearbyRawD)
                    pure (True, 0 :: Int, nIn, V.empty)
                else do
                  let !prevVec = mcRows mc0
                      !rowDiff = V.length prevVec == nIn
                  if reuseIsect && rowDiff
                    then pure (True, 2 :: Int, 0 :: Int, prevVec)
                    else do
                      curVecM <- MV.unsafeNew nIn
                      let go !i !nP srcs = case srcs of
                            []         -> pure (i, nP)
                            (so:rest)  -> do
                              MV.unsafeWrite curVecM i so
                              if rowDiff && ptrEqSO so (V.unsafeIndex prevVec i)
                                then go (i + 1) nP rest
                                else do
                                  pokeResolveInputFrom
                                    (castPtr inBuf `plusPtr` (i * resolveInputSize)) so
                                  go (i + 1) (nP + 1) rest
                      (!_nFill, !nPk) <- go (0 :: Int) (0 :: Int) (Map.elems nearbyRawD)
                      !curVec <- V.unsafeFreeze curVecM
                      pure (True, if rowDiff then 1 else 0, nPk, curVec)
          -- LEGACY LANE: verbatim pre-INC-5 marshal. Reached under
          -- @OPENGIRL_INC5_MARSHAL=0@ (the A/B lever) and on the impossible
          -- size-divergence above. Kept whole, in one piece, so the opt-out
          -- restores the old behaviour exactly rather than approximately.
          when (not i5fast) $ do
            let !cppInputs = [ Map.findWithDefault so (soLocalID so) objRaw
                             | so <- Map.elems nearbyFresh ]
            _ <- foldM (\ !i so -> do
                           poke (castPtr inBuf `plusPtr` (i * resolveInputSize))
                                (sceneObjectToResolveInput so)
                           pure (i + 1))
                       (0 :: Int) cppInputs
            pure ()
          -- Publish the cache in the same breath as the pokes it describes. The
          -- LEGACY lane EMPTIES it rather than recording rows: that lane writes
          -- the buffer from a different expression (@cppInputs@), and the next
          -- bundle must re-establish the base case from a full marshal rather
          -- than diff against rows this arm did not itself write.
          if i5fast && marshalIncrEnabled
            then writeIORef mcRef $! MarshalCache objRaw nearbyAllW nearbyRawD mVec
            else writeIORef mcRef emptyMarshalCache
          tM1 <- getMonotonicTimeNSec
          -- ══ [MARSHALINCR-ORACLE] — RIP-OUT #4's STALENESS NEGATIVE CONTROL ══
          --
          -- The one failure an incremental marshal can have is a DROPPED update:
          -- a row whose record changed and whose bytes were not rewritten. That
          -- ships a wrong frame, silently, and it is the failure mode this
          -- codebase has already paid three weeks for once. So it is checked
          -- DIRECTLY, at the byte level, against a FULL marshal of the very same
          -- rows — not inferred from a downstream symptom.
          --
          -- Independence, deliberately: the shadow marshal uses the 'Storable'
          -- spelling (@poke (sceneObjectToResolveInput so)@) while the shipped
          -- path uses 'pokeResolveInputFrom'. 'SceneFFI' keeps those two
          -- expressions separate for exactly this purpose — a divergence would
          -- have to be reproduced by hand, in another module, to escape.
          --
          -- NOT VACUOUS, and the log proves it rather than asserting it: the row
          -- count and the BYTE count compared are both printed, alongside
          -- cumulative (samples, identical, MISMATCH) counters. A leg that
          -- compared nothing says so in a skim. A leg that compared 19 k rows
          -- × 79 B says that too.
          --
          -- It runs on phase 23; [RESOLVERELOC-LIVE] prints on phase 3. No
          -- timing this module publishes contains any of this work.
          when (marshalSample && i5fast) $ do
            _ <- foldM (\ !i so -> do
                           poke (castPtr oraBuf `plusPtr` (i * resolveInputSize))
                                (sceneObjectToResolveInput so)
                           pure (i + 1))
                       (0 :: Int) (Map.elems nearbyRawD)
            -- Row-granular so a mismatch NAMES the row and its localId instead of
            -- reporting "the buffers differ somewhere in 1.5 MB".
            let cmpGo !i
                  | i >= nIn  = pure (-1 :: Int)
                  | otherwise = do
                      r <- c_memcmp (castPtr inBuf  `plusPtr` (i * resolveInputSize))
                                    (castPtr oraBuf `plusPtr` (i * resolveInputSize))
                                    (fromIntegral resolveInputSize)
                      if r == (0 :: CInt) then cmpGo (i + 1) else pure i
            !bad <- cmpGo 0
            -- The derived @nearbyFresh@ against the LEGACY one it replaced. Value
            -- POINTER identity, not equality: the derivation argument predicts
            -- literally the same record objects on both sides, so anything less
            -- than 100 % here means the argument is wrong even if the values
            -- happen to agree.
            let !nfRef    = Map.intersectionWith (\fresh _old -> fresh) objAng nearbyAllW
                !nfN      = Map.size nfRef
                !nfKeysOk = Map.keys nfRef == Map.keys nearbyFresh
                !nfPairs  = zip (Map.elems nfRef) (Map.elems nearbyFresh)
                !nfPtrEq  = length [ () | (a, b) <- nfPairs, ptrEqSO a b ]
            -- ── WHY THE POINTER TEST ALONE IS NOT AN ANSWER ────────────────
            -- 'reallyUnsafePtrEquality#' is ONE-SIDED: TRUE proves identity,
            -- FALSE proves nothing. Two references to the same record read as
            -- different pointers whenever one of them is an indirection — and
            -- the two derivations reach their values by different routes
            -- ('Data.Map.Strict.intersectionWith' binds @let !x = f x1 x2@ and so
            -- stores the FORCED value, while 'Map.union' \/ 'Map.intersection'
            -- apply no function and carry the stored one through untouched). So a
            -- pointer deficit here has two possible causes with opposite
            -- severities, and an oracle that cannot tell them apart raises an
            -- alarm nobody can act on.
            --
            -- So every pointer-mismatched pair is re-checked by VALUE, in the one
            -- currency this layer is defined in: marshal BOTH records with the
            -- shipped poke and memcmp the 79 bytes. That covers every field the
            -- resolve and the draw path read off these records (localId, fullId,
            -- pcode, state, parent, pos, rot, scale, angVel).
            --
            --   nfArtifact = pointer differs, BYTES IDENTICAL  -> benign
            --   nfRealDiff = BYTES DIFFER                      -> a real divergence
            --
            -- Only @nfRealDiff@ is a failure. It is the number the FATAL-CLASS
            -- line below gates on.
            (!nfArtifact, !nfRealDiff) <-
              if nfPtrEq == nfN
                then pure (0 :: Int, 0 :: Int)
                else allocaBytes (2 * resolveInputSize) $ \scratch -> do
                  let sA = castPtr scratch :: Ptr Word8
                      sB = sA `plusPtr` resolveInputSize
                      goNF !art !real [] = pure (art, real)
                      goNF !art !real ((a, b) : rest)
                        | ptrEqSO a b = goNF art real rest
                        | otherwise = do
                            pokeResolveInputFrom sA a
                            pokeResolveInputFrom sB b
                            r <- c_memcmp sA sB (fromIntegral resolveInputSize)
                            if r == (0 :: CInt)
                              then goNF (art + 1) real rest
                              else goNF art (real + 1) rest
                  goNF 0 0 nfPairs
            (!sN, !sI, !sM) <- atomicModifyIORef' mStatsRef
              (\(a, b, c) ->
                 let !a' = a + 1
                     !b' = if bad < 0 then b + 1 else b
                     !c' = if bad < 0 then c else c + 1
                 in ((a', b', c'), (a', b', c')))
            !badLid <- if bad < 0 then pure (0 :: Word32)
                       else peekByteOff (castPtr inBuf `plusPtr`
                                          (bad * resolveInputSize)) 0
            hPutStrLn stderr
              ("[MARSHALINCR-ORACLE] f=" ++ show (wiFrameCount wi)
               ++ " rows=" ++ show nIn
               ++ " cmpBytes=" ++ show (nIn * resolveInputSize)
               ++ " identical=" ++ (if bad < 0 then "1" else "0")
               ++ " firstDiffRow=" ++ show bad ++ " firstDiffLid=" ++ show badLid
               ++ " mreuse=" ++ show mMode
               ++ " poked=" ++ show mPoked ++ "/" ++ show nIn
               ++ " nfKeysOk=" ++ (if nfKeysOk then "1" else "0")
               ++ " nfPtrEq=" ++ show nfPtrEq ++ "/" ++ show nfN
               -- nfArtifact = ptr differed, bytes identical (benign, expected on
               -- the patch keys). nfReal = bytes DIFFERED — the only failure.
               ++ " nfArtifact=" ++ show nfArtifact
               ++ " nfReal=" ++ show nfRealDiff
               ++ " samples=" ++ show sN ++ " ident=" ++ show sI
               ++ " MISMATCH=" ++ show sM)
            when (bad >= 0 || not nfKeysOk || nfRealDiff /= 0) $
              hPutStrLn stderr
                ("[MARSHALINCR-ORACLE] FATAL-CLASS f=" ++ show (wiFrameCount wi)
                 ++ " the incremental marshal DIVERGED from a full marshal of the "
                 ++ "same rows (row=" ++ show bad ++ " lid=" ++ show badLid
                 ++ " nfKeysOk=" ++ show nfKeysOk ++ " nfReal=" ++ show nfRealDiff
                 ++ "/" ++ show nfN ++ ") -- OPENGIRL_MARSHAL_INCR=0 restores the "
                 ++ "full marshal; this leg is INADMISSIBLE")
          nOutW <- BSU.unsafeUseAsCStringLen (uuidBytes (wiSelfUUID wi)) $ \(selfPtr, _) ->
                     c_scene_resolve_transforms_ex st inBuf (fromIntegral nIn)
                       (castPtr selfPtr) (wiAngvelTime wi)
                       jsLids jsMats (fromIntegral jsN)
                       outBuf (fromIntegral resolveRowCap)
          tRes <- getMonotonicTimeNSec
          if nOutW == resolveExBailSentinel || nOutW > fromIntegral resolveRowCap
            then pure (LiveBail ("resolvebail:" ++ show nOutW))
            else do
              let !nOut = fromIntegral nOutW :: Int
              -- HUD stays Haskell (design 7.2). Computed HERE, inside the resolve
              -- stage, because that is where 'resolveTransformsP2' computed it —
              -- so the stage comparison across the =0 lever stays like-for-like.
              --
              -- ══ lane-HPFEED SDBW-HUD (2026-11-26) ═══════════════════════════════
              -- Design 7.2 kept the HUD in Haskell because it is ~40 rows. The ROWS are;
              -- the SELECTION was not: 'buildHudResolved' tries every nearby row (one
              -- parent 'Map.lookup' each over ~21 k rows), which is the whole of the
              -- [RSTAGE] hud term (3.4-3.9 ms per bundle on the 1700). The engine resolve
              -- that just ran built the same table with parent indices, so it hands back
              -- the candidate lids (a SUPERSET by construction) and the SAME Haskell
              -- transform runs on those alone. The HUD math does not move.
              --
              -- 'orderBuf' is free here: 'cullOrderState' first writes it in the cullSort
              -- stage below, and 'peekArray' has copied the lids out before that.
              -- The a851 full scan ('buildHudResolved') drives only when the candidate
              -- lane is off (flag =0, engine "not available", or the D1 guard below).
              let !sdbwSample = wiFrameCount wi `mod` 240 == 13
              -- D1 (review 70714698): the engine walk stops at parentId 0, but the Haskell walk
              -- looks lid 0 up in objAng. If objAng ever holds lid 0 the two rules can part, so
              -- such a bundle takes the full scan (counted in fbN). One O(log n) lookup per bundle.
              mHudLids <- if sdbwHudEnabled && Map.notMember 0 objAng
                            then sdbwHudCandidates st orderBuf
                            else pure Nothing
              let !hudRes = case mHudLids of
                    Just lids -> buildHudResolvedFrom objAng nearbyFresh lids
                    Nothing   -> buildHudResolved objAng nearbyFresh
              _ <- evaluate (length hudRes)
              tResolve <- getMonotonicTimeNSec
              -- Witness AFTER the resolve stage clock (one stderr line per 240 frames).
              sdbwHudAfter (wiFrameCount wi) sdbwSample mHudLids hudRes
              -- ── CULLSORT STAGE ───────────────────────────────────────────
              (gcNs0, gcCnt0) <- gcSnapshot
              tP0 <- getMonotonicTimeNSec
              -- What is LEFT of the pack: the plane derivation and the entVec
              -- allocation. The pass over `res` is GONE — that is the whole point,
              -- and packMs collapsing toward the plane derivation alone IS the
              -- measurement. Forced here so its cost cannot leak into engMs.
              planes <- mapM evaluate
                          (extractFrustumPlanes (wiCamEng wi) (wiFocus wi)
                                                (wiWinW wi) (wiWinH wi) (wiLensShift wi))
              -- Indexed by EMIT index (== resolvedCull index == what orderBuf and
              -- the lid-emit both carry). Only the VISIBLE slots are written; the
              -- unwritten ones are never read, because both readers enumerate the
              -- same visible index set. 'MV.unsafeNew' leaves boxed slots holding
              -- vector's uninitialised-element thunk, so a reader bug THROWS (and
              -- is caught by buildBundle's 'try') rather than reading garbage.
              entVec <- MV.unsafeNew nOut
              tP1 <- getMonotonicTimeNSec
              (nVis, capHit, lidAscOk) <-
                cullOrderState st nOut planes (wiCamEng wi) (wiMyAvLID wi)
                  orderBuf (if cullRelocLidIdxEnabled then lidBuf else nullPtr)
                  cullOrderMaxRows
              tE <- getMonotonicTimeNSec
              if capHit || nVis < 0 || nVis > nOut
                then pure (LiveBail ("cullbail:" ++ show nVis))
                else do
                  -- ── READBACK ───────────────────────────────────────────────
                  -- Head-first by DESCENDING k so the result list is k-ascending
                  -- == the engine's nearest-first order. Every index is bounds-
                  -- checked before it is used: a skewed DLL must yield a fallback,
                  -- never a heap read.
                  --
                  -- Each row is built with wc/wr BANGED, and `so` is NF via the
                  -- stage-1 raw collection force. So every Ent leaving here is NF
                  -- BY CONSTRUCTION — which is what licenses the elided force pass
                  -- below, on the same argument INC-3's cullreloc note makes, but
                  -- now without depending on A1a/A1b at all (there is no
                  -- 'resolveTransformsP2' row on this arm to depend on).
                  --
                  -- ══ INC-4: THIS IS THE INCREMENT ═══════════════════════════
                  -- What used to be here:
                  --
                  --   ox <- peekElemOff outBuf jj          -- Storable OutXform
                  --   let !mm = columnMajorToM44 (oxMM ox)
                  --       !e  = (so, mm, (wx,wy,wz), wr)
                  --
                  -- and BOTH of those lines allocate, per visible row, per frame:
                  --
                  --   * @peekElemOff@ runs @Storable OutXform@'s peek, whose mm
                  --     field is a @[Float]@ — @mapM (peekByteOff …) [0..15]@,
                  --     i.e. the enumeration, 16 cons cells and 16 BOXED Floats,
                  --     plus the OutXform record, to read a 64-byte span that is
                  --     already sitting contiguously in off-heap memory.
                  --   * 'columnMajorToM44' then un-transposes that list into five
                  --     more constructors (@V4@ of four @V4@s).
                  --
                  -- ~40 allocations × ~14 k visible ≈ the ~280 k allocations per
                  -- frame this increment exists to delete. The matrix itself is
                  -- NOT deleted and NOT recomputed — it stays exactly where the
                  -- engine wrote it, in @st.resolvedXform@, and the draw builder
                  -- now reads it there through the bundle's (state, gen) binding.
                  --
                  -- So the readback peeks the FOUR SCALARS the shipped row still
                  -- carries — lid, wc, wr — straight off the row at their pack(1)
                  -- byte offsets (scene_resolve.h: 0, 68/72/76, 80), and never
                  -- touches bytes 4..67 at all. No Storable instance, no list, no
                  -- M44. That is the whole of INC-4's Haskell hot-path change.
                  let goRead i acc
                        | i < 0     = pure (Just acc)
                        | otherwise = do
                            !j <- peekElemOff orderBuf i
                            let !jj = fromIntegral j :: Int
                            if jj < 0 || jj >= nOut
                              then pure Nothing
                              else do
                                let !rowP = castPtr outBuf `plusPtr` (jj * outXformSize)
                                          :: Ptr Word8
                                !lid <- peekByteOff rowP 0 :: IO Word32
                                case Map.lookup lid nearbyFresh of
                                  -- Defensive: every emitted row came FROM
                                  -- nearbyFresh, so this is unreachable. Bail
                                  -- rather than silently ship a shorter visible.
                                  Nothing -> pure Nothing
                                  Just so -> do
                                    !wx <- peekByteOff rowP 68 :: IO Float
                                    !wy <- peekByteOff rowP 72 :: IO Float
                                    !wz <- peekByteOff rowP 76 :: IO Float
                                    !wr <- peekByteOff rowP 80 :: IO Float
                                    let !e = (so, (wx, wy, wz), wr)
                                    MV.unsafeWrite entVec jj e
                                    goRead (i - 1) (e : acc)
                  -- ══ [ENTSLIM] — INC-4's OWN WITNESS ════════════════════════
                  --
                  -- The increment's claim is an ALLOCATION claim, so it is measured
                  -- with the allocation counter rather than inferred from a frame
                  -- time. Two brackets over the SAME rows on the SAME frame:
                  --
                  --   slimB = what the shipped readback allocates now.
                  --   negB  = what the DELETED readback allocated — the
                  --           @Storable OutXform@ peek (whose mm field is a
                  --           @[Float]@: an enumeration, 16 cons cells and 16
                  --           boxed Floats) plus 'columnMajorToM44' (five more
                  --           constructors) — re-run here and discarded.
                  --
                  -- WHY THE NEGATIVE ARM IS NOT OPTIONAL. 'Ent' lost its M44 as a
                  -- TYPE change, so there is no @=0@ lever that puts the matrix
                  -- back and no A/B leg that can price the deletion. Without this
                  -- bracket the ~280 k figure stays an arithmetic estimate from a
                  -- reading of GHC's Storable instance, which is exactly the class
                  -- of number this project keeps having to retract. With it, the
                  -- before and the after are measured in one process, one regime,
                  -- one object set, one frame.
                  --
                  -- COST: one frame in 240, after the shipped readback has already
                  -- produced the frame, so it cannot perturb what ships. It runs on
                  -- a DIFFERENT phase (17) from [RESOLVERELOC-LIVE] (3) and the
                  -- shadow, so the sample frames do not pile onto each other. The
                  -- result is forced and dropped; @negSink@ exists so GHC cannot
                  -- delete the work being measured.
                  !slimA0 <- if entSlimSample then getAllocationCounter else pure 0
                  mVis <- goRead (nVis - 1) []
                  !slimA1 <- if entSlimSample then getAllocationCounter else pure 0
                  case mVis of
                    Nothing -> pure (LiveBail "readback:order-index-or-rezip")
                    Just visible -> do
                      _ <- evaluate (length visible)
                      (!negB, !slimN) <-
                        if not entSlimSample
                          then pure (-1, -1)
                          else do
                            let goNeg i !acc
                                  | i < 0     = pure acc
                                  | otherwise = do
                                      !j <- peekElemOff orderBuf i
                                      let !jj = fromIntegral j :: Int
                                      if jj < 0 || jj >= nOut
                                        then pure acc
                                        else do
                                          -- THE DELETED WORK, verbatim. 'forceM44'
                                          -- rather than reading one element: the
                                          -- M44 is five constructors and demanding
                                          -- only @m0@ would let GHC build one of
                                          -- them, under-counting the very thing
                                          -- being priced. The @[Float]@ and its 16
                                          -- boxed Floats are allocated by the peek
                                          -- itself (the Storable instance's mapM
                                          -- runs in IO), so they are counted
                                          -- whatever is demanded downstream.
                                          ox <- peekElemOff outBuf jj
                                          let !mm = columnMajorToM44 (oxMM ox)
                                          forceM44 mm
                                          let V4 (V4 !m0 _ _ _) _ _ _ = mm
                                          goNeg (i - 1) (acc + m0)
                            !n0 <- getAllocationCounter
                            !negSink <- goNeg (nVis - 1) (0 :: Float)
                            !n1 <- getAllocationCounter
                            -- Consume the sink so the measured work is not dead.
                            _ <- evaluate (negSink + 0)
                            pure (n0 - n1, nVis)
                      tR <- getMonotonicTimeNSec
                      -- ── visIndex ─────────────────────────────────────────
                      -- INC-5's builder, verbatim in shape: the engine's
                      -- lid-ASCENDING (lid, rowIndex) emit feeds
                      -- 'fromDistinctAscList' (one bottom-up O(n) build), gated by
                      -- BOTH the engine's own ascent check and a post-build size
                      -- check, either failing ⇒ 'fromList' over `visible`, loud and
                      -- counted. 'rowIndex' here is an EMIT index, the same index
                      -- space orderBuf carries and entVec is keyed on.
                      -- DELIBERATELY UNBANGED (see cullSortRelocArm): a bang would
                      -- force the whole fallback build every frame.
                      let visIndexOld = IntMap.fromList
                            [ (fromIntegral (soLocalID so), e) | e@(so, _, _) <- visible ]
                          goLid i acc
                            | i < 0     = pure (Just acc)
                            | otherwise = do
                                !lid <- peekElemOff lidBuf (2 * i)
                                !j   <- peekElemOff lidBuf (2 * i + 1)
                                let !jj = fromIntegral j :: Int
                                if jj < 0 || jj >= nOut
                                  then pure Nothing
                                  else do !e <- MV.unsafeRead entVec jj
                                          goLid (i - 1) ((fromIntegral lid, e) : acc)
                      !visIndex <-
                        if not (cullRelocLidIdxEnabled && lidAscOk)
                          then pure visIndexOld
                          else do
                            mPairs <- goLid (nVis - 1) []
                            case mPairs of
                              Nothing -> do
                                !n <- atomicModifyIORef' lidFbRef (\c -> (c + 1, c + 1))
                                hPutStrLn stderr ("[RESOLVERELOC] WARN lid-index emit"
                                  ++ " carried an OUT-OF-RANGE row index (nOut="
                                  ++ show nOut ++ " nVis=" ++ show nVis ++ ") --"
                                  ++ " visIndex rebuilt from visible via fromList"
                                  ++ " (lidFbN=" ++ show n ++ ")")
                                pure visIndexOld
                              Just pairs -> do
                                let !ix = IntMap.fromDistinctAscList pairs
                                if IntMap.size ix == nVis
                                  then pure ix
                                  else do
                                    !n <- atomicModifyIORef' lidFbRef (\c -> (c + 1, c + 1))
                                    hPutStrLn stderr ("[RESOLVERELOC] WARN lid-index"
                                      ++ " size=" ++ show (IntMap.size ix) ++ " /= nVis="
                                      ++ show nVis ++ " (duplicate localId in the visible"
                                      ++ " set) -- visIndex rebuilt from visible via"
                                      ++ " fromList (lidFbN=" ++ show n ++ ")")
                                    pure visIndexOld
                      tI <- getMonotonicTimeNSec
                      -- The transform force pass is ELIDED, and on this arm the
                      -- argument is direct rather than inherited: every Ent was
                      -- constructed ~20 lines above with mm/wc/wr banged, from an
                      -- off-heap row, in this bracket. There is no lazily-resolved
                      -- row anywhere on this path to force. What is NOT elided is
                      -- 'forceVisIndexSpine' — the IntMap is genuinely new each
                      -- frame and '!visIndex' pins only its root, so the render
                      -- thread would otherwise meet an unforced spine.
                      forceVisIndexSpine visIndex
                      tF <- getMonotonicTimeNSec
                      (gcNs1, gcCnt1) <- gcSnapshot
                      gen <- c_scene_resolve_gen_ex st
                      pure (LiveOk ResolveLive
                        { rlVisible   = visible
                        , rlVisIndex  = visIndex
                        , rlNIn       = nIn
                        , rlNOut      = nOut
                        , rlNVis      = nVis
                        , rlHud       = hudRes
                        , rlTResolve  = tResolve
                        , rlTCullSort = tF
                        , rlGcNs      = gcNs1 - gcNs0
                        , rlGcN       = gcCnt1 - gcCnt0
                        , rlMarshalNs = tM1 - tM0
                        , rlIsectNs   = tMI - tM0
                        , rlMReuse    = mMode
                        , rlMPoked    = mPoked
                        , rlEngResNs  = tRes - tM1
                        , rlHudNs     = tResolve - tRes
                        , rlSplit     = RelocSplit (tP1 - tP0) (tE - tP1)
                                                   (tR - tE) (tI - tR) (tF - tI)
                        , rlGen       = gen
                        , rlSlimB     = if entSlimSample then slimA0 - slimA1 else -1
                        , rlSlimNegB  = negB
                        , rlSlimN     = slimN
                        , rlState     = st          -- INC-4: the ping-pong half this bundle owns
                        })

-- ---------------------------------------------------------------------------
-- lane-HPFEED SDBW-HUD (2026-11-26) — the HUD row SELECTION moves to the engine
-- ---------------------------------------------------------------------------
-- PIN classes. The engine pass + export: FREE (POD in, POD out, engine/scene_resolve.cpp).
-- Everything below: PIN_SOLE_FORCER(sdb-bundle), the worker's existing domain — it runs on the
-- SDB worker inside 'resolveRelocLiveArm' at the site of the code it replaces, over records the
-- stage-1 force already made NF. No new thread. 'rbHud' and its render-side readers are unchanged.

-- | OPENGIRL_SDBW_HUD (default-ON opt-out). =0: the a851 full scan drives, and the engine skips
-- its candidate pass (it reads the same variable).
{-# NOINLINE sdbwHudEnabled #-}
sdbwHudEnabled :: Bool
sdbwHudEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SDBW_HUD"
  pure $! case v of { Just "0" -> False; _ -> True }

-- The in-viewer leg oracle (OPENGIRL_SDBW_HUD_ORACLE / _NEG) and the HUD dump were DIAG
-- scaffolding for the PART B correctness legs (O/N on bd8a58afb, BoxName 2026-11-26: mism=0 26/26,
-- NEG tripped 12/12; dump replay 6/6). They are deleted, not left gated (Envy 11-26). The
-- standing check is the sdbw-hud-selftest exe (app/SdbwHudSelftest.hs), judged with the same
-- bit rule ('sdbwHudCompare', Viewer.SceneResolve).

-- | (bundles the candidate lane drove, bundles that fell back to the full scan while it was on).
{-# NOINLINE sdbwHudStatRef #-}
sdbwHudStatRef :: IORef (Int, Int)
sdbwHudStatRef = unsafePerformIO (newIORef (0, 0))

-- | Read the engine's candidate lids for the resolve that just ran into @st@. 'Nothing' = not
-- available, or more candidates than the buffer holds: the caller then runs the full scan.
sdbwHudCandidates :: Ptr () -> Ptr Word32 -> IO (Maybe [Word32])
sdbwHudCandidates st buf = do
  nW <- c_scene_resolve_hud_candidates_ex st buf (fromIntegral cullOrderMaxRows)
  let !n = fromIntegral nW :: Int
  if nW == 0xFFFFFFFF || n > cullOrderMaxRows
    then pure Nothing
    else Just <$> peekArray n buf

-- | The witness line (one per 240 frames, so "the lane is ON" is read, not assumed).
sdbwHudAfter :: Int -> Bool -> Maybe [Word32] -> [EntM] -> IO ()
sdbwHudAfter fc sample mLids hudRes = do
  (engN, fbN) <- atomicModifyIORef' sdbwHudStatRef $ \(e, f) ->
    let !e' = case mLids of { Just _ -> e + 1; Nothing -> e }
        !f' = case mLids of { Nothing | sdbwHudEnabled -> f + 1; _ -> f }
    in ((e', f'), (e', f'))
  when sample $ do
    hPutStrLn stderr ("[SDBW-HUD] f=" ++ show fc
      ++ " on=" ++ (if sdbwHudEnabled then "1" else "0")
      ++ " candN=" ++ maybe "-1" (show . length) mLids
      ++ " hudN=" ++ show (length hudRes)
      ++ " engN=" ++ show engN ++ " fbN=" ++ show fbN
      ++ (if sdbwHudEnabled && fbN > 0 then " HUD-FALLBACK" else ""))

-- | Force a lane's DECORATED sorted sublist transforms to NF (spine + wc/wr per
-- entry). Full-force variant (backstop / =0 fullForce). Disjoint per lane.
-- INC-4: there is no mm left to force — 'Ent' carries the world centre and the
-- radius the cull and the distance sort demand, and nothing else.
forceDecoratedTransforms :: [(Float, Ent)] -> IO ()
forceDecoratedTransforms []                        = pure ()
forceDecoratedTransforms ((_, (_so, wc, wr)):rest) = do
  forceVec3 wc
  _ <- evaluate wr
  forceDecoratedTransforms rest

-- | Delta-force variant: ptr-skip vs the previous bundle's index (CULLSORT-INCR ②
-- semantics, per lane). Returns this lane's forced count.
forceDecoratedTransformsDelta :: IntMap Ent -> [(Float, Ent)] -> IO Int
forceDecoratedTransformsDelta prevIdx = go 0
 where
  go !n [] = pure n
  go !n ((_, e@(so, wc, wr)):rest) =
    case IntMap.lookup (fromIntegral (soLocalID so)) prevIdx of
      Just pe | ptrEqEntry pe e -> go n rest
      _ -> do forceVec3 wc
              _ <- evaluate wr
              go (n + 1) rest

-- | ② Transform-NF walk with per-entry ptr-skip vs the previous bundle's index.
-- A tuple heap-identical to its previous-bundle counterpart was NF-forced by that
-- bundle's force pass (induction from the empty base case set at spawn/clear; the
-- mod-N 'fullForce' backstop bypasses the delta entirely). Returns the forced
-- count (settles to the per-frame churn: avatar subtrees + refresh closure).
forceResolvedTransformsDelta
  :: IntMap Ent
  -> [Ent] -> IO Int
forceResolvedTransformsDelta prevIdx = go 0
 where
  go !n [] = pure n
  go !n (e@(so, wc, wr):rest) =
    case IntMap.lookup (fromIntegral (soLocalID so)) prevIdx of
      Just pe | ptrEqEntry pe e -> go n rest        -- shared tuple ⇒ already NF
      _ -> do forceVec3 wc
              _ <- evaluate wr
              go (n + 1) rest

{-# INLINE ptrEqEntry #-}
ptrEqEntry :: Ent
           -> Ent -> Bool
ptrEqEntry a b = isTrue# (reallyUnsafePtrEquality# a b)

-- | Pointer equality (True ⇒ literally the same heap object ⇒ already deepseq'd by
-- the prior forceBundle; False ⇒ maybe changed ⇒ force, always safe). Never returns
-- True for two distinct objects, so a False-positive (unsafe skip) is impossible;
-- a False-negative (after a GC copy) only costs a redundant re-force. The @-xn@
-- non-moving old-gen keeps long-lived scene records address-stable ⇒ high hit rate.
{-# INLINE ptrEqSO #-}
ptrEqSO :: SceneObject -> SceneObject -> Bool
ptrEqSO a b = isTrue# (reallyUnsafePtrEquality# a b)

-- | THE collection force. Deep-forces (via 'forceSceneObject') the collections of
-- every objRaw record that is NEW or pointer-changed vs 'prevRaw'; skips ptr-identical
-- (already-NF) records. @fullForce@ forces all (base case / backstop). The @Map.toList@
-- traversal forces objRaw's spine; record WHNF is already established render-side
-- (the I1 dispatch @so \`seq\`@). Returns the count forced (for the timing crumb).
forceRawCollectionsIncr :: Bool
                        -> Map.Map Word32 SceneObject   -- ^ prevRaw
                        -> Map.Map Word32 SceneObject   -- ^ curRaw
                        -> IO Int
forceRawCollectionsIncr fullForce prevRaw curRaw = go 0 (Map.toList curRaw)
 where
  go !n [] = pure n
  go !n ((lid, so):rest)
    | fullForce = forceSceneObject so >> go (n + 1) rest
    | otherwise = case Map.lookup lid prevRaw of
        Just prevSo | ptrEqSO so prevSo -> go n rest                 -- shared ⇒ already NF
        _                               -> forceSceneObject so >> go (n + 1) rest

forceRawCollectionsLids
  :: Set.Set Word32
  -> Map.Map Word32 SceneObject
  -> IO Int
forceRawCollectionsLids lids curRaw = go 0 (Set.toList lids)
 where
  go !n [] = pure n
  go !n (lid:rest) = case Map.lookup lid curRaw of
    Nothing -> go n rest
    Just so -> forceSceneObject so >> go (n + 1) rest

runRawForceStage
  :: WorkItem
  -> Bool
  -> Map.Map Word32 SceneObject
  -> Map.Map Word32 SceneObject
  -> IO Int
runRawForceStage wi fullForce prevRaw curRaw
  | not freshLidsBehaviorEnabled =
      forceRawCollectionsIncr fullForce prevRaw curRaw
  | fullForce = forceRawCollectionsIncr True prevRaw curRaw
  | otherwise = case wiForceFresh wi of
      Nothing        -> forceRawCollectionsIncr True prevRaw curRaw
      Just freshLids -> forceRawCollectionsLids freshLids curRaw

-- | Force a SceneObject map's SPINE + each value to WHNF (NOT the collections —
-- those are the incremental force's job / shared with objRaw). @Map.foldl'@ walks the
-- whole tree; @Map.Strict.map@ already made objAng's values WHNF, the @seq@ re-affirms.
{-# INLINE forceObjMapSpineWHNF #-}
forceObjMapSpineWHNF :: Map.Map Word32 SceneObject -> IO ()
forceObjMapSpineWHNF m = () <$ evaluate (Map.foldl' (\_ so -> so `seq` ()) () m)

-- | Force the resolve OUTPUTS (Vec3 / radius) + the list spine, WITHOUT
-- re-walking the SceneObject collections (NF via the incremental raw force).
-- INC-4: the M44 leg of this walk is gone with the field.
forceResolvedTransforms :: [Ent] -> IO ()
forceResolvedTransforms []                       = pure ()
forceResolvedTransforms ((_so, wc, wr):rest) = do
  forceVec3 wc
  _ <- evaluate wr
  forceResolvedTransforms rest

-- | The 'EntM' sibling — the HUD list only.
--
-- INC-4 narrowed 'Ent', but 'rbHud' KEPT its matrix ('EntM'), so the HUD still
-- needs the M44 leg of the force: 'HudRender' pokes @dcModelMatrix = mm@ straight
-- out of these rows on the render thread, and an unforced matrix there is exactly
-- the cross-thread thunk the force pass exists to prevent. The HUD is tens of
-- rows, not ~14 k, which is why it was never the allocation problem and why
-- leaving it in Haskell costs nothing.
forceResolvedTransformsM :: [EntM] -> IO ()
forceResolvedTransformsM []                        = pure ()
forceResolvedTransformsM ((_so, mm, wc, wr):rest) = do
  forceM44 mm
  forceVec3 wc
  _ <- evaluate wr
  forceResolvedTransformsM rest

-- | Force the visIndex SPINE only (IntMap.size is O(n) ⇒ walks the tree); its
-- values are the SAME tuples as rbVisible (forced by 'forceResolvedTransforms').
{-# INLINE forceVisIndexSpine #-}
forceVisIndexSpine :: IntMap Ent -> IO ()
forceVisIndexSpine m = () <$ evaluate (IntMap.size m)

-- | Force the readyGroups SPINE + per-group scalars/sub-spines, WITHOUT re-walking
-- rgpRoot / part SceneObjects (NF via the incremental raw force).
forceReadyGroupsLean :: Map.Map Word32 ReadyGroupPre -> IO ()
forceReadyGroupsLean m = do
  _ <- evaluate (Map.foldl' (\_ g -> g `seq` ()) () m)   -- spine + WHNF per group
  mapM_ leanGroup (Map.elems m)
 where
  leanGroup (ReadyGroupPre _root parts lids sig cnt) = do
    goParts parts
    _ <- evaluate (IntSet.size lids)
    _ <- evaluate sig
    _ <- evaluate cnt
    pure ()
  goParts []            = pure ()
  goParts ((_so, mid):rs) = mid `seq` goParts rs

-- | Lean residual force for the incremental path: rbHud transforms + spine (its
-- SceneObjects are objAng records, NF via the raw force) + the strict scalars. All
-- other bundle structures were already forced by the per-stage lean passes.
forceBundleLean :: ResolvedBundle -> IO ()
forceBundleLean b = do
  forceCollectJournal b
  forceResolvedTransformsM (rbHud b)
  _ <- evaluate (rbPrimCount b)
  _ <- evaluate (rbCulled b)
  _ <- evaluate (rbFrameStamp b)
  pure ()

-- | Deepseq the whole bundle to NF: both object maps, the nearby map, and both
-- resolved tuple lists (each tuple's SceneObject collections + M44 + Vec3 + radius).
-- Carried records are already values → these traversals are pointer-walks (cheap);
-- only new/changed records actually compute their collection thunks.
forceBundle :: ResolvedBundle -> IO ()
forceBundle b = do
  forceCollectJournal b
  forceObjMap (rbObjectsRaw b)
  forceObjMap (rbObjectsAngVel b)
  forceObjMap (rbNearbyAll b)
  forceResolvedList (rbVisible b)
  forceVisibleIndex (rbVisibleIndex b)
  forceResolvedListM (rbHud b)
  _ <- evaluate (rbPrimCount b)
  _ <- evaluate (rbCulled b)
  _ <- evaluate (rbFrameStamp b)                 -- Inc-0 strict scalar
  forceReadyGroups (rbReadyGroups b)
  forceSpinners (rbSpinners b)                    -- Rung 3a: re-force in the full path (idempotent; the in-stage force already ran)
  case rbPalPre b of                             -- Inc-1: NF the palPrep products
    Nothing -> pure ()
    Just pp -> forcePalPre pp
  pure ()

-- | Event sets cross the worker/render boundary with the bundle, so force their
-- spines on the worker just like every other published collection.
forceCollectJournal :: ResolvedBundle -> IO ()
forceCollectJournal b = do
  case rbCollectDirty b of
    Nothing -> pure ()
    Just s  -> () <$ evaluate (Set.size s)
  _ <- evaluate (Set.size (rbCollectArrived b))
  pure ()

-- | Force the Rung 3a spinner list to NF: list spine + WHNF per element. The
-- SceneObjects are objAng records already deep-forced by the raw/objMap force
-- (buildBundle stage 1), so this is a cheap pointer-walk that guarantees same-depth
-- NF (same discipline as 'forcePalPre'/'forceReadyGroupsLean'). At settle the
-- spinner set is tiny (only objects with an angVel ancestor), so this is near-free.
forceSpinners :: [SceneObject] -> IO ()
forceSpinners []         = pure ()
forceSpinners (so:rest)  = so `seq` forceSpinners rest

-- | Force the Inc-1 PalPre products to NF. The SceneObjects inside ppPairsRev /
-- ppInsRev are the SAME records 'forceObjMap'/'forceResolvedList' NF above, so
-- these are cheap WHNF pointer-walks that guarantee same-depth NF; only the new
-- allocations (list spines, Set spines, the Float center components, ppGen)
-- actually compute. SLIM-HANDOFF (2026-07-11 #2): 'ppInsRev' is near-EMPTY at
-- settle (only worker-cache misses), so its spine walk is near-free — the whole
-- point of dropping the full 'ppParentMap' walk that scaled O(visible) EVERY
-- bundle. Keeps the worker the SOLE forcer (I3). Also called inside the per-fold
-- 'try' in 'buildBundle' so a fold exception is caught (product => Nothing).
forcePalPre :: PalPre -> IO ()
forcePalPre pp = forcePalPreFold pp >> forcePalPreRest pp

-- | PALREHOME-TAB (2026-09-04): the palPre pairs as a POD table in VISIBLE order.
-- 6 Word64 per entry: [lid | avLid<<32, avHi, avLo, meshHi, meshLo, hasMesh(0/1)].
-- The input is the CONS (reverse-visible) list, so the table is filled from its
-- last slot downwards — no 'reverse', no intermediate list. Every value is a
-- bijective projection of what the render-side walk read off the boxed records
-- (soLocalID / soFullID via the big-endian 'uuidW64' / soMeshID), so a walk over
-- this table makes the SAME per-entry decisions in the SAME order. Pinned,
-- GC-managed (mallocForeignPtrArray); the render thread only peeks after the
-- bundle handoff. Called on the SDB worker after 'forcePalPre' (records are NF).
buildPairTab :: [(SceneObject, SceneObject)] -> IO (Int, ForeignPtr Word64)
buildPairTab pairsRev = do
  let !n = length pairsRev
  fp <- mallocForeignPtrArray (max 1 (6 * n))
  withForeignPtr fp $ \p -> do
    let go !_ [] = pure ()
        go !i ((so', pav) : rest) = do
          let !lid   = fromIntegral (soLocalID so') :: Word64
              !avLid = fromIntegral (soLocalID pav) :: Word64
              (!avHi, !avLo) = uuidW64 (soFullID pav)
              (!mHi, !mLo, !has) = case soMeshID so' of
                Just m  -> let (h, l) = uuidW64 m in (h, l, 1 :: Word64)
                Nothing -> (0, 0, 0)
              !base = 6 * i
          pokeElemOff p base       (lid .|. (avLid `shiftL` 32))
          pokeElemOff p (base + 1) avHi
          pokeElemOff p (base + 2) avLo
          pokeElemOff p (base + 3) mHi
          pokeElemOff p (base + 4) mLo
          pokeElemOff p (base + 5) has
          go (i - 1) rest
    go (n - 1) pairsRev
  pure (n, fp)

-- | Big-endian (hi, lo) of the 16 UUID bytes — the same fold as
-- 'Viewer.Skinning.AnimBlob.uuidToWord64Pair' (kept local: this module must not
-- import the skinning layer). The render-side [PALREHOME-TAB] oracle recomputes
-- through the AnimBlob copy, so the two implementations check each other.
{-# INLINE uuidW64 #-}
uuidW64 :: LLUUID -> (Word64, Word64)
uuidW64 u =
  let bs = uuidBytes u
      be !off = foldl' (\ !acc i -> (acc `shiftL` 8) .|. fromIntegral (BSU.unsafeIndex bs (off + i)))
                       (0 :: Word64) [0 .. 7]
  in (be 0, be 8)

-- | L2-R4: the half of 'forcePalPre' that DEMANDS THE LAZY FOLD.
--
-- `palPreVal`'s five accumulators are produced by ONE lazy traversal
-- ('goPalEng' / 'palPreStep'), so whichever force touches an accumulator first
-- pays for the entire traversal. That is `goPairs`: walking the pairs spine
-- demands `ppPairsRev0`, which demands the whole fold, which produces `ppU0`,
-- `ppP0`, `ppAvRowsRev0` and `ppInsRev0` as a side effect of the same walk.
--
-- SO THE SPLIT MEANS WHAT IT SAYS AND NOT MORE: `palFoldMs` is
-- "the fold + the pairs spine walk", NOT "the pairs spine walk". `palNfMs` is
-- the deep-force walk over structure that is ALREADY COMPUTED by the time it
-- runs. Sub-bracketing the four later forces individually would attribute ~0 to
-- each and read as "the fold is free", which is the shape of instrument error
-- this rung exists to stop repeating.
forcePalPreFold :: PalPre -> IO ()
forcePalPreFold (PalPre pairs _ _ _ _ _ _ _) = goPairs pairs
 where
  goPairs []            = pure ()
  goPairs ((a, b):rs)   = a `seq` b `seq` goPairs rs

-- | The remainder of 'forcePalPre': NF walks over structure the fold has already
-- built. Split out only so 'palPreJob' can time it against 'forcePalPreFold';
-- 'forcePalPre' is still literally their composition, so every other caller is
-- byte-identical to before this split.
forcePalPreRest :: PalPre -> IO ()
forcePalPreRest (PalPre _ uSet pSet avRows insRev gen roots _) = do
  _ <- evaluate (Set.size uSet)            -- spine to WHNF (elements strict on insert)
  _ <- evaluate (Set.size pSet)
  goRows avRows
  goIns insRev                             -- SLIM-HANDOFF: misses-only spine + tuple WHNF (near-empty at settle)
  _ <- evaluate gen
  _ <- evaluate (Set.size roots)           -- PALROOTS: the ~50-root set (Set.empty when gated off) — worker stays the sole forcer
  pure ()
 where
  goRows []             = pure ()
  goRows ((u, (x, y, z)):rs) = u `seq` x `seq` y `seq` z `seq` goRows rs
  goIns []              = pure ()
  goIns ((lid, m):rs)   = do _ <- evaluate lid; forceMaybeSO m; goIns rs
  forceMaybeSO Nothing   = pure ()
  forceMaybeSO (Just so) = so `seq` pure ()

-- | Force the S3 Phase-A grouping to NF. rgpRoot / the parts' SceneObjects are the
-- SAME records already forced by 'forceObjMap'/'forceResolvedList' above, so these
-- forceSceneObject calls are cheap pointer-walks that guarantee same-depth NF; the
-- new allocations (Map spine, per-group record, part-list spine, IntSet, sig, count)
-- are the only things that actually compute. Keeps the worker the SOLE forcer (I3).
forceReadyGroups :: Map.Map Word32 ReadyGroupPre -> IO ()
forceReadyGroups m = do
  _ <- evaluate (Map.size m)               -- forces the Map spine to WHNF
  mapM_ forceReadyGroupPre (Map.elems m)

{-# INLINE forceReadyGroupPre #-}
forceReadyGroupPre :: ReadyGroupPre -> IO ()
forceReadyGroupPre (ReadyGroupPre root parts lids sig cnt) = do
  forceSceneObject root
  goParts parts
  _ <- evaluate (IntSet.size lids)         -- forces the IntSet spine
  _ <- evaluate sig
  _ <- evaluate cnt
  pure ()
 where
  goParts []             = pure ()
  goParts ((so, mid):rs) = do forceSceneObject so; mid `seq` goParts rs

{-# INLINE forceObjMap #-}
forceObjMap :: Map.Map Word32 SceneObject -> IO ()
forceObjMap = mapM_ forceSceneObject . Map.elems

forceResolvedList :: [Ent] -> IO ()
forceResolvedList []                     = pure ()
forceResolvedList ((so, wc, wr):rest) = do
  forceSceneObject so
  forceVec3 wc
  _ <- evaluate wr
  forceResolvedList rest

-- | The 'EntM' sibling of 'forceResolvedList' — the HUD list only. See
-- 'forceResolvedTransformsM' for why the HUD keeps (and must force) its matrix.
forceResolvedListM :: [EntM] -> IO ()
forceResolvedListM []                      = pure ()
forceResolvedListM ((so, mm, wc, wr):rest) = do
  forceSceneObject so
  forceM44 mm
  forceVec3 wc
  _ <- evaluate wr
  forceResolvedListM rest

-- | Force the rbVisibleIndex to the same depth as rbVisible. IntMap.size walks
-- the whole tree ⇒ spine forced to WHNF; the values are the SAME tuples already
-- forced by 'forceResolvedList (rbVisible b)', so forceResolvedList over the
-- elems is a cheap pointer-walk that guarantees same-depth NF.
{-# INLINE forceVisibleIndex #-}
forceVisibleIndex :: IntMap Ent -> IO ()
forceVisibleIndex m = do
  _ <- evaluate (IntMap.size m)        -- forces the whole IntMap spine to WHNF
  forceResolvedList (IntMap.elems m)   -- values shared with rbVisible => cheap

-- | Force ALL of a SceneObject to NF. WHNF ('so `seq`') forces every strict
-- scalar field AND soVolume (a strict field whose VolumeParams is all-strict ⇒
-- WHNF == NF). The six genuinely-deep collection fields are walked explicitly.
{-# INLINE forceSceneObject #-}
forceSceneObject :: SceneObject -> IO ()
forceSceneObject !so = do
  forceUUIDList (soTextureIDs so)
  forceTEList   (soFaceData so)
  forceUUIDMap  (soRenderMaterials so)
  forceUUIDMap  (soGLTFOverrides so)
  forceMaybeU   (soMeshID so)
  forceMaybeU   (soSculptID so)
  forceMaybeU   (soSoundUUID so)

-- An LLUUID wraps a strict ByteString ⇒ WHNF == NF; 'seq' suffices.
{-# INLINE forceUUIDList #-}
forceUUIDList :: [LLUUID] -> IO ()
forceUUIDList []     = pure ()
forceUUIDList (u:us) = u `seq` forceUUIDList us

-- LLTextureEntry is an all-strict record ⇒ WHNF == NF; 'seq' suffices per element.
{-# INLINE forceTEList #-}
forceTEList :: [LLTextureEntry] -> IO ()
forceTEList []     = pure ()
forceTEList (t:ts) = t `seq` forceTEList ts

{-# INLINE forceUUIDMap #-}
forceUUIDMap :: Map.Map k LLUUID -> IO ()
forceUUIDMap = go . Map.elems
  where go []     = pure ()
        go (v:vs) = v `seq` go vs

{-# INLINE forceMaybeU #-}
forceMaybeU :: Maybe LLUUID -> IO ()
forceMaybeU Nothing  = pure ()
forceMaybeU (Just u) = u `seq` pure ()

-- | Force a row-major 'M44 Float' to NF (all 16 strict floats). Mirrors
-- 'SkinWorkerPool.forceM44'.
{-# INLINE forceM44 #-}
forceM44 :: M44 Float -> IO ()
forceM44 (V4 (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)
             (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)) = pure ()

-- | Force a 'Vec3' (lazy 3-tuple of Float) to NF.
{-# INLINE forceVec3 #-}
forceVec3 :: Vec3 -> IO ()
forceVec3 (a, b, c) = a `seq` b `seq` c `seq` pure ()

-- ===========================================================================
-- RESOLVE RELOCATION INC-3 — THE SHADOW SAMPLE, ROLES SWAPPED
-- ===========================================================================
--
-- WHAT CHANGED FROM INC-2, IN ONE SENTENCE: the arms traded places. INC-2 shipped
-- the Haskell resolve and ran the engine in shadow to price `E`. INC-3 SHIPS THE
-- ENGINE and runs the HASKELL resolve in shadow, so the oracle that decided the
-- cutover keeps guarding it in production instead of being deleted at the moment
-- it starts mattering.
--
-- WHAT IT DOES. On one frame in 240, AFTER the engine arm's `visible` has already
-- been produced and shipped, recompute the whole Haskell front half —
-- 'resolveTransformsP2' then 'mkCullCtx'/'cullChunk'/'bucketSortByDist' — compare
-- the two ordered visible sequences, and THROW THE HASKELL ONE AWAY.
--
-- ── WHY THE HASKELL SIDE IS FULL-REBUILT, AND WHY THAT IS NOT A CHEAT ──────
--
-- 'resolveTransformsP2' is INCREMENTAL: it carries 'rp2Static' across frames and
-- keys its refresh off 'wiTerseMoved' + the struct generation. Under INC-3 it does
-- not run on 239 frames out of 240 — so an INCREMENTAL call on the sample frame
-- would apply ONE frame of terse moves to a cache 240 frames stale and produce a
-- WRONG reference. Every sample would report drift that is an artifact of the
-- sampling, and the oracle would be worse than none.
--
-- So the shadow RESETS 'rwP2State' to 'initResolveP2State' first. Its sentinel
-- @rp2StructKey = maxBound@ can never match a real struct gen, so the call takes
-- the 'fullRebuild' branch, which is SELF-CONTAINED: it reads only @objAng@ and
-- @nearbyAll@, both of which are this frame's. The full and incremental branches
-- are byte-identical by construction and that identity is already independently
-- asserted in-tree by [NEARBYFP-ORACLE] — this increment leans on that proof, it
-- does not assume it.
--
-- COST: one full Haskell resolve + cull + sort per 240 frames, i.e. the stage this
-- increment DELETES, paid once per ~4 s. That is the INC-2 shadow's cost profile
-- exactly, and it is billed to bsReadyUs (this call site is after tCullSort), so
-- it can never flatter the stage under measurement.
--
-- ── THE COMPARATOR IS UNCHANGED, DELIBERATELY ─────────────────────────────
--
-- 'shadowCompare' / 'shadowRowVerdict' / 'shadowValDrifts' / 'shadowDeltaSplit'
-- are called verbatim, including the three-verdict bit-exact-then-IEEE tier the
-- INC-2 comparator fix landed. Only the ARGUMENT ORDER changes, and the line says
-- so in @roles=@ rather than leaving a reader to infer it. The comparator's
-- forgiveness rule is symmetric in its two arguments (set diff both ways, tie test
-- both ways), so the swap needs no re-derivation.
--
-- ── THE PRE-DECLARED DIVERGENCE SURVIVES THE SWAP ─────────────────────────
--
-- @res@ is @Map.elems rp2Static ++ avatarDyn@ — NOT lid-ascending; the engine
-- emits in @Map.elems nearbyFresh@ order, which is. Both sorts break ties on input
-- position, so THAT INPUT STILL DIFFERS and two rows at bit-equal @distSq@ may
-- legitimately swap. tieN sizes it; design 3(e) says that if @tieN == 0@ across the
-- legs, the tie case is UNREACHED and the sequence claim rests on argument rather
-- than measurement — which must be stated, not quietly enjoyed.
--
-- ── WHAT THIS SUBSUMES ────────────────────────────────────────────────────
-- [CULLSORT-MT-ORACLE] cannot run on the live arm: its reference is
-- @cullChunk@ over @res@, and @res@ does not exist on a live frame. This sample IS
-- that comparison — same reference construction, same full-sequence compare — plus
-- the 20 transform floats per row, which MT-ORACLE never checked. It is strictly
-- stronger, on a different phase, and the [RESOLVERELOC-LIVE] line names it.
--
-- ── THE ANALYZER OBLIGATION ───────────────────────────────────────────────
-- Every sample emits a line, INCLUDING a skip. sampN counts non-SKIP samples. A
-- LEG WITH sampN == 0 HAS MEASURED NOTHING and every field on every one of its
-- lines is a -1 placeholder. Do not read a run without checking it first.
resolveShadowSampleLive
  :: IORef ResolveP2State          -- ^ rwP2State (RESET here — see the header)
  -> IORef (Int, Int)              -- ^ rwShadowStats (non-SKIP, SKIP)
  -> WorkItem
  -> Map.Map Word32 SceneObject    -- ^ objAng (angVel-applied; the resolve input)
  -> Map.Map Word32 SceneObject    -- ^ objRaw (VDRIFT classification source)
  -> Map.Map Word32 SceneObject    -- ^ prevRaw (previous bundle's objRaw; newRow/newAv)
  -> Ptr Word32 -> Int             -- ^ INC-1 claimed slot: lids, n (jsPair + VDRIFT)
  -> Word32                        -- ^ jsTok (the claimed slot token)
  -> Ptr Float                     -- ^ jsMats (nullPtr => no claim held)
  -> Ptr ()                        -- ^ rwCullState — the LIVE state, for [EXCHK]
  -> Ptr OutXform                  -- ^ rwResolveOutBuf — [EXCHK] scratch (see below)
  -> ResolveLive                   -- ^ what the ENGINE shipped this frame (the REFERENCE)
  -> IO ()
resolveShadowSampleLive p2Ref statsRef wi objAng objRaw prevRaw jsLids jsN jsTok
                        jsMats liveSt outBuf rl = do
  let !fno = wiFrameCount wi
      (!cSx, !cSy, !cSz) = wiCamEng wi
      -- distSq from the CARRIED wc, the same expression on both sides, so the tie
      -- test compares like with like and never a re-derivation against a
      -- differently-rounded camera.
      d2 (wx, wy, wz) = let dx = wx - cSx; dy = wy - cSy; dz = wz - cSz
                        in dx*dx + dy*dy + dz*dz :: Float
      !cam = (cSx, cSy, cSz)
      -- The joint-pairing gate, unchanged from INC-2 and for the identical reason,
      -- with the arms swapped: the ENGINE arm consumed the CLAIMED ring slot; the
      -- HASKELL shadow will consume @wiJointLookup wi@, the boxed snapshot for this
      -- frame. Under INC-1's intent pacing those are the same value only when this
      -- frame actually published. When they are not, the two arms resolved
      -- attachments against joint mats one build apart, and any resulting drift is
      -- an AGE difference, not a defect.
      jsp        = wiJointSnapPub wi
      !claimedIx = if jsTok == jointSnapTokNone then (-1) :: Int else fromIntegral jsTok
      !jsPair    = if jsMats /= nullPtr && claimedIx >= 0
                      && claimedIx == jspSlot jsp && jspIntent jsp == 1
                     then 1 :: Int else 0
  -- ══ INC-4: WHERE THE REFERENCE MATRIX COMES FROM NOW ════════════════════════
  --
  -- Under INC-3 this line was one comprehension: the shipped 'Ent' carried its own
  -- M44, so the reference row was assembled for free out of a list the frame had
  -- already paid for. INC-4 deleted that matrix from the shipped row — so the
  -- oracle reads it from the place the frame's matrix ACTUALLY lives, which is the
  -- whole claim under test: @st.resolvedXform@, in the ping-pong half this bundle
  -- owns, through @scene_resolve_lookup_xform_ex@.
  --
  -- That makes this the design's INC-4 oracle rather than a survivor of INC-3's:
  -- the ENGINE-RESIDENT matrix is compared, at EPS=0, against a full Haskell
  -- 'buildObjectDrawAnimated' recompute (the shadow's 'resolveTransformsP2' arm
  -- below), on a mod-240 sample of the visible lids. It is also, incidentally, the
  -- proof that the read-through the draw builder does 14 k times a frame returns
  -- the row the resolve wrote — the same lookup body, the same state.
  --
  -- ONE 64-byte scratch buffer for the whole sample; @wc@\/@wr@ are NOT re-read
  -- (they come from the shipped row, so the comparator keeps comparing what
  -- SHIPPED and not a re-derivation). A lookup MISS is impossible by construction
  -- — every visible row was emitted by the resolve into this very state — so it is
  -- counted rather than defended against, and 'xfMissN' appears on the line. A
  -- nonzero value there means the ping-pong handed the oracle a state whose rows
  -- had already been overwritten, which is the cross-state read INC-4 reverts on.
  (!refRows, !xfMissN) <- allocaBytes 64 $ \mmP -> do
    let goRef []                acc !miss = pure (reverse acc, miss)
        goRef ((so, wc, wr):rs) acc !miss = do
          got <- c_scene_resolve_lookup_xform_ex liveSt (soLocalID so) mmP nullPtr nullPtr
          if got == 1
            then do
              fs <- peekArray 16 mmP
              let !mm = columnMajorToM44 fs
                  !r  = (soLocalID so, d2 wc, mm, wc, wr)
              goRef rs (r : acc) miss
            else do
              -- Identity, so the row still COMPARES (and drifts loudly) instead of
              -- being dropped and shrinking the reference sequence under the
              -- comparator's feet — a silently shorter reference would read as a
              -- Haskell-side miss, which is the opposite diagnosis.
              let !r = (soLocalID so, d2 wc, columnMajorToM44 [], wc, wr)
              goRef rs (r : acc) (miss + 1)
    goRef (rlVisible rl) [] (0 :: Int)
  let !nRefVis = length refRows
      -- One emitter for every exit, so a SKIP is a countable LINE and not an
      -- absence. The design's named fields come first, in the design's order;
      -- extensions are appended, never interleaved.
      emit :: Int -> Int -> Double -> Double -> Int -> Int -> Int -> Int -> Int
           -> Int -> Int -> Maybe String -> IO ()
      emit nIn nOut hsResMs hsCullMs nVis dr tie mis val nan bitOnly mSkip = do
        (a0, s0) <- readIORef statsRef
        let !isSkip = maybe False (const True) mSkip
            !a1 = if isSkip then a0 else a0 + 1
            !s1 = if isSkip then s0 + 1 else s0
        writeIORef statsRef (a1, s1)
        hPutStrLn stderr ("[RESOLVERELOC-SHADOW] f=" ++ show fno
          -- ROLES, first and explicit. INC-2's line had the opposite assignment
          -- with the same field names; a log corpus that spans the cutover must
          -- never be readable as one continuous series by accident.
          ++ " roles=ref:engine-live/shd:haskell"
          ++ " nIn=" ++ show nIn
          ++ " nOut=" ++ show nOut
          -- The SHADOW's own timings. Named for what they are rather than reusing
          -- INC-2's marshalMs/engMs/readMs, which measured the ENGINE arm and now
          -- live on [RESOLVERELOC-LIVE] where that arm is.
          ++ " hsResolveMs=" ++ show hsResMs
          ++ " hsCullMs=" ++ show hsCullMs
          ++ " nVis=" ++ show nVis
          ++ " driftN=" ++ show dr
          ++ " tieN=" ++ show tie
          ++ " missN=" ++ show mis
          ++ " nVisEng=" ++ show nRefVis  -- the shipped engine arm's visible count
          ++ " valN=" ++ show val         -- lids agree, the 20 floats do not
          ++ " nanN=" ++ show nan         -- non-finite distSq. driftN>0 && nanN>0 is
                                          -- EXPECTED-DIVERGENT (GHC's compare on NaN
                                          -- is not a strict weak order), not a defect.
          -- bits differ, VALUES do not (NaN payload / +-0). Reported, never folded
          -- into "equal": this class was 94 rows on the 07-30 club leg and the
          -- moment it stops being printed it stops being watched.
          ++ " bitOnlyN=" ++ show bitOnly
          ++ " gen=" ++ show (rlGen rl)   -- the live state's resolveGen: proof the
                                          -- ENGINE resolve ran for this frame
          -- INC-4: visible rows whose ENGINE-RESIDENT transform was not in the
          -- state that shipped them. Unreachable by construction (the resolve
          -- emitted every one of them into this state), so any nonzero value is
          -- the cross-state read the ping-pong exists to prevent -- REVERT, not a
          -- tolerance. Those rows compare against identity and will also drift.
          ++ " xfMissN=" ++ show xfMissN
          ++ (if xfMissN > 0 then " XFORM-MISS" else "")
          ++ " jsPair=" ++ show jsPair    -- 1 => driftN/valN are admissible
          ++ " sampN=" ++ show a1 ++ " skipN=" ++ show s1
          -- Nonzero drift is a FAILING oracle, not a field. Tag it so a log skim
          -- cannot read past it (ASCII only -- a non-ASCII byte on a cp1252
          -- console throws out of the worker).
          ++ (if dr  > 0 then " SHADOW-DRIFT" else "")
          ++ (if val > 0 then " SHADOW-VALUE-DRIFT" else "")
          ++ (if mis > 0 then " SHADOW-MISS" else "")
          ++ maybe "" (" SKIP=" ++) mSkip
          ++ (if resolveShadowNegCtlEnabled then " NEGCTL" else ""))
      -- Every placeholder field is -1, never 0: a skipped sample must not be
      -- skim-readable as a clean one.
      emitSkip why = emit 0 0 0 0 0 (-1) (-1) (-1) (-1) (-1) (-1) (Just why)
  -- [JLKILL] the shadow's Haskell arm consumes @wiJointLookup@, so the render
  -- thread's predicate names THIS PHASE explicitly ('jointLookupNeededOnFrame' →
  -- @mod 240 == resolveShadowPhase@) and the two frame numbers are the same
  -- integer. Unreachable, therefore, and checked anyway: if the phases are ever
  -- edited apart, the shadow must SKIP rather than resolve every attachment at rest
  -- pose and report the resulting whole-pose delta as engine drift. That failure
  -- would look exactly like the increment breaking.
  if not (wiJointLookupOk wi)
    then emitSkip "nojointlookup JLKILL-PHASE-MISMATCH"
    else if nRefVis == 0
    then emitSkip "emptyvis"
    else do
      -- ── THE HASKELL ARM, FULL-REBUILT (see the header) ──────────────────
      tH0 <- getMonotonicTimeNSec
      writeIORef p2Ref initResolveP2State
      (res, _hud) <- resolveTransformsP2 p2Ref (wiCurGen wi) (wiStructGen wi)
                       (fromIntegral (wiFrameCount wi)) (wiTerseMoved wi)
                       (wiJointLookup wi) (wiNearbyAll wi) objAng
      !nRes <- evaluate (length res)
      tH1 <- getMonotonicTimeNSec
      -- INC-4: the cull and the sort now speak 'Ent', so the Haskell arm is
      -- narrowed to 'Ent' for that pass and its MATRICES are kept to one side in a
      -- lid-keyed map, then rejoined for the comparator rows. Two consequences
      -- worth being explicit about, because both were checked rather than assumed:
      --  * the cull and the sort never read the matrix (the frustum test is
      --    wc/wr, the sort key is wc), so narrowing cannot change WHICH rows
      --    survive or in WHAT ORDER -- this is the same list, byte for byte.
      --  * the mm the comparator sees is still 'resolveTransformsP2''s own output,
      --    i.e. a genuine 'buildObjectDrawAnimated' recompute, which is exactly
      --    what design 4 specifies the engine-resident matrix be compared against.
      --    The join is by localId, and 'resolveTransformsP2' emits one row per
      --    object, so it is total on the culled set.
      let !resSlim = [ (so, wc, wr) | (so, _mm, wc, wr) <- res ]
          !hsMM    = Map.fromList [ (soLocalID so, mm) | (so, mm, _wc, _wr) <- res ]
      -- The SAME reference construction [CULLSORT-MT-ORACLE] used: the BOXED
      -- 'mkCullCtx' (not the slim-sourced production ctx) so the compare stays
      -- cross-source, then 'cullChunk' + 'bucketSortByDist'.
      let !refCtx  = mkCullCtx (wiCamEng wi) (wiFocus wi) (wiWinW wi) (wiWinH wi)
                       (wiLensShift wi) (wiMyAvLID wi) resSlim
          !hsVis0  = cullChunk refCtx resSlim
          !hsSorted = bucketSortByDist cam hsVis0
      !nHsVis <- evaluate (length hsSorted)
      tH2 <- getMonotonicTimeNSec
      let shdRows0 = [ (soLocalID so, d2 wc, Map.findWithDefault (columnMajorToM44 []) (soLocalID so) hsMM, wc, wr)
                     | (so, wc, wr) <- hsSorted ]
          -- NEGCTL: replace the FIRST shadow lid with a sentinel that cannot be in
          -- the reference set. Chosen over "swap the first two" precisely BECAUSE
          -- the comparator is tie-gated: a swap of two rows at bit-equal distSq
          -- would be FORGIVEN as a tie and the NEGCTL would pass vacuously on
          -- exactly the frames the tie gate exists for. Applied to the SHADOW's
          -- discarded copy, after the timing brackets closed, so it can never
          -- reach a frame or a published number.
          !shdRows =
            if resolveShadowNegCtlEnabled
              then case shdRows0 of
                     ((_, d, m, w, r) : rest) -> (0xFFFFFFFF, d, m, w, r) : rest
                     []                       -> []
              else shdRows0
          (dr, tie, val, mis, nan, bitOnly) = shadowCompare refRows shdRows
          msD a b = fromIntegral ((b - a) `div` 1000) / 1000 :: Double
      emit (rlNIn rl) (rlNOut rl) (msD tH0 tH1) (msD tH1 tH2) nHsVis
           dr tie mis val nan bitOnly Nothing
      -- ══ [RESOLVERELOC-EXCHK] — THE DEVIATION'S OWN ORACLE ═══════════════════
      --
      -- INC-3's live readback does NOT call 'scene_resolve_get_ordered_visible_ex'
      -- (design 3 specifies it). It indexes @outBuf@ at the order indices instead,
      -- which is provably the same rows in the same order and skips a stable_sort
      -- plus ~nVis hash probes per frame. The proof is two coupling arguments in
      -- C++ -- and a deviation on the path that produces EVERY shipped transform
      -- does not get to rest on a reading of two functions. So the design's
      -- specified readback is run here, once per 240 frames, and compared against
      -- what actually shipped. driftN/valN/missN MUST all be 0.
      --
      -- WHY THIS IS SAFE TO RUN HERE, and why it needs no second buffer:
      --  * 'liveSt' still holds THIS frame's resolvedXform + thisVis + thisVisDist.
      --    The live arm ran resolve -> cull -> readback and nothing has touched the
      --    state since; same thread, sequential.
      --  * the export sources its rows from @st.resolvedXform@, NOT from @outBuf@
      --    (the INC-2 contract note says so explicitly), so reusing 'outBuf' as the
      --    readback target cannot corrupt its own input. And the live readback has
      --    already copied every row it needed into Haskell 'Ent's, so overwriting
      --    the resolve's emit buffer at this point cannot reach a frame.
      --
      -- It also gives the @_ex@ export a caller. Without this the export would be
      -- dormant until INC-4 -- and a dormant export is one whose contract drifts
      -- unnoticed, which is the exact failure deviation-1's consolidation was
      -- filed against.
      exN <- c_scene_resolve_get_ordered_visible_ex liveSt outBuf
               (fromIntegral resolveRowCap)
      if exN == resolveExBailSentinel || exN /= fromIntegral (rlNVis rl)
        then hPutStrLn stderr ("[RESOLVERELOC-EXCHK] f=" ++ show fno
               ++ " SKIP=count exN=" ++ show exN
               ++ " nVisLive=" ++ show (rlNVis rl)
               ++ (if exN /= resolveExBailSentinel then " EXCHK-COUNT-MISMATCH" else ""))
        else do
          let goEx i acc
                | i < 0     = pure acc
                | otherwise = do
                    ox <- peekElemOff outBuf i
                    let !lid = oxLocalId ox
                        !mm  = columnMajorToM44 (oxMM ox)
                        !wx  = oxWcX ox
                        !wy  = oxWcY ox
                        !wz  = oxWcZ ox
                        !wr  = oxWr ox
                        !wc  = (wx, wy, wz)
                        !row = (lid, d2 wc, mm, wc, wr)
                    goEx (i - 1) (row : acc)
          exRows <- goEx (fromIntegral exN - 1) []
          let (exDr, exTie, exVal, exMis, _exNan, exBit) = shadowCompare refRows exRows
          hPutStrLn stderr ("[RESOLVERELOC-EXCHK] f=" ++ show fno
            ++ " n=" ++ show exN
            ++ " driftN=" ++ show exDr
            ++ " tieN=" ++ show exTie
            ++ " valN=" ++ show exVal
            ++ " missN=" ++ show exMis
            ++ " bitOnlyN=" ++ show exBit
            -- ANY nonzero here refutes the readback deviation and INC-3 must move
            -- to the design's specified readback before it can be gated.
            ++ (if exDr + exVal + exMis > 0 then " EXCHK-DEVIATION-REFUTED" else ""))
      -- ── valN / bitOnlyN DIAGNOSTIC ([RESOLVERELOC-VDRIFT]) ──────────────
      -- Unchanged from the INC-2 follow-up except that mmA is now the ENGINE row
      -- and mmB the HASKELL one, which is what nanRef/nanShd are read against:
      -- nanRef counts non-finite elements on the LIVE arm. Under the swap that
      -- makes nanRef the BLOCKING side — a non-finite transform on the reference
      -- is one the frame SHIPPED, not one a discarded copy produced.
      --
      -- avInSlot/avInJL is the structural discriminator: 'publishJointSnapshot'
      -- keeps only avatars whose UUID resolves to a known localId through the
      -- NEARBY set, while 'snapshotJointLookup' keeps every live wmBuf. An avatar
      -- live in one and absent from the other resolves its attachments ANIMATED on
      -- one arm and REST-POSE on the other -- a whole-pose delta, not a ULP.
      -- Billed after the timing brackets closed, capped, and emitted only when
      -- there is something to say (a green sample pays nothing).
      when (val > 0 || bitOnly > 0) $ do
        slotLids <- peekArray jsN jsLids
        let !slotSet = IntSet.fromList (map fromIntegral slotLids)
            jl       = wiJointLookup wi
            drifts   = take resolveShadowVDriftMax (shadowValDrifts refRows shdRows)
        forM_ drifts $ \(i, verdict, (lid, _, mmA, wcA, wrA), (_, _, mmB, wcB, wrB)) -> do
          let (!dTr, !dRot, !nanRef, !nanShd) = shadowDeltaSplit mmA mmB
              (ax, ay, az)  = wcA
              (bx, by, bz)  = wcB
              !dWc = maximum [abs (ax-bx), abs (ay-by), abs (az-bz)]
              !dWr = abs (wrA - wrB)
              mSo  = Map.lookup lid objRaw
              mAv  = mSo >>= \so ->
                       if soPCode so == llPcodeAvatar
                         then Just so
                         else findAvatarParent objRaw so
              !cls = case (mSo, mAv) of
                       (Nothing, _)      -> "absent"
                       (Just so, _) | soPCode so == llPcodeAvatar -> "av"
                       (Just _, Just _)  -> "att"
                       (Just _, Nothing) -> "static"
              !avLid = maybe 0 soLocalID mAv
              !avInSlot = if avLid /= 0 && IntSet.member (fromIntegral avLid) slotSet
                            then 1 :: Int else 0
              !nJL = case mAv of
                       Nothing -> 0 :: Int
                       Just av -> length [ () | gi <- attachmentJointIndices
                                              , Just _ <- [jl (soFullID av) gi] ]
              !newRow = if Map.member lid prevRaw then 0 else 1 :: Int
              !newAv  = if avLid /= 0 && not (Map.member avLid prevRaw)
                          then 1 else 0 :: Int
          hPutStrLn stderr ("[RESOLVERELOC-VDRIFT] f=" ++ show fno
            ++ " roles=ref:engine-live/shd:haskell"
            ++ " i=" ++ show (i :: Int)
            -- kind=bitonly => bits differ, VALUES do not (NaN payload / +-0):
            -- renders identically, NOT valN. kind=drift => a real divergence.
            ++ " kind=" ++ (case verdict of
                              RowDrift   -> "drift"
                              RowBitOnly -> "bitonly"
                              RowEqual   -> "equal")
            ++ " lid=" ++ show lid
            ++ " cls=" ++ cls
            ++ " avLid=" ++ show avLid
            ++ " avInSlot=" ++ show avInSlot
            ++ " nJL=" ++ show nJL ++ "/" ++ show jointSnapNJ
            ++ " newRow=" ++ show newRow
            ++ " newAv=" ++ show newAv
            -- maxima over FINITE pairs only, so a degenerate element cannot
            -- poison the number a reader needs.
            ++ " dTrans=" ++ show dTr
            ++ " dRot=" ++ show dRot
            ++ " dWc=" ++ show dWc
            ++ " dWr=" ++ show dWr
            -- nanRef is the ENGINE (shipped) side under the swap, so nanRef>0 with
            -- nanShd=0 is now the BLOCKING shape: a non-finite transform that
            -- reached a frame.
            ++ " nanRef=" ++ show nanRef
            ++ " nanShd=" ++ show nanShd
            ++ (if resolveShadowNegCtlEnabled then " NEGCTL" else ""))
      _ <- evaluate nRes
      pure ()

-- | One row of a shadow comparison: @(localId, distSq, mm, wc, wr)@, nearest-first.
type ShadowRow = (Word32, Float, M44 Float, Vec3, Float)

-- | What a row-vs-row comparison actually found. THREE outcomes, not two --
-- because the club leg proved two is not enough.
data RowVerdict
  = RowEqual     -- ^ bit-identical: nothing to say.
  | RowBitOnly   -- ^ bits differ, VALUES do not: a NaN with a different payload,
                 --   or -0.0 against +0.0. Renders identically. NOT valN.
  | RowDrift     -- ^ a genuine value divergence. This is valN.
  deriving (Eq, Show)

-- | THE row comparator, in ONE place, shared by the counter ('shadowCompare') and
-- the lister ('shadowValDrifts'). If the two could disagree, valN would report a
-- count the [RESOLVERELOC-VDRIFT] lines could not account for.
--
-- ── WHY THIS IS TWO-TIER, AND WHY ONE TIER WAS WRONG ────────────────────────
--
-- The 2026-07-30 club leg logged 94 rows with valN>0 whose numeric deltas were
-- ALL ZERO and whose rotation delta was NaN. Diagnosis, corrected twice:
--
--   * It is NOT "the comparator was not rule-9 compliant". It already was:
--     'eqM44Bits' & co. are the blessed BIT-exact comparators, and bit-exactness
--     is rule 9's stated DEFAULT. Bit-equality was already first and was the
--     whole test.
--   * It is NOT an acos/normalize domain edge. There is no acos anywhere in this
--     path -- 'shadowDeltaSplit' is @maximum |a_ij - b_ij|@. A NaN in the delta
--     therefore means a NaN IN THE MATRIX ELEMENTS themselves, i.e. the resolve
--     produced a NaN transform on at least one side (the degenerate-angVel class
--     the FRAMEPREP oracle already names at OpenGirl.hs:7295).
--
-- What actually happened: STABLE-29 in its OTHER direction. There, both sides
-- came from the same code path, so the NaN bits matched and bit-equality was the
-- FIX for a false positive that IEEE @(==)@ created. Here the two sides are two
-- DIFFERENT implementations -- the Haskell resolve and the C++ resolve -- and for
-- the same degenerate input they may legally produce DIFFERENT NaN payloads (or
-- -0.0 against +0.0). Bit-exactness then reports a bit difference that is not a
-- value difference. 'Viewer.OracleCompare' names this exemption by hand:
-- 'eqFloatIEEENaNAware' is kept "ONLY for oracles that deliberately want IEEE
-- tolerance (e.g. two compute paths that may legally produce -0.0 vs +0.0 or
-- different NaN payloads for the same degenerate input)". That is this oracle,
-- exactly, and it is what design 2 meant by "reuse [FRAMEPREP-ORACLE]'s
-- comparator" -- the instruction INC-2's deviation 4 overrode. The design was
-- right; the deviation is retracted.
--
-- So: bit-equality first (fast, and the strictest true statement), and only when
-- the bits differ does the IEEE NaN-aware comparator decide whether that
-- difference is a VALUE difference. The middle outcome is COUNTED AND PRINTED
-- ('bitOnlyN'), never silently folded into "equal" -- a class that has been
-- observed 94 times does not get to become invisible the moment it is explained.
{-# INLINE shadowRowVerdict #-}
shadowRowVerdict :: ShadowRow -> ShadowRow -> RowVerdict
shadowRowVerdict (_, _, mmA, wcA, wrA) (_, _, mmB, wcB, wrB)
  | eqM44Bits mmA mmB && eqVec3Bits wcA wcB && eqFloatBits wrA wrB = RowEqual
  | eqM44IEEENaNAware mmA mmB && eqVec3IEEENaNAware wcA wcB
      && eqFloatIEEENaNAware wrA wrB                               = RowBitOnly
  | otherwise                                                      = RowDrift

-- | The row lister. Returns BOTH non-equal classes, tagged, same zip and same
-- order as 'shadowCompare', so the printed lines account for valN and bitOnlyN
-- exactly. Called only when one of them is nonzero.
shadowValDrifts :: [ShadowRow] -> [ShadowRow] -> [(Int, RowVerdict, ShadowRow, ShadowRow)]
shadowValDrifts refRows shdRows =
  [ (i, v, a, b)
  | (i, (a@(lA, _, _, _, _), b@(lB, _, _, _, _))) <- zip [0 ..] (zip refRows shdRows)
  , lA == lB
  , let v = shadowRowVerdict a b
  , v /= RowEqual ]

-- | Split a transform delta into the two magnitudes that DISCRIMINATE the
-- candidates: @(dTrans, dRot)@.
--
-- After 'columnMajorToM44' the matrix is ROW-MAJOR, so translation is the 4th
-- COLUMN of the top three rows (m03/m13/m23) and the upper-left 3x3 is
-- rotation*scale. The split matters because the candidates predict different
-- shapes: a rest-pose-vs-animated attachment moves BOTH by a lot (centimetres to
-- metres of translation, order-1 rotation entries), a one-frame animation age
-- moves both by a little, and a last-ULP numeric skew moves them by ~1e-7.
-- Returns @(dTrans, dRot, nanRef, nanShd)@.
--
-- NaN-SAFE, and the fix is not a clamp. The club leg's @dRot=NaN@ came from NaN
-- matrix ELEMENTS, so any arithmetic on the pair poisons the maximum and the one
-- number a reader needs -- how big is the real delta on the finite components --
-- is destroyed by the degenerate ones. So the maxima are taken over FINITE pairs
-- only, and the non-finite components are counted SEPARATELY, per side.
--
-- nanRef/nanShd are the load-bearing addition. @dTrans=0 dRot=NaN@ is equally
-- consistent with "both sides are NaN garbage" (INC-3 changes nothing visible)
-- and with "only the ENGINE side is NaN" (INC-3 would ship NaN rotations -- a
-- hard blocker). The old line could not tell those apart, so it could not
-- support the gate decision it was being read for. Now it can: nanRef=0 with
-- nanShd>0 is the blocking shape.
{-# INLINE shadowDeltaSplit #-}
shadowDeltaSplit :: M44 Float -> M44 Float -> (Float, Float, Int, Int)
shadowDeltaSplit a b = (maxOf idxTrans, maxOf idxRot, nRef, nShd)
  where
    m44List (V4 (V4 x0 x1 x2 x3) (V4 x4 x5 x6 x7) (V4 x8 x9 xa xb) (V4 xc xd xe xf)) =
      [x0,x1,x2,x3,x4,x5,x6,x7,x8,x9,xa,xb,xc,xd,xe,xf]
    !as = m44List a
    !bs = m44List b
    -- Row-major after 'columnMajorToM44': translation is column 3 of rows 0-2,
    -- the upper-left 3x3 is rotation*scale.
    idxTrans = [3, 7, 11] :: [Int]
    idxRot   = [0, 1, 2, 4, 5, 6, 8, 9, 10] :: [Int]
    finite x = not (isNaN x) && not (isInfinite x)
    pairAt i = (as !! i, bs !! i)
    dAt i    = case pairAt i of
                 (x, y) | finite x && finite y -> abs (x - y)
                        | otherwise            -> 0   -- counted in nanRef/nanShd instead
    maxOf is = maximum (0 : map dAt is)
    !nRef = length (filter (not . finite) as)
    !nShd = length (filter (not . finite) bs)

-- | Cap on [RESOLVERELOC-VDRIFT] lines per sample. valN has been 5-23 at a club,
-- so 12 shows the whole population on a typical sample without letting a
-- pathological one flood a cp1252 console out of the worker.
resolveShadowVDriftMax :: Int
resolveShadowVDriftMax = 12

-- | The tie-gated comparator. Returns @(driftN, tieN, valN, missN, nanN)@.
--
-- Reference and shadow rows are @(localId, distSq, mm, wc, wr)@, both nearest-
-- first, both with distSq computed by the CALLER from the carried wc against the
-- SAME camera -- so the tie test compares like with like.
--
-- FORGIVENESS RULE, stated once because it IS the design of this oracle: a
-- positional lid mismatch is forgiven only when all three hold --
--   (a) the two distSq are EQUAL BY THE SORTS' OWN DEFINITION -- IEEE @(==)@, see
--       the note below -- so what separated the rows is the total order's
--       @inputIndex@ tie-break, and THAT INPUT DIFFERS BETWEEN THE ARMS BY
--       CONSTRUCTION (design 2);
--   (b) the shadow's lid IS a member of the reference set;
--   (c) the reference's lid IS a member of the shadow set.
-- (b)+(c) make it a TRANSPOSITION rather than a SUBSTITUTION. Without them the
-- rule would forgive a row only one side ever saw -- whose distSq is simply
-- whatever that side computed -- and it would forgive the NEGCTL, which is the
-- one thing a NEGCTL must never be forgivable by.
--
-- TWO DIFFERENT FLOAT EQUALITIES ARE USED HERE ON PURPOSE, and mixing them up
-- would break the oracle in opposite directions:
--
--   * TRANSFORM equality (valN) is BIT-exact, via the BLESSED comparators in
--     'Viewer.OracleCompare' ('eqM44Bits' / 'eqVec3Bits' / 'eqFloatBits'). That
--     module IS the "do not write a second comparator" rule (banked rule 9), and
--     bit-exactness is what it names as the default for oracle EQUIVALENCE: an
--     identical NaN on both sides renders identically and must not read as drift,
--     while a bare @(==)@ would report NaN /= NaN as a false one.
--
--   * TIE equality (the distSq forgiveness test) is IEEE @(==)@, NOT bit-exact --
--     because a "tie" is not an equivalence question, it is a question about what
--     the two SORTS did. cullOrderCore breaks on @da != db@ (IEEE) and Haskell's
--     @sortOn@ on @compare@ (IEEE), so IEEE is the definition of a tie in both
--     arms. Bit-exactness here would UNDER-forgive: -0.0 and +0.0 are a genuine
--     tie to both sorts and differ in bits. NaN is unaffected -- @NaN == NaN@ is
--     False, so a NaN position is never tie-forgiven and lands in driftN with
--     nanN > 0 to explain it, which is exactly the documented contract.
shadowCompare
  :: [ShadowRow]   -- ^ reference (the Haskell arm)
  -> [ShadowRow]   -- ^ shadow (the engine arm)
  -> (Int, Int, Int, Int, Int, Int)
     -- ^ @(driftN, tieN, valN, missN, nanN, bitOnlyN)@
shadowCompare refRows shdRows = (driftN, tieN, valN, missN, nanN, bitOnlyN)
  where
    lidOf (l, _, _, _, _) = fromIntegral l :: Int
    !refSet = IntSet.fromList (map lidOf refRows)
    !shdSet = IntSet.fromList (map lidOf shdRows)
    !setDiffN = IntSet.size (IntSet.difference refSet shdSet)
              + IntSet.size (IntSet.difference shdSet refSet)
    !nRef = length refRows
    !nShd = length shdRows
    -- When the SETS agree, a length difference can only be a duplicate localId
    -- (SL recycles them after KillObject), which a set diff cannot see. When the
    -- sets disagree the set diff already names the divergence, and adding the
    -- length delta on top would double-count one fault as two.
    !missN = setDiffN + (if setDiffN == 0 then abs (nRef - nShd) else 0)
    nonFinite x = not (x == x) || x > 1.0e37 || x < (-1.0e37)
    !nanN = length [ () | (_, d, _, _, _) <- refRows, nonFinite d ]
          + length [ () | (_, d, _, _, _) <- shdRows, nonFinite d ]
    step (!dr, !ti, !va, !bo) (a@(lA, dA, _, _, _), b@(lB, dB, _, _, _))
      | lA == lB  = case shadowRowVerdict a b of
                      RowEqual   -> (dr, ti, va, bo)
                      RowBitOnly -> (dr, ti, va, bo + 1)   -- NaN payload / +-0
                      RowDrift   -> (dr, ti, va + 1, bo)
      -- IEEE (==) here, deliberately -- see the header block. This is the SORTS'
      -- own definition of a tie, not an oracle equivalence.
      | dA == dB && IntSet.member (fromIntegral lB) refSet
                 && IntSet.member (fromIntegral lA) shdSet = (dr, ti + 1, va, bo)
      | otherwise = (dr + 1, ti, va, bo)
    (!driftN, !tieN, !valN, !bitOnlyN) =
      foldl' step (0, 0, 0, 0) (zip refRows shdRows)
