{-# LANGUAGE BangPatterns #-}

-- | Viewer.Frame.AvatarResidency — VRAM-derived, pressure-bounded, avatar-UNIT
-- off-frustum admission budget (owner AVATAR-LOAD-PERSISTENCE fix, 2026-09-03).
--
-- THE BUG (project-avatar-frustum-load-interruption-bug): during rapid frustum
-- movement ~30-48% of avatars never finish loading and stay particle bubbles
-- forever, because avatar asset loads are gated on CONTINUOUS in-frustum presence
-- (MeshCache.requestMeshesPump 'inFrustumOK'); rapid cycling never gives one
-- enough continuous in-view time. This module produces a BUDGETED set of
-- off-frustum avatars whose mesh parts are ADMITTED to load + protected resident,
-- so they render behind the camera instead of bubbling.
--
-- DESIGN (C:\millinbox\_AVATAR_LOAD_PERSISTENCE_EDGECASES_2026-09-02.md):
--   * NOT an unconditional "load all" (guardrail): admission is gated by the live
--     'combinedPressure = max(atlasV, atlasI, vramRatio)'. New admits only while
--     pressure < 0.80; held (no new) in [0.80,0.92); released past the 0.92 grace
--     valve (the SAME valve the eviction grace uses — never a protect term without
--     a valve).
--   * Avatar-UNIT: candidates are whole avatars (root + all attachment parts), not
--     individual meshes (fixes E8 per-mesh-queue / per-avatar-readiness mismatch,
--     and E14 frustum-edge straddle).
--   * VRAM-DERIVED N_res ceiling: from the detected vertex-atlas size + live atlas
--     headroom (renderer_vram_scale + rendererGetAtlasUsageStats). A CEILING the
--     score ranking fills, never a target pressure is pushed toward.
--   * Score: finish-started first, then most-recently-seen, then nearest; rank
--     dead-band hysteresis so an admitted avatar is not dropped by a newly-nearer
--     one until it is clearly outside N_res+HYST.
--
-- PIN class: PIN_RENDER. Reads SceneObjects on the render thread; no forkIO. The
-- object-carrying logic lives HERE (a NOINLINE sibling of MeshEviction) per the
-- simplifier-cliff rule (feedback_mesheviction_simplifier_cliff_2026-08-18) —
-- MeshEviction / OpenGirl only call it and consume its small published outputs.
--
-- Default-ON; opt-out only via OPENGIRL_AVLOAD=0 (features ship default-on, HARD
-- RULE). With the flag off, 'computeAvatarAdmit' publishes an EMPTY admit set, so
-- the pump/redrive gate and the eviction protect are byte-identical to master.
--
-- [P1 ADMIT-RESTORE lane-PUMP 2026-10-20, Envy ruling on A2 memo 881A5423] The bands
-- latched: a dropped admit (RELEASE valve or N_res cut) never came back in HOLD, and a
-- 4 GB box rests in HOLD after load (VRAM 0.84-0.86 of budget), so those avatars never
-- loaded. Admitted roots are now OWED until complete; HOLD restores dropped owed roots
-- up to N_res (Viewer.Frame.AvatarAdmitSelect). Default ON; opt-out
-- OPENGIRL_AVLOAD_RESTORE=0 = the old selection, byte for byte.
module Viewer.Frame.AvatarResidency
  ( avloadEnabled
  , computeAvatarAdmit
  , publishAvatarAdmitSnapshot
  , noteAvatarAdmitChanges
  , resetAvatarResidency
    -- TEST-ONLY surface for Viewer.Properties.prop_avadmDecide_move (AV-ADM rider R-A)
  , AvCand(..), AdmitInputs(..), AdmitDecision(..), admitDecide
  , DecideView(..), decideViewOf, admitDecideOldCopy
  ) where

import           Control.Monad (when, unless)
import           Control.Exception (evaluate)
import           GHC.Clock (getMonotonicTimeNSec)
import           Data.IORef
import           Data.List (find, foldl', sortBy)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import           Data.Word (Word32, Word64)
import           Data.Bits ((.&.))
import           GHC.Float (castDoubleToWord64)
import           Foreign.Marshal.Alloc (allocaBytes)
import           Foreign.Ptr (Ptr, plusPtr)
import           Foreign.Storable (peek)
import           System.IO (hFlush, stdout)
import           System.IO.Unsafe (unsafePerformIO)
import           System.Mem.StableName (StableName, makeStableName)
import           System.Environment (lookupEnv)

import           LLCommon.UUID (LLUUID, isNull, uuidFromBytes)
import           Viewer.SceneTypes (SceneObject(..))
import qualified Viewer.Frame.AvatarAdmitJournal as AJ
import           Viewer.Frame.AvatarAdmitSelect
                   ( AdmitBand(..), admitBand, selectAdmits, updateOwed )
import           Viewer.Frame.AvatarClosure (avatarClosureEnabled, avatarMeshGroups)
import           Viewer.PrimGeom (llPcodeAvatar)
import           Viewer.MeshCache
                   ( setAvatarAdmitSet
                   , setAvatarOwedPartSet   -- [MUDDY F1] the pump's avatar lane marker
                   , getFrustumResidentSet
                   , rendererMeshSnapshotResolved
                   , noteMeshBudget, bdAdmitRelease, bdAdmitHold, bdAdmitNres   -- [M6k-W2] witness
                   )
import qualified Viewer.Frame.TelPhase as TPH  -- [TELPHASE R5 2026-09-14] diagnostic-cadence de-clustering
import qualified Viewer.MeshPumpBudget as MPB  -- [MUDDY F1] owedPartSet: the pump's avatar lane marker
import qualified Viewer.AvatarAdmitFFI as AF   -- [AV-ADM lane-HPSCENE 2026-11-19] engine per-root part stats
import qualified Viewer.Frame.FrustSplit as FS -- [AV-ADM] fpRelocateOn: the engine arm needs the engine-owned fp
import           Renderer.FFI
                   ( rendererGetAtlasUsageStats, AtlasUsageStats(..)
                   , rendererGetFrameStats, FrameStatsC(..)
                   )

-- | The VRAM auto-scale provenance getter (mainHeapMB, budgetMB, vertexAtlasMB,
-- indexAtlasMB, guardFlags). Same C symbol PerfTrace reads once at CSV-open; here
-- read once and cached (a hardware constant per vram_scale's own two-legs-an-hour
-- reproducibility rule). Distinct Haskell name from PerfTrace's binding is fine —
-- two modules may import the same C symbol.
foreign import ccall unsafe "renderer_vram_scale"
  c_av_renderer_vram_scale
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO ()

-- ── Tunables (pressure ladder reuses the existing thresholds; §4.3) ────────────

admitOpenBand :: Double
admitOpenBand = 0.80     -- < this: admit new off-frustum avatars freely (Tier-1 0.85 sits above)

graceHiWater :: Double
graceHiWater = 0.92      -- >= this: release protection (the frustum-grace valve, MeshEviction :2864)

lodStepBand :: Double
lodStepBand = 0.78       -- < this: size per-avatar at HIGH mesh LOD; else MED (§4.2 L_off)

rankHyst :: Int
rankHyst = 4             -- rank dead-band (reuse avBudgetHyst semantics)

avComputeEvery :: Int
avComputeEvery = 8       -- recompute cadence (matches frustumQueryEvery temporal resolution)

nCapAbs :: Int
nCapAbs = 160            -- absolute protect-set / Tier-B sanity ceiling (§4.1 N_cap)

-- Per-avatar mesh-atlas MB priors (§4.1 avMeshMB). Replaced by measured uploads in
-- a later rung; used here to turn atlas headroom into an avatar COUNT.
perAvMeshHighMB :: Double
perAvMeshHighMB = 8.0

perAvMeshMedMB :: Double
perAvMeshMedMB = 3.0

-- ── Opt-out flag (OPENGIRL_AVLOAD=0 disables; default ON) ──────────────────────

{-# NOINLINE avloadEnabled #-}
avloadEnabled :: Bool
avloadEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_AVLOAD"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | [P1] HOLD restores dropped owed admits up to N_res. Default ON; OPENGIRL_AVLOAD_RESTORE=0 opts out.
{-# NOINLINE admitRestoreEnabled #-}
admitRestoreEnabled :: Bool
admitRestoreEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_AVLOAD_RESTORE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- ── Module-global render-thread state (NOINLINE top-level IORef idiom) ──────────

-- Snapshot producer and consumer both run on the render thread. Pending IDs
-- cover this scene publication, including deleted IDs. The history below unions
-- publications through the worker snapshot selected on the next due frame. Nothing
-- dominates unions (reset, replacement, legacy/refusal, or bounded overflow).
{-# NOINLINE admitJournalEnabled #-}
admitJournalEnabled :: Bool
admitJournalEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_ADMIT_JOURNAL"
{-# NOINLINE admitJournalRef #-}
admitJournalRef :: IORef (Maybe (AJ.AdmitJournal LLUUID))
admitJournalRef = unsafePerformIO (newIORef Nothing)
{-# NOINLINE admitPendingRef #-}
admitPendingRef :: IORef (Maybe (Set.Set Word32))
admitPendingRef = unsafePerformIO (newIORef Nothing)

-- Admission consumes a lagged worker map, so never advance to a newer scene
-- cursor. Stable names identify already-WHNF immutable map snapshots; a missed
-- identity (including compiler sharing differences) merely forces a full rebuild.
-- Keep 128 snapshots; overflow, out-of-order consumption and TP are full-resync.
type AdmitSnapshotName = StableName (Map.Map Word32 SceneObject)
{-# NOINLINE admitHistoryRef #-}
admitHistoryRef :: IORef (Int, [(Int, AdmitSnapshotName, Maybe (Set.Set Word32))])
admitHistoryRef = unsafePerformIO (newIORef (0, []))
{-# NOINLINE admitConsumedRef #-}
admitConsumedRef :: IORef (Maybe Int)
admitConsumedRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE publishAvatarAdmitSnapshot #-}
publishAvatarAdmitSnapshot :: Map.Map Word32 SceneObject -> IO ()
publishAvatarAdmitSnapshot objects = when admitJournalEnabled $ do
  _ <- evaluate objects
  name <- makeStableName objects
  delta <- readIORef admitPendingRef
  writeIORef admitPendingRef (Just Set.empty)
  modifyIORef' admitHistoryRef $ \(serial, history) ->
    let !next=serial+1
        bounded=take 128 ((next,name,delta):history)
    -- Force the bounded spine even if admission is disabled: a lazy chain of
    -- take thunks would otherwise retain arbitrarily old publication histories.
    in length bounded `seq` (next, bounded)

consumeAvatarAdmitSnapshot :: Map.Map Word32 SceneObject -> IO (Maybe (Set.Set Word32))
consumeAvatarAdmitSnapshot objects = do
  _ <- evaluate objects
  name <- makeStableName objects
  (_,history) <- readIORef admitHistoryRef
  previous <- readIORef admitConsumedRef
  let matched = find (\(_,key,_) -> key==name) history
      target = (\(serial,_,_) -> serial) <$> matched
      pending = AJ.journalChanges previous target
                  [(serial,delta) | (serial,_,delta) <- history]
  writeIORef admitConsumedRef target
  pure pending

{-# NOINLINE noteAvatarAdmitChanges #-}
noteAvatarAdmitChanges :: Maybe (Set.Set Word32) -> IO ()
noteAvatarAdmitChanges incoming = when admitJournalEnabled $
  modifyIORef' admitPendingRef $ \old -> case (old,incoming) of
    (Just a,Just b) -> let !ids=Set.union a b
                      in if Set.size ids > 65536 then Nothing else Just ids
    _ -> Nothing

admitNode :: SceneObject -> AJ.AdmitNode LLUUID
admitNode so = (soParentID so, soPCode so == llPcodeAvatar,
               case soMeshID so of { Just mid | not (isNull mid) -> Just mid; _ -> Nothing })

-- | Avatar root FullID → last render frame at which any of its parts was in the
-- frustum. Drives the "most-recently-seen" score term. Pruned to the currently
-- delivered roots each pass so it cannot grow with the session.
{-# NOINLINE avatarLastFrustumRef #-}
avatarLastFrustumRef :: IORef (Map.Map LLUUID Int)
avatarLastFrustumRef = unsafePerformIO (newIORef Map.empty)

-- | The set of avatar root FullIDs admitted on the PREVIOUS pass. Enables rank
-- hysteresis (an admitted avatar survives until its rank exceeds N_res+HYST) and
-- the [0.80,0.92) HOLD band (keep current admits, add none).
{-# NOINLINE admitPrevRef #-}
admitPrevRef :: IORef (Set.Set LLUUID)
admitPrevRef = unsafePerformIO (newIORef Set.empty)

-- | [P1] Roots admitted on some pass that are still delivered and not complete (owed their load).
{-# NOINLINE admitOwedRef #-}
admitOwedRef :: IORef (Set.Set LLUUID)
admitOwedRef = unsafePerformIO (newIORef Set.empty)

-- | [P1] (last pass's band: 0 fill / 1 hold / 2 release / -1 none, RELEASE entries+exits, restored total).
{-# NOINLINE admitBandRef #-}
admitBandRef :: IORef (Int, Int, Int)
admitBandRef = unsafePerformIO (newIORef (-1, 0, 0))

-- | Cached VRAM auto-scale tuple (mainHeapMB, budgetMB, vtxAtlasMB, idxAtlasMB,
-- flags). Read once from the engine; a hardware constant.
{-# NOINLINE vramScaleCacheRef #-}
vramScaleCacheRef :: IORef (Maybe (Word32, Word32, Word32, Word32, Word32))
vramScaleCacheRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE bannerShownRef #-}
bannerShownRef :: IORef Bool
bannerShownRef = unsafePerformIO (newIORef False)

-- ── Reset (teleport) ───────────────────────────────────────────────────────────

-- | Clear the admit set + all residency scoring state. Called on TP alongside the
-- other Haskell caches (E10/E11-safe: publishes an empty admit set through the
-- render-thread setter; does NOT free palettes or touch texture-manager locks).
resetAvatarResidency :: IO ()
resetAvatarResidency = do
  writeIORef admitJournalRef Nothing
  writeIORef admitPendingRef Nothing
  writeIORef admitHistoryRef (0, [])
  writeIORef admitConsumedRef Nothing
  writeIORef avatarLastFrustumRef Map.empty
  writeIORef admitPrevRef Set.empty
  writeIORef admitOwedRef Set.empty
  writeIORef admitBandRef (-1, 0, 0)
  writeIORef avadmPushedRef Nothing   -- [AV-ADM] lids are region-local: re-push after TP
  setAvatarAdmitSet Set.empty
  setAvatarOwedPartSet Set.empty      -- [MUDDY F1] the old region's avatars are gone
{-# INLINE resetAvatarResidency #-}

-- ── One candidate avatar ────────────────────────────────────────────────────────

data AvCand = AvCand
  { acRoot      :: !LLUUID     -- avatar root FullID
  , acParts     :: ![LLUUID]   -- attachment part mesh UUIDs
  , acNParts    :: !Int
  , acResolved  :: !Int        -- how many parts are engine-resident (progress)
  , acInFrustum :: !Bool       -- any part in the frustum resident set
  , acAllIn     :: !Bool       -- all parts in frustum (nothing to admit off-frustum)
  , acLastSeen  :: !Int        -- last frame in frustum
  , acDistSq    :: !Double     -- squared distance from camera
  }

-- ── [AV-ADM lane-HPSCENE 2026-11-19] the per-root part stats move to the engine ──────────────
-- The pass used to run 'AF.avadmRowRef' (Set.member resolved / frustumSet per part) plus a distMap
-- lookup per part for EVERY delivered avatar every 8th frame, over two Haskell sets built from engine
-- snapshots (spike paper lane-HPSCENE_SPIKE_PAPER_2026-11-19.md sec 4: 19.85 ms a run on the 1700, rank
-- 17.94). Default ON: the engine keeps a root -> parts table (pushed only when the journal's groups or
-- the delivered root set change) and returns (nParts, nRes, inFr, allIn) per root; distMap is read only
-- for the off-frustum candidates (the only reader of acDistSq is scoreCmp over them). Everything after
-- the candidates is ONE pure function ('admitDecide') shared by both arms, so the opt-out arm
-- (OPENGIRL_AVADM=0) is today's code path (the gate-leg oracle that compared the two arms is deleted;
-- git history keeps it, last at aab3974dc).
-- Only where the engine owns fp: under OPENGIRL_FP_RELOCATE=0 the Haskell fp set is not g_fpMids.
-- PIN_RENDER, as the whole pass: one push (on change) + one stats call + (rarely) one bits call, all on
-- hs-render; no new thread, no sole-forcer claim, no palette / frees / texture_manager locks.
{-# NOINLINE avadmActive #-}
avadmActive :: Bool
avadmActive = AF.avadmEnabled && FS.fpRelocateOn

-- | The groups Map (by StableName: equal names = the same immutable Map) and the delivered-root lid set
-- the engine table was last built from. Nothing = push on the next run (cold start, TP, push refused).
{-# NOINLINE avadmPushedRef #-}
avadmPushedRef :: IORef (Maybe (StableName (Map.Map Word32 [LLUUID]), Set.Set Word32))
avadmPushedRef = unsafePerformIO (newIORef Nothing)

-- | The inputs of the decision that are not candidates (read before this pass writes any of them).
data AdmitInputs = AdmitInputs
  { aiPressure :: !Double, aiVCap :: !Word32, aiVUsed :: !Word32, aiVtxAtlasMB :: !Word32
  , aiPrev :: !(Set.Set LLUUID), aiOwed :: !(Set.Set LLUUID)
  , aiLastBand :: !Int, aiRelToggles :: !Int, aiRestoredCum :: !Int }

-- | Everything the pass derives from its candidates. Lazy fields: the caller forces what today's code
-- forced (lastMap, nRes, owed, relToggles, restoredCum, admitMesh), the rest only where it is read.
data AdmitDecision = AdmitDecision
  { adCands :: [AvCand], adRanked :: [AvCand], adLastMap :: Map.Map LLUUID Int
  , adNRes :: Int, adAMB :: Double, adUsedVMB :: Double
  , adBand :: AdmitBand, adBandIx :: Int, adSelected :: Set.Set LLUUID, adRestoredN :: Int
  , adOwed :: Set.Set LLUUID, adRelToggles :: Int, adRestoredCum :: Int
  , adAdmitMesh :: Set.Set LLUUID
  , adBudgetPre :: [LLUUID]   -- unselected ranked parts, BEFORE the not-in-fp / not-resolved filter
  }

-- | The pre-AV-ADM pass from its candidates on (AvatarResidency.hs at baa0569a3, :401-:454), the same
-- expressions. @offFix@ completes an off-frustum candidate before ranking (the engine arm fills acDistSq
-- there; the reference arm passes 'id').
{-# NOINLINE admitDecide #-}
admitDecide :: AdmitInputs -> (AvCand -> AvCand) -> [AvCand] -> AdmitDecision
admitDecide ai offFix cands0 = AdmitDecision
  { adCands = cands, adRanked = ranked, adLastMap = lastMap1, adNRes = nRes, adAMB = aMB, adUsedVMB = usedVMB
  , adBand = band, adBandIx = bandIx, adSelected = selectedRoots, adRestoredN = restoredN
  , adOwed = owed1, adRelToggles = relToggles1, adRestoredCum = restoredCum1
  , adAdmitMesh = admitMesh
  , adBudgetPre = [ p | c <- ranked, not (Set.member (acRoot c) selectedRoots), p <- acParts c ] }
  where
    combinedPressure = aiPressure ai
    -- only avatars that actually have attachment mesh parts
    cands  = [ c | c <- cands0, acNParts c > 0 ]
    -- Update / prune last-seen to the currently-delivered roots.
    lastMap1 = Map.fromList [ (acRoot c, acLastSeen c) | c <- cands ]
    -- N_res ceiling from atlas headroom below the admission band.
    aMB      = if avatarClosureEnabled
                 then fromIntegral (aiVCap ai) / (1024*1024)
                 else fromIntegral (aiVtxAtlasMB ai) :: Double
    usedVMB  = fromIntegral (aiVUsed ai) / (1024*1024) :: Double
    headMB   = max 0 (admitOpenBand * aMB - usedVMB)
    perAvMB  = if combinedPressure < lodStepBand then perAvMeshHighMB else perAvMeshMedMB
    nMesh    = floor (headMB / perAvMB) :: Int
    nCap     = min nCapAbs (floor (aMB / 24) :: Int)
    nRes     = max 0 (min nMesh nCap)
    -- Off-frustum admission candidates: not complete AND has >=1 part outside
    -- the frustum (covers both fully-off-frustum and straddle, E14).
    offCands = [ offFix c | c <- cands, acResolved c /= acNParts c, not (acAllIn c) ]
    -- Score: finish-started first (resolved>0), then more-complete, then
    -- most-recently-seen, then nearest.
    scoreCmp a b =
      compare (acResolved b > 0, progress b, acLastSeen b, negate (acDistSq b))
              (acResolved a > 0, progress a, acLastSeen a, negate (acDistSq a))
    progress c = if acNParts c == 0 then 0
                 else fromIntegral (acResolved c) / fromIntegral (acNParts c) :: Double
    ranked = sortBy scoreCmp offCands
    -- Pressure-band admission (§2.1; the decision is Viewer.Frame.AvatarAdmitSelect, pure + QuickChecked):
    --   < 0.80  : fill the N_res ceiling by rank, +hysteresis for prev admits
    --   [.80,.92): HOLD — keep prev admits that are still candidates; [P1] + dropped OWED admits, best rank
    --              first, while the selection is < N_res (restore OFF: add none, the old latch)
    --   >= 0.92 : release (empty) — the grace valve wins
    band = admitBand admitOpenBand graceHiWater combinedPressure
    (selectedRoots, restoredN) =
      selectAdmits admitRestoreEnabled rankHyst band nRes (map acRoot ranked) (aiPrev ai) (aiOwed ai)
    -- [P1] owed = admitted once, still delivered, not yet complete (a completed or departed root drops out)
    owed1 = updateOwed (Set.fromList [ acRoot c | c <- cands, acResolved c /= acNParts c ]) (aiOwed ai) selectedRoots
    bandIx = case band of { BandFill -> 0; BandHold -> 1; BandRelease -> 2 } :: Int
    lastBand = aiLastBand ai
    relToggles1 = aiRelToggles ai + (if lastBand >= 0 && (lastBand == 2) /= (bandIx == 2) then 1 else 0)
    restoredCum1 = aiRestoredCum ai + restoredN
    admitMesh = Set.fromList
      [ p | c <- ranked, Set.member (acRoot c) selectedRoots, p <- acParts c ]

-- | Today's snap: the engine fp set (materialised) + the resolved snapshot as a Set, both forced.
snapRefSets :: IO (Set.Set LLUUID, Set.Set LLUUID)
snapRefSets = do
  frustumSet <- getFrustumResidentSet
  resolvedBs <- rendererMeshSnapshotResolved
  let !resolved = Set.fromList
        [ u | b <- resolvedBs, Just u <- [uuidFromBytes b] ]
  _ <- evaluate (Set.size resolved)
  pure (frustumSet, resolved)

-- | Push the engine table iff the groups Map or the delivered-root set changed since the last push.
-- A missed StableName identity only costs a redundant push; an equal name is the same immutable Map.
-- Returns (table current, pushed now).
avadmSync :: Map.Map Word32 [LLUUID] -> [SceneObject] -> IO (Bool, Bool)
avadmSync groups avs = do
  name <- makeStableName groups
  let !lidSet = Set.fromList (map soLocalID avs)
  prev <- readIORef avadmPushedRef
  let stale = case prev of
        Just (n, s) -> n /= name || s /= lidSet
        Nothing     -> True
  if not stale then pure (True, False) else do
    r <- AF.avadmPush [ (lid, Map.findWithDefault [] lid groups) | lid <- Set.toAscList lidSet ] 0
    if r < 0
      then do
        writeIORef avadmPushedRef Nothing
        putStrLn "[AVADM] push REFUSED by the engine (malformed table); this run uses the reference arm"
        hFlush stdout
        pure (False, True)
      else do
        writeIORef avadmPushedRef (Just (name, lidSet))
        pure (True, True)

-- | Bit-exact Double equality (NaN-safe) for the R-A QC views below.
dBits :: Double -> Word64
dBits = castDoubleToWord64
{-# INLINE dBits #-}

-- ── TEST-ONLY (AV-ADM rider R-A, Envy 2026-11-19): prove the move into 'admitDecide' ────────────
-- 'admitDecide' is shared by both arms, so a slip in moving the old block would be invisible to the
-- oracle and would sit on the default path. 'admitDecideOldCopy' is the baa0569a3 block (:401-:454) plus
-- its witness list (:467-:468) VERBATIM, and Viewer.Properties.prop_avadmDecide_move checks the two agree.
-- The edits, ALL of them: (1) the old do-block's free variables become parameters of the SAME names;
-- (2) the two `let` blocks merge into one where-clause, and the three readIORef lines between them become the
-- parameters prevAdmitted / owed0 / (lastBand, relToggles0, restoredCum0); (3) `ausVertexUsedBytes atStats`
-- becomes the parameter `vUsedBytes`; (4) the witness list is bound to `budgetOld` and the result is a
-- 'DecideView'. Never called on a production path. NOINLINE, this module's export precedent (header).

-- | Every derived value of the pass, comparable (Doubles by bits).
data DecideView = DecideView
  { dvCands :: [CandView], dvCounts :: (Int, Int, Int, Int), dvLastMap :: Map.Map LLUUID Int
  , dvMB :: (Word64, Word64), dvNRes :: Int, dvRanked :: [CandView], dvBand :: AdmitBand, dvBandIx :: Int
  , dvBandName :: String, dvSel :: Set.Set LLUUID, dvRestoredN :: Int, dvOwed :: Set.Set LLUUID
  , dvToggles :: (Int, Int), dvAdmitMesh :: Set.Set LLUUID, dvAdmittedOff :: Int, dvBudget :: [LLUUID] }
  deriving (Eq, Show)

type CandView = (LLUUID, [LLUUID], Int, Int, Bool, Bool, Int, Word64)

candView :: AvCand -> CandView
candView c = (acRoot c, acParts c, acNParts c, acResolved c, acInFrustum c, acAllIn c, acLastSeen c, dBits (acDistSq c))

-- | The view of an 'admitDecide' result, the way 'computeAvatarAdmit' consumes it (counts and bandName are
-- the producer's print-only lines; the witness list is the reference arm's filter).
{-# NOINLINE decideViewOf #-}
decideViewOf :: AdmitDecision -> Set.Set LLUUID -> Set.Set LLUUID -> DecideView
decideViewOf dec frustumSet resolved =
  let cands = adCands dec
      delivered  = length cands
      inFrustumN = length (filter acInFrustum cands)
      complete   = length [ () | c <- cands, acResolved c == acNParts c ]
      held       = delivered - complete
      band = adBand dec
  in DecideView
       { dvCands = map candView cands, dvCounts = (delivered, inFrustumN, complete, held)
       , dvLastMap = adLastMap dec, dvMB = (dBits (adAMB dec), dBits (adUsedVMB dec)), dvNRes = adNRes dec
       , dvRanked = map candView (adRanked dec), dvBand = band, dvBandIx = adBandIx dec
       , dvBandName = case band of { BandFill -> "fill"; BandHold -> "hold"; BandRelease -> "release" }
       , dvSel = adSelected dec, dvRestoredN = adRestoredN dec, dvOwed = adOwed dec
       , dvToggles = (adRelToggles dec, adRestoredCum dec), dvAdmitMesh = adAdmitMesh dec
       , dvAdmittedOff = Set.size (adSelected dec)
       , dvBudget = [ p | p <- adBudgetPre dec, not (Set.member p frustumSet), not (Set.member p resolved) ] }

{-# NOINLINE admitDecideOldCopy #-}
admitDecideOldCopy
  :: [AvCand] -> Double -> Word32 -> Word32 -> Word32
  -> Set.Set LLUUID -> Set.Set LLUUID -> (Int, Int, Int)
  -> Set.Set LLUUID -> Set.Set LLUUID -> DecideView
admitDecideOldCopy cands0 combinedPressure vCap vUsedBytes vtxAtlasMB prevAdmitted owed0
                   (lastBand, relToggles0, restoredCum0) frustumSet resolved =
  DecideView
    { dvCands = map candView cands, dvCounts = (delivered, inFrustumN, complete, held)
    , dvLastMap = lastMap1, dvMB = (dBits aMB, dBits usedVMB), dvNRes = nRes
    , dvRanked = map candView ranked, dvBand = band, dvBandIx = bandIx, dvBandName = bandName
    , dvSel = selectedRoots, dvRestoredN = restoredN, dvOwed = owed1
    , dvToggles = (relToggles1, restoredCum1), dvAdmitMesh = admitMesh, dvAdmittedOff = admittedOff
    , dvBudget = budgetOld }
  where
        -- only avatars that actually have attachment mesh parts
        cands  = [ c | c <- cands0, acNParts c > 0 ]

        delivered  = length cands
        inFrustumN = length (filter acInFrustum cands)
        complete   = length [ () | c <- cands, acResolved c == acNParts c ]
        held       = delivered - complete    -- delivered roots not fully mesh-resident

        -- Update / prune last-seen to the currently-delivered roots.
        !lastMap1 = Map.fromList
          [ (acRoot c, acLastSeen c) | c <- cands ]

        -- N_res ceiling from atlas headroom below the admission band.
        aMB      = if avatarClosureEnabled
                     then fromIntegral vCap / (1024*1024)
                     else fromIntegral vtxAtlasMB :: Double
        usedVMB  = fromIntegral vUsedBytes / (1024*1024) :: Double
        headMB   = max 0 (admitOpenBand * aMB - usedVMB)
        perAvMB  = if combinedPressure < lodStepBand then perAvMeshHighMB else perAvMeshMedMB
        nMesh    = floor (headMB / perAvMB) :: Int
        nCap     = min nCapAbs (floor (aMB / 24) :: Int)
        !nRes    = max 0 (min nMesh nCap)

        -- Off-frustum admission candidates: not complete AND has >=1 part outside
        -- the frustum (covers both fully-off-frustum and straddle, E14).
        offCands = [ c | c <- cands, acResolved c /= acNParts c, not (acAllIn c) ]

        -- Score: finish-started first (resolved>0), then more-complete, then
        -- most-recently-seen, then nearest.
        scoreCmp a b =
          compare (acResolved b > 0, progress b, acLastSeen b, negate (acDistSq b))
                  (acResolved a > 0, progress a, acLastSeen a, negate (acDistSq a))
        progress c = if acNParts c == 0 then 0
                     else fromIntegral (acResolved c) / fromIntegral (acNParts c) :: Double
        ranked = sortBy scoreCmp offCands

        -- Pressure-band admission (§2.1; the decision is Viewer.Frame.AvatarAdmitSelect, pure + QuickChecked):
        --   < 0.80  : fill the N_res ceiling by rank, +hysteresis for prev admits
        --   [.80,.92): HOLD — keep prev admits that are still candidates; [P1] + dropped OWED admits, best rank
        --              first, while the selection is < N_res (restore OFF: add none, the old latch)
        --   >= 0.92 : release (empty) — the grace valve wins
        band = admitBand admitOpenBand graceHiWater combinedPressure
        (selectedRoots, restoredN) =
          selectAdmits admitRestoreEnabled rankHyst band nRes (map acRoot ranked) prevAdmitted owed0
        -- [P1] owed = admitted once, still delivered, not yet complete (a completed or departed root drops out)
        !owed1 = updateOwed (Set.fromList [ acRoot c | c <- cands, acResolved c /= acNParts c ]) owed0 selectedRoots
        bandIx = case band of { BandFill -> 0; BandHold -> 1; BandRelease -> 2 } :: Int
        !relToggles1 = relToggles0 + (if lastBand >= 0 && (lastBand == 2) /= (bandIx == 2) then 1 else 0)
        !restoredCum1 = restoredCum0 + restoredN

        !admitMesh = Set.fromList
          [ p | c <- ranked, Set.member (acRoot c) selectedRoots, p <- acParts c ]
        admittedOff = Set.size selectedRoots
        bandName = case band of { BandFill -> "fill"; BandHold -> "hold"; BandRelease -> "release" } :: String

        budgetOld = [ p | c <- ranked, not (Set.member (acRoot c) selectedRoots), p <- acParts c
          , not (Set.member p frustumSet), not (Set.member p resolved) ]

-- ── The producer ─────────────────────────────────────────────────────────────

-- | Compute + publish the off-frustum avatar admit set for this frame. Called on
-- the render thread from the frame loop, BEFORE 'requestAssetDownloads' so the
-- mesh pump consumes it same-frame. Throttled to 'avComputeEvery'; between runs
-- the previously-published admit set persists (same cadence as frustum residency).
computeAvatarAdmit
  :: Map.Map Word32 SceneObject   -- ^ objectsRaw (full localID → SceneObject)
  -> [SceneObject]                -- ^ delivered avatar roots (acrAvatars)
  -> Map.Map LLUUID Float         -- ^ distMap (asset UUID → squared distance from camera)
  -> (Float, Float, Float)        -- ^ camera SL position (fallback scoring centre)
  -> Int                          -- ^ frameCount
  -> IO ()
computeAvatarAdmit objectsRaw avatars distMap (camX, camY, camZ) frameCount = do
  shown <- readIORef bannerShownRef
  unless shown $ do
    writeIORef bannerShownRef True
    putStrLn $ "[AVLOAD] mode="
            ++ (if avloadEnabled then "ON (default)" else "OFF (opt-out)")
            ++ " env=OPENGIRL_AVLOAD nCapAbs=" ++ show nCapAbs
            ++ " admitBand=" ++ show admitOpenBand
            ++ " graceHiWater=" ++ show graceHiWater
            ++ " closure=" ++ show avatarClosureEnabled
            ++ " admitJournal=" ++ show admitJournalEnabled
            ++ " restore=" ++ show admitRestoreEnabled
            ++ " every=" ++ show avComputeEvery
            ++ " pin=PIN_RENDER"
    putStrLn $ "[AVADM] mode="
            ++ (if avadmActive then "ON (default)" else if AF.avadmEnabled then "OFF (fp not engine-owned)" else "OFF (opt-out)")
            ++ " env=OPENGIRL_AVADM fpRelocate=" ++ show (fromEnum FS.fpRelocateOn)
            ++ " pin=PIN_RENDER"
    hFlush stdout
  when (avloadEnabled && frameCount `mod` avComputeEvery == 0) $ do
    splitStart <- getMonotonicTimeNSec
    -- Live engine state (render-thread snapshot getters; cheap, idempotent).
    -- [AV-ADM] the engine arm builds neither Haskell set (the engine reads resolved + fp itself).
    (frustumSet0, resolved0) <- if avadmActive then pure (Set.empty, Set.empty) else snapRefSets
    splitSnap <- getMonotonicTimeNSec
    atStats   <- rendererGetAtlasUsageStats
    frameStats <- rendererGetFrameStats
    (heapMB, budgetMB, vtxAtlasMB, _idxAtlasMB, _flags) <- readVramScale

    let vCap = ausVertexCapacity atStats
        iCap = ausIndexCapacity atStats
        vRatio = if vCap > 0
                 then fromIntegral (ausVertexUsedBytes atStats) / fromIntegral vCap
                 else 0 :: Double
        iRatio = if iCap > 0
                 then fromIntegral (ausIndexUsedBytes atStats) / fromIntegral iCap
                 else 0 :: Double
        atlasPressure = max vRatio iRatio
        vramBud = fromIntegral (fsVramBudgetDeviceMB frameStats) :: Double
        vramUse = fromIntegral (fsVramUsageDeviceMB frameStats) :: Double
        vramRatio = if vramBud > 0 then vramUse / vramBud else 0
        !combinedPressure = max atlasPressure vramRatio

    splitGroupsStart <- getMonotonicTimeNSec
    -- Avatar-unit grouping: one pass over objectsRaw builds parentLID → child
    -- mesh UUIDs; each root's parts are its attachment children's meshes.
    let directMeshByParent = foldl'
          (\ !m so -> case soMeshID so of
              Just mid | soParentID so /= 0 && not (isNull mid) ->
                Map.insertWith (++) (soParentID so) [mid] m
              _ -> m)
          Map.empty (Map.elems objectsRaw)
        -- Full linkset ownership: direct-parent completion missed nested mesh
        -- parts and removed their admission/protection before they could load.
        fullMeshGroups = if avatarClosureEnabled
          then avatarMeshGroups
            (Map.map (\so -> (soParentID so, soPCode so == llPcodeAvatar)) objectsRaw)
            [ (soLocalID so, mid) | so <- Map.elems objectsRaw
                                , Just mid <- [soMeshID so], not (isNull mid) ]
          else directMeshByParent

    childMeshByParent <- if not (admitJournalEnabled && avatarClosureEnabled)
      then pure fullMeshGroups
      else do
        pending <- consumeAvatarAdmitSnapshot objectsRaw
        cached <- readIORef admitJournalRef
        let (next, _, _, _) = case (cached,pending) of
              (Just old, Just ids) ->
                let (v,c,n)=AJ.updateJournal (\lid -> admitNode <$> Map.lookup lid objectsRaw) ids old
                in (v,c,n,False)
              _ -> (AJ.rebuildJournal (Map.map admitNode objectsRaw), Map.size objectsRaw, Map.size objectsRaw, True)
            groups = AJ.journalGroups next
        _ <- evaluate (Map.foldl' (\n parts -> n + length parts) (0 :: Int) groups)
        writeIORef admitJournalRef (Just next)
        pure groups
    _ <- evaluate (Map.foldl' (\n parts -> n + length parts) (0 :: Int) childMeshByParent)
    splitGroups <- getMonotonicTimeNSec
    lastMap0 <- readIORef avatarLastFrustumRef

    let avs = [ av | av <- avatars, soPCode av == llPcodeAvatar ]
        partsOf av = Map.findWithDefault [] (soLocalID av) childMeshByParent
        -- distance: prefer any part's distMap value; else camera→root.
        dPartOf parts = minimum' [ realToFrac d | p <- parts, Just d <- [Map.lookup p distMap] ]
        dRootOf av = let dx = realToFrac (soPosX av) - realToFrac camX
                         dy = realToFrac (soPosY av) - realToFrac camY
                         dz = realToFrac (soPosZ av) - realToFrac camZ
                     in dx*dx + dy*dy + dz*dz :: Double
        candFrom av parts (nParts, nRes', inFr, allIn) distSq =
          let root  = soFullID av
              lastSeen = if inFr then frameCount
                                 else Map.findWithDefault (minBound `div` 2) root lastMap0
          in AvCand root parts nParts nRes' inFr allIn lastSeen distSq
        -- The pre-AV-ADM candidate (baa0569a3 :381-:398): every per-part test in Haskell.
        mkCandWith res fs av =
          let parts = partsOf av
          in candFrom av parts (AF.avadmRowRef res fs parts) (maybe (dRootOf av) id (dPartOf parts))
        -- [AV-ADM] engine arm: acDistSq holds the camera→root fallback; 'engOffFix' completes it for the
        -- off-frustum candidates only (scoreCmp over them is its only reader).
        engOffFix c = c { acDistSq = maybe (acDistSq c) id (dPartOf (acParts c)) }

    (engOk, pushedNow) <- if avadmActive then avadmSync childMeshByParent avs else pure (False, False)
    (frustumSet, resolved) <- if avadmActive && not engOk then snapRefSets else pure (frustumSet0, resolved0)
    let !useEng = avadmActive && engOk
    splitPush <- getMonotonicTimeNSec
    (cands0, engParts) <- if useEng
      then do
        (rows, t) <- AF.avadmStats (map soLocalID avs) 0
        pure (zipWith (\av row -> candFrom av (partsOf av) row (dRootOf av)) avs rows, t)
      else pure (map (mkCandWith resolved frustumSet) avs, 0)
    -- [AV-ADM R1] cand= : force every candidate (strict fields = every per-part test / every engine row).
    _ <- evaluate (foldl' (\n c -> c `seq` n + 1) (0 :: Int) cands0)
    splitCand <- getMonotonicTimeNSec

    prevAdmitted <- readIORef admitPrevRef
    owed0 <- readIORef admitOwedRef
    (lastBand, relToggles0, restoredCum0) <- readIORef admitBandRef
    let inputs = AdmitInputs
          { aiPressure = combinedPressure, aiVCap = vCap, aiVUsed = ausVertexUsedBytes atStats
          , aiVtxAtlasMB = vtxAtlasMB, aiPrev = prevAdmitted, aiOwed = owed0
          , aiLastBand = lastBand, aiRelToggles = relToggles0, aiRestoredCum = restoredCum0 }
        dec = admitDecide inputs (if useEng then engOffFix else id) cands0
        cands = adCands dec
        delivered  = length cands
        inFrustumN = length (filter acInFrustum cands)
        complete   = length [ () | c <- cands, acResolved c == acNParts c ]
        held       = delivered - complete    -- delivered roots not fully mesh-resident
        !lastMap1 = adLastMap dec
        !nRes = adNRes dec
        aMB = adAMB dec
        usedVMB = adUsedVMB dec
        band = adBand dec
        selectedRoots = adSelected dec
        !owed1 = adOwed dec
        bandIx = adBandIx dec
        !relToggles1 = adRelToggles dec
        !restoredCum1 = adRestoredCum dec
        !admitMesh = adAdmitMesh dec
        admittedOff = Set.size selectedRoots
        bandName = case band of { BandFill -> "fill"; BandHold -> "hold"; BandRelease -> "release" } :: String

    -- [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness list: per off-frustum unresolved part of every
    -- candidate this pass did not select. [AV-ADM] engine arm: the same two predicates as one bits call.
    budgetList <- if useEng
      then do
        let pre = adBudgetPre dec
        bits <- AF.avadmPartBits pre
        pure [ p | (p, b) <- zip pre bits, b .&. 3 == 0 ]
      else pure [ p | p <- adBudgetPre dec, not (Set.member p frustumSet), not (Set.member p resolved) ]

    writeIORef avatarLastFrustumRef lastMap1
    writeIORef admitPrevRef selectedRoots
    writeIORef admitOwedRef owed1
    writeIORef admitBandRef (bandIx, relToggles1, restoredCum1)
    setAvatarAdmitSet admitMesh
    -- [MUDDY F1] the pump's avatar lane marker: every delivered avatar not yet mesh-complete, in or off the frustum
    -- (the admit set above is off-frustum only and empty past the 0.92 valve, exactly where the pump pauses).
    -- Replaced whole each pass, so a completed or departed avatar leaves it here; forced by the setter.
    let !owedParts = MPB.owedPartSet [ (acResolved c, acNParts c, acParts c) | c <- cands ]
    setAvatarOwedPartSet owedParts
    -- [M6k-W2 lane M 10-02] PRESSURE LOADGATE witness: log each REFUSAL, per off-frustum unresolved part of every
    -- candidate this pass did not select, under the budget that refused it (the 0.92 release valve, the [0.80, 0.92)
    -- hold, the VRAM-derived N_res ceiling). In-frustum parts are the pump's decision, not this one.
    noteMeshBudget (case band of { BandRelease -> bdAdmitRelease; BandHold -> bdAdmitHold; BandFill -> bdAdmitNres })
      budgetList

    splitEnd <- getMonotonicTimeNSec

    when (TPH.telDueIn 8 120 3 frameCount) $ do
      let ms a b = show (fromIntegral (b-a) / 1000000 :: Double)
          -- [AV-ADM R1] the reference mkCand's Haskell Set/Map lookups: per root with parts, nParts (resolved)
          -- + nParts (distMap) + any/all over fp, which together stop within nParts + 1 (exact unless the
          -- root straddles the frustum; `mixed` counts those).
          partsN = sum (map acNParts cands0)
          lookupsN = sum [ 3 * acNParts c + 1 | c <- cands ]
          mixedN = length [ () | c <- cands, acInFrustum c, not (acAllIn c) ]
      putStrLn $ "[ADMIT-SPLIT] f=" ++ show frameCount
              ++ " snap=" ++ ms splitStart splitSnap
              ++ " groups=" ++ ms splitGroupsStart splitGroups
              ++ " rank=" ++ ms splitGroups splitEnd
              ++ " state=" ++ ms splitSnap splitGroupsStart
              ++ " push=" ++ ms splitGroups splitPush
              ++ " cand=" ++ ms splitPush splitCand
              ++ " sel=" ++ ms splitCand splitEnd
              ++ " parts=" ++ show partsN
              ++ " lookups=" ++ show lookupsN
              ++ " mixed=" ++ show mixedN
              ++ " engParts=" ++ show engParts
              ++ " pushed=" ++ show (fromEnum pushedNow)
              ++ " arm=" ++ (if useEng then "eng" else "ref")
      putStrLn $ "[AVRESIDENT] f=" ++ show frameCount
              ++ " delivered=" ++ show delivered
              ++ " inFrustum=" ++ show inFrustumN
              ++ " admittedOff=" ++ show admittedOff
              ++ " admitMesh=" ++ show (Set.size admitMesh)
              ++ " complete=" ++ show complete
              ++ " held=" ++ show held
              ++ " owedParts=" ++ show (Set.size owedParts)   -- [MUDDY F1] the pump's avatar lane marker
              ++ " nRes=" ++ show nRes
              ++ " pressure=" ++ showD2 combinedPressure
              ++ " vtxAtlasMB=" ++ show vtxAtlasMB
              ++ " allocCapMB=" ++ show (round aMB :: Int)
              ++ " usedVMB=" ++ show (round usedVMB :: Int)
              ++ " heapMB=" ++ show heapMB
              ++ " budgetMB=" ++ show budgetMB
              ++ " band=" ++ bandName
              ++ " owed=" ++ show (Set.size owed1)
              ++ " restoredCum=" ++ show restoredCum1
              ++ " relToggles=" ++ show relToggles1
              ++ " restore=" ++ show (fromEnum admitRestoreEnabled)
      hFlush stdout

-- ── helpers ─────────────────────────────────────────────────────────────────────

readVramScale :: IO (Word32, Word32, Word32, Word32, Word32)
readVramScale = do
  cached <- readIORef vramScaleCacheRef
  case cached of
    Just t -> pure t
    Nothing -> allocaBytes 20 $ \p -> do
      let pTot = p                 :: Ptr Word32
          pBud = p `plusPtr` 4     :: Ptr Word32
          pVtx = p `plusPtr` 8     :: Ptr Word32
          pIdx = p `plusPtr` 12    :: Ptr Word32
          pFlg = p `plusPtr` 16    :: Ptr Word32
      c_av_renderer_vram_scale pTot pBud pVtx pIdx pFlg
      t <- peek pTot; b <- peek pBud; v <- peek pVtx; i <- peek pIdx; f <- peek pFlg
      let tup = (t, b, v, i, f)
      -- Only cache a plausible (non-zero atlas) read; a pre-device 0 must not stick.
      when (v > 0) $ writeIORef vramScaleCacheRef (Just tup)
      pure tup

minimum' :: [Double] -> Maybe Double
minimum' [] = Nothing
minimum' xs = Just (fold1' min xs)
  where fold1' f (y:ys) = foldl' f y ys
        fold1' _ []     = error "minimum': unreachable"
{-# INLINE minimum' #-}

showD2 :: Double -> String
showD2 x = let n = round (x * 100) :: Int in show (fromIntegral n / 100 :: Double)
