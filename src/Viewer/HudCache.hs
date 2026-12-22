{-# LANGUAGE BangPatterns #-}
-- | HUD local cache — persists each attached HUD's linkset state (colours,
-- textures-by-UUID, geometry, per-face TE) to disk so a HUD renders instantly
-- and completely on relog/TP, without waiting for the sim to re-deliver the
-- child prims (which it inconsistently does — the "root arrives, children never
-- come" delivery hole).  Sibling to 'Viewer.AvatarAttachmentCache' but scoped to
-- SELF HUDs (attach points 31-38) and keyed per HUD root CONTENT, not per
-- avatar: attachment fullIDs CHURN on every relog (live-verified, design §4b),
-- so files are named by 'rootContentKey' — a hash of the root's re-rez-invariant
-- shape/state fields — and the record fullIDs inside a file are per-session
-- topology only (parent chains + synthetic identity).
--
-- Records are the "color orange" representation: a 'Viewer.AvatarCache.CachedAttachment'
-- per prim (~2 KB, textures held as UUID references only — the J2C bytes already
-- persist under @cache/textures/@).  The codec is the SAME "BGAC" codec
-- ('putCA'/'getCA') under a distinct "BGHC" container magic — reusing it avoids
-- format drift; do NOT duplicate it.
--
-- == Lifecycle
--   1. 'newHudCache'            — one per session, keyed by the agent UUID.
--   2. 'hudCacheTick'           — once per frame on the RENDER thread:
--        * INJECT  — a HUD root newly seen in @hudResolved@ (fire-once per root
--                    fullID per session/TP-era) loads its content-keyed .bin and
--                    injects ALL cached children as synthetics — ONLY if the root
--                    has ZERO real children in the scene (cached fullIDs are
--                    stale, so per-prim presence-diffing is meaningless; any real
--                    child means the sim is delivering and owns the linkset).
--        * YIELD   — sim-truth-wins: the moment any REAL child (lid below the
--                    synthetic range) lands under a root we injected for, expire
--                    ALL our synthetics for that root (verified-removal queue)
--                    and never re-inject for it this era.
--        * GRACE   — if ~20 s pass with the avatar resolved but the sim still
--                    delivered NO root for a cached HUD (zero-delivery relog, so
--                    the INJECT trigger can never fire), scan hudcache/ on disk
--                    and inject the FULL linkset (root as a synthetic parented to
--                    the avatar).  Reconcile hands the children back to the real
--                    root if it later arrives; a genuinely-detached root is
--                    tombstoned (file flags bit0) so it never ghosts again.
--        * PERSIST — group @hudResolved@ by root, fingerprint the linkset, and
--                    write the .bin once it has been stable for 3 s.  KEEP-RICHER:
--                    never overwrite a file with FEWER records than it holds (the
--                    sim's kill bursts eroded a 4-record file to 2 — high-water
--                    semantics; only the tombstone path may shrink).
--        * TEXPIN  — publish the set of HUD-referenced texture UUIDs so the
--                    texture cache can force full-res + protect them.
--   3. 'hudCacheClearInjected'  — at TP-complete: re-arm injection so the next
--                                 root re-arrival re-runs the diff.
--   4. 'hudCachePinnedTextures' — read the published pin set (texture cache).
--
-- == Threading / project hard rules (READ before editing)
--   * Everything here runs on the RENDER thread (injection, decode, pin
--     publication, every IORef below) EXCEPT the disk calls. There is no
--     'forkIO' of scene work (CLAUDE.md hard rule) and no UDP-thread hook:
--     @hudResolved@/@objectsRaw@ already reflect every TE change the store applied.
--   * DISK, off hs-render (lane-HPSCENE 2026-12-13, Envy ACCEPT, class (b)):
--     writes and deletes are queued on "Viewer.SmallFileWriter" (FREE); file
--     reads and the grace-scan listing go to "Viewer.HudCacheRead"'s reader thread
--     under PIN_SOLE_FORCER(hudcache-read) — the domain claim and its proof are in
--     that module's header. A memo miss REQUESTS a read and returns; the reply is
--     drained at the top of a later tick ('drainReads'), judged by
--     'RD.readVerdict' (generation tag + memo / disk-op-version recheck, PIN_SEQ),
--     decoded here and put in the memo; the waiting root injects on that tick.
--     No disk call remains on hs-render in this module.
--   * Every injected 'SceneObject' is force-evaluated (WHNF of its lazy list/map
--     fields) BEFORE 'sceneInsert' — the GHC optimistic-blackholing AV defense
--     that 'Viewer.AvatarAttachmentCache' also performs.
--   * Synthetic LocalIDs start at 0xFFE80000 — inside the >=0xFFE00000 range
--     (so the detach sweep + drainExpireQueue fullID-verify + acSyntheticMap
--     KillObject expiry all cover them), 512 k above the two existing synthetic
--     producers (acSyntheticBase / ssSyntheticCounter, both 0xFFE00000) so their
--     dozens-per-TP allocations never overlap ours.
--   * INJECT-BEFORE-PERSIST ordering is load-bearing: persist only writes for
--     roots ALREADY in the injected set, so a partial (root-only, pre-injection)
--     linkset can never overwrite a good cached file — the synthetics fill the
--     set before the 3 s settle window can close.
--
-- Feature is ON by default; @OPENGIRL_HUDCACHE=0@ is the only opt-out.
module Viewer.HudCache
  ( HudCache
  , newHudCache
  , hudCacheTick
  , hudCacheClearInjected
  , hudCachePinnedTextures
  , hudCacheEnabled   -- [SEAL] forced + witnessed by OpenGirl.hs right after a sealed replay opens
  ) where

import Viewer.LaunchManifest (maskUuidsIn)
import Control.Exception (try, evaluate, SomeException)
import Control.Monad (when, unless, forM_, filterM, foldM)
import Data.Bits (xor, (.&.))
import Data.Char (isHexDigit)
import Data.IORef
import Data.List (foldl', partition, isSuffixOf)
import Data.Maybe (isNothing)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import Data.Word (Word8, Word32, Word64)
import Numeric (showHex, readHex)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import Data.Binary.Get (Get, runGetOrFail, getWord32le)
import Data.Binary.Put (Put, runPut, putWord32le)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Linear (M44)

import LLCommon.UUID (LLUUID(..), uuidToString, uuidBytes, notNull, nullUUID)
import LLPrimitive.TextureEntry (LLTextureEntry(..))
import Viewer.SceneTypes (SceneObject(..), VolumeParams(..))
import qualified Viewer.OraclePhase as OPh
import Viewer.SceneFFI (sceneRestoreCachedAttachment, scenePartShelterIsSynthetic)
import Viewer.Skeleton (isHUDAttachment)
import Viewer.AvatarCache (CachedAttachment(..), putCA, getCA)
import Viewer.AvatarAttachmentCache (AttachmentCache(..), expireByFullID)
import Viewer.HudPredict (hudPredictLearn, hudPredictClear)
import qualified Viewer.SafeFile as SF
import qualified Viewer.SmallFileWriter as SFW
import qualified Viewer.HudCacheRead as RD
import Viewer.HudKill
  ( HudKillState, emptyHudKill, hudKillPendingCount, hudKillPendingKeys, HudKillStep(..), hudKillStep
  , hudKillEnabled, hudKillDrain, hudKillNoteSelfDetach, hudTombstoneNext )
import GHC.Clock (getMonotonicTime)

-- ============================================================
-- Env opt-out (ON by default; NOINLINE unsafePerformIO like hudDiagEnabled)
-- ============================================================

-- | OPENGIRL_HUDCACHE=0 disables the whole tick.  Anything else (unset,
-- "1", …) leaves the feature ON — it is opt-OUT, never opt-in.
{-# NOINLINE hudCacheEnabled #-}
hudCacheEnabled :: Bool
hudCacheEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_HUDCACHE"

-- ============================================================
-- State
-- ============================================================

-- | Per-session HUD cache.  Every field is render-thread-only; no cross-thread
-- sharing, so plain 'IORef's suffice.
data HudCache = HudCache
  { hcAgentUUID   :: !LLUUID
    -- ^ Self agent UUID — the on-disk namespace (hudcache/<agent>/…) and the
    --   parent UUID stored for HUD root records.
  , hcInjectedRef :: !(IORef (Set LLUUID))
    -- ^ HUD root fullIDs whose injection pass has already fired this
    --   session/TP-era.  Cleared by 'hudCacheClearInjected'.
  , hcMemoRef     :: !(IORef (Map Word64 (Maybe (Word32, Word32, [CachedAttachment]))))
    -- ^ Memoized file loads keyed by CONTENT key ('rootContentKey' — survives
    --   fullID churn across TP-eras/relogs and dedupes two lids of the same HUD).
    --   @Just (rootState, flags, recs)@ = loaded, @Just Nothing@ = file absent/
    --   rejected.  @flags@ bit0 = tombstone (a root the user genuinely detached —
    --   must never grace-inject).  Also the cached-record half of the pin set.
  , hcSettleRef   :: !(IORef (Map Word64 (Word64, UTCTime)))
    -- ^ Per-CONTENT-key settle tracker: (current fingerprint, stable-since).
  , hcWrittenRef  :: !(IORef (Map Word64 Word64))
    -- ^ Per-CONTENT-key last-DISPOSITIONED fingerprint (written, or skipped by
    --   the keep-richer gate — suppresses both re-writes and re-prints).
  , hcSynthRef    :: !(IORef Word32)
    -- ^ Next synthetic LocalID (partition base 0xFFE80000).
  , hcPinnedRef   :: !(IORef (Set LLUUID))
    -- ^ Published HUD texture UUIDs to pin/prioritize.
  , hcAbsentRef   :: !(IORef (Map LLUUID Int))
    -- ^ Per-injected-root consecutive absent-from-scene scan count (mod-30
    --   cadence).  2 consecutive absences (~1 s) = detached → un-inject so a
    --   same-session re-attach re-runs the fill diff and the pin set shrinks.
  , hcAvSinceRef  :: !(IORef (Maybe UTCTime))
    -- ^ First slow-path tick time with @avLID /= 0@ — the grace-window origin.
    --   Reset to Nothing by 'hudCacheClearInjected' so a TP re-arms the window.
  , hcScannedRef  :: !(IORef Bool)
    -- ^ Whether the once-per-era disk-directory grace scan already ran.  Reset
    --   by 'hudCacheClearInjected'.
  , hcGraceRootsRef :: !(IORef (Map LLUUID Word32))
    -- ^ Grace-injected (ghost) root fullID -> its SYNTHETIC root lid.
    --   Distinguishes our ghost roots (content-match handoff / skip-tombstone)
    --   from real detached roots.  Reset on TP.
  , hcKeyOfRootRef :: !(IORef (Map LLUUID Word64))
    -- ^ Live/ghost root fullID (session identity) -> its content key (durable
    --   identity).  The bridge between per-session maps and content-keyed disk
    --   state.  Reset on TP.
  , hcOwnedRef    :: !(IORef (Map LLUUID [LLUUID]))
    -- ^ Root fullID -> the record fullIDs WE injected for it (children only for
    --   a real root-arrival injection; root included for a grace ghost) — the
    --   exact set sim-truth-wins expiry must remove.  Reset on TP.
  , hcYieldedRef  :: !(IORef (Set LLUUID))
    -- ^ Root fullIDs yielded to the sim this era (a real child arrived under
    --   them) — never re-inject for these.  Cleared by 'hudCacheClearInjected'.
  , hcSessRootKeyRef :: !(IORef (Map LLUUID Word64))
    -- ^ HUD-KILL TOMBSTONE ("Viewer.HudKill"): every REAL self HUD root fullID
    --   seen this SESSION -> its content key.  Attachment fullIDs survive a
    --   region change, so unlike 'hcKeyOfRootRef' this is NOT reset on TP: it is
    --   how a kill that lands right after a TP resolves to the file to tombstone.
  , hcKillStateRef :: !(IORef (HudKillState LLUUID))
    -- ^ Pending sim kills of self HUD roots (render thread only).
    -- [HUDCACHE-RD] async reads ("Viewer.HudCacheRead"). All render-thread-only;
    -- the reader thread never sees these, only the POD tag a request carries.
  , hcSessionId   :: !Int
    -- ^ 'RD.hcrNewSession': the session half of every read's generation tag.
  , hcEpochRef    :: !(IORef Int)
    -- ^ TP epoch, bumped by 'hudCacheClearInjected' (A2: a read asked before a
    --   TP is dropped at drain).
  , hcAvRef       :: !(IORef Word32)
    -- ^ This tick's self avatar LocalID (the avatar half of the tag).
  , hcKeyVerRef   :: !(IORef (Map Word64 Int))
    -- ^ Per content key: disk-op version, bumped by EVERY write and delete of the
    --   key's file (A1: a read asked before the op is dropped at drain).
  , hcReqSeqRef   :: !(IORef Int)
    -- ^ Request number (pairs a reply with its in-flight entry).
  , hcInFlightRef :: !(IORef (Map Word64 (RD.ReadTag, ReadWant)))
    -- ^ One file read in flight per content key, and who asked.
  , hcListFlightRef :: !(IORef (Maybe RD.ReadTag))
    -- ^ The grace scan's directory listing, while in flight.
  , hcTombWaitRef :: !(IORef (Map Word64 LLUUID))
    -- ^ Sim-kill tombstones waiting for their file read (key -> killed root).
    --   NOT reset on TP: the kill obligation outlives the era (as hcSessRootKeyRef).
  , hcGraceWaitRef :: !(IORef (Set Word64))
    -- ^ Content keys the grace listing found, waiting for their read / the slow
    --   tick. Reset on TP (the grace scan is per era).
  }

-- | Who asked for a file read: decides at drain whether the reply is still wanted.
data ReadWant
  = WantInject !LLUUID   -- ^ 'injectRoot' for this root fullID
  | WantTomb             -- ^ 'tombstoneKilled' (key in 'hcTombWaitRef')
  | WantGrace            -- ^ the grace scan (key in 'hcGraceWaitRef')

{-# INLINE newHudCache #-}
newHudCache :: LLUUID -> IO HudCache
newHudCache agentUUID = do
 sid <- RD.hcrNewSession
 HudCache agentUUID
  <$> newIORef Set.empty      -- hcInjectedRef
  <*> newIORef Map.empty      -- hcMemoRef
  <*> newIORef Map.empty      -- hcSettleRef
  <*> newIORef Map.empty      -- hcWrittenRef
  <*> newIORef 0xFFE80000     -- hcSynthRef
  <*> newIORef Set.empty      -- hcPinnedRef
  <*> newIORef Map.empty      -- hcAbsentRef
  <*> newIORef Nothing        -- hcAvSinceRef
  <*> newIORef False          -- hcScannedRef
  <*> newIORef Map.empty      -- hcGraceRootsRef
  <*> newIORef Map.empty      -- hcKeyOfRootRef
  <*> newIORef Map.empty      -- hcOwnedRef
  <*> newIORef Set.empty      -- hcYieldedRef
  <*> newIORef Map.empty      -- hcSessRootKeyRef
  <*> newIORef emptyHudKill   -- hcKillStateRef
  <*> pure sid                -- hcSessionId
  <*> newIORef 0              -- hcEpochRef
  <*> newIORef 0              -- hcAvRef
  <*> newIORef Map.empty      -- hcKeyVerRef
  <*> newIORef 0              -- hcReqSeqRef
  <*> newIORef Map.empty      -- hcInFlightRef
  <*> newIORef Nothing        -- hcListFlightRef
  <*> newIORef Map.empty      -- hcTombWaitRef
  <*> newIORef Set.empty      -- hcGraceWaitRef

-- | Re-arm injection (TP-complete): the scene clear wipes synthetics, so the
-- next root re-arrival must re-run the diff.  The grace window (avSince / scanned
-- / grace-roots) also re-arms so a post-TP zero-delivery re-runs the disk scan,
-- and yielded / owned / key-of-root reset (all keyed by fullIDs the new era may
-- not reuse).  Memo / settle / written / synth counter are intentionally retained
-- (content-keyed, so they stay valid across eras; the counter keeps partitioning
-- the lid range).
{-# INLINE hudCacheClearInjected #-}
-- | Consecutive absent-from-scene scans before an injected root is treated as
-- detached (un-injected AND permanently tombstoned on disk).
--
-- Was 2. Two is a fine hysteresis against a one-frame snapshot flap, but this
-- decision writes a PERMANENT on-disk marker that survives restarts and stops the
-- HUD ever grace-injecting again -- so the cost of a false positive is not "a
-- brief flicker", it is "the user's HUD is dead until someone edits a cache file".
-- An inference that expensive needs more than two samples. Paired with the
-- post-TP settle gate at the sweep, which is what actually caused the false
-- positives (2026-08-02).
detachAbsenceScans :: Int
detachAbsenceScans = 4

hudCacheClearInjected :: HudCache -> IO ()
hudCacheClearInjected hc = do
  writeIORef (hcInjectedRef hc)   Set.empty
  -- ⭐ hcAbsentRef WAS MISSING FROM THIS RESET (2026-08-02) -- the one per-era,
  -- fullID-keyed map that survived a teleport while its six siblings below were
  -- all cleared. A root already absent once BEFORE the TP kept that count, so the
  -- first scan after landing could reach the threshold immediately and tombstone
  -- it with no post-TP grace at all.
  writeIORef (hcAbsentRef hc)     Map.empty
  writeIORef (hcAvSinceRef hc)    Nothing
  writeIORef (hcScannedRef hc)    False
  writeIORef (hcGraceRootsRef hc) Map.empty
  writeIORef (hcKeyOfRootRef hc)  Map.empty
  writeIORef (hcOwnedRef hc)      Map.empty
  writeIORef (hcYieldedRef hc)    Set.empty
  -- [HUDCACHE-RD] A new era: every read asked before this point is dropped at
  -- drain (epoch half of the tag); the grace wait and listing are per era. The
  -- in-flight file reads stay listed until their (dropped) replies drain, so a
  -- key is never read twice at once. The tombstone waits outlive the era.
  modifyIORef' (hcEpochRef hc) (+ 1)
  writeIORef (hcGraceWaitRef hc)  Set.empty
  writeIORef (hcListFlightRef hc) Nothing
  -- Prediction state is lid-keyed and lids churn across the TP scene clear.
  hudPredictClear

-- | HUD texture UUIDs the caller should pin (force discard 0, sharpen, protect
-- from VRAM-pressure eviction).  Pure read of the published set.
{-# INLINE hudCachePinnedTextures #-}
hudCachePinnedTextures :: HudCache -> IO (Set LLUUID)
hudCachePinnedTextures hc = readIORef (hcPinnedRef hc)

-- ============================================================
-- Per-frame tick (render thread only)
-- ============================================================

-- | Once per frame: inject missing HUD child prims, persist settled linksets,
-- and republish the pinned-texture set.  @avLID@ is the self avatar's real
-- LocalID (0 = not resolved yet → bail).  Bails entirely when disabled.
{-# INLINABLE hudCacheTick #-}
hudCacheTick
  :: HudCache
  -> AttachmentCache
  -> Map Word32 SceneObject
  -> [(SceneObject, M44 Float, (Float, Float, Float), Float)]  -- ^ hudResolved
  -> Word32   -- ^ self avatar LocalID (0 = unknown yet)
  -> Int      -- ^ frameCount
  -> IO ()
hudCacheTick hc attachCache objectsRaw hudResolved avLID frameCount =
  when (hudCacheEnabled && avLID /= 0) $ do
    -- [HUDCACHE-RD] Drain the reader's replies FIRST, so a root whose file read
    -- completed injects on this tick (below), and finish any sim-kill tombstone
    -- that was waiting for its file. Free while nothing is in flight.
    writeIORef (hcAvRef hc) avLID
    RD.hcrNoteRenderThread
    filledInject <- drainReads hc
    retryTombs hc attachCache
    -- CLICK-FLIP learning + server reconciliation (Viewer.HudPredict): every
    -- frame over the frame's HUD prims — observes distinct TE states per face
    -- and lets a fresh server TE clear/overrule a live prediction.  Reads the
    -- UNPATCHED hudResolved (the overlay applies inside HudRender only), so
    -- server truth and prediction never contaminate each other.
    hudPredictLearn [ so | (so, _, _, _) <- hudResolved ]
    -- FAST PATH (every frame): HUD roots visible in hudResolved — injects the
    -- moment a root lands, no mod-30 latency.  This list is behind the hudRes
    -- max-scale >= 0.02 gate, so it MISSES a root that is sub-2cm on all three
    -- axes (tiny invisible mount prims — red-team-confirmed class); the mod-30
    -- scene scan below is the authoritative catch-all for those.
    let fastRoots = [ so
                    | (so, _, _, _) <- hudResolved
                    , isHUDAttachment (soState so)
                    , soParentID so == avLID ]

    -- INJECTION — fire-once per root fullID until un-injected (detach) or
    -- 'hudCacheClearInjected' (TP).
    injected0 <- readIORef (hcInjectedRef hc)
    let newFast = [ so | so <- fastRoots
                       , not (Set.member (soFullID so) injected0) ]
    forM_ newFast $ \rootSO ->
      injectRoot hc attachCache objectsRaw rootSO

    -- SLOW PATH (mod-30, ~0.5 s): scene-derived root set + detach un-injection
    -- + persist + pin republication.
    --
    -- PHASE (v2, 2026-08-06): the residue is 'OPh.phHudCacheSlow' = 27, not 0.
    -- The CADENCE IS UNCHANGED -- still exactly once per 30 render frames, doing
    -- exactly the same work. Only the frame it lands on moves. It was on residue
    -- 0, where the two Map.elems objectsRaw traversals below (the whole 12-15k
    -- scene map) stacked with the mod-8, mod-60, mod-120 and mod-240 layers; this
    -- block is the largest single attributable component of that stack, measured
    -- at sceneMs +14.76 ms on the mod-30 class. See Viewer.OraclePhase region C.
    -- OPENGIRL_PHASE_STAGGER=0 collapses it back to 0 (control arm).
    if frameCount `mod` 30 == OPh.phHudCacheSlow
      then do
        -- getCurrentTime only inside this branch (grace-window + persist reuse it).
        now <- getCurrentTime
        -- Authoritative HUD-root set from the SCENE, not the rendered list —
        -- catches sub-scale-gate roots the fast path can never see.
        let sceneRoots = [ so | so <- Map.elems objectsRaw
                              , isHUDAttachment (soState so)
                              , soParentID so == avLID ]
            liveRootFids = Set.fromList (map soFullID sceneRoots)
            -- Whole-scene fullID -> lid (lazy: forced only by the grace scan +
            -- reconcile below, so free on the common no-grace slow tick).
            liveIdMap = Map.fromList
              [ (soFullID o, soLocalID o)
              | o <- Map.elems objectsRaw, notNull (soFullID o) ]
        -- HUD-KILL TOMBSTONE (lane B 2026-10-01): learn every REAL self HUD
        -- root's content key for the session, then decide the sim kills the UDP
        -- thread queued (PIN_RENDER; "Viewer.HudKill" rule).  Runs BEFORE the
        -- grace scan below so a detached root is tombstoned before it can be
        -- grace-injected.
        when hudKillEnabled $ do
          realRoots <- filterM (fmap not . scenePartShelterIsSynthetic . soLocalID) sceneRoots
          forM_ realRoots $ \so -> do
            let key = rootContentKey (mkCA so (hcAgentUUID hc))
            modifyIORef' (hcSessRootKeyRef hc) (Map.insert (soFullID so) key)
            untombstoneLive hc so key
          hudKillTick hc attachCache liveIdMap
        injected1 <- readIORef (hcInjectedRef hc)
        forM_ [ so | so <- sceneRoots
                   , not (Set.member (soFullID so) injected1) ] $ \rootSO ->
          injectRoot hc attachCache objectsRaw rootSO
        -- GRACE window: arm on the first avatar-resolved slow tick; once ~20 s
        -- elapse without the sim delivering a root (the fast/slow root-arrival
        -- trigger can never fire on ZERO delivery), scan hudcache/ on disk and
        -- inject the full linkset (root as a synthetic parented to the avatar).
        avSinceM <- readIORef (hcAvSinceRef hc)
        avSince  <- case avSinceM of
                      Just t  -> pure t
                      Nothing -> writeIORef (hcAvSinceRef hc) (Just now) >> pure now
        scanned <- readIORef (hcScannedRef hc)
        when (not scanned && diffUTCTime now avSince >= 20.0) $ do
          writeIORef (hcScannedRef hc) True
          graceScan hc   -- asks the reader for the listing; 'drainReads' takes it
        -- Grace-inject every listed key whose file is in the memo by now (the
        -- rest are read first). Free while the grace wait is empty.
        graceTick hc attachCache liveIdMap avLID
        -- SIM-TRUTH-WINS reconcile: yield any injected-for root that now has a
        -- REAL child, and hand ghost linksets off to content-matched real roots
        -- (cheap: O(#roots we injected for), a no-op until an injection fires).
        reconcileSimTruth hc attachCache objectsRaw liveIdMap
        -- DETACH un-injection: an injected root absent from the scene for 2
        -- consecutive scans (~1 s hysteresis against snapshot flap) was
        -- detached — un-mark it so (a) a same-session re-attach re-runs the
        -- fill diff (no TP required) and (b) its cached-record textures leave
        -- the pin set (otherwise a session-long full-res pin leak).
        injected2 <- readIORef (hcInjectedRef hc)
        absent0   <- readIORef (hcAbsentRef hc)
        -- ⭐ POST-TP SETTLE GATE (2026-08-02). The INJECTION path above already
        -- waits 20 s after an era begins before it trusts a zero-delivery scene
        -- ("the fast/slow root-arrival trigger can never fire on ZERO delivery").
        -- The DETACH path had no such gate and ran from the first scan after a
        -- teleport -- so a HUD whose objects had not been re-delivered yet was
        -- read as "detached" and TOMBSTONED, permanently, on disk. That is the
        -- teleport-into-a-busy-region failure yeuph hit repeatedly at FSI.
        -- An absence during repopulation is not evidence of a detach; it is
        -- evidence that repopulation has not finished.
        -- NOTE the threshold stays a SINGLE gate rather than "un-inject early,
        -- tombstone later": un-injecting removes the root from hcInjectedRef, so
        -- it leaves `gone` and the counter stops. A higher tombstone threshold
        -- could never be reached. Raising the one threshold is the honest change.
        let settled = diffUTCTime now avSince >= 20.0
            gone    = Set.filter (`Set.notMember` liveRootFids) injected2
            absent1 = if settled
                        then Map.fromList [ (fid, 1 + Map.findWithDefault 0 fid absent0)
                                          | fid <- Set.toList gone ]   -- reset on re-presence
                        else Map.empty   -- still repopulating: count nothing
            (expired, keep) = Map.partition (>= detachAbsenceScans) absent1
        -- [HUDABSENT] WITNESS (2026-08-02, temporary). Two speculative fixes have
        -- now failed to hold, so stop inferring and record the state that drives
        -- this decision: which root, its running absence count, whether the
        -- post-TP window had settled, and how big the live-root and injected sets
        -- were at that moment. Only fires while something is actually missing, so
        -- it is silent in normal operation. DELETE once the cause is known.
        unless (Set.null gone) $
          forM_ (Set.toList gone) $ \fid ->
            putStrLn $ "[HUDABSENT] root=" ++ take 8 (uuidToString fid)
                    ++ " count=" ++ show (Map.findWithDefault 0 fid absent1)
                    ++ "/" ++ show detachAbsenceScans
                    ++ " settled=" ++ show settled
                    ++ " liveRoots=" ++ show (Set.size liveRootFids)
                    ++ " injected=" ++ show (Set.size injected2)
                    ++ " avLID=" ++ show avLID
        writeIORef (hcAbsentRef hc) keep
        unless (Map.null expired) $ do
          modifyIORef' (hcInjectedRef hc) (`Set.difference` Map.keysSet expired)
          putStrLn $ "[HUDCACHE] un-inject " ++ show (Map.size expired)
                   ++ " detached root(s); re-attach re-fills"
          hFlush stdout
          -- TOMBSTONE: a REAL root that got detached/killed (NOT one of our grace
          -- ghosts) must never grace-inject on a future login — rewrite its file
          -- with flags bit0 SET.  A grace ghost that expired (KillObject on the
          -- synthetic) is just dropped; its file is left untouched.  Either way,
          -- expire any synthetics we still own for it (verified removal — a no-op
          -- if the detach sweep already took them) and drop the fullID bookkeeping.
          graceRoots <- readIORef (hcGraceRootsRef hc)
          memo       <- readIORef (hcMemoRef hc)
          keyOf      <- readIORef (hcKeyOfRootRef hc)
          forM_ (Map.keys expired) $ \fid -> do
            _ <- expireOwned hc attachCache fid
            modifyIORef' (hcKeyOfRootRef hc) (Map.delete fid)
            unless (Map.member fid graceRoots) $
              case Map.lookup fid keyOf >>= \k -> (,) k <$> Map.lookup k memo of
                Just (key, Just (rootState, _flags, recs)) -> do
                  writeHudFile hc key rootState 1 recs   -- flags bit0 = tombstone
                  putStrLn $ "[HUDCACHE] tombstone root="
                           ++ take 8 (uuidToString fid) ++ " (detached)"
                  hFlush stdout
                _ -> pure ()                             -- no file: nothing to mark
        -- PERSIST — reuse this scan's timestamp.
        persistRoots hc objectsRaw hudResolved avLID now
        -- TEXPIN — cached-record contribution restricted to currently-attached
        -- injected roots (liveRootFids).
        updatePinned hc liveRootFids hudResolved
      else
        -- Pin same-frame after a fast-path injection (rare: root arrival) so
        -- freshly-cached textures don't wait for the next mod-30 window.  The
        -- scene scan for the attached-root set only runs on this rare event.
        -- [HUDCACHE-RD] Also when a root's file read was accepted this tick: the
        -- fast path above already injected the roots it can see; a sub-2cm root
        -- (never in hudResolved) injects here instead of on the next slow tick.
        unless (null newFast && not filledInject) $ do
          let sceneRootsF = [ so | so <- Map.elems objectsRaw
                                 , isHUDAttachment (soState so)
                                 , soParentID so == avLID ]
              liveRootFids = Set.fromList (map soFullID sceneRootsF)
          when filledInject $ do
            injectedF <- readIORef (hcInjectedRef hc)
            forM_ [ so | so <- sceneRootsF
                       , not (Set.member (soFullID so) injectedF) ] $ \rootSO ->
              injectRoot hc attachCache objectsRaw rootSO
          updatePinned hc liveRootFids hudResolved

-- ============================================================
-- Injection
-- ============================================================

-- | Root arrival: compute the root's CONTENT key, load that file (memoized) and
-- inject ALL its cached children as synthetics under the live root — cached
-- fullIDs are stale (relog churn), so per-prim presence-diffing is meaningless.
-- Gated on ZERO children: any prim already under this root (real = sim is
-- delivering and owns the linkset; synthetic = the TP restore filled it) means
-- skip entirely, or the HUD doubles.  A same-content grace ghost yields FIRST
-- (its synthetics carry the SAME stale record fullIDs — they must leave
-- acSyntheticMap before this pass registers the fresh lids).  Marks the root
-- injected regardless of file presence so the pass never re-fires until
-- 'hudCacheClearInjected'.
injectRoot :: HudCache -> AttachmentCache -> Map Word32 SceneObject -> SceneObject -> IO ()
injectRoot hc attachCache objectsRaw rootSO = do
  let !rootFullID = soFullID rootSO
      !key        = rootContentKey (mkCA rootSO (hcAgentUUID hc))
  modifyIORef' (hcKeyOfRootRef hc) (Map.insert rootFullID key)
  -- Memoized load by CONTENT key (Just loaded / Just Nothing). A miss asks the
  -- reader thread for the file and returns WITHOUT marking the root injected:
  -- the fast / slow paths call again every tick, and the call after the reply
  -- drains finds the memo filled ([HUDCACHE-RD]; one tick later than the old
  -- synchronous read, which held the frame on the drive instead).
  memo <- readIORef (hcMemoRef hc)
  case Map.lookup key memo of
    Nothing       -> requestRead hc key (WantInject rootFullID)
    Just mRecords -> injectRootLoaded hc attachCache objectsRaw rootSO key mRecords

-- | 'injectRoot' once the root's file is in the memo.
injectRootLoaded
  :: HudCache -> AttachmentCache -> Map Word32 SceneObject -> SceneObject -> Word64
  -> Maybe (Word32, Word32, [CachedAttachment]) -> IO ()
injectRootLoaded hc attachCache objectsRaw rootSO key mRecords = do
  let !rootFullID = soFullID rootSO
      !rootLID    = soLocalID rootSO
      !rootState  = soState rootSO
  -- Mark injected regardless of whether a file existed.
  modifyIORef' (hcInjectedRef hc) (Set.insert rootFullID)
  -- GHOST HANDOFF: a grace ghost with this content key IS this HUD, injected
  -- blind — expire its whole synthetic linkset (verified removal) before any
  -- new registration under the real root.
  graceRoots <- readIORef (hcGraceRootsRef hc)
  keyOf      <- readIORef (hcKeyOfRootRef hc)
  forM_ [ gfid | gfid <- Map.keys graceRoots
               , gfid /= rootFullID
               , Map.lookup gfid keyOf == Just key ] $ \gfid -> do
    _ <- expireOwned hc attachCache gfid
    modifyIORef' (hcInjectedRef hc) (Set.delete gfid)
    modifyIORef' (hcKeyOfRootRef hc) (Map.delete gfid)
    putStrLn $ "[HUDCACHE] reconcile root=" ++ take 8 (uuidToString gfid)
             ++ ": real root arrived, re-parenting children"
    hFlush stdout
  yielded <- readIORef (hcYieldedRef hc)
  case mRecords of
    _ | Set.member rootFullID yielded -> pure ()   -- yielded to sim this era
    Nothing -> pure ()                             -- no cache file yet
    Just (_st, _fl, records)
      | (rootRec:children) <- records -> do
          -- ZERO-CHILDREN gate: any prim whose parent chain reaches this root —
          -- real (sim is delivering; it owns the linkset) or synthetic (the TP
          -- attachment restore already filled it) — means injecting our stale
          -- copy would double the HUD.  Cached fullIDs can't presence-diff this.
          let reaches d o
                | soParentID o == rootLID = True
                | d <= (0 :: Int)         = False
                | otherwise = case Map.lookup (soParentID o) objectsRaw of
                    Just p  -> reaches (d - 1) p
                    Nothing -> False
              hasChild = any (\o -> soLocalID o /= rootLID && reaches 64 o)
                             (Map.elems objectsRaw)
          if hasChild
            then do
              putStrLn $ "[HUDCACHE] inject root=" ++ take 8 (uuidToString rootFullID)
                       ++ " skipped (root already has children; sim/restore owns it)"
              hFlush stdout
            else do
              -- Inject ALL cached children; topology resolves through the FILE's
              -- (stale, internally-consistent) fullIDs, seeded root-record->live lid.
              let seed = Map.singleton (caFullID rootRec) rootLID
              nid0 <- readIORef (hcSynthRef hc)
              let (assigned, _umap, nid1, skipped) = assignMissingLayered children seed nid0
              unless (null assigned) $ do
                writeIORef (hcSynthRef hc) nid1
                -- Build synthetics with the live root's state (attach point may
                -- have moved between sessions), force-eval each, then insert.
                objs <- mapM (\(ca, lid, pid) -> buildHudSO ca lid pid rootState) assigned
                restored <- mapM (\(so, (ca, _, _)) -> do
                  let parent = if caParentFullID ca == caFullID rootRec
                                 then rootFullID else caParentFullID ca
                  lid <- sceneRestoreCachedAttachment so parent
                  pure (caFullID ca, lid)) (zip objs assigned)
                -- Register for KillObject-driven expiry + verified removal, and
                -- record ownership for sim-truth-wins yield.
                let synthMap = Map.fromList [(fid, lid) | (fid, lid) <- restored, lid /= 0]
                modifyIORef' (acSyntheticMap attachCache) (Map.union synthMap)
                modifyIORef' (hcOwnedRef hc)
                  (Map.insert rootFullID (Map.keys synthMap))
              putStrLn $ "[HUDCACHE] inject root=" ++ take 8 (uuidToString rootFullID)
                       ++ " +" ++ show (length assigned) ++ " synthetics (key "
                       ++ keyHex key ++ ", file " ++ show (length records) ++ " records)"
              when (skipped > 0) $
                putStrLn $ "[HUDCACHE] inject root=" ++ take 8 (uuidToString rootFullID)
                         ++ " skipped " ++ show skipped ++ " unresolvable records"
              hFlush stdout
      | otherwise -> pure ()   -- empty file — nothing to inject

-- | Assign synthetic LocalIDs to missing records, resolving parents LAYER BY
-- LAYER (like 'Viewer.AvatarAttachmentCache.assignChildren'): a record is only
-- assigned once its parent is already resolvable (root real lid, a present real
-- prim, or a previously-assigned synthetic).  Returns
-- @(assigned [(record, synthLid, parentLid)], final resolution map, next lid,
--   count skipped as unresolvable)@.
assignMissingLayered
  :: [CachedAttachment]
  -> Map LLUUID Word32   -- ^ seed resolution map (fullID -> lid)
  -> Word32              -- ^ next synthetic lid
  -> ([(CachedAttachment, Word32, Word32)], Map LLUUID Word32, Word32, Int)
assignMissingLayered missing0 seed0 nid0 = go missing0 seed0 nid0 []
  where
    go remaining umap nid acc =
      let (resolvable, unresolved) =
            partition (\ca -> Map.member (caParentFullID ca) umap) remaining
      in if null resolvable
           then (reverse acc, umap, nid, length unresolved)  -- orphans: skip
           else let (acc', umap', nid') = foldl' step (acc, umap, nid) resolvable
                in go unresolved umap' nid' acc'
    step (acc, umap, nid) ca =
      let !lid  = nid
          !pid  = Map.findWithDefault 0 (caParentFullID ca) umap  -- guaranteed present
          umap' = Map.insert (caFullID ca) lid umap
      in ((ca, lid, pid) : acc, umap', nid + 1)

-- | Build a synthetic 'SceneObject', force-evaluating its lazy list/map fields
-- (WHNF) before returning — the GHC optimistic-blackholing AV defense that
-- precedes every 'sceneInsert' in this codebase.
buildHudSO :: CachedAttachment -> Word32 -> Word32 -> Word8 -> IO SceneObject
buildHudSO ca lid pid overrideState = do
  let !so = toSceneObjectHud ca lid pid overrideState
  _ <- evaluate (length (soTextureIDs so))
  _ <- evaluate (length (soFaceData so))
  _ <- evaluate (Map.size (soRenderMaterials so))
  _ <- evaluate (Map.size (soGLTFOverrides so))
  pure so

-- | Reconstruct a 'SceneObject' from a cached record with given LocalID /
-- ParentID, OVERRIDING @soState@ with the live root's state.  Local copy of
-- 'Viewer.AvatarAttachmentCache.toSceneObject' (sound is zeroed — accepted, a
-- real arrival restores it).
toSceneObjectHud :: CachedAttachment -> Word32 -> Word32 -> Word8 -> SceneObject
toSceneObjectHud ca lid pid st = SceneObject
  { soReflectionExtraParams = Nothing
  , soTextureAnimBlock = Nothing
  , soParticleBlock = Nothing -- cached attachments do not observe a particle field
  , soHoverText = Nothing
  , soLocalID         = lid
  , soFullID          = caFullID ca
  , soPCode           = caPCode ca
  , soMaterial        = caMaterial ca
  , soClickAction     = caClickAction ca
  , soState           = st          -- live root's state, NOT caState
  , soParentID        = pid
  , soUpdateFlags     = caUpdateFlags ca
  , soScaleX          = caScaleX ca
  , soScaleY          = caScaleY ca
  , soScaleZ          = caScaleZ ca
  , soPosX            = caPosX ca
  , soPosY            = caPosY ca
  , soPosZ            = caPosZ ca
  , soRotX            = caRotX ca
  , soRotY            = caRotY ca
  , soRotZ            = caRotZ ca
  , soRotW            = caRotW ca
  , soVelX            = 0
  , soVelY            = 0
  , soVelZ            = 0
  , soAngVelX         = 0
  , soAngVelY         = 0
  , soAngVelZ         = 0
  , soVolume          = caVolume ca
  , soTextureIDs      = caTextureIDs ca
  , soFaceData        = caFaceData ca
  , soMeshID          = caMeshID ca
  , soIsSculpt        = caIsSculpt ca
  , soSculptID        = caSculptID ca
  , soSculptType      = caSculptType ca
  , soRenderMaterials = caRenderMaterials ca
  , soGLTFOverrides   = caGLTFOverrides ca
  , soSoundUUID       = Nothing
  , soSoundGain       = 0
  , soSoundFlags      = 0
  , soSoundRadius     = 0
  }

-- ============================================================
-- Grace injection + sim-truth-wins reconciliation
-- ============================================================

-- | HUD-KILL TOMBSTONE drain (slow tick, render thread). Take the kills the UDP
-- thread queued, probe ONLY the pending + newly killed fullIDs for real
-- (non-synthetic) residency -- a grace ghost carries the same fullID, so a
-- numeric lid test is not enough -- and run the "Viewer.HudKill" rule.
hudKillTick :: HudCache -> AttachmentCache -> Map LLUUID Word32 -> IO ()
hudKillTick hc attachCache liveIdMap = do
  new0 <- hudKillDrain
  st0  <- readIORef (hcKillStateRef hc)
  unless (null new0 && hudKillPendingCount st0 == 0) $ do
    known <- readIORef (hcSessRootKeyRef hc)
    now   <- getMonotonicTime
    let new        = [ (LLUUID b, t) | (b, t) <- new0 ]
        knownSet   = Map.keysSet known
        newSelf    = [ fid | (fid, _) <- new, Set.member fid knownSet ]
        candidates = Set.toList (Set.fromList (hudKillPendingKeys st0 ++ newSelf))
    liveL <- filterM (\fid -> case Map.lookup fid liveIdMap of
                               Just lid -> not <$> scenePartShelterIsSynthetic lid
                               Nothing  -> pure False) candidates
    let HudKillStep st1 tombs cancs _ignored =
          hudKillStep now knownSet (Set.fromList liveL) new st0
    writeIORef (hcKillStateRef hc) st1
    forM_ newSelf $ \fid ->
      putStrLn $ "[HUDKILL-TOMB] pending root=" ++ take 8 (uuidToString fid)
               ++ " (self HUD root killed by the sim; deciding)"
    forM_ cancs $ \fid ->
      putStrLn $ "[HUDKILL-TOMB] cancel root=" ++ take 8 (uuidToString fid)
               ++ " (re-delivered or never removed)"
    forM_ tombs $ \fid ->
      forM_ (Map.lookup fid known) (tombstoneKilled hc attachCache fid)
    unless (null newSelf && null cancs && null tombs) (hFlush stdout)

-- | LIVE WINS ('hudTombstoneNext'): a REAL self HUD root in the scene whose content
-- key is tombstoned (the user wears it again: a server re-send / re-attach) clears
-- the tombstone at once, file and memo, keeping the file's own records. The
-- tombstone only ever gates the grace-inject; this keeps a persisted one from
-- hiding a worn HUD on a later zero-delivery login. Memo-only check (no disk IO)
-- unless the flag is actually set.
untombstoneLive :: HudCache -> SceneObject -> Word64 -> IO ()
untombstoneLive hc so key = do
  memo <- readIORef (hcMemoRef hc)
  case Map.lookup key memo of
    Just (Just (st, flags, recs))
      | let tomb = (flags .&. 1) /= 0
      , tomb && not (hudTombstoneNext tomb True False) -> do   -- live: the rule clears it
          writeHudFile hc key st 0 recs
          putStrLn $ "[HUDCACHE] untombstone root=" ++ take 8 (uuidToString (soFullID so))
                   ++ " key=" ++ keyHex key ++ " (live root: the HUD is worn again)"
          hFlush stdout
    _ -> pure ()

-- | A confirmed sim detach of a self HUD root: tombstone its content-keyed file
-- (so the grace scan never re-injects it; a live re-attach clears it), expire
-- any grace ghost already injected for that key this era, and hand the detached
-- linkset to [SELFCHECK] so its high-waters drop.
--
-- [HUDCACHE-RD] The tombstone rewrites the file's own records, so it needs the
-- file: on a memo miss the kill WAITS ('hcTombWaitRef') and the reader reads it;
-- 'retryTombs' finishes it on the tick the memo fills (normally the next one).
tombstoneKilled :: HudCache -> AttachmentCache -> LLUUID -> Word64 -> IO ()
tombstoneKilled hc attachCache fid key = do
  memo <- readIORef (hcMemoRef hc)
  case Map.lookup key memo of
    Just mLoaded -> tombstoneLoaded hc attachCache fid key mLoaded
    Nothing      -> do
      modifyIORef' (hcTombWaitRef hc) (Map.insert key fid)
      requestRead hc key WantTomb
      putStrLn $ "[HUDCACHE] tombstone root=" ++ take 8 (uuidToString fid)
               ++ " key=" ++ keyHex key ++ " waiting for the file read"

-- | Finish every waiting tombstone whose file is in the memo now; re-ask for the
-- rest (a no-op while a read is in flight). Every tick; free while none wait.
retryTombs :: HudCache -> AttachmentCache -> IO ()
retryTombs hc attachCache = do
  waits <- readIORef (hcTombWaitRef hc)
  unless (Map.null waits) $ do
    memo <- readIORef (hcMemoRef hc)
    forM_ (Map.toList waits) $ \(key, fid) ->
      case Map.lookup key memo of
        Just mLoaded -> do
          modifyIORef' (hcTombWaitRef hc) (Map.delete key)
          tombstoneLoaded hc attachCache fid key mLoaded
        Nothing -> requestRead hc key WantTomb

-- | 'tombstoneKilled' once the key's file is in the memo.
tombstoneLoaded
  :: HudCache -> AttachmentCache -> LLUUID -> Word64
  -> Maybe (Word32, Word32, [CachedAttachment]) -> IO ()
tombstoneLoaded hc attachCache fid key mLoaded = do
  nPrims <- case mLoaded of
    Just (rootState, flags, recs) -> do
      when ((flags .&. 1) == 0) $ writeHudFile hc key rootState 1 recs
      pure (max 1 (length recs))
    Nothing -> pure 1
  keyOf      <- readIORef (hcKeyOfRootRef hc)
  graceRoots <- readIORef (hcGraceRootsRef hc)
  let ghosts = [ g | (g, k) <- Map.toList keyOf, k == key, Map.member g graceRoots ]
  forM_ ghosts $ \g -> do
    _ <- expireOwned hc attachCache g
    modifyIORef' (hcInjectedRef hc) (Set.delete g)
    modifyIORef' (hcKeyOfRootRef hc) (Map.delete g)
  hudKillNoteSelfDetach 1 nPrims
  putStrLn $ "[HUDCACHE] tombstone root=" ++ take 8 (uuidToString fid)
           ++ " key=" ++ keyHex key ++ " prims=" ++ show nPrims
           ++ " ghostsExpired=" ++ show (length ghosts) ++ " (sim kill)"

-- | Expire EVERY synthetic we injected for @fid@ (a real root's injected
-- children, or a grace ghost's root + children) via 'expireByFullID' —
-- render-thread-safe: it only mutates an IORef and enqueues verified removals
-- drained by the existing render-thread 'drainExpireQueue'.  Drops the
-- owned/grace bookkeeping.  Returns how many were queued.
expireOwned :: HudCache -> AttachmentCache -> LLUUID -> IO Int
expireOwned hc attachCache fid = do
  owned <- readIORef (hcOwnedRef hc)
  let fids = Map.findWithDefault [] fid owned
  forM_ fids (expireByFullID attachCache)
  modifyIORef' (hcOwnedRef hc)      (Map.delete fid)
  modifyIORef' (hcGraceRootsRef hc) (Map.delete fid)
  pure (length fids)

-- | Once-per-era disk scan (~20 s after the avatar resolves with the sim still
-- never delivering a root): the root-arrival INJECT trigger cannot fire when the
-- sim delivers ZERO prims, so scan hudcache/<agent>/ directly and grace-inject
-- the full persisted linkset for every content-keyed file on disk.  Legacy
-- fullID-named .bin files (pre-content-key) are purged, not migrated — fullIDs
-- churn every relog, so they can never match again.  All disk IO is try-wrapped
-- (a missing dir / IO error just yields nothing to inject).
--
-- [HUDCACHE-RD] Three steps now, all disk on the reader thread: 'graceScan' asks
-- for the listing; 'graceListed' (at drain) purges legacy names and puts every
-- content key in the grace wait; 'graceTick' (slow tick) grace-injects each key
-- whose file is in the memo and asks the reader for the rest.
graceScan :: HudCache -> IO ()
graceScan hc = do
  inFlight <- readIORef (hcListFlightRef hc)
  when (isNothing inFlight) $ do
    tag <- mkTag hc Nothing
    writeIORef (hcListFlightRef hc) (Just tag)
    RD.hcrSubmit (RD.ReqList tag (hudCacheDir (hcAgentUUID hc)))

-- | The listing arrived and was accepted (hs-render, at drain).
graceListed :: HudCache -> [FilePath] -> IO ()
graceListed hc entries = do
  let dir = hudCacheDir (hcAgentUUID hc)
  forM_ entries $ \name ->
    case binKey name of
      Just key -> modifyIORef' (hcGraceWaitRef hc) (Set.insert key)
      Nothing
        | ".bin" `isSuffixOf` name -> do
            -- [FZ-R1 F3] delete on the SmallFileWriter thread (a missing file is not an error there)
            SFW.swDelete (dir ++ "/" ++ name)
            putStrLn $ "[HUDCACHE] purge legacy file " ++ name
            hFlush stdout
        | otherwise -> pure ()

-- | Slow tick: grace-inject every waiting key whose file is in the memo; ask the
-- reader for the others. Free while the grace wait is empty.
graceTick :: HudCache -> AttachmentCache -> Map LLUUID Word32 -> Word32 -> IO ()
graceTick hc attachCache liveIdMap avLID = do
  waits <- readIORef (hcGraceWaitRef hc)
  unless (Set.null waits) $ do
    memo <- readIORef (hcMemoRef hc)
    forM_ (Set.toList waits) $ \key ->
      case Map.lookup key memo of
        Just mLoaded -> do
          modifyIORef' (hcGraceWaitRef hc) (Set.delete key)
          graceInjectRoot hc attachCache liveIdMap avLID key mLoaded
        Nothing -> requestRead hc key WantGrace

-- | Grace-inject one content-keyed file: load (memoized) and, unless it is
-- tombstoned, already claimed by a live root (its content key is registered in
-- key-of-root), yielded, or its (stale) root fullID somehow already injected /
-- live, inject the FULL linkset — the root as a synthetic parented to the
-- avatar (state := stored header rootState), children resolved layer-by-layer
-- through the file's own fullID topology.  ALL prims (root included) register
-- in 'acSyntheticMap' and 'hcOwnedRef'; the root lands in 'hcGraceRootsRef' so
-- the content-match handoff fires when the real root arrives.
graceInjectRoot
  :: HudCache -> AttachmentCache -> Map LLUUID Word32 -> Word32 -> Word64
  -> Maybe (Word32, Word32, [CachedAttachment]) -> IO ()
graceInjectRoot hc attachCache liveIdMap avLID key mLoaded = do
  injected <- readIORef (hcInjectedRef hc)
  yielded  <- readIORef (hcYieldedRef hc)
  keyOf    <- readIORef (hcKeyOfRootRef hc)
  case mLoaded of
    Just (rootState, flags, records)
      | (flags .&. 1) == 0                        -- not tombstoned
      , key `notElem` Map.elems keyOf             -- no live root already owns this key
      , (rootCa:children) <- records
      , let rootFid = caFullID rootCa
      , not (Set.member rootFid injected)
      , not (Set.member rootFid yielded)
      , not (Map.member rootFid liveIdMap) -> do  -- stale-fullID paranoia
          nid0 <- readIORef (hcSynthRef hc)
          let !rootSynthLid = nid0
              -- File-internal topology only: cached fullIDs are stale, so the
              -- live map can never resolve them — seed is just the root record.
              seed = Map.singleton rootFid rootSynthLid
              (assigned, _umap, nid1, _skipped) =
                assignMissingLayered children seed (nid0 + 1)
          writeIORef (hcSynthRef hc) nid1
          -- Build root + children with the stored header state, force-eval, insert.
          rootObj   <- buildHudSO rootCa rootSynthLid avLID (fromIntegral rootState)
          childObjs <- mapM (\(ca, lid, pid) ->
                              buildHudSO ca lid pid (fromIntegral rootState)) assigned
          restoredRoot <- sceneRestoreCachedAttachment rootObj (hcAgentUUID hc)
          restoredChildren <- mapM (\(so, (ca, _, _)) -> do
            lid <- sceneRestoreCachedAttachment so (caParentFullID ca)
            pure (caFullID ca, lid)) (zip childObjs assigned)
          -- Register ALL synthetics (root included) for KillObject expiry, and
          -- own the whole linkset for sim-truth-wins / handoff expiry.
          let allPairs = filter ((/= 0) . snd) ((rootFid, restoredRoot) : restoredChildren)
          modifyIORef' (acSyntheticMap attachCache) (Map.union (Map.fromList allPairs))
          modifyIORef' (hcOwnedRef hc) (Map.insert rootFid (map fst allPairs))
          when (restoredRoot /= 0) $
            modifyIORef' (hcGraceRootsRef hc) (Map.insert rootFid restoredRoot)
          modifyIORef' (hcKeyOfRootRef hc) (Map.insert rootFid key)
          modifyIORef' (hcInjectedRef hc) (Set.insert rootFid)
          putStrLn $ "[HUDCACHE] grace-inject root=" ++ take 8 (uuidToString rootFid)
                   ++ " " ++ show (1 + length assigned) ++ " prims (sim never delivered)"
          hFlush stdout
    _ -> pure ()   -- absent / rejected / tombstoned / claimed / yielded / empty

-- | Sim-truth-wins (every mod-30 scan, O(#roots we injected for)):
--   (1) YIELD — a REAL child (lid below the synthetic range) now parented to a
--       root we injected for means the sim is delivering: expire ALL our
--       synthetics for that root and never re-inject for it this era.
--   (2) GHOST CONTENT-MATCH (backstop; 'injectRoot' normally hands off at
--       arrival) — a live REAL root whose content key matches a grace ghost's:
--       expire the whole ghost linkset and un-inject the real root so the
--       normal root-arrival logic re-runs next scan (zero-children gate +
--       yielded set still apply).
reconcileSimTruth
  :: HudCache -> AttachmentCache -> Map Word32 SceneObject -> Map LLUUID Word32 -> IO ()
reconcileSimTruth hc attachCache objectsRaw liveIdMap = do
  owned <- readIORef (hcOwnedRef hc)
  unless (Map.null owned) $ do
    graceRoots <- readIORef (hcGraceRootsRef hc)
    keyOf      <- readIORef (hcKeyOfRootRef hc)
    memo       <- readIORef (hcMemoRef hc)
    -- Both allocators can move BELOW the old numeric cutoff. Only native
    -- provenance identifies a wire child. Probe just the HUDs we own here.
    let ownedRootLids = Set.fromList
          [lid | fid <- Map.keys owned, Just lid <- [Map.lookup fid liveIdMap]]
        candidates = [o | o <- Map.elems objectsRaw, Set.member (soParentID o) ownedRootLids]
    realChildren <- filterM (fmap not . scenePartShelterIsSynthetic . soLocalID) candidates
    realRoots <- filterM (fmap not . scenePartShelterIsSynthetic)
      [lid | fid <- Map.keys keyOf, Just lid <- [Map.lookup fid liveIdMap]]
    let realRootLids = Set.fromList realRoots
        realChildParents = Map.fromListWith Set.union
          [(soParentID o, Set.singleton (soFullID o)) | o <- realChildren]
        knownChildren rootFid fids = case Map.lookup rootFid keyOf >>= (`Map.lookup` memo) of
          Just (Just (_, _, records)) -> Set.fromList (fids ++ map caFullID records)
          _ -> Set.fromList fids
        ghostMatch gfid = do
          gkey <- Map.lookup gfid keyOf
          let isRealLive fid = maybe False (`Set.member` realRootLids) (Map.lookup fid liveIdMap)
          case [ fid | (fid, k) <- Map.toList keyOf
                     , k == gkey, fid /= gfid, isRealLive fid ] of
            (realFid:_) -> Just realFid
            []          -> Nothing
    forM_ (Map.toList owned) $ \(rootFid, fids) ->
      case Map.lookup rootFid liveIdMap of
        -- Same-UUID replacements retire individually in the scene transaction.
        -- One delivered button must not expire still-undelivered siblings.
        -- Different UUIDs signal a stale disk linkset from an earlier login.
        Just rootLid | Just children <- Map.lookup rootLid realChildParents
                    , not (Set.null (Set.difference children (knownChildren rootFid fids))) -> do
          n <- expireOwned hc attachCache rootFid
          modifyIORef' (hcYieldedRef hc) (Set.insert rootFid)
          putStrLn $ "[HUDCACHE] yield root=" ++ take 8 (uuidToString rootFid)
                   ++ ": sim delivering real children, expiring "
                   ++ show n ++ " synthetics"
          hFlush stdout
        _ | Map.member rootFid graceRoots
          , Just realFid <- ghostMatch rootFid -> do
              _ <- expireOwned hc attachCache rootFid
              modifyIORef' (hcInjectedRef hc)
                (Set.delete rootFid . Set.delete realFid)
              modifyIORef' (hcKeyOfRootRef hc) (Map.delete rootFid)
              putStrLn $ "[HUDCACHE] reconcile root=" ++ take 8 (uuidToString rootFid)
                       ++ ": real root arrived, re-parenting children"
              hFlush stdout
        _ -> pure ()

-- | "<16-hex-digit>.bin" -> its content key (rejects any other filename).
binKey :: FilePath -> Maybe Word64
binKey name
  | ".bin" `isSuffixOf` name
  , let stem = take (length name - 4) name
  , length stem == 16
  , all isHexDigit stem
  = case readHex stem of
      [(k, "")] -> Just k
      _         -> Nothing
  | otherwise = Nothing

-- ============================================================
-- Persistence (settle-gated write of the live linkset)
-- ============================================================

-- | Group every @hudResolved@ prim under its HUD root, fingerprint each
-- linkset, and write the .bin once the fingerprint has been stable for 3 s.
-- Only roots already in the injected set are considered (inject-before-persist:
-- a partial pre-injection snapshot must never overwrite a good file); grace
-- ghosts are excluded (their linkset IS the file — nothing new to learn).
-- Settle / written / file are all keyed by the root's CONTENT key.  KEEP-RICHER:
-- a snapshot with fewer records than the file never overwrites it (the sim's
-- pathological kill bursts erode delivered children — high-water semantics).
persistRoots
  :: HudCache
  -> Map Word32 SceneObject
  -> [(SceneObject, M44 Float, (Float, Float, Float), Float)]
  -> Word32 -> UTCTime -> IO ()
persistRoots hc objectsRaw hudResolved avLID now = do
  injected   <- readIORef (hcInjectedRef hc)
  graceRoots <- readIORef (hcGraceRootsRef hc)
  let prims = [ so | (so, _, _, _) <- hudResolved ]
      -- Walk soParentID through the live scene to the HUD root (depth-cap 64).
      findRoot :: Int -> SceneObject -> Maybe Word32
      findRoot d so
        | soParentID so == avLID = Just (soLocalID so)   -- a HUD root
        | d <= 0                 = Nothing
        | otherwise = case Map.lookup (soParentID so) objectsRaw of
            Just p  -> findRoot (d - 1) p
            Nothing -> Nothing                            -- parent lid missing: skip
      grouped :: Map Word32 [SceneObject]                -- rootLID -> its prims (incl root)
      grouped = Map.fromListWith (++)
                  [ (rlid, [so]) | so <- prims, Just rlid <- [findRoot 64 so] ]
  forM_ (Map.toList grouped) $ \(rootLID, groupPrims) ->
    case Map.lookup rootLID objectsRaw of
      Nothing     -> pure ()   -- root vanished between grouping and lookup (defensive)
      Just rootSO -> do
        let rootFID = soFullID rootSO
        when (Set.member rootFID injected && not (Map.member rootFID graceRoots)) $ do
          -- Build records, root FIRST; parent stored by UUID (agent UUID for the
          -- root, the parent prim's fullID otherwise) — never by lid.  The root
          -- record comes from objectsRaw (rootSO), NOT the hudResolved group: a
          -- sub-scale-gate root (max scale < 0.02) never enters hudResolved, yet
          -- its record must still lead the file.
          let agentUUID = hcAgentUUID hc
              othersG = filter (\o -> soLocalID o /= rootLID) groupPrims
              ordered = rootSO : othersG
              parentFullID o = case Map.lookup (soParentID o) objectsRaw of
                                 Just p  -> soFullID p
                                 Nothing -> nullUUID
              toRec o
                | soLocalID o == rootLID = mkCA o agentUUID
                | otherwise              = mkCA o (parentFullID o)
              !recs = map toRec ordered
              !key  = rootContentKey (mkCA rootSO agentUUID)   -- == the head record
              !fp   = linksetFingerprint recs
          -- Settle: re-arm on change; disposition once stable >=3s AND fp is new.
          settle <- readIORef (hcSettleRef hc)
          case Map.lookup key settle of
            Nothing ->
              modifyIORef' (hcSettleRef hc) (Map.insert key (fp, now))
            Just (oldFp, since)
              | oldFp /= fp ->
                  modifyIORef' (hcSettleRef hc) (Map.insert key (fp, now))
              | diffUTCTime now since >= 3.0 -> do
                  written <- readIORef (hcWrittenRef hc)
                  when (Map.lookup key written /= Just fp) $ do
                    -- KEEP-RICHER: never shrink the file from a live snapshot
                    -- (only the tombstone path may).  Mark the fp dispositioned
                    -- either way so this prints/decides once per stable state.
                    memo <- readIORef (hcMemoRef hc)
                    let fileN = case Map.lookup key memo of
                                  Just (Just (_, _, mrecs)) -> length mrecs
                                  _                         -> 0
                    if fileN > length recs
                      then do
                        putStrLn $ "[HUDCACHE] keep-richer: file has "
                                 ++ show fileN ++ ", live has "
                                 ++ show (length recs) ++ " — not shrinking"
                        -- A LIVE root means attached, so a tombstone on the
                        -- richer file must still clear (HUD-KILL re-attach):
                        -- rewrite the file's own records with flags = 0.
                        case Map.lookup key memo of
                          Just (Just (mst, mflags, mrecs)) | (mflags .&. 1) /= 0 ->
                            writeHudFile hc key mst 0 mrecs
                          _ -> pure ()
                      -- flags = 0: a live persist means attached — clears any
                      -- old tombstone.
                      else writeHudFile hc key (fromIntegral (soState rootSO)) 0 recs
                    hFlush stdout
                    modifyIORef' (hcWrittenRef hc) (Map.insert key fp)
              | otherwise -> pure ()

-- | 'SceneObject' -> 'CachedAttachment' with an explicit parent UUID (local copy
-- of the 'Viewer.AvatarCache.snapshotAttachments' @toCA@ conversion).
mkCA :: SceneObject -> LLUUID -> CachedAttachment
mkCA so parentFID = CachedAttachment
  { caFullID          = soFullID so
  , caParentFullID    = parentFID
  , caPCode           = soPCode so
  , caMaterial        = soMaterial so
  , caClickAction     = soClickAction so
  , caState           = soState so
  , caUpdateFlags     = soUpdateFlags so
  , caScaleX          = soScaleX so
  , caScaleY          = soScaleY so
  , caScaleZ          = soScaleZ so
  , caPosX            = soPosX so
  , caPosY            = soPosY so
  , caPosZ            = soPosZ so
  , caRotX            = soRotX so
  , caRotY            = soRotY so
  , caRotZ            = soRotZ so
  , caRotW            = soRotW so
  , caVolume          = soVolume so
  , caTextureIDs      = soTextureIDs so
  , caFaceData        = soFaceData so
  , caMeshID          = soMeshID so
  , caIsSculpt        = soIsSculpt so
  , caSculptID        = soSculptID so
  , caSculptType      = soSculptType so
  , caRenderMaterials = soRenderMaterials so
  , caGLTFOverrides   = soGLTFOverrides so
  }

-- | Content-identity key for a HUD root — the on-disk filename.  fullIDs CHURN
-- on every relog (live-verified: the same byte-identical root re-rezzed as two
-- different fullIDs), so the durable identity is a fold over the root's
-- re-rez-invariant fields ONLY: state byte, scale quantized 1/256, mesh/sculpt
-- identity (with distinct absence markers), isSculpt, and every VolumeParams
-- field.  Pos / colors / textures / updateFlags are EXCLUDED (volatile or
-- session-specific — colors are exactly the state being cached).  Children are
-- NOT folded (their pos/scale varies with menu state).  A key collision (two
-- HUDs, same shape) degrades to wrong-file injection, which sim-truth-wins
-- reconciliation self-corrects.  For a live root, convert first: @rootContentKey
-- (mkCA rootSO agent)@ (the parent UUID does not participate).
rootContentKey :: CachedAttachment -> Word64
rootContentKey ca = foldl' mix 5381 fields
  where
    mix !acc v = (acc `xor` v) * 1099511628211          -- FNV-prime xor-mix
    fields =
      [ fromIntegral (caState ca)
      , qs (caScaleX ca), qs (caScaleY ca), qs (caScaleZ ca)
      , mid 0x9E3779B97F4A7C15 (caMeshID ca)            -- absence markers differ so
      , mid 0xC2B2AE3D27D4EB4F (caSculptID ca)          -- Nothing/Nothing ≠ swapped
      , if caIsSculpt ca then 3 else 7
      ] ++ vpFields (caVolume ca)
    qs s = fromIntegral (round (s * 256) :: Int) :: Word64
    -- djb2 over raw UUID bytes (same shape as linksetFingerprint's idH).
    mid absent Nothing  = absent
    mid _      (Just u) =
      BS.foldl' (\a w -> a * 33 + fromIntegral w) (5381 :: Word64) (uuidBytes u)
    -- S8-wire Ints truncated to Word32 first so negatives fold deterministically.
    iw i = fromIntegral (fromIntegral i :: Word32) :: Word64
    vpFields vp =
      [ fromIntegral (vpPathCurve vp),   fromIntegral (vpProfileCurve vp)
      , fromIntegral (vpPathBegin vp),   fromIntegral (vpPathEnd vp)
      , fromIntegral (vpPathScaleX vp),  fromIntegral (vpPathScaleY vp)
      , iw (vpPathShearX vp),            iw (vpPathShearY vp)
      , iw (vpPathTwist vp),             iw (vpPathTwistBegin vp)
      , iw (vpPathRadiusOffset vp)
      , iw (vpPathTaperX vp),            iw (vpPathTaperY vp)
      , fromIntegral (vpPathRevolutions vp)
      , iw (vpPathSkew vp)
      , fromIntegral (vpProfileBegin vp), fromIntegral (vpProfileEnd vp)
      , fromIntegral (vpProfileHollow vp) ]

-- | Fingerprint a HUD linkset.  Content-addressed and ORDER-INDEPENDENT (all
-- per-record contributions xor-combined into a count seed, like the render
-- thread's @hudFP@): grouping order can't flap it.  Folds identity, per-face
-- TE colours + texture UUIDs, quantized pos/scale, and state.
linksetFingerprint :: [CachedAttachment] -> Word64
linksetFingerprint recs = foldl' foldRec (fromIntegral (length recs)) recs
  where
    foldRec !acc ca =
            acc
      `xor` (idH (caFullID ca) * 2654435761)
      `xor` (teFold ca * 40503)
      `xor` posScaleSig ca
      `xor` (fromIntegral (caState ca) * 131)
    -- djb2-style over raw UUID bytes.
    idH u = BS.foldl' (\a w -> a * 33 + fromIntegral w) (5381 :: Word64) (uuidBytes u)
    -- teSig-style (HudRender.hs:464): texture UUID bytes + TE colours *255.
    teFold ca =
      let texH = foldl' (\a u -> a `xor` idH u) 0 (caTextureIDs ca)
          q x  = fromIntegral (round (x * 255) :: Int) :: Word64
          colH = foldl' (\a te ->
                    (a * 1099511628211)
                    `xor` ( q (teColorA te) * 131 + q (teColorR te) * 137
                          + q (teColorG te) * 139 + q (teColorB te) * 149 ))
                  0 (caFaceData ca)
      in texH `xor` (colH * 2246822519)
    -- pos/scale quantized to 1/4096 (server-quantized + deterministic).
    posScaleSig ca =
      let qp v = fromIntegral (round (v * 4096) :: Int) :: Word64
      in    (qp (caPosX ca)   * 73856093)
      `xor` (qp (caPosY ca)   * 19349669)
      `xor` (qp (caPosZ ca)   * 83492791)
      `xor` (qp (caScaleX ca) * 40503)
      `xor` (qp (caScaleY ca) * 32452843)
      `xor` (qp (caScaleZ ca) * 49979687)

-- ============================================================
-- Texture pin publication
-- ============================================================

-- | Republish the pinned-texture set = every non-null texture/sculpt UUID
-- referenced by (a) live @hudResolved@ prims and (b) loaded cached records of
-- injected roots that are CURRENTLY ATTACHED (@attachedRoots@) — a detached
-- HUD's textures must leave the pin (red-team: otherwise they stay force-full-
-- res + eviction-protected until the next TP).  Writes the ref only on change.
updatePinned
  :: HudCache
  -> Set LLUUID   -- ^ fullIDs of HUD roots currently present in the scene
  -> [(SceneObject, M44 Float, (Float, Float, Float), Float)]
  -> IO ()
updatePinned hc attachedRoots hudResolved = do
  memo     <- readIORef (hcMemoRef hc)
  injected <- readIORef (hcInjectedRef hc)
  keyOf    <- readIORef (hcKeyOfRootRef hc)
  let liveTex = Set.fromList
        [ u
        | (so, _, _, _) <- hudResolved
        , u <- soTextureIDs so ++ maybe [] (: []) (soSculptID so)
        , notNull u ]
      cachedRecs =
        [ ca
        | rootFID <- Set.toList (Set.intersection injected attachedRoots)
        , Just key          <- [Map.lookup rootFID keyOf]
        , Just mrecs        <- [Map.lookup key memo]
        , Just (_, _, recs) <- [mrecs]
        , ca <- recs ]
      cachedTex = Set.fromList
        [ u
        | ca <- cachedRecs
        , u <- caTextureIDs ca ++ maybe [] (: []) (caSculptID ca)
        , notNull u ]
      !newSet = Set.union liveTex cachedTex
  cur <- readIORef (hcPinnedRef hc)
  when (newSet /= cur) $ writeIORef (hcPinnedRef hc) newSet

-- ============================================================
-- Disk serialization — "BGHC" container over the shared BGAC record codec
-- ============================================================

hudMagic :: Word32
hudMagic = 0x42474843   -- "BGHC"

-- v2 adds the @flags@ word (bit0 = tombstone) after @rootState@.  'getHudCache'
-- still reads v1 (no flags word) and treats its flags as 0.
hudVersion :: Word32
hudVersion = 2

hudCacheDir :: LLUUID -> FilePath
hudCacheDir agent = "hudcache/" ++ uuidToString agent

-- | 16-hex-digit zero-padded content key — the filename stem 'binKey' parses.
keyHex :: Word64 -> String
keyHex k = let s = showHex k "" in replicate (16 - length s) '0' ++ s

hudCachePath :: LLUUID -> Word64 -> FilePath
hudCachePath agent key = hudCacheDir agent ++ "/" ++ keyHex key ++ ".bin"

putHudCache :: Word32 -> Word32 -> [CachedAttachment] -> Put
putHudCache rootState flags recs = do
  putWord32le hudMagic
  putWord32le hudVersion
  putWord32le rootState
  putWord32le flags
  putWord32le (fromIntegral (length recs))
  mapM_ putCA recs

-- | Returns (rootState, flags, records).  Hard-rejects on magic mismatch and any
-- version other than 1 or 2.  v1 has no @flags@ word — its flags default to 0.
getHudCache :: Get (Word32, Word32, [CachedAttachment])
getHudCache = do
  m <- getWord32le
  if m /= hudMagic
    then fail "bad magic"
    else do
      v <- getWord32le
      if v /= 1 && v /= 2
        then fail ("unsupported version: " ++ show v)
        else do
          rootState <- getWord32le
          flags     <- if v >= 2 then getWord32le else pure 0   -- v1: no flags word
          n <- fromIntegral <$> getWord32le
          recs <- sequence (replicate n getCA)
          pure (rootState, flags, recs)

-- ============================================================
-- [HUDCACHE-RD] Async reads: request (hs-render) -> reader thread -> drain
-- (hs-render). PIN_SOLE_FORCER(hudcache-read): see "Viewer.HudCacheRead".
-- ============================================================

-- | The generation tag for a read asked now: @Just key@ = that key's file,
-- Nothing = the grace listing (key 0, version 0: no file op can move it).
mkTag :: HudCache -> Maybe Word64 -> IO RD.ReadTag
mkTag hc mKey = do
  ep  <- readIORef (hcEpochRef hc)
  av  <- readIORef (hcAvRef hc)
  kv  <- keyVerOf hc mKey
  sq  <- readIORef (hcReqSeqRef hc)
  writeIORef (hcReqSeqRef hc) $! sq + 1
  evaluate (RD.ReadTag (hcSessionId hc) ep av (maybe 0 id mKey) kv sq)

keyVerOf :: HudCache -> Maybe Word64 -> IO Int
keyVerOf _  Nothing    = pure 0
keyVerOf hc (Just key) = Map.findWithDefault 0 key <$> readIORef (hcKeyVerRef hc)

-- | Ask the reader for @key@'s file unless a read of it is already in flight.
requestRead :: HudCache -> Word64 -> ReadWant -> IO ()
requestRead hc key want = do
  inFlight <- readIORef (hcInFlightRef hc)
  unless (Map.member key inFlight) $ do
    tag <- mkTag hc (Just key)
    modifyIORef' (hcInFlightRef hc) (Map.insert key (tag, want))
    RD.hcrSubmit (RD.ReqFile tag (hudCachePath (hcAgentUUID hc) key))

-- | Does the requester still want @key@ (the "root key" half of the A2 check)?
wantedNow :: HudCache -> Word64 -> ReadWant -> IO Bool
wantedNow hc key want = case want of
  WantInject root -> do
    keyOf    <- readIORef (hcKeyOfRootRef hc)
    injected <- readIORef (hcInjectedRef hc)
    pure (Map.lookup root keyOf == Just key && not (Set.member root injected))
  WantTomb  -> Map.member key <$> readIORef (hcTombWaitRef hc)
  WantGrace -> Set.member key <$> readIORef (hcGraceWaitRef hc)

-- | Take every reply the reader has finished (top of the tick). Each is judged by
-- 'RD.readVerdict' against THIS tick's state: accepted file bytes are decoded and
-- put in the memo, an accepted listing fills the grace wait, anything else is
-- dropped (and asked again later if still needed). True when an inject-wanted
-- key was accepted (its root can inject on this tick). Free while nothing is in
-- flight: two IORef reads.
drainReads :: HudCache -> IO Bool
drainReads hc = do
  inFlight0 <- readIORef (hcInFlightRef hc)
  listFl0   <- readIORef (hcListFlightRef hc)
  if Map.null inFlight0 && isNothing listFl0 then pure False else do
    replies <- RD.hcrTake
    foldM drainOne False replies
  where
    -- This tick's view of a reply's key (Nothing = the listing).
    nowFor mKey want = do
      ep   <- readIORef (hcEpochRef hc)
      av   <- readIORef (hcAvRef hc)
      kv   <- keyVerOf hc mKey
      memo <- readIORef (hcMemoRef hc)
      w    <- want
      pure (RD.ReadNow (hcSessionId hc) ep av w (maybe False (`Map.member` memo) mKey) kv)
    say tag ms verdict = do
      onR <- RD.hcrOnRenderCount
      let dropped = verdict /= RD.Accept
      when (dropped || ms >= RD.hcrWarnMs || onR > 0) $ do
        putStrLn $ "[HUDCACHE-RD] key=" ++ keyHex (RD.rtKey tag) ++ " readMs=" ++ show ms
                 ++ " verdict=" ++ (case verdict of RD.Accept -> "accept"; RD.Drop why -> "drop:" ++ why)
                 ++ " onRender=" ++ show onR
        hFlush stdout
    drainOne acc (RD.ResFile tag eBytes ms) = do
      let key = RD.rtKey tag
      inFlight <- readIORef (hcInFlightRef hc)
      case Map.lookup key inFlight of
        Just (t, want) | t == tag -> do
          modifyIORef' (hcInFlightRef hc) (Map.delete key)
          now <- nowFor (Just key) (wantedNow hc key want)
          let verdict = RD.readVerdict now tag
          say tag ms verdict
          if verdict /= RD.Accept then pure acc else do
            -- H2: the reader tells unreadable from absent again; the line is printed HERE (hs-render), never
            -- by the reader. Unreadable is still treated as absent, as before.
            mBytes <- case eBytes of
              Right bs              -> pure (Just bs)
              Left SF.ReadAbsent    -> pure Nothing
              Left (SF.ReadFailed why) -> do
                putStrLn $ "[HUDCACHE] read failed " ++ maskUuidsIn (hudCachePath (hcAgentUUID hc) key) ++ ": " ++ why
                hFlush stdout
                pure Nothing
            loaded <- decodeHudBytes hc key mBytes
            modifyIORef' (hcMemoRef hc) (Map.insert key loaded)
            pure (acc || isInject want)
        _ -> say tag ms (RD.Drop "stray") >> pure acc   -- another session's / a superseded reply
    drainOne acc (RD.ResList tag names ms) = do
      listFl <- readIORef (hcListFlightRef hc)
      if listFl /= Just tag then say tag ms (RD.Drop "stray") >> pure acc else do
        writeIORef (hcListFlightRef hc) Nothing
        now <- nowFor Nothing (readIORef (hcScannedRef hc))
        let verdict = RD.readVerdict now tag
        say tag ms verdict
        -- A dropped listing re-arms the scan (a TP already re-armed it with a
        -- fresh 20 s window; an avatar change without a TP asks again next slow
        -- tick), so the grace scan is never lost for the era.
        if verdict == RD.Accept
          then graceListed hc names
          else writeIORef (hcScannedRef hc) False
        pure acc
    isInject (WantInject _) = True
    isInject _              = False

-- | Decode a content-keyed HUD cache file the reader brought back (hs-render).
-- Corrupt / bad-magic / truncated files are loudly reported, delete-and-ignored,
-- and treated as absent.  Every record is force-evaluated (blackholing defense)
-- before it enters the memo.  Nothing = absent, unreadable, or a queued delete.
decodeHudBytes :: HudCache -> Word64 -> Maybe BS.ByteString
               -> IO (Maybe (Word32, Word32, [CachedAttachment]))
decodeHudBytes _ _ Nothing = pure Nothing
decodeHudBytes hc key (Just bs) = do
  let path = hudCachePath (hcAgentUUID hc) key
  case runGetOrFail getHudCache (LBS.fromStrict bs) of
    Left (_, _, err) -> do
      putStrLn $ "[HUDCACHE] corrupt/bad-magic " ++ maskUuidsIn path ++ ": " ++ err ++ " (deleting)"
      hFlush stdout
      deleteHudFile hc key   -- [FZ-R1 F3] on the SmallFileWriter thread, after any queued save of this path
      pure Nothing
    Right (_, _, (rootState, flags, records)) -> do
      validated <- mapM forceEvalCA records
      let !good = [ ca | Just ca <- validated ]
      _ <- evaluate (length good)
      putStrLn $ "[HUDCACHE] load key=" ++ keyHex key
               ++ " " ++ show (length good) ++ " records"
      hFlush stdout
      pure (Just (rootState, flags, good))

-- | Every write AND delete of a key's file bumps its disk-op version (A1): a
-- read asked before the op is dropped at drain.
bumpKeyVer :: HudCache -> Word64 -> IO ()
bumpKeyVer hc key = modifyIORef' (hcKeyVerRef hc) (Map.insertWith (+) key 1)

-- | Queue the delete of a key's file (SmallFileWriter) and bump its version.
deleteHudFile :: HudCache -> Word64 -> IO ()
deleteHudFile hc key = do
  bumpKeyVer hc key
  SFW.swDelete (hudCachePath (hcAgentUUID hc) key)

-- | Write a settled linkset, then round-trip self-test (decode the SAME bytes,
-- compare record count) — the disk load path had no prior production reader.
-- Refreshes the memo so the pinned-texture set reflects the newest write.
--
-- [SMALLFILE-WRITER] 2026-11-05: the dir creation + file write are ENQUEUED (this runs on hs-render, from the
-- per-frame tick, with no user action). The writer thread does both inside its own 'try' (MkDir), so an
-- ENOSPC/permission/path-conflict IOException still never reaches the render loop; it prints
-- "[SFW] WRITE FAILED <path>" and counts the file lost. The round-trip check decodes the same in-memory bytes as
-- before, and the memo is refreshed at ENQUEUE time: every in-session reader is memo-first (the lookups before each
-- 'requestRead'), so a key whose write is still queued is never read from disk. [HUDCACHE-RD] A read already in
-- flight when this runs is dropped at drain (the memo now holds the key, and 'bumpKeyVer' moved its version, which
-- also covers a ROUNDTRIP FAIL that leaves the memo alone).
writeHudFile :: HudCache -> Word64 -> Word32 -> Word32 -> [CachedAttachment] -> IO ()
writeHudFile hc key rootState flags recs = do
  let path = hudCachePath (hcAgentUUID hc) key
      !bs  = runPut (putHudCache rootState flags recs)
  bumpKeyVer hc key   -- [HUDCACHE-RD] A1: a read of this key asked before now is dropped at drain
  SFW.swReplaceBytes path SFW.MkDir bs
  case runGetOrFail getHudCache bs of
    Right (_, _, (_st, _fl, recs')) | length recs' == length recs -> do
      modifyIORef' (hcMemoRef hc) (Map.insert key (Just (rootState, flags, recs)))
      putStrLn $ "[HUDCACHE] save key=" ++ keyHex key
               ++ " " ++ show (length recs) ++ " prims OK (queued)"
    _ ->
      putStrLn $ "[HUDCACHE] save key=" ++ keyHex key
               ++ " " ++ show (length recs) ++ " prims ROUNDTRIP FAIL (queued)"
  hFlush stdout

-- | Force-evaluate a record's lazy fields to catch lazy-field failures before
-- caching (local copy of 'Viewer.AvatarAttachmentCache.forceEvalCA').
forceEvalCA :: CachedAttachment -> IO (Maybe CachedAttachment)
forceEvalCA ca = do
  result <- try $ do
    _ <- evaluate (caFullID ca)
    _ <- evaluate (caParentFullID ca)
    _ <- evaluate (caPCode ca)
    _ <- evaluate (caMaterial ca)
    _ <- evaluate (caState ca)
    _ <- evaluate (caScaleX ca)
    _ <- evaluate (caPosX ca)
    _ <- evaluate (caRotW ca)
    _ <- evaluate (length (caTextureIDs ca))
    _ <- evaluate (length (caFaceData ca))
    _ <- evaluate (caMeshID ca)
    _ <- evaluate (Map.size (caRenderMaterials ca))
    _ <- evaluate (Map.size (caGLTFOverrides ca))
    pure ca
  case (result :: Either SomeException CachedAttachment) of
    Left _e -> pure Nothing
    Right c -> pure (Just c)
