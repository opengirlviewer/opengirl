{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Viewer.Frame.SelfCheck — @[SELFCHECK]@ v1, the SELF-AVATAR COMPLETENESS
-- witness (2026-07-31).
--
-- == Why this exists
--
-- yeuph reports that after a teleport his own avatar comes back MISSING PIECES
-- — boots gone, skin gone — and that it used to load fine. Every existing
-- witness in this tree counts the WHOLE scene (dc\/sdc, atlas fullCt, texture
-- residency gauges); none can answer the only question that matters here: /is
-- MY avatar still whole?/ A crowd-wide counter cannot see one avatar losing two
-- parts, and the self avatar is the one object whose correct content is
-- IDENTICAL in every region — which makes it the one probe whose loss cannot be
-- explained away as "different venue, different content".
--
-- == What it prints
--
-- Once per 'selfCheckPeriodSec' seconds (default 10), one physical line:
--
-- > [SELFCHECK] t=612.4 f=12345 lid=41283 prims=27 primsHi=27 att=9 attHi=9
-- >   attCacheMesh=12 attCacheRes=12 rig=18 rigHi=18 meshRes=24 meshTot=24
-- >   meshResHi=24 texRes=58 texTot=61 texResHi=61 texFail=0 baked=6 bakedTot=11
-- >   bakedHi=6 bakeCache=6 ready=Y readyWhy=0 dc=3120 sdc=0 sdcEng=812 below=tex
--
-- == FIELD DEFINITIONS — read this before believing any number
--
-- Every field is DERIVED FROM STATE THE VIEWER ALREADY HAS. Where a field has a
-- real denominator it is stated; where it does not, the reference is the
-- SESSION HIGH-WATER (the @*Hi@ fields — the best state this process ever
-- observed) and a loss is a DROP FROM IT. Nothing here is an "expected" count
-- invented by this module: the viewer has no ground truth for what the account
-- is wearing, because that truth lives on the sim and reaches us only as the
-- object stream we are trying to measure.
--
-- [@t@]     Seconds since the first 'runSelfCheck' call (wall clock).
--
-- [@f@]     Render frame counter, for cross-referencing other witnesses.
--
-- [@lid@]   The self avatar's scene localID (@myAvatarLocalIDRef@). __0 means
--           the viewer has not identified its own avatar object at all__ — if
--           this reads 0 post-settle, most other fields below are vacuous and
--           the failure is upstream of anything this module measures.
--
-- [@prims@] Size of the SELF CLOSURE: the avatar object plus every transitive
--           authoritative descendant in the scene store. Transitive because a
--           multi-prim mesh body's child prims parent to the ATTACHMENT ROOT,
--           not to the avatar (a 1-level scan misses them — the same trap
--           documented at "Viewer.Frame.MeshEviction" @closeSelf@). Counts
--           objects the viewer KNOWS ABOUT, not objects it can draw.
--
-- [@att@]   Direct children of the avatar root = distinct ATTACHMENTS currently
--           in the live scene. A boot that is never re-sent after a TP drops
--           this by 1.
--
-- [@attCacheMesh@\/@attCacheRes@] __The strongest boots signal, and the only
--           one with a denominator that survives a teleport.__ @attCacheMesh@ =
--           distinct attachment mesh UUIDs the ATTACHMENT CACHE holds for this
--           agent ('getAvatarAttachmentMeshIds') — the viewer's own record of
--           what was being worn, populated before the TP and not cleared by it.
--           @attCacheRes@ = how many of those meshes are GPU-resident right
--           now. @attCacheRes < attCacheMesh@ post-settle means a mesh the
--           viewer KNOWS is part of this outfit is not loaded. That is a real
--           expectation, not an invented one. Both read 0 until the cache has
--           seen an outfit.
--
-- [@rig@]   Self prims whose mesh is resident AND reports @mbGetIsRigged@ —
--           rigged (skinned) clothing\/body parts as opposed to solid
--           accessories. A prim whose mesh is not resident cannot be
--           classified, so @rig <= meshRes@ by construction.
--
-- [@meshRes@\/@meshTot@] @meshTot@ = self prims carrying a @soMeshID@;
--           @meshRes@ = how many of those meshes are GPU-resident ('peekMesh'
--           non-null = the engine's UUID->handle map has a live buffer).
--           __The MESH-CLASS loss signal.__ A boot still in the object stream
--           whose mesh got evicted and never re-fetched shows as
--           @meshRes < meshTot@ with @prims@\/@att@ steady.
--
-- [@texRes@\/@texTot@] @texTot@ = distinct non-null texture UUIDs referenced by
--           the self closure AFTER baked-sentinel resolution
--           ('resolveBakedTexFromAvatar'); @texRes@ = how many are GPU-resident
--           ('rendererLookupTexture' \/= 'INVALID_TEXTURE' — the post-UPLOAD
--           signal the avatar readiness gate itself trusts).
--           __The TEXTURE-CLASS loss signal.__ Skin going white shows as
--           @texRes < texTot@ with @meshRes == meshTot@.
--
-- [@texFail@] How many of @texTot@ the engine has marked TERMINALLY FAILED
--           (download\/decode definitively gave up). __The discriminator
--           between "evicted" and "broken".__ A protection\/eviction defect
--           gives @texRes < texTot@ with @texFail == 0@: the texture is fine, it
--           is simply not on the GPU any more. A broken asset gives
--           @texFail > 0@. Never read a @texRes@ shortfall as an eviction
--           without checking this field.
--
-- [@baked@\/@bakedTot@] __The SKIN signal, with a fixed real denominator.__
--           SL bakes the body onto 11 canonical TE slots
--           (@8 head, 9 upper, 10 lower, 11 eyes, 19 skirt, 20 hair,
--           40 larm, 41 lleg, 42\/43\/44 aux@); @bakedTot@ is therefore
--           literally 11, not a guess. @baked@ = how many of those slots on the
--           LIVE self avatar object hold a real (non-null, non-sentinel) UUID
--           that is GPU-resident. This is the same fold the @[BASELINE]@ F8
--           dump prints as @GPU baked: N\/11 VALID@ ("Viewer.Frame.HudRender"),
--           reused verbatim so the two witnesses cannot disagree.
--           NOTE: a healthy avatar does NOT read 11\/11 — unworn slots (skirt,
--           the aux slots) are legitimately empty. __Only a DROP is meaningful__,
--           which is what @bakedHi@ is for.
--
-- [@bakeCache@] Count of non-null baked UUIDs cached from @AvatarAppearance@
--           (@ucBakedTexCacheRef@). @AvatarAppearance@ is NOT re-sent after a
--           teleport — there is already a @[TP-BAKED]@ reapply hack at +3 s
--           post-arrival for exactly that reason. @bakeCache@ high while
--           @baked@ has dropped is the signature of the reapply having failed
--           or been undone.
--
-- [@ready@] The viewer's OWN completeness verdict for the self root, read from
--           the production readiness map (@dlbReadyMapRef@, computed by
--           @computeReadyAvatars@): @Y@ ready, @N@ held, @-@ absent from the
--           map (self not in the visible set this frame, or the rigged gate is
--           off). Independent of everything above — a cross-check, not a
--           derivation. It lags by one frame (the readiness pass runs later in
--           the frame than this witness); at a 10 s cadence that is immaterial.
--
-- [@readyWhy@] The readiness blocker mask for the self root
--           (@dlbReadyReasonRef@): __bit 1 = a part's MESH is not resident,
--           bit 2 = a part's BAKED TEXTURE is not uploaded__, @-@ if absent.
--           This is the mesh-vs-texture discrimination the production code
--           already computes; it agrees with @meshRes@\/@texRes@ or one of the
--           two is wrong.
--
-- [@dc@\/@sdc@\/@sdcEng@] Global draw counts — NOT self-specific, included only
--           so this witness can be lined up against the historical @[AUTO-TP]@
--           \/ @[TP-HEALTH]@ notes, which are all denominated in dc\/sdc.
--           __@sdc@ reads ~0 in a production build by design__ (the Haskell
--           skinned emit is deleted under @OPENGIRL_LOOPDELETE@, default ON), so
--           @sdcEng@ ('rendererSceneCommittedSkinnedCount') is the one to read.
--
-- [@below@] Comma-joined short names of the fields strictly below their session
--           high-water (@prims,att,attRes,rig,mesh,tex,baked@), or @-@. A
--           restatement of the numbers, NOT a verdict: it fires legitimately
--           during the re-load after every teleport, when the counts have not
--           climbed back yet. __Only a POST-SETTLE sample means anything.__
--
-- == Limitations, stated plainly
--
--   * __No ground truth for what SHOULD be worn__, except @attCacheMesh@. If
--     the sim never sends the boots object at all, @prims@\/@att@ simply come
--     back lower and this module reports that honestly — it cannot say "a boot
--     is missing", only "there is less of me than there was".
--   * __A high-water is per-process.__ It cannot survive a restart, so an arm
--     that logs in already-degraded reads as clean. A harness must take a
--     PRE-TELEPORT settled sample as its own baseline.
--   * __Residency is not visibility.__ A resident mesh with a resident texture
--     can still be invisible (alpha, the readiness hold, occlusion). This
--     answers "is the content there", not "is it on screen".
--   * __Self prims that have not yet arrived are invisible to every field__
--     except @attCacheMesh@ — everything else is computed over the fresh
--     authoritative closure query.
--   * __@baked@ has no healthy target.__ Unworn slots are empty by design; only
--     a drop from @bakedHi@ is a finding.
--   * __The closure is point-consistent but momentary.__ Each emitted check
--     resolves root UUID + expected LID and traverses the authoritative child
--     index under one scene lock. It can still race the next UDP update after
--     the lock is released, but it cannot report a stale singleton memo.
--   * __There is no per-lid skinned-draw count to report.__ Under
--     @OPENGIRL_LOOPDELETE@ (default ON) the engine owns the skinned emit and
--     the Haskell per-avatar draw records are not populated; the C API exports
--     no per-lid skinned count. Hence @sdcEng@ (global) and nothing per-self.
--
-- == Cost
--
-- One indexed closure traversal under the SceneObjectManager shared lock per
-- emit: one 'peekMesh' + one @mbGetIsRigged@ per self mesh prim (tens), one
-- 'rendererLookupTexture' per distinct self texture (tens) and per baked slot
-- (11), one bulk failed-texture snapshot, two map lookups. At the default 10 s
-- cadence that is far below the noise floor of a single frame. Ships
-- DEFAULT-ON per the features-ship-default-on rule; @OPENGIRL_SELFCHECK=0@ is
-- the opt-OUT.
--
-- No forkIO, no palette work, no @crashPhasePtr@ touch — reads only, on the
-- calling (render) thread.
module Viewer.Frame.SelfCheck
  ( -- * Flags
    selfCheckEnabled
  , selfCheckPeriodSec
    -- * Canonical baked slots
  , bakedSlotIndices
    -- * Context
  , SelfCheckCtx(..)
    -- * Entry point
  , runSelfCheck
  ) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, when)
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (find, intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Word (Word8, Word32, Word64)
import Foreign.Ptr (castPtr)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Text.Printf (printf)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID, isBakedSentinel, isNull, uuidBytes)
import Renderer.FFI (rendererLookupTexture, rendererSceneCommittedSkinnedCount,
                     rendererSnapshotFailedTextures)
import Renderer.Types (pattern INVALID_TEXTURE)
import Viewer.AvatarAttachmentCache (AttachmentCache, getAvatarAttachmentMeshIds)
import Viewer.Frame.DrawLoop (resolveBakedTexFromAvatar)
import Viewer.MeshCache (MeshCache, mbGetIsRigged, peekMesh)
import Viewer.SceneFFI (AvatarClosureSnapshot(..), cToSceneObject,
                        sceneAvatarBakedTexIds, sceneGetAvatarClosure)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.SlimSpine (slimObjectsEnabled)
import Viewer.HudKill (hudKillTakeSelfDetach)

-- ---------------------------------------------------------------------------
-- Flags
-- ---------------------------------------------------------------------------

-- | Ships DEFAULT-ON (features-ship-default-on hard rule). @OPENGIRL_SELFCHECK=0@
-- is the opt-OUT and makes 'runSelfCheck' return immediately, touching nothing.
{-# NOINLINE selfCheckEnabled #-}
selfCheckEnabled :: Bool
selfCheckEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SELFCHECK"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Seconds between @[SELFCHECK]@ lines (@OPENGIRL_SELFCHECK_SEC@, default 10).
-- Values @<= 0@ fall back to 10 — a zero period would emit every frame and turn
-- a diagnostic into a workload.
{-# NOINLINE selfCheckPeriodSec #-}
selfCheckPeriodSec :: Double
selfCheckPeriodSec = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_SELFCHECK_SEC"
  pure $! case mv >>= readMaybe of
    Just v | v > 0 -> v
    _              -> 10.0

-- | The 11 canonical SL baked TE slot indices:
-- @8 head, 9 upper, 10 lower, 11 eyes, 19 skirt, 20 hair, 40 larm, 41 lleg,
-- 42\/43\/44 aux@. Same list the @[BASELINE]@ F8 dump uses
-- ("Viewer.Frame.HudRender") and the geometry oracle. A fixed protocol fact,
-- not a tuned constant.
bakedSlotIndices :: [Int]
bakedSlotIndices = [8, 9, 10, 11, 19, 20, 40, 41, 42, 43, 44]
{-# INLINE bakedSlotIndices #-}

-- ---------------------------------------------------------------------------
-- Module state
-- ---------------------------------------------------------------------------

-- | Wall clock: @(first seen, last emitted)@. The @t=@ origin plus the cadence.
{-# NOINLINE clockRef #-}
clockRef :: IORef (Maybe (UTCTime, UTCTime))
clockRef = unsafePerformIO (newIORef Nothing)

-- | Session high-waters, in field order:
-- @(prims, att, attCacheRes, rig, meshRes, texRes, baked)@.
{-# NOINLINE highWaterRef #-}
highWaterRef :: IORef (Int, Int, Int, Int, Int, Int, Int)
highWaterRef = unsafePerformIO (newIORef (0, 0, 0, 0, 0, 0, 0))

-- ---------------------------------------------------------------------------
-- Context
-- ---------------------------------------------------------------------------

-- | Every input the witness reads. All fields are /borrowed/ — 'runSelfCheck'
-- allocates and frees nothing of its own and mutates none of them. The two
-- readiness IORefs are passed rather than the whole @DrawLoopBodyCtx@ so this
-- module does not depend on "Viewer.Frame.DrawLoopBody", and so their reads
-- happen only on a due frame.
data SelfCheckCtx = SelfCheckCtx
  { sckFrameCount     :: !Int
    -- ^ This frame's render frame counter (reported as @f=@ only).
  , sckAgentId       :: !LLUUID
    -- ^ Self agent UUID (@ucAgentId udpCfg@) — the attachment-cache key.
  , sckAvLID          :: !Word32
    -- ^ Self avatar scene localID (@myAvatarLocalIDRef@); 0 = not identified.
  , sckMyAvatar       :: !(Maybe SceneObject)
    -- ^ The self avatar object: the baked-slot TE vector AND the
    -- baked-sentinel resolution table for 'resolveBakedTexFromAvatar'.
  , sckMeshCache      :: !MeshCache
    -- ^ For the non-mutating 'peekMesh' residency probe.
  , sckAttachCache    :: !AttachmentCache
    -- ^ For 'getAvatarAttachmentMeshIds' — the TP-surviving outfit record.
  , sckBakedTexIDs    :: ![LLUUID]
    -- ^ Contents of @ucBakedTexCacheRef@ (cached @AvatarAppearance@ bakes).
  , sckReadyMapRef    :: !(IORef (Map Word32 Bool))
    -- ^ @dlbReadyMapRef@: production per-avatar-root readiness verdict.
  , sckReadyReasonRef :: !(IORef (Map Word32 (Word8, Word64)))
    -- ^ @dlbReadyReasonRef@: per-root blocker mask (bit1 mesh, bit2 baked tex).
  , sckDrawCount      :: !Int   -- ^ Global cached non-skinned draw count (@dc=@).
  , sckSkinnedCount   :: !Int   -- ^ Global cached skinned draw count (@sdc=@).
  }

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Emit one @[SELFCHECK]@ line if 'selfCheckPeriodSec' has elapsed. Call once
-- per frame; it self-gates on the wall clock, so on a non-due frame it costs
-- one 'readIORef', one 'getCurrentTime' and one 'diffUTCTime'.
--
-- INLINABLE (not INLINE), following "Viewer.Frame.AutoTP": a coarse
-- once-per-frame block force-inlined back into the @app\/OpenGirl.hs@ main
-- do-block is a build-OOM driver, and there is ~no perf cost to an out-of-line
-- call at this cadence.
runSelfCheck :: SelfCheckCtx -> IO ()
runSelfCheck ctx = when selfCheckEnabled $ do
  now <- getCurrentTime
  clk <- readIORef clockRef
  case clk of
    -- Arm on first sight; the first line lands one full period later, which
    -- keeps the witness out of the noisiest part of cold load.
    Nothing -> writeIORef clockRef (Just (now, now))
    Just (t0, tLast) ->
      when (realToFrac (diffUTCTime now tLast) >= (selfCheckPeriodSec :: Double)) $ do
        writeIORef clockRef (Just (t0, now))
        emitSelfCheck ctx (realToFrac (diffUTCTime now t0))
{-# INLINABLE runSelfCheck #-}

-- ---------------------------------------------------------------------------
-- The measurement
-- ---------------------------------------------------------------------------

emitSelfCheck :: SelfCheckCtx -> Double -> IO ()
emitSelfCheck SelfCheckCtx{..} tSec = do
  -- 1. SELF CLOSURE.  Fresh M30 truth query: root UUID + expected current LID,
  -- one shared lock, transitive child index, and no camera/distance/state gate.
  closure <- sceneGetAvatarClosure sckAgentId sckAvLID True 8192
  let resolvedLid = acsRootLid closure
      selfObjs = map cToSceneObject (acsRows closure)
      liveAvatar = find (\so -> soLocalID so == resolvedLid) selfObjs
      nAtt = fromIntegral (acsDirectCount closure)
      meshed = [ mid | so <- selfObjs, Just mid <- [soMeshID so] ]
      nPrims = length selfObjs
      nMeshTot = length meshed

  -- 2. MESH RESIDENCY + RIGGED CLASSIFICATION (one peek per self mesh prim).
  (nMeshRes, nRig) <- foldM
    (\(!r, !g) mid -> do
        mb <- peekMesh sckMeshCache mid
        case mb of
          Nothing -> pure (r, g)
          Just h  -> do
            rigged <- mbGetIsRigged h
            pure (r + 1, if rigged then g + 1 else g))
    (0 :: Int, 0 :: Int) meshed

  -- 3. THE OUTFIT RECORD: attachment mesh UUIDs the cache holds for this agent
  --    (survives the TP) and how many are resident NOW. The one denominator
  --    here that is a real expectation rather than a high-water.
  attMeshSet <- getAvatarAttachmentMeshIds sckAttachCache sckAgentId
  nAttCacheRes <- foldM
    (\(!n) mid -> do
        mb <- peekMesh sckMeshCache mid
        pure $! maybe n (const (n + 1)) mb)
    (0 :: Int) (Set.toList attMeshSet)

  -- 4. SELF TEXTURE SET. Under the slim marshal a rigged PART carries
  --    soTextureIDs=[], so hydrate via the marshal-free slot peek exactly as
  --    the avatar readiness gate does (DrawLoopBody 'partTexturesReady').
  --    Baked sentinels are resolved against the avatar's own TE vector, nulls
  --    dropped, result deduplicated.
  rawTexLists <- mapM
    (\so -> if slimObjectsEnabled && null (soTextureIDs so)
              then sceneAvatarBakedTexIds (soLocalID so)
              else pure (soTextureIDs so))
    selfObjs
  let selfTexL = Set.toList $ Set.fromList
        [ resolved
        | u <- concat rawTexLists
        , let resolved = resolveBakedTexFromAvatar (liveAvatar <|> sckMyAvatar) u
        , not (isNull resolved) ]
      nTexTot = length selfTexL
  nTexRes <- countResident selfTexL

  -- 5. TERMINAL-FAIL DISCRIMINATOR: how many self textures the engine has given
  --    up on. Separates "evicted" (fail=0) from "broken asset" (fail>0).
  failedBytes <- rendererSnapshotFailedTextures
  let failedSet = Set.fromList failedBytes
      nTexFail = length [ () | u <- selfTexL, Set.member (uuidBytes u) failedSet ]

  -- 6. BAKED SLOTS (the skin signal, denominator 11). Same fold as the
  --    [BASELINE] F8 dump: a slot counts only if in range, non-null,
  --    NOT still a sentinel, and GPU-resident.
  let avTexIDs = maybe [] soTextureIDs (liveAvatar <|> sckMyAvatar)
      nAvTex = length avTexIDs
      bakedCandidates =
        [ u | i <- bakedSlotIndices, i < nAvTex
        , let u = avTexIDs !! i
        , not (isNull u), not (isBakedSentinel u) ]
  nBaked <- countResident bakedCandidates
  let nBakeCache = length [ () | u <- sckBakedTexIDs, not (isNull u) ]

  -- 7. THE VIEWER'S OWN VERDICT (cross-check, not a derivation).
  readyMap <- readIORef sckReadyMapRef
  reasonMap <- readIORef sckReadyReasonRef
  let readyStr = case Map.lookup resolvedLid readyMap of
        Just True  -> "Y"
        Just False -> "N"
        Nothing    -> "-"
      whyStr = case Map.lookup resolvedLid reasonMap of
        Just (m, _) -> show m
        Nothing     -> "-"
  sdcEng <- rendererSceneCommittedSkinnedCount

  -- 8. HIGH-WATER + the below-high-water restatement. A sim-confirmed detach of a
  --    self HUD root ("Viewer.HudKill" tombstone) lowers the prims/att
  --    high-waters first, so a detach is not reported as a missing attachment.
  (hP0, hA0, hAR, hG, hM, hT, hB) <- readIORef highWaterRef
  (dA, dP) <- hudKillTakeSelfDetach
  let hP   = max 0 (hP0 - dP)
      hA   = max 0 (hA0 - dA)
      hP'  = max hP nPrims
      hA'  = max hA nAtt
      hAR' = max hAR nAttCacheRes
      hG'  = max hG nRig
      hM'  = max hM nMeshRes
      hT'  = max hT nTexRes
      hB'  = max hB nBaked
  writeIORef highWaterRef (hP', hA', hAR', hG', hM', hT', hB')
  let below = [ n | (n, cur, hi) <- [ ("prims",  nPrims,       hP')
                                    , ("att",    nAtt,         hA')
                                    , ("attRes", nAttCacheRes, hAR')
                                    , ("rig",    nRig,         hG')
                                    , ("mesh",   nMeshRes,     hM')
                                    , ("tex",    nTexRes,      hT')
                                    , ("baked",  nBaked,       hB') ]
              , cur < hi ]
      belowStr = if null below then "-" else intercalate "," below

  putStrLn $ printf
    ("[SELFCHECK] t=%.1f f=%d lid=%d prims=%d primsHi=%d att=%d attHi=%d "
     ++ "attCacheMesh=%d attCacheRes=%d attCacheResHi=%d rig=%d rigHi=%d "
     ++ "meshRes=%d meshTot=%d meshResHi=%d "
     ++ "texRes=%d texTot=%d texResHi=%d texFail=%d "
     ++ "baked=%d bakedTot=%d bakedHi=%d bakeCache=%d "
     ++ "ready=%s readyWhy=%s dc=%d sdc=%d sdcEng=%d closureGen=%d closureFlags=%d below=%s")
    tSec sckFrameCount resolvedLid
    nPrims hP' nAtt hA'
    (Set.size attMeshSet) nAttCacheRes hAR' nRig hG'
    nMeshRes nMeshTot hM'
    nTexRes nTexTot hT' nTexFail
    nBaked (length bakedSlotIndices) hB' nBakeCache
    readyStr whyStr sckDrawCount sckSkinnedCount (fromIntegral sdcEng :: Int)
    (acsGeneration closure) (acsFlags closure) belowStr
  hFlush stdout

-- | GPU-residency count over a UUID list, one FFI probe each (these lists are
-- tens of entries, once per period — memoizing would cost more than it saves).
countResident :: [LLUUID] -> IO Int
countResident = foldM step 0
  where
    step !acc u = do
      h <- BS.useAsCString (uuidBytes u) $ \p -> rendererLookupTexture (castPtr p)
      pure $! if h /= INVALID_TEXTURE then acc + 1 else acc
{-# INLINE countResident #-}
