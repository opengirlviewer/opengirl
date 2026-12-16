{-# LANGUAGE BangPatterns #-}
-- | Phase 0E: Scene resolution extracted from OpenGirl.hs.
-- Nearby set filtering, transform fingerprinting, frustum culling.
module Viewer.SceneResolve
  ( resolveNearbySet
  , computeTransformFingerprint
  , resolveTransforms
  , resolveTransformsP2
  , resolveTransformsCpp
  , resolveTransformsCppFramePrep
  , buildHudResolved
  , buildHudResolvedFrom   -- lane-HPFEED SDBW
  , sdbwHudCompare         -- lane-HPFEED SDBW: the HUD bit rule (sdbw-hud-selftest)
  , peekRows
  , ResolveP2State(..)
  , initResolveP2State
  , p2ResolveModeCounts
  , frustumCull
  ) where

import Data.IORef
import Data.Word (Word32, Word64)
import Data.Bits (xor)
import Control.Exception (evaluate)
import Control.Monad (foldM, when)
import Foreign.Ptr (Ptr, plusPtr, castPtr)
import Foreign.Storable (peekElemOff, poke)
import GHC.Float (castFloatToWord32, castWord32ToFloat)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.IntSet as IntSet
import Linear (V3(..), V4(..), M44, (!*!))

import TransformModel (Scale(..))
import Viewer.SceneTypes
import Viewer.Camera (Vec3, mat4LookAt, mat4Perspective, setProjLensShift, LensShift(..), columnMajorToM44, radians)
import Viewer.SceneCullFFI (normalizeFrustumPlane)
import Viewer.OracleCompare (sameTransformBits, tupleHasNaN)
import Viewer.PrimGeom (buildObjectDrawAnimated, buildHUDObjectDraw, llPcodeVolume, llPcodeAvatar, isLegacyFoliage, soScale, JointLookup)
import Viewer.SceneFFI
  ( OutXform(..), ResolveInput, resolveInputSize, sceneObjectToResolveInput
  , c_scene_resolve_transforms )

-- | Cached nearby set filtering: PCode + draw distance + child traversal.
-- Returns nearbyAll map (roots + all children within draw distance).
{-# INLINE resolveNearbySet #-}
resolveNearbySet
  :: IORef (Word64, (Float,Float,Float), Map.Map Word32 SceneObject)
     -- ^ sceneCacheRef: (cachedGen, cachedCamSL, cachedNearbyAll)
  -> Word64              -- ^ curGen (scene generation)
  -> (Float,Float,Float) -- ^ slCamPos (SL camera position)
  -> Float               -- ^ drawDist
  -> Map.Map Word32 SceneObject -- ^ objects (full scene graph snapshot)
  -> IO (Map.Map Word32 SceneObject)
resolveNearbySet sceneCacheRef curGen slCamPos@(slCx, slCy, slCz) drawDist objects = do
  (cachedGen, cachedCamSL, cachedNearbyAll) <- readIORef sceneCacheRef
  let (ccx, ccy, ccz) = cachedCamSL
      cdx = slCx - ccx
      cdy = slCy - ccy
      cdz = slCz - ccz
      camDist2 = cdx*cdx + cdy*cdy + cdz*cdz
      cacheValid = curGen == cachedGen && camDist2 < 16.0  -- 4m threshold

  if cacheValid
    then pure cachedNearbyAll
    else do
      -- Full recompute: filter by PCode, distance, child traversal
      let allPrims = Map.filter (\so -> let pc = soPCode so in pc == llPcodeVolume || pc == llPcodeAvatar || isLegacyFoliage pc) objects
          nearbyRoots = Map.filter (\so ->
            soParentID so == 0 &&
            let dx = soPosX so - slCx
                dy = soPosY so - slCy
                dz = soPosZ so - slCz
                dist2 = dx*dx + dy*dy + dz*dz
                -- Account for object size: include if nearest surface
                -- is within draw distance (not just the center point).
                -- Radius = half max scale dimension.
                Scale (V3 sx sy sz) = soScale so
                halfExtent = max sx (max sy sz) * 0.5
                effDist = drawDist + halfExtent
            in dist2 < effDist * effDist
            ) allPrims
          findAllChildren parentIDs found =
            let newChildren = Map.filter (\so ->
                  soParentID so /= 0 &&
                  Set.member (soParentID so) parentIDs
                  ) (allPrims `Map.difference` found)
            in if Map.null newChildren
                 then found
                 else findAllChildren
                        (Map.keysSet newChildren)
                        (Map.union found newChildren)
          nearbyChildren = findAllChildren (Map.keysSet nearbyRoots) Map.empty
          na = Map.union nearbyRoots nearbyChildren
      -- Force strict evaluation before caching
      _ <- evaluate (Map.size na)
      writeIORef sceneCacheRef (curGen, slCamPos, na)
      pure na

-- | Compute position fingerprint from current objects for nearby keys.
-- Detects terse position updates even when nearbyAll is cached.
{-# INLINE computeTransformFingerprint #-}
computeTransformFingerprint
  :: Map.Map Word32 SceneObject  -- ^ nearbyAll
  -> Map.Map Word32 SceneObject  -- ^ objects (current full snapshot)
  -> Word64
computeTransformFingerprint nearbyAll objects =
  Map.foldlWithKey' (\acc lid _oldSo ->
    case Map.lookup lid objects of
      Just so -> let px = round (soPosX so * 1000) :: Int
                     py = round (soPosY so * 1000) :: Int
                     pz = round (soPosZ so * 1000) :: Int
                     rw = round (soRotW so * 10000) :: Int
                 in acc `xor` (fromIntegral px * 73856093)
                        `xor` (fromIntegral py * 19349669)
                        `xor` (fromIntegral pz * 83492791)
                        `xor` (fromIntegral lid * 2654435761)
                        `xor` (fromIntegral rw * 40503)
      Nothing -> acc
    ) (fromIntegral (Map.size nearbyAll) :: Word64) nearbyAll

-- | Resolve transforms for nearby objects. Cached by position fingerprint.
-- Returns (resolved, hudResolved) tuples.
--
-- Piece-2 (animated joint matrix tracking): the 'JointLookup'
-- parameter, when populated, lets non-rigged avatar attachments follow
-- the avatar's live animated bone instead of the static rest-pose
-- offset. Pass 'noJointLookup' to retain Piece-1 behaviour. The cache
-- key still uses only @posFP@; callers should bust the cache via
-- 'resolvedCacheFPRef' when the joint-lookup snapshot changes.
{-# INLINE resolveTransforms #-}
resolveTransforms
  :: IORef Word64  -- ^ resolvedCacheFPRef
  -> IORef ([(SceneObject, M44 Float, Vec3, Float)],
            [(SceneObject, M44 Float, Vec3, Float)])
     -- ^ resolvedCacheDataRef
  -> Word64        -- ^ posFP (position fingerprint)
  -> JointLookup   -- ^ per-frame animated joint snapshot (use 'noJointLookup' to disable)
  -> Map.Map Word32 SceneObject  -- ^ nearbyAll
  -> Map.Map Word32 SceneObject  -- ^ objects (current full snapshot)
  -> IO ([(SceneObject, M44 Float, Vec3, Float)],
         [(SceneObject, M44 Float, Vec3, Float)])
resolveTransforms resolvedCacheFPRef resolvedCacheDataRef posFP jointLookup nearbyAll objects = do
  cachedPosFP <- readIORef resolvedCacheFPRef
  (cachedResolved, cachedHudResolved) <- readIORef resolvedCacheDataRef
  let transformCacheHit = posFP == cachedPosFP && cachedPosFP /= 0
                       && not (null cachedResolved)

  if transformCacheHit
    then pure (cachedResolved, cachedHudResolved)
    else do
      -- Refresh nearbyAll from current objects (fixes terse update staleness)
      let nearbyFresh = Map.intersectionWith (\fresh _old -> fresh) objects nearbyAll
          nearbyList = Map.elems nearbyFresh
      -- Single-threaded scene resolution.
      -- forkIO parallelism removed: GHC optimistic blackholing causes
      -- access violations when multiple threads evaluate lazy SceneObject
      -- fields from the TVar snapshot concurrently.
      -- Scene resolution is 0.2-1.7ms — forkIO overhead isn't worth it.
      let !res = [ (so, mm, wc, wr)
                 | so <- nearbyList
                 , Just (mm, wc, wr) <- [buildObjectDrawAnimated jointLookup objects so]
                 ]
          !hudRes = [ (so, mm, wc, wr)
                    | so <- nearbyList
                    , soPCode so /= llPcodeAvatar
                    , let Scale (V3 sx' sy' sz') = soScale so
                    , max sx' (max sy' sz') >= 0.005  -- was 0.02: SL min prim scale is 0.01 — real tiny BUTTON prims (0.01-0.019) were render-filtered (the "green button never turns red" class, 2026-07-11); scripts hide via ALPHA not scale, so only degenerate zero-scale records need a floor
                    , Just (mm, wc, wr) <- [buildHUDObjectDraw objects so]
                    ]
      _ <- evaluate (length res)
      _ <- evaluate (length hudRes)
      writeIORef resolvedCacheFPRef posFP
      writeIORef resolvedCacheDataRef (res, hudRes)
      pure (res, hudRes)

-- ================================================================
-- L2 partition (2026-06-13): animation-dirty resolve.
-- ================================================================
-- The old resolveTransforms re-resolved the FULL ~20k list every frame because
-- the animated-avatar set busts its cache every frame at a crowd. Here we keep
-- the static majority resolved across STRUCTURAL gen bumps and only re-resolve
-- the per-frame DYNAMIC set: avatar subtrees (jointLookup) + angVel spinners +
-- terse-moved statics (+ their descendant closure). hudRes is still computed
-- fresh (buildHUDObjectDraw is joint-free + has a camera-dependent HUD case;
-- partitioning it is a later slice).
--
-- NEARBYFP-V2 (2026-07-12): the static-membership rebuild key MUST be the
-- STRUCTURAL gen (add/remove/reparent/clear), NOT the full @curGen@
-- (@sceneGetGeneration@). @curGen@ bumps on EVERY update — terse position, quiet
-- ObjectUpdate replace, TE/texture, sound — so at a dense club it bumps every
-- frame, which forced a FULL structural rebuild (resolveOne over all statics +
-- parentChild reindex + avatarSub BFS closure) every single frame even parked.
-- That is the exact trap the comment above warned about ("NOT curTransGen …
-- 6d3565fe"): the previous code KEYED ON curGen (worse — curGen also bumps on
-- TE/sound), so it never actually got the cache-hit path at a crowd. Fix: key on
-- @structGen@ (bumps only on structural change). The GAP a bare structGen key
-- leaves — a quiet-replace position mover (full ObjectUpdate, NOT terse) bumps
-- curGen/transformGen but NOT structGen and is NOT in terseMoved — is closed by
-- ALSO refreshing, in the incremental branch, any static whose SOURCE transform
-- (pos/scale/rot/parentId) in nearbyFresh differs from the record baked in the
-- cache (superset of terse+angVel that also catches quiet-replace), closed over
-- descendants exactly like the terse/angVel closures. Result is byte-identical
-- to a from-scratch rebuild (OPENGIRL_NEARBYFP_V2 oracle asserts driftN=0).
-- Default-ON opt-out OPENGIRL_NEARBYFP_V2=0 restores curGen keying.
--
-- angVel objects are scanned every frame (cheap field compare) so a spinner can
-- never be cached frozen (the night-5 regression).
data ResolveP2State = ResolveP2State
  { rp2Gen         :: !Word64   -- structural gen (structGen under V2, curGen under =0) the static cache was built for
  , rp2Static      :: !(Map.Map Word32 (SceneObject, M44 Float, Vec3, Float))
  , rp2ParentChild :: !(Map.Map Word32 [Word32])
  , rp2AvatarSub   :: !IntSet.IntSet  -- avatar lids + attachment descendants
  , rp2NearbyFP    :: !Word64         -- keyset hash of nearbyAll the cache was built for
  , rp2SrcFP       :: !(Map.Map Word32 Word64)
      -- ^ NEARBYFP-V2b (2026-07-12 escape-class fix): last-seen source fingerprint
      -- (soSrcFP) of EVERY nearby lid — statics AND avatar-subtree members — from the
      -- frame the cache was last brought current. The quiet-mover detector compares
      -- the fresh srcFP of each nearby lid against THIS baseline; a mismatch marks a
      -- root even if that lid is an avatar-subtree member or an object NOT in the
      -- static map. Closing those roots over @parentChild@ then refreshes any STATIC
      -- descendant whose composed transform changed because an ANCESTOR (of any
      -- classification) moved — the composed-only drift the rp2Static-only scan missed.
  }

initResolveP2State :: ResolveP2State
initResolveP2State = ResolveP2State maxBound Map.empty Map.empty IntSet.empty 0 Map.empty

-- | OPENGIRL_NEARBYFP_V2 — default-ON opt-out (=0 disables). RE-LANDED 2026-07-13:
-- the two-round STABLE driftN=29 was NEVER a cache bug — the oracle's own comparator
-- used IEEE Float (==), which is non-reflexive for NaN (oracle-completeness rule 9).
-- The 29 = NaN-rot content objects (physical/seated prims re-sent with NaN quats off
-- the wire) + composed-only propagation through NaN parents; cached vs recomputed
-- were BIT-IDENTICAL all along ('sameTransformBits' fixed the compare). Re-gate
-- 2026-07-13 (4-cycle, dense venue): driftN=0 every window with the dual-comparator
-- naming the class in-run (legacyDrift=29 / bitDrift=0 / sameBitsNaN=29), keyset
-- NEGCTL keyInc=1, NEGCTL-VAL val=1/bitDrift=1 (value-comparator liveness, the plant
-- correctly excluded from sameBitsNaN). Prize: resolve 22.5→~12.5ms at 90av.
{-# NOINLINE nearbyFpV2Enabled #-}
nearbyFpV2Enabled :: Bool
nearbyFpV2Enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_NEARBYFP_V2"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | OPENGIRL_NEARBYFP_ORACLE (default-ON when V2 is on). On a mod-cadence frame,
-- recompute the static cache from scratch and assert the incrementally-maintained
-- rp2Static is byte-identical (driftN MUST be 0). =0 disables the check.
{-# NOINLINE nearbyFpOracleEnabled #-}
nearbyFpOracleEnabled :: Bool
nearbyFpOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_NEARBYFP_ORACLE"
  -- Diagnostic default-OFF (owner directive 2026-09-07). Gated shadow compare
  -- (every 240th frame) of the legacy nearby-fingerprint path; a byte-identity
  -- oracle, not a feature. Opt-IN via OPENGIRL_NEARBYFP_ORACLE=1.
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | OPENGIRL_NEARBYFP_ORACLE_NEGCTL (default OFF). Corrupts the reference (drops
-- one static) so driftN MUST be >0 — proves the oracle comparator is live.
{-# NOINLINE nearbyFpOracleNegCtlEnabled #-}
nearbyFpOracleNegCtlEnabled :: Bool
nearbyFpOracleNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_NEARBYFP_ORACLE_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | OPENGIRL_NEARBYFP_ORACLE_NEGCTL_VAL (default OFF — gate-leg-only). Keyset-
-- PRESERVING negative control: flips ONE BIT of one reference entry's wr float, so
-- driftN MUST be >0 with val>=1 — proves the bit-exact VALUE comparator
-- ('sameTransformBits') is live end-to-end. The plain NEGCTL (drop-a-key) only
-- exercises the keyset-diff lanes; a dead value path would still pass it
-- (OA1 red-team catch, 2026-07-13).
{-# NOINLINE nearbyFpOracleNegCtlValEnabled #-}
nearbyFpOracleNegCtlValEnabled :: Bool
nearbyFpOracleNegCtlValEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_NEARBYFP_ORACLE_NEGCTL_VAL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | OPENGIRL_NEARBYFP_ORACLE_DUMP (default OFF — diagnostic scaffolding, delete when
-- the class is named). On a driftN>0 oracle frame, dump each drifting lid with WHICH
-- source field differs between the cached record and the fresh nearbyFresh record
-- (parentId / pos / scale / rot), and a "composed-only" flag = own source IDENTICAL
-- (so an ANCESTOR moved and the incremental closure did not reach this child). One
-- venue read pinpoints the escape class.
{-# NOINLINE nearbyFpOracleDumpEnabled #-}
nearbyFpOracleDumpEnabled :: Bool
nearbyFpOracleDumpEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_NEARBYFP_ORACLE_DUMP"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Source-transform fingerprint of a SceneObject: the fields buildObjectDrawAnimated
-- reads for the OWN-object contribution (position, scale, rotation, parentId). Two
-- records with the same srcFP resolve to the SAME own transform; propagation from a
-- moved PARENT is handled separately by closing the changed set over descendants.
-- Uses exact float bit-reinterpret (castFloatToWord32) — NO rounding — so the delta
-- is exact (a sub-mm move still refreshes, matching what a full rebuild would do).
{-# INLINE soSrcFP #-}
soSrcFP :: SceneObject -> Word64
soSrcFP so =
  let w f = fromIntegral (castFloatToWord32 f) :: Word64
      mix !acc !x = (acc * 1099511628211) `xor` x   -- FNV-style fold (explicit paren)
  in foldl mix (fromIntegral (soParentID so))
       [ w (soPosX so), w (soPosY so), w (soPosZ so)
       , w (soScaleX so), w (soScaleY so), w (soScaleZ so)
       , w (soRotX so), w (soRotY so), w (soRotZ so), w (soRotW so) ]

-- NOTE: sameTransformBits (bit-exact transform-tuple equality, the STABLE-29 fix)
-- and tupleHasNaN MOVED to Viewer.OracleCompare (oracle-completeness rule 9 —
-- the blessed comparator module). Same semantics; full history in its haddocks.

-- | Full-depth BFS closure (roots + all descendants) over a parent->children index.
bfsClosure :: Map.Map Word32 [Word32] -> [Word32] -> IntSet.IntSet
bfsClosure parentChild roots = go (IntSet.fromList (map fromIntegral roots)) roots
  where
    go !acc []     = acc
    go !acc (r:rs) =
      let kids  = Map.findWithDefault [] r parentChild
          fresh = [ c | c <- kids, not (IntSet.member (fromIntegral c) acc) ]
          acc'  = foldr (\c s -> IntSet.insert (fromIntegral c) s) acc fresh
      in go acc' (fresh ++ rs)

-- ---------------------------------------------------------------------------
-- P2 resolve mode counters (2026-07-26) - read-only, one atomic increment/frame
-- ---------------------------------------------------------------------------
-- 'resolveTransformsP2' has two costs that differ by more than an order of
-- magnitude: the INCREMENTAL refresh (a few closures over the changed roots) and
-- the FULL REBUILD (re-resolve every nearby object). Which one ran was, until now,
-- invisible - the stage timer reports one 'resolve=' number for both, so a build
-- that silently rebuilds every frame is indistinguishable from a slow incremental
-- one, and the two call for opposite fixes.
--
-- This exists because the A2 branch's resolve stage measures 241-276 ms against
-- master's 14-17 ms at comparable object exposure (nearby ~19-23k, visible
-- ~15-16k) - see _A2_HEAD3_VERDICT_2026-07-26.md section 5. The leading hypothesis
-- is that the A2 seed-state path (which reads the working state only when the prior
-- A2 transaction committed, and otherwise re-hydrates from the committed baseline)
-- lands a state whose 'rp2NearbyFP' does not match the fresh one, so the predicate
-- takes the rebuild branch EVERY frame. rebuildN climbing at ~1/frame on A2 while
-- master's stays near 0 confirms it; both staying low refutes it and sends the
-- search back into the incremental path.
{-# NOINLINE p2RebuildNRef #-}
p2RebuildNRef :: IORef Int
p2RebuildNRef = unsafePerformIO (newIORef 0)

{-# NOINLINE p2IncrNRef #-}
p2IncrNRef :: IORef Int
p2IncrNRef = unsafePerformIO (newIORef 0)

{-# INLINE noteP2Rebuild #-}
noteP2Rebuild :: IO ()
noteP2Rebuild = atomicModifyIORef' p2RebuildNRef (\n -> let !n' = n + 1 in (n', ()))

{-# INLINE noteP2Incremental #-}
noteP2Incremental :: IO ()
noteP2Incremental = atomicModifyIORef' p2IncrNRef (\n -> let !n' = n + 1 in (n', ()))

-- | (fullRebuilds, incrementals) since process start. Healthy steady state is a
-- handful of rebuilds (login, TP, structural churn) against thousands of
-- incrementals; rebuildN tracking the frame count is the pathology.
p2ResolveModeCounts :: IO (Int, Int)
p2ResolveModeCounts = (,) <$> readIORef p2RebuildNRef <*> readIORef p2IncrNRef

{-# INLINE resolveTransformsP2 #-}
resolveTransformsP2
  :: IORef ResolveP2State
  -> Word64                      -- ^ curGen (full generation — bumps on ALL updates)
  -> Word64                      -- ^ structGen (structural generation — add/remove/reparent/clear only)
  -> Word64                      -- ^ frameCount (oracle cadence)
  -> IntSet.IntSet               -- ^ terseMoved (raw directly-moved lids this frame)
  -> JointLookup
  -> Map.Map Word32 SceneObject  -- ^ nearbyAll
  -> Map.Map Word32 SceneObject  -- ^ objects (objectsAngVel, fresh this frame)
  -> IO ([(SceneObject, M44 Float, Vec3, Float)],
         [(SceneObject, M44 Float, Vec3, Float)])
resolveTransformsP2 stateRef curGen structGen frameCount terseMoved jointLookup nearbyAll objects = do
  st <- readIORef stateRef
  let nearbyFresh = Map.intersectionWith (\fresh _old -> fresh) objects nearbyAll
      resolveOne so = case buildObjectDrawAnimated jointLookup objects so of
                        Just (mm, wc, wr) -> Just (so, mm, wc, wr)
                        Nothing           -> Nothing
      -- nearbyAll membership can change WITHOUT a structGen bump (camera moves >4m =
      -- objects enter/leave draw distance), so rebuild the static cache when the
      -- keyset hash changes too, else newly-near objects go missing on a walk.
      !nearbyFP = Map.foldlWithKey' (\ !acc k _ -> acc `xor` (fromIntegral k * 2654435761)) 0 nearbyFresh
      -- V2: key the structural rebuild on structGen (bumps only on structure change),
      -- NOT curGen (bumps every frame at a crowd from terse/quiet-replace/TE/sound).
      -- =0 restores the legacy curGen key. nearbyFP is a fallback trigger on both
      -- paths (membership can change without a gen bump — only ADDS rebuilds, safe).
      !structKey = if nearbyFpV2Enabled then structGen else curGen
      -- rebuild the full structural cache (index + avatar closure + all statics)
      fullRebuild = do
        let parentChild = Map.foldr'
              (\so acc -> let p = soParentID so
                          in if p == 0 then acc
                             else Map.insertWith (++) p [soLocalID so] acc)
              Map.empty nearbyFresh
            avatarRoots = [ soLocalID so | so <- Map.elems nearbyFresh
                          , soPCode so == llPcodeAvatar ]
            avatarSub = bfsClosure parentChild avatarRoots
            -- static = everything NOT in an avatar subtree (incl. angVel
            -- spinners — they live in the static map but get refreshed every
            -- frame in the incremental branch below).
            --
            -- A1b (INC-3, 2026-07-27) — STRICT AT CONSTRUCTION, site 1 of 2.
            -- Same generator shape, same reason, as A1a's 'avatarDyn' below.
            -- 'Data.Map.Strict.fromList' forces each value to WHNF only — i.e. to
            -- the 4-tuple CONSTRUCTOR — so pre-A1b every static row's mm/wc/wr
            -- stayed a thunk that some LATER stage had to materialize. The bangs
            -- make the row NF the moment it enters the map, which is what lets
            -- 'res' be NF *by construction* end-to-end (see the res binding below)
            -- and lets the relocation arm drop its force pass (INC-3).
            -- WHNF of 'staticMap' forces the whole comprehension: 'fromList' is a
            -- strict fold, its root node depends on the entire input list, and the
            -- 'ResolveP2State' field is strict.
            staticMap = Map.fromList
              [ (soLocalID so, t)
              | so <- Map.elems nearbyFresh
              , not (IntSet.member (fromIntegral (soLocalID so)) avatarSub)
              , Just t@( _
                       , V4 (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)
                            (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)
                       , (!_, !_, !_)
                       , !_ ) <- [resolveOne so] ]
            -- V2b: baseline source-FP of EVERY nearby lid (statics + avatar-subtree
            -- members). The incremental quiet-mover detector compares against this so
            -- a moved ANCESTOR of any classification is caught (composed-only fix).
            srcFPMap = Map.map soSrcFP nearbyFresh
        pure (ResolveP2State structKey staticMap parentChild avatarSub nearbyFP srcFPMap)
  st' <- if rp2Gen st /= structKey || rp2NearbyFP st /= nearbyFP
           then noteP2Rebuild >> fullRebuild
           else do
             noteP2Incremental
             -- INCREMENTAL: refresh angVel spinners + terse-moved statics + (V2)
             -- quiet-replace movers. Under V2 structGen may hold fixed across a
             -- quiet ObjectUpdate that re-sends position (NOT terse, NOT angVel);
             -- srcFP-delta catches it so the incremental result stays byte-identical
             -- to a full rebuild (the [NEARBYFP-ORACLE] below asserts driftN=0).
             let avatarSub   = rp2AvatarSub st
                 parentChild = rp2ParentChild st
                 terseRoots  = [ fromIntegral lidI | lidI <- IntSet.toList terseMoved
                               , not (IntSet.member lidI avatarSub) ]
                 terseClosure = bfsClosure parentChild terseRoots
                 -- L2 STEP-2 (2026-06-18): angVel must be CLOSED over descendants,
                 -- not just the own-angVel root. applyAngVel (OpenGirl.hs) rotates
                 -- ONLY the root's own soRot; buildObjectDrawAnimated then walks the
                 -- parent chain, so a ZERO-angVel CHILD of a spinning ROOT inherits
                 -- the parent's per-frame rotation. Without the closure that child
                 -- sits frozen in the static cache against its spinning parent
                 -- (trap-1, one level down). Close exactly like terse roots.
                 angVelRoots = [ soLocalID so
                               | so <- Map.elems nearbyFresh
                               , not (IntSet.member (fromIntegral (soLocalID so)) avatarSub)
                               , soAngVelX so /= 0 || soAngVelY so /= 0 || soAngVelZ so /= 0 ]
                 angVelClosure = bfsClosure parentChild angVelRoots
                 -- V2b quiet-move roots (2026-07-12 escape-class fix). THE COMPLETE
                 -- INCREMENTAL-RESOLVE INVARIANT: a root is ANY nearby lid whose fresh
                 -- source-FP (pos/scale/rot/parentId) differs from its per-lid baseline
                 -- in rp2SrcFP (which is rolled forward for the WHOLE nearby set every
                 -- frame). A static S resolves differently from its cached value iff some
                 -- object on S's ancestor chain (incl. S) changed its own transform —
                 -- so closing every moved root over parentChild refreshes EXACTLY the
                 -- statics a full rebuild would, giving driftN=0 by construction.
                 --
                 -- WHY THE OLD SCAN LEAKED (the STABLE-29 escape): the previous detector
                 -- scanned ONLY rp2Static and compared fresh vs the SceneObject baked in
                 -- the tuple (`cachedSo`). `cachedSo` is refreshed only when that lid is
                 -- itself in refreshSet, so it is a per-lid baseline that can lag or skip
                 -- objects the static-map scan never visits. Comparing against a
                 -- full-nearby-set baseline that advances every frame removes both the
                 -- "not in the static map" blind spot and the cachedSo-staleness class.
                 -- (Avatar-subtree movers are also flagged here but subtracted from the
                 -- static-map update below — they re-resolve in avatarDyn every frame.)
                 -- Still unions terse+angVel closures so a same-source hint is never lost.
                 srcFPBase = rp2SrcFP st
                 quietRoots
                   | not nearbyFpV2Enabled = []
                   | otherwise =
                       [ lid
                       | (lid, fresh) <- Map.toList nearbyFresh
                       , case Map.lookup lid srcFPBase of
                           Just base -> soSrcFP fresh /= base
                           Nothing   -> True ]  -- newly-present lid (no baseline): treat as moved
                 quietClosure = bfsClosure parentChild quietRoots
                 -- quietRoots scans the WHOLE nearby set, so it can name avatar-subtree
                 -- members (and their closure can pass THROUGH them). Those re-resolve
                 -- every frame in avatarDyn and must NOT be inserted into the static map,
                 -- so subtract avatarSub from the set that updates rp2Static. Their
                 -- STATIC descendants (if any) survive the subtraction and are refreshed.
                 refreshSet0 = IntSet.union terseClosure
                                 (IntSet.union angVelClosure quietClosure)
                 refreshSet  = IntSet.difference refreshSet0 avatarSub
                 -- A1b (INC-3, 2026-07-27) — STRICT AT CONSTRUCTION, site 2 of 2.
                 -- The per-frame site: 'refreshSet' is the churn set (terse movers,
                 -- angVel spinners, quiet-mover closure), so the added force costs
                 -- |refreshSet| rows, not |staticMap|. Carried rows are untouched and
                 -- stay NF by induction from the frame that inserted them — every row
                 -- enters this map either here or through 'fullRebuild', and both
                 -- sites now force. 'IntSet.foldr'' is accumulator-strict, so each
                 -- 'Map.insert' is forced to WHNF ⇒ this case alternative is selected
                 -- ⇒ the bangs fire on the frame that builds the row.
                 staticMap' = IntSet.foldr'
                   (\lidI m ->
                       case Map.lookup (fromIntegral lidI) nearbyFresh of
                         Just so -> case resolveOne so of
                                      Just t@( _
                                             , V4 (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)
                                                  (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)
                                             , (!_, !_, !_)
                                             , !_ ) -> Map.insert (fromIntegral lidI) t m
                                      Nothing -> Map.delete (fromIntegral lidI) m
                         Nothing -> Map.delete (fromIntegral lidI) m)
                   (rp2Static st) refreshSet
                 -- Roll the srcFP baseline forward to THIS frame's positions for the
                 -- whole nearby set, so next frame's quiet detector compares against the
                 -- freshest values (matches the semantics of a full rebuild's baseline).
                 srcFPMap' = Map.map soSrcFP nearbyFresh
             -- [NEARBYFP-ORACLE] (mod-240): recompute the static cache from scratch
             -- and assert the incrementally-maintained rp2Static is byte-identical.
             -- FULL-SET compare (keyset + per-key resolved transform), never sampled.
             -- driftN MUST be 0. NEGCTL drops one reference static so driftN MUST be >0
             -- (comparator liveness). Only runs on the incremental path (the rebuild
             -- path is trivially identical). Reference cost lands off the shipped path.
             when (nearbyFpV2Enabled && nearbyFpOracleEnabled && frameCount `mod` 240 == 5) $ do
               refSt <- fullRebuild
               let refMap0 = Map.filterWithKey
                               (\lid _ -> not (IntSet.member (fromIntegral lid) (rp2AvatarSub refSt)))
                               (rp2Static refSt)
                   refMap1 = if nearbyFpOracleNegCtlEnabled
                              then case Map.lookupMin refMap0 of
                                     Just (k,_) -> Map.delete k refMap0
                                     Nothing    -> refMap0
                              else refMap0
                   -- NEGCTL-VAL: keyset-preserving value perturbation — flip one bit
                   -- of one reference wr so the VALUE comparator must fire (val>=1).
                   refMap = if nearbyFpOracleNegCtlValEnabled
                              then case Map.lookupMin refMap1 of
                                     Just (k, (so, mm, wc, wr)) ->
                                       Map.insert k
                                         (so, mm, wc,
                                          castWord32ToFloat (castFloatToWord32 wr `xor` 1))
                                         refMap1
                                     Nothing -> refMap1
                              else refMap1
                   -- compare on (lid keyset) + per-key resolved transform (M44 + wc + wr).
                   -- The SceneObject field of the tuple is the SAME record on both sides
                   -- (fresh from nearbyFresh); compare the transform BITS for identity.
                   -- BIT-EXACT (not IEEE '=='): a NaN-carrying transform is byte-identical
                   -- between cache and rebuild but '==' reports NaN /= NaN forever — the
                   -- STABLE-29 false positive. sameTransformBits is the byte-identity the
                   -- oracle actually claims to test.
                   sameT = sameTransformBits
                   -- drifting lids present on BOTH sides with a differing transform
                   -- (the composed-value drift — the interesting class). Keyset-only
                   -- diffs (membership) are the OTHER two classes below.
                   valDriftLids = [ k | (k, t) <- Map.toList staticMap'
                                      , Just r <- [Map.lookup k refMap]
                                      , not (sameT t r) ]
                   -- lids the INCREMENTAL cache has that the REBUILD dropped
                   -- (incremental kept a stale/extra static).
                   keyOnlyIncLids = Map.keys (Map.difference staticMap' refMap)
                   -- lids the REBUILD has that the INCREMENTAL cache is MISSING
                   -- (incremental never inserted / evicted a real static).
                   keyOnlyRefLids = Map.keys (Map.difference refMap staticMap')
                   drift = length keyOnlyIncLids + length keyOnlyRefLids
                         + length valDriftLids
                   -- DUAL-COMPARATOR window (OA1 re-land bar #2, 2026-07-13): the OLD
                   -- IEEE (==) comparator runs BESIDE the bit-exact one in the SAME
                   -- window. Green bar: legacyDrift = the historical 29 with bitDrift=0
                   -- and every legacy lid sameBits+NaN — names the STABLE-29 as the
                   -- NaN artifact in ONE RUN (no cross-run venue variance). The post-fix
                   -- NaN? tag can't do this: it lives inside drift>0, which the fix
                   -- zeroes. Gate-leg diagnostic; delete with the DUMP scaffolding.
                   -- Deliberately LOCAL, not in Viewer.OracleCompare: it exists to
                   -- demonstrate the broken IEEE (==) semantics and dies with the DUMP.
                   sameTLegacy (_,mmA,(ax,ay,az),wrA) (_,mmB,(bx,by,bz),wrB) =
                     mmA == mmB && ax == bx && ay == by && az == bz && wrA == wrB
                   legacyDriftLids = [ k | (k, t) <- Map.toList staticMap'
                                         , Just r <- [Map.lookup k refMap]
                                         , not (sameTLegacy t r) ]
                   sameBitsNaNLids = [ k | k <- legacyDriftLids
                                         , Just t <- [Map.lookup k staticMap']
                                         , Just r <- [Map.lookup k refMap]
                                         , sameTransformBits t r
                                         , tupleHasNaN t ]
                   -- OA1 (a): name the non-finite SOURCE fields (content-cause proof —
                   -- "degenerate scale / un-normalized quat" is hypothesis until read).
                   nanSrcFields so = concat
                     [ if any isNaN [soPosX so, soPosY so, soPosZ so] then "pos " else ""
                     , if any isNaN [soScaleX so, soScaleY so, soScaleZ so] then "scale " else ""
                     , if any isNaN [soRotX so, soRotY so, soRotZ so, soRotW so] then "rot " else "" ]
               hPutStrLn stderr ("[NEARBYFP-ORACLE] f=" ++ show frameCount
                 ++ " nStatic=" ++ show (Map.size staticMap')
                 ++ " driftN=" ++ show drift
                 ++ " (val=" ++ show (length valDriftLids)
                 ++ " keyInc=" ++ show (length keyOnlyIncLids)
                 ++ " keyRef=" ++ show (length keyOnlyRefLids) ++ ")"
                 ++ " legacyDrift=" ++ show (length legacyDriftLids)
                 ++ " bitDrift=" ++ show (length valDriftLids)
                 ++ " sameBitsNaN=" ++ show (length sameBitsNaNLids)
                 ++ (if nearbyFpOracleNegCtlEnabled then " NEGCTL" else "")
                 ++ (if nearbyFpOracleNegCtlValEnabled then " NEGCTL-VAL" else ""))
               -- [NEARBYFP-LEGACY] per-lid classification of the legacy-only drift set
               -- (the former STABLE-29): bitsSame (must be True), composed-NaN, and
               -- WHICH source fields are non-finite. Dump-gated, capped at 40.
               when (nearbyFpOracleDumpEnabled && not (null legacyDriftLids)) $
                 mapM_ (\k -> case (Map.lookup k staticMap', Map.lookup k refMap) of
                          (Just t@(so,_,_,_), Just r) ->
                            hPutStrLn stderr ("[NEARBYFP-LEGACY] lid=" ++ show k
                              ++ " bitsSame=" ++ show (sameTransformBits t r)
                              ++ " composedNaN=" ++ show (tupleHasNaN t)
                              ++ " srcNaN=[" ++ nanSrcFields so ++ "]")
                          _ -> pure ())
                       (take 40 legacyDriftLids)
               -- Verbose class-attribution dump (OPENGIRL_NEARBYFP_ORACLE_DUMP=1).
               -- ROUND-4 (2026-07-13, OA1 classification spec + Q3 deepseq):
               --   * NON-EMISSION ROOT CAUSE (round-3 "3rd instrument failure") was a
               --     FALSE ALARM: the per-lid lines DID emit — every `  [VAL] …` line
               --     begins two-spaces + "[VAL]" and does NOT contain the token
               --     "NEARBYFP", so a `grep NEARBYFP` over the venue .err filtered them
               --     out. The round-3 code was correct (see _dump29.err.txt: 29 VAL
               --     lines/oracle frame). This round adds the OA1 record + a hard
               --     deepseq of BOTH maps so a future venue read is unambiguous and
               --     laziness/lifetime smear (OA1 Q3) is impossible.
               --   * WHAT THE 29 ARE (named from _dump29.err.txt f=245/485/725, STABLE
               --     identical set): all pc=9 (PRIM) statics, own-source UNCHANGED
               --     (COMPOSED-ONLY), cmp=[M44] ONLY (world POSITION wc identical, world
               --     ROTATION differs), every parent-chain hop {static} (NO avatarSub
               --     anywhere → the "statics under avatar subtrees" hypothesis is
               --     REFUTED). i.e. a static child whose composed ROTATION went stale
               --     because an ANCESTOR's rotation changed and the incremental closure
               --     never reached the child. This round emits the CLOSURE-MEMBERSHIP
               --     fields (in refreshSet? parent in terse/angVel/quiet roots? parent
               --     is a spinner? is the parent→child EDGE present in the CACHED
               --     rp2ParentChild the closure walks, vs the FRESH parentChild a
               --     rebuild walks?) that name the exact closure-miss mechanism.
               when (nearbyFpOracleDumpEnabled && drift > 0) $ do
                 -- OA1 Q3: deepseq BOTH candidate maps (their resolved transforms) and
                 -- the drift-lid lists BEFORE the dump loop so nothing is re-forced in a
                 -- stale/smeared context. M44 Float has strict fields (one seq pins all
                 -- 16); Vec3 is a lazy 3-tuple so force each component; wr is a Float.
                 let forceT (_,mm,(cx,cy,cz),wr) = mm `seq` cx `seq` cy `seq` cz `seq` wr `seq` ()
                     forceMap = Map.foldr' (\t () -> forceT t) ()
                 _ <- evaluate (forceMap staticMap')
                 _ <- evaluate (forceMap refMap)
                 _ <- evaluate (length valDriftLids + length keyOnlyIncLids + length keyOnlyRefLids)
                 let avSubCached = rp2AvatarSub st       -- what the incremental refresh classified against
                     avSubRef    = rp2AvatarSub refSt    -- what the rebuild classified against
                     srcBase     = rp2SrcFP st           -- per-lid source-FP baseline the quiet-mover detector compared
                     cachedPC    = rp2ParentChild st     -- parent->children index the INCREMENTAL closure walks
                     -- FRESH parent->children a from-scratch rebuild builds this frame.
                     -- If a moved parent's edge is present here but MISSING from cachedPC,
                     -- the incremental closure cannot reach the child = the escape.
                     freshPC = Map.foldr'
                       (\so acc -> let p = soParentID so
                                   in if p == 0 then acc
                                      else Map.insertWith (++) p [soLocalID so] acc)
                       Map.empty nearbyFresh
                     childInEdge idx par kid =
                       kid `elem` Map.findWithDefault [] par idx
                     -- classify one lid's location for the chain print
                     classify w32 =
                       let inAvC = IntSet.member (fromIntegral w32) avSubCached
                           inAvR = IntSet.member (fromIntegral w32) avSubRef
                           inStat = Map.member w32 (rp2Static st)
                           inNear = Map.member w32 nearbyFresh
                       in if not inNear then "notInNearby"
                          else if inAvC || inAvR
                                 then "avatarSub" ++ (if inAvC && not inAvR then "(cachedOnly)"
                                                      else if inAvR && not inAvC then "(refOnly)" else "")
                          else if inStat then "static"
                          else "nearbyOther"   -- in nearby, neither avatarSub nor static (shouldn't happen)
                     -- FULL root lineage up to 6 hops (OA1: parent + full root lineage).
                     -- Each hop reports classification + pcode + state + whether it is a
                     -- mover (angVel spinner? in this frame's terse/quiet/refresh sets?).
                     angVelOf pSo = soAngVelX pSo /= 0 || soAngVelY pSo /= 0 || soAngVelZ pSo /= 0
                     moverTags w32 pSo =
                       (if angVelOf pSo then "A" else "")
                       ++ (if IntSet.member (fromIntegral w32) terseMoved then "T" else "")
                       ++ (case Map.lookup w32 srcBase of
                             Just base -> if soSrcFP pSo /= base then "Q" else ""
                             Nothing   -> "Q")   -- no baseline = quiet-new
                       ++ (if IntSet.member (fromIntegral w32) refreshSet then "R" else "")
                     chainStr fSo0 = go6 (6 :: Int) (soLocalID fSo0) (soParentID fSo0)
                       where
                         go6 0 _ _ = " …"
                         go6 _ _ 0 = ""   -- reached a root (parentId 0)
                         go6 n childLid p =
                           case Map.lookup p nearbyFresh of
                             Nothing  -> " -> " ++ show p ++ "{notInNearby}"
                             Just pSo ->
                               let mv = moverTags p pSo
                                   edgeC = childInEdge cachedPC p childLid
                                   edgeF = childInEdge freshPC  p childLid
                                   edgeTag = if edgeC == edgeF then ""
                                             else "|EDGE:c=" ++ show edgeC ++ ",f=" ++ show edgeF
                               in " -> " ++ show p
                                    ++ "{" ++ classify p
                                    ++ ",pc=" ++ show (soPCode pSo)
                                    ++ ",st=" ++ show (soState pSo)
                                    ++ (if null mv then "" else "," ++ mv)
                                    ++ edgeTag
                                    ++ "}"
                                    ++ go6 (n - 1) p (soParentID pSo)
                     -- own-source-change vs the STORED baseline (rp2SrcFP), not fresh-vs-fresh
                     ownChangedVsBaseline lid fSo =
                       case Map.lookup lid srcBase of
                         Just base -> soSrcFP fSo /= base
                         Nothing   -> True   -- no baseline (newly present)
                     dumpOne cls lid =
                       let mFresh = Map.lookup lid nearbyFresh
                           mInc   = Map.lookup lid staticMap'
                           mRef   = Map.lookup lid refMap
                           chainOf fSo = show lid ++ "{" ++ classify lid ++ "}" ++ chainStr fSo
                           -- BIT-EXACT component attribution (matches sameTransformBits /
                           -- the driftN count). '/=' on Float would report M44 for a
                           -- NaN-vs-same-NaN transform (byte-identical) — the false
                           -- positive that hid the STABLE-29 class. A trailing NaN? tag
                           -- flags a transform component that is IEEE-NaN on either side,
                           -- so a future venue read names the class outright.
                           bne a b = castFloatToWord32 a /= castFloatToWord32 b
                           m44Ne (V4 (V4 a0 a1 a2 a3) (V4 a4 a5 a6 a7) (V4 a8 a9 aa ab) (V4 ac ad ae af))
                                 (V4 (V4 b0 b1 b2 b3) (V4 b4 b5 b6 b7) (V4 b8 b9 ba bb) (V4 bc bd be bf)) =
                             or (zipWith bne [a0,a1,a2,a3,a4,a5,a6,a7,a8,a9,aa,ab,ac,ad,ae,af]
                                             [b0,b1,b2,b3,b4,b5,b6,b7,b8,b9,ba,bb,bc,bd,be,bf])
                           m44HasNaN (V4 (V4 a0 a1 a2 a3) (V4 a4 a5 a6 a7) (V4 a8 a9 aa ab) (V4 ac ad ae af)) =
                             any isNaN [a0,a1,a2,a3,a4,a5,a6,a7,a8,a9,aa,ab,ac,ad,ae,af]
                           cmpTxt = case (mInc, mRef) of
                             (Just (_,mmA,(ax,ay,az),wrA), Just (_,mmB,(bx,by,bz),wrB)) ->
                               " cmp=[" ++ (if m44Ne mmA mmB then "M44 " else "")
                                        ++ (if bne ax bx || bne ay by || bne az bz then "wc " else "")
                                        ++ (if bne wrA wrB then "wr" else "")
                                        ++ (if m44HasNaN mmA || m44HasNaN mmB
                                              || any isNaN [ax,ay,az,bx,by,bz,wrA,wrB]
                                              then " NaN?" else "") ++ "]"
                             (Nothing, Just _) -> " cmp=[INC-MISSING]"
                             (Just _, Nothing) -> " cmp=[REF-MISSING]"
                             _                 -> " cmp=[neither]"
                       in case mFresh of
                            Just fSo ->
                              let par        = soParentID fSo
                                  inRefresh  = IntSet.member (fromIntegral lid) refreshSet
                                  parInTerse = IntSet.member (fromIntegral par) terseMoved
                                  parInQuiet = par `elem` quietRoots
                                  mPar       = Map.lookup par nearbyFresh
                                  parSpin    = maybe False angVelOf mPar
                                  parInRefr  = IntSet.member (fromIntegral par) refreshSet
                                  edgeCached = childInEdge cachedPC par lid
                                  edgeFresh  = childInEdge freshPC  par lid
                                  inBothCand = Map.member lid staticMap' && Map.member lid refMap
                              in "  [" ++ cls ++ "] lid=" ++ show lid
                                 ++ " loc=" ++ classify lid
                                 ++ " parent=" ++ show par
                                 ++ " pc=" ++ show (soPCode fSo)
                                 ++ " st=" ++ show (soState fSo)
                                 ++ cmpTxt
                                 ++ (if ownChangedVsBaseline lid fSo
                                       then " OWN-MOVED" else " COMPOSED-ONLY")
                                 ++ " self[refresh=" ++ show inRefresh
                                 ++ " bothCand=" ++ show inBothCand ++ "]"
                                 ++ " par[spin=" ++ show parSpin
                                 ++ " terse=" ++ show parInTerse
                                 ++ " quiet=" ++ show parInQuiet
                                 ++ " refresh=" ++ show parInRefr
                                 ++ " edgeCached=" ++ show edgeCached
                                 ++ " edgeFresh=" ++ show edgeFresh ++ "]"
                                 ++ " chain: " ++ chainOf fSo
                            Nothing ->
                              "  [" ++ cls ++ "] lid=" ++ show lid
                              ++ " (not in nearbyFresh — refMap-only phantom)"
                                 ++ cmpTxt
                 -- edge-drift roll-up: how many drift lids have a parent→child edge
                 -- present in the FRESH index but MISSING from the CACHED index the
                 -- incremental closure walks (the direct tell for rp2ParentChild
                 -- staleness = the leading closure-miss mechanism).
                 let edgeMissLids =
                       [ lid
                       | lid <- valDriftLids ++ keyOnlyIncLids ++ keyOnlyRefLids
                       , Just fSo <- [Map.lookup lid nearbyFresh]
                       , let par = soParentID fSo
                       , par /= 0
                       , not (childInEdge cachedPC par lid)
                       , childInEdge freshPC par lid ]
                 hPutStrLn stderr ("[NEARBYFP-DUMP] f=" ++ show frameCount
                   ++ " val=" ++ show (length valDriftLids)
                   ++ " keyInc=" ++ show (length keyOnlyIncLids)
                   ++ " keyRef=" ++ show (length keyOnlyRefLids)
                   ++ " | structGen=" ++ show structGen
                   ++ " curGen=" ++ show curGen
                   ++ " terseN=" ++ show (IntSet.size terseMoved)
                   ++ " refreshN=" ++ show (IntSet.size refreshSet)
                   ++ " cachedPCsize=" ++ show (Map.size cachedPC)
                   ++ " freshPCsize=" ++ show (Map.size freshPC)
                   ++ " edgeMissN=" ++ show (length edgeMissLids)
                   ++ " (moverTags on chain hops: A=angVel T=terse Q=quiet-src-delta R=inRefreshSet)")
                 mapM_ (hPutStrLn stderr . dumpOne "VAL")    (take 40 valDriftLids)
                 mapM_ (hPutStrLn stderr . dumpOne "KEYINC") (take 20 keyOnlyIncLids)
                 mapM_ (hPutStrLn stderr . dumpOne "KEYREF") (take 20 keyOnlyRefLids)
             pure st { rp2Static = staticMap', rp2SrcFP = srcFPMap' }
  -- Avatar subtrees re-resolve fresh every frame with the live jointLookup.
  --
  -- A1a (2026-07-26) — STRICT AT CONSTRUCTION. The generator pattern below is the
  -- NF shape of 'forceT' (the oracle's static-map force, ~120 lines up) and of
  -- SceneDoubleBuffer's 'forceM44'/'forceVec3': M44 is V4 (V4 Float) and Vec3 is a
  -- lazy 3-tuple, so both need the inner bangs. Matching it forces the row when the
  -- 'res' SPINE is forced ('evaluate (length res)' below) — i.e. inside THIS
  -- function, inside the worker's 'resolve' bracket.
  --
  -- Left lazy (the pre-A1a form), every row's mm/wc/wr stayed a thunk that the
  -- worker's LATER cullSort stage materialized: ~3.9us/entry over the ~18k avatar
  -- rows that are 84% of 'res', billed to the wrong stage, plus ~3 thunk
  -- alloc+entry+update frames per row per frame. rp2Static has a SMALLER version of
  -- the same problem: its rows are built once and CARRIED, so the tax is paid once
  -- per row rather than every frame; avatarDyn is rebuilt from scratch every frame,
  -- so its rows are fresh thunks by construction and the tax recurs forever.
  --
  -- A1b CORRECTION (INC-3, 2026-07-27): "paid on the frame that creates them" was
  -- only true for rows that were VISIBLE on that frame — the cullSort force pass
  -- runs over 'visible', so a static row created while CULLED kept its thunks
  -- indefinitely, and paid them on whichever later frame first demanded it. A1b
  -- (both staticMap sites above) closes that hole by forcing at construction, which
  -- is what makes "every row of res is NF" a construction invariant rather than a
  -- statement about the common case.
  --
  -- WHEN, not WHAT: identical values, asserted by [NEARBYFP-ORACLE] (statics) and
  -- [CULLSORT-MT-ORACLE] (the full visible sequence). One honest cost: a CULLED
  -- avatar row's 'mm' is now composed, where the lazy path never demanded it (the
  -- cull reads only wc/wr, and the transform force pass runs on visible rows only).
  -- That is the price of the "row is NF by construction" invariant; it is visible
  -- as resolve= rising by less than cullSort= falls on [DBUF-BUILD].
  let avatarDyn = [ t
                  | lidI <- IntSet.toList (rp2AvatarSub st')
                  , Just so <- [Map.lookup (fromIntegral lidI) nearbyFresh]
                  , Just t@( _
                           , V4 (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)
                                (V4 !_ !_ !_ !_) (V4 !_ !_ !_ !_)
                           , (!_, !_, !_)
                           , !_ ) <- [resolveOne so] ]
  -- ── THE INVARIANT INC-3 RESTS ON ──────────────────────────────────────────
  -- Every row of 'res' is NF (not merely WHNF) the moment the spine below is
  -- forced. 'res' has exactly TWO classes and both are now strict at construction:
  --
  --   rp2Static — A1b (both construction sites above: 'fullRebuild' and the
  --               incremental 'staticMap''). New/refreshed rows are forced on the
  --               frame that builds them; carried rows are NF by induction.
  --   avatarDyn — A1a (the generator directly above). Rebuilt fresh every frame
  --               and forced as the 'res' spine is forced, in THIS bracket.
  --
  -- There is no third class: 'res' is literally the concatenation of the two, and
  -- the worker's ONLY resolve entry point is this function (SceneDoubleBuffer
  -- imports 'resolveTransformsP2' alone; 'resolveTransformsCpp' is render/oracle
  -- side). 'hudRes' is a SEPARATE list that is NOT part of 'res', is never culled
  -- or sorted, and keeps its own force in 'forceBundleLean' — deliberately left
  -- lazy here and NOT covered by this invariant.
  --
  -- Consequence, and the reason this is worth the strictness: the cullSort stage
  -- no longer has to re-force what resolve already forced. See INC-3 in
  -- SceneDoubleBuffer's 'cullSortRelocArm'.
      !res = Map.elems (rp2Static st') ++ avatarDyn
      -- INC-3: the shared 'buildHudResolved' (was a verbatim copy of the same
      -- comprehension). Same inputs, same order, same floor.
      !hudRes = buildHudResolved objects nearbyFresh
  _ <- evaluate (length res)
  _ <- evaluate (length hudRes)
  writeIORef stateRef st'
  pure (res, hudRes)

-- ================================================================
-- C++ transform resolve (cpp-scene-graph SLICE 1+2)
-- ================================================================
-- SLICE 2: the C++ resolve now handles the ATTACHMENT/joint branch too, so the
-- WHOLE nearby set (roots + normal parent-child + avatars + their attachments)
-- is resolved in C++. There is no longer a Haskell-resolved avatarDyn remainder.
-- The avatar joint world-matrices are packed off-heap (avatarLidsBuf/jointMatsBuf
-- by 'packJointMats') and passed RAW; the C++ decomposes + composes them.
--
-- The C input buffer is marshaled from the RAW objects (objectsRaw, angVel NOT
-- applied) so the C++ applyAngVel (self-excluded by selfUUID) reproduces the
-- Haskell objectsAngVel bit-for-bit. The re-zip attaches the angVel-applied
-- SceneObject record (from nearbyFresh = objectsAngVel ∩ nearbyAll, exactly as
-- P2 does) but the transform (mm/wc/wr) comes from C++. mm is un-transposed
-- from C++'s column-major layout back to the row-major M44 via columnMajorToM44.
--
-- hudRes is computed in Haskell identically to resolveTransformsP2 (HUD stays
-- Haskell all slices — buildHUDObjectDraw has a different remap + camera case).
--
-- The A/B oracle (OPENGIRL_SCENE_RESOLVE_ORACLE) compares this against the FULL
-- resolveTransformsP2 (which still resolves avatar subtrees + attachments in
-- Haskell via avatarDyn) — so the oracle's coverage now INCLUDES attachments.
-- THE ORACLE MUST RUN AT A LIVE ANIMATING CROWD: a rest-only scene false-passes
-- the animated-branch trap (the final compose's parent-rot = jointWorldRot=animRot,
-- not avatarRot — identical only when joints are at rest).
{-# INLINE resolveTransformsCpp #-}
resolveTransformsCpp
  :: Ptr ResolveInput            -- ^ persistent compact input buffer (>= maxObjects * resolveInputSize)
  -> Ptr OutXform                -- ^ persistent OutXform output buffer (>= maxObjects)
  -> Word32                      -- ^ maxObjects (buffer capacity in elements)
  -> BS.ByteString               -- ^ selfUUID (16-byte agent UUID; angVel-excluded)
  -> Float                       -- ^ angvelTime' (monotonic)
  -> Ptr Word32                  -- ^ avatarLidsBuf (nAvatars; packed by packJointMats)
  -> Ptr Float                   -- ^ jointMatsBuf (nAvatars * NJ * 16; packed by packJointMats)
  -> Word32                      -- ^ nAvatars (number of packed avatars)
  -> Map.Map Word32 SceneObject  -- ^ nearbyAll
  -> Map.Map Word32 SceneObject  -- ^ objectsAngVel (angVel-applied lookup map; re-zip record)
  -> Map.Map Word32 SceneObject  -- ^ objectsRaw (raw rotations; marshaled to C++ for angVel reproduction)
  -> IO ([(SceneObject, M44 Float, Vec3, Float)],
         [(SceneObject, M44 Float, Vec3, Float)])
resolveTransformsCpp inBuf outBuf maxObjects selfUUID angvelTime avatarLidsBuf jointMatsBuf nAvatars nearbyAll objectsAngVel objectsRaw = do
  -- nearbyFresh: the angVel-applied SceneObjects in the nearby set (== P2).
  let !nearbyFresh = Map.intersectionWith (\fresh _old -> fresh) objectsAngVel nearbyAll
  -- SLICE 2: ALL nearby objects go to C++ (incl. avatar subtrees + attachments).
  -- Marshal from RAW rotations so C++'s applyAngVel reproduces objectsAngVel.
      !cppInputs = [ Map.findWithDefault so (soLocalID so) objectsRaw
                   | so <- Map.elems nearbyFresh ]
  -- Marshal the COMPACT input buffer (cap to maxObjects). Only the ~78
  -- resolve-relevant bytes per object are copied (ResolveInput), not the full
  -- 2633-byte CSceneObject — same source data, same set/order → bit-perfect.
  let nIn = min (length cppInputs) (fromIntegral maxObjects)
  !_ <- foldM (\ !i so -> do
                  poke (castPtr inBuf `plusPtr` (i * resolveInputSize)) (sceneObjectToResolveInput so)
                  pure (i + 1))
              (0 :: Int) (take nIn cppInputs)
  -- Call the C++ resolve (attachments composed against the packed joint mats).
  nOut <- BSU.unsafeUseAsCStringLen selfUUID $ \(selfPtr, _) ->
            c_scene_resolve_transforms inBuf (fromIntegral nIn)
              (castPtr selfPtr) angvelTime avatarLidsBuf jointMatsBuf nAvatars
              outBuf maxObjects
  -- Peek + re-zip the C++ rows. mm column-major → row-major M44; SceneObject
  -- record from nearbyFresh (== P2's attached record).
  cppRes <- peekRows outBuf (fromIntegral nOut) nearbyFresh
  let !res = cppRes
      !hudRes = buildHudResolved objectsAngVel nearbyFresh   -- INC-3: shared
  _ <- evaluate (length res)
  _ <- evaluate (length hudRes)
  pure (res, hudRes)

-- | Brick 4 (frameprep): the C++ resolve WITHOUT the peekRows `resolved` rebuild.
-- Marshals the SAME compact inputs (Map.elems nearbyFresh, lid-ascending) + calls
-- scene_resolve_transforms (filling g_resolvedXform + g_resolvedCull, which the
-- C++ cull + scene_resolve_get_ordered_visible consume), then returns the emitted
-- row COUNT (nOut), the @nearbyFresh@ re-zip map (for the ordered-visible
-- readback's Map.lookup), and @hudRes@ (FIX #2 — HUD stays Haskell, computed every
-- frame IDENTICALLY to resolveTransformsCpp). Does NOT build the boxed ~16-20k
-- `resolved` list — that is the whole point of the brick. The caller builds
-- `visible` (~6k) directly from the C++ distance-ordered readback. The input set +
-- order are byte-identical to resolveTransformsCpp, so g_thisVis emit order (and
-- thus the stable-sort tie-break) matches the OLD path exactly.
{-# INLINE resolveTransformsCppFramePrep #-}
resolveTransformsCppFramePrep
  :: Ptr ResolveInput -> Ptr OutXform -> Word32 -> BS.ByteString -> Float
  -> Ptr Word32 -> Ptr Float -> Word32
  -> Map.Map Word32 SceneObject -> Map.Map Word32 SceneObject -> Map.Map Word32 SceneObject
  -> IO (Word32, Map.Map Word32 SceneObject, [(SceneObject, M44 Float, Vec3, Float)])
       -- ^ (nOut emitted, nearbyFresh, hudResolved)
resolveTransformsCppFramePrep inBuf outBuf maxObjects selfUUID angvelTime
                              avatarLidsBuf jointMatsBuf nAvatars
                              nearbyAll objectsAngVel objectsRaw = do
  let !nearbyFresh = Map.intersectionWith (\fresh _old -> fresh) objectsAngVel nearbyAll
      !cppInputs = [ Map.findWithDefault so (soLocalID so) objectsRaw
                   | so <- Map.elems nearbyFresh ]
  let nIn = min (length cppInputs) (fromIntegral maxObjects)
  !_ <- foldM (\ !i so -> do
                  poke (castPtr inBuf `plusPtr` (i * resolveInputSize)) (sceneObjectToResolveInput so)
                  pure (i + 1))
              (0 :: Int) (take nIn cppInputs)
  nOut <- BSU.unsafeUseAsCStringLen selfUUID $ \(selfPtr, _) ->
            c_scene_resolve_transforms inBuf (fromIntegral nIn)
              (castPtr selfPtr) angvelTime avatarLidsBuf jointMatsBuf nAvatars
              outBuf maxObjects
  let !hudRes = buildHudResolved objectsAngVel nearbyFresh   -- INC-3: shared
  _ <- evaluate (length hudRes)
  pure (nOut, nearbyFresh, hudRes)

-- | The HUD resolve, in ONE place.
--
-- RESOLVE RELOCATION INC-3. This expression had FOUR live copies once the worker
-- needed one ('resolveTransformsP2', 'resolveTransformsCpp',
-- 'resolveTransformsCppFramePrep', and INC-3's engine-driven worker arm). They
-- were byte-identical, and they have to STAY byte-identical: 'hudRes' is the one
-- list INC-3 does NOT move to the engine, so the arm the worker runs and the arm
-- the render thread runs on an @mBundle == Nothing@ frame must produce the same
-- HUD or a TP/frame-0 boundary shows a different HUD for one frame. A shared
-- function makes that a compile-time fact instead of a four-way copy discipline.
--
-- HUD STAYS HASKELL, all slices: 'buildHUDObjectDraw' has a different remap and a
-- different camera case from the world path, it is a ~40-row list rather than a
-- ~21k one, and it is never culled or sorted — so there is nothing here for the
-- engine to win and a real correctness surface to lose. Design 7.2, verbatim.
--
-- The 0.005 scale floor is NOT a tidy-up target: it was 0.02 and real 0.01-0.019
-- BUTTON prims were being render-filtered (the "green button never turns red"
-- class, 2026-07-11). Scripts hide via ALPHA, not scale, so only degenerate
-- zero-scale records need a floor at all.
{-# INLINE buildHudResolved #-}
buildHudResolved
  :: Map.Map Word32 SceneObject   -- ^ objectsAngVel (the record + the parent lookup)
  -> Map.Map Word32 SceneObject   -- ^ nearbyFresh (the candidate set, lid-ascending)
  -> [(SceneObject, M44 Float, Vec3, Float)]
buildHudResolved objectsAngVel nearbyFresh =
  [ (so, mm, wc, wr)
  | so <- Map.elems nearbyFresh
  , soPCode so /= llPcodeAvatar
  , let Scale (V3 sx' sy' sz') = soScale so
  , max sx' (max sy' sz') >= 0.005
  , Just (mm, wc, wr) <- [buildHUDObjectDraw objectsAngVel so] ]

-- | lane-HPFEED SDBW (2026-11-26): 'buildHudResolved' over a CANDIDATE lid list instead of every
-- nearby row. The three tests below are 'buildHudResolved''s own, line for line, and that function
-- is left untouched: it is the @OPENGIRL_SDBW_HUD=0@ arm and the sdbw-hud-selftest's reference.
--
-- Equal to @buildHudResolved objectsAngVel nearbyFresh@ whenever @lids@ is lid-ascending and
-- contains every lid whose row passes the tests: a row that fails them yields nothing on either
-- side, and 'Map.lookup' hands back the same record 'Map.elems' does. The engine's candidate set
-- is such a superset (engine/scene_resolve.cpp, sdbwBuildHudCandidates).
{-# INLINE buildHudResolvedFrom #-}
buildHudResolvedFrom
  :: Map.Map Word32 SceneObject   -- ^ objectsAngVel (the record + the parent lookup)
  -> Map.Map Word32 SceneObject   -- ^ nearbyFresh
  -> [Word32]                     -- ^ candidate lids, ascending
  -> [(SceneObject, M44 Float, Vec3, Float)]
buildHudResolvedFrom objectsAngVel nearbyFresh lids =
  [ (so, mm, wc, wr)
  | lid <- lids
  , Just so <- [Map.lookup lid nearbyFresh]
  , soPCode so /= llPcodeAvatar
  , let Scale (V3 sx' sy' sz') = soScale so
  , max sx' (max sy' sz') >= 0.005
  , Just (mm, wc, wr) <- [buildHUDObjectDraw objectsAngVel so] ]

-- | lane-HPFEED SDBW (2026-11-26): THE bit rule for two HUD lists, used by the sdbw-hud-selftest
-- exe (the in-viewer [SDBW-HUD-ORACLE] that shared it was DIAG and is deleted). Row-by-row, in order: (mismatch count, first differing lid; 0 = none). A length
-- difference counts one per unmatched row and names the first unmatched row's lid.
sdbwHudCompare
  :: [(SceneObject, M44 Float, Vec3, Float)] -> [(SceneObject, M44 Float, Vec3, Float)] -> (Int, Word32)
sdbwHudCompare = go 0 0
 where
  lidOf (so, _, _, _) = soLocalID so
  go :: Int -> Word32 -> [(SceneObject, M44 Float, Vec3, Float)] -> [(SceneObject, M44 Float, Vec3, Float)]
     -> (Int, Word32)
  go !m !fl (r : rs) (g : gs)
    | sdbwHudRowEq r g = go m fl rs gs
    | otherwise        = go (m + 1) (if m == 0 then lidOf r else fl) rs gs
  go !m !fl rs gs =
    let !extra = length rs + length gs
        !fl'   = case rs ++ gs of
                   (x : _) | m == 0 -> lidOf x
                   _                -> fl
    in (m + extra, fl')

-- | Bit equality of two HUD rows: same lid, and the 16 matrix floats, the world centre and the
-- radius equal as raw IEEE words (so -0.0 /= 0.0 and a NaN equals only its own bit pattern).
sdbwHudRowEq :: (SceneObject, M44 Float, Vec3, Float) -> (SceneObject, M44 Float, Vec3, Float) -> Bool
sdbwHudRowEq (soA, mA, (ax, ay, az), ar) (soB, mB, (bx, by, bz), br) =
  soLocalID soA == soLocalID soB
  && bitsM mA == bitsM mB
  && map castFloatToWord32 [ax, ay, az, ar] == map castFloatToWord32 [bx, by, bz, br]
 where
  bitsM :: M44 Float -> [Word32]
  bitsM (V4 (V4 a b c d) (V4 e f g h) (V4 i j k l) (V4 m n o p)) =
    map castFloatToWord32 [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p]

-- | Peek nOut OutXform rows and re-zip each by localId against nearbyFresh,
-- un-transposing the column-major mm to a row-major M44. Rows whose lid is not
-- in nearbyFresh (should not happen — every C++ input came from nearbyFresh)
-- are dropped. Strict-bang the accumulator + all transform fields so the
-- reused output buffer is not read next frame through a thunk.
{-# INLINE peekRows #-}
peekRows
  :: Ptr OutXform
  -> Int
  -> Map.Map Word32 SceneObject
  -> IO [(SceneObject, M44 Float, Vec3, Float)]
peekRows outBuf nOut nearbyFresh = go (nOut - 1) []
  where
    go i acc
      | i < 0 = pure acc
      | otherwise = do
          ox <- peekElemOff outBuf i
          let !lid = oxLocalId ox
          case Map.lookup lid nearbyFresh of
            Nothing -> go (i - 1) acc   -- orphaned row (defensive)
            Just so -> do
              let !mm = columnMajorToM44 (oxMM ox)
                  !wx = oxWcX ox
                  !wy = oxWcY ox
                  !wz = oxWcZ ox
                  !wr = oxWr ox
                  !t  = (so, mm, (wx, wy, wz), wr)
              go (i - 1) (t : acc)

-- | Frustum culling: extract 6 planes from VP matrix, test bounding spheres.
-- Returns (visible objects, culled count).
{-# INLINE frustumCull #-}
frustumCull
  :: Vec3   -- ^ actualCamEng (engine camera position)
  -> Vec3   -- ^ focus (camera target)
  -> Int    -- ^ winW
  -> Int    -- ^ winH
  -> LensShift  -- ^ lens shifts X and Y (G2; same render-frame projection)
  -> Word32 -- ^ myAvLocalID (own avatar, always visible)
  -- INC-4: the SHIPPED row, three fields. The predicate is @sphereInFrustum wc wr@
  -- and the always-visible test reads @so@ — the matrix was carried through this
  -- function and never looked at, on both the culled and the surviving side.
  -> [(SceneObject, Vec3, Float)]  -- ^ resolved
  -> ([(SceneObject, Vec3, Float)], Int, Int)
     -- ^ (visible, primCount, culledCount)
frustumCull actualCamEng focus winW winH lensShift myAvLocalID resolved =
  let aspect = fromIntegral winW / max 1.0 (fromIntegral winH) :: Float
      vpView = columnMajorToM44 (mat4LookAt actualCamEng focus (0, 1, 0))
      vpProj = columnMajorToM44 (setProjLensShift lensShift (mat4Perspective (radians 60) aspect 0.1 1000))
      V4 r0 r1 r2 r3 = vpProj !*! vpView  -- rows of VP
      -- Project #28: plane equations are scale-equivalent for points but not
      -- for spheres. Normalize once so the existing radius margin is measured
      -- in world units and edge-straddling bounds are kept conservatively.
      frustumPlanes = map normalizeFrustumPlane
        [ r3 + r0    -- left
        , r3 - r0    -- right
        , r3 + r1    -- bottom
        , r3 - r1    -- top
        , r3 + r2    -- near
        , r3 - r2 ]  -- far
      sphereInFrustum (cx, cy, cz) radius =
        let r = radius * 1.5  -- generous 50% margin
        in all (\(V4 a b c d) -> a*cx + b*cy + c*cz + d >= negate r) frustumPlanes
      -- Build set of direct attachment root IDs (parentID == avatar)
      directAttachIDs = if myAvLocalID == 0 then Set.empty
        else Set.fromList [ soLocalID so | (so, _, _) <- resolved
                          , soParentID so == myAvLocalID ]
      isMyAvatarOrAttach so = myAvLocalID /= 0 &&
        (soLocalID so == myAvLocalID
         || soParentID so == myAvLocalID
         || Set.member (soParentID so) directAttachIDs)
      visible = [ x | x@(so, wc, wr) <- resolved
                    , isMyAvatarOrAttach so || sphereInFrustum wc wr ]
      primCount = length resolved
      culledCount = primCount - length visible
  in (visible, primCount, culledCount)
