{-# LANGUAGE BangPatterns #-}
-- | Phase 0E: Asset UUID collection + batch download requests extracted from OpenGirl.hs.
module Viewer.AssetCollect
  ( AssetCollectResult(..)
  , collectAssetUUIDs
  , requestAssetDownloads
  , requestAssetDownloadsWithReflection
  , ReqSpans(..)          -- PHASELEAF (2026-08-23): the requestMs interior, 6 leaves + inner total
  , bakedTEIndices
  , bakedRegions        -- 2026-08-02: the asset vacuum builds bake URLs from the same table
  , takeRepubCounters   -- Change C (2026-07-11): (repubSkip, repubFire) cumulative liveness counters
  , takeReqBakedMs      -- mission 33: per-frame live baked-block leaf
  , setLegacyMapOnly    -- RICH2 MAT2: map-only request UUIDs, published at the collect swap
  , getLegacyMapOnly    -- RICH2 MAT4: the same set, read at the in-frustum publish
  , setLegacyMapOnlyF3  -- MAT S9: the pre-S9 map-only set, for F3 only
  , getLegacyMapOnlyF3
  ) where

import Viewer.LaunchManifest (maskAvatarId)
import Data.IORef
import Data.Bits (xor)
import Data.Char (ord)
import Data.Int (Int64)
import Data.Word (Word8, Word32, Word64)
import Data.List (foldl', sortOn, partition)
import Control.Monad (when, unless, forM_, foldM)
import System.IO (hFlush, stdout)
import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTime, getMonotonicTimeNSec)
import qualified Data.ByteString as BS   -- MAT S2: the held set's 16-byte UUID buffer
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Data.Time.Clock (getCurrentTime, diffUTCTime)  -- Phase 2 sub-timing (remove after investigation)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)

import LLCommon.UUID (LLUUID, uuidToString, isNull, isBakedSentinel, uuidBytes)
import LLPrimitive.TreeSpecies (treeSpeciesTexture, grassSpeciesTexture)
import Viewer.SceneTypes
import Viewer.PrimGeom (isLikelyRealUUID, llPcodeAvatar, llPcodeLegacyTree, llPcodeLegacyGrass)
import qualified Viewer.OraclePhase as OPh
import Viewer.TextureCache
  ( TextureCache, BakedRequestResult(..), requestTextures, requestTexturesPrio
  , requestBakedTextures, getTextureCacheGeneration, setTexCacheFrame )
import Viewer.MeshCache
  ( MeshCache, requestMeshesForReflection, requestMeshesDeltaForReflection, meshRequestChangeSignal, setMeshFetchContext
  , runMeshRedrive )
-- Change C (2026-07-11): cheap texture-side scalar change signals (no Set builds /
-- no worker serialization) — total resolved-UUID count + pending-upload count.
import Renderer.FFI (rendererGetTextureUUIDCount, rendererGetPendingTextureUploadCount)
import Viewer.Frame.PhaseLeaf (plNow)
import Viewer.GLTFMaterialCache
  ( GLTFMatCache, GLTFMatEntry, gltfMatTextureUUIDs, requestGLTFMaterials )
import qualified Viewer.Frame.TelPhase as TPH  -- [TELPHASE R5 2026-09-14] diagnostic-cadence de-clustering
import Viewer.SculptCache (SculptCache, requestSculpts)
import Viewer.MapSharp (setMapOnlyTextures)  -- MAT S3: mirror of the map-only set

-- | Result of the single-pass UUID collection fold.
data AssetCollectResult = AssetCollectResult
  { acrTexSet      :: !(Set.Set LLUUID)
  , acrMeshSet     :: !(Set.Set LLUUID)
  , acrMatSet      :: !(Set.Set LLUUID)
  , acrSculptKeys  :: ![(LLUUID, Word8)]
  , acrAvatars     :: ![SceneObject]
  , acrBakedUUIDs  :: !(Set.Set LLUUID)
  , acrAvatarMeshSet :: !(Set.Set LLUUID)  -- ^ Mesh UUIDs for avatar attachments (priority download)
  , acrAvatarTexSet  :: !(Set.Set LLUUID)
    -- ^ Texture UUIDs on avatars + their attachments. Phase B priority classes
    -- (2026-06-11 yeuph design): world structure (ground/buildings) fetches
    -- BEFORE avatar textures — this set is the class partition key.
  }

-- | LIVE mesh-decision profiling gate (OPENGIRL_PUMP_PROFILE=1, default-off) — shared with
-- MeshCache. When ON, the mesh request block logs [MESHSPLIT] toList/sort/pump timings on any
-- frame >80ms. See memory/project_replay_confound_mesh_lows_2026-06-15.md.
{-# NOINLINE pumpProfileEnabled #-}
pumpProfileEnabled :: Bool
pumpProfileEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PUMP_PROFILE"
  pure (v == Just "1" || v == Just "true")

-- | Rung-1 mod-60 stagger (2026-07-03): request-sort memo. The four download
-- priority sorts consume ONLY swap-published inputs (distMap/sizeMap/
-- avatarTexSet/bakedUUIDs — all change together on a collect publish = pubGen
-- bump) plus the request sets, which are grow-only between publishes (departed
-- UUIDs are evicted only at the swap) — covered exactly by their sizes. So
-- (pubGen, sizes) is an exact invalidation key: steady state re-sorts ~1/60
-- frames instead of every frame; during load the sets grow nearly every frame
-- so the memo self-disables (old behavior); TP/overflow bumps pubGen every
-- swap. Single consumer (render loop) — plain IORef is safe.
-- [REQMESH-L1'] (lane-HPSCENE 2026-11-25): the Int after the mesh list is its length, taken by the
-- once-per-build force at the store (already evaluated when stored).
data ReqSortCache = ReqSortCache !Int !Int !Int !Int !Int
                                 [LLUUID] [LLUUID] Int [LLUUID] [(LLUUID, Word8)]

{-# NOINLINE reqSortCacheRef #-}
reqSortCacheRef :: IORef ReqSortCache
reqSortCacheRef = unsafePerformIO $
  newIORef (ReqSortCache (-1) (-1) (-1) (-1) (-1) [] [] 0 [] [])

-- | Change C (2026-07-11): request republish-skip memo. The full republish
-- (needed-filter + snapshot Set-builds for the texture / mesh / gltf-material /
-- sculpt lanes) runs every frame today; the mesh pump alone rebuilds FOUR engine
-- UUID snapshots into Sets per frame (the worst offender). It is pure re-publish:
-- re-offering an IDENTICAL list to the worker queues is deleted work. We skip it
-- when NONE of these moved since the last republish:
--   (a) pubGen (a collect-publish swap/seed — new objects entered the request sets)
--   (b) the engine resolved/inflight/dropped state (a cheap scalar change signal:
--       texture UUID-count + pending-upload-count, mesh staging-bytes + tier-gen)
--   (c) the this-frame arrival delta is non-empty (the 2b promptness pump; it still
--       runs every frame regardless — see below)
--   (d) a mod-30 self-heal backstop (re-offer for the atlas-pressure-gated tail /
--       any transition the coarse scalar signal missed).
-- OPENGIRL_REQUEST_REPUBLISH_SKIP=0 restores the per-frame republish byte-identically.
{-# NOINLINE repubSkipEnabled #-}
repubSkipEnabled :: Bool
repubSkipEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REQUEST_REPUBLISH_SKIP"
  pure (v /= Just "0")

-- | Last republish's change signal: (pubGen, texUuidCount, texPendingUploads,
-- meshStagingBytes, meshTierGen). Sentinel pubGen=-1 forces the first pass to fire.
-- Single consumer (render loop) — plain IORef is safe.
{-# NOINLINE repubStateRef #-}
repubStateRef :: IORef (Int, Word32, Word32, Word64, Word64)
repubStateRef = unsafePerformIO $ newIORef (-1, 0, 0, 0, 0)

-- | Cumulative (repubSkip, repubFire) counters — the liveness + falsifier signal,
-- read (no reset) by the [CollectShard] oracle line.
{-# NOINLINE repubCountRef #-}
repubCountRef :: IORef (Int, Int)
repubCountRef = unsafePerformIO $ newIORef (0, 0)

-- | Read the cumulative (repubSkip, repubFire) counters. NOT reset-on-read: the
-- monotone totals are the liveness proof (both >0 = the skip memo is live and
-- still firing).
takeRepubCounters :: IO (Int, Int)
takeRepubCounters = readIORef repubCountRef

-- | reqBaked generation memo (mission 33, 2026-08-24).
--
-- PIN CLASSES: the memo, its pub-generation derivation cache and the live baked
-- request callee remain PIN_RENDER on the existing render-thread call path.
-- There is no fork, queue, ownership transfer or new sole-forcer domain.
--
-- The empty result is valid only for this exact key.  `bmNextWake = Nothing`
-- represents +infinity; `Just t` is the earliest failed bake below the lifetime
-- retry cap.  A wall-clock transition can therefore invalidate the memo without
-- any generation/state mutation (the C6 trap).
data BakedMemoState = BakedMemoState
  { bmPubGen        :: !Int
  , bmTexGeneration :: !Int
  , bmAppearanceUrl :: !String
  , bmNeededWasZero :: !Bool
  , bmNextWake      :: !(Maybe Double)
  }

{-# NOINLINE bakedMemoStateRef #-}
bakedMemoStateRef :: IORef BakedMemoState
bakedMemoStateRef = unsafePerformIO $
  newIORef (BakedMemoState (-1) (-1) "" False Nothing)

type BakedAvatarRequests = [(String, [(String, LLUUID)])]

-- Lever B+: avatar UUID + baked-pair derivation depends only on the collect
-- publication.  The OFF arm deliberately does not consume this cache.
data BakedDerivationCache = BakedDerivationCache !Int BakedAvatarRequests

{-# NOINLINE bakedDerivationCacheRef #-}
bakedDerivationCacheRef :: IORef BakedDerivationCache
bakedDerivationCacheRef = unsafePerformIO $
  newIORef (BakedDerivationCache (-1) [])

-- Default ON, exact required opt-out spelling.
{-# NOINLINE bakedMemoEnabled #-}
bakedMemoEnabled :: Bool
bakedMemoEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REQBAKED_MEMO"
  pure (v /= Just "0")

-- Negative control: force the otherwise-valid memo stale so every eligible
-- frame re-runs the real needed derivation.  Replay/debug only, default OFF.
{-# NOINLINE bakedMemoForceStale #-}
bakedMemoForceStale :: Bool
bakedMemoForceStale = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REQBAKED_MEMO_FORCE_STALE"
  pure (v == Just "1")

-- Exact-offer oracle.  Correctness legs arm this in BOTH memo arms; performance
-- legs leave it off so a full input comparison cannot pollute the leaf it audits.
{-# NOINLINE bakedMemoOracleEnabled #-}
bakedMemoOracleEnabled :: Bool
bakedMemoOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REQBAKED_ORACLE"
  pure (v == Just "1")

data BakedMemoStats = BakedMemoStats
  { bmsSkips         :: !Int
  , bmsFires         :: !Int
  , bmsWakes         :: !Int
  , bmsResets        :: !Int
  , bmsBackstops     :: !Int
  , bmsForcedStale   :: !Int
  , bmsNeededNonZero :: !Int
  , bmsStarted       :: !Int
  }

{-# NOINLINE bakedMemoStatsRef #-}
bakedMemoStatsRef :: IORef BakedMemoStats
bakedMemoStatsRef = unsafePerformIO $
  newIORef (BakedMemoStats 0 0 0 0 0 0 0 0)

data BakedOfferState = BakedOfferState
  { bosObservedPub    :: !Int
  , bosAvatarBakes    :: !(Map.Map String (Set.Set LLUUID))
  , bosSeenUUIDs      :: !(Set.Set LLUUID)
  , bosOfferHash      :: !Word64
  , bosFirstFrameHash :: !Word64
  , bosAppearanceN    :: !Int
  }

{-# NOINLINE bakedOfferStateRef #-}
bakedOfferStateRef :: IORef BakedOfferState
bakedOfferStateRef = unsafePerformIO $
  newIORef (BakedOfferState (-1) Map.empty Set.empty 0 0 0)

{-# NOINLINE bakedMemoBannerRef #-}
bakedMemoBannerRef :: IORef Bool
bakedMemoBannerRef = unsafePerformIO (newIORef False)

-- Per-frame leaf duration, written by the render-thread block and read once by
-- PerfTrace immediately after requestAssetDownloads returns.  Two monotonic
-- reads in both A/B arms; the instrument does not choose the memo arm.
{-# NOINLINE reqBakedMsRef #-}
reqBakedMsRef :: IORef Double
reqBakedMsRef = unsafePerformIO (newIORef 0)

takeReqBakedMs :: IO Double
takeReqBakedMs = readIORef reqBakedMsRef

deriveBakedAvatar :: SceneObject -> (String, [(String, LLUUID)])
deriveBakedAvatar av =
  let avTexV = V.fromList (soTextureIDs av)
      avUuid = uuidToString (soFullID av)
      bakedPairs = [ (region, avTexV V.! idx)
                   | (idx, region) <- bakedRegions
                   , idx < V.length avTexV
                   , not (isNull (avTexV V.! idx))
                   , not (isBakedSentinel (avTexV V.! idx)) ]
  in (avUuid, bakedPairs)

minWake :: Maybe Double -> Maybe Double -> Maybe Double
minWake Nothing b = b
minWake a Nothing = a
minWake (Just a) (Just b) = Just (min a b)

-- Same avatar order, region order and live callee as the pre-memo loop.
runBakedDerived
  :: TextureCache -> String -> Int -> BakedAvatarRequests
  -> IO (Bool, Maybe Double, Int, Int)
runBakedDerived texCache appearanceUrl frameCount =
  foldM step (True, Nothing, 0, 0)
 where
  step (!allEmpty, !nextWake, !startedN, !neededN) (avUuid, bakedPairs)
    | null bakedPairs = pure (allEmpty, nextWake, startedN, neededN)
    | otherwise = do
        when (frameCount == 31) $
          putStrLn $ "[BAKED] Requesting " ++ show (length bakedPairs)
                  ++ " baked textures for avatar " ++ maskAvatarId avUuid
                  ++ ": " ++ unwords
                       (map (\(r,u) -> r ++ "=" ++ take 8 (uuidToString u)) bakedPairs)
        result <- requestBakedTextures texCache appearanceUrl avUuid bakedPairs 8
        when (frameCount == 31 && brrStarted result > 0) $
          putStrLn $ "[BAKED] Started " ++ show (brrStarted result) ++ " downloads"
        pure ( allEmpty && brrNeededWasEmpty result
             , minWake nextWake (brrNextRetryWake result)
             , startedN + brrStarted result
             , neededN + brrNeededCount result )

-- The opt-out derives each avatar immediately before its call, retaining the
-- old per-frame force/call order and deliberately bypassing Lever B+'s cache.
runBakedLegacy
  :: TextureCache -> String -> Int -> [SceneObject]
  -> IO (Bool, Maybe Double, Int, Int)
runBakedLegacy texCache appearanceUrl frameCount =
  foldM (\acc av -> runOne acc (deriveBakedAvatar av))
        (True, Nothing, 0, 0)
 where
  runOne (!allEmpty, !nextWake, !startedN, !neededN) req = do
    (isEmpty, wake, started, needed) <-
      runBakedDerived texCache appearanceUrl frameCount [req]
    pure ( allEmpty && isEmpty, minWake nextWake wake
         , startedN + started, neededN + needed )

hashText64 :: String -> Word64
hashText64 = foldl'
  (\h c -> (h `xor` fromIntegral (ord c)) * 1099511628211)
  14695981039346656037

-- Exact set/first-frame witness plus a persisting-avatar appearance-change
-- classifier.  The oracle arm calls this every fire; normal perf arms call it
-- only on a new pubGen, keeping steady-state cost out of reqBakedMs.
observeBakedOffers :: Int -> Int -> BakedAvatarRequests -> IO ()
observeBakedOffers frameCount pubGen requests = do
  old <- readIORef bakedOfferStateRef
  when (bakedMemoOracleEnabled || pubGen /= bosObservedPub old) $ do
    let current = Map.fromList
          [ (avUuid, Set.fromList (map snd pairs))
          | (avUuid, pairs) <- requests, not (null pairs) ]
        newAvN = length
          [ () | avUuid <- Map.keys current
               , Map.notMember avUuid (bosAvatarBakes old) ]
        removedN = length
          [ () | avUuid <- Map.keys (bosAvatarBakes old)
               , Map.notMember avUuid current ]
        changedN = length
          [ () | (avUuid, bakeSet) <- Map.toList current
               , Just oldSet <- [Map.lookup avUuid (bosAvatarBakes old)]
               , oldSet /= bakeSet ]
        offered = Set.unions (Map.elems current)
        newUUIDs = offered `Set.difference` bosSeenUUIDs old
        seen' = bosSeenUUIDs old `Set.union` offered
        offerHash' = Set.foldl'
          (\h u -> h `xor` hashText64 (uuidToString u))
          (bosOfferHash old) newUUIDs
        firstHash' = Set.foldl'
          (\h u -> h `xor` hashText64 (uuidToString u ++ "@" ++ show frameCount))
          (bosFirstFrameHash old) newUUIDs
        changedTotal = bosAppearanceN old + changedN
        next = BakedOfferState pubGen current seen' offerHash' firstHash' changedTotal
        inputMoved = pubGen /= bosObservedPub old || newAvN > 0
                  || removedN > 0 || changedN > 0 || not (Set.null newUUIDs)
    writeIORef bakedOfferStateRef $! next
    when inputMoved $ do
      putStrLn $ "[BAKEMEMO-INPUT] f=" ++ show frameCount
              ++ " pubGen=" ++ show pubGen
              ++ " avatars=" ++ show (Map.size current)
              ++ " newAv=" ++ show newAvN
              ++ " removedAv=" ++ show removedN
              ++ " appearanceChanged=" ++ show changedN
              ++ " newUUIDs=" ++ show (Set.size newUUIDs)
      hFlush stdout

noteBakedMemoStats
  :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Int -> Int -> IO ()
noteBakedMemoStats skipped fired woke reset backstop forced neededN startedN =
  modifyIORef' bakedMemoStatsRef $ \s -> BakedMemoStats
    (bmsSkips s + fromEnum skipped)
    (bmsFires s + fromEnum fired)
    (bmsWakes s + fromEnum woke)
    (bmsResets s + fromEnum reset)
    (bmsBackstops s + fromEnum backstop)
    (bmsForcedStale s + fromEnum forced)
    (bmsNeededNonZero s + fromEnum (neededN > 0))
    (bmsStarted s + startedN)

emitBakedMemoSummary :: Int -> IO ()
emitBakedMemoSummary frameCount = when (TPH.telDue 300 117 frameCount) $ do
  s <- readIORef bakedMemoStatsRef
  o <- readIORef bakedOfferStateRef
  BakedMemoState mp mt _ mz mw <- readIORef bakedMemoStateRef
  putStrLn $ "[BAKEMEMO] f=" ++ show frameCount
          ++ " mode=" ++ (if bakedMemoEnabled then "ON" else "OFF")
          ++ " fires=" ++ show (bmsFires s)
          ++ " skips=" ++ show (bmsSkips s)
          ++ " rederive=" ++ show (bmsFires s)
          ++ " newUUIDs=" ++ show (Set.size (bosSeenUUIDs o))
          ++ " wake=" ++ show (bmsWakes s)
          ++ " reset=" ++ show (bmsResets s)
          ++ " backstop=" ++ show (bmsBackstops s)
          ++ " forcedStale=" ++ show (bmsForcedStale s)
          ++ " neededNonZero=" ++ show (bmsNeededNonZero s)
          ++ " started=" ++ show (bmsStarted s)
          ++ " appearanceChanged=" ++ show (bosAppearanceN o)
          ++ " offerHash=" ++ show (bosOfferHash o)
          ++ " firstFrameHash=" ++ show (bosFirstFrameHash o)
          ++ " memoPub=" ++ show mp
          ++ " texGen=" ++ show mt
          ++ " neededZero=" ++ show mz
          ++ " nextWake=" ++ maybe "inf" show mw
  hFlush stdout

-- | Baked texture TE indices (head, upper, lower, eyes, skirt, hair, arms, legs, aux).
bakedTEIndices :: [Int]
bakedTEIndices = [8, 9, 10, 11, 19, 20, 40, 41, 42, 43, 44]

-- | Baked region name mapping for appearance service requests.
bakedRegions :: [(Int, String)]
bakedRegions = [ (8, "head"), (9, "upper"), (10, "lower")
               , (11, "eyes"), (19, "skirt"), (20, "hair")
               , (40, "leftarm"), (41, "leftleg")
               , (42, "aux1"), (43, "aux2"), (44, "aux3") ]

-- | Cached single-pass UUID collection fold over nearby objects.
-- Recomputes every collectWindow frames or when object count changes.
-- Use collectWindow=5 during post-TP to catch trickling objects.
{-# INLINE collectAssetUUIDs #-}
collectAssetUUIDs
  :: IORef (Int, Int, Set.Set LLUUID, Set.Set LLUUID, Set.Set LLUUID,
            [(LLUUID, Word8)], [SceneObject], Set.Set LLUUID)
     -- ^ collectCacheRef
  -> Int  -- ^ frameCount
  -> Int  -- ^ collectWindow (5 during post-TP, 60 normal)
  -> Map.Map LLUUID GLTFMatEntry  -- ^ gltfMatSnapshot
  -> Map.Map a SceneObject        -- ^ nearbyAll
  -> IO AssetCollectResult
collectAssetUUIDs collectCacheRef frameCount collectWindow gltfMatSnapshot nearbyAll = do
  let nearbySize = Map.size nearbyAll
  (cacCollectFrame, cacCollectSize, _, _, _, _, _, _) <- readIORef collectCacheRef
  let collectAge = frameCount - cacCollectFrame
      collectValid = collectAge < collectWindow && nearbySize == cacCollectSize

  if collectValid
    then do
      (_, _, cTex, cMesh, cMat, cSculpt, cAv, cBaked) <- readIORef collectCacheRef
      -- Avatar mesh/tex sets not cached (cheap to recompute) — pass empty on cache hit
      pure $ AssetCollectResult cTex cMesh cMat cSculpt cAv cBaked Set.empty Set.empty
    else do
      -- Full recompute (with sub-timing for Phase 2 investigation)
      tA <- getCurrentTime
      let !nearbyElems = Map.elems nearbyAll
      _ <- evaluate (length nearbyElems)  -- force list spine
      tB <- getCurrentTime
      let (rTex, rMesh, rMat, rSculpt, rAv, rBaked) =
            foldl' (\(texAcc, meshAcc, matAcc, sculptAcc, avAcc, bakedAcc) so ->
              let texIDs = soTextureIDs so
                  isAv = soPCode so == llPcodeAvatar
                  texAcc' = foldl' (\s u ->
                    if isNull u || not (isLikelyRealUUID u) || isBakedSentinel u
                    then s else Set.insert u s) texAcc texIDs
                  meshAcc' = case soMeshID so of
                    Just mid -> Set.insert mid meshAcc
                    Nothing  -> meshAcc
                  renderMats = soRenderMaterials so
                  matAcc' = Map.foldl' (\s mid -> Set.insert mid s) matAcc renderMats
                  texAcc'' = Map.foldl' (\s matId ->
                    case Map.lookup matId gltfMatSnapshot of
                      Just e -> foldl' (flip Set.insert) s (gltfMatTextureUUIDs e)
                      Nothing -> s) texAcc' renderMats
                  sculptAcc' = if soIsSculpt so
                    then case soSculptID so of
                      Just sid -> (sid, soSculptType so) : sculptAcc
                      Nothing  -> sculptAcc
                    else sculptAcc
                  bakedAcc' = if isAv
                    then foldl' (\s idx ->
                      if idx < length texIDs && not (isNull (texIDs !! idx))
                      then Set.insert (texIDs !! idx) s else s) bakedAcc bakedTEIndices
                    else bakedAcc
                  avAcc' = if isAv then so : avAcc else avAcc
                  -- Legacy trees/grass carry no TextureEntry; their leaf/blade
                  -- texture is species-derived (soState = species index). Add the
                  -- grid texture UUID to the request set so the pipeline streams it.
                  pc = soPCode so
                  texAccF
                    | pc == llPcodeLegacyTree  = Set.insert (treeSpeciesTexture (soState so)) texAcc''
                    | pc == llPcodeLegacyGrass = Set.insert (grassSpeciesTexture (soState so)) texAcc''
                    | otherwise = texAcc''
              in texAccF `seq` meshAcc' `seq` matAcc' `seq` bakedAcc' `seq`
                 (texAccF, meshAcc', matAcc', sculptAcc', avAcc', bakedAcc')
            ) (Set.empty, Set.empty, Set.empty, [], [], Set.empty) nearbyElems
      _ <- evaluate (Set.size rTex)
      _ <- evaluate (Set.size rMesh)
      _ <- evaluate (Set.size rMat)
      _ <- evaluate (Set.size rBaked)
      _ <- evaluate (length rSculpt)
      _ <- evaluate (length rAv)
      tC <- getCurrentTime
      -- Second pass: identify avatar attachment mesh UUIDs for priority download.
      -- Attachments are objects whose soParentID matches an avatar's soLocalID.
      let avatarLIDs = Set.fromList [soLocalID av | av <- rAv]
          rAvMesh = foldl' (\acc so ->
            if Set.member (soParentID so) avatarLIDs
            then case soMeshID so of
              Just mid -> Set.insert mid acc
              Nothing  -> acc
            else acc) Set.empty nearbyElems
          -- Phase B class partition: textures on avatars + their attachments.
          rAvTex = foldl' (\acc so ->
            if soPCode so == llPcodeAvatar || Set.member (soParentID so) avatarLIDs
            then foldl' (\a u -> if isNull u then a else Set.insert u a)
                   acc (soTextureIDs so)
            else acc) Set.empty nearbyElems
      _ <- evaluate (Set.size rAvMesh)
      _ <- evaluate (Set.size rAvTex)
      tD <- getCurrentTime
      let elemsMs = realToFrac (diffUTCTime tB tA) * 1000 :: Double
          foldMs = realToFrac (diffUTCTime tC tB) * 1000 :: Double
          pass2Ms = realToFrac (diffUTCTime tD tC) * 1000 :: Double
          totalMs = realToFrac (diffUTCTime tD tA) * 1000 :: Double
      when (totalMs > 5.0) $
        putStrLn $ "[COLLECT] f=" ++ show frameCount ++ " total=" ++ show (round totalMs :: Int)
          ++ "ms elems=" ++ show (round elemsMs :: Int)
          ++ "ms fold+eval=" ++ show (round foldMs :: Int)
          ++ "ms pass2=" ++ show (round pass2Ms :: Int)
          ++ "ms n=" ++ show nearbySize
          ++ " tex=" ++ show (Set.size rTex)
          ++ " mesh=" ++ show (Set.size rMesh)
          ++ " mat=" ++ show (Set.size rMat)
      writeIORef collectCacheRef (frameCount, nearbySize, rTex, rMesh, rMat, rSculpt, rAv, rBaked)
      pure $ AssetCollectResult rTex rMesh rMat rSculpt rAv rBaked rAvMesh rAvTex

-- | Request all asset downloads (textures, baked, meshes, GLTF materials, sculpts).
-- UUID lists are sorted by distance from camera (nearest first) so the closest
-- objects get the first download slots and the scene fills in from near to far.
-- TEXTURES (Phase B, 2026-06-11 yeuph design lock): two priority classes —
-- world structure (ground/buildings/everything non-avatar) fetches BEFORE
-- avatar+attachment textures; within each class, official-viewer vsize parity:
-- sort by projected screen area (distSq / radius², ascending = biggest-on-
-- screen first), so a 50m floor megaprim beats small clutter at equal distance.
{-# INLINE requestAssetDownloads #-}
-- | PHASELEAF-EMIT (rung 1, 2026-08-23) — the interior of @requestMs@.
--
-- @requestMs@ was 7.29 % of TestVenue frame mass (8.25 % orbit) with no usable leaves.
-- It *looked* split three ways on the periodic @[PERF]@ line (@reqTex@ / @reqBaked@
-- / @reqRest@) but that split was DEAD: @OpenGirl.hs@ collapsed the middle stamp
-- (@let tReqBaked = tReqTex@) when the two baked calls became one, so @reqBaked@
-- was identically 0 and @reqRest@ was a @pokePhase@. One of the three leaves
-- carried the entire phase. These six are the real interior.
--
-- Six consecutive QPC deltas over one monotone chain, so they tile the inner
-- bracket BY CONSTRUCTION — @rqInnerTk == sum of the six@ is vacuous as evidence
-- (the @rsResidMs@ convention: say so rather than presenting it as a proof). The
-- NON-vacuous obligation is @reqRadResidMs@ in PerfTrace: the inner bracket
-- measured here against the outer bracket measured around the call site in
-- @OpenGirl.hs@. Those are two independent chains; a code region added inside
-- this function ahead of the first stamp shows up there and nowhere else.
--
-- ⚠ ATTRIBUTION IS AT THE FORCE SITE, not the bind site. The four sorted priority
-- lists are bound lazily by the memo gate (@uniqueTex@ / @sortedMesh@ / ...); the
-- sort thunks are forced by the request calls downstream, so an O(M log M) sort on
-- a memo-miss frame is billed to @rqTexTk@ / @rqMeshTk@, NOT to @rqSigTk@. That is
-- the correct attribution for a lever question ("what does the tex block cost") and
-- the wrong one for a cause question ("was it the sort") — use the memo counters
-- (@takeRepubCounters@) for the latter.
--
-- PIN CLASS: unchanged. Seven QPC reads on @hs-render@ (@PIN_RENDER@), ~375 ns
-- each on BoxName (R82), ~2.6 µs/frame = 0.005 % of a 53.8 ms frame. Unconditional
-- (no flag) so both arms of every future A/B carry the same columns.
data ReqSpans = ReqSpans
  { rqSigTk   :: !Int64   -- ^ entry -> fetch-context + change signal + repub gate + sort memo
  , rqBakedTk :: !Int64   -- ^ baked-texture requests (per avatar, priority slot grab)
  , rqTexTk   :: !Int64   -- ^ regular texture delta pump + gated full republish
  , rqMeshTk  :: !Int64   -- ^ mesh delta pump + re-drive + gated full republish
  , rqMatTk   :: !Int64   -- ^ GLTF material delta + gated republish
  , rqScTk    :: !Int64   -- ^ sculpt delta + gated republish
  , rqInnerTk :: !Int64   -- ^ first -> last stamp; == sum of the six (vacuous, see above)
  }

requestAssetDownloads
  :: TextureCache -> MeshCache -> GLTFMatCache -> SculptCache
  -> String  -- ^ getTexCap
  -> String  -- ^ getMeshCap
  -> String  -- ^ viewerAssetCap
  -> String  -- ^ appearanceUrl
  -> Int     -- ^ frameCount
  -> Int     -- ^ collect publish generation (bumps at every priority-map swap)
  -> AssetCollectResult
  -> Map.Map LLUUID Float  -- ^ UUID → squared distance from camera (for priority sorting)
  -> Map.Map LLUUID Float  -- ^ UUID → owning-object world radius (vsize priority key)
  -> Bool    -- ^ SPIKE #3 OPENGIRL_COLLECT_INCR: pubGen-only sort memo + arrival-delta pump
  -> [LLUUID]           -- ^ reqDeltaTex: this-frame admitted textures (arrivals + held-drain)
  -> [LLUUID]           -- ^ reqDeltaMesh: this-frame admitted meshes
  -> [LLUUID]           -- ^ reqDeltaMat: this-frame admitted GLTF materials
  -> [(LLUUID, Word8)]  -- ^ reqDeltaSculpt: this-frame admitted sculpts
  -> IO ReqSpans        -- ^ PHASELEAF: the six-leaf interior split of requestMs
requestAssetDownloads = requestAssetDownloadsWithReflection Set.empty Set.empty

requestAssetDownloadsWithReflection
  :: Set.Set LLUUID -> Set.Set LLUUID -> TextureCache -> MeshCache -> GLTFMatCache -> SculptCache
  -> String  -- ^ getTexCap
  -> String  -- ^ getMeshCap
  -> String  -- ^ viewerAssetCap
  -> String  -- ^ appearanceUrl
  -> Int     -- ^ frameCount
  -> Int     -- ^ collect publish generation (bumps at every priority-map swap)
  -> AssetCollectResult
  -> Map.Map LLUUID Float  -- ^ UUID → squared distance from camera (for priority sorting)
  -> Map.Map LLUUID Float  -- ^ UUID → owning-object world radius (vsize priority key)
  -> Bool    -- ^ SPIKE #3 OPENGIRL_COLLECT_INCR: pubGen-only sort memo + arrival-delta pump
  -> [LLUUID]           -- ^ reqDeltaTex: this-frame admitted textures (arrivals + held-drain)
  -> [LLUUID]           -- ^ reqDeltaMesh: this-frame admitted meshes
  -> [LLUUID]           -- ^ reqDeltaMat: this-frame admitted GLTF materials
  -> [(LLUUID, Word8)]  -- ^ reqDeltaSculpt: this-frame admitted sculpts
  -> IO ReqSpans        -- ^ PHASELEAF: the six-leaf interior split of requestMs
requestAssetDownloadsWithReflection reflectionTex reflectionMesh texCache meshCache gltfMatCache sculptCache
                      getTexCap getMeshCap viewerAssetCap appearanceUrl
                      frameCount pubGen acr0 distMap sizeMap
                      incrEnabled reqDeltaTex0 reqDeltaMesh0 reqDeltaMat reqDeltaSculpt = do
  unless (Set.size reflectionTex+Set.size reflectionMesh<=2048) $ fail "reflection demand exceeds2048"
  previousDemand <- readIORef reflectionDemandMemo
  let demandKey=(reflectionTex,reflectionMesh)
      demandChanged=previousDemand/=demandKey
      demandActive=not(Set.null reflectionTex && Set.null reflectionMesh)
      acr=acr0 {acrTexSet=Set.union reflectionTex (acrTexSet acr0),acrMeshSet=Set.union reflectionMesh (acrMeshSet acr0)}
      reqDeltaTex=if Set.null reflectionTex then reqDeltaTex0 else Set.toList(Set.union reflectionTex(Set.fromList reqDeltaTex0))
      reqDeltaMesh=if Set.null reflectionMesh then reqDeltaMesh0 else Set.toList(Set.union reflectionMesh(Set.fromList reqDeltaMesh0))
      requestMeshes=requestMeshesForReflection reflectionMesh
      requestMeshesDelta=requestMeshesDeltaForReflection reflectionMesh   -- [TEXQ-MERGE] prepends
  writeIORef reflectionDemandMemo demandKey
  tRq0 <- plNow   -- PHASELEAF: inner bracket open (0 in the OPENGIRL_PHASELEAF=0 arm)
  -- R9 request-side witness context. This reads the same authoritative pcode-47
  -- root list that feeds baked appearance requests, before any mesh work is
  -- published to the persistent workers.
  setMeshFetchContext meshCache (fromIntegral frameCount) (length (acrAvatars acr))
  -- C1 review-fix (MAJOR 3/6): stamp the render frame so the texture-cache snapshot
  -- triple (resolved/in-flight/perm-dropped) refreshes ONCE per pass and is shared by
  -- the per-avatar requestBakedTextures loop + requestTextures (was ~150 engine
  -- snapshots/pass per-avatar, each serializing the 8 fetch workers).
  setTexCacheFrame texCache frameCount
  -- Change C (2026-07-11): decide ONCE whether to run the full republish this frame.
  -- Cheap scalar change signal (four raw atomic loads — no Set builds, no worker
  -- serialization) covering the engine texture + mesh resolved/inflight state.
  (mStgBytes, mTierGen) <- meshRequestChangeSignal
  texUuidN  <- rendererGetTextureUUIDCount
  texPendUp <- rendererGetPendingTextureUploadCount
  let sigNow       = (pubGen, texUuidN, texPendUp, mStgBytes, mTierGen)
      deltaEmpty   = null reqDeltaTex && null reqDeltaMesh && null reqDeltaMat && null reqDeltaSculpt
      -- (d) self-heal re-offer for the atlas-pressure-gated tail.
      -- PHASE (v2, 2026-08-06): residue 'OPh.phAssetBackstop' = 25, not 0. Same
      -- 30-frame cadence, same full republish when it fires -- only the frame
      -- moves. It was on residue 0 and is attributed requestMs +4.68 ms there.
      -- NOTE the clock: TextureCache's [TexPump]/[TEXTRACE] key on tcFrameCounter,
      -- which counts requestTextures CALLS, not render frames -- so moving this
      -- phase changes when the backstop fires, never how often, and those two
      -- instruments are untouched. OPENGIRL_PHASE_STAGGER=0 restores residue 0.
      backstop     = frameCount `mod` 30 == OPh.phAssetBackstop
  sigPrev <- readIORef repubStateRef
  -- MAT S2: the avatar-map hold, checked every frame (one IORef read once open; until then one
  -- atomic FFI load + a clock read). The frame it opens forces the re-sort AND the full republish
  -- below, so the held maps join the request list that frame. S2 off => always True => s2Open ==
  -- s2AtSort from the first sort on (today's gate and republish signal exactly).
  s2Open   <- matS2HoldOpen frameCount
  s2AtSort <- readIORef matS2SortHoldRef
  let repubFire = demandChanged || demandActive || not repubSkipEnabled       -- flag off ⇒ per-frame republish (byte-identical to today)
                || s2Open /= s2AtSort         -- MAT S2: the hold opened since the last sort
                || sigNow /= sigPrev          -- (a) pubGen moved OR (b) engine resolved/inflight/dropped state moved
                || not deltaEmpty             -- (c) arrival delta non-empty (promptness path — the 2b pump runs every frame regardless)
                || backstop                   -- (d) mod-30 backstop
  -- Persist the fired signal so the NEXT frame compares against last-published
  -- state (on a skip sigNow==sigPrev already, so this is a no-op then).
  when repubFire $ writeIORef repubStateRef sigNow
  -- T2 (2026-10-27): the bangs force the previous write's fields, so at most one thunk per field is
  -- ever pending. modifyIORef' forces only the pair, and the [CollectShard] line that reads this
  -- printed 0 times on a 1-h TestVenue replay (E3), so each field grew one thunk per frame all session.
  modifyIORef' repubCountRef (\(!s, !f) -> if repubFire then (s, f + 1) else (s + 1, f))
  let maxDist = 1e10 :: Float
      sortByDist uuids = sortOn (\u -> Map.findWithDefault maxDist u distMap) uuids
      -- vsize key: ascending distSq/r² == descending projected screen area.
      -- Radius floored at 1m so sub-meter clutter doesn't divide its way up
      -- the queue; unknown radius = 1 (plain distance sort).
      vsizeKey u = Map.findWithDefault maxDist u distMap
                   / max 1 (let r = Map.findWithDefault 1 u sizeMap in r * r)
      sortByVsize uuids = sortOn vsizeKey uuids
  let texConcurrency = 8 :: Int
  -- Request-sort memo (see ReqSortCache doc): recompute the four sorted
  -- priority lists only when the publish generation or a request-set size
  -- moved; otherwise reuse last frame's lists verbatim (identical inputs ⇒
  -- identical output — the sorts are pure).
  let fpTex  = Set.size (acrTexSet acr)
      fpMesh = Set.size (acrMeshSet acr)
      fpMat  = Set.size (acrMatSet acr)
      fpSc   = length (acrSculptKeys acr)
  ReqSortCache cGen cTex cMesh cMat cSc cUTex cMeshL cMeshN cMatL cScL <- readIORef reqSortCacheRef
  -- SPIKE #3 (2a): on the INCR path the request sort re-runs on pubGen ONLY (a
  -- reconcile-swap or seed) — NOT on set-size growth, which moves every stream-in
  -- frame and was firing the O(M log M) sort every frame (the 313ms requestMs
  -- driver). Promptness for new arrivals / held-drained textures is restored by the
  -- arrival-delta pump below (2b), so dropping the size terms cannot starve a
  -- request. INCR off: the exact size-keyed gate is restored (byte-identical).
  let gateHit
        | demandChanged = False
        | s2Open /= s2AtSort = False   -- MAT S2: re-sort on the open
        | incrEnabled = cGen == pubGen
        | otherwise   = cGen == pubGen && cTex == fpTex && cMesh == fpMesh && cMat == fpMat && cSc == fpSc
  (uniqueTex, sortedMesh, sortedMeshN, sortedMats, sortedSculpts) <-
    if gateHit
      then pure (cUTex, cMeshL, cMeshN, cMatL, cScL)
      else do
        mapOnly <- readIORef legacyMapOnlyRef
        let allTex = Set.toList (acrTexSet acr `Set.difference` acrBakedUUIDs acr)
            -- RICH2 MAT2: map-only UUIDs form a third class AFTER structure and
            -- avatar diffuse (same struct-before-avatar + vsize order inside it).
            (mapTexL, nonMapTexL) = partition (`Set.member` mapOnly) allTex
            (avTexL, structTexL) = partition (`Set.member` acrAvatarTexSet acr) nonMapTexL
            (avMapL, structMapL) = partition (`Set.member` acrAvatarTexSet acr) mapTexL
            -- MAT S2: while the hold is closed the AVATAR maps are not offered (MAT F3 holds the
            -- structure maps at the MAT4 site; avatar maps ride csTex, so F3 never held them:
            -- MATE "286 joined at f179"). Every diffuse and every structure map as before.
            avMapsNow = if s2Open then sortByVsize avMapL else []
            ut = sortByVsize structTexL ++ sortByVsize avTexL
                 ++ sortByVsize structMapL ++ avMapsNow
            sm = sortByDist (Set.toList (acrMeshSet acr))
            sg = sortByDist (Set.toList (acrMatSet acr))
            ss = sortOn (\(u, _) -> Map.findWithDefault maxDist u distMap) (acrSculptKeys acr)
        -- Witness, at most once per publish generation.
        lastGen <- readIORef mat2OrderPrintedRef
        when (lastGen /= pubGen) $ do
          writeIORef mat2OrderPrintedRef pubGen
          putStrLn $ "[MAT2-ORDER] pubGen=" ++ show pubGen ++ " struct=" ++ show (length structTexL)
            ++ " avatar=" ++ show (length avTexL) ++ " mapStruct=" ++ show (length structMapL)
            ++ " mapAvatar=" ++ show (length avMapL) ++ " mapOnlySet=" ++ show (Set.size mapOnly)
            ++ " mapAvatarHeld=" ++ show (not s2Open)
        -- [REQMESH-L1'] (lane-HPSCENE 2026-11-25): force the mesh request spine HERE, once per
        -- build, on hs-render, BEFORE the store, so no reader of reqSortCacheRef ever sees an unforced
        -- spine (PIN_SOLE_FORCER(reqSort-mesh) = hs-render). This replaces the every-frame
        -- `evaluate (length sortedMesh)` at the mesh request site (deleted), which re-walked this same
        -- object every frame (0.03 ms, or ~0.6 ms until the next GC after a re-sort).
        -- BILLING: the sort cost now lands in leaf 1 (reqSigMs), not reqMeshMs.
        smN <- evaluate (length sm)
        writeIORef reqSortCacheRef (ReqSortCache pubGen fpTex fpMesh fpMat fpSc ut sm smN sg ss)
        writeIORef matS2SortHoldRef s2Open
        -- MAT S2: the census excludes exactly what this sort withholds (re-published per sort).
        when (matS2Enabled && not s2Open) $ matS2PublishHeld avMapL
        pure (ut, sm, smN, sg, ss)
  tRqSig <- plNow   -- PHASELEAF leaf 1 close (see ReqSpans laziness note)
  -- Request baked textures FIRST — critical for avatar appearance.
  -- Only ~5-10 per avatar vs hundreds of regular textures, but they share
  -- the same 8-slot concurrency limit. Requesting first ensures they get slots.
  -- Start at frame 5 (earlier than regular textures at frame 30) for faster avatar appearance.
  tReqBaked0 <- getMonotonicTime
  unless (null appearanceUrl || frameCount < 5) $ do
    bannerShown <- readIORef bakedMemoBannerRef
    unless bannerShown $ do
      writeIORef bakedMemoBannerRef True
      putStrLn $ "[BAKEMEMO] mode="
              ++ (if bakedMemoEnabled then "ON (default)" else "OFF (opt-out)")
              ++ " env=OPENGIRL_REQBAKED_MEMO"
              ++ " forceStale=" ++ show bakedMemoForceStale
              ++ " oracle=" ++ show bakedMemoOracleEnabled
              ++ " backstopN=30 residue=" ++ show OPh.phBakedBackstop
              ++ " pin=PIN_RENDER"
      hFlush stdout
    if not bakedMemoEnabled
      then do
        -- Exact opt-out shape: derive every avatar on every eligible frame and
        -- call the same live TextureCache body in the same order.
        (_, _, startedN, neededN) <-
          runBakedLegacy texCache appearanceUrl frameCount (acrAvatars acr)
        noteBakedMemoStats False True False False False False neededN startedN
        oldOffer <- readIORef bakedOfferStateRef
        when (bakedMemoOracleEnabled || pubGen /= bosObservedPub oldOffer) $
          observeBakedOffers frameCount pubGen (map deriveBakedAvatar (acrAvatars acr))
        emitBakedMemoSummary frameCount
      else do
        let now = tReqBaked0
        texGen <- getTextureCacheGeneration texCache
        memo <- readIORef bakedMemoStateRef
        let keySame = pubGen == bmPubGen memo
                   && texGen == bmTexGeneration memo
                   && appearanceUrl == bmAppearanceUrl memo
            wakeDue = maybe False (now >=) (bmNextWake memo)
            backstop = frameCount `mod` 30 == OPh.phBakedBackstop
            skipEligible = keySame
                        && bmNeededWasZero memo
                        && not wakeDue
                        && not backstop
                        && not bakedMemoForceStale
            reset = bmTexGeneration memo >= 0
                 && texGen /= bmTexGeneration memo
            woke = keySame && bmNeededWasZero memo && wakeDue
        if skipEligible
          then do
            noteBakedMemoStats True False False False False False 0 0
            emitBakedMemoSummary frameCount
          else do
            BakedDerivationCache cachedGen cachedRequests <-
              readIORef bakedDerivationCacheRef
            requests <- if cachedGen == pubGen
              then pure cachedRequests
              else do
                let derived = map deriveBakedAvatar (acrAvatars acr)
                writeIORef bakedDerivationCacheRef $!
                  BakedDerivationCache pubGen derived
                pure derived
            (neededWasZero, nextWake, startedN, neededN) <-
              runBakedDerived texCache appearanceUrl frameCount requests
            -- Publish only after ALL avatars have been examined.  A partial
            -- pass can never arm the skip.
            writeIORef bakedMemoStateRef $! BakedMemoState
              pubGen texGen appearanceUrl neededWasZero nextWake
            noteBakedMemoStats False True woke reset backstop
              bakedMemoForceStale neededN startedN
            observeBakedOffers frameCount pubGen requests
            when reset $ do
              putStrLn $ "[BAKEMEMO-RESET] f=" ++ show frameCount
                      ++ " tcGeneration=" ++ show texGen
              hFlush stdout
            when woke $ do
              putStrLn $ "[BAKEMEMO-WAKE] f=" ++ show frameCount
                      ++ " now=" ++ show now
                      ++ " retryReady=" ++ maybe "missing" show (bmNextWake memo)
              hFlush stdout
            emitBakedMemoSummary frameCount
  tReqBaked1 <- getMonotonicTime
  writeIORef reqBakedMsRef $! (tReqBaked1 - tReqBaked0) * 1000
  tRqBaked <- plNow   -- PHASELEAF leaf 2 close
  -- Request regular texture downloads (after baked — baked textures take priority)
  -- Phase B class order: structure (ground/buildings) first, then avatar+
  -- attachment textures; vsize-sorted (biggest-on-screen first) within each.
  unless (null getTexCap || frameCount < 30) $ do
    -- One-time diagnostic: log class split + sort range on first batch (frame 30-31)
    when (frameCount >= 30 && frameCount <= 31 && length uniqueTex > 5) $ do
      let allTexD = Set.toList (acrTexSet acr `Set.difference` acrBakedUUIDs acr)
          (avTexD, structTexD) = partition (`Set.member` acrAvatarTexSet acr) allTexD
          nearDist = sqrt (Map.findWithDefault 0 (head uniqueTex) distMap)
          farDist = sqrt (Map.findWithDefault 0 (last uniqueTex) distMap)
      putStrLn $ "[DIST-SORT] tex: " ++ show (length uniqueTex) ++ " UUIDs ("
        ++ show (length structTexD) ++ " structure + " ++ show (length avTexD)
        ++ " avatar), head=" ++ show (round nearDist :: Int)
        ++ "m, tail=" ++ show (round farDist :: Int) ++ "m"
      hFlush stdout
    -- SPIKE #3 (2b): pump this-frame's arrival/held-drain textures FIRST (same
    -- struct-before-avatar class order + vsize sort, baked excluded like uniqueTex).
    -- They carry true distance via 1b so they sort correctly; requestTextures dedups
    -- against in-flight/resident so re-pumping them from uniqueTex at the next
    -- reconcile is harmless. One pump is enough to START the download.
    when (incrEnabled && not (null reqDeltaTex)) $ do
      -- RICH2 MAT2: a map-only arrival is NOT a priority publish (it would prepend
      -- ahead of every diffuse); it fetches from uniqueTex's map class instead.
      mapOnlyD <- readIORef legacyMapOnlyRef
      let deltaSet = (Set.fromList reqDeltaTex `Set.difference` acrBakedUUIDs acr) `Set.difference` mapOnlyD
          (avD, structD) = partition (`Set.member` acrAvatarTexSet acr) (Set.toList deltaSet)
          deltaTexSorted = sortByVsize structD ++ sortByVsize avD
      -- [TEXQ-MERGE] a PRIORITY publish: prepends, and survives the full republish below (which used to wipe any
      -- arrival missing from the cached uniqueTex) and any frame without one (which used to leave only the delta).
      _ <- requestTexturesPrio texCache getTexCap deltaTexSorted texConcurrency
      pure ()
    -- Change C: the full-list republish is gated on repubFire — re-offering the
    -- identical uniqueTex list to the workers on an unchanged frame is deleted work.
    -- The 2b delta pump above still runs every frame (promptness).
    when repubFire $ do
      _ <- requestTextures texCache getTexCap uniqueTex texConcurrency
      pure ()
  tRqTex <- plNow   -- PHASELEAF leaf 3 close
  -- Request mesh downloads — nearest first
  unless (null getMeshCap || frameCount < 30) $ do
    -- [MESHSPLIT] sub-op profiling (remove after investigation): sortF vs the pump call.
    -- [REQMESH-L1'] the list is forced once per build at the memo store (leaf 1); nList is
    -- that stored count, so sortF is ~0 here on every frame now.
    tM0 <- getCurrentTime
    let nList = sortedMeshN
    tM1 <- getCurrentTime
    when (frameCount >= 30 && frameCount <= 31 && nList > 5) $ do
      let nearDist = sqrt (Map.findWithDefault 0 (head sortedMesh) distMap)
          farDist = sqrt (Map.findWithDefault 0 (last sortedMesh) distMap)
      putStrLn $ "[DIST-SORT] mesh: " ++ show nList ++ " UUIDs, nearest="
        ++ show (round nearDist :: Int) ++ "m, farthest=" ++ show (round farDist :: Int) ++ "m"
      hFlush stdout
    -- SPIKE #3 (2b): arrival-mesh delta first (mesh has NO held-drain self-heal, so
    -- one prompt request is the ONLY way it starts before the next reconcile).
    when (incrEnabled && not (null reqDeltaMesh)) $ do
      _ <- requestMeshesDelta meshCache getMeshCap (sortByDist (Set.toList (Set.fromList reqDeltaMesh))) 8
      pure ()
    -- MESH RE-DRIVE (2026-08-16). The mesh twin of '[ANIMREDRIVE]'. Every 30 frames
    -- this breaks whichever permanence sink is holding a WANTED-but-UNRESOLVED mesh
    -- (orphaned engine claim / g_mesh_dropped / spent mcAttempts / simply no longer
    -- being offered — the R9 frame-226 class) and hands the healed uuids back here.
    --
    -- The healed list is PREPENDED to this frame's offer rather than published on its
    -- own, because 'requestMeshesPump' replaces 'mcNeededQueue' wholesale — an
    -- 8-entry solo publish would clobber the frame's real streaming list. Prepending
    -- also puts the healed meshes at the queue HEAD, ahead of the distance sort, which
    -- is right: they are the ones the owner has already been waiting on.
    --
    -- Note the republish is FORCED on a healing frame. Change C's 'repubFire' gate is
    -- driven by a change signal that a stalled mesh by definition never moves, so
    -- without this the re-drive could heal a uuid and then never offer it.
    redriven <- runMeshRedrive meshCache sortedMesh frameCount
    -- Change C: gate the full-list mesh republish (requestMeshesPump rebuilds FOUR
    -- engine UUID snapshots into Sets EVERY frame — the worst offender). Skipped ⇒
    -- the worker queue keeps its previous list. Delta pump above still runs.
    when (repubFire || not (null redriven)) $ do
      _ <- requestMeshes meshCache getMeshCap (redriven ++ sortedMesh) 8
      pure ()
    tM3 <- getCurrentTime
    let msd a b = realToFrac (diffUTCTime b a) * 1000 :: Double
    when (pumpProfileEnabled && msd tM0 tM3 > 80) $ do
      putStrLn $ "[MESHSPLIT] f=" ++ show frameCount
        ++ " sortF=" ++ show (round (msd tM0 tM1) :: Int)
        ++ " pump=" ++ show (round (msd tM1 tM3) :: Int)
        ++ " n=" ++ show nList
      hFlush stdout
    pure ()
  tRqMesh <- plNow   -- PHASELEAF leaf 4 close
  -- Request GLTF material asset downloads — nearest first
  unless (null viewerAssetCap || frameCount < 30) $ do
    -- SPIKE #3 (2b): arrival-material delta first (no held-drain for materials).
    when (incrEnabled && not (null reqDeltaMat)) $
      requestGLTFMaterials gltfMatCache viewerAssetCap (sortByDist (Set.toList (Set.fromList reqDeltaMat)))
    -- Change C: gate the full-list gltf-material republish. Delta pump above stays.
    when repubFire $
      requestGLTFMaterials gltfMatCache viewerAssetCap sortedMats
  tRqMat <- plNow   -- PHASELEAF leaf 5 close
  -- Request sculpt mesh downloads — nearest first
  unless (null getTexCap || frameCount < 30) $ do
    -- SPIKE #3 (2b): arrival-sculpt delta first (no held-drain for sculpts).
    when (incrEnabled && not (null reqDeltaSculpt)) $ do
      let dsc = sortOn (\(u, _) -> Map.findWithDefault maxDist u distMap)
                       (Set.toList (Set.fromList reqDeltaSculpt))
      _ <- requestSculpts sculptCache getTexCap dsc 8
      pure ()
    -- Change C: gate the full-list sculpt republish. Delta pump above stays.
    when repubFire $ do
      _ <- requestSculpts sculptCache getTexCap sortedSculpts 8
      pure ()
  tRqSc <- plNow   -- PHASELEAF leaf 6 close / inner bracket close
  pure $! ReqSpans
    { rqSigTk   = tRqSig   - tRq0
    , rqBakedTk = tRqBaked - tRqSig
    , rqTexTk   = tRqTex   - tRqBaked
    , rqMeshTk  = tRqMesh  - tRqTex
    , rqMatTk   = tRqMat   - tRqMesh
    , rqScTk    = tRqSc    - tRqMat
    , rqInnerTk = tRqSc    - tRq0
    }

{-# NOINLINE reflectionDemandMemo #-}
reflectionDemandMemo :: IORef (Set.Set LLUUID,Set.Set LLUUID)
reflectionDemandMemo=unsafePerformIO(newIORef(Set.empty,Set.empty))

-- | RICH2 MAT2: authored legacy normal/specular maps that nothing else requests
-- (C++ COLLECT_LANE_MAPONLY), as of the last collect swap. A request-ORDER hint:
-- they fetch after every diffuse/material texture, so the textures that make the
-- scene (and every avatar) look loaded are not queued behind ~2,500 maps (TestVenue G3:
-- avatars reached their waiting floor at f=840 vs master's f=600). PIN_RENDER:
-- written at the swap and read by the request phase, both on the render thread;
-- the Set is built strictly from an exported list (no shared thunks).
{-# NOINLINE legacyMapOnlyRef #-}
legacyMapOnlyRef :: IORef (Set.Set LLUUID)
legacyMapOnlyRef = unsafePerformIO (newIORef Set.empty)

{-# NOINLINE mat2OrderPrintedRef #-}
mat2OrderPrintedRef :: IORef Int
mat2OrderPrintedRef = unsafePerformIO (newIORef (-1))

{-# INLINE setLegacyMapOnly #-}
setLegacyMapOnly :: Set.Set LLUUID -> IO ()
setLegacyMapOnly s = Set.size s `seq` (writeIORef legacyMapOnlyRef s >> setMapOnlyTextures s)
  -- MAT S3: the same set, mirrored into Viewer.MapSharp for TextureCache's SAVE mode
  -- (TextureCache cannot import this module: AssetCollect imports TextureCache).

{-# INLINE getLegacyMapOnly #-}
getLegacyMapOnly :: IO (Set.Set LLUUID)
getLegacyMapOnly = readIORef legacyMapOnlyRef

-- | MAT S9 (lane-MAT 2026-10-31, prereg 42D79C7D §2 item 3): the PRE-S9 map-only set
-- (C++ COLLECT_LANE_MAPONLY_F3 = mapTex minus texNonMap), as of the last collect swap. Read
-- ONLY by the F3 in-frustum map admission, so F3 requests exactly what it did before S9: a
-- dual-use structure map that left 'legacyMapOnlyRef' could otherwise sit in no request set
-- while its map-use prim is in frustum. PIN_RENDER, like 'legacyMapOnlyRef' (written at the
-- swap, read at the in-frustum publish, both on the render thread).
{-# NOINLINE legacyMapOnlyF3Ref #-}
legacyMapOnlyF3Ref :: IORef (Set.Set LLUUID)
legacyMapOnlyF3Ref = unsafePerformIO (newIORef Set.empty)

{-# INLINE setLegacyMapOnlyF3 #-}
setLegacyMapOnlyF3 :: Set.Set LLUUID -> IO ()
setLegacyMapOnlyF3 s = Set.size s `seq` writeIORef legacyMapOnlyF3Ref s

{-# INLINE getLegacyMapOnlyF3 #-}
getLegacyMapOnlyF3 :: IO (Set.Set LLUUID)
getLegacyMapOnlyF3 = readIORef legacyMapOnlyF3Ref

-- | MAT S2 "MAPS-AFTER-LOAD" (lane-MAT 2026-10-30; Yeuph's yes to (i): avatars' bump / shine
-- maps may arrive a few seconds after the scene counts as loaded; colour stays inside the load
-- clock). The AVATAR map-only textures (avMapL in the request sort) are not offered until the
-- engine's release census ('c_engine_avwait_first_v2_zero': the first census that is tight-0 AND
-- holds the pressure loadgate in the same call, so releasing cannot delay the load), or the 120 s
-- backstop.
-- The held set is published to the census ('matS2PublishHeld'), which counts it under its own
-- reason `held`, outside v2wait / notreq / plPending, so the hold cannot keep its own release
-- census from coming (A2's circularity, MATA2_DESK_PAGE §1). Default ON;
-- OPENGIRL_MAPS_AFTER_LOAD=0 restores today's behaviour (no hold, no FFI call).
{-# NOINLINE matS2Enabled #-}
matS2Enabled :: Bool
matS2Enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MAPS_AFTER_LOAD"
  pure (v /= Just "0")

-- | MAT S2 starvation BACKSTOP (the FIX12 class: a hold that never reopens), kept from A2 at
-- 120 s from the hold's own t0 (the session's first request phase): the hold opens whatever the
-- census says. Expected count 0 on every leg; a backstop open is a finding.
matS2BackstopNs :: Word64
matS2BackstopNs = 120000000000

foreign import ccall unsafe "engine_avwait_first_v2_zero"
  c_engine_avwait_first_v2_zero :: IO Word64
-- | (uuids 16 B each, count, open): open = 0 replaces the census's held set; open = 1 = the hold
-- opened (the set moves to the census's released set, the relLeft witness).
foreign import ccall unsafe "engine_avwait_map_hold_set"
  c_engine_avwait_map_hold_set :: Ptr Word8 -> Word32 -> Word8 -> IO ()

-- | MAT S2 hold state, PIN_RENDER (the request phase, render thread only): (open, monotonic ns
-- of the first hold check; 0 = not armed yet). Process-global and ONE-SHOT: it opens once and
-- never re-closes; TP, region crossing and relog do not re-arm it.
{-# NOINLINE matS2HoldRef #-}
matS2HoldRef :: IORef (Bool, Word64)
matS2HoldRef = unsafePerformIO (newIORef (False, 0))

-- | The hold state the cached request sort was built under (True = avatar maps offered). Starts
-- True, so with S2 off (always open) the sort-cache gate and the republish signal are today's.
{-# NOINLINE matS2SortHoldRef #-}
matS2SortHoldRef :: IORef Bool
matS2SortHoldRef = unsafePerformIO (newIORef True)

-- | Size of the last held set published (for the open line).
{-# NOINLINE matS2HeldNRef #-}
matS2HeldNRef :: IORef Int
matS2HeldNRef = unsafePerformIO (newIORef 0)

{-# INLINE matS2PublishHeld #-}
matS2PublishHeld :: [LLUUID] -> IO ()
matS2PublishHeld us =
  BS.useAsCStringLen (BS.concat (map uuidBytes us)) $ \(p, len) -> do
    writeIORef matS2HeldNRef $! len `div` 16
    c_engine_avwait_map_hold_set (castPtr p) (fromIntegral (len `div` 16)) 0

-- | MAT S2: is the avatar-map hold open? Arms on the first call, opens ONCE on the first tight-0
-- census or at the 120 s backstop, tells the census (held -> released) and prints one
-- [MATS2-HOLD] line. Always True when S2 is off.
{-# INLINE matS2HoldOpen #-}
matS2HoldOpen :: Int -> IO Bool
matS2HoldOpen frameCount
  | not matS2Enabled = pure True
  | otherwise = do
      (open, t0) <- readIORef matS2HoldRef
      if open then pure True else do
        now <- getMonotonicTimeNSec
        censusF <- c_engine_avwait_first_v2_zero
        let !t0'     = if t0 == 0 then now else t0
            census   = censusF /= 0
            backstop = now - t0' >= matS2BackstopNs
            opened   = census || backstop
        writeIORef matS2HoldRef (opened, t0')
        when opened $ do
          c_engine_avwait_map_hold_set nullPtr 0 1
          heldN <- readIORef matS2HeldNRef
          putStrLn $ "[MATS2-HOLD] open f=" ++ show frameCount
            ++ " reason=" ++ (if census then "census" else "backstop120s")
            ++ " censusF=" ++ show censusF
            ++ " heldMs=" ++ show ((now - t0') `div` 1000000)
            ++ " held=" ++ show heldN
            ++ " backstop120s=" ++ (if census then "0" else "1")
          hFlush stdout
        pure opened
