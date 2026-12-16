{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}
-- | Mission 46 / Mission 81 R0: measurement-only off-frustum texture-fill
-- instrumentation.
--
-- R0 deliberately changes no admission, residency, upload, eviction, mesh, or
-- draw decision.  It contributes two render-thread instruments:
--
--   * @[FILL-LAG]@: frame latency from the EXISTING engine-staged frustum
--     @entered@ delta to all of a world object's textures reaching their
--     shipping in-frustum target discard.
--   * @[FILL-CENSUS]@: the unique off-frustum F1 texture mass priced at fill
--     bias 1 and 2, including the honest distance-key admission coverage.
--
-- PIN declaration: every node in this module is PIN_RENDER.  The two engine
-- map snapshots used by the census/target probe are existing PIN_ENGINE
-- shared-read paths, called sequentially in their established order.  There is
-- no forkIO, queue publication, lock acquisition, or PIN_SOLE_FORCER claim.
module Viewer.Frame.VramFill
  ( vramFillLagEnabled
  , noteVramFillEntered
  , runVramFillR0
  , vramFillCsvHeader
  , takeVramFillCsv
  ) where

import Control.Monad (when)
import Data.IORef
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.List (sort, sortOn)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID, isBakedSentinel, isNull)
import Viewer.PrimGeom
  ( isLikelyRealUUID, llPcodeAvatar )
import Viewer.SceneTypes (SceneObject(..))
import Viewer.TextureCache
  ( TextureCache, VramFillTextureSnapshot(..), bc7BytesFor
  , screenFloorDiscard, snapshotVramFillDecoded
  , snapshotVramFillTargets, snapshotVramFillTextureState )
import Viewer.Win32 (queryPerformanceCounter, queryPerformanceFrequency)

-- | Default-on retreat gate.  The rung-specific flag and the ladder-wide flag
-- both disable every state write, log, and CSV suffix.
{-# NOINLINE vramFillLagEnabled #-}
vramFillLagEnabled :: Bool
vramFillLagEnabled = unsafePerformIO $ do
  allFill <- lookupEnv "OPENGIRL_FILL"
  lag     <- lookupEnv "OPENGIRL_FILL_LAG"
  pure (allFill /= Just "0" && lag /= Just "0")

readBoundedEnv :: String -> Int -> Int -> Int -> IO Int
readBoundedEnv name def lo hi = do
  mv <- lookupEnv name
  pure $ max lo (min hi (maybe def id (mv >>= readMaybe)))

{-# NOINLINE fillLagK #-}
fillLagK :: Int
fillLagK = unsafePerformIO (readBoundedEnv "OPENGIRL_FILL_LAG_K" 60 1 600)

{-# NOINLINE fillLagTimeout #-}
fillLagTimeout :: Int
fillLagTimeout = unsafePerformIO (readBoundedEnv "OPENGIRL_FILL_LAG_TIMEOUT" 600 fillLagK 3600)

fillPendingCap, fillRingCap :: Int
fillPendingCap = 4096
fillRingCap = 512

{-# NOINLINE fillQpcFreq #-}
fillQpcFreq :: Integer
fillQpcFreq = fromIntegral (unsafePerformIO queryPerformanceFrequency)

data LagPending = LagPending
  { lpEntryFrame :: !Int
  , lpTextures   :: !(Maybe (Set LLUUID))
  , lpTargets    :: !(Map LLUUID Int)
  , lpLastProbe  :: !Int
  }

data LagRecord = LagRecord
  { lrFrames   :: !Int
  , lrResolved :: !Bool
  }

data LagSummary = LagSummary
  { lsTerminalN :: !Int
  , lsResolvedN :: !Int
  , lsP50       :: !Int
  , lsP95       :: !Int
  , lsP99       :: !Int
  , lsHitN      :: !Int
  , lsHitRate   :: !Double
  }

emptyLagSummary :: LagSummary
emptyLagSummary = LagSummary 0 0 (-1) (-1) (-1) 0 0

data FillCensus = FillCensus
  { fcOffWorldObjN :: !Int
  , fcCandidateTexN :: !Int
  , fcAdmitN       :: !Int
  , fcRadiusN      :: !Int
  , fcPricedN      :: !Int
  , fcBias1TrueB   :: !Double
  , fcBias1LedgerB :: !Double
  , fcBias2TrueB   :: !Double
  , fcBias2LedgerB :: !Double
  , fcAdmitCoverage :: !Double
  , fcRadiusCoverage :: !Double
  , fcPriceCoverage :: !Double
  }

emptyFillCensus :: FillCensus
emptyFillCensus = FillCensus 0 0 0 0 0 0 0 0 0 0 0 0

data FillState = FillState
  { fsPending       :: !(IntMap LagPending)
  , fsRing          :: !(Seq LagRecord)
  , fsEnteredTotal  :: !Int
  , fsResolvedTotal :: !Int
  , fsTimeoutTotal  :: !Int
  , fsAbandonedTotal :: !Int
  , fsExcludedTotal :: !Int
  , fsNoTextureTotal :: !Int
  , fsOverflowTotal :: !Int
  , fsActivity      :: !Bool
  , fsSummary       :: !LagSummary
  , fsCensus        :: !FillCensus
  , fsSummaryFrame  :: !Int
  , fsLastFrame     :: !Int
  , fsFrameMs       :: !Double
  , fsNoteTicks     :: !Integer
  }

emptyFillState :: FillState
emptyFillState = FillState IntMap.empty Seq.empty 0 0 0 0 0 0 0 False
                   emptyLagSummary emptyFillCensus (-1) (-1) 0 0

{-# NOINLINE fillStateRef #-}
fillStateRef :: IORef FillState
fillStateRef = unsafePerformIO (newIORef emptyFillState)

-- | Stamp the already-drained frustum-entry delta.  No scene or engine walk is
-- added here.  Re-entry replaces an older unfinished observation for that LID.
noteVramFillEntered :: Int -> IntSet -> IO ()
noteVramFillEntered frame entered =
  when (vramFillLagEnabled && not (IntSet.null entered)) $ do
    t0 <- queryPerformanceCounter
    s0 <- readIORef fillStateRef
    let add m lid = IntMap.insert lid
                      (LagPending frame Nothing Map.empty (frame - 8)) m
        !p0 = IntSet.foldl' add (fsPending s0) entered
        (!p1, !dropped) = trimPending p0
        !n = IntSet.size entered
        !s1 = s0 { fsPending = p1
                 , fsEnteredTotal = fsEnteredTotal s0 + n
                 , fsOverflowTotal = fsOverflowTotal s0 + dropped
                 , fsActivity = True }
    t1 <- queryPerformanceCounter
    writeIORef fillStateRef
      (s1 { fsNoteTicks = fsNoteTicks s0 + fromIntegral (t1 - t0) })
{-# INLINE noteVramFillEntered #-}

trimPending :: IntMap LagPending -> (IntMap LagPending, Int)
trimPending m
  | dropped <= 0 = (m, 0)
  | otherwise =
      let newest = drop dropped (sortOn (lpEntryFrame . snd) (IntMap.toList m))
      in (IntMap.fromList newest, dropped)
  where
    dropped = IntMap.size m - fillPendingCap

-- | Run the R0 observer after the eviction/frustum pass has published its
-- current LID set and per-LID texture contributions.  The exported wrapper is
-- INLINE per extraction law; the substantial implementation stays out of the
-- MeshEviction simplifier cliff.
runVramFillR0
  :: TextureCache
  -> Int
  -> Map Word32 SceneObject
  -> IntSet
  -> Map Word32 [LLUUID]
  -> IO ()
runVramFillR0 = runVramFillR0Impl
{-# INLINE runVramFillR0 #-}

{-# NOINLINE runVramFillR0Impl #-}
runVramFillR0Impl
  :: TextureCache
  -> Int
  -> Map Word32 SceneObject
  -> IntSet
  -> Map Word32 [LLUUID]
  -> IO ()
runVramFillR0Impl tc frame objects currentLids contrib =
  when vramFillLagEnabled $ do
    t0 <- queryPerformanceCounter
    s0 <- readIORef fillStateRef
    let classify (!kept, !abandoned, !excluded, !noTex) lid p
          | not (IntSet.member lid currentLids) =
              (kept, abandoned + 1, excluded, noTex)
          | otherwise =
              case Map.lookup (fromIntegral lid) objects of
                Nothing -> (IntMap.insert lid p kept, abandoned, excluded, noTex)
                Just so | not (isWorldObject objects so) ->
                  (kept, abandoned, excluded + 1, noTex)
                Just _ ->
                  case lpTextures p of
                    Just _ -> (IntMap.insert lid p kept, abandoned, excluded, noTex)
                    Nothing ->
                      case Map.lookup (fromIntegral lid) contrib of
                        Nothing -> (IntMap.insert lid p kept, abandoned, excluded, noTex)
                        Just us ->
                          let !ts = cleanTextureSet us
                          in if Set.null ts
                               then (kept, abandoned, excluded, noTex + 1)
                               else (IntMap.insert lid (p { lpTextures = Just ts }) kept,
                                     abandoned, excluded, noTex)
        (!pClass, !abN, !exN, !noN) =
          IntMap.foldlWithKey' classify (IntMap.empty, 0, 0, 0) (fsPending s0)

    decoded <- snapshotVramFillDecoded tc
    let needsTarget p
          | frame - lpLastProbe p < 8 = Set.empty
          | otherwise = case lpTextures p of
              Nothing -> Set.empty
              Just ts -> Set.filter (\u -> Map.member u decoded
                                          && Map.notMember u (lpTargets p)) ts
        !wanted = IntMap.foldl' (\a p -> Set.union a (needsTarget p)) Set.empty pClass
    targetRows <- snapshotVramFillTargets tc wanted
    let bind p =
          let due = needsTarget p
          in p { lpTargets = Map.union (lpTargets p)
                              (Map.map snd (Map.restrictKeys targetRows due))
               , lpLastProbe = if Set.null due then lpLastProbe p else frame }
        !pBound = IntMap.map bind pClass
        finish (!kept, !ring, !resolved, !timedOut) lid p =
          let !age = max 0 (frame - lpEntryFrame p)
              ready = case lpTextures p of
                Nothing -> False
                Just ts -> Set.size ts == Map.size (Map.restrictKeys (lpTargets p) ts)
                        && Set.foldl' (\ok u -> ok &&
                             case (Map.lookup u decoded, Map.lookup u (lpTargets p)) of
                               (Just cur, Just target) -> cur <= target
                               _                       -> False) True ts
          in if ready
               then (kept, pushRecord (LagRecord age True) ring, resolved + 1, timedOut)
               else if age >= fillLagTimeout
                 then (kept, pushRecord (LagRecord age False) ring, resolved, timedOut + 1)
                 else (IntMap.insert lid p kept, ring, resolved, timedOut)
        (!pDone, !ring1, !resN, !toN) =
          IntMap.foldlWithKey' finish (IntMap.empty, fsRing s0, 0, 0) pBound
        !changed = abN + exN + noN + resN + toN > 0
        !s1 = s0 { fsPending = pDone
                 , fsRing = ring1
                 , fsResolvedTotal = fsResolvedTotal s0 + resN
                 , fsTimeoutTotal = fsTimeoutTotal s0 + toN
                 , fsAbandonedTotal = fsAbandonedTotal s0 + abN
                 , fsExcludedTotal = fsExcludedTotal s0 + exN
                 , fsNoTextureTotal = fsNoTextureTotal s0 + noN
                 , fsActivity = fsActivity s0 || changed }
        !fire = frame `mod` 600 == 0 && fsActivity s1
    census <- if fire
                then runFillCensus tc objects currentLids
                else pure (fsCensus s1)
    let !summary = if fire then summarizeRing ring1 else fsSummary s1
        !s2 = s1 { fsSummary = summary
                 , fsCensus = census
                 , fsSummaryFrame = if fire then frame else fsSummaryFrame s1
                 , fsActivity = if fire then False else fsActivity s1 }
    writeIORef fillStateRef s2
    when fire $ do
      printLagSummary frame s2
      printFillCensus frame census
      hFlush stdout
    t1 <- queryPerformanceCounter
    let !ticks = fromIntegral (t1 - t0) + fsNoteTicks s0
        !ms = fromIntegral ticks * 1000.0 / fromIntegral fillQpcFreq
    modifyIORef' fillStateRef
      (\s -> s { fsLastFrame = frame, fsFrameMs = ms, fsNoteTicks = 0 })

cleanTextureSet :: [LLUUID] -> Set LLUUID
cleanTextureSet = foldl' step Set.empty
  where
    step s u | isNull u || isBakedSentinel u || not (isLikelyRealUUID u) = s
             | otherwise = Set.insert u s

pushRecord :: LagRecord -> Seq LagRecord -> Seq LagRecord
pushRecord r rs = Seq.drop (max 0 (Seq.length rs + 1 - fillRingCap)) (rs |> r)

summarizeRing :: Seq LagRecord -> LagSummary
summarizeRing rs =
  let records = foldr (:) [] rs
      resolved = sort [lrFrames r | r <- records, lrResolved r]
      hitN = length [() | r <- records, lrResolved r, lrFrames r <= fillLagK]
      terminalN = length records
      rate = ratio hitN terminalN
  in LagSummary terminalN (length resolved)
       (percentile 0.50 resolved) (percentile 0.95 resolved)
       (percentile 0.99 resolved) hitN rate

percentile :: Double -> [Int] -> Int
percentile _ [] = -1
percentile p xs = xs !! min (length xs - 1)
                         (floor (p * fromIntegral (length xs - 1)))

-- | F1 excludes the complete avatar-attachment linkset, not only direct
-- children.  Follow the already-materialised SceneObject parents with a small
-- cycle/depth guard; no FFI or second scene snapshot is involved.
isWorldObject :: Map Word32 SceneObject -> SceneObject -> Bool
isWorldObject objects so = soPCode so /= llPcodeAvatar
                        && not (hasAvatarAncestor 0 IntSet.empty (soParentID so))
  where
    hasAvatarAncestor :: Int -> IntSet -> Word32 -> Bool
    hasAvatarAncestor !depth !seen lid
      | lid == 0 || depth >= 16 = False
      | IntSet.member (fromIntegral lid) seen = False
      | otherwise = case Map.lookup lid objects of
          Nothing -> False
          Just parent
            | soPCode parent == llPcodeAvatar -> True
            | otherwise -> hasAvatarAncestor (depth + 1)
                (IntSet.insert (fromIntegral lid) seen) (soParentID parent)

runFillCensus
  :: TextureCache -> Map Word32 SceneObject -> IntSet -> IO FillCensus
runFillCensus tc objects currentLids = do
  snap <- snapshotVramFillTextureState tc
  let isCandidate so = isWorldObject objects so
                    && not (IntSet.member (fromIntegral (soLocalID so)) currentLids)
      !objN = length [() | so <- Map.elems objects, isCandidate so]
      -- The decoded map is the authoritative resident-texture universe.  A
      -- distance key is the collector's whole-draw-ball liveness signal; keep
      -- the explicit request set as the honest no-distance fallback whose
      -- coverage R0 is meant to expose.  Their intersection avoids treating
      -- mesh/material UUIDs in the distance map as textures without inventing
      -- a SceneObject-to-texture join that the slim scene snapshot cannot make.
      !residentTex = Map.keysSet (vftsDecodedDiscard snap)
      !liveTex = Map.keysSet (vftsDistSq snap) `Set.union` vftsRequestTex snap
      !excludedTex = Set.unions
        [vftsAvatarTex snap, vftsBakedTex snap, vftsInFrustum snap]
      !candidateTex = Set.filter validTexture
        ((residentTex `Set.intersection` liveTex) `Set.difference` excludedTex)
      !candN = Set.size candidateTex
      !admitN = Set.size (Set.filter (`Map.member` vftsDistSq snap) candidateTex)
      !radiusN = Set.size (Set.filter (\u -> Map.findWithDefault 0 u (vftsRadius snap) > 0)
                                      candidateTex)
      price (!n, !b1t, !b1l, !b2t, !b2l) u =
        case ( Map.lookup u (vftsDecodedDiscard snap)
             , Map.lookup u (vftsResolution snap)
             , Map.lookup u (vftsDistSq snap)) of
          (Just cd, Just (texels, maxDim), Just rawDsq)
            | texels > 0 && maxDim > 0 ->
              let rep = max 1.0 (min 32.0 (Map.findWithDefault 0 u (vftsMaxRepeat snap)))
                  dsq = rawDsq / (rep * rep)
                  nativeDim = maxDim * (2 ^ cd)
                  nativeTexels = texels * pow4 cd
                  floorD = screenFloorDiscard nativeDim
                             (Map.findWithDefault 0 u (vftsRadius snap))
                             (vftsViewportH snap) dsq
                  (t1, l1) = priceAt nativeTexels nativeDim (min 4 (max 0 (floorD + 1)))
                  (t2, l2) = priceAt nativeTexels nativeDim (min 4 (max 0 (floorD + 2)))
              in (n + 1, b1t + t1, b1l + l1, b2t + t2, b2l + l2)
          _ -> (n, b1t, b1l, b2t, b2l)
      (!pricedN, !b1True, !b1Ledger, !b2True, !b2Ledger) =
        Set.foldl' price (0, 0, 0, 0, 0) candidateTex
  pure $! FillCensus objN candN admitN radiusN pricedN
            b1True b1Ledger b2True b2Ledger
            (ratio admitN candN) (ratio radiusN candN) (ratio pricedN candN)
  where
    validTexture u = not (isNull u) && not (isBakedSentinel u)
                  && isLikelyRealUUID u

priceAt :: Int -> Int -> Int -> (Double, Double)
priceAt nativeTexels nativeDim discard =
  let texels = max 1 (nativeTexels `div` pow4 discard)
      maxDim = max 1 (nativeDim `div` (2 ^ discard))
  in (bc7BytesFor texels maxDim, fromIntegral texels * 4.0)

pow4 :: Int -> Int
pow4 n = 4 ^ max 0 (min 8 n)

ratio :: (Integral a, Integral b) => a -> b -> Double
ratio n d | d <= 0    = 0
          | otherwise = fromIntegral n / fromIntegral d

printLagSummary :: Int -> FillState -> IO ()
printLagSummary frame FillState{..} = do
  let LagSummary{..} = fsSummary
  putStrLn $ "[FILL-LAG] f=" ++ show frame
    ++ " entered=" ++ show fsEnteredTotal
    ++ " resolved=" ++ show fsResolvedTotal
    ++ " timeout=" ++ show fsTimeoutTotal
    ++ " pending=" ++ show (IntMap.size fsPending)
    ++ " abandoned=" ++ show fsAbandonedTotal
    ++ " excluded=" ++ show fsExcludedTotal
    ++ " noTex=" ++ show fsNoTextureTotal
    ++ " overflow=" ++ show fsOverflowTotal
    ++ " ring=" ++ show lsTerminalN
    ++ " resolvedRing=" ++ show lsResolvedN
    ++ " p50/p95/p99=" ++ show lsP50 ++ "/" ++ show lsP95 ++ "/" ++ show lsP99
    ++ " hitK=" ++ show lsHitN ++ "/" ++ show lsTerminalN
    ++ " K=" ++ show fillLagK
    ++ " hitRate=" ++ f3 lsHitRate

printFillCensus :: Int -> FillCensus -> IO ()
printFillCensus frame FillCensus{..} =
  putStrLn $ "[FILL-CENSUS] f=" ++ show frame
    ++ " offWorldObjN=" ++ show fcOffWorldObjN
    ++ " candidateTexN=" ++ show fcCandidateTexN
    ++ " admitN=" ++ show fcAdmitN
    ++ " radiusN=" ++ show fcRadiusN
    ++ " pricedN=" ++ show fcPricedN
    ++ " admitCoverage=" ++ f3 fcAdmitCoverage
    ++ " radiusCoverage=" ++ f3 fcRadiusCoverage
    ++ " priceCoverage=" ++ f3 fcPriceCoverage
    ++ " bias1TrueMB=" ++ mb2 fcBias1TrueB
    ++ " bias1LedgerMB=" ++ mb2 fcBias1LedgerB
    ++ " bias2TrueMB=" ++ mb2 fcBias2TrueB
    ++ " bias2LedgerMB=" ++ mb2 fcBias2LedgerB

-- | END-appended CSV schema.  Empty under the opt-out so the baseline schema is
-- restored exactly.
vramFillCsvHeader :: String
vramFillCsvHeader
  | not vramFillLagEnabled = ""
  | otherwise =
      ",fillLagEnteredN,fillLagResolvedN,fillLagTimeoutN,fillLagPendingN"
   ++ ",fillLagAbandonedN,fillLagExcludedN,fillLagNoTexN,fillLagOverflowN"
   ++ ",fillLagRingN,fillLagResolvedRingN,fillLagP50F,fillLagP95F,fillLagP99F"
   ++ ",fillLagK,fillLagHitN,fillLagHitRate,fillOffWorldObjN,fillCandidateTexN"
   ++ ",fillAdmitN,fillRadiusN,fillPricedN,fillAdmitCoverage,fillRadiusCoverage"
   ++ ",fillPriceCoverage,fillBias1TrueMB,fillBias1LedgerMB,fillBias2TrueMB"
   ++ ",fillBias2LedgerMB,fillR0SummaryFire,fillR0Ms"

-- | Format one per-frame suffix and return this frame's measured PIN_RENDER
-- contribution for SE_max.  The time sample is consumed only by its own frame,
-- so an odd/non-eviction frame cannot inherit the previous pass's cost.
takeVramFillCsv :: Int -> IO (String, Double)
takeVramFillCsv frame
  | not vramFillLagEnabled = pure ("", 0)
  | otherwise = takeVramFillCsvImpl frame
{-# INLINE takeVramFillCsv #-}

{-# NOINLINE takeVramFillCsvImpl #-}
takeVramFillCsvImpl :: Int -> IO (String, Double)
takeVramFillCsvImpl frame = do
  s@FillState{..} <- readIORef fillStateRef
  let LagSummary{..} = fsSummary
      FillCensus{..} = fsCensus
      !ms = if fsLastFrame == frame then fsFrameMs else 0
      !fire = if fsSummaryFrame == frame then 1 :: Int else 0
      suffix = concat
        [ ci fsEnteredTotal, ci fsResolvedTotal, ci fsTimeoutTotal
        , ci (IntMap.size fsPending), ci fsAbandonedTotal, ci fsExcludedTotal
        , ci fsNoTextureTotal, ci fsOverflowTotal, ci lsTerminalN, ci lsResolvedN
        , ci lsP50, ci lsP95, ci lsP99, ci fillLagK, ci lsHitN, cf lsHitRate
        , ci fcOffWorldObjN, ci fcCandidateTexN, ci fcAdmitN, ci fcRadiusN
        , ci fcPricedN, cf fcAdmitCoverage, cf fcRadiusCoverage, cf fcPriceCoverage
        , cf (toMB fcBias1TrueB), cf (toMB fcBias1LedgerB)
        , cf (toMB fcBias2TrueB), cf (toMB fcBias2LedgerB), ci fire, cf ms ]
  when (fsLastFrame == frame) $
    writeIORef fillStateRef (s { fsFrameMs = 0 })
  pure (suffix, ms)

ci :: Int -> String
ci x = ',' : show x

cf :: Double -> String
cf x = ',' : showFFloat (Just 4) x ""

f3 :: Double -> String
f3 x = showFFloat (Just 3) x ""

toMB :: Double -> Double
toMB x = x / (1024 * 1024)

mb2 :: Double -> String
mb2 x = showFFloat (Just 2) (toMB x) ""
