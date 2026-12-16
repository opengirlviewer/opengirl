{-# LANGUAGE BangPatterns #-}
-- | Viewer.Frame.SelfHoleFill — re-request SELF attachment parts the sim created
-- but never sent (owner bug 2026-09-28: "forearm meshes vanished after the 2nd TP").
--
-- Evidence (lane C 2026-09-29, P/_OPUS55_LANEC_REVISIT_ATTACH_TRIAGE_2026-09-29.md):
-- on arrival our attachments are rezzed into a dense block of local IDs right
-- after the avatar's own. On a REVISIT of a region seen earlier in the session
-- the sim sent only 72 of 115 parts (owner live: 41 of 115) and never sent the
-- rest in any form (no full / compressed / cached update, no kill); the 43
-- missing parts sat exactly on the 43 holes of that block. A region can create
-- the objects and simply not push them, so the viewer asks for them by local ID
-- (RequestMultipleObjects, the protocol's cache-miss message).
--
-- Guard rails (Envy, 2026-09-29):
--   * only lids inside the block's OBSERVED [min, max] of authoritative self
--     parts (over the whole stay in the region, so a part that arrived and then
--     left without a sim KillObject still counts), and only ones that are not
--     resident in the scene at all; a block wider than 4x the expected count
--     + 64 (a far-off late attach) is not requested;
--   * only after arrival settles (the self part count unchanged for
--     'settleSec'), and only while the region's part count is below this
--     session's high-water (a complete outfit never requests anything);
--   * at most 'maxHoles' lids, one request plus at most one retry per region;
--   * a witness line per step: holes / requested / answered (self vs not ours)
--     / killed (the sim's KillObject reply to a lid that isn't ours) / missing.
--
-- PIN_RENDER: one call per frame from the render loop, self-gated to 1 Hz; each
-- live tick is one shared-lock C++ closure query plus one residency probe per
-- block lid. After the retry (or a complete arrival) it is silent until the
-- self avatar's local ID changes, i.e. the next region.
--
-- Default ON; OPENGIRL_SELF_HOLEFILL=0 opts out. Under network replay the
-- request is a no-op (egress denied) and the witness still prints what it would
-- have asked for.
module Viewer.Frame.SelfHoleFill
  ( runSelfHoleFill
  , selfHoleFillEnabled
  ) where

import Control.Monad (when, filterM)
import Data.IORef
import Data.List (sort)
import Data.Maybe (isJust, isNothing)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)
import GHC.Clock (getMonotonicTime)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID)
import Viewer.SceneFFI (AvatarClosureSnapshot(..), CSceneObject(..),
                        sceneGetAvatarClosure, sceneGetObject)
import Viewer.UdpCircuit (UdpConfig, sendRequestMultipleObjects, recentKillsRef)

{-# NOINLINE selfHoleFillEnabled #-}
selfHoleFillEnabled :: Bool
selfHoleFillEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_SELF_HOLEFILL"

-- | The self part count must hold still this long before the block is judged.
settleSec :: Double
settleSec = 5.0

-- | Seconds between the first request and the retry (and the answer window).
retrySec :: Double
retrySec = 15.0

-- | Cap on lids per request (one RequestMultipleObjects message).
maxHoles :: Int
maxHoles = 255

-- | Avatar pcode (LL_PCODE_AVATAR).
pcodeAvatar :: Integral a => a
pcodeAvatar = 47

data Phase = Watching | Requested !Int !Double !(Set.Set Word32) | Done
  deriving Eq

data HoleState = HoleState
  { hsAvLid     :: !Word32
  , hsLastTick  :: !Double
  , hsParts     :: !Int      -- ^ part count at the last tick
  , hsStableAt  :: !Double   -- ^ when 'hsParts' last changed
  , hsPhase     :: !Phase
  , hsLids      :: !(Set.Set Word32)  -- ^ our part lids at the last tick (detach tracking)
  , hsBlock     :: !(Maybe (Word32, Word32))
    -- ^ lowest / highest lid of ours OBSERVED in this region. Holes are judged over
    --   this, not the instantaneous closure, so a part that was here and left
    --   without a sim KillObject is still inside the block that is checked.
  }

{-# NOINLINE holeStateRef #-}
holeStateRef :: IORef HoleState
holeStateRef = unsafePerformIO (newIORef (HoleState 0 0 (-1) 0 Watching Set.empty Nothing))

-- | Session high-water of the self part count (the outfit we expect back),
-- lowered by one for every part of ours the sim explicitly killed while it was
-- resident (a detach), so a smaller outfit is not read as a loss forever.
{-# NOINLINE partHighWaterRef #-}
partHighWaterRef :: IORef Int
partHighWaterRef = unsafePerformIO (newIORef 0)

-- | Once per frame on the render thread. @avLidHint@ may be stale or 0 (it is
-- only the lookup hint): the region is keyed on the root the closure query
-- resolves by UUID, so a new region always resets the state.
runSelfHoleFill :: UdpConfig -> LLUUID -> Word32 -> IO ()
runSelfHoleFill cfg agentId avLidHint = when selfHoleFillEnabled $ do
  now <- getMonotonicTime
  st0 <- readIORef holeStateRef
  when (now - hsLastTick st0 >= 1.0) $ do
    closure <- sceneGetAvatarClosure agentId avLidHint True 8192
    let avLid = acsRootLid closure
        st | hsAvLid st0 /= avLid = HoleState avLid now (-1) now Watching Set.empty Nothing
           | otherwise            = st0 { hsLastTick = now }
        partLids = sort [ csoLocalId r | r <- acsRows closure
                                       , csoPCode r /= pcodeAvatar ]
        nParts   = length partLids
        partSet  = Set.fromList partLids
    kills <- readIORef recentKillsRef
    -- A part of ours that left the closure by an explicit KillObject is a detach.
    let detached = length [ l | l <- Set.toList (hsLids st)
                              , not (Set.member l partSet), Map.member l kills ]
    hw <- atomicModifyIORef' partHighWaterRef
            (\h -> let h' = max nParts (h - detached) in (h', h'))
    let block = case (hsBlock st, partLids) of
          (b, [])            -> b
          (Nothing, ls)      -> Just (head ls, last ls)
          (Just (lo, hi), ls) -> Just (min lo (head ls), max hi (last ls))
    if avLid == 0 || hsPhase st == Done
      then writeIORef holeStateRef st { hsLids = partSet, hsBlock = block }
      else do
      let stableAt = if nParts /= hsParts st then now else hsStableAt st
          st' = st { hsLastTick = now, hsParts = nParts, hsStableAt = stableAt
                   , hsLids = partSet, hsBlock = block }
          -- a tombstoned lid is known dead (the sim killed it), not missing
          holesNow = case block of
            Nothing -> pure []
            Just (lo, hi) -> filterM (\l -> isNothing <$> sceneGetObject l)
                               [ l | l <- [lo .. hi]
                                   , l /= avLid, not (Set.member l partSet)
                                   , not (Map.member l kills) ]
          blockStr = maybe "[]" (\(lo, hi) -> "[" ++ show lo ++ "," ++ show hi ++ "]") block
      case hsPhase st of
        Watching
          | block == Nothing || now - stableAt < settleSec -> writeIORef holeStateRef st'
          | nParts >= hw -> do
              -- complete (or the first region, which sets the high-water): nothing to do
              writeIORef holeStateRef st' { hsPhase = Done }
          | maybe False (\(lo, hi) -> fromIntegral (hi - lo) > 4 * hw + 64) block -> do
              -- a part rezzed far from the rest (late attach): too sparse to be one block
              putStrLn $ "[SELFHOLE] avLid=" ++ show avLid ++ " parts=" ++ show nParts
                      ++ " expected=" ++ show hw ++ " block=" ++ blockStr
                      ++ " too sparse for the expected count: not requested"
              hFlush stdout
              writeIORef holeStateRef st' { hsPhase = Done }
          | otherwise -> do
              holes <- take maxHoles <$> holesNow
              if null holes
                then do
                  putStrLn $ "[SELFHOLE] avLid=" ++ show avLid ++ " parts=" ++ show nParts
                          ++ " expected=" ++ show hw ++ " block=" ++ blockStr
                          ++ " holes=0 (missing parts are outside the block: not requested)"
                  hFlush stdout
                  writeIORef holeStateRef st' { hsPhase = Done }
                else do
                  sendRequestMultipleObjects cfg holes
                  putStrLn $ "[SELFHOLE] req#1 avLid=" ++ show avLid ++ " parts=" ++ show nParts
                          ++ " expected=" ++ show hw ++ " block=" ++ blockStr
                          ++ " holes=" ++ show (length holes) ++ " requested=" ++ show (length holes)
                          ++ " lids=" ++ show (take 12 holes)
                  hFlush stdout
                  writeIORef holeStateRef st' { hsPhase = Requested 1 now (Set.fromList holes) }
        Requested n tReq asked
          | now - tReq < retrySec -> writeIORef holeStateRef st'
          | otherwise -> do
              -- answer window over: classify every lid we asked for
              answered <- filterM (\l -> isJust <$> sceneGetObject l)
                            (Set.toList asked)
              let answeredSelf  = length [ l | l <- answered, Set.member l partSet ]
                  answeredOther = length answered - answeredSelf
                  killed        = length [ l | l <- Set.toList asked
                                             , Map.member l kills, l `notElem` answered ]
              holes <- take maxHoles <$> holesNow
              putStrLn $ "[SELFHOLE] ans#" ++ show n ++ " avLid=" ++ show avLid
                      ++ " requested=" ++ show (Set.size asked)
                      ++ " answeredSelf=" ++ show answeredSelf
                      ++ " answeredOther=" ++ show answeredOther
                      ++ " killed=" ++ show killed
                      ++ " parts=" ++ show nParts ++ " expected=" ++ show hw
                      ++ " holesNow=" ++ show (length holes)
              hFlush stdout
              if n >= 2 || null holes || nParts >= hw
                then writeIORef holeStateRef st' { hsPhase = Done }
                else do
                  sendRequestMultipleObjects cfg holes
                  putStrLn $ "[SELFHOLE] req#2 avLid=" ++ show avLid
                          ++ " requested=" ++ show (length holes) ++ " lids=" ++ show (take 12 holes)
                  hFlush stdout
                  writeIORef holeStateRef st' { hsPhase = Requested 2 now (Set.fromList holes) }
        Done -> writeIORef holeStateRef st'
