{-# LANGUAGE BangPatterns #-}
-- | [REFIT-DEMOTE] (lane-HP 2026-11-06, Envy alpha MUST; plan memory/lanes/lane-HP_REFIT_DEMOTE_ASYNC_PLAN_2026-11-06.md).
-- The queue core of the async demote lane, kept free of the texture cache so refit-demote-selftest drives the SAME
-- code the viewer runs. 'Viewer.TextureCache' owns the one instance ('refitDemoteQ') and the job type.
--
--   G1  demote lane first: demote jobs sit in their own queue, and 'popRefitJob' takes them before any shared
--       (sharpen / self-bake) job. While the engine's pending uploads are high, a worker may still take a demote
--       (it frees bytes) but never a shared job.
--   G2  in-flight cap: 'demoteAdmit' lets a pass enqueue only up to cap - (queued + started).
--   G3  growth hold: 'growthHeld' is True while any demote is queued or started; the pass then enqueues no sharpen
--       and no self-bake.
--   G4  wall-time backstop: 'demoteTakeStale' hands back every still-QUEUED demote once the oldest has waited
--       longer than the threshold. Started jobs are never touched (they finish on their worker).
--
-- The in-flight count is DERIVED (queue length + started count), so every exit lowers it: a pop moves a job from
-- queued to started in one transaction, 'demoteFinish' (the worker's finally) drops a started one, and
-- 'demoteClearQueued' (TP) and 'demoteTakeStale' (G4) drop queued ones by removing them.
-- PIN: no new frame node. The pass side runs on hs-render (PIN_RENDER, as before); the worker side is the existing
-- refitWorker pool, which already holds the sole-forcer claim over strict job payloads (enqueueRefitJobs).
-- SOLE-FORCER DOMAIN (Envy READ 2026-11-06): queue cells and entries are built and forced on hs-render (the entries by
-- the caller, the spine by 'demoteEnqueue'); workers only match evaluated cells and write back a tail or a strict Map.
-- Every other write is [] or such a tail. 'dqStarted' is a Data.Map.Strict value written by modifyTVar', so it is
-- fully built by whichever thread writes it and holds no thunk for another thread.
module Viewer.RefitDemoteQueue
  ( DemoteEntry(..)
  , DemoteQ(..)
  , newDemoteQIO
  , demoteEnqueue
  , demoteInFlight
  , demoteAdmit
  , demoteSelect
  , growthHeld
  , gateGrowth
  , popRefitJob
  , demoteFinish
  , demoteClearQueued
  , demoteTakeStale
  , Hist
  , histAdd
  , histPct
  , histMax
  ) where

import Control.Concurrent.STM
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)

-- | One queued demote: the job, its key (the uuid), and when it was enqueued (monotonic ns + render frame).
data DemoteEntry k j = DemoteEntry
  { deKey   :: !k
  , deJob   :: !j
  , deEnqNs :: !Word64
  , deEnqFr :: !Int
  }

-- | The demote lane. 'dqStarted' is a multiset of the keys a worker has popped and not yet finished.
data DemoteQ k j = DemoteQ
  { dqQueue   :: !(TVar [DemoteEntry k j])
  , dqStarted :: !(TVar (Map.Map k Int))
  }

{-# INLINE newDemoteQIO #-}
newDemoteQIO :: IO (DemoteQ k j)
newDemoteQIO = DemoteQ <$> newTVarIO [] <*> newTVarIO Map.empty

-- | Append (FIFO among demotes: the head is the oldest, which is what G4 ages). The new list's SPINE is forced here,
-- on the enqueuing thread (hs-render), so no (++) cell is left for a worker to force; the caller forces the entries.
{-# INLINE demoteEnqueue #-}
demoteEnqueue :: DemoteQ k j -> [DemoteEntry k j] -> STM ()
demoteEnqueue dq es = do
  q <- readTVar (dqQueue dq)
  let q' = q ++ es
  length q' `seq` writeTVar (dqQueue dq) q'

-- | Queued + started.
{-# INLINE demoteInFlight #-}
demoteInFlight :: DemoteQ k j -> STM Int
demoteInFlight dq = do
  q <- readTVar (dqQueue dq)
  s <- readTVar (dqStarted dq)
  pure (length q + sum (Map.elems s))

-- | G2: what a pass may enqueue given the cap and the current in-flight count.
{-# INLINE demoteAdmit #-}
demoteAdmit :: Int -> Int -> [a] -> [a]
demoteAdmit cap inFlight = take (max 0 (cap - inFlight))

-- | The pass's async demote batch: candidates already queued or started (any side) are skipped, so one key is never
-- both queued and started; then the G2 cap.
{-# INLINE demoteSelect #-}
demoteSelect :: Ord k => Int -> Int -> Set.Set k -> (a -> k) -> [a] -> [a]
demoteSelect cap inFlight inFlightKeys keyOf =
  demoteAdmit cap inFlight . filter (\c -> not (Set.member (keyOf c) inFlightKeys))

-- | G3: hold growth while any demote is in flight (counted after this pass's own enqueue).
{-# INLINE growthHeld #-}
growthHeld :: Int -> Bool
growthHeld inFlight = inFlight > 0

-- | G3 applied to the pass's two growth batches: (sharpen to send, self-bake to send, held?).
{-# INLINE gateGrowth #-}
gateGrowth :: Int -> [a] -> [b] -> ([a], [b], Bool)
gateGrowth inFlight sharpen selfBake
  | growthHeld inFlight = ([], [], True)
  | otherwise           = (sharpen, selfBake, False)

-- | G1 pop. Left = a demote (now counted as started), Right = a shared job. With @pendHigh@ only a demote can be
-- taken and an empty demote lane returns Nothing (the caller sleeps, as the old throttle did); otherwise an empty
-- pair of queues blocks ('retry' wakes on a write to either).
{-# INLINE popRefitJob #-}
popRefitJob :: Ord k => DemoteQ k j -> TVar [s] -> Bool -> STM (Maybe (Either (DemoteEntry k j) s))
popRefitJob dq shared pendHigh = do
  dqs <- readTVar (dqQueue dq)
  case dqs of
    (e : rest) -> do
      writeTVar (dqQueue dq) rest
      modifyTVar' (dqStarted dq) (Map.insertWith (+) (deKey e) 1)
      pure (Just (Left e))
    []
      | pendHigh -> pure Nothing
      | otherwise -> do
          q <- readTVar shared
          case q of
            []         -> retry
            (j : rest) -> writeTVar shared rest >> pure (Just (Right j))

-- | The worker's finally for a popped demote.
{-# INLINE demoteFinish #-}
demoteFinish :: Ord k => DemoteQ k j -> k -> STM ()
demoteFinish dq k = modifyTVar' (dqStarted dq) (Map.update (\n -> if n <= 1 then Nothing else Just (n - 1)) k)

-- | TP clear: drop every queued demote (started ones finish on their worker and drop themselves). Returns how many.
{-# INLINE demoteClearQueued #-}
demoteClearQueued :: DemoteQ k j -> STM Int
demoteClearQueued dq = do
  q <- readTVar (dqQueue dq)
  writeTVar (dqQueue dq) []
  pure (length q)

-- | G4: once the oldest QUEUED demote is older than @thresholdNs@ at @nowNs@, take every queued demote back for a
-- synchronous run. Entries whose key is also STARTED on a worker are dropped instead of returned (a started job is
-- never redone), and counted: the second component must stay 0 while the pass keeps in-flight keys out of its batch.
{-# INLINE demoteTakeStale #-}
demoteTakeStale :: Ord k => DemoteQ k j -> Word64 -> Word64 -> STM ([DemoteEntry k j], Int)
demoteTakeStale dq nowNs thresholdNs = do
  q <- readTVar (dqQueue dq)
  case q of
    (oldest : _) | nowNs > deEnqNs oldest && nowNs - deEnqNs oldest > thresholdNs -> do
      writeTVar (dqQueue dq) []
      started <- readTVar (dqStarted dq)
      let (dup, keep) = foldr (\e (d, k) -> if Map.member (deKey e) started then (d + 1, k) else (d, e : k)) (0, []) q
      pure (keep, dup)
    _ -> pure ([], 0)

-- | A latency histogram: bucket -> count (1 bucket = 1 unit, clamped at 100000).
type Hist = IM.IntMap Int

{-# INLINE histAdd #-}
histAdd :: Int -> Hist -> Hist
histAdd v = IM.insertWith (+) (max 0 (min 100000 v)) 1

-- | The smallest bucket at or below which a fraction @p@ of the samples sit (0 for an empty histogram).
{-# INLINE histPct #-}
histPct :: Double -> Hist -> Int
histPct p h
  | total <= 0 = 0
  | otherwise  = go 0 (IM.toAscList h)
  where
    total = sum (IM.elems h)
    need  = max 1 (ceiling (p * fromIntegral total) :: Int)
    go _ [] = maybe 0 fst (IM.lookupMax h)
    go !acc ((b, c) : rest) = if acc + c >= need then b else go (acc + c) rest

{-# INLINE histMax #-}
histMax :: Hist -> Int
histMax = maybe 0 fst . IM.lookupMax
