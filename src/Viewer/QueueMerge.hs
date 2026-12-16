-- | [TEXQ-MERGE] (lane B 2026-10-01; memo P/_LANEB_PROTECTED_WAITERS_2026-09-30.md, Envy [66aba8]). The PURE publish
-- rules of the texture and mesh worker queues, kept here so @texqmerge-selftest@ can QuickCheck them without the FFI.
--
-- The texture queue had four producers that each REPLACED it (the asset-collect arrival delta and the full
-- republish in the same pass, the HUD prefetch every collect pass, terrain detail): the last writer won, so a
-- stale full list wiped arrivals and an empty HUD list emptied the scene queue. Now:
--
--   * a PRIORITY publish ('publishPrio': delta, HUD, terrain) PREPENDS its still-needed items to the queue and
--     records them as STICKY (with the time they were published);
--   * a FULL publish ('publishFull') is authoritative for everything else, but keeps the live sticky items at its
--     head;
--   * a sticky item leaves once it is no longer needed (resident / in flight / dropped / failed) or once it is
--     older than 'stickyMaxAgeS' without being republished (a delta item nobody fetched for 30 s is not pinned at
--     the head forever); the TP clear empties the sticky set with the queue.
--
-- The mesh arrival delta uses 'prependCapped': the delta first, the rest of the old queue after, re-capped by the
-- same atlas-pressure budget the replace path applies (budget 0 at the cliff still empties the queue).
--
-- Every export carries {-# INLINE #-} (CLAUDE.md: extracted modules called from hot code are binary-layout sensitive).
module Viewer.QueueMerge
  ( stickyMaxAgeS
  , stickyCap
  , publishPrio
  , publishFull
  , publishReplace
  , prependCapped
  , stickyHolds
  , lapsedPick
  ) where

import qualified Data.Set as Set

-- | A priority item not republished for this long leaves the sticky set (it may still be in the queue).
{-# INLINE stickyMaxAgeS #-}
stickyMaxAgeS :: Double
stickyMaxAgeS = 30

-- | Bound on the sticky set (priority producers publish tens to a few hundred items).
{-# INLINE stickyCap #-}
stickyCap :: Int
stickyCap = 4096

{-# INLINE liveSticky #-}
liveSticky :: (a -> Bool) -> Double -> [(a, Double)] -> [(a, Double)]
liveSticky stillNeeded now = filter (\(u, t) -> stillNeeded u && now - t < stickyMaxAgeS)

-- | Does a live priority request still hold @u@ (published less than 'stickyMaxAgeS' ago)? Stale entries stay in the
-- list until the next publish prunes them, so the age is tested here too. Read by the particle sprite requester
-- ('Viewer.TextureCache.prioRequestLapsed'): no hold = the cache let go of the request.
{-# INLINE stickyHolds #-}
stickyHolds :: Eq a => Double -> [(a, Double)] -> a -> Bool
stickyHolds now sticky u = any (\(v, t) -> v == u && now - t < stickyMaxAgeS) sticky

-- | A priority publish. @needed@ is this publish's already-filtered list. Returns (new queue, new sticky).
{-# INLINE publishPrio #-}
publishPrio :: Ord a => (a -> Bool) -> Double -> [(a, Double)] -> [a] -> [a] -> ([a], [(a, Double)])
publishPrio stillNeeded now sticky old needed =
  let nset    = Set.fromList needed
      sticky' = take stickyCap ([ (u, now) | u <- needed ]
                                ++ [ e | e@(u, _) <- liveSticky stillNeeded now sticky, not (Set.member u nset) ])
      queue'  = needed ++ [ u | u <- old, not (Set.member u nset) ]
  in (queue', sticky')

-- | The authoritative full publish: the live sticky items first, then the full list. Returns (new queue, new sticky).
{-# INLINE publishFull #-}
publishFull :: Ord a => (a -> Bool) -> Double -> [(a, Double)] -> [a] -> ([a], [(a, Double)])
publishFull stillNeeded now sticky needed =
  let live = liveSticky stillNeeded now sticky
      sset = Set.fromList (map fst live)
  in (map fst live ++ [ u | u <- needed, not (Set.member u sset) ], live)

-- | The legacy semantics (opt-out OPENGIRL_TEXQ_MERGE=0, and the self-test's negative control): every publish
-- replaces the queue.
{-# INLINE publishReplace #-}
publishReplace :: [a] -> [a]
publishReplace needed = needed

-- | The mesh arrival delta: the delta first, the old queue after (minus the delta), capped by @budget@ of the merged
-- candidate list (the same budget function the full publish applies).
{-# INLINE prependCapped #-}
prependCapped :: Ord a => ([a] -> Int) -> [a] -> [a] -> [a]
prependCapped budget old delta =
  let dset = Set.fromList delta
      cand = delta ++ [ u | u <- old, not (Set.member u dset) ]
  in take (budget cand) cand

-- | [RQ-a] (lane-HPSCENE 2026-11-23; paper C8E11903, Envy READ 628E2502). The particle sprite requester's pick
-- ('Viewer.TextureCache.prioRequestLapsed') with the engine snapshot quad taken LAZILY. @gate@ is every test that
-- needs no quad (not null, the workers' claim gate, no live sticky hold); @getWanted@ yields the quad-backed fetch
-- test ('fetchWanted'). The quad runs only when some item passes the gate: on the TestVenue replay a sprite the recording
-- lacks sat behind the closed claim gate for the whole leg and the old order still took the quad every frame
-- (~0.92 ms/f on the 1700). Equal to @[x | x <- xs, w x, gate x]@ for every input, in the same order: both tests are
-- pure and total, and the quad cannot add an item the gate dropped. QuickChecked by texqmerge-selftest (r7 equal,
-- r8 the quad runs iff any item passes the gate, r9 = a gate-blind negative control that must fail).
{-# INLINE lapsedPick #-}
lapsedPick :: Monad m => (a -> Bool) -> m (a -> Bool) -> [a] -> m [a]
lapsedPick gate getWanted xs = case filter gate xs of
  [] -> pure []
  cs -> (\w -> filter w cs) <$> getWanted
