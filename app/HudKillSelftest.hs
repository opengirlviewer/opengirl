-- | hudkill-selftest — QuickCheck of the HUD-KILL TOMBSTONE rule ('Viewer.HudKill'; lane B 2026-10-01, memo
-- P/_LANEB_SELFATT_HUDGHOST_2026-10-01.md, Envy [96e2e2] condition (a): a kill-then-re-deliver must never tombstone).
--
-- MODEL. Six HUD roots (0..5); 0..2 are KNOWN self roots, 3..5 are not (children / unknown). All start live. A random
-- timeline of: a sim KILL of a live root (the UDP side queues it; a tick in the SAME instant still shows it — the
-- stale snapshot of a render frame whose scene snapshot predates the kill; any later tick sees the post-kill scene),
-- a RE-DELIVERY of a killed root, render-thread TICKS (drain the queue, run the rule on the live snapshot), and clock
-- ADVANCES. Every timeline ends
-- with two ticks 10 s apart, so every kill has had its window.
--
-- PROPERTIES.
--   SAFETY   every tombstone is of a KNOWN root that was not re-delivered since its last kill and is not live.
--   LIVENESS every known root whose last event is a kill (never re-delivered after it) is tombstoned after that kill.
--   ONCE     a root is never tombstoned more often than it was killed.
--   WEAR     (hudTombstoneNext) after every tick, no live (re-sent / re-attached) root's key is tombstoned: a
--            persisted tombstone never hides a worn HUD; it only gates the grace-inject.
--   GHOST    every known root whose last event is a kill ends with its key tombstoned.
-- NEGATIVE CONTROLS. A naive rule (a kill of a known root IS a detach, decided at the first tick) must FAIL safety,
-- and a tombstone that only ever sets (never cleared by a live root) must FAIL wear. Exit 0 only when all five
-- properties pass and both controls are caught.
module Main (main) where

import qualified OpenGirl.Env
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import Viewer.HudKill

data Ev = EKill Int | ERedeliver Int | ETick | EAdv Double
  deriving Show

instance Arbitrary Ev where
  arbitrary = frequency
    [ (3, EKill <$> choose (0, 5))
    , (2, ERedeliver <$> choose (0, 5))
    , (4, pure ETick)
    , (3, EAdv <$> elements [0.3, 0.5, 1, 2, 3, 6])
    ]

known :: Set Int
known = Set.fromList [0, 1, 2]

type Rule = Double -> Set Int -> Set Int -> [(Int, Double)] -> HudKillState Int -> HudKillStep Int

-- | The control: every known kill is a detach at the first tick that drains it.
naiveRule :: Rule
naiveRule _ kn _ new st = HudKillStep st [ k | (k, _) <- new, Set.member k kn ] [] []

data Sim = Sim
  { sNow      :: !Double
  , sLive     :: !(Set Int)
  , sStale    :: !(Map.Map Int Double)      -- kill time: a tick at that same instant still shows the root
  , sQueue    :: ![(Int, Double)]           -- newest first (hudKillEnqueue order)
  , sLastKill :: !(Map.Map Int Double)
  , sRedeliv  :: !(Set Int)                 -- re-delivered since its last kill
  , sKills    :: !(Map.Map Int Int)
  , sTombs    :: ![(Int, Double, Bool, Bool)]  -- (root, time, re-delivered since last kill, live at that time)
  , sState    :: !(HudKillState Int)
  , sTomb     :: !(Map.Map Int Bool)        -- the on-disk tombstone flag per known root's content key
  , sWearBad  :: ![(Int, Double)]           -- WEAR violations: a truth-live (worn) root left tombstoned after a tick
  }

start :: Sim
start = Sim 0 (Set.fromList [0 .. 5]) Map.empty [] Map.empty Set.empty Map.empty [] emptyHudKill Map.empty []

type TombRule = Bool -> Bool -> Bool -> Bool

-- | The control for WEAR: a tombstone that is never cleared by a live root (the on-disk flag only ever sets).
neverClear :: TombRule
neverClear cur _ confirmed = cur || confirmed

run :: Rule -> [Ev] -> Sim
run rule = runWith rule hudTombstoneNext

-- | One slow tick = HudCache's order: the untombstone pass over the live (snapshot) self roots, then the kill rule,
-- then the confirmed tombstones.
runWith :: Rule -> TombRule -> [Ev] -> Sim
runWith rule tombRule = foldl' ev start
  where
    ev s (EAdv d) = s { sNow = sNow s + d }
    ev s (EKill k)
      | Set.member k (sLive s) = s { sLive = Set.delete k (sLive s), sStale = Map.insert k (sNow s) (sStale s)
                                   , sQueue = (k, sNow s) : sQueue s
                                   , sLastKill = Map.insert k (sNow s) (sLastKill s)
                                   , sRedeliv = Set.delete k (sRedeliv s)
                                   , sKills = Map.insertWith (+) k 1 (sKills s) }
      | otherwise = s                       -- the UDP side only queues kills of RESIDENT HUD prims
    ev s (ERedeliver k)
      | Map.member k (sLastKill s) && not (Set.member k (sLive s)) =
          s { sLive = Set.insert k (sLive s), sRedeliv = Set.insert k (sRedeliv s) }
      | otherwise = s
    ev s ETick =
      let snap = Set.union (sLive s) (Map.keysSet (Map.filter (\t -> sNow s - t < 0.1) (sStale s)))
          HudKillStep st' tombs _ _ = rule (sNow s) known snap (reverse (sQueue s)) (sState s)
          recs = [ (k, sNow s, Set.member k (sRedeliv s), Set.member k (sLive s)) | k <- tombs ]
          cur k m = Map.findWithDefault False k m
          t1 = foldl' (\m k -> Map.insert k (tombRule (cur k m) (Set.member k snap) False) m) (sTomb s) (Set.toList known)
          t2 = foldl' (\m k -> Map.insert k (tombRule (cur k m) False True) m) t1 tombs
          bad = [ (k, sNow s) | k <- Set.toList known, Set.member k (sLive s), cur k t2 ]
      in s { sStale = Map.empty, sQueue = [], sState = st', sTombs = sTombs s ++ recs
           , sTomb = t2, sWearBad = sWearBad s ++ bad }

closeOut :: [Ev] -> [Ev]
closeOut evs = evs ++ [EAdv 10, ETick, EAdv 10, ETick]

prop_safety :: Rule -> [Ev] -> Property
prop_safety rule evs =
  let bad = [ t | t@(k, _, redeliv, liveAt) <- sTombs (run rule (closeOut evs))
                , not (Set.member k known) || redeliv || liveAt ]
  in counterexample ("bad tombstones: " ++ show bad) (null bad)

prop_liveness :: [Ev] -> Property
prop_liveness evs =
  let s = run hudKillStep (closeOut evs)
      owed = [ k | (k, tk) <- Map.toList (sLastKill s), Set.member k known
                 , not (Set.member k (sRedeliv s)), not (Set.member k (sLive s))
                 , null [ () | (k', t, _, _) <- sTombs s, k' == k, t >= tk ] ]
  in counterexample ("killed, never re-delivered, not tombstoned: " ++ show owed) (null owed)

prop_once :: [Ev] -> Property
prop_once evs =
  let s = run hudKillStep (closeOut evs)
      over = [ k | k <- [0 .. 5]
                 , length [ () | (k', _, _, _) <- sTombs s, k' == k ] > Map.findWithDefault 0 k (sKills s) ]
  in counterexample ("tombstoned more often than killed: " ++ show over) (null over)

-- | WEAR (Envy [d02f00]): a persisted tombstone never hides a HUD the user wears again — after every tick, no root
-- that is live (re-sent / re-attached) is tombstoned; and GHOST: every known root whose last event is a kill ends
-- tombstoned (grace-inject blocked).
prop_wear :: TombRule -> [Ev] -> Property
prop_wear tombRule evs =
  let s = runWith hudKillStep tombRule (closeOut evs)
  in counterexample ("worn but tombstoned: " ++ show (take 5 (sWearBad s))) (null (sWearBad s))

prop_ghost :: [Ev] -> Property
prop_ghost evs =
  let s = run hudKillStep (closeOut evs)
      open = [ k | (k, _) <- Map.toList (sLastKill s), Set.member k known
                 , not (Set.member k (sRedeliv s)), not (Set.member k (sLive s))
                 , not (Map.findWithDefault False k (sTomb s)) ]
  in counterexample ("detached but not tombstoned: " ++ show open) (null open)

check :: Testable p => String -> p -> IO Bool
check name p = do
  putStrLn ("== " ++ name)
  r <- quickCheckWithResult stdArgs { maxSuccess = 3000, maxSize = 60 } p
  pure (isSuccess r)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  okS <- check "SAFETY (hudKillStep)" (prop_safety hudKillStep)
  okL <- check "LIVENESS (hudKillStep)" prop_liveness
  okO <- check "ONCE (hudKillStep)" prop_once
  okW <- check "WEAR (hudTombstoneNext: a worn HUD is never left tombstoned)" (prop_wear hudTombstoneNext)
  okG <- check "GHOST (a detached root ends tombstoned)" prop_ghost
  ctl <- check "NEGATIVE CONTROL: naive kill-means-detach must FAIL safety" (prop_safety naiveRule)
  ctlW <- check "NEGATIVE CONTROL: a never-clearing tombstone must FAIL wear" (prop_wear neverClear)
  let caught = not ctl && not ctlW
  putStrLn ("RESULT safety=" ++ show okS ++ " liveness=" ++ show okL ++ " once=" ++ show okO
            ++ " wear=" ++ show okW ++ " ghost=" ++ show okG ++ " controlCaught=" ++ show caught)
  if okS && okL && okO && okW && okG && caught then exitSuccess else exitFailure
