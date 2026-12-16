-- | replay-counts-selftest — QuickCheck of the [TRAJECTORY] replay cursor counts ('Viewer.ReplayCounts'; laneBox
-- 2026-10-30, MEASUREMENT FIX, Envy ruling on page A175C829).
--
-- MODEL. A random record stream (udp / eqg / resp / other, as 'RecKind') and a random schedule of cursor moves the way
-- 'Viewer.NetworkReplay' makes them: forward advances (including zero-length ones and ones past the end, which clamp),
-- and rewinds (reset to zero, then advance), as 'resetReplayToFrame' does.
--
-- PROPERTY. After every move the running totals ('advanceCounts' from the previous totals) equal the old per-frame
-- definition ('prefixCounts': three filters over the consumed prefix) at the same cursor.
--
-- NEGATIVE CONTROL. The same schedule with ONE udp increment dropped (the viewer's OPENGIRL_REPLAY_COUNTS_NEGCTL) MUST
-- fail. Exit 0 only when the property passes and the control fails.
module Main (main) where

import qualified OpenGirl.Env
import qualified Data.Vector as V
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import Viewer.ReplayCounts

genKind :: Gen RecKind
genKind = frequency [(6, pure KUdp), (1, pure KEqg), (2, pure KResp), (3, pure KOther)]

genKinds :: Gen [RecKind]
genKinds = sized $ \n -> choose (0, 4 * n + 4) >>= \k -> vectorOf k genKind

data Move = Adv Int | Rewind Int
  deriving Show

genMove :: Gen Move
genMove = frequency [(8, Adv <$> choose (0, 40)), (1, Rewind <$> choose (0, 60))]

-- | Apply the moves; return (running, reference) after each one. The cursor is the running totals' own pos, exactly as
-- the viewer reads it. @sabotage@ drops one udp increment on the first advance that walks a udp record.
runMoves :: Bool -> [RecKind] -> [Move] -> [(PosCounts, PosCounts)]
runMoves sabotage ks = go zeroCounts False
  where
    recs = V.fromList ks
    ref c@(PosCounts p _ _ _) = (c, prefixCounts id recs p)
    go _ _ [] = []
    go c fired (m : ms) =
      let target = case m of
            Adv d    -> let PosCounts p _ _ _ = c in p + d
            Rewind t -> t
          base = case m of
            Rewind _ -> zeroCounts
            Adv _    -> c
          c1@(PosCounts p1 u1 e1 r1) = advanceCounts id recs base target
          PosCounts _ u0 _ _ = base
          drop1 = sabotage && not fired && u1 > u0
          c2 = if drop1 then PosCounts p1 (u1 - 1) e1 r1 else c1
      in ref c2 : go c2 (fired || drop1) ms

prop_running :: Bool -> [RecKind] -> [Move] -> Property
prop_running sabotage ks ms =
  let rs = runMoves sabotage ks ms
  in counterexample (show [ (r, x) | (r, x) <- rs, r /= x ]) (all (uncurry (==)) rs)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  r1 <- quickCheckWithResult stdArgs { maxSuccess = 2000 } $
          forAll genKinds $ \ks ->
          forAll (listOf genMove) $ \ms ->
          prop_running False ks ms
  -- The control needs a schedule that walks at least one udp record, or there is nothing to drop.
  r2 <- quickCheckWithResult stdArgs { maxSuccess = 2000 } $
          forAll ((KUdp :) <$> genKinds) $ \ks ->
          forAll ((Adv 1 :) <$> listOf genMove) $ \ms ->
          prop_running True ks ms
  let ok = isSuccess r1
      negFired = not (isSuccess r2)
  putStrLn $ "[REPLAY-COUNTS-SELFTEST] property=" ++ (if ok then "PASS" else "FAIL")
          ++ " negctl=" ++ (if negFired then "FIRED" else "BLIND")
  if ok && negFired then exitSuccess else exitFailure
