-- | admit-select-selftest — QuickCheck of the off-frustum avatar admission band decision
-- ('Viewer.Frame.AvatarAdmitSelect'; [P1 ADMIT-RESTORE] lane-PUMP 2026-10-20, Envy ruling on A2 memo 881A5423).
--
-- PROPERTIES (must pass).
--   legacy    restore OFF = the pre-P1 selection, byte for byte, in every band (AvatarResidency.hs @ db190b0a6 :412-419).
--   unchanged restore ON changes nothing in FILL or RELEASE.
--   hold      restore ON in HOLD: every root admitted last pass and still ranked stays; everything selected is ranked and
--             was admitted last pass or is owed; the restored count is exactly min(room, eligible) with
--             room = max 0 (nRes - kept); the restored roots are the best-ranked eligible ones.
--   owed      updateOwed = incomplete ∩ (owed ∪ selected).
--   latch     THE A2 TIMELINE: a fill admits n roots; a drop pass (the RELEASE valve, or an N_res cut in FILL) loses some;
--             then HOLD with room for all of them. After the first HOLD pass every incomplete root is selected again.
--
-- NEGATIVE CONTROL (must FAIL). 'latch' with restore OFF: HOLD adds nothing, so the dropped roots stay out (the latch
-- measured on BoxName: 7 avatars, 52 meshes, f128 to EOF). Exit 0 only when every property passes and the control fails.
module Main (main) where

import qualified OpenGirl.Env
import qualified Data.Set as Set
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import Viewer.Frame.AvatarAdmitSelect

instance Arbitrary AdmitBand where
  arbitrary = elements [BandFill, BandHold, BandRelease]

-- | One pass's inputs: hyst, band, nRes, ranked (unique, best first), prev, owed.
data Pass = Pass Int AdmitBand Int [Int] (Set.Set Int) (Set.Set Int)
  deriving Show

genSet :: Gen (Set.Set Int)
genSet = Set.fromList <$> listOf (choose (0, 29))

instance Arbitrary Pass where
  arbitrary = do
    hyst <- choose (0, 6)
    band <- arbitrary
    nRes <- choose (0, 20)
    ranked <- (Set.toList . Set.fromList) <$> listOf (choose (0, 29)) >>= shuffle
    Pass hyst band nRes ranked <$> genSet <*> genSet

legacy :: Int -> AdmitBand -> Int -> [Int] -> Set.Set Int -> Set.Set Int
legacy _ BandRelease _ _ _ = Set.empty
legacy _ BandHold _ ranked prev = Set.fromList [ r | r <- ranked, Set.member r prev ]
legacy hyst BandFill nRes ranked prev =
  Set.fromList [ r | (i, r) <- zip [0 :: Int ..] ranked, i < nRes || (i < nRes + hyst && Set.member r prev) ]

propLegacy :: Pass -> Bool
propLegacy (Pass hyst band nRes ranked prev owed) =
  selectAdmits False hyst band nRes ranked prev owed == (legacy hyst band nRes ranked prev, 0)

propUnchanged :: Pass -> Property
propUnchanged (Pass hyst band nRes ranked prev owed) =
  band /= BandHold ==> selectAdmits True hyst band nRes ranked prev owed == selectAdmits False hyst band nRes ranked prev owed

propHold :: Pass -> Bool
propHold (Pass hyst _ nRes ranked prev owed) =
  let (s, k) = selectAdmits True hyst BandHold nRes ranked prev owed
      rs = Set.fromList ranked
      kept = Set.intersection prev rs
      room = max 0 (nRes - Set.size kept)
      eligible = [ r | r <- ranked, not (Set.member r prev), Set.member r owed ]
      restored = Set.difference s kept
  in Set.isSubsetOf kept s
     && Set.isSubsetOf s (Set.intersection rs (Set.union prev owed))
     && k == Set.size restored
     && k == min room (length eligible)
     && restored == Set.fromList (take k eligible)

propOwed :: Set.Set Int -> Set.Set Int -> Set.Set Int -> Bool
propOwed inc owed sel =
  let o = updateOwed inc owed sel
  in o == Set.intersection inc (Set.union owed sel) && Set.isSubsetOf o inc

-- | The A2 timeline. n roots ranked 0..n-1, all incomplete for the whole timeline.
data Timeline = Timeline Int Int (Maybe Int) Int Int
  deriving Show   -- n, hyst, drop (Nothing = RELEASE valve, Just c = FILL with nRes c), hold nRes, hold passes

instance Arbitrary Timeline where
  arbitrary = do
    n <- choose (1, 15)
    hyst <- choose (0, 4)
    dropKind <- oneof [pure Nothing, Just <$> choose (0, max 0 (n - hyst - 1))]
    h <- choose (n, n + 10)
    passes <- choose (1, 3)
    pure (Timeline n hyst dropKind h passes)

propLatch :: Bool -> Timeline -> Bool
propLatch restore (Timeline n hyst dropKind h passes) =
  let ranked = [0 .. n - 1]
      allR = Set.fromList ranked
      (s1, _) = selectAdmits restore hyst BandFill n ranked Set.empty Set.empty
      o1 = updateOwed allR Set.empty s1
      (s2, _) = case dropKind of
                  Nothing -> selectAdmits restore hyst BandRelease h ranked s1 o1
                  Just c  -> selectAdmits restore hyst BandFill c ranked s1 o1
      o2 = updateOwed allR o1 s2
      step (s, o) = let (s', _) = selectAdmits restore hyst BandHold h ranked s o in (s', updateOwed allR o s')
      afterHolds = take passes (drop 1 (iterate step (s2, o2)))   -- the state after HOLD pass 1 .. passes
  in s1 == allR && all ((== allR) . fst) afterHolds

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  let args = stdArgs { maxSuccess = 3000, chatty = True }
  putStrLn "== legacy: restore OFF = pre-P1 selection (must pass)"
  r1 <- quickCheckWithResult args propLegacy
  putStrLn "== unchanged: restore ON leaves FILL / RELEASE alone (must pass)"
  r2 <- quickCheckWithResult args propUnchanged
  putStrLn "== hold: keep prev, restore owed best-first within N_res (must pass)"
  r3 <- quickCheckWithResult args propHold
  putStrLn "== owed bookkeeping (must pass)"
  r4 <- quickCheckWithResult args propOwed
  putStrLn "== latch timeline, restore ON (must pass)"
  r5 <- quickCheckWithResult args (propLatch True)
  putStrLn "== latch timeline, restore OFF negative control (must FAIL)"
  r6 <- quickCheckWithResult args (propLatch False)
  let ok = all isSuccess [r1, r2, r3, r4, r5] && not (isSuccess r6)
  putStrLn $ "[ADMIT-SELECT-SELFTEST] legacy=" ++ verdict r1 ++ " unchanged=" ++ verdict r2 ++ " hold=" ++ verdict r3
          ++ " owed=" ++ verdict r4 ++ " latch=" ++ verdict r5 ++ " latchNegctl=" ++ caught r6
          ++ " => " ++ (if ok then "PASS" else "FAIL")
  if ok then exitSuccess else exitFailure
  where
    verdict r = if isSuccess r then "PASS" else "FAIL"
    caught r = if isSuccess r then "SILENT" else "FIRED"
