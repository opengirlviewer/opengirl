-- | QCReplay - run one QuickCheck property and, on any non-success, print a replay line (Envy 10-02, nightly QC on BoxName).
--
-- A Failure carries the exact seed and size of the failing case:
--
-- > quickCheckWith stdArgs { replay = Just (read "<seed>", <size>) } prop
--
-- replays it. GaveUp (and NoExpectedFailure) carry no seed, so every run uses an explicit seed - 'newQCGen', the same
-- distribution stdArgs' own seed has - and that run seed is printed (replay the whole run from size 0).
--
-- Test code only: the *.Properties modules and test/Main.hs import it; app/ and the viewer modules never do.
module QCReplay (qcReplay, qcReplayWith) where

import Test.QuickCheck
import Test.QuickCheck.Random (newQCGen)

-- | 'qcReplayWith' at 'stdArgs' (what 'quickCheckResult' runs with).
qcReplay :: Testable prop => String -> prop -> IO Bool
qcReplay = qcReplayWith stdArgs

-- | Run @prop@ with @args@ and an explicit seed; True on Success, otherwise print one @QC-REPLAY@ line and return False.
qcReplayWith :: Testable prop => Args -> String -> prop -> IO Bool
qcReplayWith args name prop = do
  gen <- newQCGen
  result <- quickCheckWithResult args { replay = Just (gen, 0) } prop
  case result of
    Success {} -> pure True
    Failure { usedSeed = s, usedSize = z } -> do
      putStrLn $ "QC-REPLAY " ++ name ++ " seed=" ++ show (show s) ++ " size=" ++ show z
      pure False
    _ -> do
      putStrLn $ "QC-REPLAY " ++ name ++ " runSeed=" ++ show (show gen) ++ " size=0"
      pure False
