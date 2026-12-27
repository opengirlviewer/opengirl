-- terse-settle-selftest (lane-LIGHT 2026-12-22, [TERSE-SETTLE]). No viewer needed.
--
-- Model: a move is received in frame n and written to the store d frames later (d > 0 = the scene-buffer consumer
-- was behind; replay: always 0). An object's pose is the number of the frame its last move was written in. Frame n
-- draws from a map that holds the store as of `stamp` (the scene bundle, normally n - 1; the live map when there is
-- no bundle). A poke copies that map's pose into the scene graph; nothing else writes it (= cache-hit frames).
-- POS (the REAL Viewer.Frame.TerseSettle, moves listed when they are written):
--   P1 after every frame no object in the scene graph is older than in the map the lights read that frame
--   P2 once moves stop and the bundle catches up, every object holds its last pose and nothing is waiting
--   P3 a poke only names objects that moved, and with a one-frame-old bundle a constant mover is poked every frame
--   P4 a bundle stuck for 500 frames keeps at most tersePendingMax batches, and nothing is forgotten
--   P4b a bundle 100 frames behind: moves are still poked while it lags, and every last pose is right at the end
--   P5 writeThenNoteMoved: not listed while the write runs, listed after it, not listed when the write throws
-- NEG1 the old rule (poke on the arrival frame) must break P1 on a one-step move with a one-frame-old bundle.
-- NEG2 the old listing (at receive time) must break P1 when the store write comes one frame later.
-- MOCK `terse-settle-selftest --mock` runs the suite with the old rule: RESULT FAIL, exit 1.
-- Not covered: linkset children, retained-frame exclusions, teleports, the wiring in app/OpenGirl.hs.
module Main (main) where

import Control.Exception (SomeException, throwIO, try)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.List as L
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
import Viewer.Frame.TerseSettle (TersePending, emptyTersePending, tersePendingMax, terseSettleStep, writeThenNoteMoved)

type Rule = Int -> Maybe Int -> IntSet.IntSet -> TersePending -> (IntSet.IntSet, TersePending)

-- | When a move is listed as moved.
data Listing = WhenWritten | WhenReceived deriving Eq

-- | One frame: the moves received (lid, frames until the store write), and how old the bundle is (Nothing = none).
data Fr = Fr [(Int, Int)] (Maybe Int) deriving Show

newtype Run = Run [Fr] deriving Show

instance Arbitrary Run where
  arbitrary = Run <$> listOf (Fr <$> frequency [(3, pure []), (2, listOf ((,) <$> choose (1, 6) <*> frequency [(4, pure 0), (1, choose (1, 3))]))]
                                 <*> frequency [(8, pure (Just 1)), (2, Just <$> choose (0, 4)), (1, pure Nothing)])
  shrink (Run fs) = [ Run (take i fs ++ drop (i + 1) fs) | i <- [0 .. length fs - 1] ]

-- | The store as of frame s: every object written by then, with the frame of its last write.
storeAt :: [(Int, Fr)] -> Int -> IntMap.IntMap Int
storeAt fs s = IntMap.fromListWith max [ (l, n + d) | (n, Fr ls _) <- fs, (l, d) <- ls, n + d <= s ]

listedAt :: Listing -> [(Int, Fr)] -> Int -> IntSet.IntSet
listedAt how fs n = IntSet.fromList
  [ l | (m, Fr ls _) <- fs, (l, d) <- ls, n == (if how == WhenWritten then m + d else m) ]

data St = St { sScene :: !(IntMap.IntMap Int), sPend :: !TersePending, sOk :: !Bool, sPokes :: ![IntSet.IntSet], sMost :: !Int }

runModel :: Listing -> Rule -> [Fr] -> St
runModel how rule fr = L.foldl' step (St IntMap.empty emptyTersePending True [] 0) fs
  where
    fs = zip [1 ..] fr
    step st (n, Fr _ age) =
      let mStamp       = fmap (\a -> max 0 (n - a)) age
          world        = storeAt fs (maybe n id mStamp)
          (due, pend') = rule n mStamp (listedAt how fs n) (sPend st)
          scene'       = IntSet.foldl' (\m l -> maybe m (\p -> IntMap.insert l p m) (IntMap.lookup l world)) (sScene st) due
          fresh        = and [ IntMap.findWithDefault 0 l scene' >= p | (l, p) <- IntMap.toList world ]
      in St scene' pend' (sOk st && fresh) (due : sPokes st) (max (sMost st) (length pend'))

calm :: Int -> [Fr]
calm k = replicate k (Fr [] (Just 1))

p1, p2, p3 :: Rule -> Run -> Property
p1 rule (Run fr) = property (sOk (runModel WhenWritten rule fr))
p2 rule (Run fr) =
  let quiet = fr ++ calm 5
      st    = runModel WhenWritten rule quiet
  in sScene st === storeAt (zip [1 ..] quiet) (length quiet) .&&. null (sPend st)
p3 rule (Run fr) =
  let moved  = IntSet.fromList [ l | Fr ls _ <- fr, (l, _) <- ls ]
      always = runModel WhenWritten rule (replicate 12 (Fr [(7, 0)] (Just 1)))
  in all (`IntSet.isSubsetOf` moved) (sPokes (runModel WhenWritten rule fr))
     .&&. length (filter (IntSet.member 7) (sPokes always)) === 11

-- 500 frames of moves while every frame is still driven by the bundle of frame 0.
p4 :: Rule -> Property
p4 rule =
  let stuck = [ Fr [(1 + n `mod` 9, 0)] (Just n) | n <- [1 .. 500] ]
      st    = runModel WhenWritten rule (stuck ++ calm 3)
  in sMost st <= tersePendingMax .&&. IntMap.size (sScene st) === 9 .&&. null (sPend st) .&&. sOk st

-- The bundle is always 100 frames old. Until frame 300 object 7 moves every frame, and object 1000 + n moves once, in
-- frame n: poked one frame too early it would keep its old pose for good. (With the cap a pose may be up to 36
-- frames late here, so P1 is not asked.) Object 7 is poked in 128 of the 200 frames 101-300 (gaps 164-199, 263-298);
-- merging ALL waiting batches instead of the two newest gives 0.
p4b :: Rule -> Property
p4b rule =
  let lag   = [ Fr [(l, 0) | n <= 300, l <- [7, 1000 + n]] (Just 100) | n <- [1 .. 600 :: Int] ]
      st    = runModel WhenWritten rule lag
      whileLagging = take 200 (drop 100 (reverse (sPokes st)))
  in sMost st <= tersePendingMax .&&. length (filter (IntSet.member 7) whileLagging) >= 120
     .&&. sScene st === storeAt (zip [1 ..] lag) 600

p5 :: IO Bool
p5 = do
  ref    <- newIORef (IntSet.fromList [3])
  during <- newIORef True
  writeThenNoteMoved ref 8 (readIORef ref >>= writeIORef during . IntSet.member 8)
  dur    <- readIORef during
  after  <- readIORef ref
  r      <- try (writeThenNoteMoved ref 9 (throwIO (userError "store write failed"))) :: IO (Either SomeException ())
  final  <- readIORef ref
  pure (not dur && after == IntSet.fromList [3, 8] && either (const True) (const False) r && final == after)

say :: String -> Bool -> IO Bool
say name ok = putStrLn ("[TERSE-SETTLE-SELFTEST] " ++ name ++ (if ok then " ok" else " FAILED")) >> pure ok

check :: String -> Property -> IO Bool
check name p = quickCheckWithResult stdArgs { maxSuccess = 2000, chatty = False } p >>= say name . isSuccess

main :: IO ()
main = do
  mock <- elem "--mock" <$> getArgs
  let rule  = terseSettleStep (not mock)
      old   = terseSettleStep False
      new   = terseSettleStep True
      step0 = Fr [(1, 0)] (Just 1) : calm 5   -- one move, written at once
      step1 = Fr [(1, 1)] (Just 1) : calm 5   -- one move, written a frame late
      neg1  = not (sOk (runModel WhenWritten old step0)) && sOk (runModel WhenWritten new step0)
      neg2  = not (sOk (runModel WhenReceived new step1)) && sOk (runModel WhenWritten new step1)
  oks <- sequence [ check "P1 never older than the lights' map" (property (p1 rule))
                  , check "P2 last pose reached, nothing waiting" (property (p2 rule))
                  , check "P3 only movers, constant mover every frame" (property (p3 rule))
                  , check "P4 stuck bundle: bounded, nothing forgotten" (once (p4 rule))
                  , check "P4b bundle far behind: still poked, last poses right" (once (p4b rule))
                  , p5 >>= say "P5 listed only after the store write"
                  , say "NEG1 old rule leaves a one-step move stale (fired)" neg1
                  , say "NEG2 listing at receive time leaves it stale (fired)" neg2 ]
  if and oks
    then putStrLn "[TERSE-SETTLE-SELFTEST] RESULT PASS" >> exitSuccess
    else putStrLn "[TERSE-SETTLE-SELFTEST] RESULT FAIL" >> exitFailure
