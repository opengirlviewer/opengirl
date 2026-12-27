{-# LANGUAGE ScopedTypeVariables #-}
-- | refit-demote-selftest -- [REFIT-DEMOTE] queue core (lane-HP 2026-11-06, Envy alpha MUST; Envy [e4954b] GO).
--
-- Drives the real Viewer.RefitDemoteQueue (the code refitWorker and runTextureRefitPass call). Every case has a NEG:
-- the same check run on a deliberately wrong arrangement, which MUST fail, so no check passes vacuously.
--   G1  demotes pop before shared (sharpen / self-bake) jobs; with pending uploads high only a demote pops.
--       NEG: a demote appended to the shared FIFO (no lane) pops behind the sharpen jobs.
--   G2  demoteSelect never lets queued + started exceed the cap, and skips keys already in flight.
--       NEG: enqueue without the cap -> in flight > cap.
--   G3  gateGrowth holds sharpen + self-bake while a demote is queued or started, and releases at 0.
--       NEG: ungated -> a sharpen job goes out while a demote is in flight.
--   G4  demoteTakeStale returns QUEUED jobs only, only past the threshold, and drops (counts) a queued job whose key
--       is also started. NEG a: threshold 0 takes a young job. NEG b: a take that ignores started keys returns one.
--   FIX 1  the in-flight count is 0 after every exit path: pop + finish, TP clear, G4 take-back, and a job that
--       throws (finish in 'finally', as refitWorker does). NEG: skip one finish -> count 1.
--   HIST  histPct / histMax on 1..100.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent.STM
import Control.Exception (SomeException, ErrorCall(..), throwIO, try, finally, mask)
import Control.Monad (forM_, replicateM, when)
import Data.IORef
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode(..), hSetBuffering, stdout)
import Viewer.RefitDemoteQueue

type Q = DemoteQ Int String

ent :: Int -> Int -> DemoteEntry Int String
ent k tMs = DemoteEntry k ("d" ++ show k) (fromIntegral tMs * 1000000) 0

ms :: Int -> Word64
ms x = fromIntegral x * 1000000

fresh :: IO (Q, TVar [String])
fresh = (,) <$> newDemoteQIO <*> newTVarIO []

inFl :: Q -> IO Int
inFl q = atomically (demoteInFlight q)

popTag :: Q -> TVar [String] -> Bool -> IO String
popTag q sh ph = do
  r <- atomically (popRefitJob q sh ph)
  pure $ case r of
    Nothing        -> "-"
    Just (Left e)  -> deJob e
    Just (Right s) -> s

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  results <- newIORef ([] :: [(String, Bool)])
  let check name ok detail = do
        putStrLn ("[REFIT-DEMOTE-SELFTEST] " ++ (if ok then "PASS " else "FAIL ") ++ name ++ " :: " ++ detail)
        modifyIORef' results ((name, ok) :)
      -- a NEG passes when its check FAILS on the wrong arrangement
      neg name checkHolds detail = check ("NEG " ++ name) (not checkHolds) ("check fired: " ++ detail)

  -- G1 ------------------------------------------------------------------------------------------------------------
  do (q, sh) <- fresh
     atomically $ writeTVar sh ["s1", "s2"]
     atomically $ demoteEnqueue q [ent 1 0, ent 2 0]
     order <- replicateM 4 (popTag q sh False)
     check "G1 demote lane pops first" (order == ["d1", "d2", "s1", "s2"]) (show order)
     forM_ [1, 2] $ \k -> atomically (demoteFinish q k)
  do (q, sh) <- fresh
     atomically $ writeTVar sh ["s1"]
     atomically $ demoteEnqueue q [ent 7 0]
     a <- popTag q sh True
     b <- popTag q sh True
     left <- readTVarIO sh
     check "G1 pending-high: demote pops, shared waits" (a == "d7" && b == "-" && left == ["s1"]) (show (a, b, left))
  do (q, sh) <- fresh
     -- the wrong arrangement: the demote rides the shared FIFO behind two sharpen jobs
     atomically $ writeTVar sh ["s1", "s2", "d1"]
     first <- popTag q sh False
     neg "G1 (no lane: demote behind sharpen)" (first == "d1") ("first pop = " ++ first)

  -- G2 ------------------------------------------------------------------------------------------------------------
  do (q, sh) <- fresh
     let cap = 4
         cands = [1 .. 6] :: [Int]
         enq ks = atomically (demoteEnqueue q [ent k 0 | k <- ks])
     n0 <- inFl q
     let a1 = demoteSelect cap n0 Set.empty id cands
     enq a1
     n1 <- inFl q
     let a2 = demoteSelect cap n1 (Set.fromList a1) id cands
     _ <- popTag q sh False                       -- one started: still counted
     n2 <- inFl q
     atomically (demoteFinish q 1)
     n3 <- inFl q
     let a3 = demoteSelect cap n3 (Set.fromList [2, 3, 4]) id cands
     check "G2 cap holds (admit 4, then 0, then 1 after a finish; in-flight keys skipped)"
       (a1 == [1, 2, 3, 4] && n1 == 4 && null a2 && n2 == 4 && n3 == 3 && a3 == [1])
       (show (a1, n1, a2, n2, n3, a3))
  do (q, _) <- fresh
     atomically (demoteEnqueue q [ent k 0 | k <- [1 .. 6 :: Int]])   -- the wrong arrangement: no cap
     n <- inFl q
     neg "G2 (no cap)" (n <= 4) ("in flight " ++ show n ++ " > cap 4")

  -- G3 ------------------------------------------------------------------------------------------------------------
  do (q, sh) <- fresh
     let shp = ["s1", "s2"] :: [String]
         sb  = ["b1"] :: [String]
     atomically (demoteEnqueue q [ent 1 0])
     nQ <- inFl q
     let (s1, b1, h1) = gateGrowth nQ shp sb
     _ <- popTag q sh False
     nS <- inFl q
     let (s2, b2, h2) = gateGrowth nS shp sb
     atomically (demoteFinish q 1)
     n0 <- inFl q
     let (s3, b3, h3) = gateGrowth n0 shp sb
     check "G3 hold while queued, while started; release at 0"
       (null s1 && null b1 && h1 && null s2 && null b2 && h2 && s3 == shp && b3 == sb && not h3)
       (show ((s1, b1, h1), (s2, b2, h2), (s3, b3, h3)))
  do (q, _) <- fresh
     atomically (demoteEnqueue q [ent 1 0])
     n <- inFl q
     let noGate _ s b = (s, b, False)                 -- the wrong arrangement: ungated
         (sentWhileInFlight, _, _) = noGate n ["s1" :: String] ["b1" :: String]
     neg "G3 (ungated)" (null sentWhileInFlight) ("sharpen sent with " ++ show n ++ " demote in flight")

  -- G4 ------------------------------------------------------------------------------------------------------------
  do (q, sh) <- fresh
     let thr = ms 500
     atomically (demoteEnqueue q [ent 1 0, ent 2 100])
     _ <- popTag q sh False                           -- d1 started
     (t400, d400) <- atomically (demoteTakeStale q (ms 400) thr)
     (t700, d700) <- atomically (demoteTakeStale q (ms 700) thr)
     n <- inFl q
     st <- readTVarIO (dqStarted q)
     check "G4 queued-only, past threshold only, started untouched"
       (null t400 && d400 == 0 && map deKey t700 == [2] && d700 == 0 && n == 1 && Map.keys st == [1])
       (show (map deKey t400, map deKey t700, d700, n, Map.keys st))
     atomically (demoteFinish q 1)
  do (q, sh) <- fresh
     atomically (demoteEnqueue q [ent 5 0, ent 5 0])  -- the same key queued twice
     _ <- popTag q sh False                           -- one copy started
     (t, d) <- atomically (demoteTakeStale q (ms 1000) (ms 500))
     check "G4 a queued copy of a STARTED key is dropped, not redone" (null t && d == 1) (show (map deKey t, d))
     atomically (demoteFinish q 5)
  do (q, _) <- fresh
     atomically (demoteEnqueue q [ent 1 0])
     (t, _) <- atomically (demoteTakeStale q (ms 100) 0)   -- the wrong arrangement: no age gate
     neg "G4a (threshold 0)" (null t) ("a 100 ms job was taken: " ++ show (map deKey t))
  do (q, sh) <- fresh
     atomically (demoteEnqueue q [ent 5 0, ent 5 0])
     _ <- popTag q sh False
     -- the wrong arrangement: take every queued entry without consulting the started set
     taken <- atomically $ do { es <- readTVar (dqQueue q); writeTVar (dqQueue q) []; pure es }
     st <- readTVarIO (dqStarted q)
     neg "G4b (ignores started keys)" (not (any (\e -> Map.member (deKey e) st) taken))
       ("returned a started key: " ++ show (map deKey taken))

  -- FIX 1 ---------------------------------------------------------------------------------------------------------
  do (q, _) <- fresh
     atomically (demoteEnqueue q [ent k 0 | k <- [1 .. 3]])
     _ <- atomically (demoteClearQueued q)
     n <- inFl q
     check "FIX1 enqueue -> TP clear -> 0" (n == 0) ("in flight " ++ show n)
  do (q, sh) <- fresh
     atomically (demoteEnqueue q [ent k 0 | k <- [1 .. 3]])
     _ <- popTag q sh False
     _ <- popTag q sh False
     dropped <- atomically (demoteClearQueued q)
     nMid <- inFl q
     forM_ [1, 2] $ \k -> atomically (demoteFinish q k)
     n <- inFl q
     check "FIX1 2 started + 1 queued -> clear -> finish both -> 0" (dropped == 1 && nMid == 2 && n == 0)
       (show (dropped, nMid, n))
  do (q, _) <- fresh
     atomically (demoteEnqueue q [ent 1 0, ent 2 0])
     (t, _) <- atomically (demoteTakeStale q (ms 1000) (ms 500))
     n <- inFl q
     check "FIX1 G4 take-back -> 0" (length t == 2 && n == 0) (show (length t, n))
  do (q, sh) <- fresh
     atomically (demoteEnqueue q [ent 9 0])
     -- refitWorker's shape: masked pop, the job under restore, the finish in 'finally'; the job throws
     r :: Either SomeException () <- try $ mask $ \restore -> do
       mj <- atomically (popRefitJob q sh False)
       case mj of
         Just (Left e) -> restore (throwIO (ErrorCall "decode blew up"))
                            `finally` atomically (demoteFinish q (deKey e))
         _ -> pure ()
     n <- inFl q
     check "FIX1 a throwing job still finishes -> 0" (isLeft r && n == 0) ("threw=" ++ show (isLeft r) ++ " in flight " ++ show n)
  do (q, sh) <- fresh
     atomically (demoteEnqueue q [ent 1 0, ent 2 0])
     _ <- popTag q sh False
     _ <- popTag q sh False
     atomically (demoteFinish q 1)          -- the wrong arrangement: job 2's finish is skipped
     n <- inFl q
     neg "FIX1 (one finish skipped)" (n == 0) ("in flight " ++ show n)

  -- OWN -----------------------------------------------------------------------------------------------------------
  -- [SELFTEX-ANYCARD] every combination of the six switches, with 0 to 20 requests under way.
  do let bools = [False, True]
         cases = [ (sw, rc, ac, tr, nv, room, n)
                 | sw <- bools, rc <- bools, ac <- bools, tr <- bools, nv <- bools, room <- bools, n <- [0 .. 20 :: Int] ]
         run f (sw, rc, ac, tr, nv, room, n) = f sw rc ac tr nv room n
         -- the rule before this change, written out: f2On, the batch guard, no limit per pass
         old sw rc _ tr nv room _ = SelfSide (sw && room && rc && nv) (sw && (nv || not tr)) maxBound
         -- a rule that forgets the room
         noRoom sw rc ac tr nv _ n = selfSide sw rc ac tr nv True n
         isNv (_, _, _, _, nv, _, _) = nv
         isOther (_, _, ac, _, nv, _, _) = ac && not nv
         isOff (_, _, ac, _, nv, _, _) = not ac && not nv
         roomOf (_, _, _, _, _, r, _) = r
         underWay (_, _, _, _, _, _, n) = n
         allOf p q = all q (filter p cases)
         fullCard f c = roomOf c || (let r = run f c in not (ssAsk r) && not (ssWorn r))
         asksOwn f c@(sw, rc, _, _, _, room, _) = not (sw && rc && room) || (let r = run f c in ssAsk r && ssWorn r)
         capHolds c = let r = run selfSide c
                          sent = length (selfCut r (replicate 60 'x'))
                      in sent + underWay c <= max selfAnyCardCap (underWay c)
     check "OWN NVIDIA: the old rule in every case" (allOf isNv (\c -> run selfSide c == run old c)) (show (length (filter isNv cases)) ++ " cases")
     check "OWN switch off: the old rule on every card" (allOf isOff (\c -> run selfSide c == run old c)) (show (length (filter isOff cases)) ++ " cases")
     check "OWN NVIDIA: the whole batch goes out" (allOf isNv (\c -> length (selfCut (run selfSide c) (replicate 60 'x')) == 60)) "60 of 60"
     check "OWN other card with room: bakes + worn are asked" (allOf isOther (asksOwn selfSide)) (show (length (filter isOther cases)) ++ " cases")
     neg "OWN other card with room (the old rule)" (allOf isOther (asksOwn old)) "the old rule asks nothing there"
     check "OWN other card over the line: nothing is asked" (allOf isOther (fullCard selfSide)) "no case asks"
     neg "OWN other card over the line (room forgotten)" (allOf isOther (fullCard noRoom)) "asks on a full card"
     check "OWN other card: never more than the cap under way" (allOf isOther capHolds) ("cap " ++ show selfAnyCardCap)
  -- One texture that can never be sharpened, 60 frames a second for an hour: a try sets the wait for the next one.
  do let hour = 216000 :: Int
         tries hold = go 0 (1 :: Int) where go t n | t >= hour = n - 1
                                                   | otherwise = go (t + max 1 (hold n)) (n + 1)
         grown = tries (selfFailHold 240)
         flat  = tries (const 240)
     check "OWN failures: the wait doubles, then stays" (map (selfFailHold 240) [1 .. 10] == [240, 480, 960, 1920, 3840, 7680, 15360, 30720, 30720, 30720]) (show (map (selfFailHold 240) [1 .. 10]))
     check "OWN failures: at most 15 tries in an hour" (grown <= 15 && grown >= 2) (show grown)
     neg "OWN failures (the flat wait)" (flat <= 15) (show flat ++ " tries")
     check "OWN failures: cooldown 0 stays 0" (all ((== 0) . selfFailHold 0) [1 .. 10]) "0"
  -- The engine's answers one after the other: (failures in a row, wait in frames) after the last one. 2 = "not now".
  do let after = foldl (\(n, _) rc -> let a = selfAnswer rc; n' = selfFails a n in (n', selfWait 240 a n')) (0 :: Int, 0 :: Int)
         -- the rule before: everything but 1 is a failure
         old   = foldl (\(n, _) rc -> let n' = if rc == 1 then 0 else n + 1 in (n', selfFailHold 240 n')) (0 :: Int, 0 :: Int)
         full  = replicate 10 2
     check "OWN not now, ten in a row: no failure, the wait stays just over the engine's 900 frames" (after full == (0, 960)) (show (after full))
     neg "OWN not now (counted as a failure)" (old full == (0, 960)) (show (old full))
     check "OWN not now between failures: the count stays" (after [0, 0, 2, 2] == (2, 960) && after [0, 0, 2, 2, 0] == (3, 960)) (show (after [0, 0, 2, 2, 0]))
     check "OWN failed or already this sharp: the wait doubles" (map (\k -> snd (after (replicate k 0))) [1 .. 4] == [240, 480, 960, 1920] && after [3, 3] == (2, 480)) (show (after [3, 3]))
     check "OWN sharp: the count starts again" (after [0, 0, 0, 1] == (0, 240) && after [0, 0, 0, 1, 0] == (1, 240)) (show (after [0, 0, 0, 1, 0]))
  -- 41 coarse textures, two finish between passes: all of them end sharp, each asked once; the line closes at pass 6.
  do let step roomAt (p, todo, way, asked) =
           let way1 = drop 2 way
               r    = selfSide True True True True False (roomAt p) (length way1)
               go   = if ssAsk r then selfCut r todo else []
           in (p + 1 :: Int, drop (length go) todo, way1 ++ go, asked ++ go)
         end roomAt = iterate (step roomAt) (0, [1 .. 41 :: Int], [], []) !! 60
         (_, todoA, wayA, askedA) = end (const True)
         (_, _, wayB, askedB)     = end (< 6)
     check "OWN run: all 41 end sharp, each asked once" (null todoA && null wayA && askedA == [1 .. 41]) (show (length askedA))
     check "OWN run: line closes at pass 6, nothing after" (null wayB && length askedB == 18) (show (length askedB))

  -- HIST ----------------------------------------------------------------------------------------------------------
  do let h = foldr histAdd mempty [1 .. 100 :: Int]
     check "HIST p50/p99/max on 1..100" (histPct 0.5 h == 50 && histPct 0.99 h == 99 && histMax h == 100)
       (show (histPct 0.5 h, histPct 0.99 h, histMax h))

  rs <- readIORef results
  let nFail = length (filter (not . snd) rs)
  putStrLn ("[REFIT-DEMOTE-SELFTEST] " ++ (if nFail == 0 then "ALL PASS" else "FAILED") ++ " cases=" ++ show (length rs)
            ++ " fail=" ++ show nFail)
  when (nFail > 0) exitFailure
  exitSuccess
