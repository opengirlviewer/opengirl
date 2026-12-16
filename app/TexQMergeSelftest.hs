-- | texqmerge-selftest — QuickCheck of the TEXQ-MERGE publish rules ('Viewer.QueueMerge'; lane B 2026-10-01, memo
-- P/_LANEB_PROTECTED_WAITERS_2026-09-30.md, Envy [66aba8] condition 2: a proof that does not need a HUD-wearing capture).
--
-- MODEL. A worker queue fed by random sequences of: a FULL publish (the scene list, possibly stale), a PRIORITY
-- publish (the arrival delta / terrain), an EMPTY priority publish (the HUD prefetch once its textures are resident),
-- worker POPs from the head (popped = fetched), and clock advances. An item is WANTED while it is not fetched and it
-- is in the latest full list, or it was in a priority publish less than 'stickyMaxAgeS' ago.
--
-- PROPERTY (texture queue). After every publish, every wanted item is in the queue.
-- PROPERTY (mesh delta). 'prependCapped' with an unlimited budget keeps every old item that is not in the delta, and
-- with any budget returns exactly the capped prefix of (delta ++ old minus delta).
-- PROPERTY (sticky hold; lane-PARTICLES 2026-11-15). 'stickyHolds' says an item is held exactly when a full publish
-- at the same moment keeps it at the queue head (stillNeeded = everything), and a priority publish holds its item
-- for exactly 'stickyMaxAgeS'. The particle sprite requester re-asks only when this says "not held".
--
-- PROPERTY (lazy quad; lane-HPSCENE RQ-a 2026-11-23, paper C8E11903). 'lapsedPick' returns exactly the one-pass
-- filter (same items, same order), and runs its quad action iff some item passes the quad-free gate.
--
-- NEGATIVE CONTROLS. The same texture property under the legacy REPLACE semantics, and the mesh property under a
-- replace-the-queue-with-the-delta publish, MUST fail. A hold test that ignores age MUST fail
-- the hold property. A gate-blind pick MUST fail the lazy-quad equality. Exit 0 only when every property passes and every control fails.
module Main (main) where

import qualified OpenGirl.Env
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Monoid (Sum(..))
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import Viewer.QueueMerge

data Op = OpFull [Int] | OpPrio [Int] | OpHudEmpty | OpPop Int | OpTime Double
  deriving Show

genItems :: Int -> Gen [Int]
genItems k = do
  n <- choose (0, k)
  xs <- vectorOf n (choose (0, 39))
  pure (Set.toList (Set.fromList xs))

instance Arbitrary Op where
  arbitrary = frequency
    [ (3, OpFull <$> genItems 30)
    , (3, OpPrio <$> genItems 6)
    , (3, pure OpHudEmpty)
    , (4, OpPop <$> choose (0, 4))
    , (2, OpTime <$> elements [0.5, 2, 5, 12, 31])
    ]

data St = St
  { sQ :: [Int], sSticky :: [(Int, Double)], sFetched :: Set.Set Int, sNow :: Double
  , sFull :: Set.Set Int, sPrio :: Map.Map Int Double }

st0 :: St
st0 = St [] [] Set.empty 0 Set.empty Map.empty

-- | Run the ops; after every publish return the wanted items missing from the queue.
run :: Bool -> [Op] -> [(Op, [Int])]
run merge = go st0
  where
    go _ [] = []
    go s (op : ops) =
      let stillNeeded u = not (Set.member u (sFetched s))
          s' = step stillNeeded s op
          isPub = case op of { OpFull _ -> True; OpPrio _ -> True; OpHudEmpty -> True; _ -> False }
          wanted = [ u | u <- [0 .. 39], not (Set.member u (sFetched s'))
                   , Set.member u (sFull s')
                     || maybe False (\t -> sNow s' - t < stickyMaxAgeS) (Map.lookup u (sPrio s')) ]
          missing = filter (`notElem` sQ s') wanted
      in (if isPub then ((op, missing) :) else id) (go s' ops)
    step stillNeeded s op = case op of
      OpFull xs ->
        let needed = filter stillNeeded xs
            (q, sk) = if merge then publishFull stillNeeded (sNow s) (sSticky s) needed
                               else (publishReplace needed, sSticky s)
        in s { sQ = q, sSticky = sk, sFull = Set.fromList xs }
      OpPrio xs -> prio stillNeeded s xs
      OpHudEmpty -> prio stillNeeded s []
      OpPop k ->
        let (popped, rest) = splitAt k (sQ s)
        in s { sQ = rest, sFetched = Set.union (sFetched s) (Set.fromList popped) }
      OpTime dt -> s { sNow = sNow s + dt }
    prio stillNeeded s xs =
      let needed = filter stillNeeded xs
          (q, sk) = if merge then publishPrio stillNeeded (sNow s) (sSticky s) (sQ s) needed
                             else (publishReplace needed, sSticky s)
      in s { sQ = q, sSticky = sk
           , sPrio = foldr (\u -> Map.insert u (sNow s)) (sPrio s) needed }

propQueue :: Bool -> Property
propQueue merge = forAll (resize 60 (listOf arbitrary)) $ \ops ->
  let bad = [ r | r@(_, missing) <- run merge ops, not (null missing) ]
      nPub = length (run merge ops)
  in cover 50 (nPub >= 5) "at least 5 publishes" $
     counterexample (show (take 1 bad)) (null bad)

propMesh :: Bool -> Property
propMesh merge = forAll (genItems 30) $ \old0 -> forAll (genItems 6) $ \delta -> forAll (choose (0, 40)) $ \cap ->
  let old = filter (`notElem` delta) old0 ++ take 2 delta   -- some overlap with the delta
      pub b = if merge then prependCapped b old delta else take (b delta) delta
      unlimited = pub length
      capped = pub (const cap)
      cand = delta ++ filter (`notElem` delta) old
  in conjoin
       [ counterexample "unlimited budget dropped an old item" (all (`elem` unlimited) old)
       , counterexample "capped result is not the capped prefix" (capped == take cap cand) ]

propHolds :: (Double -> [(Int, Double)] -> Int -> Bool) -> [(Int, Int)] -> Int -> Int -> Int -> Bool
propHolds holds sticky0 nowI u dtI =
  let now = fromIntegral (abs nowI `mod` 100000) :: Double
      d = fromIntegral (abs dtI `mod` 100) :: Double
      sticky = [ (v, fromIntegral (abs t `mod` 100000)) | (v, t) <- sticky0 ]
      (_, kept) = publishFull (const True) now sticky []
      (_, s1) = publishPrio (const True) now sticky [] [u]
  in holds now sticky u == any ((== u) . fst) kept
     && holds (now + d) s1 u == (d < stickyMaxAgeS)

-- [RQ-a] a pick specialised to the counting monad (Sum Int, _): the quad action adds 1 each time it runs.
type Pick = (Int -> Bool) -> (Sum Int, Int -> Bool) -> [Int] -> (Sum Int, [Int])

pickCase :: [Int] -> [Int] -> [Int] -> ([Int], Int -> Bool, Int -> Bool)
pickCase xs0 gs0 ws0 =
  let m v = abs v `mod` 16
      gs = Set.fromList (map m gs0)
      ws = Set.fromList (map m ws0)
  in (map m xs0, (`Set.member` gs), (`Set.member` ws))

-- r7 / r9: the pick equals the one-pass filter (order and duplicates kept).
propPickEq :: Pick -> [Int] -> [Int] -> [Int] -> Bool
propPickEq pick xs0 gs0 ws0 =
  let (xs, gate, w) = pickCase xs0 gs0 ws0
  in snd (pick gate (Sum 1, w) xs) == [ x | x <- xs, w x, gate x ]

-- r8: the quad action runs exactly once when some item passes the gate, and never otherwise.
propPickLazy :: Pick -> [Int] -> [Int] -> [Int] -> Bool
propPickLazy pick xs0 gs0 ws0 =
  let (xs, gate, w) = pickCase xs0 gs0 ws0
  in getSum (fst (pick gate (Sum 1, w) xs)) == (if any gate xs then 1 else 0)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  let args = stdArgs { maxSuccess = 2000, chatty = True }
  putStrLn "== texture queue, MERGE (must pass)"
  r1 <- quickCheckWithResult args (propQueue True)
  putStrLn "== texture queue, REPLACE negative control (must FAIL)"
  r2 <- quickCheckWithResult args (propQueue False)
  putStrLn "== mesh delta, PREPEND (must pass)"
  r3 <- quickCheckWithResult args (propMesh True)
  putStrLn "== mesh delta, REPLACE negative control (must FAIL)"
  r4 <- quickCheckWithResult args (propMesh False)
  putStrLn "== sticky hold (must pass)"
  r5 <- quickCheckWithResult args (propHolds stickyHolds)
  putStrLn "== sticky hold, age-blind negative control (must FAIL)"
  r6 <- quickCheckWithResult args (propHolds (\_ s v -> any ((== v) . fst) s))
  putStrLn "== lazy quad pick, equality (must pass)"
  r7 <- quickCheckWithResult args (propPickEq lapsedPick)
  putStrLn "== lazy quad pick, the quad runs iff an item passes the gate (must pass)"
  r8 <- quickCheckWithResult args (propPickLazy lapsedPick)
  putStrLn "== lazy quad pick, gate-blind negative control (must FAIL)"
  r9 <- quickCheckWithResult args (propPickEq (\_ gw ys -> (\w -> filter w ys) <$> gw))
  let ok = isSuccess r1 && not (isSuccess r2) && isSuccess r3 && not (isSuccess r4) && isSuccess r5 && not (isSuccess r6)
           && isSuccess r7 && isSuccess r8 && not (isSuccess r9)
  putStrLn $ "[TEXQ-SELFTEST] merge=" ++ verdict (isSuccess r1) ++ " replaceNegctl=" ++ caught (isSuccess r2)
          ++ " meshPrepend=" ++ verdict (isSuccess r3) ++ " meshNegctl=" ++ caught (isSuccess r4)
          ++ " stickyHold=" ++ verdict (isSuccess r5) ++ " holdNegctl=" ++ caught (isSuccess r6)
          ++ " lapsedPick=" ++ verdict (isSuccess r7) ++ " lazyQuad=" ++ verdict (isSuccess r8)
          ++ " pickNegctl=" ++ caught (isSuccess r9)
          ++ " => " ++ (if ok then "PASS" else "FAIL")
  if ok then exitSuccess else exitFailure
  where
    verdict b = if b then "PASS" else "FAIL"
    caught b = if b then "NOT-CAUGHT" else "CAUGHT"
