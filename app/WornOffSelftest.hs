-- | wornoff-selftest: what comes off an avatar stops being drawn (rules of "Viewer.WornOffRule").
--
-- The rules are played against a small model of the engine's list of drawn worn parts:
--   * a part stands under (wearer, thing) and stays until somebody takes it out;
--   * the parts of a frame are built in the frame BEFORE, from the things of that frame (so a list built before a thing
--     left puts it back once);
--   * the render thread's map runs behind the scene by 0 to 3 frames, the journal does not.
-- The old rule (ask for the thing's own number as if it were a wearer) is the red twin: it has to leave the thing drawn.
-- All rows stand in one list, one verdict at the end.
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)
import System.Exit (exitFailure)

import Viewer.WornOffRule

type Row = (String, Bool)

-- thing -> (parent, is an avatar)
type Scene = Map.Map Word32 (Word32, Bool)

look :: Scene -> Word32 -> Maybe (Word32, Bool)
look = flip Map.lookup

-- 100 and 200 = people (200 sits on 900), 11 = jacket of 100 with the part 12, 13 = boots of 100, 21 = jacket of 200,
-- 31 = a worn pet of 100 with the part 32, 900 = a chair on the ground with the part 901
scene0 :: Scene
scene0 = Map.fromList
  [ (100, (0, True)), (200, (900, True)), (900, (0, False)), (901, (900, False))
  , (11, (100, False)), (12, (11, False)), (13, (100, False)), (21, (200, False))
  , (31, (100, False)), (32, (31, False)) ]

keyRows :: [Row]
keyRows =
  [ ("a worn thing: its wearer",                      wornKeys (look scene0) 11 == [100])
  , ("a part of a worn thing: the thing, the wearer", wornKeys (look scene0) 12 == [11, 100])
  , ("a part of a worn pet: the pet, the wearer",     wornKeys (look scene0) 32 == [31, 100])
  , ("worn by somebody who sits: the wearer only",    wornKeys (look scene0) 21 == [200])
  , ("a chair: nobody",                               null (wornKeys (look scene0) 900))
  , ("a part of a chair: nobody",                     null (wornKeys (look scene0) 901))
  , ("an avatar: nobody",                             null (wornKeys (look scene0) 100))
  , ("an avatar on a chair: nobody",                  null (wornKeys (look scene0) 200))
  , ("not known: nobody",                             null (wornKeys (look scene0) 777))
  , ("the parent is not known: nobody",               null (wornKeys (look (Map.delete 100 scene0)) 11))
  , ("a circle ends",                                 null (wornKeys (look (Map.fromList [(1, (2, False)), (2, (1, False))])) 1))
  , ("the journal: only what was worn",
      map woLid (newOf 5 [900, 11, 901, 100, 777, 32]) == [11, 32])
  , ("only what no map has shown is asked again, for 8 frames",
      snd (wornOffNew 5 (look scene0) [ (l, b) | l <- [900, 11, 901, 100, 777, 32], b <- [-4, -3, -2, 5] ]) == [(777, -2), (777, 5)])
  , ("a thing whose wearer is not known yet is asked again",
      snd (wornOffNew 5 (look (Map.delete 100 scene0)) [(12, 5), (901, 5)]) == [(12, 5)])
  ]

newOf :: Int -> [Word32] -> [WornOff]
newOf f ls = fst (wornOffNew f (look scene0) [ (l, f) | l <- ls ])

-- the frames in which one thing is taken down, given in which frames it is in the map
takenAt :: (Int -> Bool) -> [Int]
takenAt = takenAs (const False)

takenAs :: (Word32 -> Bool) -> (Int -> Bool) -> [Int]
takenAs swapped inMap = go 0 (map (wornOffSwapped swapped) (newOf 0 [11]))
  where
    go f ws | f > 400 || null ws = []
            | otherwise = let (now, keep) = wornOffStep f (const (inMap f)) ws
                          in [ f | not (null now) ] ++ go (f + 1) keep

stepRows :: [Row]
stepRows =
  [ ("not in the first three frames, then nine in a row",  take 9 (takenAt (const False)) == [3 .. 11])
  , ("then every 16th",                                    take 3 (drop 9 (takenAt (const False))) == [16, 32, 48])
  , ("and it ends",                                        maximum (takenAt (const False)) <= lastFrame)
  , ("still in the map for 5 frames: counted from then",   take 9 (takenAt (< 5)) == [8 .. 16])
  , ("always in the map: never touched",                   null (takenAt (const True)))
  , ("back in frame 6: not touched from there on",         takenAt (>= 6) == [3, 4, 5])
  , ("a first frame exists at all",                        firstFrame >= 2)
  , ("swapped for the real one: 40 frames later",          take 9 (takenAs (== 11) (const False)) == [40 .. 48])
  , ("then every 16th",                                    take 3 (drop 9 (takenAs (== 11) (const False))) == [64, 80, 96])
  , ("a part of a swapped thing waits, too",
      map woFirst (map (wornOffSwapped (== 11)) (newOf 0 [11, 12, 13])) == [swapFrame, swapFrame, firstFrame])
  , ("the wearer under a new number is no swap",
      map woFirst (map (wornOffSwapped (== 100)) (newOf 0 [11, 12])) == [firstFrame, firstFrame])
  ]

-- ---------------------------------------------------------------- the model

data World = World
  { wScene :: !Scene                      -- the engine's things, now
  , wPast  :: ![Scene]                    -- the same, frames before (newest first)
  , wNext  :: !(Set.Set (Word32, Word32)) -- built in the last frame, put in this frame
  , wDrawn :: !(Set.Set (Word32, Word32)) -- the engine's list: (stands under, thing)
  , wWatch :: ![WornOff]
  , wAsk   :: ![(Word32, Int)]
  , wBorn  :: !(Map.Map Word32 Int)       -- when things arrived; what is there from the start is not in it
  }

-- the parts the engine builds: every worn thing under its wearer
partsOf :: Scene -> Set.Set (Word32, Word32)
partsOf s = Set.fromList [ (last ks, l) | l <- Map.keys s, let ks = wornKeys (look s) l, not (null ks) ]

data Rule = New | Old | NoSwap deriving Eq

-- the region's own rows for things we had a copy of: copy -> real one
twins :: Map.Map Word32 Word32
twins = Map.fromList [(13, 61)]

-- one frame: these leave (children go with them), these arrive
-- slow = how many frames pass until something that arrives is built
frame :: Int -> Rule -> Int -> Int -> World -> ([Word32], [(Word32, (Word32, Bool))]) -> World
frame slow rule late f w (leave, arrive) = World scene' past' built drawn' watch' again born'
  where
    born'  = Map.union (Map.fromList [ (l, f) | (l, _) <- arrive ]) (wBorn w)
    built  = Set.filter (\(_, l) -> maybe True (\b -> f - b >= slow) (Map.lookup l born')) (partsOf scene')
    swapped l = rule /= NoSwap && maybe False (`Map.member` scene') (Map.lookup l twins)
    gone   = close (Set.fromList leave)
    close k = let k' = Set.union k (Set.fromList [ l | (l, (p, av)) <- Map.toList (wScene w), Set.member p k, not av ])
              in if k' == k then k else close k'
    scene' = Map.union (Map.fromList arrive) (Map.withoutKeys (wScene w) gone)
    past'  = take 6 (scene' : wPast w)
    mapNow = past' !! min late (length past' - 1)
    mapOld = past' !! min (late + 1) (length past' - 1)
    here l = Map.member l mapNow
    lk l   = maybe (look mapOld l) Just (look mapNow l)
    names  = [ l | l <- Set.toList gone, Map.member l (wScene w), not (Map.member l scene') ]
    added  = Set.union (wDrawn w) (wNext w)
    -- whole avatars that left have their own sweep, in both rules
    noGhosts = Set.filter (\(k, _) -> Map.member k mapNow) added
    (new, again) = wornOffNew f lk ([ (l, f) | l <- names ] ++ wAsk w)
    (now, keep) = wornOffStep f here (map (wornOffSwapped swapped) new ++ wWatch w)
    (drawn', watch') = case rule of
      Old -> (Set.filter (\(k, _) -> k `notElem` names) noGhosts, [])
      _   -> (foldr (\o -> Set.filter (\(k, l) -> not (l == woLid o && k `elem` woKeys o))) noGhosts now, forced keep)

run :: Rule -> Int -> [([Word32], [(Word32, (Word32, Bool))])] -> [World]
run = runSlow 0

runSlow :: Int -> Rule -> Int -> [([Word32], [(Word32, (Word32, Bool))])] -> [World]
runSlow slow rule late = scanl (\w (f, e) -> frame slow rule late f w e) w0 . zip [1 ..]
  where w0 = World scene0 [scene0] (partsOf scene0) (partsOf scene0) [] [] Map.empty

quiet :: Int -> [([Word32], [(Word32, (Word32, Bool))])]
quiet n = replicate n ([], [])

drawnUnder :: Word32 -> World -> [Word32]
drawnUnder av w = [ l | (k, l) <- Set.toList (wDrawn w), k == av ]

modelRows :: [Row]
modelRows = concat
  [ [ ("the jacket with its part comes off, the rest stays" ++ n,
        drawnUnder 100 (end New late [([11], [])]) == [13, 31, 32])
    , ("somebody else's things stay" ++ n,
        drawnUnder 200 (end New late [([11], [])]) == [21])
    , ("RED TWIN: the old rule leaves it drawn" ++ n,
        drawnUnder 100 (end Old late [([11], [])]) == [11, 12, 13, 31, 32])
    , ("gone within 8 frames" ++ n,
        all ((== [13, 31, 32]) . drawnUnder 100) (drop 9 (run New late (([11], []) : quiet 30))))
    , ("off and on again under a new number" ++ n,
        drawnUnder 100 (end New late [([11], []), ([], [(51, (100, False)), (52, (51, False))])]) == [13, 31, 32, 51, 52])
    , ("off and back under the same number" ++ n,
        drawnUnder 100 (end New late (([11], []) : quiet 5 ++ [([], [(11, (100, False)), (12, (11, False))])]))
          == [11, 12, 13, 31, 32])
    , ("a copy is swapped for the real thing: no frame without either" ++ n,
        all (\w -> any (`elem` drawnUnder 100 w) [13, 61])
            (run New late (([13], [(61, (100, False))]) : quiet 30)))
    , ("the real thing is built only after 31 frames: still no frame without either" ++ n,
        all (\w -> any (`elem` drawnUnder 100 w) [13, 61]) (runSlow 31 New late swap))
    , ("and the copy is gone in the end" ++ n, drawnUnder 100 (last (runSlow 31 New late swap)) == [11, 12, 31, 32, 61])
    , ("RED TWIN: without the longer wait there is a hole" ++ n,
        not (all (\w -> any (`elem` drawnUnder 100 w) [13, 61]) (runSlow 31 NoSwap late swap)))
    , ("the chair of somebody who sits goes: he keeps his jacket" ++ n,
        drawnUnder 200 (end New late [([901], [])]) == [21])
    ]
  | late <- [0 .. 3], let n = " (the map is " ++ show late ++ " frames behind)" ]
  where
    end rule late es = last (run rule late (es ++ quiet 40))
    swap = ([13], [(61, (100, False))]) : quiet 60

-- random stories: after 40 quiet frames exactly the worn things are drawn; under the old rule they are not
next :: Int -> Int
next x = (x * 1103515245 + 12345) `mod` 2147483648

story :: Int -> [([Word32], [(Word32, (Word32, Bool))])]
story seed = go (60 :: Int) (next seed) 1000 [11, 13, 31]
  where
    go 0 _ _ _ = quiet 40
    go n r new worn =
      let r1 = next r; r2 = next r1
          pick = worn !! (r1 `div` 64 `mod` length worn)
      in case r2 `div` 64 `mod` 5 of
           0 | length worn > 1 -> ([pick], []) : go (n - 1) r2 new (filter (/= pick) worn)
           1 -> ([], [(new, (100, False)), (new + 1, (new, False))]) : go (n - 1) r2 (new + 2) (new : worn)
           _ -> ([], []) : go (n - 1) r2 new worn

storyRows :: [Row]
storyRows =
  [ ("400 random stories end with exactly what is worn", null [ s | s <- seeds, not (right New s) ])
  , ("RED TWIN: under the old rule most of them do not", length [ () | s <- seeds, not (right Old s) ] > 300)
  ]
  where
    seeds = [1 .. 400]
    right rule s = let w = last (run rule (s `mod` 4) (story s))
                   in wDrawn w == partsOf (wScene w)

main :: IO ()
main = do
  let rows = keyRows ++ stepRows ++ modelRows ++ storyRows
      bad  = [ n | (n, False) <- rows ]
  forM_ bad $ \n -> putStrLn ("RED: " ++ n)
  unless (null bad) $ do
    putStrLn ("wornoff-selftest: " ++ show (length bad) ++ " of " ++ show (length rows) ++ " RED")
    exitFailure
  putStrLn ("wornoff-selftest: ALL PASS (" ++ show (length rows) ++ " checks)")
