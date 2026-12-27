-- | skinpair-selftest: the rule of Viewer.Frame.SkinPair on a small model of the engine's skinned pipeline.
--
-- The model keeps the facts the defect needs (engine/draw_builder.cpp): engine_skin_input_begin moves the last
-- build aside on EVERY frame; only a miss splices it; a miss arms a build that runs at the end of the frame; a scene
-- clear empties the scene; the add counts every record it goes through, unchanged ones too. Avatars are numbers. The C cases run with the rule ON, the D cases with it OFF (= today); the
-- cases marked LOST must fail with the rule OFF, so the model shows the defect and the rule is what removes it.
-- The W cases are the window: first 1,800 frames after a teleport, and today's viewer outside it.
-- --neg-rule-off: run the ON checks with the rule OFF; must FAIL.
-- --neg-window: the window never closes; must FAIL (W3, W4, W5, W6, W8).
module Main (main) where

import Control.Monad (unless)
import Data.Bits ((.|.), (.&.))
import qualified Data.IntSet as IS
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Viewer.Frame.SkinPair

-- | What the world does on one frame: own mask bits, does a miss with them clear the scene, avatars that can be built.
data In = In { inMask :: Word32, inClear :: Bool, inWorld :: IS.IntSet, inTp :: Int }

data St = St { stBuilt :: IS.IntSet    -- g_skinInputs after the frame's end (the last build, or empty after a hit)
             , stHolds :: Bool         -- g_skBuilt /= 0 (kept over hits)
             , stScene :: IS.IntSet, stAsk :: Bool }

data Out = Out { oScene :: IS.IntSet, oForced :: Bool, oMiss :: Bool } deriving Eq

-- | Off = today; On = the rule; NoWindow = the planted fault, the rule with a window that never closes.
data Rule = Off | On | NoWindow deriving Eq

step :: Rule -> (Int, In) -> St -> (St, Out)
step rule (f, i) st = (St built' holds' scene2 ask', Out scene2 forced miss)
  where
    own     = inMask i
    count   = if rule == NoWindow then max 1 (inTp i) else inTp i
    forced  = skinPairForce (rule /= Off) count own (stAsk st) (skinPairClearNext (inTp i) f) (stHolds st)
    mask    = if forced then own .|. skinPairBit else own
    miss    = mask /= 0
    cleared = miss && own /= 0 && inClear i
    pending = stBuilt st                               -- the begin: handed over on every frame
    scene1  = if cleared then IS.empty else stScene st
    splice  = if miss then IS.intersection pending (inWorld i) else IS.empty
    scene2  = IS.union scene1 splice
    built'  = if miss then inWorld i else IS.empty
    holds'  = if miss then not (IS.null (inWorld i)) else stHolds st
    ask'    = skinPairAsksNext mask cleared (IS.size splice)

run :: Rule -> St -> [(Int, In)] -> [Out]
run _ _ [] = []
run rule st (x : xs) = let (st', o) = step rule x st in o : run rule st' xs

settled, blank :: St
settled = St IS.empty True av False
blank   = St IS.empty False IS.empty False

av :: IS.IntSet
av = IS.fromList [1, 2, 3]

-- | Frames a..b-1; the periodic tick (0x60) every 31; extra causes by frame; the post-teleport countdown starts at tp0
-- on frame a. A clear happens on the frames named by clr and on every 0x100 frame.
frames :: Int -> Int -> Int -> (Int -> Word32) -> (Int -> Bool) -> (Int -> IS.IntSet) -> [(Int, In)]
frames a b tp0 = framesTp a b (\f -> max 0 (tp0 - (f - a)))

-- | The same with the countdown given per frame.
framesTp :: Int -> Int -> (Int -> Int) -> (Int -> Word32) -> (Int -> Bool) -> (Int -> IS.IntSet) -> [(Int, In)]
framesTp a b tp extra clr world =
  [ (f, In (tick f .|. tpBit f .|. extra f) (clr f || tpBit f /= 0) (world f) (tp f)) | f <- [a .. b - 1] ]
  where tick f  = if f `mod` 31 == 0 then 0x60 else 0
        tpBit f = if tp f > 1500 && f `mod` 5 == 0 then 0x100 else 0

nForced, nEmpty :: [Out] -> Int
nForced = length . filter oForced
nEmpty  = length . filter (IS.null . oScene)

one :: Int -> Word32 -> Int -> Word32
one f0 bits f = if f == f0 then bits else 0

main :: IO ()
main = do
  args <- getArgs
  let neg = "--neg-rule-off" `elem` args
      on  | neg = Off
          | "--neg-window" `elem` args = NoWindow
          | otherwise = On
      no  = const False
      full = const av
      -- C1 LOST: one clear on one lone miss, then a still picture.
      c1 = frames 1000 4000 1500 (one 1003 0x800) (== 1003) full
      -- C2 LOST: teleport into an empty region: the scene starts empty, forced clear every 5th frame for 300 frames.
      c2 = frames 2001 6000 1800 (const 0) no full
      -- C3 LOST: a new avatar shows up on a lone non-periodic miss, nothing cleared.
      late f = if f >= 1500 then IS.insert 9 av else av
      c3 = frames 1400 4000 1500 (one 1500 0x8) no late
      -- C4: still picture, periodic ticks only: no extra miss at all.
      c4 = frames 1000 11000 1500 (const 0) no full
      -- C5: nothing to add (mouselook without a body, nobody in view): lone misses of every kind, no extra miss once
      -- the first build has shown that it is empty.
      c5 = frames 1000 11000 1800 (\f -> if f `mod` 7 == 0 then 0x800 else 0) no (const IS.empty)
      -- C6: avatars walk (a miss on every frame): the rule changes nothing.
      c6 = frames 1000 3000 1500 (const 0x80) no full
      -- C8 LOST: as C3, but the frame before is a periodic tick: the miss adds the tick's build, not its own.
      late8 f = if f >= 1520 then IS.insert 9 av else av            -- 1519 = 31 * 49
      c8 = frames 1400 4000 1500 (one 1520 0x8) no late8
      -- C7: a settled scene with lone non-periodic misses that change nothing: one extra miss each, never a chain.
      c7 = frames 1000 2400 1500 (\f -> if f `mod` 50 == 7 && f `mod` 31 /= 0 then 0x200 else 0) no full
      -- a lone miss right before a periodic tick needs no extra one: the tick is its second miss
      lone7 = length [ () | (f, i) <- c7, inMask i .&. 0x200 /= 0, (f + 1) `mod` 31 /= 0 ]
      -- W: a teleport on frame 2001, so frame 2000 + k is the k-th after it. A new avatar comes with ONE miss on frame k.
      comes k f = if f >= 2000 + k then IS.insert 9 av else av
      w k = frames 2001 4400 1800 (one (2000 + k) 0x8) no (comes k)
      -- busy: lone misses, clears and ticks of every kind, without a teleport / with one.
      busy f = (if f `mod` 7 == 3 then 0x8 else 0) .|. (if f `mod` 50 == 9 then 0x800 else 0)
      w5 = frames 2001 6000 0 busy (\f -> f `mod` 50 == 9) full
      w6 = frames 2001 6000 1800 busy (\f -> f `mod` 50 == 9) full
      -- a second teleport on frame 2901, the 901st of the first window: the count starts again.
      tp2 f = if f >= 2901 then max 0 (1800 - (f - 2901)) else 1800 - (f - 2001)
      w2nd k = framesTp 2001 5300 tp2 (one (2900 + k) 0x8) no (\f -> if f >= 2900 + k then IS.insert 9 av else av)
      forcedAt xs os = [ f | ((f, _), o) <- zip xs os, oForced o ]
      at xs f os = head [ o | ((g, _), o) <- zip xs os, g == f ]
      in9 xs os = IS.member 9 (oScene (at xs 4390 os))
      r s = run on s
      off s = run Off s
      lastScene = oScene . last
      checks =
        [ ("C1 back one frame after the clear",  nEmpty (r settled c1) == 1 && lastScene (r settled c1) == av)
        , ("C1 one extra miss",                  nForced (r settled c1) == 1)
        , ("C2 avatars there after the teleport", lastScene (r blank c2) == av)
        , ("C2 no blink once they are there",    nEmpty (r blank c2) <= 6)
        , ("C2 extra misses at most 60",         nForced (r blank c2) <= 60)
        , ("C3 the late avatar comes in",        IS.member 9 (oScene (r settled c3 !! 101)))
        , ("C8 the avatar after a tick comes in", IS.member 9 (oScene (r settled c8 !! 121)))
        , ("C4 still picture: 0 extra",          nForced (r settled c4) == 0)
        , ("C5 nothing to add: 0 extra",         nForced (r blank c5) == 0)
        , ("C6 walking: 0 extra",                nForced (r settled c6) == 0)
        , ("C7 one extra per lone miss, no chain", nForced (r settled c7) == lone7 && lone7 > 0)
        , ("W1 miss on 1,798: frame 1,799 is forced", oForced (at (w 1798) 3799 (r settled (w 1798))) && in9 (w 1798) (r settled (w 1798)))
        , ("W2 miss on 1,799: frame 1,800 is forced", oForced (at (w 1799) 3800 (r settled (w 1799))) && in9 (w 1799) (r settled (w 1799)))
        , ("W3 miss on 1,800: frame 1,801 is today's", not (oForced (at (w 1800) 3801 (r settled (w 1800)))) && not (in9 (w 1800) (r settled (w 1800))))
        , ("W4 miss on 1,801: frame 1,802 is today's", not (oForced (at (w 1801) 3802 (r settled (w 1801)))) && not (in9 (w 1801) (r settled (w 1801))))
        , ("W5 no teleport: every frame is today's", r settled w5 == off settled w5)
        , ("W6 forced frames only inside the window", let fs = forcedAt w6 (r settled w6) in not (null fs) && maximum fs <= 3800 && maximum fs > 3700)
        , ("W7 second teleport: open to its 1,800th", let x = w2nd 1799 in oForced (at x 4700 (r settled x)) && IS.member 9 (oScene (last (r settled x))))
        , ("W8 second teleport: closed on its 1,801st", let { x = w2nd 1800; fs = forcedAt x (r settled x) } in
               not (null fs) && maximum fs <= 4700 && not (IS.member 9 (oScene (last (r settled x)))))
        ]
      -- The defect in the model with the rule OFF: must be there, or the cases above prove nothing.
      defect =
        [ ("D1 today: missing for good",         nEmpty (off settled c1) == 4000 - 1003)
        , ("D2 today: missing for good after the teleport", IS.null (lastScene (off blank c2)) && nEmpty (off blank c2) > 3900)
        , ("D3 today: the late avatar never comes", not (any (IS.member 9 . oScene) (off settled c3)))
        , ("D4 today: the avatar after a tick never comes", not (any (IS.member 9 . oScene) (off settled c8)))
        , ("D0 the rule OFF forces nothing",     sum (map (nForced . off settled) [c1, c2, c3, c4, c7, c8]) == 0)
        ]
      bad = [ n | (n, ok) <- checks ++ defect, not ok ]
      total = length checks + length defect
  mapM_ (\n -> putStrLn ("  FAIL " ++ n)) bad
  putStrLn $ "  C2 forced=" ++ show (nForced (r blank c2)) ++ " empty=" ++ show (nEmpty (r blank c2))
  unless (null bad) $ do
    putStrLn ("SKINPAIR-SELFTEST FAIL " ++ show (length bad) ++ " of " ++ show total)
    exitFailure
  putStrLn ("SKINPAIR-SELFTEST PASS " ++ show total ++ "/" ++ show total)
