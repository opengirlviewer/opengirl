{-# LANGUAGE OverloadedStrings #-}
-- | shape-table-selftest (lane-AVATAR, 2026-12-22): Viewer.Avatar.ShapeTable, the table of the shape numbers people can
-- change, which tools/extract_shape_table.py makes from Linden's avatar_lad.xml. No grid, no GPU. Exit 0 = every check
-- PASS (the NEG checks included: each broken table must be REJECTED by the same rules that the real one passes).
--
-- 1. The rules for a table: 83 entries (82 sliders and the male / female switch), no id twice, each one a number that
--    is sent, range and default as in Viewer.VisualParamData (another script's work on the same xml), each one in
--    exactly one group, and 15 of them typed by hand from the xml with all their fields.
--    NEG: a group that lost one entry; a slider whose low and high end are swapped.
-- 2. The groups, their titles and the order in them, typed by hand from the design; the look-up; the switch.
-- 3. The number people see: by hand, and all 101 numbers of every entry there and back.
-- 4. The byte that is sent: by hand, there and back, and against the decoder that reads it (Viewer.VisualParams).
-- 5. Two facts the window needs, so that a change does not go unseen: which sliders can show another number after a
--    save, because the text keeps two decimals; and which sliders move nothing in our decoder, for each sex.
-- 6. The numbers that follow a slider: 56, none with a slider of its own, none sent; where they stand, by hand from
--    the curves in the xml. NEG: straight lines instead of the curves. (All 56 at once: app/WearableTextSelftest.hs.)
module Main (main) where

import Data.Foldable (toList)
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (sort, sortOn)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)

import Viewer.Avatar.ShapeTable
import Viewer.Avatar.Wearable (parseWearable, setWearableParams, wearableParams)
import Viewer.VisualParamData (VisualParamDef(..), wireVisualParams)
import Viewer.VisualParams (AvatarDistortions(..), decodeVisualParams)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Checks made, checks failed.
type Tally = IORef (Int, Int)

check :: Tally -> String -> Bool -> IO ()
check tally name ok = do
  putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
  modifyIORef' tally (\(n, bad) -> (n + 1, if ok then bad else bad + 1))

-- | Two values must be equal; both are shown when they are not.
same :: (Eq a, Show a) => Tally -> String -> a -> a -> IO ()
same tally name want got
  | want == got = check tally name True
  | otherwise   = check tally (name ++ "\n      want " ++ show want ++ "\n      got  " ++ show got) False

-- | A slider for the checks by hand. One that is missing is a FAIL by itself.
slider :: Tally -> Int -> (ShapeParam -> IO ()) -> IO ()
slider tally k go = maybe (check tally ("slider " ++ show k ++ " is in the table") False) go (shapeParam k)

-- ---------------------------------------------------------------------------
-- 1. The rules for a table
-- ---------------------------------------------------------------------------

type Groups = [(ShapeGroup, [ShapeParam])]

-- | The groups as the window shows them.
grouping :: Groups
grouping = [ (g, groupParams g) | g <- [minBound .. maxBound] ]

data Rule = Rule String ([ShapeParam] -> Groups -> Bool)

ruleGroups, ruleRange, ruleEnds, ruleHand :: String
ruleGroups = "the groups hold every entry exactly once"
ruleRange  = "every range and default is the one in Viewer.VisualParamData"
ruleEnds   = "every low end is below its high end, with the default between them"
ruleHand   = "14 sliders and the switch, typed by hand from the xml, are there with the same fields"

rules :: [Rule]
rules =
  [ Rule "there are 83 entries, 82 sliders and the male / female switch"
      (\table _ -> length table == 83 && length (filter ((/= maleParamId) . spId) table) == 82)
  , Rule "no id is there twice" (\table _ -> IM.size (byIds table) == length table)
  , Rule "every entry is a number that is sent" (\table _ -> all ((`IM.member` wire) . spId) table)
  , Rule ruleRange (\table _ -> and [ (spMin p, spMax p, spDef p) == (vpMinW d, vpMaxW d, vpDefW d)
                                    | p <- table, Just d <- [IM.lookup (spId p) wire] ])
  , Rule ruleEnds (\table _ -> all (\p -> spMin p < spMax p && spMin p <= spDef p && spDef p <= spMax p) table)
  , Rule ruleGroups (\table groups -> sort (map spId (concatMap snd groups)) == sort (map spId table))
  , Rule "every entry stands in the group it names" (\_ groups -> and [ spGroup p == g | (g, ps) <- groups, p <- ps ])
  , Rule ruleHand (\table _ -> and [ IM.lookup (spId want) (byIds table) == Just want | want <- byHand ])
  ]

-- | The names of the rules a table breaks.
broken :: [ShapeParam] -> Groups -> [String]
broken table groups = [ name | Rule name holds <- rules, not (holds table groups) ]

byIds :: [ShapeParam] -> IM.IntMap ShapeParam
byIds table = IM.fromList [ (spId p, p) | p <- table ]

-- | The numbers that are sent, by id.
wire :: IM.IntMap VisualParamDef
wire = IM.fromList [ (vpId d, d) | d <- wireVisualParams ]

-- | From avatar_lad.xml by hand: the seven sliders of one sex, seven others, and the switch. The xml has no words for
-- the ends of the switch; those two are ours.
byHand :: [ShapeParam]
byHand =
  [ ShapeParam 80 "male" "Female" "Male" WholeBody SexBoth 0 1 0 Nothing Nothing Nothing
  , ShapeParam 105 "Breast Size" "Small" "Large" ChestArms SexFemale 0 1 0.5 (Just 0.3) (Just 1.2) (Just 30)
  , ShapeParam 507 "Breast Buoyancy" "Less Gravity" "More Gravity" ChestArms SexFemale (-1.5) 2 0 (Just 0.3) (Just 0.8) Nothing
  , ShapeParam 684 "Breast Cleavage" "Separate" "Join" ChestArms SexFemale (-0.3) 1.3 0 (Just 0.3) (Just 0.8) Nothing
  , ShapeParam 685 "Pectorals" "Big Pectorals" "Sunken Chest" ChestArms SexMale (-0.5) 1.1 0 (Just 0.3) (Just 1.2) Nothing
  , ShapeParam 649 "Torso Muscles" "Less Muscular" "More Muscular" ChestArms SexFemale 0 1 0.5 (Just 0.1) (Just 1) (Just 15)
  , ShapeParam 678 "Torso Muscles" "Less Muscular" "More Muscular" ChestArms SexMale 0 1 0.5 (Just 0.1) (Just 1.2) (Just 0)
  , ShapeParam 879 "Package" "Coin Purse" "Duffle Bag" WaistHips SexMale (-0.5) 2 0 Nothing (Just 0.6) (Just 60)
  , ShapeParam 33 "Height" "Short" "Tall" WholeBody SexBoth (-2.3) 2 0 Nothing (Just 2.2) Nothing
  , ShapeParam 11001 "Hover" "Lower" "Higher" WholeBody SexBoth (-2) 2 0 Nothing (Just 2.5) Nothing
  , ShapeParam 683 "Neck Thickness" "Skinny Neck" "Thick Neck" ChestArms SexBoth (-0.4) 0.2 (-0.15) (Just 0.3) (Just 0.8) (Just 15)
  , ShapeParam 795 "Butt Size" "Flat Butt" "Big Butt" WaistHips SexBoth 0 1 0.25 Nothing (Just 0.6) (Just 180)
  , ShapeParam 652 "Leg Muscles" "Less Muscular" "More Muscular" Legs SexBoth 0 1 0.5 (Just (-0.5)) (Just 1.3) (Just 15)
  , ShapeParam 18 "Upper Cheeks" "Thin" "Puffy" HeadG SexBoth (-1.5) 2.5 0 (Just 0.1) (Just 0.3) (Just (-20))
  , ShapeParam 8 "Chin-Neck" "Tight Chin" "Double Chin" ChinG SexBoth (-0.5) 1.5 0 (Just (-0.1)) (Just 0.3) (Just 60)
  ]

tableCases :: Tally -> IO ()
tableCases tally = do
  mapM_ (\(Rule name holds) -> check tally ("table: " ++ name) (holds shapeParams grouping)) rules
  same tally "table: these sliders belong to women, these to men, by hand"
    ([105, 507, 649, 684], [678, 685, 879]) (ofSex SexFemale, ofSex SexMale)
  same tally "table NEG: the Nose group without its first entry is REJECTED, by the rule for groups alone"
    [ruleGroups] (broken shapeParams [ (g, if g == NoseG then drop 1 ps else ps) | (g, ps) <- grouping ])
  same tally "table NEG: Height with its ends swapped is REJECTED, by the rules for ranges, ends and the typed sliders"
    [ruleRange, ruleEnds, ruleHand] (broken swapped [ (g, filter ((== g) . spGroup) swapped) | (g, _) <- grouping ])
  where
    ofSex sex = sort [ spId p | p <- shapeParams, spSex p == sex ]
    swapped = [ if spId p == 33 then p { spMin = spMax p, spMax = spMin p } else p | p <- shapeParams ]

-- ---------------------------------------------------------------------------
-- 2. Groups, look-up, switch
-- ---------------------------------------------------------------------------

groupCases :: Tally -> IO ()
groupCases tally = do
  same tally "groups: titles, sliders and their order as in the design" design
    [ (g, groupTitle g, map spId ps) | (g, ps) <- grouping ]
  same tally "groups: the whole table is the groups one after the other"
    (concat [ ids | (_, _, ids) <- design ]) (map spId shapeParams)
  same tally "groups: body and face are all of them, in order" [minBound .. maxBound] (bodyGroups ++ faceGroups)
  same tally "look-up: every entry is found by its id" (map Just shapeParams) (map (shapeParam . spId) shapeParams)
  same tally "look-up: a driven number, an unknown id and a negative one are not there"
    [Nothing, Nothing, Nothing] (map shapeParam [626, 9999, -33])
  same tally "switch: it is number 80 and the first one people see" (80, [80]) (maleParamId, map spId (take 1 shapeParams))
  slider tally 80 $ \p ->
    same tally "switch: female is 0, male is 1, on the screen, in the text and in the byte"
      ([0, 100], [0, 1], [0, 255]) (map (toPercent p) [0, 1], map (fromPercent p) [0, 100], map (toWireByte p) [0, 1])
  where
    design =
      [ (WholeBody, "Whole body",     [80, 33, 34, 637, 38, 692, 693, 11001])
      , (ChestArms, "Chest and arms", [36, 105, 507, 684, 685, 649, 678, 675, 683, 756])
      , (WaistHips, "Waist and hips", [157, 676, 37, 842, 795, 753, 879])
      , (Legs,      "Legs",           [652, 841, 515])
      , (HeadG,     "Head",           [682, 647, 193, 646, 773, 662, 629, 1, 18, 10, 14])
      , (EyesG,     "Eyes",           [690, 24, 196, 650, 880, 769, 21, 23, 765, 518, 664])
      , (NoseG,     "Nose",           [2, 517, 4, 759, 20, 11, 758, 27, 19, 6, 656])
      , (MouthG,    "Mouth",          [155, 653, 505, 799, 506, 659, 764, 25, 663])
      , (ChinG,     "Chin",           [7, 17, 185, 760, 665, 12, 5, 13, 8])
      , (EarsG,     "Ears",           [35, 15, 22, 796])
      ]

-- ---------------------------------------------------------------------------
-- 3. The number people see
-- ---------------------------------------------------------------------------

percentCases :: Tally -> IO ()
percentCases tally = do
  mapM_ (\(k, w, want) -> slider tally k $ \p ->
          same tally ("percent: " ++ show k ++ " at " ++ show w ++ " shows " ++ show want) want (toPercent p w))
    [ (33, 0, 53)            -- 2.3 / 4.3 = 53.49 %
    , (33, -2.3, 0), (33, 2, 100), (33, -9, 0), (33, 5, 100)
    , (683, -0.15, 42)       -- 0.25 / 0.6 = 41.67 %
    , (36, -0.5, 41)         -- 1.3 / 3.2 = 40.63 %
    , (11001, 0, 50)
    , (637, 0.13, 13)
    , (637, 0.125, 12)       -- exactly 12.5 %: down
    , (637, 0.375, 37)       -- exactly 37.5 %: down, so this is not rounding to even either
    , (637, 0 / 0, 0)        -- not a number
    ]
  mapM_ (\(k, n, want) -> slider tally k $ \p ->
          check tally ("weight: " ++ show k ++ " at " ++ show n ++ " is " ++ show want) (abs (fromPercent p n - want) < 0.00001))
    [ (33, 50, -0.15), (11001, 75, 1), (637, 37, 0.37), (683, 50, -0.1), (36, 25, -1) ]
  check tally "weight: 0 and 100 are the exact ends of every slider, and so is anything beyond them"
    (and [ map (fromPercent p) [0, -1, 100, 101, 1000] == [spMin p, spMin p, spMax p, spMax p, spMax p] | p <- shapeParams ])
  same tally "percent and back: all 101 numbers of every slider come back" []
    [ (spId p, n) | p <- shapeParams, n <- [0 .. 100], toPercent p (fromPercent p n) /= n ]

-- ---------------------------------------------------------------------------
-- 4. The byte that is sent
-- ---------------------------------------------------------------------------

byteCases :: Tally -> IO ()
byteCases tally = do
  mapM_ (\(k, w, want) -> slider tally k $ \p ->
          same tally ("byte: " ++ show k ++ " at " ++ show w ++ " is sent as " ++ show want) want (toWireByte p w))
    [ (637, 0, 0), (637, 1, 255), (637, -1, 0), (637, 2, 255)
    , (637, 0.5, 127)        -- 127.5: down
    , (33, 0, 136)           -- 2.3 / 4.3 * 255 = 136.4
    , (36, -0.5, 103)        -- 1.3 / 3.2 * 255 = 103.6: down
    , (11001, 0, 127)        -- 127.5: down
    , (637, 0 / 0, 0)        -- not a number
    ]
  same tally "byte and back: every byte of every slider comes back, at most one step lower or higher" []
    [ (spId p, b) | p <- shapeParams, b <- everyByte, abs (step (toWireByte p (fromWireByte p b)) - step b) > 1 ]
  -- Rounded down first, and then a weight under one step is 0: next to 0 two steps can get lost.
  same tally "byte: no weight is off by more than one step on the other side, except these four next to 0"
    [(18, 38), (33, 54), (646, 57), (760, 38)]
    (sort [ (spId p, n) | p <- shapeParams, n <- [0 .. 100], lost p n > 1 ])
  same tally "byte: and those by less than two" [] [ (spId p, n) | p <- shapeParams, n <- [0 .. 100], lost p n > 2 ]
  same tally "byte: it is read by the formula of Viewer.VisualParams over its own table" []
    [ (spId p, b) | p <- shapeParams, Just d <- [IM.lookup (spId p) wire], b <- everyByte, fromWireByte p b /= read32 d b ]
  -- Hand Size is the only number that moves the joints of the hands, by its weight times 1, so the real decoder shows
  -- the weight it has read.
  slider tally 675 $ \p -> do
    let handsAt b = [ x | (i, x) <- zip [0 ..] (decoded (onlyByte 675 b)), i `elem` hands ]
        hands = [ i | (i, x, y) <- zip3 [0 :: Int ..] (decoded (onlyByte 675 0)) (decoded (onlyByte 675 255)), x /= y ]
    same tally "byte: Hand Size moves 32 joints in 3 directions in the real decoder" 96 (length hands)
    same tally "byte: the real decoder reads every byte of Hand Size as fromWireByte does" []
      [ b | b <- everyByte, any (/= fromWireByte p b) (handsAt b) ]
  where
    step b = fromIntegral b :: Int
    lost p n = abs (fromWireByte p (toWireByte p (fromPercent p n)) - fromPercent p n) * 254 / (spMax p - spMin p)
    read32 d b =
      let range = vpMaxW d - vpMinW d
          w = fromIntegral b * (1 / 255) * range + vpMinW d
      in if abs w < range * (1 / 255) then 0 else w

everyByte :: [Word8]
everyByte = [minBound .. maxBound]

-- | The bytes of a whole avatar, all 0 but the one of this number.
onlyByte :: Int -> Word8 -> [Word8]
onlyByte k b = onlyBytes [(k, b)]

-- | The same for more than one number; the first that names it counts.
onlyBytes :: [(Int, Word8)] -> [Word8]
onlyBytes set = [ fromMaybe 0 (lookup (vpId d) set) | d <- sortOn vpId wireVisualParams ]

-- | All scales and offsets the real decoder makes of these bytes, in one row.
decoded :: [Word8] -> [Float]
decoded bytes = concatMap toList (toList (adScales d)) ++ concatMap toList (toList (adOffsets d))
  where
    d = decodeVisualParams bytes

-- ---------------------------------------------------------------------------
-- 5. Two facts the window needs
-- ---------------------------------------------------------------------------

factCases :: Tally -> IO ()
factCases tally = do
  case parseWearable "LLWearable version 22\n\n\npermissions 0\n{\n}\nsale_info 0\n{\n}\ntype 0\nparameters 0\ntextures 0\n" of
    Left why -> check tally ("save: the empty text is read: " ++ why) False
    Right w  -> do
      let saved k v = IM.lookup k (wearableParams (setWearableParams (IM.singleton k v) w))
          jumps p = or [ fmap (toPercent p) (saved (spId p) (fromPercent p n)) /= Just n | n <- [0 .. 100] ]
      same tally "save: only Hand Size and Neck Thickness can show another number after a save (their range is 0.6)"
        [675, 683] [ spId p | p <- shapeParams, jumps p ]
  let onWoman = filter (still 0) (sort (map spId shapeParams))
      onMan   = filter (still 255) (sort (map spId shapeParams))
  same tally "still: these sliders move no bone and no volume in our decoder (Hover 11001 is the standing height)"
    [5, 12, 13, 15, 22, 518, 664, 11001] (filter (`elem` onMan) onWoman)
  same tally "still: on a woman a man's three as well" [678, 685, 879] (filter (`notElem` onMan) onWoman)
  same tally "still: on a man a woman's four as well" [105, 507, 649, 684] (filter (`notElem` onWoman) onMan)
  where
    -- The byte of number 80 says the sex.
    still :: Word8 -> Int -> Bool
    still sex k = all ((== with 0) . with) [32, 64, 96, 127, 128, 160, 192, 224, 255]
      where with b = decoded (onlyBytes [(k, b), (80, sex)])

-- ---------------------------------------------------------------------------
-- 6. The numbers that follow a slider
-- ---------------------------------------------------------------------------

drivenCases :: Tally -> IO ()
drivenCases tally = do
  same tally "driven: 56 numbers, none of them twice, follow 25 of the 83" (56, 56, 25)
    (length ids, IM.size (IM.fromList (zip ids ids)), length (filter (not . null . drivenBy . spId) shapeParams))
  check tally "driven: none of them has a slider of its own, and none of them is sent"
    (and [ null (shapeParam k) && not (IM.member k wire) | k <- ids ])
  same tally "driven: where they stand, by hand from the xml" [] (wrong withDriven)
  check tally "driven NEG: straight lines instead of the curves are REJECTED by the same numbers" (not (null (wrong straight)))
  same tally "driven: the weights that were given stay, and a number without followers brings none"
    (IM.fromList [(33, 0.8), (105, 1), (626, 0.3), (627, 0), (843, 0)])
    (withDriven (IM.fromList [(33, 0.8), (105, 1), (626, 0.3)]))
  where
    ids = [ dvId d | p <- shapeParams, d <- drivenBy (spId p) ]
    wrong rule = [ (k, w, d) | (k, w, d, want) <- byCurve
                             , maybe True (\v -> abs (v - want) > 0.00001) (IM.lookup d (rule (IM.singleton k w))) ]
    straight ws = IM.union ws (IM.fromList
      [ (dvId d, dvMin d + (w - spMin p) / (spMax p - spMin p) * (dvMax d - dvMin d))
      | (k, w) <- IM.toList ws, Just p <- [shapeParam k], d <- drivenBy k ])

-- | A slider, its weight, a number that follows it, and where that one stands.
byCurve :: [(Int, Float, Int, Float)]
byCurve =
  [ (105, 0, 843, 1), (105, 0.01, 843, 0), (105, 1, 843, 0)     -- 843: 1 at 0, gone at 0.01
  , (105, 0, 627, 0), (105, 0.01, 627, 1), (105, 0.255, 627, 0.5), (105, 0.5, 627, 0), (105, 1, 627, 0)
  , (105, 0.5, 626, 0), (105, 0.75, 626, 0.5), (105, 1, 626, 1), (105, 7, 626, 1)
  , (649, 0.25, 648, 0.65), (649, 0.75, 107, 0.7)               -- up to 1.3 and 1.4
  , (682, 0, 694, -0.25), (682, 0.5, 694, -0.075), (682, 1, 694, 0.1)
  , (196, -2, 194, -2), (196, -0.5, 194, 0), (196, 1, 195, 1)
  , (80, 0, 100, 0), (80, 1, 100, 1)
  ]

main :: IO ()
main = do
  tally <- newIORef (0, 0)
  tableCases tally
  groupCases tally
  percentCases tally
  byteCases tally
  factCases tally
  drivenCases tally
  (n, bad) <- readIORef tally
  if bad == 0
    then putStrLn ("shape-table-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("shape-table-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure
