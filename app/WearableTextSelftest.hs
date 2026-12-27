{-# LANGUAGE OverloadedStrings #-}
-- | wearable-text-selftest (lane-AVATAR, 2026-12-22): Viewer.Avatar.Wearable, the text a shape is stored as. No grid,
-- no GPU. Exit 0 = every check PASS (the NEG checks included: each broken variant must be REJECTED by the same check
-- that the real code passes).
--
-- Two whole shape texts are written out here by hand. MODERN is what today's viewer writes: 142 numbers, that is the
-- 82 sliders, the male / female switch and the 59 numbers without a slider that belong to a shape. OLD has odd
-- spacing, CRLF, words nobody knows, other ways to write a number, no newline and a zero byte at the end.
--
-- 1. Lossless: read and printed again, both texts and many small variations of a short one give the same bytes.
--    NEG a: a printer that writes every line anew is right on MODERN and must fail on OLD.
-- 2. What is read: version, type, name, description, numbers; of an id that is there twice the last line counts.
-- 3. One changed number changes one line, for every number of both texts; a number that did not change changes nothing.
-- 4. A new number goes behind the last one and the count line says one more, compared byte for byte.
--    NEG b: a setter that forgets the count line must fail the same check.
-- 5. The name: one line changes, cleaned, at most 63 bytes.
-- 6. Broken and hostile texts give a reason. Most are one change away from a text that is read, and each cap has a
--    text just below it that is read.
-- 7. formatWeight against a table made by hand from the C++ of terse_F32_to_string.
-- 8. The numbers that follow a slider (Viewer.Avatar.ShapeTable.withDriven): MODERN's 56 lines without a slider say
--    what the curves make of its sliders, and an edit with them changes exactly the lines worked out by hand.
--    NEG c: the same edit without them.
-- 9. QuickCheck: random texts, random edits, random damage, random weights.
module Main (main) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (elemIndex)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
  ( Args(..), Gen, Testable, choose, elements, forAll, frequency, isSuccess, listOf, oneof, output
  , quickCheckWithResult, stdArgs, sublistOf, vectorOf )

import Viewer.Avatar.ShapeTable (shapeParam, withDriven)
import Viewer.Avatar.Wearable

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

quick :: Testable p => Tally -> String -> Int -> p -> IO ()
quick tally name n p = do
  r <- quickCheckWithResult stdArgs { maxSuccess = n, chatty = False } p
  check tally (name ++ " (" ++ show n ++ " cases)" ++ (if isSuccess r then "" else "\n" ++ output r)) (isSuccess r)

-- | Read a text for the checks that follow. A text that can't be read is a FAIL by itself.
reading :: Tally -> String -> ByteString -> (Wearable -> IO ()) -> IO ()
reading tally name text go = case parseWearable text of
  Right w  -> go w
  Left why -> check tally (name ++ " is read: " ++ why) False

-- ---------------------------------------------------------------------------
-- The texts
-- ---------------------------------------------------------------------------

-- | Lines, each with the given end.
textOf :: ByteString -> [ByteString] -> ByteString
textOf end = B.concat . map (<> end)

modern :: ByteString
modern = textOf "\n" (modernTop ++ modernRights ++ ["type 0", "parameters 142"] ++ modernParams ++ ["textures 0"])

modernTop, modernRights, modernParams :: [ByteString]
modernTop = ["LLWearable version 22", "Soft Curves (edit me)", "made by hand, nobody wears it"]
modernRights =
  [ "\tpermissions 0"
  , "\t{"
  , "\t\tbase_mask\t7fffffff"
  , "\t\towner_mask\t7fffffff"
  , "\t\tgroup_mask\t00000000"
  , "\t\teveryone_mask\t00000000"
  , "\t\tnext_owner_mask\t0008e000"
  , "\t\tcreator_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77"
  , "\t\towner_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77"
  , "\t\tlast_owner_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77"
  , "\t\tgroup_id\t00000000-0000-0000-0000-000000000000"
  , "\t}"
  , "\tsale_info\t0"
  , "\t{"
  , "\t\tsale_type\tnot"
  , "\t\tsale_price\t10"
  , "\t}"
  ]
modernParams =
  [ "1 .92", "2 .32", "4 -.09", "5 .5", "6 .15", "7 .02", "8 .6", "10 1.02", "11 .12"
  , "12 1.39", "13 .69", "14 -.08", "15 1.02", "17 .46", "18 -.22", "19 -.42", "20 .98", "21 .7"
  , "22 .71", "23 .14", "24 .74", "25 .4", "26 .25", "27 -.4", "28 0", "29 .52", "30 .52"
  , "32 0", "33 -.28", "34 -.11", "35 1.25", "36 -1.03", "37 -.26", "38 .46", "40 0", "80 0"
  , "100 0", "104 .33", "105 .36", "106 0", "107 .73", "151 .06", "152 0", "153 0", "155 .44"
  , "156 .33", "157 .33", "185 -.42", "186 .49", "187 .13", "188 0", "189 .36", "193 .68", "194 .96"
  , "195 .48", "196 .22", "505 .32", "506 .52", "507 .95", "515 1.52", "517 .28", "518 0", "626 0"
  , "627 .29", "629 .77", "630 0", "631 .54", "633 .69", "634 .69", "635 .69", "637 .69", "646 .49"
  , "647 .13", "648 0", "649 .76", "650 .62", "651 .33", "652 .39", "653 1.07", "655 -.17", "656 1.04"
  , "657 0", "658 .53", "659 .28", "660 -.96", "661 -.96", "662 .26", "663 .48", "664 0", "665 .32"
  , "675 .13", "676 -.34", "677 .68", "678 .24", "679 -.17", "680 -.17", "681 -.17", "682 .22", "683 -.08"
  , "684 .16", "685 .43", "686 -.84", "687 -.11", "688 -.11", "689 -.42", "690 .29", "691 -.11", "692 .36"
  , "693 -.46", "694 -.17", "695 -.11", "753 1.5", "756 .08", "758 .06", "759 .23", "760 1.26", "764 .62"
  , "765 .71", "767 -.16", "768 -.16", "769 .46", "770 .56", "772 .56", "773 .78", "794 0", "795 .34"
  , "796 1.81", "797 .06", "798 0", "799 .48", "841 .16", "842 .14", "843 0", "853 .16", "854 1.5"
  , "855 -.34", "879 .1", "880 -.65", "1103 0", "1104 0", "1105 0", "11001 0"
  ]

-- | OLD in its pieces, so an expected text can be put together around an edit.
old, oldTop, oldParams, oldRest :: ByteString
old = oldTop <> "parameters   82\r\n" <> oldParams <> oldRest
oldTop = textOf "\r\n"
  [ "LLWearable  version  22"
  , "Old  shape, 2005 "
  , "  first try | do not lose me"
  , "  permissions   0"
  , " {"
  , "\tcreator_mask\t7fffffff"
  , "\towner_mask 7fffffff"
  , "\tgroup_mask\t00000000"
  , "\teveryone_mask\t00000000"
  , "\tnext_owner_mask\t00082000"
  , "\tcreator_id\t1a2b3c4d-1111-2222-3333-444455556666"
  , "\towner_id  1a2b3c4d-1111-2222-3333-444455556666"
  , "\tmoon_phase\twaxing"
  , " }"
  , "\tsale_info 0"
  , " {"
  , "\tsale_type\tnot"
  , "\tsale_price\t10"
  , "\tperm_mask\t00082000"
  , " }"
  , "type   0"
  ]
oldParams = textOf "\r\n"
  [ "1 0.24", " 2   -0.460000", "4\t.09", "5 0.07  ", "\t6\t-0.2", "7  -.1"
  , "8 1.34", "10 2.10", " 11   1.030000", "12\t.17", "13 0.81  ", "\t14\t-0.1"
  , "15  -.15", "17 -.34", "18 -0.64", " 19   0.820000", "20\t1.16", "21 1.01  "
  , "\t22\t0.8", "23  -.11", "24 -.42", "25 0.64", " 27   0.530000", "33\t1.37"
  , "34 1.24  ", "\t35\t-0.7", "36  .14", "37 .83", "38 1e-005", " 80   1.000000"
  , "105\t.47", "155 -0.7  ", "\t157\t0.9", "185  .73", "193 .55", "196 -1.10"
  , " 505   0.910000", "506\t.29", "507 1.59  ", "\t515\t2.4", "517  .26", "518 .45"
  , "629 0.60", " 637   0.430000", "646\t-.93", "647 -0.04  ", "\t649\t0.8", "650  -1.19"
  , "652 .05", "653 0.88", " 656   -0.880000", "659\t.53", "662 0.47  ", "\t663\t-0.6"
  , "664  1.29", "665 -1.22", "675 -0.05", " 676   -0.390000", "678\t.63", "682 0.28  "
  , "\t683\t-0.2", "684  .9", "685 .01", "690 0.56", " 692   0.810000", "693\t-.8"
  , "753 -0.28  ", "\t756\t-0.5", "758  .8", "759 .54", "760 -0.44", " 764   0.060000"
  , "765\t.2", "769 0.46  ", "\t773\t0.0", "795  .7", "796 2.65", "799 0.95"
  , " 841   0.470000", "842\t.92", "879 -0.45  ", "\t880\t-0.6"
  ]
oldRest = "textures  0\r\nsaved with viewer 1.4\0"

-- | A short text whose lines all differ, for the cases that change one of them.
short :: [ByteString]
short =
  [ "LLWearable version 22", "Tiny", "a short one"
  , "permissions 0", " {", "\tbase_mask 7fffffff", " }"
  , "sale_info 0", "  {", "\tsale_type not", "  }"
  , "type 0"
  , "parameters 2", "33 .5", "34 -.25"
  , "textures 1", "3 " <> pictureId
  ]

pictureId :: ByteString
pictureId = "c228d1cf-4b5d-4ba8-84f4-899a0796aa97"

shortText :: ByteString
shortText = textOf "\n" short

-- | The short text with one line replaced by others.
swap :: ByteString -> [ByteString] -> ByteString
swap line new = textOf "\n" (concatMap (\l -> if l == line then new else [l]) short)

-- | The short text without some of its lines.
without :: [ByteString] -> ByteString
without gone = textOf "\n" (filter (`notElem` gone) short)

-- | The short text with this many parameters, or this many textures.
withParams, withTextures :: Int -> ByteString
withParams n = textOf "\n" $
  takeWhile (/= "parameters 2") short ++ ["parameters " <> shown n] ++ [ shown k <> " .5" | k <- [1 .. n] ] ++ ["textures 0"]
withTextures n = textOf "\n" $
  takeWhile (/= "textures 1") short ++ ["textures " <> shown n] ++ replicate n ("3 " <> pictureId)

shown :: Int -> ByteString
shown = B8.pack . show

-- ---------------------------------------------------------------------------
-- 1. Lossless
-- ---------------------------------------------------------------------------

-- | The check of part 1: this printer gives back the bytes that were read.
keeps :: (Wearable -> ByteString) -> ByteString -> Bool
keeps printer text = fmap printer (parseWearable text) == Right text

-- | NEG a: a printer that writes every line anew in the form of today's viewer.
rewriteAll :: Wearable -> ByteString
rewriteAll w = textOf "\n" $
  ["LLWearable version " <> shown (wearableVersion w), wearableName w, wearableDescription w]
    ++ modernRights
    ++ ["type " <> shown (wearableType w), "parameters " <> shown (IM.size numbers)]
    ++ [ shown k <> " " <> formatWeight v | (k, v) <- IM.toAscList numbers ]
    ++ ["textures 0"]
  where
    numbers = wearableParams w

losslessCases :: Tally -> IO ()
losslessCases tally = do
  same tally "lossless: MODERN" (Right modern) (fmap printWearable (parseWearable modern))
  same tally "lossless: OLD (odd spacing, CRLF, unknown words, zero byte, no newline at the end)"
    (Right old) (fmap printWearable (parseWearable old))
  check tally "lossless NEG a: the printer that writes every line anew is right on MODERN" (keeps rewriteAll modern)
  check tally "lossless NEG a: the same check REJECTS it on OLD" (not (keeps rewriteAll old))
  mapM_ (\(name, text) -> check tally ("lossless: " ++ name) (keeps printWearable text))
    [ ("the short text", shortText)
    , ("no newline at the end", B.take (B.length shortText - 1) shortText)
    , ("a zero byte at the end", shortText <> "\0")
    , ("zero byte, newline, zero byte at the end", shortText <> "\0\n\0")
    , ("CRLF", textOf "\r\n" short)
    , ("CRLF with an empty line in front of every line but the name and the description",
        B.concat [ (if l `elem` ["Tiny", "a short one"] then "" else "\r\n") <> l <> "\r\n" | l <- short ])
    , ("empty lines between the parameters", swap "34 -.25" ["", "", "34 -.25", ""])
    , ("empty name and description", textOf "\n" ("LLWearable version 22" : "" : "" : drop 3 short))
    , ("format version 3", swap "LLWearable version 22" ["LLWearable version 3"])
    , ("format version 24, which Linden's reader takes too", swap "LLWearable version 22" ["LLWearable version 24"])
    , ("a skin", swap "type 0" ["type 1"])
    , ("words behind the numbers", swap "33 .5" ["33 .5 was .7 before"])
    , ("words nobody knows in the permissions", swap "\tbase_mask 7fffffff" ["\tmoon", "", "\tsun up {"])
    , ("words nobody knows in the sale info", swap "\tsale_type not" ["\tperm_mask 0", "", "\tsale_kind }"])
    , ("lines nobody knows after the textures", shortText <> "extra 1\n\nmore\n")
    , ("a picture id in the old form without the last dash",
        swap ("3 " <> pictureId) ["3 " <> B.take 23 pictureId <> B.drop 24 pictureId])
    , ("no parameters at all", withParams 0)
    , ("an id twice", swap "34 -.25" ["33 -.25"])
    , ("1000 parameters, the most there can be", withParams 1000)
    , ("100 textures, the most there can be", withTextures 100)
    , ("a name of 2047 bytes, the longest line there can be", swap "Tiny" [B8.replicate 2047 'n'])
    , ("a weight with 64 digits", swap "33 .5" ["33 ." <> B8.replicate 64 '1'])
    , ("64 KiB in all, the most there can be", shortText <> B8.replicate (65536 - B.length shortText) 'x')
    ]

-- ---------------------------------------------------------------------------
-- 2. What is read
-- ---------------------------------------------------------------------------

readCases :: Tally -> IO ()
readCases tally = do
  reading tally "MODERN" modern $ \w -> do
    same tally "read MODERN: version, type, name, description"
      (22, 0, "Soft Curves (edit me)", "made by hand, nobody wears it")
      (wearableVersion w, wearableType w, wearableName w, wearableDescription w)
    same tally "read MODERN: 142 numbers" 142 (IM.size (wearableParams w))
    same tally "read MODERN: some of them, by hand"
      [Just 0.92, Just (-0.09), Just 0, Just (-0.28), Just (-1.03), Just 0, Just 1.52, Just (-0.65), Just 0, Nothing]
      (map (`IM.lookup` wearableParams w) [1, 4, 28, 33, 36, 80, 515, 880, 11001, 3])
  reading tally "OLD" old $ \w -> do
    same tally "read OLD: version, type, name, description (their spaces stay, the carriage return does not)"
      (22, 0, "Old  shape, 2005 ", "  first try | do not lose me")
      (wearableVersion w, wearableType w, wearableName w, wearableDescription w)
    same tally "read OLD: 82 numbers" 82 (IM.size (wearableParams w))
    same tally "read OLD: some of them, by hand, in all the ways they are written"
      [ Just 0.24, Just (-0.46), Just 0.09, Just 0.07, Just (-0.2), Just (-0.1), Just 1.03, Just 1.0e-5, Just 1
      , Just 0, Just (-0.6) ]
      (map (`IM.lookup` wearableParams w) [1, 2, 4, 5, 6, 7, 11, 38, 80, 773, 880])
  same tally "read: of an id that is there twice the last line counts, as in Linden's reader"
    (Right (IM.fromList [(33, -0.25)])) (fmap wearableParams (parseWearable (swap "34 -.25" ["33 -.25"])))
  same tally "read: the type of a skin" (Right 1) (fmap wearableType (parseWearable (swap "type 0" ["type 1"])))

-- ---------------------------------------------------------------------------
-- 3. One number, one line
-- ---------------------------------------------------------------------------

-- | The lines that differ, with their numbers from 1. Nothing when there are more or fewer lines than before.
changed :: ByteString -> ByteString -> Maybe [(Int, ByteString, ByteString)]
changed before after
  | length xs /= length ys = Nothing
  | otherwise              = Just [ (n, x, y) | (n, x, y) <- zip3 [1 ..] xs ys, x /= y ]
  where
    xs = B8.split '\n' before
    ys = B8.split '\n' after

-- | Where a line stands in a text, from 1; 0 when it is not there.
lineOf :: ByteString -> ByteString -> Int
lineOf line text = maybe 0 (+ 1) (elemIndex line (B8.split '\n' text))

oneLineCases :: Tally -> IO ()
oneLineCases tally = do
  mapM_ perText [("MODERN", modern), ("OLD", old)]
  mapM_ byHand
    [ ("MODERN", modern, 33, 0.75, "33 -.28", "33 .75")
    , ("MODERN", modern, 11001, -0.1, "11001 0", "11001 -.1")
    , ("OLD, its spaces stay", old, 11, -0.5, " 11   1.030000\r", " 11   -.5\r")
    , ("OLD, spaces behind the number stay", old, 5, 1, "5 0.07  \r", "5 1  \r")
    , ("OLD, tabs stay", old, 6, 0, "\t6\t-0.2\r", "\t6\t0\r")
    ]
  reading tally "a text with an id twice" twice $ \w ->
    same tally "edit: of an id that is there twice the last line changes, the one that counts"
      (swap "34 -.25" ["33 .4"]) (printWearable (setWearableParams (IM.singleton 33 0.4) w))
  reading tally "words behind a number" wordy $ \w ->
    same tally "edit: words behind the number stay"
      (swap "33 .5" ["33 -.5 was .7 before"]) (printWearable (setWearableParams (IM.singleton 33 (-0.5)) w))
  where
    twice = swap "34 -.25" ["33 .9"]
    wordy = swap "33 .5" ["33 .5 was .7 before"]
    byHand (name, text, k, v, was, now) = reading tally name text $ \w ->
      same tally ("edit " ++ name ++ ": number " ++ show k ++ " changes exactly this line")
        (Just [(lineOf was text, was, now)]) (changed text (printWearable (setWearableParams (IM.singleton k v) w)))
    perText (name, text) = reading tally name text $ \w -> do
      let numbers = wearableParams w
          one k v = changed text (printWearable (setWearableParams (IM.singleton k (v + 0.37)) w))
      check tally ("edit " ++ name ++ ": each of its " ++ show (IM.size numbers) ++ " numbers, changed alone, changes one line")
        (IM.size numbers > 80 && and [ fmap length (one k v) == Just 1 | (k, v) <- IM.toList numbers ])
      same tally ("edit " ++ name ++ ": all its own numbers set again change no byte")
        text (printWearable (setWearableParams numbers w))
      same tally ("edit " ++ name ++ ": weights that are no finite number change no byte")
        text (printWearable (setWearableParams (IM.fromList [(33, 0 / 0), (34, 1 / 0), (35, -1 / 0), (9999, 0 / 0)]) w))
      same tally ("edit " ++ name ++ ": an empty edit changes no byte") text (printWearable (setWearableParams IM.empty w))

-- ---------------------------------------------------------------------------
-- 4. New numbers
-- ---------------------------------------------------------------------------

-- | The check of part 4: the count line says one more than before, and the text reads back with the new number.
addedWell :: Int -> Float -> ByteString -> ByteString -> Bool
addedWell k v before after =
  countOf before /= Nothing
    && countOf after == fmap (+ 1) (countOf before)
    && fmap (IM.lookup k . wearableParams) (parseWearable after) == Right (Just v)

-- | The number on the count line.
countOf :: ByteString -> Maybe Int
countOf text = case [ rest | l <- B8.split '\n' text, Just rest <- [B.stripPrefix "parameters" l] ] of
  [rest] -> fmap fst (B8.readInt (B8.dropWhile (== ' ') rest))
  _      -> Nothing

-- | NEG b: a setter that adds the line and forgets the count.
addForgetful :: Int -> Float -> ByteString -> ByteString
addForgetful k v text = front <> shown k <> " " <> formatWeight v <> "\r\n" <> behind
  where
    (front, behind) = B.breakSubstring "textures" text

newNumberCases :: Tally -> IO ()
newNumberCases tally = do
  reading tally "OLD" old $ \w -> do
    let added = printWearable (setWearableParams (IM.singleton 11001 0.25) w)
    same tally "new number: behind the last one, the count goes from 82 to 83, every other byte stays"
      (oldTop <> "parameters   83\r\n" <> oldParams <> "11001 .25\r\n" <> oldRest) added
    check tally "new number: the count line is right and the text reads back" (addedWell 11001 0.25 old added)
    check tally "new number NEG b: the same check REJECTS a setter that forgets the count line"
      (not (addedWell 11001 0.25 old (addForgetful 11001 0.25 old)))
    same tally "new numbers: two of them and one that is there, in one edit"
      (oldTop <> "parameters   84\r\n" <> replaced <> "26 -.1\r\n11001 1.5\r\n" <> oldRest)
      (printWearable (setWearableParams (IM.fromList [(11001, 1.5), (880, 0.3), (26, -0.1)]) w))
  reading tally "a text without numbers" (withParams 0) $ \w ->
    same tally "new number: the first one of a text"
      (textOf "\n" (takeWhile (/= "parameters 2") short ++ ["parameters 1", "33 .5", "textures 0"]))
      (printWearable (setWearableParams (IM.singleton 33 0.5) w))
  reading tally "a text with 1000 numbers" (withParams 1000) $ \w -> do
    same tally "new number: one more than 1000 would make the text unreadable, so nothing changes"
      (withParams 1000) (printWearable (setWearableParams (IM.singleton 1001 0.5) w))
    check tally "new number: with 1000 in the text, one that is there can still change"
      (fmap length (changed (withParams 1000) (printWearable (setWearableParams (IM.singleton 1000 0.7) w))) == Just 1)
  where
    -- The numbers of OLD with a new weight on the last line.
    replaced = B.take (B.length oldParams - B.length "\t880\t-0.6\r\n") oldParams <> "\t880\t.3\r\n"

-- ---------------------------------------------------------------------------
-- 5. The name
-- ---------------------------------------------------------------------------

nameCases :: Tally -> IO ()
nameCases tally = do
  reading tally "MODERN" modern $ \w -> do
    same tally "name MODERN: only line 2 changes" (Just [(2, "Soft Curves (edit me)", "My new name")])
      (changed modern (printWearable (setWearableName "My new name" w)))
    mapM_ (\(given, want) -> same tally ("name: " ++ show given ++ " is kept as " ++ show want) want
                                  (wearableName (setWearableName given w)))
      [ ("  two  words  ", "two  words")
      , ("a|b", "a b")
      , ("tab\there, new\nline, return\r", "tab here, new line, return")
      , ("zero\0byte", "zero byte")
      , ("K\195\182rper", "K  rper")
      , ("delete\DEL!", "delete !")
      , (B8.replicate 80 'n', B8.replicate 63 'n')
      , (B8.replicate 62 'n' <> " tail", B8.replicate 62 'n' <> " ")
      ]
    mapM_ (\given -> same tally ("name: " ++ show given ++ " leaves nothing, so the old name stays") modern
                       (printWearable (setWearableName given w)))
      ["", "   ", "\n", "|\t|"]
    same tally "name: the same name again changes no byte" modern (printWearable (setWearableName (wearableName w) w))
  reading tally "OLD" old $ \w ->
    same tally "name OLD: only line 2 changes, its carriage return stays"
      (Just [(2, "Old  shape, 2005 \r", "My new name\r")]) (changed old (printWearable (setWearableName "My new name" w)))

-- ---------------------------------------------------------------------------
-- 6. Broken and hostile texts
-- ---------------------------------------------------------------------------

refused :: Tally -> (String, ByteString) -> IO ()
refused tally (name, text) = case parseWearable text of
  Left why -> check tally ("refused: " ++ name ++ " -> " ++ why) (not (null why))
  Right _  -> check tally ("refused: " ++ name) False

hostileCases :: Tally -> IO ()
hostileCases tally = mapM_ (refused tally)
  [ ("nothing at all", "")
  , ("only newlines", "\n\n\n")
  , ("only zero bytes", "\0\0\0\0")
  , ("the start of a picture file", "\255\216\255\224\0\16JFIF\0")
  , ("the text in UTF-16", B.concatMap (\b -> B.pack [b, 0]) shortText)
  , ("another first word", swap "LLWearable version 22" ["LLwearable version 22"])
  , ("no version number", swap "LLWearable version 22" ["LLWearable version"])
  , ("a version from the future", swap "LLWearable version 22" ["LLWearable version 23"])
  , ("version 0", swap "LLWearable version 22" ["LLWearable version 0"])
  , ("a version below zero", swap "LLWearable version 22" ["LLWearable version -22"])
  , ("cut off in the first line", "LLWearable version 22")
  , ("cut off after the first line", textOf "\n" (take 1 short))
  , ("cut off after the name", textOf "\n" (take 2 short))
  , ("cut off after the description", textOf "\n" (take 3 short))
  , ("no permissions", without ["permissions 0", " {", "\tbase_mask 7fffffff", " }"])
  , ("permissions of a kind nobody knows", swap "permissions 0" ["permissions 1"])
  , ("permissions that never end", without [" }"])
  , ("cut off in the permissions", textOf "\n" (take 5 short))
  , ("no sale info", without ["sale_info 0", "  {", "\tsale_type not", "  }"])
  , ("sale info that never ends", without ["  }"])
  , ("no type", without ["type 0"])
  , ("a type below zero", swap "type 0" ["type -1"])
  , ("a type nobody knows", swap "type 0" ["type 17"])
  , ("a type in words", swap "type 0" ["type shape"])
  , ("no parameters line", without ["parameters 2"])
  , ("no parameters block", without ["parameters 2", "33 .5", "34 -.25"])
  , ("a parameters line without a number", swap "parameters 2" ["parameters"])
  , ("fewer than no parameters", swap "parameters 2" ["parameters -2"])
  , ("a count that is too high", swap "parameters 2" ["parameters 3"])
  , ("a count that is too low", swap "parameters 2" ["parameters 1"])
  , ("a count beyond every number", swap "parameters 2" ["parameters 99999999999999999999999999"])
  , ("1001 parameters", withParams 1001)
  , ("a parameter without a weight", swap "33 .5" ["33"])
  , ("a parameter without an id", swap "33 .5" [".5"])
  , ("an id glued to its weight", swap "33 .5" ["33.5"])
  , ("an id that is a word", swap "33 .5" ["abc .5"])
  , ("an id beyond 32 bits", swap "33 .5" ["99999999999 .5"])
  , ("a weight that is a word", swap "33 .5" ["33 abc"])
  , ("a weight nan", swap "33 .5" ["33 nan"])
  , ("a weight inf", swap "33 .5" ["33 -inf"])
  , ("a weight in hex", swap "33 .5" ["33 0x10"])
  , ("a weight with two points", swap "33 .5" ["33 .5.5"])
  , ("a weight that is only a point", swap "33 .5" ["33 ."])
  , ("a weight that is only a minus", swap "33 .5" ["33 -"])
  , ("a weight with half an exponent", swap "33 .5" ["33 1e"])
  , ("a weight too big for a Float", swap "33 .5" ["33 1e39"])
  , ("a weight with an exponent made to cost time", swap "33 .5" ["33 1e999999999"])
  , ("a weight with 65 digits", swap "33 .5" ["33 ." <> B8.replicate 65 '1'])
  , ("no textures line", without ["textures 1", "3 " <> pictureId])
  , ("fewer than no textures", swap "textures 1" ["textures -1"])
  , ("a texture count that is too high", swap "textures 1" ["textures 2"])
  , ("a texture count that is too low", swap "textures 1" ["textures 0"])
  , ("101 textures", withTextures 101)
  , ("a texture without a picture id", swap ("3 " <> pictureId) ["3"])
  , ("a picture id with a wrong letter", swap ("3 " <> pictureId) ["3 g" <> B.drop 1 pictureId])
  , ("a picture id that is too short", swap ("3 " <> pictureId) ["3 " <> B.drop 1 pictureId])
  , ("a texture place nobody knows", swap ("3 " <> pictureId) ["45 " <> pictureId])
  , ("a texture place below zero", swap ("3 " <> pictureId) ["-1 " <> pictureId])
  , ("a name of 2048 bytes", swap "Tiny" [B8.replicate 2048 'n'])
  , ("a parameter line of 2048 bytes", swap "33 .5" ["33 .5" <> B8.replicate 2043 ' '])
  , ("one byte more than 64 KiB", shortText <> B8.replicate (65537 - B.length shortText) 'x')
  ]

-- ---------------------------------------------------------------------------
-- 7. How a weight is written
-- ---------------------------------------------------------------------------

-- | By hand from terse_F32_to_string: "%.2f", then the zeros at the end go, then a point at the end goes; when there
-- was no point at the end, a zero in front of the point goes.
weightTable :: [(Float, ByteString)]
weightTable =
  -- The examples in the comments of the C++.
  [ (1.2, "1.2"), (24, "24"), (-0.59, "-.59"), (0.59, ".59")
  -- Whole numbers: the zeros in front of the point are not touched.
  , (0, "0"), (1, "1"), (-1, "-1"), (10, "10"), (100, "100"), (-20, "-20")
  -- One and two decimals.
  , (0.5, ".5"), (-0.5, "-.5"), (0.05, ".05"), (-0.05, "-.05"), (2.25, "2.25"), (-2.3, "-2.3"), (10.5, "10.5")
  , (-10.05, "-10.05")
  -- Rounding.
  , (0.333333, ".33"), (0.666667, ".67"), (9.999, "10"), (0.995, "1"), (1.005, "1"), (-1.999, "-2")
  -- Almost nothing, and nothing with a minus.
  , (0.004, "0"), (-0.004, "-0"), (-0.0, "-0")
  -- Exact ties go to the even digit.
  , (0.125, ".12"), (0.375, ".38"), (-0.625, "-.62")
  -- Huge numbers keep all their digits.
  , (1000000, "1000000"), (16777216, "16777216"), (1.0e20, "100000002004087734272")
  , (3.4028235e38, "340282346638528859811704183484516925440")
  -- What is no finite number is ours to decide: digits, never a word.
  , (0 / 0, "0"), (1 / 0, "340282346638528859811704183484516925440")
  , (-1 / 0, "-340282346638528859811704183484516925440")
  ]

weightCases :: Tally -> IO ()
weightCases tally =
  mapM_ (\(f, want) -> same tally ("weight " ++ show f ++ " is written " ++ B8.unpack want) want (formatWeight f)) weightTable

-- ---------------------------------------------------------------------------
-- 8. The numbers that follow a slider
-- ---------------------------------------------------------------------------

drivenCases :: Tally -> IO ()
drivenCases tally = reading tally "MODERN" modern $ \w -> do
  let numbers = wearableParams w
      sliders = IM.filterWithKey (\k _ -> not (null (shapeParam k))) numbers
      alone   = IM.filterWithKey (\k _ -> k `elem` [1103, 1104, 1105]) numbers   -- physics numbers, they follow nothing
      edit ws = changed modern (printWearable (setWearableParams ws w))
      wanted lns = Just [ (lineOf was modern, was, now) | (was, now) <- lns ]
      breasts = wanted [("105 .36", "105 .8"), ("626 0", "626 .6"), ("627 .29", "627 0")]
  same tally "driven MODERN: its 56 lines without a slider say what the curves make of its 83 sliders"
    (IM.map formatWeight numbers) (IM.map formatWeight (withDriven sliders `IM.union` alone))
  same tally "driven MODERN: Breast Size to .8 changes its line and the lines of 626 and 627; 843 stays at 0"
    breasts (edit (withDriven (IM.singleton 105 0.8)))
  check tally "driven NEG c: the same edit without them leaves old lines behind and is REJECTED"
    (edit (IM.singleton 105 0.8) /= breasts)
  same tally "driven MODERN: the switch to male changes its line and the four that follow it"
    (wanted [("32 0", "32 1"), ("40 0", "40 1"), ("80 0", "80 1"), ("100 0", "100 1"), ("153 0", "153 1")])
    (edit (withDriven (IM.singleton 80 1)))

-- ---------------------------------------------------------------------------
-- 9. QuickCheck
-- ---------------------------------------------------------------------------

-- | A text some viewer could have written, and the numbers in it.
data Made = Made ByteString [(Int, Float)]
  deriving Show

genMade :: Gen Made
genMade = do
  end      <- elements ["\n", "\r\n"]
  gap      <- elements [" ", "  ", "\t", " \t "]
  blank    <- elements ["", end, end <> end]
  name     <- genWords
  desc     <- genWords
  unknown  <- elements [[], ["\tmoon_phase\twaxing"], ["\tgroup_owned 1", "\tx", ""]]
  kind     <- choose (0, 16)
  howMany  <- choose (0, 40)
  rows     <- vectorOf howMany (genRow end)
  pictures <- choose (0, 3)
  rest     <- elements ["", "\0", end, "left over", end <> "\0"]
  let front = [ blank, "LLWearable", gap, "version", gap, "22", end, name, end, desc, end ]
      rights = [ blank, gap, "permissions", gap, "0", end, "\t{", end ] ++ map (<> end) unknown
                 ++ [ "\t}", end, blank, "\tsale_info\t0", end, "{", end, "\tsale_type\tnot", end, "}", end ]
      numbers = [ blank, "type", gap, shown kind, end, blank, "parameters", gap, shown (length rows), end ] ++ map fst rows
      textures = [ blank, "textures", gap, shown pictures, end ]
                   ++ concat [ [shown n, gap, pictureId, end] | n <- [1 .. pictures] ]
  pure (Made (B.concat (front ++ rights ++ numbers ++ textures ++ [rest])) (map snd rows))

genWords :: Gen ByteString
genWords = B8.pack <$> listOf (elements "abcXYZ 0189._-|{}()\t\195")

genRow :: ByteString -> Gen (ByteString, (Int, Float))
genRow end = do
  k           <- frequency [(6, choose (1, 900)), (1, elements [0, 11001, 2147483647])]
  (written, v) <- genWeight
  blank       <- frequency [(8, pure ""), (1, pure end)]
  front       <- elements ["", "", " ", "\t"]
  gap         <- elements [" ", "   ", "\t"]
  behind      <- elements ["", "", "  ", " was 3"]
  pure (B.concat [blank, front, shown k, gap, written, behind, end], (k, v))

-- | A number of hundredths in one of the ways viewers have written it, and its value.
genWeight :: Gen (ByteString, Float)
genWeight = do
  h <- choose (-450, 450 :: Int)
  let (u, c) = abs h `quotRem` 100
      cents = (if c < 10 then "0" else "") ++ show c
  written <- elements
    [ show u ++ "." ++ cents
    , show u ++ "." ++ cents ++ "0000"
    , (if u == 0 then "" else show u) ++ "." ++ cents
    , show (abs h) ++ "e-2"
    , show (abs h) ++ "E-002"
    ]
  pure (B8.pack ((if h < 0 then "-" else "") ++ written), fromIntegral h / 100)

-- | A text and the numbers to set in it: some that are there, some that are not.
genEdit :: Gen (Made, [(Int, Float)])
genEdit = do
  made@(Made _ numbers) <- genMade
  there   <- sublistOf (map fst numbers)
  others  <- listOf (choose (1, 1200))
  weights <- vectorOf (length there + length others) (choose (-5, 5))
  pure (made, zip (there ++ others) weights)

-- | One of the texts of this file after one to three random cuts, copies or insertions.
genBroken :: Gen ByteString
genBroken = do
  start <- elements [modern, old, shortText]
  times <- choose (1, 3 :: Int)
  damage times start
  where
    damage :: Int -> ByteString -> Gen ByteString
    damage 0 text = pure text
    damage n text = do
      at   <- choose (0, B.length text)
      len  <- choose (0, 40)
      junk <- B.pack <$> listOf (frequency [(3, elements [0, 9, 10, 13, 32, 45, 46, 48, 57, 125]), (1, choose (0, 255))])
      let (a, b) = B.splitAt at text
      next <- elements [a, b, a <> B.drop len b, a <> junk <> b, a <> B.take len b <> b, a <> junk <> B.drop len b]
      damage (n - 1) next

losslessMade :: Made -> Bool
losslessMade (Made text numbers) = case parseWearable text of
  Left _  -> False
  Right w -> printWearable w == text && wearableParams w == IM.fromList numbers

-- | The numbers that were set read back within what two decimals can hold, all others are as before, and the printed
-- text says the same when it is read again.
readsBack :: (Made, [(Int, Float)]) -> Bool
readsBack (Made text _, asked) = case parseWearable text of
  Left _  -> False
  Right w ->
    let wanted = IM.fromList asked
        edited = setWearableParams wanted w
        now    = wearableParams edited
        near k v = maybe False (\x -> abs (x - v) <= 0.00501) (IM.lookup k now)
    in and [ near k v | (k, v) <- IM.toList wanted ]
         && IM.difference now wanted == IM.difference (wearableParams w) wanted
         && fmap wearableParams (parseWearable (printWearable edited)) == Right now

-- | Whatever comes in: a reason, or a wearable that prints as the very same bytes.
neverWorse :: ByteString -> Bool
neverWorse text = case parseWearable text of
  Left why -> not (null why) && length why < 300
  Right w  -> printWearable w == text && IM.size (wearableParams w) <= 1000

-- | The C++ of terse_F32_to_string, step by step, on the text its "%.2f" gives.
terse :: Float -> String
terse f = case dropWhile (== '0') (reverse twoDecimals) of
  '.' : r -> reverse r
  r       -> case reverse r of
    '-' : '0' : t -> '-' : t
    '0' : t       -> t
    t             -> t
  where
    (u, c) = (round (abs (toRational f) * 100) :: Integer) `quotRem` 100
    twoDecimals = (if f < 0 || isNegativeZero f then "-" else "") ++ show u ++ "." ++ (if c < 10 then "0" else "") ++ show c

genFloat :: Gen Float
genFloat = oneof
  [ choose (-5, 5)
  , choose (-0.02, 0.02)
  , (\n -> fromIntegral n / 8) <$> choose (-4000, 4000 :: Int)
  , (\n -> fromIntegral n / 100) <$> choose (-4000, 4000 :: Int)
  , choose (-1.0e9, 1.0e9)
  ]

quickCases :: Tally -> IO ()
quickCases tally = do
  quick tally "random texts come out as they came in, and their numbers are read right" 2000 (forAll genMade losslessMade)
  quick tally "random edits read back within two decimals and change nothing else" 2000 (forAll genEdit readsBack)
  quick tally "random damage gives a reason or the same bytes, never a crash" 5000 (forAll genBroken neverWorse)
  quick tally "random weights are written as the C++ steps write them" 5000
    (forAll genFloat (\f -> formatWeight f == B8.pack (terse f)))

main :: IO ()
main = do
  tally <- newIORef (0, 0)
  losslessCases tally
  readCases tally
  oneLineCases tally
  newNumberCases tally
  nameCases tally
  hostileCases tally
  weightCases tally
  drivenCases tally
  quickCases tally
  (n, bad) <- readIORef tally
  if bad == 0
    then putStrLn ("wearable-text-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("wearable-text-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure
