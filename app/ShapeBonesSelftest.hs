-- | shape-bones-selftest (lane-AVATAR 2026-12-22): from the slider bytes of an AvatarAppearance to the bones and volumes
-- of the body ('decodeVisualParams'), against numbers worked out from Linden's own table and rules. No grid, no GPU, no
-- file is read.
--
-- The numbers under "Data" come from LocalDir/spec_tools/notes/shape (bones_model.py and its files
-- for_avatar/bones_in.tsv, bones_out.tsv): avatar_lad.xml (Copyright Linden Research, Inc.) put through the rules in the
-- source of the Second Life viewer, commit 6ecec638, by a program that shares nothing with ours. The last four avatars
-- come from the same program (LocalDir/avatar_tools/work/h7/more_avatars.py). make_test.py in that folder writes
-- the data part of this file.
--
-- 1. A number that belongs to one sex leaves the other sex alone (male_breast_0 to female_package_2) and counts for its
--    own (male_own_numbers, female_own_numbers).
-- 2. A value closer to 0 than one byte step is 0 (every avatar has sliders at 0, and those are sent as the byte below 0).
--    A value of one step or more is not (male_just_above_0, female_just_below_0).
-- Every joint of the skeleton is compared. One that a table does not name must not move.
-- Negative controls in every run: the bytes with the other sex must miss their table, and one number of a table that is
-- off by 0.001 must be found, whichever it is.
module Main (main) where

import Control.Monad (forM_, unless)
import Data.Char (digitToInt, isHexDigit)
import Data.IORef
import Data.List (intercalate, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Vector as V
import Data.Word (Word8)
import Linear (V3(..))
import Numeric (showFFloat)
import System.Exit (exitFailure, exitSuccess)
import Text.Read (readMaybe)

import Viewer.Skeleton (JointDef(..), defaultSkeleton)
import Viewer.VisualParams (AvatarDistortions(..), decodeVisualParams)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

data Tally = Tally { tRan :: IORef Int, tFail :: IORef Int }

-- | The detail is printed for a FAIL only.
check :: Tally -> String -> Bool -> String -> IO ()
check t name ok detail = do
  putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name ++ (if ok || null detail then "" else "  [" ++ detail ++ "]"))
  modifyIORef' (tRan t) (+ 1)
  unless ok (modifyIORef' (tFail t) (+ 1))

-- ---------------------------------------------------------------------------
-- Avatars and tables
-- ---------------------------------------------------------------------------

-- | What is added to a joint: scale x, y, z, then place x, y, z.
type Six = [Float]

-- | The joints that move. A joint that is not in it has six zeros.
type Table = Map.Map String Six

data Avatar = Avatar
  { avName  :: String
  , avMale  :: Bool
  , avTable :: [String]   -- name and six numbers in millionths, again and again
  , avHex   :: [String]   -- the slider bytes in the order of the message, two hex digits each
  }

-- | Anything that is not a pair of hex digits ends the list, so the length shows a damaged text.
hexBytes :: String -> [Word8]
hexBytes (a : b : rest)
  | isHexDigit a && isHexDigit b = fromIntegral (digitToInt a * 16 + digitToInt b) : hexBytes rest
hexBytes _ = []

avBytes :: Avatar -> [Word8]
avBytes = hexBytes . concat . avHex

-- | Nothing for a damaged table: a number that can't be read, a joint without its six numbers or a joint named twice.
readTable :: [String] -> Maybe Table
readTable = go Map.empty . concatMap words
  where
    go done [] = Just done
    go done (name : rest) = do
      let (numbers, more) = splitAt 6 rest
      six <- traverse millionths numbers
      if length six == 6 && Map.notMember name done then go (Map.insert name six done) more else Nothing
    millionths w = fmap (\n -> fromIntegral n / 1000000) (readMaybe w :: Maybe Int)

tableOf :: Avatar -> Table
tableOf = fromMaybe Map.empty . readTable . avTable

-- | Place of number 80, the sex, in the message.
sexIndex :: Int
sexIndex = 31

sexByte :: Bool -> Word8
sexByte male = if male then 255 else 0

-- ---------------------------------------------------------------------------
-- The comparison
-- ---------------------------------------------------------------------------

-- | What our decoder adds to each joint of the skeleton.
ours :: [Word8] -> [(String, Six)]
ours bytes = zipWith3 row (V.toList defaultSkeleton) (V.toList (adScales d)) (V.toList (adOffsets d))
  where
    d = decodeVisualParams bytes
    row j (V3 a b c) (V3 x y z) = (jdName j, [a, b, c, x, y, z])

-- | One number that is off: the joint, which of the six, ours, Linden's.
data Off = Off String String Float Float

gap :: Off -> Float
gap (Off _ _ a b)
  | isNaN d   = 1 / 0
  | otherwise = d
  where d = abs (a - b)

tolerance :: Float
tolerance = 0.00002

-- | The joints that differ from a table, each with its worst number, the worst joint first.
differences :: Table -> [(String, Six)] -> [Off]
differences table got = worstFirst (concatMap joint (got ++ unknown))
  where
    joint (name, six) =
      take 1 (worstFirst [ o | o <- zipWith3 (Off name) places six (Map.findWithDefault still name table), gap o > tolerance ])
    still = [0, 0, 0, 0, 0, 0]
    -- Joints of the table that the skeleton does not have.
    unknown = [ (name, replicate 6 (0 / 0)) | name <- Map.keys (table `Map.difference` Map.fromList got) ]
    worstFirst = sortOn (negate . gap)
    places = ["scale x", "scale y", "scale z", "place x", "place y", "place z"]

showOff :: Off -> String
showOff (Off name place a b) = name ++ " " ++ place ++ ": ours " ++ six a ++ ", Linden " ++ six b
  where six v = showFFloat (Just 6) v ""

-- ---------------------------------------------------------------------------
-- The checks
-- ---------------------------------------------------------------------------

avatarCase :: Tally -> Avatar -> IO ()
avatarCase t av =
  check t (avName av ++ ": " ++ show (length got) ++ " bones and volumes compared, " ++ show (Map.size table) ++ " of them move")
    (null off && length got == V.length defaultSkeleton)
    (show (length off) ++ " are off, worst: " ++ intercalate "; " (map showOff (take 3 off)))
  where
    table = tableOf av
    got = ours (avBytes av)
    off = differences table got

-- | The bytes of the avatars of one sex, with number 80 turned to the other: each must miss its own table.
otherSexCase :: Tally -> Bool -> IO ()
otherSexCase t male =
  check t ("NEG: the bytes of the " ++ show (length same) ++ (if male then " men turned to female" else " women turned to male")
           ++ " miss their tables")
    (not (null same) && length missed == length same) ("only " ++ show (length missed) ++ " do")
  where
    same = [ av | av <- avatars, avMale av == male ]
    missed = [ () | av <- same, not (null (differences (tableOf av) (ours (turned (avBytes av))))) ]
    turned bytes = take sexIndex bytes ++ [sexByte (not male)] ++ drop (sexIndex + 1) bytes

-- | One number of a table off by 0.001: exactly that joint must be named, for every joint and each of its six numbers.
movedNumberCase :: Tally -> Avatar -> IO ()
movedNumberCase t av =
  check t ("NEG: one number of a table off by 0.001 is found, all " ++ show wanted ++ " of them")
    (null (differences table joints) && length found == wanted) (show (length found) ++ " found")
  where
    table = tableOf av
    joints = [ (jdName j, Map.findWithDefault [0, 0, 0, 0, 0, 0] (jdName j) table) | j <- V.toList defaultSkeleton ]
    wanted = 6 * length joints
    found =
      [ () | (name, _) <- joints, k <- [0 .. 5 :: Int]
           , [Off joint _ _ _] <- [differences (moved name k) joints], joint == name ]
    moved name k = Map.insertWith (zipWith (+)) name [ if i == k then 0.001 else 0 | i <- [0 .. 5] ] table

-- | A list that ends before number 80: its default counts, and that is 0, female.
shortListCase :: Tally -> Avatar -> IO ()
shortListCase t av =
  check t "bytes that end before number 80 are read as a woman's"
    (ours start == ours (start ++ [sexByte False]) && ours start /= ours (start ++ [sexByte True])) ""
  where start = take sexIndex (avBytes av)

main :: IO ()
main = do
  t <- Tally <$> newIORef 0 <*> newIORef 0
  check t ("data: " ++ show (length avatars) ++ " avatars, 253 bytes each, every table whole")
    (length avatars == 14 && all whole avatars) ""
  forM_ avatars (avatarCase t)
  otherSexCase t True
  otherSexCase t False
  forM_ (take 1 avatars) (movedNumberCase t)
  forM_ (take 1 avatars) (shortListCase t)
  ran <- readIORef (tRan t)
  bad <- readIORef (tFail t)
  if bad == 0
    then putStrLn ("shape-bones-selftest: ALL PASS (" ++ show ran ++ " checks)") >> exitSuccess
    else putStrLn ("shape-bones-selftest: " ++ show bad ++ " of " ++ show ran ++ " checks FAIL") >> exitFailure
  where
    whole av = length (avBytes av) == 253
            && take 1 (drop sexIndex (avBytes av)) == [sexByte (avMale av)]
            && isJust (readTable (avTable av))

-- ---------------------------------------------------------------------------
-- Data (written by make_test.py)
-- ---------------------------------------------------------------------------

avatars :: [Avatar]
avatars =
  [ -- Linden's own male list, llvoavatar.cpp:2231
    Avatar "male_example" True manTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887fffcb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f557f7f6a2f4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- Linden's own female list, llvoavatar.cpp:2234
    Avatar "female_example" False womanTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887f00cb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f557f7f6a2f4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the male one with breast size 105 at 0
    Avatar "male_breast_0" True manTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887fffcb00000000007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f557f7f6a2f4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the male one with breast size 105 at 1, gravity 507 at 1, cleavage 684 at 1
    Avatar "male_breast_1" True manTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887fffcb0000ff00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7fb6557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f557f7f6acf4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the male one with the FEMALE torso muscles 649 at 1
    Avatar "male_female_muscles_1" True manTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887fffcb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f00009055ff847f55007f7f7f7f7f7f3b7f557f7f6a2f4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the female one with the MALE torso muscles 678 at 1
    Avatar "female_male_muscles_1" False womanTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887f00cb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f55ff7f6a2f4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the female one with the MALE pecs 685 at 1
    Avatar "female_male_pecs_1" False womanTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887f00cb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f557f7f6a2fef7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the female one with the MALE package 879 at 2
    Avatar "female_package_2" False womanTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887f00cb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f557f7f6a2f4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff54000000ff84ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the female list with only id 80 at 1
    Avatar "female_becomes_male" True manTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887fffcb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f557f7f6a2f4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the male list with only id 80 at 0
    Avatar "male_becomes_female" False womanTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887f00cb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f557f7f6a2f4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the male one with 678, 685 at 1 and 879 at 2: a man's own numbers count
    Avatar "male_own_numbers" True manOwnTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887fffcb00007f00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7f6d557f7f3f552a64d8d6cccccc3319594ccc007f000090557f847f55007f7f7f7f7f7f3b7f55ff7f6a2fef7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff54000000ff84ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- the female one with 649, 105, 507, 684 at 1: a woman's own numbers count
    Avatar "female_own_numbers" False womanOwnTable
      [ "213d55173a7f3f553f2a00553f24555f993f22003f6d58843f88515567887f00cb0000ff00007f00007f0000007f727f633f7f8c7f7f000000bf006800000000"
      , "000000000091d885007f007faa00007f7fb6557f7f3f552a64d8d6cccccc3319594ccc007f00009055ff847f55007f7f7f7f7f7f3b7f557f7f6acf4f7f7fcc3f"
      , "000000007f7f000000007f009f0000b27f2455837f7f7f995f008c4a1b7f7f00d6ccc600003f1e7fe2ffc6ffffffffffffffffffcc00ffffffffffffffffffff"
      , "ff00ffffffffff007f7fff1964ffffffff540000003384ffffff000019001917330019173300001900191733000019001917330019173300191733017f" ]
  , -- a man, every number at the first byte above 0
    Avatar "male_just_above_0" True manAboveTable
      [ "233f56193c814156412c0156412656619a412301416f5a86018a5356918981ff00010101010101010101010101010101010101010101010101bb016a01010101"
      , "010101010181818101810101ab010101816f56010141562c000101010101010101010101010101925601860156018101018181815681560101ab315101818101"
      , "010101010100010101010101000101010126568181ab81676101014c1d0101010101010101011f01010101010101010101010101010101010101010101010101"
      , "01010101010101018181000100010101010101010134860101010001010101000101010001000101010100010001010101000101010001010100010181" ]
  , -- a woman, every number at the first byte below 0, else above
    Avatar "female_just_below_0" False womanBelowTable
      [ "203c5316397e3e533e2901533e23535e973e20013e6c5783018750538e867e0000010101010101010101010101010101010101010101010101b8016701010101"
      , "01010101017e7e7e017e0101a80101017e6c5301013e53290001010101010101010101010101018f5301830153017e01017e7e7e537e530101a82e4e017e7e01"
      , "010101010100010101010101000101010123537e7ea87e645e0101491a0101010101010101011c01010101010101010101010101010101010101010101010101"
      , "01010101010101017e7e00010001010101010101013183010101000101010100010101000100010101010001000101010100010101000101010001017e" ]
  ]

-- | 88 joints: male_example, male_breast_0, male_breast_1, male_female_muscles_1, female_becomes_male.
manTable :: [String]
manTable =
  [ "BELLY 29949 29949 0 -29949 0 20000  BUTT 0 15635 0 5294 0 0  CHEST 29898 39898 20000 -29949 0 -10000"
  , "HEAD -78 0 10000 0 0 -10000  LEFT_PEC 0 0 0 8000 -30000 10000  L_CLAVICLE 20000 -153 9975 -20000 0 -25"
  , "L_LOWER_ARM 4975 0 4949 -25 0 -5000  L_LOWER_LEG -88 -88 0 0 0 0  L_UPPER_ARM 9949 -51 9898 0 0 -10000"
  , "L_UPPER_LEG -176 -176 0 0 0 0  NECK 15000 10000 0 0 0 0  PELVIS -1765 0 0 1765 0 0  RIGHT_PEC 0 0 0 8000 30000 10000"
  , "R_CLAVICLE 20000 -153 9975 -20000 0 -25  R_LOWER_ARM 4975 0 4949 -25 0 -5000  R_LOWER_LEG -88 -88 0 0 0 0"
  , "R_UPPER_ARM 9949 -51 9898 0 0 -10000  R_UPPER_LEG -176 -176 0 0 0 0  UPPER_BACK -51 -51 0 0 0 0  mChest 39851 9404 50000 0 0 0"
  , "mCollarLeft 0 400000 0 0 -10149 0  mCollarRight 0 400000 0 0 10149 0  mElbowLeft 0 280000 0 0 0 0"
  , "mElbowRight 0 280000 0 0 0 0  mEyeLeft -76756 -76765 -76765 -82 3000 -31  mEyeRight -76756 -76765 -76765 -82 -3000 31"
  , "mFaceCheekLowerLeft -75686 -74902 -75686 -27 0 -2581  mFaceCheekLowerRight -75686 -74902 -75686 -27 0 -2519"
  , "mFaceCheekUpperLeft -75686 -75686 -75686 0 0 -1531  mFaceCheekUpperRight -75686 -75686 -75686 0 0 -1469"
  , "mFaceChin -75686 -74902 -75686 -4555 0 -1500  mFaceEar1Left 0 0 0 0 0 -31  mFaceEar1Right 0 0 0 0 0 31"
  , "mFaceEyeAltLeft -76756 -76765 -76765 -20 2010 -706  mFaceEyeAltRight -76756 -76765 -76765 -20 -2010 -643"
  , "mFaceEyeLidLowerLeft -75686 -76863 -78431 -24 2010 -781  mFaceEyeLidLowerRight -75686 -76863 -78431 -24 -2010 -719"
  , "mFaceEyeLidUpperLeft -75686 -76863 -78431 -24 2010 -631  mFaceEyeLidUpperRight -75686 -76863 -78431 -24 -2010 -569"
  , "mFaceEyebrowCenterLeft -75686 -75686 173333 -8 1869 4280  mFaceEyebrowCenterRight -75686 -75686 173333 -8 -1869 4342"
  , "mFaceEyebrowInnerLeft -75686 -75686 173333 -16 2325 1175  mFaceEyebrowInnerRight -75686 -75686 173333 -16 -2325 1237"
  , "mFaceEyebrowOuterLeft -75686 -75686 173333 -10 467 560  mFaceEyebrowOuterRight -75686 -75686 173333 -10 -467 623"
  , "mFaceEyecornerInnerLeft -75686 -75686 -75686 -20 2188 -781  mFaceEyecornerInnerRight -75686 -75686 -75686 -20 -2188 -719"
  , "mFaceForeheadCenter -75647 -75686 -75373 308 0 -300  mFaceForeheadLeft -75686 -71765 -135373 3078 39 3008"
  , "mFaceForeheadRight -75686 -71765 -135373 3078 -39 3071  mFaceJaw -75686 -75686 -75686 0 0 0"
  , "mFaceJawShaper -75686 -134510 -75686 0 0 0  mFaceLipCornerLeft -75137 -75686 -77333 -59 0 -53"
  , "mFaceLipCornerRight -75137 -75686 -77333 -59 0 10  mFaceLipLowerCenter -75137 -75686 -77333 -78 0 39"
  , "mFaceLipLowerLeft -75137 -75686 -77333 -78 0 2  mFaceLipLowerRight -75137 -75686 -77333 -78 0 65"
  , "mFaceLipUpperCenter -74549 -75686 -39686 -84 0 357  mFaceLipUpperLeft -74549 -75686 -179686 -76 0 -1069"
  , "mFaceLipUpperRight -74549 -75686 -179686 -76 0 -1006  mFaceNoseBase -75686 -75686 -75686 -20 0 -3800"
  , "mFaceNoseBridge -75686 -75686 -75686 0 0 0  mFaceNoseCenter -117994 -117994 -117994 -39 0 -1500"
  , "mFaceNoseLeft -75686 -75686 -75686 -20 0 -1531  mFaceNoseRight -75686 -75686 -75686 -20 0 -1469"
  , "mFaceRoot -76667 -54686 -96686 0 0 1500  mFaceTeethLower -76784 -75686 -75686 0 0 -1830"
  , "mFaceTeethUpper -76784 -75686 -75686 0 0 -2250  mFaceTongueBase -76863 -75686 -75686 0 0 0"
  , "mFaceTongueTip -75686 -75686 -75686 -16 0 0  mHead -75686 -75686 -75686 0 0 0  mHindLimb1Left 50000 50000 0 0 0 0"
  , "mHindLimb1Right 50000 50000 0 0 0 0  mHindLimb2Left 50000 50000 100000 0 0 0  mHindLimb2Right 50000 50000 100000 0 0 0"
  , "mHipLeft 50000 50000 0 0 0 0  mHipRight 50000 50000 0 0 0 0  mKneeLeft 50000 50000 100000 0 0 0"
  , "mKneeRight 50000 50000 100000 0 0 0  mNeck -155663 -165812 200000 0 0 0  mShoulderLeft 0 470000 0 0 0 0"
  , "mShoulderRight 0 470000 0 0 0 0  mSkull -75686 -75686 -75686 0 0 -7569  mSpine3 0 0 50000 0 0 0  mSpine4 0 0 50000 0 0 0"
  , "mTorso 0 0 50000 0 0 0  mWing1Left 0 0 0 -50000 -10149 0  mWing1Right 0 0 0 -50000 10149 0"
  ]

-- | 76 joints: female_example, female_male_muscles_1, female_male_pecs_1, female_package_2, male_becomes_female.
womanTable :: [String]
womanTable =
  [ "BELLY 0 -51 0 0 0 0  BUTT 0 15635 0 5294 0 0  CHEST -51 -51 0 51 0 0  HEAD -78 0 0 0 0 0  LEFT_PEC -200 0 0 -40 -40 -80"
  , "L_CLAVICLE 0 -153 -25 0 0 -25  L_LOWER_ARM -25 0 -51 -25 0 0  L_LOWER_LEG -88 -88 0 0 0 0  L_UPPER_ARM -51 -51 -102 0 0 0"
  , "L_UPPER_LEG -176 -176 0 0 0 0  PELVIS -1765 0 0 1765 0 0  RIGHT_PEC -200 0 0 -40 40 -80  R_CLAVICLE 0 -153 -25 0 0 -25"
  , "R_LOWER_ARM -25 0 -51 -25 0 0  R_LOWER_LEG -88 -88 0 0 0 0  R_UPPER_ARM -51 -51 -102 0 0 0  R_UPPER_LEG -176 -176 0 0 0 0"
  , "UPPER_BACK -51 -51 0 0 0 0  mChest -10149 -40596 0 0 0 0  mCollarLeft 0 0 0 0 -10149 0  mCollarRight 0 0 0 0 10149 0"
  , "mElbowLeft 0 180000 0 0 0 0  mElbowRight 0 180000 0 0 0 0  mEyeLeft -76756 -76765 -76765 -82 3000 -31"
  , "mEyeRight -76756 -76765 -76765 -82 -3000 31  mFaceCheekLowerLeft -75686 -74902 -75686 -27 0 -2581"
  , "mFaceCheekLowerRight -75686 -74902 -75686 -27 0 -2519  mFaceCheekUpperLeft -75686 -75686 -75686 0 0 -1531"
  , "mFaceCheekUpperRight -75686 -75686 -75686 0 0 -1469  mFaceChin -75686 -74902 -75686 -4555 0 -1500  mFaceEar1Left 0 0 0 0 0 -31"
  , "mFaceEar1Right 0 0 0 0 0 31  mFaceEyeAltLeft -76756 -76765 -76765 -20 2010 -706"
  , "mFaceEyeAltRight -76756 -76765 -76765 -20 -2010 -643  mFaceEyeLidLowerLeft -75686 -76863 -78431 -24 2010 -781"
  , "mFaceEyeLidLowerRight -75686 -76863 -78431 -24 -2010 -719  mFaceEyeLidUpperLeft -75686 -76863 -78431 -24 2010 -631"
  , "mFaceEyeLidUpperRight -75686 -76863 -78431 -24 -2010 -569  mFaceEyebrowCenterLeft -75686 -75686 173333 -8 1869 4280"
  , "mFaceEyebrowCenterRight -75686 -75686 173333 -8 -1869 4342  mFaceEyebrowInnerLeft -75686 -75686 173333 -16 2325 1175"
  , "mFaceEyebrowInnerRight -75686 -75686 173333 -16 -2325 1237  mFaceEyebrowOuterLeft -75686 -75686 173333 -10 467 560"
  , "mFaceEyebrowOuterRight -75686 -75686 173333 -10 -467 623  mFaceEyecornerInnerLeft -75686 -75686 -75686 -20 2188 -781"
  , "mFaceEyecornerInnerRight -75686 -75686 -75686 -20 -2188 -719  mFaceForeheadCenter -75647 -75686 -75373 308 0 -300"
  , "mFaceForeheadLeft -75686 -71765 -135373 3078 39 3008  mFaceForeheadRight -75686 -71765 -135373 3078 -39 3071"
  , "mFaceJaw -75686 -75686 -75686 0 0 0  mFaceJawShaper -75686 -134510 -75686 0 0 0"
  , "mFaceLipCornerLeft -75137 -75686 -77333 -59 0 -53  mFaceLipCornerRight -75137 -75686 -77333 -59 0 10"
  , "mFaceLipLowerCenter -75137 -75686 -77333 -78 0 39  mFaceLipLowerLeft -75137 -75686 -77333 -78 0 2"
  , "mFaceLipLowerRight -75137 -75686 -77333 -78 0 65  mFaceLipUpperCenter -74549 -75686 -39686 -84 0 357"
  , "mFaceLipUpperLeft -74549 -75686 -179686 -76 0 -1069  mFaceLipUpperRight -74549 -75686 -179686 -76 0 -1006"
  , "mFaceNoseBase -75686 -75686 -75686 -20 0 -3800  mFaceNoseBridge -75686 -75686 -75686 0 0 0"
  , "mFaceNoseCenter -117994 -117994 -117994 -39 0 -1500  mFaceNoseLeft -75686 -75686 -75686 -20 0 -1531"
  , "mFaceNoseRight -75686 -75686 -75686 -20 0 -1469  mFaceRoot -76667 -54686 -96686 0 0 1500"
  , "mFaceTeethLower -76784 -75686 -75686 0 0 -1830  mFaceTeethUpper -76784 -75686 -75686 0 0 -2250"
  , "mFaceTongueBase -76863 -75686 -75686 0 0 0  mFaceTongueTip -75686 -75686 -75686 -16 0 0  mHead -75686 -75686 -75686 0 0 0"
  , "mNeck -155663 -165812 0 0 0 0  mShoulderLeft 0 120000 0 0 0 0  mShoulderRight 0 120000 0 0 0 0"
  , "mSkull -75686 -75686 -75686 0 0 -7569  mWing1Left 0 0 0 0 -10149 0  mWing1Right 0 0 0 0 10149 0"
  ]

-- | 88 joints: male_own_numbers.
manOwnTable :: [String]
manOwnTable =
  [ "BELLY 30000 30000 0 -30000 0 20000  BUTT 0 15635 0 5294 0 0  CHEST 30000 40000 20000 -30000 0 -10000"
  , "HEAD -78 0 10000 0 0 -10000  LEFT_PEC 0 0 0 -21988 -53991 4  L_CLAVICLE 48000 0 17000 -20000 0 7000"
  , "L_LOWER_ARM 12000 0 12000 7000 0 -5000  L_LOWER_LEG -88 -88 0 0 0 0  L_UPPER_ARM 31000 0 17000 21000 0 -10000"
  , "L_UPPER_LEG -176 -176 0 0 0 0  NECK 15000 10000 0 0 0 0  PELVIS -1765 0 0 1765 0 0  RIGHT_PEC 0 0 0 -21988 53991 4"
  , "R_CLAVICLE 48000 0 17000 -20000 0 7000  R_LOWER_ARM 12000 0 12000 7000 0 -5000  R_LOWER_LEG -88 -88 0 0 0 0"
  , "R_UPPER_ARM 31000 0 17000 21000 0 -10000  R_UPPER_LEG -176 -176 0 0 0 0  mChest 39851 9404 50000 0 0 0"
  , "mCollarLeft 0 400000 0 0 -10149 0  mCollarRight 0 400000 0 0 10149 0  mElbowLeft 0 280000 0 0 0 0"
  , "mElbowRight 0 280000 0 0 0 0  mEyeLeft -76756 -76765 -76765 -82 3000 -31  mEyeRight -76756 -76765 -76765 -82 -3000 31"
  , "mFaceCheekLowerLeft -75686 -74902 -75686 -27 0 -2581  mFaceCheekLowerRight -75686 -74902 -75686 -27 0 -2519"
  , "mFaceCheekUpperLeft -75686 -75686 -75686 0 0 -1531  mFaceCheekUpperRight -75686 -75686 -75686 0 0 -1469"
  , "mFaceChin -75686 -74902 -75686 -4555 0 -1500  mFaceEar1Left 0 0 0 0 0 -31  mFaceEar1Right 0 0 0 0 0 31"
  , "mFaceEyeAltLeft -76756 -76765 -76765 -20 2010 -706  mFaceEyeAltRight -76756 -76765 -76765 -20 -2010 -643"
  , "mFaceEyeLidLowerLeft -75686 -76863 -78431 -24 2010 -781  mFaceEyeLidLowerRight -75686 -76863 -78431 -24 -2010 -719"
  , "mFaceEyeLidUpperLeft -75686 -76863 -78431 -24 2010 -631  mFaceEyeLidUpperRight -75686 -76863 -78431 -24 -2010 -569"
  , "mFaceEyebrowCenterLeft -75686 -75686 173333 -8 1869 4280  mFaceEyebrowCenterRight -75686 -75686 173333 -8 -1869 4342"
  , "mFaceEyebrowInnerLeft -75686 -75686 173333 -16 2325 1175  mFaceEyebrowInnerRight -75686 -75686 173333 -16 -2325 1237"
  , "mFaceEyebrowOuterLeft -75686 -75686 173333 -10 467 560  mFaceEyebrowOuterRight -75686 -75686 173333 -10 -467 623"
  , "mFaceEyecornerInnerLeft -75686 -75686 -75686 -20 2188 -781  mFaceEyecornerInnerRight -75686 -75686 -75686 -20 -2188 -719"
  , "mFaceForeheadCenter -75647 -75686 -75373 308 0 -300  mFaceForeheadLeft -75686 -71765 -135373 3078 39 3008"
  , "mFaceForeheadRight -75686 -71765 -135373 3078 -39 3071  mFaceJaw -75686 -75686 -75686 0 0 0"
  , "mFaceJawShaper -75686 -134510 -75686 0 0 0  mFaceLipCornerLeft -75137 -75686 -77333 -59 0 -53"
  , "mFaceLipCornerRight -75137 -75686 -77333 -59 0 10  mFaceLipLowerCenter -75137 -75686 -77333 -78 0 39"
  , "mFaceLipLowerLeft -75137 -75686 -77333 -78 0 2  mFaceLipLowerRight -75137 -75686 -77333 -78 0 65"
  , "mFaceLipUpperCenter -74549 -75686 -39686 -84 0 357  mFaceLipUpperLeft -74549 -75686 -179686 -76 0 -1069"
  , "mFaceLipUpperRight -74549 -75686 -179686 -76 0 -1006  mFaceNoseBase -75686 -75686 -75686 -20 0 -3800"
  , "mFaceNoseBridge -75686 -75686 -75686 0 0 0  mFaceNoseCenter -117994 -117994 -117994 -39 0 -1500"
  , "mFaceNoseLeft -75686 -75686 -75686 -20 0 -1531  mFaceNoseRight -75686 -75686 -75686 -20 0 -1469"
  , "mFaceRoot -76667 -54686 -96686 0 0 1500  mFaceTeethLower -76784 -75686 -75686 0 0 -1830"
  , "mFaceTeethUpper -76784 -75686 -75686 0 0 -2250  mFaceTongueBase -76863 -75686 -75686 0 0 0"
  , "mFaceTongueTip -75686 -75686 -75686 -16 0 0  mGroin 1000000 500000 200000 0 0 0  mHead -75686 -75686 -75686 0 0 0"
  , "mHindLimb1Left 50000 50000 0 0 0 0  mHindLimb1Right 50000 50000 0 0 0 0  mHindLimb2Left 50000 50000 100000 0 0 0"
  , "mHindLimb2Right 50000 50000 100000 0 0 0  mHipLeft 50000 50000 0 0 0 0  mHipRight 50000 50000 0 0 0 0"
  , "mKneeLeft 50000 50000 100000 0 0 0  mKneeRight 50000 50000 100000 0 0 0  mNeck -155663 -165812 200000 0 0 0"
  , "mShoulderLeft 0 470000 0 0 0 0  mShoulderRight 0 470000 0 0 0 0  mSkull -75686 -75686 -75686 0 0 -7569"
  , "mSpine3 0 0 50000 0 0 0  mSpine4 0 0 50000 0 0 0  mTorso 0 0 50000 0 0 0  mWing1Left 0 0 0 -50000 -10149 0"
  , "mWing1Right 0 0 0 -50000 10149 0"
  ]

-- | 73 joints: female_own_numbers.
womanOwnTable :: [String]
womanOwnTable =
  [ "BUTT 0 15635 0 5294 0 0  HEAD -78 0 0 0 0 0  LEFT_PEC 27300 27300 27300 41992 -1969 -25980  L_CLAVICLE 28000 0 7000 0 0 7000"
  , "L_LOWER_ARM 7000 0 7000 7000 0 0  L_LOWER_LEG -88 -88 0 0 0 0  L_UPPER_ARM 21000 0 7000 21000 0 0"
  , "L_UPPER_LEG -176 -176 0 0 0 0  PELVIS -1765 0 0 1765 0 0  RIGHT_PEC 27300 27300 27300 41992 1969 -25980"
  , "R_CLAVICLE 28000 0 7000 0 0 7000  R_LOWER_ARM 7000 0 7000 7000 0 0  R_LOWER_LEG -88 -88 0 0 0 0"
  , "R_UPPER_ARM 21000 0 7000 21000 0 0  R_UPPER_LEG -176 -176 0 0 0 0  mChest -10149 -40596 0 0 0 0  mCollarLeft 0 0 0 0 -10149 0"
  , "mCollarRight 0 0 0 0 10149 0  mElbowLeft 0 180000 0 0 0 0  mElbowRight 0 180000 0 0 0 0"
  , "mEyeLeft -76756 -76765 -76765 -82 3000 -31  mEyeRight -76756 -76765 -76765 -82 -3000 31"
  , "mFaceCheekLowerLeft -75686 -74902 -75686 -27 0 -2581  mFaceCheekLowerRight -75686 -74902 -75686 -27 0 -2519"
  , "mFaceCheekUpperLeft -75686 -75686 -75686 0 0 -1531  mFaceCheekUpperRight -75686 -75686 -75686 0 0 -1469"
  , "mFaceChin -75686 -74902 -75686 -4555 0 -1500  mFaceEar1Left 0 0 0 0 0 -31  mFaceEar1Right 0 0 0 0 0 31"
  , "mFaceEyeAltLeft -76756 -76765 -76765 -20 2010 -706  mFaceEyeAltRight -76756 -76765 -76765 -20 -2010 -643"
  , "mFaceEyeLidLowerLeft -75686 -76863 -78431 -24 2010 -781  mFaceEyeLidLowerRight -75686 -76863 -78431 -24 -2010 -719"
  , "mFaceEyeLidUpperLeft -75686 -76863 -78431 -24 2010 -631  mFaceEyeLidUpperRight -75686 -76863 -78431 -24 -2010 -569"
  , "mFaceEyebrowCenterLeft -75686 -75686 173333 -8 1869 4280  mFaceEyebrowCenterRight -75686 -75686 173333 -8 -1869 4342"
  , "mFaceEyebrowInnerLeft -75686 -75686 173333 -16 2325 1175  mFaceEyebrowInnerRight -75686 -75686 173333 -16 -2325 1237"
  , "mFaceEyebrowOuterLeft -75686 -75686 173333 -10 467 560  mFaceEyebrowOuterRight -75686 -75686 173333 -10 -467 623"
  , "mFaceEyecornerInnerLeft -75686 -75686 -75686 -20 2188 -781  mFaceEyecornerInnerRight -75686 -75686 -75686 -20 -2188 -719"
  , "mFaceForeheadCenter -75647 -75686 -75373 308 0 -300  mFaceForeheadLeft -75686 -71765 -135373 3078 39 3008"
  , "mFaceForeheadRight -75686 -71765 -135373 3078 -39 3071  mFaceJaw -75686 -75686 -75686 0 0 0"
  , "mFaceJawShaper -75686 -134510 -75686 0 0 0  mFaceLipCornerLeft -75137 -75686 -77333 -59 0 -53"
  , "mFaceLipCornerRight -75137 -75686 -77333 -59 0 10  mFaceLipLowerCenter -75137 -75686 -77333 -78 0 39"
  , "mFaceLipLowerLeft -75137 -75686 -77333 -78 0 2  mFaceLipLowerRight -75137 -75686 -77333 -78 0 65"
  , "mFaceLipUpperCenter -74549 -75686 -39686 -84 0 357  mFaceLipUpperLeft -74549 -75686 -179686 -76 0 -1069"
  , "mFaceLipUpperRight -74549 -75686 -179686 -76 0 -1006  mFaceNoseBase -75686 -75686 -75686 -20 0 -3800"
  , "mFaceNoseBridge -75686 -75686 -75686 0 0 0  mFaceNoseCenter -117994 -117994 -117994 -39 0 -1500"
  , "mFaceNoseLeft -75686 -75686 -75686 -20 0 -1531  mFaceNoseRight -75686 -75686 -75686 -20 0 -1469"
  , "mFaceRoot -76667 -54686 -96686 0 0 1500  mFaceTeethLower -76784 -75686 -75686 0 0 -1830"
  , "mFaceTeethUpper -76784 -75686 -75686 0 0 -2250  mFaceTongueBase -76863 -75686 -75686 0 0 0"
  , "mFaceTongueTip -75686 -75686 -75686 -16 0 0  mHead -75686 -75686 -75686 0 0 0  mNeck -155663 -165812 0 0 0 0"
  , "mShoulderLeft 0 120000 0 0 0 0  mShoulderRight 0 120000 0 0 0 0  mSkull -75686 -75686 -75686 0 0 -7569"
  , "mWing1Left 0 0 0 0 -10149 0  mWing1Right 0 0 0 0 10149 0"
  ]

-- | 150 joints: male_just_above_0.
manAboveTable :: [String]
manAboveTable =
  [ "BELLY 17749 17808 392 -16827 0 19529  BUTT 0 87442 0 29608 0 0  CHEST 4282 14322 20118 -17102 0 -10118"
  , "HEAD -19890 -35 10127 0 0 -10039  LEFT_HANDLE 0 0 0 0 608 0  LEFT_PEC 144 144 63 7753 -30217 9867"
  , "LOWER_BACK 157 471 0 -235 0 0  L_CLAVICLE 20000 -38694 3610 -20000 0 -6449  L_FOOT 392 196 0 196 0 0"
  , "L_LOWER_ARM -1410 0 -7859 -6449 0 -5039  L_LOWER_LEG -22284 -22284 0 0 353 0  L_UPPER_ARM -2820 -12898 -15718 0 0 -10078"
  , "L_UPPER_LEG -44569 -44569 0 0 431 0  NECK 15059 10039 0 0 0 0  PELVIS -9379 1049 235 10144 0 -196  RIGHT_HANDLE 0 0 0 0 -608 0"
  , "RIGHT_PEC 144 144 63 7753 30217 9867  R_CLAVICLE 20000 -38694 3610 -20000 0 -6449  R_FOOT 392 196 0 196 0 0"
  , "R_LOWER_ARM -1410 0 -7859 -6449 0 -5039  R_LOWER_LEG -22284 -22284 0 0 -353 0  R_UPPER_ARM -2820 -12898 -15718 0 0 -10078"
  , "R_UPPER_LEG -44569 -44569 0 0 -431 0  UPPER_BACK -12859 -12780 0 -118 0 0  mChest 52000 53176 51353 0 0 0"
  , "mCollarLeft 0 403216 0 0 392 0  mCollarRight 0 403216 0 0 -392 0  mElbowLeft 1608 105153 1608 0 0 0"
  , "mElbowRight 1608 105153 1608 0 0 0  mEyeLeft -519288 -521471 -521471 -20835 3071 -7937"
  , "mEyeRight -519288 -521471 -521471 -20835 -3071 7937  mFaceCheekLowerLeft -248627 -52314 -248627 -6945 18 -10612"
  , "mFaceCheekLowerRight -248627 -52314 -248627 -6945 -18 5263  mFaceCheekUpperLeft -245392 -246471 -246471 43 18 -9372"
  , "mFaceCheekUpperRight -245392 -246471 -246471 43 -18 6503  mFaceChin -248627 -47843 -245686 -18808 0 -1849"
  , "mFaceEar1Left 6471 6471 6471 0 -24 -7925  mFaceEar1Right 6471 6471 6471 0 24 7949  mFaceEar2Left 0 0 0 -199 13 213"
  , "mFaceEar2Right 0 0 0 -199 -13 213  mFaceEyeAltLeft -519288 -521471 -521471 789 2050 -8501"
  , "mFaceEyeAltRight -519288 -521471 -521471 789 -2050 7373  mFaceEyeLidLowerLeft -247706 -543000 -932608 -6151 2048 -8758"
  , "mFaceEyeLidLowerRight -247706 -543000 -932608 -6151 -2048 7116  mFaceEyeLidUpperLeft -248627 -543922 -938431 -6151 2048 -8625"
  , "mFaceEyeLidUpperRight -248627 -543922 -938431 -6151 -2048 7249"
  , "mFaceEyebrowCenterLeft -247059 -248627 -246667 -1922 1924 -8094"
  , "mFaceEyebrowCenterRight -247059 -248627 -246667 -1922 -1924 7780"
  , "mFaceEyebrowInnerLeft -247059 -248627 -246667 -3906 2390 -8341"
  , "mFaceEyebrowInnerRight -247059 -248627 -246667 -3906 -2352 7533  mFaceEyebrowOuterLeft -248627 -248627 -246667 -2517 470 -8377"
  , "mFaceEyebrowOuterRight -248627 -248627 -246667 -2517 -470 7497"
  , "mFaceEyecornerInnerLeft -247706 -247706 -247706 -4961 10165 -8693"
  , "mFaceEyecornerInnerRight -247706 -247706 -247706 -4961 -10118 7181  mFaceForeheadCenter -238706 -248627 -169255 2421 0 -336"
  , "mFaceForeheadLeft -248627 743529 -232627 23012 9922 5153  mFaceForeheadRight -248627 743529 -232627 23012 -9922 21027"
  , "mFaceJaw -248627 -248627 -248627 0 0 0  mFaceJawShaper -248627 -13127 -243725 0 0 518"
  , "mFaceLipCornerLeft -107373 -248627 -662980 -14976 84 -13394  mFaceLipCornerRight -107373 -248627 -662980 -14976 -37 2480"
  , "mFaceLipLowerCenter -107373 -248627 -662980 -19937 0 9793  mFaceLipLowerLeft -107373 -248627 -662980 -19937 44 478"
  , "mFaceLipLowerRight -107373 -248627 -662980 -19937 -44 16353  mFaceLipUpperCenter 41451 -248627 -33255 -21437 71 1366"
  , "mFaceLipUpperLeft 41451 -247451 126667 -19354 91 -3484  mFaceLipUpperRight 41451 -247451 126667 -19354 4 12391"
  , "mFaceNoseBase -248627 -248627 -248627 -4951 259 -1967  mFaceNoseBridge -245627 -241510 -238235 224 94 -88"
  , "mFaceNoseCenter -279608 -276294 -286314 -9871 282 -1527  mFaceNoseLeft -248627 -241098 -248627 -4945 321 -9541"
  , "mFaceNoseRight -248627 -241098 -248627 -4945 56 6333  mFaceRoot -496667 -227035 -270220 0 0 1584"
  , "mFaceTeethLower -526431 -248627 -248627 188 141 -2065  mFaceTeethUpper -526431 -248627 -248627 0 212 -2499"
  , "mFaceTongueBase -546275 -248627 -248627 0 0 0  mFaceTongueTip -248627 -248627 -248627 -3969 0 0  mFootLeft 0 0 0 0 0 -588"
  , "mFootRight 0 0 0 0 0 -588  mGroin 4902 2451 980 0 0 0  mHandIndex1Left 3529 3529 3529 0 0 0"
  , "mHandIndex1Right 3529 3529 3529 0 0 0  mHandIndex2Left 3529 3529 3529 0 0 0  mHandIndex2Right 3529 3529 3529 0 0 0"
  , "mHandIndex3Left 3529 3529 3529 0 0 0  mHandIndex3Right 3529 3529 3529 0 0 0  mHandMiddle1Left 3529 3529 3529 0 0 0"
  , "mHandMiddle1Right 3529 3529 3529 0 0 0  mHandMiddle2Left 3529 3529 3529 0 0 0  mHandMiddle2Right 3529 3529 3529 0 0 0"
  , "mHandMiddle3Left 3529 3529 3529 0 0 0  mHandMiddle3Right 3529 3529 3529 0 0 0  mHandPinky1Left 3529 3529 3529 0 0 0"
  , "mHandPinky1Right 3529 3529 3529 0 0 0  mHandPinky2Left 3529 3529 3529 0 0 0  mHandPinky2Right 3529 3529 3529 0 0 0"
  , "mHandPinky3Left 3529 3529 3529 0 0 0  mHandPinky3Right 3529 3529 3529 0 0 0  mHandRing1Left 3529 3529 3529 0 0 0"
  , "mHandRing1Right 3529 3529 3529 0 0 0  mHandRing2Left 3529 3529 3529 0 0 0  mHandRing2Right 3529 3529 3529 0 0 0"
  , "mHandRing3Left 3529 3529 3529 0 0 0  mHandRing3Right 3529 3529 3529 0 0 0  mHandThumb1Left 3529 3529 3529 0 0 0"
  , "mHandThumb1Right 3529 3529 3529 0 0 0  mHandThumb2Left 3529 3529 3529 0 0 0  mHandThumb2Right 3529 3529 3529 0 0 0"
  , "mHandThumb3Left 3529 3529 3529 0 0 0  mHandThumb3Right 3529 3529 3529 0 0 0  mHead -248627 -248627 -248627 0 0 0"
  , "mHindLimb1Left 52090 52090 3882 0 94 0  mHindLimb1Right 52090 52090 3882 0 -94 0  mHindLimb2Left 51929 51929 104471 0 0 0"
  , "mHindLimb2Right 51929 51929 104471 0 0 0  mHindLimb4Left 0 0 0 0 0 -588  mHindLimb4Right 0 0 0 0 0 -588"
  , "mHindLimbsRoot 1608 3961 4706 0 0 0  mHipLeft 52090 52090 3882 0 94 0  mHipRight 52090 52090 3882 0 -94 0"
  , "mKneeLeft 51929 51929 104471 0 0 0  mKneeRight 51929 51929 104471 0 0 0  mNeck 4157 4549 206424 0 0 0"
  , "mPelvis 1608 3961 4706 0 0 0  mShoulderLeft 1608 354518 1608 0 0 0  mShoulderRight 1608 354518 1608 0 0 0"
  , "mSkull -248627 -248627 -248627 0 0 -24863  mSpine1 1608 3961 4706 0 0 0  mSpine2 1608 3961 4706 0 0 0"
  , "mSpine3 1608 1608 54882 0 0 0  mSpine4 1608 1608 54882 0 0 0  mTail1 804 2784 1608 -541 0 0  mTail2 804 2078 1608 -541 0 0"
  , "mTail3 804 1843 1608 -541 0 0  mTail4 804 1608 1608 -541 0 0  mTail5 804 1608 1608 -541 0 0  mTail6 804 1608 1608 -541 0 0"
  , "mTorso 1608 1608 54882 0 0 0  mWing1Left 0 0 0 -50161 553 0  mWing1Right 0 0 0 -50161 -553 0  mWing2Left 0 0 0 -406 406 0"
  , "mWing2Right 0 0 0 -406 -406 0  mWing3Left 0 0 0 -676 676 0  mWing3Right 0 0 0 -676 -676 0  mWing4FanLeft 0 0 0 -812 812 0"
  , "mWing4FanRight 0 0 0 -812 -812 0  mWing4Left 0 0 0 -812 812 0  mWing4Right 0 0 0 -812 -812 0  mWristLeft 3529 3529 3529 0 0 0"
  , "mWristRight 3529 3529 3529 0 0 0"
  ]

-- | 149 joints: female_just_below_0.
womanBelowTable :: [String]
womanBelowTable =
  [ "BELLY 647 -12898 392 275 0 -471  BUTT 0 87442 0 29608 0 0  CHEST -12820 -12780 118 12898 0 -118  HEAD -19749 71 -137 0 0 -39"
  , "LEFT_HANDLE 0 0 0 0 -275 0  LEFT_PEC -50464 144 63 -16149 -9724 -25953  LOWER_BACK 157 -235 0 -235 0 0"
  , "L_CLAVICLE 0 -38694 -6390 0 0 -6449  L_FOOT -549 -275 0 -275 0 0  L_LOWER_ARM -6410 0 -12859 -6449 0 -39"
  , "L_LOWER_LEG -22284 -22284 0 0 -353 0  L_UPPER_ARM -12820 -12898 -25718 0 0 -78  L_UPPER_LEG -44569 -44569 0 0 -275 0"
  , "NECK 59 39 0 0 0 0  PELVIS -9379 20 235 10144 0 -196  RIGHT_HANDLE 0 0 0 0 275 0  RIGHT_PEC -50464 144 63 -16149 9724 -25953"
  , "R_CLAVICLE 0 -38694 -6390 0 0 -6449  R_FOOT -549 -275 0 -275 0 0  R_LOWER_ARM -6410 0 -12859 -6449 0 -39"
  , "R_LOWER_LEG -22284 -22284 0 0 353 0  R_UPPER_ARM -12820 -12898 -25718 0 0 -78  R_UPPER_LEG -44569 -44569 0 0 275 0"
  , "UPPER_BACK -12859 -12780 0 -118 0 0  mChest -1341 -2424 -1176 0 0 0  mCollarLeft 0 -1961 0 0 -361 0"
  , "mCollarRight 0 -1961 0 0 361 0  mElbowLeft -980 -4941 -980 0 0 0  mElbowRight -980 -4941 -980 0 0 0"
  , "mEyeLeft -519288 -521471 -521471 -20835 2859 -7937  mEyeRight -519288 -521471 -521471 -20835 -2859 7937"
  , "mFaceCheekLowerLeft -248627 -45961 -248627 -6945 -35 -10438  mFaceCheekLowerRight -248627 -45961 -248627 -6945 35 5436"
  , "mFaceCheekUpperLeft -252451 -251176 -251176 -51 -35 -9660  mFaceCheekUpperRight -252451 -251176 -251176 -51 35 6215"
  , "mFaceChin -248627 -54902 -254510 -18073 0 -1155  mFaceEar1Left -12941 -12941 -12941 0 47 -7961"
  , "mFaceEar1Right -12941 -12941 -12941 0 -47 7914  mFaceEar2Left 0 0 0 397 -27 -427  mFaceEar2Right 0 0 0 397 27 -427"
  , "mFaceEyeAltLeft -519288 -521471 -521471 789 1853 -8372  mFaceEyeAltRight -519288 -521471 -521471 789 -1853 7503"
  , "mFaceEyeLidLowerLeft -249353 -548765 -954255 -6151 1857 -8610  mFaceEyeLidLowerRight -249353 -548765 -954255 -6151 -1857 7264"
  , "mFaceEyeLidUpperLeft -248627 -548039 -946667 -6151 1857 -8409  mFaceEyeLidUpperRight -248627 -548039 -946667 -6151 -1857 7466"
  , "mFaceEyebrowCenterLeft -249765 -248627 -246667 -2030 1694 -7987"
  , "mFaceEyebrowCenterRight -249765 -248627 -246667 -2030 -1694 7888"
  , "mFaceEyebrowInnerLeft -249765 -248627 -246667 -4014 2161 -8076"
  , "mFaceEyebrowInnerRight -249765 -248627 -246667 -4014 -2199 7798  mFaceEyebrowOuterLeft -248627 -248627 -246667 -2625 367 -8303"
  , "mFaceEyebrowOuterRight -248627 -248627 -246667 -2625 -367 7571"
  , "mFaceEyecornerInnerLeft -249353 -249353 -249353 -4961 9936 -8687"
  , "mFaceEyecornerInnerRight -249353 -249353 -249353 -4961 -9983 7188  mFaceForeheadCenter -238706 -248627 -169255 2181 0 -231"
  , "mFaceForeheadLeft -248627 743529 -227216 22741 9922 4882  mFaceForeheadRight -248627 743529 -227216 22741 -9922 20757"
  , "mFaceJaw -248627 -248627 -248627 0 0 0  mFaceJawShaper -248627 -10657 -255490 0 0 -612"
  , "mFaceLipCornerLeft -114431 -248627 -670039 -14694 -65 -13394  mFaceLipCornerRight -114431 -248627 -670039 -14694 18 2480"
  , "mFaceLipLowerCenter -114431 -248627 -670039 -19655 0 9881  mFaceLipLowerLeft -114431 -248627 -670039 -19655 -34 531"
  , "mFaceLipLowerRight -114431 -248627 -670039 -19655 34 16406  mFaceLipUpperCenter 34392 -248627 -37725 -21120 -71 1304"
  , "mFaceLipUpperLeft 34392 -250157 111843 -19036 -81 -3650  mFaceLipUpperRight 34392 -250157 111843 -19036 -13 12225"
  , "mFaceNoseBase -248627 -248627 -248627 -4980 -259 -1631  mFaceNoseBridge -253039 -257392 -261765 -309 -94 124"
  , "mFaceNoseCenter -308431 -315294 -297843 -9953 -282 -1545  mFaceNoseLeft -248627 -259804 -248627 -4992 -444 -9347"
  , "mFaceNoseRight -248627 -259804 -248627 -4992 68 6527  mFaceRoot -496667 -227165 -270090 0 0 1449"
  , "mFaceTeethLower -526431 -248627 -248627 -188 -141 -1645  mFaceTeethUpper -526431 -248627 -248627 0 -212 -2070"
  , "mFaceTongueBase -546275 -248627 -248627 0 0 0  mFaceTongueTip -248627 -248627 -248627 -3969 0 0  mFootLeft 0 0 0 0 0 -588"
  , "mFootRight 0 0 0 0 0 -588  mHandIndex1Left -3529 -3529 -3529 0 0 0  mHandIndex1Right -3529 -3529 -3529 0 0 0"
  , "mHandIndex2Left -3529 -3529 -3529 0 0 0  mHandIndex2Right -3529 -3529 -3529 0 0 0  mHandIndex3Left -3529 -3529 -3529 0 0 0"
  , "mHandIndex3Right -3529 -3529 -3529 0 0 0  mHandMiddle1Left -3529 -3529 -3529 0 0 0  mHandMiddle1Right -3529 -3529 -3529 0 0 0"
  , "mHandMiddle2Left -3529 -3529 -3529 0 0 0  mHandMiddle2Right -3529 -3529 -3529 0 0 0  mHandMiddle3Left -3529 -3529 -3529 0 0 0"
  , "mHandMiddle3Right -3529 -3529 -3529 0 0 0  mHandPinky1Left -3529 -3529 -3529 0 0 0  mHandPinky1Right -3529 -3529 -3529 0 0 0"
  , "mHandPinky2Left -3529 -3529 -3529 0 0 0  mHandPinky2Right -3529 -3529 -3529 0 0 0  mHandPinky3Left -3529 -3529 -3529 0 0 0"
  , "mHandPinky3Right -3529 -3529 -3529 0 0 0  mHandRing1Left -3529 -3529 -3529 0 0 0  mHandRing1Right -3529 -3529 -3529 0 0 0"
  , "mHandRing2Left -3529 -3529 -3529 0 0 0  mHandRing2Right -3529 -3529 -3529 0 0 0  mHandRing3Left -3529 -3529 -3529 0 0 0"
  , "mHandRing3Right -3529 -3529 -3529 0 0 0  mHandThumb1Left -3529 -3529 -3529 0 0 0  mHandThumb1Right -3529 -3529 -3529 0 0 0"
  , "mHandThumb2Left -3529 -3529 -3529 0 0 0  mHandThumb2Right -3529 -3529 -3529 0 0 0  mHandThumb3Left -3529 -3529 -3529 0 0 0"
  , "mHandThumb3Right -3529 -3529 -3529 0 0 0  mHead -248627 -248627 -248627 0 0 0  mHindLimb1Left -1275 -1275 -3529 0 -188 0"
  , "mHindLimb1Right -1275 -1275 -3529 0 188 0  mHindLimb2Left -1176 -1176 -4118 0 0 0  mHindLimb2Right -1176 -1176 -4118 0 0 0"
  , "mHindLimb4Left 0 0 0 0 0 -588  mHindLimb4Right 0 0 0 0 0 -588  mHindLimbsRoot -980 -5686 -4706 0 0 0"
  , "mHipLeft -1275 -1275 -3529 0 -188 0  mHipRight -1275 -1275 -3529 0 188 0  mKneeLeft -1176 -1176 -4118 0 0 0"
  , "mKneeRight -1176 -1176 -4118 0 0 0  mNeck -5867 -6227 -6353 0 0 0  mPelvis -980 -5686 -4706 0 0 0"
  , "mShoulderLeft -980 -4235 -980 0 0 0  mShoulderRight -980 -4235 -980 0 0 0  mSkull -248627 -248627 -248627 0 0 -24863"
  , "mSpine1 -980 -5686 -4706 0 0 0  mSpine2 -980 -5686 -4706 0 0 0  mSpine3 -980 -980 -4706 0 0 0  mSpine4 -980 -980 -4706 0 0 0"
  , "mTail1 -490 -3333 -980 471 0 0  mTail2 -490 -1922 -980 471 0 0  mTail3 -490 -1451 -980 471 0 0  mTail4 -490 -980 -980 471 0 0"
  , "mTail5 -490 -980 -980 471 0 0  mTail6 -490 -980 -980 471 0 0  mTorso -980 -980 -4706 0 0 0  mWing1Left 0 0 0 98 -459 0"
  , "mWing1Right 0 0 0 98 459 0  mWing2Left 0 0 0 353 -353 0  mWing2Right 0 0 0 353 353 0  mWing3Left 0 0 0 588 -588 0"
  , "mWing3Right 0 0 0 588 588 0  mWing4FanLeft 0 0 0 706 -706 0  mWing4FanRight 0 0 0 706 706 0  mWing4Left 0 0 0 706 -706 0"
  , "mWing4Right 0 0 0 706 706 0  mWristLeft -3529 -3529 -3529 0 0 0  mWristRight -3529 -3529 -3529 0 0 0"
  ]
