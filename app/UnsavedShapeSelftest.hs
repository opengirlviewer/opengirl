{-# LANGUAGE OverloadedStrings #-}
-- | unsaved-shape-selftest (lane-AVATAR, 2026-12-22): Viewer.Avatar.UnsavedShape, the file of the changes in "My avatar"
-- that are not saved yet. No grid, no GPU. Exit 0 = every case PASS; each NEG is a planted fault that the same check
-- must reject.
--
-- 1. The text: one written by hand is read and comes out the same, every Float comes back to its last bit, and a text
--    that was cut short or damaged gives nothing at all.
-- 2. The changes: whatever a shape holds and wherever its sliders go, they can be read again; they know their shape; the
--    file has one entry for each shape.
-- 3. The real file, in a new folder under the temp folder of the system: written, read, written over, taken away. One
--    that can't be read stays as it is. One with a damaged text goes aside, and changes are kept again.
-- 4. When it is read and written.
-- 5. A program that is killed while it writes. For this the selftest starts itself as a child, again and again.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import Data.Either (isLeft)
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (isInfixOf, nubBy, sort)
import Data.Maybe (isJust, isNothing)
import Data.Word (Word32, Word8)
import GHC.Clock (getMonotonicTime, getMonotonicTimeNSec)
import GHC.Float (castFloatToWord32)
import System.Directory (createDirectory, doesFileExist, getTemporaryDirectory, listDirectory, removeDirectoryRecursive
                        , removeFile)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, IOMode(..), hClose, hFlush, hGetLine, hPutStrLn, stdout, withBinaryFile)
import System.Process (CreateProcess(..), ProcessHandle, StdStream(..), createProcess, proc, terminateProcess, waitForProcess)
import Test.QuickCheck

import Viewer.Avatar.ShapeEdit
import Viewer.Avatar.ShapeTable (ShapeParam(..), fromWireByte, shapeParam, shapeParams, toWireByte)
import Viewer.Avatar.UnsavedShape
import Viewer.VisualParamData (VisualParamDef(..), wireVisualParams)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

data Tally = Tally { tFails :: !(IORef Int), tAll :: !(IORef Int) }

check :: Tally -> String -> Bool -> IO ()
check t name ok = do
  putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
  modifyIORef' (tAll t) (+ 1)
  unless ok (modifyIORef' (tFails t) (+ 1))

law :: Testable p => Tally -> String -> p -> IO ()
law t name p = do
  r <- quickCheckWithResult stdArgs { maxSuccess = 100, chatty = False } p
  check t name (isSuccess r)
  unless (isSuccess r) (putStrLn (take 2000 (output r)))

-- | The same law must break on the planted fault.
negLaw :: Testable p => Tally -> String -> p -> IO ()
negLaw t name p = do
  r <- quickCheckWithResult stdArgs { maxSuccess = 100, chatty = False } p
  check t (name ++ " -> REJECTED") (not (isSuccess r))

-- ---------------------------------------------------------------------------
-- Two shapes, by hand
-- ---------------------------------------------------------------------------

-- | A shape with its nose (2), its height (33), its sex (80) and its arms (693) changed. "/" stands for the end of a line.
handText :: ByteString
handText = B8.map (\c -> if c == '/' then '\n' else c) (B.concat
  [ "OpenGirl: changes of a shape that are not saved yet. Version 1./shape/"
  , "1 0.0/2 0.52 -> 1.9/4 0.0/5 0.0/6 0.0/7 0.0/8 0.0/10 0.0/11 0.0/12 0.0/13 0.0/14 0.0/15 0.0/17 0.0/18 0.0/"
  , "19 0.0/20 0.0/21 0.0/22 0.0/23 0.0/24 0.0/25 0.0/27 0.0/33 0.8 -> -0.41/34 0.0/35 0.0/36 -0.5/37 0.0/38 0.0/"
  , "80 0.0 -> 1.0/105 0.5/155 0.0/157 0.0/185 0.0/193 0.5/196 0.0/505 0.5/506 0.0/507 0.0/515 0.0/517 0.0/518 0.0/"
  , "629 0.5/637 0.0/646 0.0/647 0.0/649 0.5/650 0.0/652 0.5/653 0.0/656 0.0/659 0.5/662 0.5/663 0.0/664 0.0/665 0.0/"
  , "675 0.0/676 0.0/678 0.5/682 0.5/683 -0.15/684 0.0/685 0.0/690 0.5/692 0.0/693 0.6 -> -1.0/753 0.0/756 0.0/"
  , "758 0.0/759 0.5/760 0.0/764 0.0/765 0.0/769 0.5/773 0.5/795 0.25/796 0.0/799 0.5/841 0.0/842 0.0/879 0.0/"
  , "880 0.0/11001 0.0627451/"
  , "end 83/" ])

handShape :: Unsaved
handShape = Unsaved
  { unBase = IM.union
      (IM.fromList [ (2, 0.52), (33, 0.8), (36, -0.5), (105, 0.5), (193, 0.5), (505, 0.5), (629, 0.5), (649, 0.5), (652, 0.5)
                   , (659, 0.5), (662, 0.5), (678, 0.5), (682, 0.5), (683, -0.15), (690, 0.5), (693, 0.6), (759, 0.5)
                   , (769, 0.5), (773, 0.5), (795, 0.25), (799, 0.5), (11001, 0.0627451) ])
      (IM.fromList [ (spId p, 0) | p <- shapeParams ])
  , unChanges = IM.fromList [(2, 1.9), (33, -0.41), (80, 1), (693, -1)] }

-- | The same shape but for its Body Thickness (34), and that one is changed.
thickShape :: Unsaved
thickShape = Unsaved (IM.insert 34 1.5 (unBase handShape)) (IM.fromList [(34, -0.7)])

-- | Both in one text, the thick one first.
twoText :: ByteString
twoText = B8.unlines (top ++ map thick mine ++ ["shape"] ++ mine ++ ["end 166"])
  where
    (top, behind) = splitAt 2 (B8.lines handText)
    mine = take 83 behind
    thick l = case B8.words l of
      "34" : _  -> "34 1.5 -> -0.7"
      k : w : _ -> k <> " " <> w
      _         -> l

-- ---------------------------------------------------------------------------
-- 1. The text
-- ---------------------------------------------------------------------------

-- | A text with one line changed, and a planted fault: a reader that takes that line for the right one.
data Damage = Damage String ByteString ByteString String

damages :: [Damage]
damages =
  [ Damage "another version" "OpenGirl: changes of a shape that are not saved yet. Version 1."
      "OpenGirl: changes of a shape that are not saved yet. Version 2." "the version is not looked at"
  , Damage "a slider nobody knows" "4 0.0" "3 0.0" "it counts as the next one"
  , Damage "a saved weight that is no number" "4 0.0" "4 NaN" "no number counts as 0"
  , Damage "a changed weight that is no number" "33 0.8 -> -0.41" "33 0.8 -> NaN" "no number counts as the saved one"
  , Damage "a saved weight above the slider's range" "4 0.0" "4 1.01" "it is held to the range"
  , Damage "a changed weight below the slider's range" "33 0.8 -> -0.41" "33 0.8 -> -2.31" "it is held to the range"
  , Damage "a wrong count" "end 83" "end 82" "the count is not looked at"
  ]

-- | The text with this line instead of that one.
instead :: ByteString -> ByteString -> ByteString -> ByteString
instead that this text = B8.unlines [ if l == that then this else l | l <- B8.lines text ]

-- | Every weight to its last bit, so that 0 and -0 are not the same.
bits :: [Unsaved] -> [[(Int, Word32)]]
bits us = [ [ (k, castFloatToWord32 w) | (k, w) <- IM.toList ws ] | entry <- us, ws <- [unBase entry, unChanges entry] ]

-- | Any weight a slider can have: its ends, 0 from both sides, two decimals, and what no slider position gives.
weightOf :: ShapeParam -> Gen Float
weightOf p = max (spMin p) . min (spMax p) <$> oneof
  [ elements [spMin p, spMax p, spDef p, 0, negate 0]
  , choose (spMin p, spMax p)
  , (/ 1000000) <$> choose (spMin p, spMax p)
  , (\n -> fromIntegral (n :: Int) / 100) <$> choose (-300, 300) ]

shapes :: Gen [Unsaved]
shapes = choose (0, 3) >>= \n -> vectorOf n $ do
  base <- mapM weighed shapeParams
  changes <- sublistOf shapeParams >>= mapM weighed
  pure (Unsaved (IM.fromList base) (IM.fromList changes))
  where weighed p = (,) (spId p) <$> weightOf p

textCases :: Tally -> IO ()
textCases t = do
  let reads83 reader = reader handText == Just [handShape]
  check t "a text written by hand says what it says" (reads83 decodeUnsaved)
  check t "NEG: the saved weights are taken for the changes -> REJECTED"
    (not (reads83 (fmap (map (\s -> s { unChanges = IM.intersection (unBase s) (unChanges s) })) . decodeUnsaved)))
  check t "and it comes out the same" (encodeUnsaved [handShape] == handText)
  check t "two shapes in one text, read and written" (decodeUnsaved twoText == Just [thickShape, handShape]
                                                      && encodeUnsaved [thickShape, handShape] == twoText)
  check t "nothing unsaved is a text, too" (decodeUnsaved (encodeUnsaved []) == Just [])
  law t "every Float comes back to its last bit" $ forAll shapes $ \us ->
    fmap bits (decodeUnsaved (encodeUnsaved us)) == Just (bits us)
  let twoDecimals = IM.map (\w -> fromIntegral (round (w * 100) :: Int) / 100)
  negLaw t "NEG: weights with two decimals" $ forAll shapes $ \us ->
    fmap bits (decodeUnsaved (encodeUnsaved [ Unsaved (twoDecimals (unBase s)) (twoDecimals (unChanges s)) | s <- us ])) == Just (bits us)

  let cuts = [ B.take n handText | n <- [0 .. B.length handText - 1] ] ++ [ B.take n twoText | n <- [0, 97 .. B.length twoText - 1] ]
      neverHalf reader = all (isNothing . reader) cuts
      withEnd text = if "\n" `B.isSuffixOf` text then text <> "end 83\n" else text
  check t ("a text that was cut short gives nothing, wherever the cut is (" ++ show (length cuts) ++ " cuts)") (neverHalf decodeUnsaved)
  check t "NEG: a missing last line is not missed -> REJECTED" (not (neverHalf (decodeUnsaved . withEnd)))
  forM_ damages $ \(Damage what line other fault) -> do
    let refuses reader = isNothing (reader (instead line other handText))
    check t (what ++ ": nothing") (refuses decodeUnsaved)
    check t ("NEG: " ++ fault ++ " -> REJECTED") (not (refuses (decodeUnsaved . instead other line)))
  let without = B8.unlines (filter (/= "4 0.0") (B8.lines handText))
      broken =
        [ B8.unlines (drop 1 (B8.lines handText)), instead "shape" "Shape" handText, instead "end 83" "end 82" without
        , instead "4 0.0" "4 Infinity" handText, instead "4 0.0" "4 1.0e-2" handText, instead "4 0.0" "4 0.00" handText
        , instead "4 0.0" "4" handText, instead "4 0.0" "4 0.0 - 0.1" handText, instead "4 0.0" "4 0.0\n4 0.0" handText
        , instead "end 83" "end 84" (instead "4 0.0" "4 0.0\n4 0.0" handText)
        , handText <> "end 83\n", handText <> handText, B.concat [ l <> "\r\n" | l <- B8.lines handText ] ]
  check t ("texts with other damage: nothing (" ++ show (length broken) ++ " texts)") (all (isNothing . decodeUnsaved) broken)
  check t "8 shapes are read, 9 are not"
    ([ fmap length (decodeUnsaved (encodeUnsaved (replicate n handShape))) | n <- [8, 9] ] == [Just 8, Nothing])

-- ---------------------------------------------------------------------------
-- 2. The changes
-- ---------------------------------------------------------------------------

wireIds :: [Int]
wireIds = sort (map vpId wireVisualParams)

-- | The slider bytes of an avatar with these weights. What is no slider is 128.
answer :: Weights -> [Word8]
answer ws = [ maybe 128 (uncurry toWireByte) ((,) <$> shapeParam i <*> IM.lookup i ws) | i <- wireIds ]

changeCases :: Tally -> IO ()
changeCases t = do
  let readable unsaved e = decodeUnsaved (encodeUnsaved [unsaved e]) == Just [unsaved e]
      asTheyAre e = Unsaved (savedWeights e) (changedWeights e)
      tallest = openEdit (IM.fromList [ (33, fromWireByte p 255) | Just p <- [shapeParam 33] ])
  check t "the highest byte of Height is a hair above its range" (maybe False (> 2) (IM.lookup 33 (savedWeights tallest)))
  check t "the tallest shape can be read again all the same" (readable unsavedOf tallest)
  check t "NEG: the weights go into the file as they are -> REJECTED" (not (readable asTheyAre tallest))
  let ids = map spId shapeParams
      wild = (,) <$> listOf ((,) <$> elements ids <*> choose (-9, 9)) <*> listOf ((,) <$> elements ids <*> choose (0, 100))
  law t "whatever a shape holds and wherever its sliders go, it can be read again" $ forAll wild $ \(held, moves) ->
    readable unsavedOf (foldl (\e (now, (k, n)) -> setPercent now k n e) (openEdit (IM.fromList held)) (zip [0, 10 ..] moves))
  let edit = setPercent 9 33 50 (setPercent 1 2 90 (openEdit (unBase thickShape)))
  check t "the changes of an edit: the moved sliders, on every saved weight"
    (unsavedOf edit == Unsaved (unBase thickShape) (IM.filterWithKey (\k _ -> k `elem` [2, 33]) (nowWeights edit)))

  let bytes = answer (unBase handShape)
      beside k d = [ if i /= k then b else if b > 250 then b - d else b + d | (i, b) <- zip wireIds bytes ]
      knows fits = fits handShape bytes
        && and [ fits handShape (beside (spId p) 1) && not (fits handShape (beside (spId p) 2)) | p <- shapeParams ]
        && fits handShape [ if isJust (shapeParam i) then b else 7 | (i, b) <- zip wireIds bytes ]
        && not (fits handShape (take 252 bytes)) && not (fits handShape [])
  check t "they know their shape: a step of rounding fits, two steps on any slider don't, a short list never does" (knows fitsShape)
  check t "NEG: only the changed sliders are compared -> REJECTED"
    (not (knows (\s -> shownByServer (IM.intersection (unBase s) (unChanges s)))))

  let new   = handShape { unChanges = IM.fromList [(33, 1.5)] }
      old   = Unsaved (IM.insert 33 0.78 (unBase handShape)) (IM.fromList [(33, -2), (2, 2.5)])    -- 0.78 is one step beside 0.8
      many  = [ Unsaved (IM.insert 38 (fromIntegral n / 10) (unBase handShape)) (IM.fromList [(38, 1)]) | n <- [-10 .. 9 :: Int] ]
      oneEach f = f [new, thickShape, old, handShape { unChanges = IM.empty }]
                    == [new { unChanges = IM.fromList [(2, 2.5), (33, 1.5)] }, thickShape]
        && f many == take 8 many && null (f [handShape { unChanges = IM.empty }])
  check t "the file has one entry for each shape: the newest number counts, no change is lost; at most 8, the newest" (oneEach tidy)
  check t "NEG: the oldest number counts -> REJECTED" (not (oneEach (reverse . tidy . reverse)))
  check t "NEG: only the newest changes of a shape stay -> REJECTED"
    (not (oneEach (take 8 . nubBy (\a b -> sameNumbers (unBase a) (unBase b)) . filter (not . IM.null . unChanges))))

-- ---------------------------------------------------------------------------
-- 3. The file
-- ---------------------------------------------------------------------------

fileCases :: Tally -> IO ()
fileCases t = do
  temp <- getTemporaryDirectory
  stamp <- getMonotonicTimeNSec
  let dir    = temp </> ("unsaved-shape-selftest-" ++ show stamp)
      folder = dir </> "shapes"
      file   = folder </> "unsaved a.txt"
      half   = B.take 400 handText
  createDirectory dir     -- throws when it is there already, so what is taken away at the end is ours

  none <- readUnsaved file
  nothing <- writeUnsaved file []
  check t "no file and no folder: nothing is unsaved, and that is no error" (none == Right [] && nothing == Right ())

  wrote <- writeUnsaved file [handShape]
  text <- B.readFile file
  names <- listDirectory folder
  back <- readUnsaved file
  check t "written: the folder is there, the file holds the text, and nothing else is left beside it"
    (wrote == Right () && text == handText && names == ["unsaved a.txt"])
  check t "read: the same changes" (back == Right [handShape])

  wrote2 <- writeUnsaved file [thickShape, handShape]
  text2 <- B.readFile file
  names2 <- listDirectory folder
  check t "written over: the new text is in its place" (wrote2 == Right () && text2 == twoText && names2 == ["unsaved a.txt"])

  away <- writeUnsaved file []
  there <- doesFileExist file
  back2 <- readUnsaved file
  check t "nothing unsaved any more: the file is taken away" (away == Right () && not there && back2 == Right [])

  B.writeFile file half
  cut <- readUnsaved file
  cutNames <- listDirectory folder
  half2 <- B.readFile (file ++ ".unreadable")
  check t "half a file: no changes, and it is whole beside its old place" (cut == Right [] && cutNames == ["unsaved a.txt.unreadable"] && half2 == half)
  wrote3 <- writeUnsaved file [handShape]
  back3 <- readUnsaved file
  check t "after that changes are kept again" (wrote3 == Right () && back3 == Right [handShape])

  removeFile (file ++ ".unreadable")
  removeFile file
  createDirectory file
  B.writeFile (file </> "inside") "x"
  noRead <- readUnsaved file
  noWrite <- writeUnsaved file [handShape]
  inside <- B.readFile (file </> "inside")
  names3 <- listDirectory folder
  check t "a folder with that name can't be read or written over: two reasons, it is as it was, and nothing is left beside it"
    (isLeft noRead && isLeft noWrite && inside == "x" && names3 == ["unsaved a.txt"])
  let reasons = either (: []) (const []) noRead ++ either (: []) (const []) noWrite
      private rs = length rs == 2 && not (any ("unsaved a" `isInfixOf`) rs)
  check t "the reasons are for the log, so none of them holds the name of the file" (private reasons)
  check t "NEG: a reason with the name -> REJECTED" (not (private (map (++ file) reasons)))
  mapM_ (putStrLn . ("      " ++)) reasons

  removeDirectoryRecursive dir

-- ---------------------------------------------------------------------------
-- 4. When it is read and written
-- ---------------------------------------------------------------------------

data Rules = Rules
  { rWish :: Double -> [Unsaved] -> Keeper -> Keeper
  , rNext :: Bool -> Double -> Keeper -> Maybe (Task, Keeper)
  , rSays :: Double -> Either String [Unsaved] -> Keeper -> Keeper
  }

shipped :: Rules
shipped = Rules wish nextTask fileSays

data KeeperCase = KeeperCase String (Rules -> Bool) [(String, Rules)]

-- | What has to be done now, and the keeper once somebody does it.
task :: Rules -> Bool -> Double -> Keeper -> Maybe Task
task r ending now = fmap fst . rNext r ending now

begun :: Rules -> Bool -> Double -> Keeper -> Keeper
begun r ending now k = maybe k snd (rNext r ending now k)

-- | The file was read at 0 and holds this.
holding :: Rules -> [Unsaved] -> Keeper
holding r us = rSays r 0 (Right us) (begun r False 0 newKeeper)

keeperCases :: [KeeperCase]
keeperCases =
  [ KeeperCase "the file is read first; until then nothing is written, not even at the end of the program"
      (\r -> let k = rWish r 0 mine newKeeper
                 reading = begun r False 9 k
                 known = rSays r 9 (Right theirs) reading
             in [ task r ending 9 k | ending <- [False, True] ] == [Just ReadIt, Just ReadIt]
                && all isNothing [ task r ending 99 reading | ending <- [False, True] ] && unsettled reading
                && task r False 11 (rWish r 9 (mine ++ theirs) known) == Just (WriteIt (mine ++ theirs)))
      [ ("a quick first change takes the place of the old ones", shipped { rNext = \e now k ->
            nextTask e now (if krStand k == Unread then k { krStand = Holds [] } else k) }) ]
  , KeeperCase "a change is written two seconds later, at the end of the program at once, and no change is no work"
      (\r -> let k = rWish r 10 mine (holding r [])
             in [ task r False now k | now <- [10, 11.9, 12] ] == [Nothing, Nothing, Just (WriteIt mine)]
                && task r True 10 k == Just (WriteIt mine) && unsettled k
                && task r True 99 (holding r mine) == Nothing && not (unsettled (holding r mine))
                && task r True 99 (rWish r 10 mine (holding r mine)) == Nothing
                && task r False 12 (rWish r 10 [] (holding r mine)) == Just (WriteIt []))
      [ ("it is written at once", shipped { rNext = \_ now k -> nextTask True now k })
      , ("the end of the program waits, too", shipped { rNext = \_ now k -> nextTask False now k }) ]
  , KeeperCase "changes that follow without a pause don't put the write off"
      (\r -> let k = rWish r 13 [thickShape] (rWish r 11.5 theirs (rWish r 10 mine (holding r [])))
             in task r False 12 (rWish r 11.5 theirs (rWish r 10 mine (holding r []))) == Just (WriteIt theirs)
                && task r False 13 k == Just (WriteIt [thickShape]))
      [ ("every change starts the two seconds anew", shipped { rWish = \now us k -> wish now us k { krWish = Nothing } }) ]
  , KeeperCase "what is taken back within the two seconds is never written"
      (\r -> let k = rWish r 11 theirs (rWish r 10 mine (holding r theirs)) in isNothing (task r True 99 k) && not (unsettled k))
      [ ("it is written all the same", shipped { rWish = \now us k -> k { krWish = Just (Wish now us) } }) ]
  , KeeperCase "one write at a time, and the newest wish wins"
      (\r -> let writing = begun r False 12 (rWish r 10 mine (holding r []))
                 busy = rWish r 14 [thickShape] (rWish r 13 theirs writing)
                 done = rSays r 20 (Right mine) busy
             in all isNothing [ task r ending 19 busy | ending <- [False, True] ] && unsettled busy
                && task r False 20 done == Just (WriteIt [thickShape])
                && not (unsettled (rSays r 21 (Right [thickShape]) (begun r False 20 done))))
      [ ("two at a time", shipped { rNext = \e now k -> nextTask e now (case krStand k of { Writing was _ -> k { krStand = Holds was }; _ -> k }) })
      , ("the end of a write forgets the wish", shipped { rSays = \now said k -> (fileSays now said k) { krWish = Nothing } }) ]
  , KeeperCase "a file that can't be read is left alone for the whole session, and the window knows it"
      (\r -> let k = rSays r 1 (Left "Win32 error 5") (begun r False 0 newKeeper)
             in and [ isNothing (task r ending now (rWish r now mine k)) | ending <- [False, True], now <- [2, 99] ]
                && not (keeps k) && not (unsettled k) && keeps (holding r []))
      [ ("it passes for an empty one", shipped { rSays = \now said k -> fileSays now (if krStand k == Reading then Right [] else said) k }) ]
  , KeeperCase "a write that goes wrong: the window knows it, and two seconds later it is tried again, with the newest"
      (\r -> let writing = begun r False 12 (rWish r 10 mine (holding r theirs))
                 failed = rSays r 12 (Left "Win32 error 112") writing
                 newer = rSays r 13 (Left "Win32 error 112") (rWish r 12.5 [thickShape] writing)
             in not (keeps failed) && unsettled failed
                && [ task r False now failed | now <- [12, 13.9, 14] ] == [Nothing, Nothing, Just (WriteIt mine)]
                && task r True 12 failed == Just (WriteIt mine) && task r False 15 newer == Just (WriteIt [thickShape])
                && keeps (rSays r 14 (Right mine) (begun r False 14 failed)))
      [ ("it is given up", shipped { rSays = \now said k -> case (krStand k, said) of
            (Writing was _, Left _) -> k { krStand = Holds was, krFailed = True }
            _ -> fileSays now said k })
      , ("nobody is told", shipped { rSays = \now said k -> (fileSays now said k) { krFailed = False } }) ]
  ]
  where
    mine = [handShape]
    theirs = [thickShape, handShape]

-- ---------------------------------------------------------------------------
-- 5. A program that is killed while it writes
-- ---------------------------------------------------------------------------

-- | Two lists as long as they get. No line about a slider is the same in both.
fullLists :: [[Unsaved]]
fullLists =
  [ [ Unsaved (IM.insert 38 (fromIntegral n / 10) (unBase handShape)) (IM.fromList [ (spId p, end p) | p <- shapeParams ])
    | n <- [1 .. mostUnsaved] ]
  | end <- [spMin, spMax] ]

-- | This program as a child. It waits for its turn, and then it writes the two lists one after the other, without a pause,
-- until it is killed. After 10 seconds it stops by itself, so that none goes on when the parent is gone.
writer :: String -> FilePath -> IO ()
writer how file = do
  _ <- getLine
  start <- getMonotonicTime
  let write us = if how == "whole" then void (writeUnsaved file us) else inPlace file (encodeUnsaved us)
      go = do
        mapM_ write fullLists
        now <- getMonotonicTime
        when (now - start < 10) go
  mapM_ write fullLists
  putStrLn "writing" >> hFlush stdout
  go

-- | The planted fault: the text goes straight into the file, a few bytes at a time.
inPlace :: FilePath -> ByteString -> IO ()
inPlace file text = void (try (withBinaryFile file WriteMode (`pieces` text)) :: IO (Either IOException ()))
  where pieces h rest = unless (B.null rest) $ B.hPut h (B.take 16 rest) >> hFlush h >> pieces h (B.drop 16 rest)

data Child = Child !Handle !Handle !ProcessHandle

startChild :: String -> FilePath -> IO Child
startChild how file = do
  exe <- getExecutablePath
  (Just hin, Just out, _, ph) <- createProcess (proc exe ["--write", how, file]) { std_in = CreatePipe, std_out = CreatePipe }
  pure (Child hin out ph)

-- | On Windows this is TerminateProcess: the child gets no chance to finish anything.
killChild :: Child -> IO ()
killChild (Child hin out ph) = terminateProcess ph >> waitForProcess ph >> hClose hin >> hClose out

-- | So many children are killed while they write, one after the other. After each: does the file hold one of the two lists,
-- all of it, and what is in the folder? It ends with the first file that doesn't. Four wait ahead for their turn, because
-- a child takes longer to start than it lives.
killWriters :: String -> FilePath -> Int -> IO [(Bool, [FilePath])]
killWriters how file kills = mapM (const (startChild how file)) [1 .. 4 :: Int] >>= go kills
  where
    go n (child@(Child hin out _) : waiting) | n > 0 = do
      hPutStrLn hin "your turn" >> hFlush hin
      _ <- hGetLine out      -- it has written both lists once and goes on
      generate (choose (5000, 60000)) >>= threadDelay
      killChild child
      said <- readUnsaved file
      names <- listDirectory (takeDirectory file)
      next <- startChild how file
      let whole = said `elem` map Right fullLists
      ((whole, names) :) <$> go (if whole then n - 1 else 0) (waiting ++ [next])
    go _ waiting = [] <$ mapM_ killChild waiting

killCases :: Tally -> IO ()
killCases t = do
  temp <- getTemporaryDirectory
  begin <- getMonotonicTimeNSec
  let dir   = temp </> ("unsaved-shape-selftest-killed-" ++ show begin)
      name  = "unsaved a.txt"
      file  = dir </> "whole" </> name
      fault = dir </> "in place" </> name
  createDirectory dir
  createDirectory (takeDirectory fault)

  seen <- killWriters "whole" file 40
  check t "killed while it writes, 40 times: the file holds the one list or the other, and all of it" (length seen == 40 && all fst seen)
  let left = length (filter ((name ++ ".new") `elem`) (map snd seen))
  B.writeFile (file ++ ".new") (B.take 400 handText)     -- what a kill leaves now and then, here for certain
  wrote <- writeUnsaved file [thickShape]
  names <- listDirectory (takeDirectory file)
  back <- readUnsaved file
  check t "a kill leaves one temporary file at most, and the next write takes it away"
    (all (all (`elem` [name, name ++ ".new"]) . snd) seen && wrote == Right () && names == [name] && back == Right [thickShape])

  broken <- killWriters "in place" fault 40
  check t "NEG: the same text straight into the file, a few bytes at a time -> REJECTED" (any (not . fst) broken)
  removeDirectoryRecursive dir
  end <- getMonotonicTimeNSec
  putStrLn ("      a temporary file was left by " ++ show left ++ " of " ++ show (length seen) ++ " kills; the planted fault was found at kill "
            ++ show (length broken) ++ "; all of it took " ++ show ((end - begin) `div` 1000000) ++ " ms")

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--write", how, file] -> writer how file
    _                      -> allCases

allCases :: IO ()
allCases = do
  t <- Tally <$> newIORef 0 <*> newIORef 0
  textCases t
  changeCases t
  fileCases t
  killCases t
  check t "the two seconds by hand: 4.99 is too early after 3, 5 is not, the end never waits"
    ([timeToWrite False 4.99 3, timeToWrite False 5 3, timeToWrite True 3 3] == [False, True, True])
  forM_ keeperCases $ \(KeeperCase name ask planted) -> do
    check t name (ask shipped)
    forM_ planted $ \(fault, rules) -> check t ("NEG: " ++ fault ++ " -> REJECTED") (not (ask rules))
  bad <- readIORef (tFails t)
  n <- readIORef (tAll t)
  if bad == 0
    then putStrLn ("unsaved-shape-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("unsaved-shape-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure
