-- | shape-edit-selftest (lane-AVATAR, 2026-12-22): Viewer.Avatar.ShapeEdit, the numbers behind the body
-- and face sliders. No grid, no GPU. Exit 0 = every case PASS; each NEG is a planted fault that the same
-- check must reject.
--
-- 1. By hand: Height, Nose Size, Chin Cleft and Hand Size with numbers worked out on paper from
--    avatar_lad.xml; one slider reset while another one stays moved.
-- 2. Laws under random sequences of what a person can do: the saved numbers never move, a slider nobody
--    touched keeps its exact weight, "changed" means the whole number differs, Undo and Redo are exact,
--    the preview number changes whenever the picture does.
-- 3. One drag is one step for Undo, however long it rests, and two drags are two, however quick. Changes that were kept
--    from another time are one step, too.
-- 4. What the server says: a save, new numbers under the changes, the numbers in its answer; when two sets of numbers
--    are the same shape. The window begins with the bytes of a shape and ends a save with the numbers of its text: for
--    every slider at every whole number that leaves no change, and one Undo makes exactly the old one.
module Main (main) where

import Control.Monad (unless)
import Data.IORef
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sort)
import Data.Word (Word8)
import Numeric (readFloat, readSigned, showFFloat)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import Viewer.Avatar.ShapeEdit
import Viewer.Avatar.ShapeTable (ShapeParam(..), fromPercent, fromWireByte, shapeParam, shapeParams, toPercent, toWireByte)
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
  r <- quickCheckWithResult stdArgs { maxSuccess = 400, chatty = False } p
  check t name (isSuccess r)
  unless (isSuccess r) (putStrLn (output r))

-- | The same law must break on the planted fault.
negLaw :: Testable p => Tally -> String -> p -> IO ()
negLaw t name p = do
  r <- quickCheckWithResult stdArgs { maxSuccess = 400, chatty = False } p
  check t (name ++ " -> REJECTED") (not (isSuccess r))

-- ---------------------------------------------------------------------------
-- A person at the sliders
-- ---------------------------------------------------------------------------

height, chinCleft, noseSize, handSize :: Int
height = 33
chinCleft = 5
noseSize = 2
handSize = 675

-- | A shape with weights that are no whole numbers on the sliders.
crooked :: Weights
crooked = IM.fromList [(spId p, spMin p + (spMax p - spMin p) * 0.3371) | p <- shapeParams]

data Op
  = Move Int Int Double   -- slider, whole number, seconds since the last thing
  | LetGo
  | ResetSome [Int]
  | ResetAll
  | Undo
  | Redo
  | Hold Bool
  deriving (Show)

instance Arbitrary Op where
  arbitrary = frequency
    [ (8, Move <$> elements few <*> choose (-20, 130) <*> elements [0.05, 0.2, 0.6, 1.7])
    , (3, pure LetGo)
    , (1, ResetSome <$> sublistOf few)
    , (1, pure ResetAll)
    , (3, pure Undo)
    , (2, pure Redo)
    , (1, Hold <$> arbitrary)
    ]
    where few = [height, chinCleft, noseSize, handSize, 692, 11001]

-- | The state before the first thing a person does and after each one.
story :: ShapeEdit -> [Op] -> [ShapeEdit]
story st0 = map snd . scanl go (100, st0)
  where
    go (now, st) op = case op of
      Move k n dt  -> let now' = now + dt in (now', setPercent now' k n st)
      LetGo        -> (now, letGo st)
      ResetSome ks -> (now, resetIds ks st)
      ResetAll     -> (now, resetAll st)
      Undo         -> (now, undo st)
      Redo         -> (now, redo st)
      Hold b       -> (now, setHoldBefore b st)

-- | The state after the last one.
run :: ShapeEdit -> [Op] -> ShapeEdit
run st0 ops = foldl (\_ st -> st) st0 (story st0 ops)

touched :: [Op] -> IS.IntSet
touched ops = IS.fromList [k | Move k _ _ <- ops]

-- | Sliders nobody touched hold the very same weight as the shape does.
leftAlone :: Weights -> IS.IntSet -> Weights -> Bool
leftAlone held hands out = and [IM.lookup k out == Just w | (k, w) <- IM.toList held, not (IS.member k hands)]

-- | Planted fault: a save that writes every slider's whole number back.
writeBackAll :: ShapeEdit -> Weights
writeBackAll st = IM.fromList [(spId p, fromPercent p (percentOf (spId p) st)) | p <- shapeParams]

-- | The window draws our avatar anew only when this number has changed, so it has to change with the bytes.
tellsNewPicture :: (ShapeEdit -> Int) -> [ShapeEdit] -> Bool
tellsNewPicture number states =
  and [number a /= number b || picture a == picture b | (a, b) <- zip states (drop 1 states)]
  where picture st = previewBytes st (replicate 253 128)

-- ---------------------------------------------------------------------------
-- Cases
-- ---------------------------------------------------------------------------

handCases :: Tally -> IO ()
handCases t = do
  let flat = openEdit (IM.fromList [(height, 0), (chinCleft, 0), (noseSize, 0.52)])
      tall = setPercent 1 height 72 flat
  -- Height runs from -2.3 to 2: 0 is 2.3 / 4.3 = 53.49 -> 53; 72 is -2.3 + 0.72 * 4.3 = 0.796, stored 0.80.
  check t "Height 0 shows 53" (percentOf height flat == 53)
  check t "Height to 72: weight 0.80, shows 72, one change"
    (IM.lookup height (nowWeights tall) == Just 0.8 && percentOf height tall == 72 && changeCount tall == 1)
  check t "the saved number still shows 53" (savedPercentOf height tall == 53)
  -- Nose Size runs from -0.8 to 2.5: 0.52 is 1.32 / 3.3 = 40.
  check t "Nose Size 0.52 shows 40" (percentOf noseSize flat == 40)
  check t "back at 53 by hand: the exact weight returns, no change left"
    (let back = setPercent 9 height 53 tall in IM.lookup height (nowWeights back) == Just 0 && changeCount back == 0)
  -- Chin Cleft runs from -0.1 to 1: 37 is -0.1 + 0.37 * 1.1 = 0.307, stored 0.31, and 0.41 / 1.1 = 37.27.
  check t "Chin Cleft to 37: weight 0.31, shows 37"
    (let c = setPercent 1 chinCleft 37 flat in percentOf chinCleft c == 37 && IM.lookup chinCleft (nowWeights c) == Just 0.31)
  -- Hand Size runs from -0.3 to 0.3: 34 would be -0.096. The text of a shape has two decimals: -0.10, and that is 33.
  check t "Hand Size to 34 snaps to 33, what a shape can hold"
    (let c = setPercent 1 handSize 34 flat in percentOf handSize c == 33 && IM.lookup handSize (nowWeights c) == Just (-0.1))
  check t "the weights that go into a save are the new ones, of the moved sliders alone"
    (changedWeights tall == IM.fromList [(height, 0.8)])
  let two = setPercent 3 noseSize 90 tall
      putsBackHeight reset =
        let st = reset two
        in changedIds st == [noseSize] && percentOf height st == 53 && percentOf noseSize st == 90
             && nowWeights (undo st) == nowWeights two
  check t "a reset puts back the sliders it names and no other, as one step" (putsBackHeight (resetIds [height]))
  check t "NEG: a reset that puts back everything -> REJECTED" (not (putsBackHeight resetAll))
  check t "130 and -20 stop at 100 and 0"
    (percentOf height (setPercent 1 height 130 flat) == 100 && percentOf height (setPercent 1 height (-20) flat) == 0)
  check t "a slider that doesn't exist changes nothing" (changeCount (setPercent 1 999999 50 flat) == 0)
  check t "a shape without a line for Leg Length stands at that slider's default"
    (IM.lookup 692 (savedWeights flat) == fmap spDef (shapeParam 692))
  check t "a slider moved onto the saved number by snapping counts as not changed"
    -- Hand Size runs from -0.3 to 0.3. Saved -0.0999 shows 33; 34 would be -0.096, stored -0.10, which shows 33 too.
    (let h = openEdit (IM.fromList [(handSize, -0.0999)])
     in savedPercentOf handSize h == 33 && changeCount (setPercent 1 handSize 34 h) == 0)
  check t "a weight that is no number is not taken over"
    (IM.lookup height (savedWeights (openEdit (IM.fromList [(height, 0 / 0)]))) == fmap spDef (shapeParam height))
  check t "the positions that are hard to round are stored as Linden's viewer writes them"
    (length hardOnes > 100 && and [ hundredths k n == Just w | [k, n, w] <- hardOnes ])
  check t "and so is every position of every slider (the sum over 0..100, in hundredths)"
    (length allSums == length shapeParams && and [ (sum <$> mapM (hundredths k) [0 .. 100]) == Just s | [k, s] <- allSums ])
  check t "NEG: a Float times 100 rounds the hard ones wrong -> REJECTED"
    (and [ fmap (\p -> round (fromPercent p n * 100)) (shapeParam k) /= Just w | [k, n, w] <- hardOnes ])
  check t "every stored weight survives two decimals of text"
    (and [ reread w == w | p <- shapeParams, n <- [0 .. 100], let w = storedWeight p n ])
  check t "except for the two short sliders, every whole number can be stored"
    (and [ percentOf (spId p) (setPercent 1 (spId p) n flat) == n
         | p <- shapeParams, spMax p - spMin p >= 0.99, n <- [0 .. 100] ])
  where
    reread :: Float -> Float
    reread w = case readSigned readFloat (showFFloat (Just 2) w "") of
      [(x, "")] -> x
      _         -> 0 / 0

lawCases :: Tally -> IO ()
lawCases t = do
  let start = openEdit crooked
  law t "whatever a person does, the saved numbers stay" $ \ops ->
    savedWeights (run start ops) == savedWeights start
  law t "a slider nobody touched keeps its exact weight" $ \ops ->
    leftAlone (savedWeights start) (touched ops) (nowWeights (run start ops))
  negLaw t "NEG: a save that writes every whole number back" $ \ops ->
    leftAlone (savedWeights start) (touched ops) (writeBackAll (run start ops))
  law t "changed = the whole number on screen differs from the saved one" $ \ops ->
    let st = run start ops
    in and [isChanged k st == (percentOf k st /= savedPercentOf k st) | k <- IM.keys (nowWeights st)]
  law t "the change count is the number of changed sliders" $ \ops ->
    let st = run start ops in changeCount st == length (changedIds st) && changedIds st == sort (changedIds st)
  law t "Undo takes back exactly the last step, Redo brings it back" $ \ops (Positive gap) ->
    let st    = run start ops
        moved = setPercent (1e6 + gap) 692 (if percentOf 692 st == 20 then 80 else 20) st
    in nowWeights (undo moved) == nowWeights st && nowWeights (redo (undo moved)) == nowWeights moved
  let places :: Gen [(Int, Double)]    -- where a drag goes, and how long it rests before each move
      places = listOf1 ((,) <$> choose (0, 100) <*> choose (0, dragGapSecs))
      dragged st moves = snd (foldl (\(now, s) (n, rest) -> (now + rest, setPercent (now + rest) height n s)) (1e6, st) moves)
      secondIsOwn end ops = forAll places $ \moves ->
        let first  = end (dragged (run start ops) moves)
            second = setPercent (1e6 + sum (map snd moves) + 0.01) height (if percentOf height first == 30 then 60 else 30) first
        in nowWeights (undo second) == nowWeights first
  law t "a whole drag is one step, whatever was before it, wherever it goes and rests; back at its start it is none" $ \ops ->
    forAll places $ \moves ->
      let st = run start ops
          moved = letGo (dragged st moves)
      in if nowWeights moved == nowWeights st then canUndo moved == canUndo st else nowWeights (undo moved) == nowWeights st
  law t "a second drag right after it is a step of its own" (secondIsOwn letGo)
  negLaw t "NEG: nobody says that the slider was let go" (secondIsOwn id)
  law t "Undo all leaves nothing changed, and Undo takes it back" $ \ops ->
    let st = run start ops; clean = resetAll st
    in changeCount clean == 0 && (changeCount st == 0 || nowWeights (undo clean) == nowWeights st)
  law t "undoing everything ends at the saved numbers" $ \ops ->
    let st = run start (take 40 ops)
    in nowWeights (iterate undo st !! 60) == savedWeights start
  law t "whenever the bytes for our avatar change, so does the preview number" $ \ops ->
    tellsNewPicture previewSerial (story start ops)
  negLaw t "NEG: a preview number that stands still" $ \ops ->
    tellsNewPicture (const 0) (story start ops)
  law t "a new picture only when something moved" $ \ops ->
    let st = run start ops
    in and [previewSerial (setPercent 1e6 k (percentOf k st) st) == previewSerial st | k <- IM.keys (nowWeights st)]

dragCases :: Tally -> IO ()
dragCases t = do
  let start      = openEdit crooked
      pull gap k = foldl (\st i -> setPercent (10 + gap * fromIntegral i) k (40 + i) st) start [1 .. 30 :: Int]
      oneUndo st = nowWeights (undo st) == nowWeights start
  check t "a drag over 30 numbers is one step" (oneUndo (pull 0.05 height))
  check t "NEG: 30 separate moves pass for one step -> REJECTED" (not (oneUndo (pull (dragGapSecs + 0.5) height)))
  check t "two sliders right after each other are two steps"
    (nowWeights (undo (setPercent 11.55 noseSize 80 (pull 0.05 height))) == nowWeights (pull 0.05 height))
  check t "a drag that ends where it began leaves no step"
    (let there = setPercent 1 height 60 start; back = setPercent 1.2 height (percentOf height start) there
     in not (canUndo back) && nowWeights back == nowWeights start)
  -- To 70, a rest, on to 80, let go; and a tenth of a second later down to 40.
  let twoDrags end rest =
        let one = end (setPercent (2 + rest) height 80 (setPercent 2 height 70 start))
            two = end (setPercent (2.1 + rest) height 40 one)
        in map (percentOf height) [undo one, undo two, undo (undo two)] == [percentOf height start, 80, percentOf height start]
  check t "a drag that rests for 50 seconds is one step, and a quick second one is another" (twoDrags letGo 50)
  check t "NEG: nobody says that the slider was let go -> REJECTED" (not (twoDrags id 50))
  check t "NEG: a rest ends the drag -> REJECTED" (not (twoDrags letGo (dragGapSecs + 1)))
  check t "when the end never comes, a move more than a minute later is a step of its own all the same"
    (percentOf height (undo (setPercent (2 + dragGapSecs + 1) height 40 (setPercent 2 height 70 start))) == 70)
  check t "a move after Undo clears Redo" (not (canRedo (setPercent 50 height 77 (undo (pull 0.05 height)))))
  check t "the undo list has an end"
    (let long = foldl (\st i -> letGo (setPercent (fromIntegral i) height (if even i then 10 else 90) st)) start [1 .. undoLimit + 50]
     in length (takeWhile canUndo (iterate undo long)) == undoLimit)
  -- Weights that no position of a slider gives: kept changes come back as they were, not as a slider would round them.
  let moved = pull 0.05 height
      kept  = IM.fromList [(height, 0.1234567), (noseSize, 1.2345678)]
      asOneStep put =
        let st = put kept moved
        in IM.lookup height (nowWeights st) == Just 0.1234567 && IM.lookup noseSize (nowWeights st) == Just 1.2345678
             && changedIds st == [noseSize, height] && savedWeights st == savedWeights moved
             && nowWeights (undo st) == nowWeights moved && nowWeights (redo (undo st)) == nowWeights st
             && previewSerial st /= previewSerial moved
  check t "kept changes go on to the last digit, as one step" (asOneStep putOn)
  check t "NEG: a step for every slider -> REJECTED"
    (not (asOneStep (\ws st -> IM.foldlWithKey' (\s k w -> putOn (IM.singleton k w) s) st ws)))
  check t "NEG: two decimals of them -> REJECTED"
    (not (asOneStep (putOn . IM.map (\w -> fromIntegral (round (w * 100) :: Int) / 100))))
  check t "what is no slider or no number is left out, and what is on already is no step"
    (let st = putOn (IM.fromList [(999999, 1), (chinCleft, 0 / 0), (height, 1 / 0)]) start
     in not (canUndo st) && nowWeights st == nowWeights start && not (canUndo (putOn (nowWeights start) start)))

-- | A server answer that shows these weights: every byte at 128 except the sliders'.
answer :: Weights -> [Word8]
answer ws =
  [ maybe 128 (\(p, w) -> toWireByte p w) ((,) <$> shapeParam i <*> IM.lookup i ws)
  | i <- sort (map vpId wireVisualParams) ]

byteOf :: Int -> [Word8] -> Maybe Word8
byteOf pid bytes = lookup pid (zip (sort (map vpId wireVisualParams)) bytes)

-- | A shape with every slider at this whole number, as its text holds it: with two decimals.
textAt :: Int -> Weights
textAt n = IM.fromList [(spId p, storedWeight p n) | p <- shapeParams]

-- | The same shape as the window gets to know it: the numbers in the server's bytes.
inBytes :: Weights -> Weights
inBytes ws = IM.fromList [(k, fromWireByte p (toWireByte p w)) | (k, w) <- IM.toList ws, Just p <- [shapeParam k]]

-- | The changed sliders after a save that wrote this text, and after one Undo on top of it.
type SavedThenUndone = Weights -> ShapeEdit -> ([Int], [Int])

marked :: (Weights -> ShapeEdit -> ShapeEdit) -> SavedThenUndone
marked mark text st = (changedIds saved, changedIds (undo saved))
  where saved = mark text st

-- | Planted fault: the end of the save goes by the whole numbers on screen, so 76 beside 77 is a slider that moved.
byWholeNumbers :: SavedThenUndone
byWholeNumbers text st =
  ( [k | (k, w) <- IM.toList (nowWeights st), Just p <- [shapeParam k], Just e <- [IM.lookup k text], toPercent p w /= toPercent p e]
  , snd (marked markSaved text st) )

-- | Planted fault: the steps for Undo keep the numbers of the bytes.
stepsStay :: SavedThenUndone
stepsStay text st =
  (fst (marked markSaved text st), [k | (k, w) <- IM.toList (nowWeights (undo st)), IM.lookup k text /= Just w])

-- | Each slider of a shape goes somewhere else and is saved, from every whole number: no change is left, and one Undo
-- makes that one and no other.
onlyTheMoved :: SavedThenUndone -> Bool
onlyTheMoved saved = and
  [ saved (IM.insert (spId p) (storedWeight p to) text) (setPercent 1 (spId p) to start) == ([], [spId p])
  | n <- [0 .. 100], let text = textAt n, let start = openEdit (inBytes text), let to = if n < 50 then n + 40 else n - 40
  , p <- shapeParams ]

-- | Height stands at its end here and beyond it in the text, and the text has no word about Hover, which stands at its
-- default: no slider stands elsewhere. Then nine do.
tellsApart :: (Weights -> Weights -> Int) -> Bool
tellsApart count = count here text == 0 && count here (foldr (\p -> IM.insert (spId p) (storedWeight p 20)) text nine) == 9
  where
    here = inBytes (IM.insert height 2 (textAt 50))
    text = IM.insert height 3.7 (IM.delete 11001 (textAt 50))
    nine = take 9 (drop 2 shapeParams)

serverCases :: Tally -> IO ()
serverCases t = do
  let start  = openEdit (IM.insert height 0 crooked)
      old    = answer (savedWeights start)
      tall   = setPercent 1 height 72 start
      others = [(i, b) | (i, b) <- zip (sort (map vpId wireVisualParams)) old, i /= height]
  -- (0 + 2.3) / 4.3 * 255 = 136.4 -> 136; (0.80 + 2.3) / 4.3 * 255 = 183.8 -> 183.
  check t "Height 0 is byte 136, Height 72 is byte 183"
    (byteOf height old == Just 136 && byteOf height (previewBytes tall old) == Just 183)
  check t "the preview changes no other byte"
    ([(i, b) | (i, b) <- zip (sort (map vpId wireVisualParams)) (previewBytes tall old), i /= height] == others)
  check t "nothing changed: the preview is the server's answer" (previewBytes start old == old)
  check t "Hold to see before shows the server's answer"
    (previewBytes (setHoldBefore True tall) old == old && holdingBefore (setHoldBefore True tall) && not (holdingBefore tall))
  check t "letting go shows the change again"
    (previewBytes (setHoldBefore False (setHoldBefore True tall)) old == previewBytes tall old)
  check t "a longer or shorter answer keeps its length"
    (length (previewBytes tall (old ++ [7, 7])) == length old + 2 && length (previewBytes tall (take 9 old)) == 9)
  let stored = nowWeights tall
      after  = markSaved stored tall
      new    = answer stored
  check t "after a save nothing is unsaved" (changeCount after == 0 && savedPercentOf height after == 72)
  check t "between the save and the answer the new body stays on screen"
    (byteOf height (previewBytes after old) == Just 183)
  check t "the new answer fits the saved numbers" (shownByServer stored new)
  check t "NEG: the old answer passes for the new look -> REJECTED" (not (shownByServer stored old))
  check t "NEG: an answer that is cut off passes -> REJECTED" (not (shownByServer stored (take 3 new)))
  check t "one step of rounding is no difference"
    (shownByServer stored [if i == height then b + 1 else b | (i, b) <- zip (sort (map vpId wireVisualParams)) new])
  law t "a change of two whole numbers or more is always seen in the bytes" $ \(Positive more) ->
    forAll (elements [p | p <- shapeParams, spMax p - spMin p >= 0.99]) $ \p ->
      let k  = spId p
          d  = 1 + more
          from = percentOf k start
          to = if from + d <= 100 then from + d else max 0 (from - d)
          st = setPercent 1 k to start
      in not (shownByServer (nowWeights st) old)
  check t "going back after a save is a new, unsaved change"
    (let u = undo after in changeCount u == 1 && percentOf height u == 53 && savedPercentOf height u == 72)
  check t "a slider that moved while the save was under way stays unsaved"
    (let st = markSaved stored (setPercent 60 noseSize 90 tall)
     in changedIds st == [noseSize] && percentOf noseSize st == 90)
  let other = rebaseOn (IM.map (* 0.5) crooked) tall
  check t "new saved numbers under a change: the change stays, the rest is new"
    (changedIds other == [height] && percentOf height other == 72
     && leftAlone (savedWeights (openEdit (IM.map (* 0.5) crooked))) (IS.singleton height) (nowWeights other))
  check t "and Undo then brings the old number back, as the only change"
    (let u = undo other in changedIds u == [height] && percentOf height u == 53)
  let shown = rebaseOn (inBytes stored) tall
  check t "the server shows the change: it is none any more, and Undo brings the old number back"
    (changeCount shown == 0 && changedIds (undo shown) == [height] && percentOf height (undo shown) == 53)
  check t "NEG: a change counts until the server shows the very same number -> REJECTED"
    (not (and [IM.lookup k (inBytes stored) == Just w | (k, w) <- IM.toList (changedWeights tall)]))
  check t "a save ends with the numbers of the text: no change is left, and one Undo is one change, for every slider at every whole number"
    (onlyTheMoved (marked markSaved))
  check t "the same when the server's answer comes before the end" (onlyTheMoved (marked (\text -> markSaved text . rebaseOn (inBytes text))))
  check t "NEG: the end goes by the whole numbers on screen -> REJECTED" (not (onlyTheMoved byWholeNumbers))
  check t "NEG: the steps for Undo keep the numbers of the bytes -> REJECTED" (not (onlyTheMoved stepsStay))
  -- Nose Width (517) at 4 is -.44, byte 10; at 5 it is -.43, byte 11.
  check t "a change of one byte step comes back with Undo, too"
    (marked markSaved (IM.insert 517 (-0.43) (textAt 4)) (setPercent 1 517 5 (openEdit (inBytes (textAt 4)))) == ([], [517]))
  check t "how many sliders stand elsewhere in a text: rounding, the end of a range and a missing number don't count"
    (tellsApart standElsewhere)
  check t "NEG: every number that is not the very same counts -> REJECTED"
    (not (tellsApart (\here text -> length [() | (k, w) <- IM.toList here, IM.lookup k text /= Just w])))
  -- Height 0.78 is byte 182 (182.65), one step beside the 183 of 0.80. Height 73 is 0.84, byte 186.
  let tellsShapes same = same stored stored && same stored (IM.insert height 0.78 stored)
        && not (same stored (nowWeights (setPercent 90 height 73 tall))) && not (same stored (IM.delete height stored))
  check t "the same shape: equal up to a step of rounding; another one: a whole number more, or a slider is missing"
    (tellsShapes sameNumbers)
  check t "NEG: only the very same numbers are the same shape -> REJECTED" (not (tellsShapes (==)))
  check t "NEG: the same sliders are the same shape -> REJECTED" (not (tellsShapes (\a b -> IM.keys a == IM.keys b)))

main :: IO ()
main = do
  t <- Tally <$> newIORef 0 <*> newIORef 0
  handCases t
  lawCases t
  dragCases t
  serverCases t
  bad <- readIORef (tFails t)
  n <- readIORef (tAll t)
  if bad == 0
    then putStrLn ("shape-edit-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("shape-edit-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure

-- ---------------------------------------------------------------------------
-- What Linden's viewer writes for a slider position
-- ---------------------------------------------------------------------------

-- | A stored weight in hundredths.
hundredths :: Int -> Int -> Maybe Int
hundredths k n = (\p -> round (storedWeight p n * 100)) <$> shapeParam k

-- | "33:5:-209" as numbers: slider, position, hundredths. Computed by lane-SPEC from the public source.
numbersIn :: String -> [Int]
numbersIn s = map read (words (map (\c -> if c == ':' then ' ' else c) s))

hardOnes, allSums :: [[Int]]
hardOnes = map numbersIn hardText
allSums  = map numbersIn sumText

hardText, sumText :: [String]
hardText = words (unwords
  [ "1:5:-19 1:85:165 2:5:-63 2:15:-31 2:65:135 2:75:167 4:1:-49 4:5:-43 4:7:-39 4:9:-37 4:13:-31 4:17:-25 4:21:-19 4:77:65"
  , "4:83:75 4:91:87 4:93:89 4:99:99 5:75:73 6:15:-11 6:85:81 10:3:-137 10:5:-127 10:59:115 10:69:161 10:71:169 10:85:233"
  , "10:87:241 10:99:295 13:1:1 13:7:11 13:13:19 13:15:23 13:17:25 13:21:31 13:31:47 13:65:97 13:69:103 13:77:115 13:83:125"
  , "13:87:131 13:91:137 13:93:139 13:99:149 14:1:-49 14:5:-43 14:7:-39 14:9:-37 14:13:-31 14:17:-25 14:21:-19 14:77:65"
  , "14:83:75 14:91:87 14:93:89 14:99:99 17:1:-49 17:5:-43 17:7:-39 17:9:-37 17:13:-31 17:17:-25 17:21:-19 17:77:65"
  , "17:83:75 17:91:87 17:93:89 17:99:99 19:7:-133 19:9:-127 19:11:-123 19:23:-93 19:31:-73 19:37:-57 21:1:-19 21:7:-9"
  , "21:25:17 21:29:23 21:59:69 21:63:75 21:65:77 21:67:81 21:69:83 21:75:93 21:77:95 21:81:101 21:87:111 21:89:113"
  , "21:97:125 24:1:-147 24:3:-139 24:5:-133 24:7:-125 24:15:-97 24:23:-69 24:29:-49 24:61:63 24:67:85 24:69:91 24:87:155"
  , "24:95:183 24:97:189 25:5:-69 25:85:115 27:1:-127 27:13:-97 27:21:-77 27:29:-57 33:5:-209 33:15:-165 507:1:-147"
  , "507:3:-139 507:5:-133 507:7:-125 507:15:-97 507:23:-69 507:29:-49 507:61:63 507:67:85 507:69:91 507:87:155 507:95:183"
  , "507:97:189 517:1:-49 517:5:-43 517:7:-39 517:9:-37 517:13:-31 517:17:-25 517:21:-19 517:77:65 517:83:75 517:91:87"
  , "517:93:89 517:99:99 647:1:-49 647:5:-43 647:7:-39 647:9:-37 647:13:-31 647:17:-25 647:21:-19 647:77:65 647:83:75"
  , "647:91:87 647:93:89 647:99:99 650:1:-127 650:13:-97 650:21:-77 650:29:-57 753:1:-47 753:7:-25 753:9:-19 753:23:31"
  , "753:29:51 753:35:73 753:39:87 753:55:143 753:61:163 753:67:185 753:69:191 753:77:219 753:87:255 753:95:283 753:97:289"
  , "753:99:297 759:3:-93 759:9:-77 759:11:-73 759:17:-57 759:23:-43 759:69:73 759:71:77 759:93:133 764:5:-41 764:65:61"
  , "879:1:-47 879:3:-43 879:37:43 879:49:73 879:51:77 879:69:123 879:71:127 879:73:133 879:87:167 879:93:183 880:1:-127"
  , "880:13:-97 880:21:-77 880:29:-57" ])
sumText = words (unwords
  [ "1:8580 2:8585 4:2523 5:4546 6:3531 7:0 8:5050 10:7575 11:5050 12:10100 13:7575 14:2523 15:5050 17:2523 18:5050"
  , "19:-2525 20:5050 21:5550 22:5050 23:5050 24:2527 25:3530 27:-486 33:-1511 34:4040 35:5050 36:-2020 37:-2020 38:0"
  , "80:5050 105:5050 155:2020 157:5050 185:0 193:5050 196:-5050 505:5050 506:0 507:2527 515:10100 517:2523 518:6060"
  , "629:5050 637:5050 646:-1514 647:2523 649:5050 650:-486 652:5050 653:5050 656:0 659:5050 662:5050 663:0 664:0 665:0"
  , "675:0 676:5050 678:5050 682:5050 683:-1010 684:5050 685:3030 690:5050 692:0 693:0 753:12626 756:0 758:0 759:2525"
  , "760:4040 764:3539 765:11110 769:5050 773:5050 795:5050 796:13130 799:5050 841:0 842:0 879:7576 880:-486 11001:0" ])
