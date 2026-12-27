{-# LANGUAGE OverloadedStrings #-}
-- | The work behind the upload window (Viewer.Upload.Look), with small files on the disk and a window that is not there.
--
-- 1. A good file is shown with all its numbers and pictures. Afterwards only what has changed is drawn again.
-- 2. A broken file, a folder and a file that is not there become a sentence, and the model from before stays.
-- 3. The file is followed: written in two halves it is read once and complete, a broken version leaves the old model in its
--    place, a deleted file changes nothing. What the creator has chosen stays.
-- 4. 200 files opened in a row end with the last one, and nothing of the others is ever shown. A file that would take hours
--    does not hold up the next one.
-- 5. Closed in the middle of reading or drawing, all threads end and no picture arrives any more. After every single test the
--    runtime itself is asked which threads are still there.
-- 6. A model that takes too long to draw, and errors in our own code, end neither thread.
-- 7. The buttons for lighter levels: other numbers and pictures without reading the file again, and the way back; five clicks at
--    once, a click while the file is read and one after it has changed; levels that cannot be made leave everything as it was.
-- 8. What the land impact would be with each look: it is there without a click, a click gives just that, the next file has numbers of
--    its own, and a number that never comes holds up nothing.
-- 9. 'tick' is called 100,000 times; the longest call is printed. There is no bar, because other programs run here too.
-- 10. --neg-lazy, --neg-no-counter: something is bent the way a bug would bend it, and the test must FAIL by the rule that is
--    there for it. A good run tries both.
--
-- --measure <file> ... is no test: for each of these files it says what the three buttons give, with the real levels.
-- --pictures <folder> <file> ... neither: it writes what people see from where each lower level begins, with each look.
--
-- Exit 0 = good, 1 = something is wrong, 3 = this program crashed.
module Main (main) where

import qualified Codec.Picture as P
import Control.Concurrent (ThreadId, myThreadId, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, tryPutMVar, tryReadMVar)
import Control.DeepSeq (force)
import Control.Exception (ErrorCall(..), IOException, SomeException, catch, evaluate, finally, fromException, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.Aeson (encode, object, toJSON, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicWriteIORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import Data.Maybe (isJust, isNothing, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc.Sync (ThreadStatus(..), listThreads, threadStatus)
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeFile, removePathForcibly)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.FilePath (takeFileName, (</>))
import System.IO (BufferMode(LineBuffering), hSetBuffering, hSetEncoding, latin1, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

import UploadGlbWriter
import Viewer.Upload.Glb (readModelFile)
import Viewer.Upload.Look
import Viewer.Upload.Model (Finding(..), Kind(..), Level(..), Mesh(..), Part(..), Vec3(..), identity)
import Viewer.Upload.Plan (Placement(..), Plan(..), Planned(..), makePlan)
import Viewer.Upload.Asset (Block(..), Levels(..), Source(..))
import qualified Viewer.Upload.Encode as Encode (encode)
import Viewer.Upload.Preview hiding (Look(..))
import qualified Viewer.Upload.Preview as Preview (Look(..))
import Viewer.Upload.Rig (usualRig)
import Viewer.Upload.Shown
import Viewer.Upload.Solid (levelAt)

-- ------------------------------------------------------------------------------------------------ small models

-- | An object: its name, where it stands, its sides (metres, in the axes of the file: Y is up), how many boxes it has inside
-- each other, and its material. All levels of an object can fill the same space, and each has triangles of its own number.
data Thing = Thing { thingName :: Text, thingPlace, thingSides :: [Double], thingBoxes, thingMaterial :: Int }

samplesOf :: [Thing] -> Sample
samplesOf things = Sample
  { sampleMeshes = [ [nested thing] | thing <- things ]
  , sampleRoots  = [ Node (thingName thing) (Parts (thingPlace thing) [0, 0, 0, 1] [1, 1, 1]) (Just k) False [] | (k, thing) <- zip [0 ..] things ]
  , sampleBones  = [], sampleSceneNamed = True, sampleJunk = False }

nested :: Thing -> Prim
nested thing = Prim
  { primMode = 4, primPoints = table 5126 points, primNormals = Nothing, primUvs = Nothing, primOrder = Just (table 5123 (map (: []) order)), primMaterial = Just (thingMaterial thing), primTies = [] }
  where
    table cell numbers = Raw { rawCell = cell, rawUnit = False, rawRows = numbers, rawGap = 0, rawShift = 0, rawSparse = [] }
    boxes  = [0 .. thingBoxes thing - 1]
    points = [ zipWith (*) (map (* (1 - 0.1 * fromIntegral n)) (thingSides thing)) [i, j, k] | n <- boxes, k <- [-0.5, 0.5], j <- [-0.5, 0.5], i <- [-0.5, 0.5] ]
    order  = [ fromIntegral (8 * n + c) | n <- boxes, c <- [0, 1, 5, 0, 5, 4, 3, 2, 6, 3, 6, 7, 1, 3, 7, 1, 7, 5, 2, 0, 4, 2, 4, 6, 4, 5, 7, 4, 7, 6, 2, 3, 1, 2, 1, 0] ]

fileOf :: [Thing] -> BS.ByteString
fileOf = glbOf . samplesOf

-- | An object with all four levels, the near one first, each with so many boxes.
leveled :: Text -> [Double] -> [Double] -> [Int] -> [Thing]
leveled name place sides counts = [ Thing (name <> ending) place sides count 0 | (ending, count) <- zip ["", "_LOD2", "_LOD1", "_LOD0"] counts ]

chair :: [Thing]
chair = leveled "Chair" [0, 0, 0] [0.8, 0.95, 0.7] [5, 3, 2, 1]

table' :: Double -> [Thing]
table' wide = [Thing "Table" [0, 0, 0] [wide, 0.7, 0.8] 2 0]

-- | A column with eight edges, 1 m wide and high, turned by an eighth of a circle: then the edges stand where others were, so
-- it is still 1 m wide. A box around it that is turned with it is 1.41 m wide.
turnedColumn :: Sample
turnedColumn = Sample
  { sampleMeshes = [ [ like { primPoints = (primPoints like) { rawRows = points }, primOrder = (\raw -> raw { rawRows = map ((: []) . fromIntegral) (sides ++ ends) }) <$> primOrder like } ] ]
  , sampleRoots  = [ Node "Column" (Parts [0, 0, 0] [0, sin (pi / 8), 0, cos (pi / 8)] [1, 1, 1]) (Just 0) False [] ]
  , sampleBones  = [], sampleSceneNamed = True, sampleJunk = False }
  where
    like   = nested (Thing "Column" [0, 0, 0] [1, 1, 1] 1 0)
    points = [ [0.5 * cos a, y, 0.5 * sin a] | k <- [0 .. 7 :: Int], let a = fromIntegral k * pi / 4, y <- [-0.5, 0.5] ]
    sides  = concat [ [2 * k, 2 * k + 1, 2 * n + 1, 2 * k, 2 * n + 1, 2 * n] | k <- [0 .. 7 :: Int], let n = (k + 1) `mod` 8 ]
    ends   = concat [ [0, 2 * k, 2 * k + 2, 1, 2 * k + 3, 2 * k + 1] | k <- [1 .. 6 :: Int] ]

-- | A coat that is 0.5 m wide, 0.3 m deep and 0.9 m high, and hangs on both shoulders. In one file the body looks along Z, the front of
-- glTF (that is -Y with us), so the coat is wide along X. In the other one it looks along X as in Second Life, and is wide along Z.
coat :: Bool -> Sample
coat alongX = Sample
  { sampleMeshes = [ [ (nested (Thing "Coat" [0, 0, 0] sides 1 0)) { primTies = [(eight 5121 [0, 1, 0, 0], eight 5126 [0.5, 0.5, 0, 0])] } ] ]
  , sampleRoots  = [ Node "Coat" (Parts [0, 0, 0] [0, 0, 0, 1] [1, 1, 1]) (Just 0) True [] ]
  , sampleBones  = [ bone "mShoulderLeft" left [ bone "mShoulderRight" (map (* (-2)) left) [] ] ], sampleSceneNamed = True, sampleJunk = False }
  where
    (sides, left)        = if alongX then ([0.3, 0.9, 0.5], [0, 0, -0.2]) else ([0.5, 0.9, 0.3], [0.2, 0, 0])
    bone name place kids = Node name (Parts place [0, 0, 0, 1] [1, 1, 1]) Nothing False kids
    eight cell row       = Raw { rawCell = cell, rawUnit = False, rawRows = replicate 8 row, rawGap = 0, rawShift = 0, rawSparse = [] }

-- ------------------------------------------------------------------------------------------------ the bench

-- | A picture as the painter asked for it.
data Drawn = Drawn
  { drawnTriangles :: !Int       -- ^ of the model
  , drawnOverlays  :: !Int       -- ^ parts that lie over it
  , drawnTextured  :: !Bool
  , drawnView      :: !PreviewView
  }

-- | The window that is not there. It counts its frames and keeps everything it gets, the newest first.
data Bench = Bench
  { benchLook  :: Look
  , benchFrame :: IORef Int
  , benchGiven :: IORef [Given]
  , benchDrawn :: MVar [Drawn]
  , benchReads :: MVar Int
  }

data Given = Given { givenIn :: !Int, givenSlot :: !Slot, givenWidth, givenHeight :: !Int, givenPixels :: !(VS.Vector Word8) }

-- | The levels that we make have their own test. Here the models stay as the file has them, so that what is seen can be counted. And what other
-- levels would cost is worked out only where that is the question (8).
plainTools :: Tools
plainTools = usualTools { toolLevels = \_ _ plan -> pure plan, toolOthers = False }

-- | Works with a window of its own and closes it. Then all its threads have to end.
withBench :: Tools -> (Bench -> IO [String]) -> IO [String]
withBench tools act = do
  before <- alive
  frame  <- newIORef 0
  given  <- newIORef []
  drawn  <- newMVar []
  reads' <- newMVar 0
  look   <- newLookWith tools
    { toolRead = \path -> modifyMVar_ reads' (evaluate . (+ 1)) >> toolRead tools path
    , toolDraw = \cancel view parts materials -> do
        let over part = case previewLook part of { Preview.Surface _ -> False; _ -> True }
        new <- evaluate (Drawn (sum [ VS.length (previewIndices part) `quot` 3 | part <- parts, not (over part) ]) (length (filter over parts)) (any (isJust . previewTexture) materials) view)
        modifyMVar_ drawn (pure . (new :))
        toolDraw tools cancel view parts materials }
    (\slot w h pixels -> readIORef frame >>= \n -> modifyIORef' given (Given n slot w h pixels :))
  wrong <- act (Bench look frame given drawn reads') `finally` closeLook look
  left  <- endOf before
  pure (wrong ++ [ "threads: " ++ show left ++ " are still there 20 s after closing" | left > 0 ])

-- | The threads that are there, as the runtime itself lists them.
alive :: IO (S.Set ThreadId)
alive = do
  threads <- listThreads
  states  <- mapM threadStatus threads
  pure (S.fromList [ t | (t, state) <- zip threads states, state `notElem` [ThreadFinished, ThreadDied] ])

-- | Waits until no other threads are there than those from before. The result: how many are left after 20 s.
endOf :: S.Set ThreadId -> IO Int
endOf before = go (4000 :: Int)
  where
    go n = do
      left <- (`S.difference` before) <$> alive
      if S.null left || n <= 0 then pure (S.size left) else threadDelay 5000 >> go (n - 1)

oneFrame :: Bench -> Wishes -> IO Shown
oneFrame b wishes = modifyIORef' (benchFrame b) (+ 1) >> tick (benchLook b) wishes >>= evaluate . force

-- | Frame after frame until this is true, for a minute at most; and all that was shown on the way, the newest first.
frames :: Bench -> Wishes -> (Shown -> Bool) -> IO (Bool, [Shown])
frames b wishes good = getMonotonicTimeNSec >>= go []
  where
    go seen start = do
      shown <- oneFrame b wishes
      now   <- getMonotonicTimeNSec
      let all' = if take 1 seen == [shown] then seen else shown : seen
      if good shown then pure (True, all') else if now > start + 60000000000 then pure (False, all') else threadDelay 1000 >> go all' start

-- | Goes on until nothing new has been drawn for half a second.
settle :: Bench -> Wishes -> IO Shown
settle b wishes = moment >>= go
  where
    moment = (,) <$> (length <$> readMVar (benchDrawn b)) <*> getMonotonicTimeNSec
    go (count, since) = do
      shown <- oneFrame b wishes
      threadDelay 1000
      (count', now) <- moment
      if count' /= count then go (count', now) else if now > since + 500000000 then pure shown else go (count, since)

-- | What was drawn while this ran, in its order.
during :: Bench -> IO a -> IO (a, [Drawn])
during b act = do
  before <- length <$> readMVar (benchDrawn b)
  x      <- act
  drawn  <- readMVar (benchDrawn b)
  pure (x, reverse (take (length drawn - before) drawn))

wishes0 :: Wishes
wishes0 = usualWishes { wishBig = (320, 188), wishSmall = (96, 60), wishSolids = (64, 56) }

-- | The file is read, and every picture is there.
complete :: Shown -> Bool
complete shown = case (shownFile shown, shownModel shown) of
  (FileIsRead _, Just m) -> not (shownDrawing shown) && all (`elem` shownFilled shown) (slotsOf m)
  _                      -> False

slotsOf :: ShownModel -> [Slot]
slotsOf m = bigSlot : map detailSlot [0 .. 3] ++ map solidSlot (modelSolids m)

notRead :: Shown -> Bool
notRead shown = case shownFile shown of { FileNotRead _ _ -> True; NewerNotRead _ _ -> True; _ -> False }

-- | The number and the name of the model that is shown.
modelOf :: Shown -> Maybe (Int, Text)
modelOf shown = (\m -> (modelNumber m, modelName m)) <$> shownModel shown

-- | What the window was told about the file, one after the other.
toldOf :: [Shown] -> [FileNow]
toldOf seen = [ now | (now, next) <- zip told (map Just (drop 1 told) ++ [Nothing]), Just now /= next ]
  where told = map shownFile (reverse seen)

brief :: [Shown] -> String
brief seen = take 260 (show [ (shownFile s, modelOf s, shownFilled s) | s <- take 1 seen ])

write :: FilePath -> FilePath -> BS.ByteString -> IO FilePath
write dir name bytes = (dir </> name) <$ BS.writeFile (dir </> name) bytes

-- ------------------------------------------------------------------------------------------------ 1. a good file

goodFile :: FilePath -> IO [String]
goodFile dir = withBench plainTools $ \b -> do
  path <- write dir "Chair one.glb" (fileOf chair)
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 complete
  _     <- settle b wishes0
  given <- reverse <$> readIORef (benchGiven b)
  yaws  <- yawsOf wishSmall b
  let slots  = map givenSlot given
      fact m =
        [ ("the name is " ++ show (modelName m), modelName m == "Chair"), ("it is " ++ show (modelSize m), near (modelSize m) (Vec3 0.8 0.7 0.95)), ("it is worn", not (modelWorn m))
        , ("it has loose leaves", not (modelLeaves m)), (show (modelObjects m) ++ " objects", modelObjects m == 1), ("the levels are " ++ show (modelDetails m), map detailTriangles (modelDetails m) == [60, 36, 24, 12] && all detailOwn (modelDetails m))
        , ("the shapes are " ++ show (modelSolids m, modelSolid m), take 1 (modelSolids m) == [modelSolid m]), ("it stops an upload: " ++ show (modelFindings m), all ((/= MustFix) . findingLevel) (modelFindings m))
        , ("seen from " ++ show (modelAway m, modelReach m), abs (modelAway m - 2 * fst (modelReach m)) < 1e-9 && modelAway m < snd (modelReach m)) ]
      size slot | slot == bigSlot = wishBig wishes0
                | slot `elem` map detailSlot [0 .. 3] = wishSmall wishes0
                | otherwise = wishSolids wishes0
  pure (concat
    [ [ "good: not ready after a minute: " ++ brief seen | not there ]
    , [ "good: the window was told " ++ show (toldOf seen) | toldOf seen /= [ReadingFile "Chair one.glb", FileIsRead "Chair one.glb"] ]
    , [ "good: " ++ what | Just m <- [shownModel =<< listToMaybe seen], (what, False) <- fact m ]
    , [ "good: pictures came for " ++ show (sort (nub slots)) | Just m <- [shownModel =<< listToMaybe seen], sort (nub slots) /= sort (slotsOf m) ]
    , [ "good: the first picture is number " ++ show (take 1 slots) | take 1 slots /= [bigSlot] ]
    , [ "good: two pictures in one frame" | length (nub (map givenIn given)) /= length given ]
    , [ "good: the small pictures show it from " ++ show yaws | yaws /= [viewYaw (usualView 96 60)] ]
    , [ "good: picture " ++ show (givenSlot g) ++ " is " ++ show (givenWidth g, givenHeight g, VS.length (givenPixels g)) | g <- given, (givenWidth g, givenHeight g) /= size (givenSlot g) || VS.length (givenPixels g) /= 4 * givenWidth g * givenHeight g ]
    , [ "good: picture " ++ show (givenSlot g) ++ " is empty" | g <- given, S.size (S.fromList (VS.toList (givenPixels g))) < 8 ] ])
  where near (Vec3 a b c) (Vec3 x y z) = maximum [abs (a - x), abs (b - y), abs (c - z)] < 0.001

-- | Nothing is drawn without a reason, and only what the reason touches.
onlyChanges :: FilePath -> IO [String]
onlyChanges dir = withBench plainTools $ \b -> do
  path <- write dir "Changes.glb" (fileOf chair)
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 complete
  _ <- settle b wishes0
  let turned = wishes0 { wishYaw = 1, wishZoom = 2 }
      boxed  = turned { wishSolid = Just OneBox }
      bumped = boxed { wishPage = SolidPage }
      lost   = bumped { wishAway = Just 0.001 }
      model  = shownModel =<< listToMaybe seen
      reach  = maybe 0 (snd . modelReach) model
      far    = bumped { wishAway = Just reach }
      wide   = map (viewWidth . drawnView)
      sample = map (viewSamples . drawnView)
      lens   = take 1 . map (viewLens . drawnView) . filter ((== 320) . viewWidth . drawnView)
      twice usual new = case (usual, new) of { ([FocalPixels f], [FocalPixels g]) -> abs (g - 2 * f) < 1e-6 * g; _ -> False }
  before      <- readMVar (benchDrawn b)
  (_, idle)   <- during b (settle b wishes0)
  (_, turn)   <- during b (settle b turned)
  (s1, solid) <- during b (settle b boxed)
  (_, page)   <- during b (settle b bumped)
  (s2, gone)  <- during b (settle b lost)
  (s3, away)  <- during b (settle b far)
  (_, small)  <- during b (settle b far { wishSmall = (90, 60) })
  let solidOf s = modelSolid <$> shownModel s
      awayOf s  = modelAway <$> shownModel s
  pure (concat
    [ [ "changes: not ready after a minute: " ++ brief seen | not there ]
    , [ "changes: nothing has changed, and there are " ++ show (length idle) ++ " new pictures" | not (null idle) ]
    , [ "changes: a turn draws " ++ show (zip (wide turn) (sample turn)) | wide turn `notElem` [[320, 320], [320]] || take 1 (reverse (sample turn)) /= [4] ]
    , [ "changes: with zoom 2 the lens goes from " ++ show (lens before) ++ " to " ++ show (lens turn) | not (twice (lens before) (lens turn)) ]
    , [ "changes: another shape draws " ++ show (wide solid) ++ " although no picture shows it" | not (null solid) ]
    , [ "changes: the shape is " ++ show (solidOf s1) | solidOf s1 /= Just OneBox ]
    , [ "changes: its page draws " ++ show (zip (wide page) (map drawnOverlays page)) | null page || any (/= 320) (wide page) || any ((/= 1) . drawnOverlays) page ]
    , [ "changes: from 1 mm away it is seen from " ++ show (awayOf s2) ++ ", " ++ show (length gone) ++ " new pictures" | awayOf s2 /= fmap modelAway model || not (null gone) ]
    , [ "changes: from the end of the slider it is seen from " ++ show (awayOf s3) ++ " with " ++ show (map drawnTriangles away) ++ " triangles" | awayOf s3 /= Just reach || take 1 (map drawnTriangles (reverse away)) /= [12] ]
    , [ "changes: another size of the small pictures draws " ++ show (zip (wide small) (sample small)) | zip (wide small) (sample small) /= replicate 4 (90, 4) ] ])

-- | A large thing and a small one: from the same distance each is seen with its own level.
ownLevels :: FilePath -> IO [String]
ownLevels dir = withBench plainTools $ \b -> do
  path <- write dir "Room.glb" (fileOf (leveled "House" [0, 0, 0] [8, 6, 8] [9, 7, 5, 3] ++ leveled "Cup" [6, 0, 0] [0.3, 0.3, 0.3] [8, 6, 4, 2]))
  got  <- readModelFile path
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 complete
  case (got, shownModel =<< listToMaybe seen) of
    (Right (scene, _), Just m) -> do
      let plan        = makePlan usualRig scene
          (near, far) = modelReach m
          places      = [ min far (near * (far / near) ** (fromIntegral n / 12)) | n <- [0 .. 12 :: Int] ]
          -- How many boxes each of the two shows from there.
          boxes metres p = sum [ n | (block, n) <- zip [HighBlock, MediumBlock, LowBlock, LowestBlock] (if placementName p == "House" then [9, 7, 5, 3] else [8, 6, 4, 2]), block == levelAt plan p metres ] :: Int
      found <- forM places $ \metres -> do
        shown <- settle b wishes0 { wishAway = Just metres }
        drawn <- map drawnTriangles . take 1 <$> readMVar (benchDrawn b)
        let levels = map (boxes (1.0001 * metres)) (planPlacements plan)
            from   = maybe 0 modelAway (shownModel shown)
        pure (levels, [ "levels: from " ++ show metres ++ " m (" ++ show from ++ ") there are " ++ show drawn ++ " triangles instead of " ++ show (12 * sum levels) | drawn /= [12 * sum levels] || abs (from - metres) > 1e-6 * metres ])
      -- The house still shows its best level where the cup is already seen with its last one.
      pure ([ "levels: the two never differ: " ++ show (map fst found) | [9, 2] `notElem` map fst found ] ++ concatMap snd found ++ [ "levels: not ready after a minute" | not there ])
    _ -> pure ["levels: not ready after a minute: " ++ brief seen]

-- | The bare model comes first, its textures later.
texturesLater :: FilePath -> IO [String]
texturesLater dir = withBench plainTools $ \b -> do
  -- So large that the bare model is always drawn before it is unpacked, also on a machine that has other work.
  _    <- write dir "wood.png" (BL.toStrict (P.encodePng (P.generateImage (\x y -> P.PixelRGB8 (fromIntegral x) (fromIntegral y) 90) 3000 3000)))
  let (json, bytes) = glbParts (samplesOf chair)
      wooden = set ["materials", "0", "pbrMetallicRoughness"] (object ["baseColorTexture" .= object ["index" .= (0 :: Int)]])
             . set ["textures"] (toJSON [object ["source" .= (0 :: Int)]]) . set ["images"] (toJSON [object ["uri" .= ("wood.png" :: Text)]])
  path <- write dir "Wood.glb" (glbFile False (wooden json) bytes)
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 complete
  _     <- settle b wishes0
  drawn <- map drawnTextured . reverse . filter ((== 320) . viewWidth . drawnView) <$> readMVar (benchDrawn b)
  -- The same model with half of its picture.
  whole <- BS.readFile (dir </> "wood.png")
  _     <- write dir "wood.png" (BS.take (BS.length whole `div` 2) whole)
  openFile (benchLook b) path
  (again, s2) <- frames b wishes0 (\s -> complete s && modelOf s /= (modelOf =<< listToMaybe seen))
  let said = [ findingLevel f | Just m <- [shownModel =<< listToMaybe s2], f <- modelFindings m, findingKind f == PictureFormat ]
  pure ([ "textures: not ready after a minute: " ++ brief seen | not there ] ++ [ "textures: the large pictures have textures: " ++ show drawn | take 1 drawn /= [False] || take 1 (reverse drawn) /= [True] ]
        ++ [ "textures: about half a picture we say " ++ show said ++ ", and it is " ++ brief s2 | not again || said /= [GoodToKnow] ])

-- | What cannot go up has to be fixed, so it stays in the picture.
refusedStays :: FilePath -> IO [String]
refusedStays dir = withBench plainTools $ \b -> do
  -- Its low level shows a material that the object itself does not have.
  path <- write dir "Refused.glb" (fileOf [Thing "Lamp" [0, 0, 0] [0.4, 1.5, 0.4] 4 0, Thing "Lamp_LOD1" [0, 0, 0] [0.4, 1.5, 0.4] 1 1])
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 complete
  _     <- settle b wishes0
  drawn <- readMVar (benchDrawn b)
  let model = shownModel =<< listToMaybe seen
  pure ([ "refused: not ready after a minute: " ++ brief seen | not there ]
        ++ [ "refused: " ++ show (fmap modelObjects model) ++ " objects go up, and the findings are " ++ show (fmap modelFindings model) | fmap modelObjects model /= Just 0 || maybe True (all ((/= MustFix) . findingLevel) . modelFindings) model ]
        ++ [ "refused: a picture has " ++ show (nub (map drawnTriangles drawn)) ++ " triangles instead of 48" | any ((/= 48) . drawnTriangles) drawn ])

-- ------------------------------------------------------------------------------------------------ 2. files that cannot be read

broken :: FilePath -> IO [String]
broken dir = withBench plainTools $ \b -> do
  let look = benchLook b
  bad  <- write dir "Broken.glb" "this is no model"
  good <- write dir "Table.glb" (fileOf (table' 1.2))
  openFile look bad
  (first, s1)  <- frames b wishes0 notRead
  openFile look good
  (second, s2) <- frames b wishes0 complete
  openFile look bad
  (third, s3)  <- frames b wishes0 notRead
  (turned, _)  <- frames b wishes0 { wishYaw = 2 } (not . shownDrawing)
  openFile look dir
  (fourth, s4) <- frames b wishes0 (cannotOpen . shownFile)
  openFile look (dir </> "Not there.glb")
  (fifth, s5)  <- frames b wishes0 (\s -> cannotOpen (shownFile s) && shownFile s /= maybe NoFile shownFile (listToMaybe s4))
  let now = take 1
  pure (concat
    [ [ "broken: the first file gives " ++ brief s1 | not first || map (\s -> (shownModel s, shownFilled s, shownDrawing s)) (now s1) /= [(Nothing, [], False)] || [ findingKind f | FileNotRead "Broken.glb" f <- map shownFile (now s1) ] /= [NotAModel] ]
    , [ "broken: a good file after it gives " ++ brief s2 | not second ]
    , [ "broken: a broken file after a good one gives " ++ brief s3 | not third || map modelOf (now s3) /= map modelOf (now s2) || null [ () | FileNotRead "Broken.glb" _ <- map shownFile (now s3) ] ]
    , [ "broken: the good model cannot be turned any more" | not turned ]
    , [ "broken: a folder gives " ++ brief s4 | not fourth || map modelOf (now s4) /= map modelOf (now s2) ]
    , [ "broken: a file that is not there gives " ++ brief s5 | not fifth || map modelOf (now s5) /= map modelOf (now s2) ] ])

cannotOpen :: FileNow -> Bool
cannotOpen file = case file of { FileNotRead _ f -> findingKind f == FileNotOpened; _ -> False }

-- ------------------------------------------------------------------------------------------------ 3. the file is followed

-- | A window whose reader looks at the file only when the test lets it, once for each call of the function. The next look can
-- only come when all is done that the one before has started.
withSteps :: (IO () -> Bench -> IO [String]) -> IO [String]
withSteps act = do
  may  <- newEmptyMVar
  done <- newEmptyMVar
  free <- newIORef False
  let stamp path = readIORef free >>= \ended -> if ended then toolStamp plainTools path else takeMVar may >> toolStamp plainTools path <* putMVar done ()
  withBench plainTools { toolEvery = 1000, toolStamp = stamp } $ \b ->
    act (putMVar may () >> takeMVar done) b `finally` (atomicWriteIORef free True >> tryPutMVar may ())

follows :: FilePath -> IO [String]
follows dir = withSteps $ \once b -> do
  let name    = "Follow.glb"
      path    = dir </> name
      wishes  = wishes0 { wishYaw = 0.5, wishAway = Just 4, wishSolid = Just OneBox, wishPage = TrianglesPage }
      table w = fileOf (table' w)
      look n  = sequence_ (replicate n once)
      until'  = frames b wishes
      size    = wideOf
      state   = map (\s -> (shownFile s, size s, modelNumber <$> shownModel s)) . take 1
      reads'  = readMVar (benchReads b)
  BS.writeFile path (table 1.2)
  openFile (benchLook b) path
  _ <- oneFrame b wishes
  look 1
  (ok1, s1) <- until' complete
  -- In two halves, with a look at the first one alone.
  let (half, rest) = BS.splitAt 700 (table 1.4)
  BS.writeFile path half
  look 1
  BS.appendFile path rest
  look 2
  (ok2, s2) <- until' (\s -> complete s && size s == Just 1.4)
  n2        <- reads'
  BS.writeFile path "nothing"
  look 2
  (ok3, s3) <- until' notRead
  BS.writeFile path (table 1.6)
  look 2
  (ok4, s4) <- until' (\s -> complete s && size s == Just 1.6)
  n4        <- reads'
  removeFile path
  look 3
  (_, s5)   <- until' (const True)
  BS.writeFile path (table 1.8)
  look 1
  n5        <- reads'
  look 1
  (ok6, s6) <- until' (\s -> complete s && size s == Just 1.8)
  let numbers = [ n | s <- [s1, s2, s4, s6], (_, _, Just n) <- state s ]
      chosen  = [ (modelSolid m, modelAway m) | s <- [s1, s2, s3, s4, s5, s6], Just m <- [shownModel =<< listToMaybe s] ]
  pure (concat
    [ [ "follow: the first version gives " ++ brief s1 | not ok1 ]
    , [ "follow: a version in two halves gives " ++ brief s2 ++ " after " ++ show n2 ++ " times of reading" | not ok2 || n2 /= 2 || or [ True | NewerNotRead _ _ <- map shownFile s2 ] ]
    , [ "follow: a broken version gives " ++ brief s3 | not ok3 || [ (what, number) | (NewerNotRead what _, Just 1.4, number) <- state s3 ] /= [ (T.pack name, number) | (_, _, number) <- state s2 ] ]
    , [ "follow: a good version after it gives " ++ brief s4 ++ " after " ++ show n4 ++ " times of reading" | not ok4 || n4 /= 4 ]
    , [ "follow: without the file it is " ++ show (state s5) ++ " instead of " ++ show (state s4) | state s5 /= state s4 ]
    , [ "follow: the file that has come back gives " ++ brief s6 ++ "; after one look it had been read " ++ show n5 ++ " times" | not ok6 || n5 /= 4 ]
    , [ "follow: the versions have the numbers " ++ show numbers | length (nub numbers) /= 4 ]
    , [ "follow: the choice does not stay: " ++ show chosen | length chosen /= 6 || nub chosen /= [(OneBox, 4)] ] ])

-- | How wide the model is that is shown, in metres.
wideOf :: Shown -> Maybe Double
wideOf shown = (\m -> let Vec3 x _ _ = modelSize m in fromIntegral (round (100 * x) :: Int) / 100) <$> shownModel shown

-- | The points of a .gltf lie in a .bin beside it. While somebody exports, the new .gltf can lie beside the old .bin for some seconds,
-- and what was read then is not the end.
pointsBeside :: FilePath -> IO [String]
pointsBeside dir = withSteps $ \once b -> do
  let path   = dir </> "Beside.gltf"
      points = dir </> "Beside.bin"
      look n = sequence_ (replicate (2 * n) once)     -- each time it asks for the dates of both files
      made w = let (json, bin) = glbParts (samplesOf (table' w))
               in (BL.toStrict (encode (set ["buffers", "0", "uri"] (toJSON ("Beside.bin" :: Text)) json)), bin)
      (text1, bin1) = made 1.2
      (text2, bin2) = made 1.4
  BS.writeFile points bin1
  BS.writeFile path text1
  openFile (benchLook b) path
  _ <- oneFrame b wishes0
  look 1
  (ok1, s1) <- frames b wishes0 complete
  -- The third look can only come when the reader has finished with what the second one has found.
  BS.writeFile path text2
  look 3
  BS.writeFile points bin2
  look 2
  (ok2, s2) <- frames b wishes0 (\s -> complete s && wideOf s == Just 1.4)
  n         <- readMVar (benchReads b)
  pure ([ "beside: the first version gives " ++ brief s1 | not ok1 || map wideOf (take 1 s1) /= [Just 1.2] ]
        ++ [ "beside: with the new .bin it is " ++ brief s2 ++ " after " ++ show n ++ " times of reading" | not ok2 || n /= 3 ])

-- | A file that comes later than its name.
comesLater :: FilePath -> IO [String]
comesLater dir = withSteps $ \once b -> do
  let path = dir </> "Later.glb"
  openFile (benchLook b) path
  _ <- oneFrame b wishes0
  once
  (ok1, s1) <- frames b wishes0 (cannotOpen . shownFile)
  BS.writeFile path (fileOf (table' 1.2))
  once
  once
  (ok2, s2) <- frames b wishes0 complete
  pure ([ "later: without the file it is " ++ brief s1 | not ok1 ] ++ [ "later: with the file it is " ++ brief s2 | not ok2 ])

-- ------------------------------------------------------------------------------------------------ 4. one file after the other

opened :: Int
opened = 200

-- | The reader is held up until all files have been opened.
manyFiles :: FilePath -> IO [String]
manyFiles dir = do
  gate <- newEmptyMVar
  withBench plainTools { toolRead = \path -> readMVar gate >> readModelFile path } $ \b -> do
    paths <- forM [1 .. opened] $ \n -> write dir ("Many " ++ show n ++ ".glb") (fileOf [Thing ("Thing " <> T.pack (show n)) [0, 0, 0] [1, 1, 1] 1 0])
    early <- forM paths (\path -> openFile (benchLook b) path >> oneFrame b wishes0)
    putMVar gate ()
    (there, seen) <- frames b wishes0 complete
    -- All of them again, this time faster than the frames.
    forM_ paths (openFile (benchLook b))
    (again, s2) <- frames b wishes0 (\s -> complete s && modelOf s /= (modelOf =<< listToMaybe seen))
    n <- readMVar (benchReads b)
    let models = S.toList (S.fromList [ name | s <- early ++ seen ++ s2, Just (_, name) <- [modelOf s] ])
        files  = S.toList (S.fromList [ name | s <- seen ++ s2, FileIsRead name <- [shownFile s] ])
        final  = T.pack (show opened)
    pure ([ "many: not ready after a minute: " ++ brief (seen ++ s2) | not (there && again) ]
          ++ [ "many: the models " ++ show models ++ " and the files " ++ show files ++ " were shown, of " ++ show n ++ " that were read" | models /= ["Thing " <> final] || files /= ["Many " <> final <> ".glb"] ])

-- | A file that would take hours does not hold up the next one.
overtaken :: FilePath -> IO [String]
overtaken dir = do
  begun <- newEmptyMVar
  withBench plainTools { toolRead = \path -> if "Slow" `isInfixOf` path then tryPutMVar begun () >> evaluate endless >>= \n -> throwIO (ErrorCall (show n)) else readModelFile path } $ \b -> do
    slow  <- write dir "Slow.glb" "x"
    quick <- write dir "Quick.glb" (fileOf (table' 1.2))
    openFile (benchLook b) slow
    _     <- oneFrame b wishes0
    takeMVar begun
    openFile (benchLook b) quick
    (there, seen) <- frames b wishes0 complete
    pure [ "overtaken: a slow file holds up the next one: " ++ brief seen | not there ]

endless :: Integer
endless = foldl' (+) 0 [1 ..]

-- | The answer about a file is ready, but nobody has fetched it yet, and now another file is opened.
lateAnswer :: Bend -> FilePath -> IO [String]
lateAnswer bend dir = do
  looks <- newMVar (0 :: Int)
  withBench plainTools { toolBend = bend, toolEvery = 1000, toolStamp = \path -> modifyMVar_ looks (evaluate . (+ 1)) >> toolStamp plainTools path } $ \b -> do
    old   <- write dir "Old.glb" (fileOf [Thing "Old" [0, 0, 0] [1, 1, 1] 1 0])
    new   <- write dir "New.glb" (fileOf [Thing "New" [0, 0, 0] [1, 2, 1] 1 0])
    openFile (benchLook b) old
    _     <- oneFrame b wishes0
    -- The reader looks at the file for the second time when it has done all its work on it.
    let wait n = readMVar looks >>= \count -> unless (count >= 2 || n <= (0 :: Int)) (threadDelay 1000 >> wait (n - 1))
    wait 60000
    openFile (benchLook b) new
    (there, seen) <- frames b wishes0 complete
    pure ([ "old answer: the model " ++ show (T.unpack name) ++ " of the file before was shown" | name : _ <- [ [ name | s <- reverse seen, Just (_, name) <- [modelOf s], name /= "New" ] ] ]
          ++ [ "old answer: the file before was reported as read" | or [ True | s <- seen, FileIsRead "Old.glb" <- [shownFile s] ] ]
          ++ [ "old answer: not ready after a minute: " ++ brief seen | not there ])

-- ------------------------------------------------------------------------------------------------ 5. closed, and who has worked

-- | Two million triangles on one spot, each as large as the whole model. Alone the shadows of these would take minutes.
heap :: PreviewPart
heap = PreviewPart
  { previewPositions = VS.fromList (concat [ [i, j, k] | k <- [-0.4, 0.4], j <- [-0.4, 0.4], i <- [-0.4, 0.4] ]), previewNormals = VS.empty, previewUvs = VS.empty
  , previewIndices = VS.generate 6000000 (\i -> [0, 1, 5, 0, 5, 4] !! (i `rem` 6)), previewWorld = identity, previewLook = Preview.Surface (-1), previewWorn = False }

-- | In the middle of reading, of a long calculation, and of a picture that would take minutes. 'withBench' looks after the threads.
closes :: FilePath -> IO [String]
closes dir = do
  _    <- evaluate (force heap)
  path <- write dir "Closing.glb" (fileOf chair)
  concat <$> forM
    [ ("waiting for the file", \begun -> plainTools { toolRead = \_ -> tryPutMVar begun () >> threadDelay 600000000 >> throwIO (ErrorCall "not closed") })
    , ("a long calculation", \begun -> plainTools { toolRead = \_ -> tryPutMVar begun () >> evaluate endless >>= \n -> throwIO (ErrorCall (show n)) })
    , ("a long picture", \begun -> plainTools { toolDraw = \cancel view _ materials -> tryPutMVar begun () >> drawPreview cancel view [heap] materials }) ] (\(what, toolsFor) -> do
      begun <- newEmptyMVar
      t0    <- newIORef 0
      wrong <- withBench (toolsFor begun) $ \b -> do
        openFile (benchLook b) path
        let until' n = oneFrame b wishes0 >> tryReadMVar begun >>= \got -> if isJust got || n <= (0 :: Int) then pure (isJust got) else threadDelay 1000 >> until' (n - 1)
        there <- until' 60000
        getMonotonicTimeNSec >>= atomicWriteIORef t0
        pure [ "closed: " ++ what ++ " has not begun after a minute" | not there ]
      since <- readIORef t0
      now   <- getMonotonicTimeNSec
      putStrLn ("  closed in the middle of " ++ what ++ ": all threads have ended after " ++ milliseconds (now - since))
      pure (map (("closed: " ++ what ++ ": ") ++) wrong))

-- | Pictures that were ready when the window was closed never arrive.
nothingAfter :: FilePath -> IO [String]
nothingAfter dir = withBench plainTools $ \b -> do
  path <- write dir "After.glb" (fileOf chair)
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 complete
  _      <- settle b wishes0
  (_, waiting) <- during b (oneFrame b wishes0 { wishYaw = 3, wishSmall = (80, 50) } >> threadDelay 700000)
  before <- length <$> readIORef (benchGiven b)
  closeLook (benchLook b)
  closeLook (benchLook b)
  openFile (benchLook b) path
  shown  <- forM [1 .. 200 :: Int] (\_ -> threadDelay 1000 >> oneFrame b wishes0 { wishYaw = 3 })
  after  <- length <$> readIORef (benchGiven b)
  pure ([ "after: not ready after a minute: " ++ brief seen | not there ] ++ [ "after: no picture was waiting" | null waiting ]
        ++ [ "after: " ++ show (after - before) ++ " pictures arrive after closing" | after /= before ] ++ [ "after: a closed window still shows something" | any (/= nothingShown) shown ])

-- | A value that writes down which thread has worked it out.
noted :: MVar (S.Set ThreadId) -> a -> a
noted who x = unsafePerformIO (myThreadId >>= \me -> modifyMVar_ who (evaluate . S.insert me) >> pure x)
{-# NOINLINE noted #-}

-- | What the reader makes is worked out by the reader, all of it.
whoWorks :: Bend -> FilePath -> IO [String]
whoWorks bend dir = do
  reader <- newMVar S.empty
  who    <- newMVar S.empty
  -- The words of a step are read by nobody but the window, when somebody unfolds it. So they are worked out here only when all of it is.
  let note = Finding NotUsed GoodToKnow ["a note"] "This is only a note." [noted who "a step"]
      reading path = do
        myThreadId >>= \me -> modifyMVar_ reader (evaluate . S.insert me)
        fmap (\(scene, notes) -> (scene, notes ++ [note])) <$> readModelFile path
  withBench plainTools { toolBend = bend, toolRead = reading } $ \b -> do
    path <- write dir "Who.glb" (fileOf chair)
    openFile (benchLook b) path
    (there, seen) <- frames b wishes0 complete
    allowed <- readMVar reader
    found   <- readMVar who
    pure ([ "unfinished: a value of the reader was worked out by " ++ show (S.size (S.difference found allowed)) ++ " other threads" | not (S.null (S.difference found allowed)) ]
          ++ [ "unfinished: the note is not there: " ++ brief seen | S.null found || not there || maybe True (notElem note . modelFindings) (shownModel =<< listToMaybe seen) ])

-- ------------------------------------------------------------------------------------------------ 6. too heavy, and our own errors

tooHeavy :: FilePath -> IO [String]
tooHeavy dir = do
  heavy <- newIORef True
  withBench plainTools { toolPatience = 1000000000, toolDraw = \cancel view parts materials -> readIORef heavy >>= \yes -> drawPreview cancel view (if yes then [heap] else parts) materials } $ \b -> do
    path <- write dir "Heavy.glb" (fileOf chair)
    openFile (benchLook b) path
    (there, seen) <- frames b wishes0 (\s -> shownHeavy s && isJust (shownModel s) && shownFile s == FileIsRead "Heavy.glb")
    (s, more)     <- during b (settle b wishes0 { wishYaw = 1 })
    atomicWriteIORef heavy False
    openFile (benchLook b) path
    (again, s2)   <- frames b wishes0 complete
    let quiet = null (shownFilled s) && not (shownDrawing s) && shownHeavy s && null more
    pure ([ "heavy: it is " ++ brief seen | not there ]
          ++ [ "heavy: pictures " ++ show (shownFilled s) ++ ", drawing " ++ show (shownDrawing s) ++ ", " ++ show (length more) ++ " more were tried" | not quiet ]
          ++ [ "heavy: the next model is " ++ brief s2 | not again || any shownHeavy (take 1 s2) ])

-- | Errors in our own code become a sentence, and both threads live on.
mistakes :: FilePath -> IO [String]
mistakes = mistakesWith "planted by the test"

-- | The same when the log takes no line, here because of a letter that it cannot write. On a full disk it is like that for
-- every line. Reader and painter must go on.
noLog :: FilePath -> IO [String]
noLog dir = work `finally` hSetEncoding stdout utf8
  where
    work = do
      hSetEncoding stdout latin1
      takes <- try (putStrLn "\x2603") :: IO (Either IOException ())
      wrong <- mistakesWith "planted by the test \x2603" dir
      pure ([ "log: it takes every letter, so this test shows nothing" | Right () <- [takes] ] ++ map ("log: without it, " ++) wrong)

mistakesWith :: String -> FilePath -> IO [String]
mistakesWith words' dir = do
  badReader  <- newIORef True
  badPainter <- newIORef True
  withBench plainTools { toolRead = \path -> readIORef badReader >>= \bad -> if bad then throwIO (ErrorCall words') else readModelFile path
                       , toolDraw = \cancel view parts materials -> readIORef badPainter >>= \bad -> if bad then throwIO (ErrorCall words') else drawPreview cancel view parts materials } $ \b -> do
    path <- write dir "Mistake.glb" (fileOf chair)
    openFile (benchLook b) path
    (ok1, s1) <- frames b wishes0 notRead
    atomicWriteIORef badReader False
    openFile (benchLook b) path
    (ok2, s2) <- frames b wishes0 (\s -> shownFile s == FileIsRead "Mistake.glb" && said s)
    s3        <- settle b wishes0
    atomicWriteIORef badPainter False
    (ok4, s4) <- frames b wishes0 { wishYaw = 1 } (\s -> bigSlot `elem` shownFilled s && not (said s))
    pure (concat
      [ [ "mistakes: an error of the reader gives " ++ brief s1 | not ok1 || or [ findingLevel f /= MustFix || null (findingFix f) | FileNotRead _ f <- map shownFile (take 1 s1) ] ]
      , [ "mistakes: an error of the painter gives " ++ brief s2 | not ok2 ]
      , [ "mistakes: the painter still tries: " ++ show (shownFilled s3, shownDrawing s3) | shownDrawing s3 || not (null (shownFilled s3)) ]
      , [ "mistakes: the next picture is " ++ brief s4 | not ok4 ] ])
  where said = maybe False (any ((== DamagedPart) . findingKind) . modelFindings) . shownModel

-- | A round thing that is turned has the size that Blender says. And one can go so near to a small vase that it shows its high
-- level, though its usual place beside the figure is too far away for that.
sizeAndNearness :: FilePath -> IO [String]
sizeAndNearness dir = (++) <$> withBench plainTools column <*> withBench plainTools vase
  where
    column b = do
      openFile (benchLook b) =<< write dir "Column.glb" (glbOf turnedColumn)
      (there, seen) <- frames b wishes0 complete
      let size = modelSize <$> (shownModel =<< listToMaybe seen)
      pure [ "size: a column of 1 m, turned, is " ++ show size | not there || maybe True (\(Vec3 x y z) -> any ((> 1e-3) . abs . subtract 1) [x, y, z]) size ]
    vase b = do
      openFile (benchLook b) =<< write dir "Vase.glb" (fileOf (leveled "Vase" [0, 0, 0] [0.15, 0.26, 0.15] [5, 3, 2, 1]))
      (there, seen) <- frames b wishes0 complete
      case shownModel =<< listToMaybe seen of
        Just m | there, medium : _ <- filter (> 0) (map detailFrom (modelDetails m)) -> do
          let nearest = fst (modelReach m)
          void (settle b wishes0 { wishAway = Just nearest })
          drawn <- map drawnTriangles . take 1 <$> readMVar (benchDrawn b)
          pure ([ "near: the usual place, " ++ show (modelAway m) ++ " m, is before the medium level at " ++ show medium ++ " m, so this test shows nothing" | modelAway m < medium ]
             ++ [ "near: from " ++ show nearest ++ " m there are " ++ show drawn ++ " triangles instead of 60" | drawn /= [60] ])
        _ -> pure ["near: not ready after a minute: " ++ brief seen]

-- | On the body everything looks along X, so there its width lies along Y. The window says how wide a coat is for its wearer, whatever way
-- it looks in the file. (That a chair keeps its own width is among the facts of 'goodFile'.)
worn :: FilePath -> IO [String]
worn dir = concat <$> forM [False, True] (\alongX -> withBench plainTools $ \b -> do
  openFile (benchLook b) =<< write dir "Coat.glb" (glbOf (coat alongX))
  (there, seen) <- frames b wishes0 complete
  yaws <- yawsOf wishSmall b
  big  <- yawsOf wishBig b
  let fact  = (\m -> (modelWorn m, modelSize m)) <$> (shownModel =<< listToMaybe seen)
      front = viewYaw (usualView 96 60)
  pure ([ "worn: a coat that looks along " ++ (if alongX then "X" else "-Y") ++ " in the file is " ++ show fact
        | not there || maybe True (\(hangs, Vec3 x y z) -> not hangs || maximum [abs (x - 0.5), abs (y - 0.3), abs (z - 0.9)] > 1.0e-3) fact ]
     ++ [ "worn: its small pictures do not show it from the front, but from " ++ show yaws | yaws /= [front + pi / 2] ]
     -- The first ones can still have been drawn from the file.
     ++ [ "worn: its large picture does not show it from the front, but from " ++ show big ++ ", the last one first" | take 1 big /= [front + pi / 2] || any (`notElem` [front, front + pi / 2]) big ]))

-- | From where the pictures of this size have shown the model, the last one first.
yawsOf :: (Wishes -> (Int, Int)) -> Bench -> IO [Double]
yawsOf size b = nub . map viewYaw . filter ((== fst (size wishes0)) . viewWidth) . map drawnView <$> readMVar (benchDrawn b)

-- | Sixty leaves, and a lowest level that is ours: the window hears that the model is mostly loose leaves. (That it hears nothing about a
-- chair is among the facts of 'goodFile'; when exactly it does is in UploadLevelsSelftest.)
looseLeaves :: FilePath -> IO [String]
looseLeaves dir = withBench plainTools { toolLevels = \_ _ plan -> pure plan { planAssets = map lowest (planAssets plan) } } $ \b -> do
  openFile (benchLook b) =<< write dir "Leaves.glb" (glbOf turnedColumn { sampleMeshes = [ [ like { primPoints = (primPoints like) { rawRows = points }, primOrder = (\raw -> raw { rawRows = map (: []) corners }) <$> primOrder like } ] ] })
  (there, seen) <- frames b wishes0 complete
  let said = modelLeaves <$> (shownModel =<< listToMaybe seen)
  pure [ "leaves: the window hears " ++ show said | not there || said /= Just True ]
  where
    like    = nested (Thing "Leaves" [0, 0, 0] [1, 1, 1] 1 0)
    points  = [ [0.1 * fromIntegral k + x, y, 0.1 * fromIntegral (k `rem` 7)] | k <- [0 .. 59 :: Int], (x, y) <- [(0, 0), (0.05, 0), (0.05, 0.05), (0, 0.05)] ]
    corners = concat [ map (fromIntegral (4 * k) +) [0, 1, 2, 0, 2, 3] | k <- [0 .. 59 :: Int] ]
    lowest planned = planned { plannedSource = source, plannedAsset = either (error . show) id (Encode.encode source), plannedMade = [LowestBlock] }
      where
        source = (plannedSource planned) { sourceLevels = levels { levelLowest = Just (levelHigh levels) } }
        levels = sourceLevels (plannedSource planned)

-- ------------------------------------------------------------------------------------------------ 7. lighter levels

-- | A house out of nine boxes inside each other, so high, without lower levels.
house :: Double -> BS.ByteString
house high = fileOf [Thing "House" [0, 0, 0] [8, high, 8] 9 0]

-- | How many of its boxes each level has. The real levels have their own test.
boxesOf :: Lightness -> [Int]
boxesOf light = case light of { AsItLooks -> [9, 8, 7, 6]; Lighter -> [9, 6, 4, 3]; Lightest -> [9, 4, 2, 1] }

boxLevels :: Lightness -> Plan -> Plan
boxLevels light plan = plan { planAssets = map one (planAssets plan) }
  where
    one planned = planned { plannedSource = source, plannedAsset = either (error . show) id (Encode.encode source), plannedMade = [MediumBlock, LowBlock, LowestBlock] }
      where
        high   = levelHigh (sourceLevels (plannedSource planned))
        source = (plannedSource planned) { sourceLevels = case map only (drop 1 (boxesOf light)) of { [medium, low, lowest] -> Levels high (Just medium) (Just low) (Just lowest); _ -> Levels high Nothing Nothing Nothing } }
        only n = high { meshParts = [ p { partIndices = VS.take (36 * n) (partIndices p) } | p <- meshParts high ] }

-- | The model is there with these levels, with all its pictures, and nothing more is being made.
lightIs :: Lightness -> Shown -> Bool
lightIs light shown = complete shown && not (shownMaking shown) && fmap modelLight (shownModel shown) == Just light

trianglesOf :: [Shown] -> [Int]
trianglesOf seen = [ detailTriangles d | Just m <- [shownModel =<< listToMaybe seen], d <- modelDetails m ]

-- | The levels of all models that were shown, without those that follow the same.
lightsOf :: [Shown] -> [Lightness]
lightsOf seen = map fst (filter (\(light, before) -> Just light /= before) (zip lights (Nothing : map Just lights)))
  where lights = [ modelLight m | s <- reverse seen, Just m <- [shownModel s] ]

-- | A click gives other numbers and other pictures, and until they are there the ones of before. The file is not read for that, not even
-- when it has gone, and the window is not told that it has changed. The way back gives the first numbers again. A model that is still in the
-- pictures while the next file is read is not being made any more.
clicks :: FilePath -> IO [String]
clicks dir = withBench plainTools { toolLevels = \light _ plan -> pure (boxLevels light plan) } $ \b -> do
  path <- write dir "House.glb" (house 6)
  next <- write dir "Next.glb" (house 5)
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 (lightIs AsItLooks)
  _     <- settle b wishes0
  removeFile path
  found <- forM (zip [Lighter, Lightest, AsItLooks] [AsItLooks, Lighter, Lightest]) $ \(light, before) -> do
    ((ok, s), drawn) <- during b (frames b wishes0 { wishLight = light } (lightIs light) <* settle b wishes0 { wishLight = light })
    let small = sort (nub (map drawnTriangles (filter (\d -> viewWidth (drawnView d) == 96) drawn)))
        waits = [ modelLight m | w <- s, shownMaking w, Just m <- [shownModel w] ]
    pure ( maybe 0 (impactShape . modelImpact) (shownModel =<< listToMaybe s)
         , [ "clicks: " ++ show light ++ " gives " ++ show (trianglesOf s) ++ " triangles, " ++ brief s | not ok || trianglesOf s /= map (12 *) (boxesOf light) ]
           ++ [ "clicks: " ++ show light ++ ": the small pictures show " ++ show small ++ " triangles" | small /= sort (map (12 *) (boxesOf light)) ]
           ++ [ "clicks: " ++ show light ++ ": the window was told " ++ show (toldOf s) | toldOf s /= [FileIsRead "House.glb"] ]
           ++ [ "clicks: " ++ show light ++ ": while it was made the model had the levels " ++ show waits | null waits || any (/= before) waits ] )
  n     <- readMVar (benchReads b)
  _     <- frames b wishes0 { wishLight = Lighter } (lightIs Lighter)
  openFile (benchLook b) next
  (ok, s2) <- frames b wishes0 (\s -> lightIs AsItLooks s && shownFile s == FileIsRead "Next.glb")
  let weights = map fst found
      start'  = impactShape . modelImpact <$> (shownModel =<< listToMaybe seen)
  pure ([ "clicks: not ready after a minute: " ++ brief seen | not there ] ++ concatMap snd found
     ++ [ "clicks: the shape weighs " ++ show weights ++ ", and " ++ show start' ++ " at the start"
        | case (weights, start') of { ([lighter, lightest, again], Just start) -> not (lightest < lighter && lighter < start) || again /= start; _ -> True } ]
     ++ [ "clicks: the file was read " ++ show n ++ " times" | n /= 1 ]
     ++ [ "clicks: the next file begins with " ++ brief s2 | not ok || trianglesOf s2 /= map (12 *) (boxesOf AsItLooks) ]
     ++ [ "clicks: the model of the file before is being made" | or [ shownMaking s | s <- s2, fmap modelLight (shownModel s) == Just Lighter ] ])

-- | 8. What the shape would weigh with each of the three looks, as the buttons say it. Nothing = not there yet.
shapesOf :: Shown -> [Maybe Double]
shapesOf s = [ lightImpact m light >>= fmap impactShape | Just m <- [shownModel s], light <- [minBound .. maxBound] ]

-- | Nobody clicks, and a moment later each button has its number, for the shape of now and also for another one. A click then gives just what the
-- button has said, and no number goes away again. A new version of the file has numbers of its own, and the next file too, never one of before.
threeNumbers :: FilePath -> IO [String]
threeNumbers dir = withBench plainTools { toolOthers = True, toolEvery = 20000, toolLevels = \light _ plan -> pure (boxLevels light plan) } $ \b -> do
  path <- write dir "House.glb" (house 6)
  next <- write dir "Next.glb" (house 2)
  openFile (benchLook b) path
  (there, s1) <- frames b wishes0 (\s -> lightIs AsItLooks s && allThere s)
  let said = concatMap shapesOf (take 1 s1)
  loose <- fst <$> frames b wishes0 { wishSolid = Just LooseParts } (\s -> fmap modelSolid (shownModel s) == Just LooseParts && solidsAgree s && solidOf s /= concatMap solidOf (take 1 s1))
  found <- forM (zip [Lighter, Lightest, AsItLooks] (drop 1 said ++ take 1 said)) $ \(light, number) -> do
    (ok, s) <- frames b wishes0 { wishLight = light } (lightIs light)
    let now = impactShape . modelImpact <$> (shownModel =<< listToMaybe s)
    pure ([ "numbers: the button " ++ show light ++ " said " ++ show number ++ ", and a click gives " ++ show now | not ok || now /= number ]
       ++ [ "numbers: after the click on " ++ show light ++ " the buttons say " ++ show other ++ " instead of " ++ show said | other : _ <- [filter (/= said) (map shapesOf s)] ])
  -- It is exported again, and is now what the next file is too.
  _        <- write dir "House.glb" (house 2)
  (ok3, s3) <- frames b wishes0 (\s -> allThere s && sizeOf s /= concatMap sizeOf (take 1 s1))
  openFile (benchLook b) next
  (ok, s2) <- frames b wishes0 (\s -> lightIs AsItLooks s && allThere s && shownFile s == FileIsRead "Next.glb")
  let own    = concatMap shapesOf (take 1 s2)
      isNext = (== concatMap sizeOf (take 1 s2)) . sizeOf
      fits s = and (zipWith (\a b' -> isNothing a || a == b') (shapesOf s) (if isNext s then own else said))
  pure ([ "numbers: not there after a minute: " ++ show said ++ ", " ++ brief s1 | not there ]
     ++ [ "numbers: they do not belong to the shape of now" | not loose ]
     ++ concat found
     ++ [ "numbers: the three looks weigh the same, or both files do, so nothing can be seen here: " ++ show (said, own) | length (nub said) /= 3 || or (zipWith (==) said own) ]
     ++ [ "numbers: the next file has " ++ show own ++ ", " ++ brief s2 | not ok ]
     ++ [ "numbers: the new version has " ++ show (concatMap shapesOf (take 1 s3)) ++ " and not " ++ show own ++ ", " ++ brief s3 | not ok3 || concatMap shapesOf (take 1 s3) /= own ]
     ++ [ "numbers: beside the new version or the next file stand " ++ show (shapesOf s) | s <- take 1 (filter (not . fits) (s3 ++ s2)) ])
  where
    allThere s    = length (shapesOf s) == 3 && all isJust (shapesOf s)
    solidOf s     = [ impactSolid (modelImpact m) | Just m <- [shownModel s] ]
    solidsAgree s = and [ (impactSolid <$> (lightImpact m light >>= id)) == Just (impactSolid (modelImpact m)) | Just m <- [shownModel s], light <- [minBound .. maxBound] ]
    sizeOf s      = [ modelSize m | Just m <- [shownModel s] ]

-- | The numbers nobody has asked for must not hold up what the creator exports, no click, and not the end either: here one of them never gets done.
stuckNumber :: FilePath -> IO [String]
stuckNumber dir = withBench plainTools { toolOthers = True, toolEvery = 20000, toolLevels = oneNever } $ \b -> do
  path <- write dir "Stuck.glb" (house 6)
  openFile (benchLook b) path
  (there, s1) <- frames b wishes0 twoThere
  _           <- write dir "Stuck.glb" (house 4)
  (newer, s3) <- frames b wishes0 (\s -> twoThere s && map modelSize (maybe [] pure (shownModel s)) /= [ modelSize m | Just m <- map shownModel (take 1 s1) ])
  (ok, s2)    <- frames b wishes0 { wishLight = Lighter } (lightIs Lighter)
  pure ([ "stuck: two numbers are not there after a minute: " ++ show (concatMap shapesOf (take 1 s1)) | not there ]
     ++ [ "stuck: what was exported again waits for a number: " ++ brief s3 | not newer ]
     ++ [ "stuck: the click waits for a number: " ++ brief s2 | not ok ])
  where
    twoThere s = lightIs AsItLooks s && length (filter isJust (shapesOf s)) == 2
    oneNever light wanted plan = if light == Lightest then neverDone wanted else pure (boxLevels light plan)
    neverDone :: IO () -> IO a
    neverDone wanted = wanted >> threadDelay 1000 >> neverDone wanted

-- | Levels that take half a second. The maker asks all the time whether anybody still wants them, as the real one does.
slowLevels :: MVar [Lightness] -> Lightness -> IO () -> Plan -> IO Plan
slowLevels ready light wanted plan = do
  start <- getMonotonicTimeNSec
  let go = wanted >> getMonotonicTimeNSec >>= \now -> when (now < start + 500000000) (threadDelay 1000 >> go)
  go
  modifyMVar_ ready (evaluate . (light :))
  pure (boxLevels light plan)

-- | Five clicks at once: only the last one counts. And two more: there and back again. The model stays, and nobody waits.
manyClicks :: FilePath -> IO [String]
manyClicks dir = do
  ready <- newMVar []
  withBench plainTools { toolLevels = slowLevels ready } $ \b -> do
    path <- write dir "Clicks.glb" (house 6)
    openFile (benchLook b) path
    (there, seen) <- frames b wishes0 (lightIs AsItLooks)
    early <- mapM (\light -> oneFrame b wishes0 { wishLight = light }) [Lighter, Lightest, Lighter, AsItLooks, Lightest]
    (ok, s1) <- frames b wishes0 { wishLight = Lightest } (lightIs Lightest)
    more  <- mapM (\light -> oneFrame b wishes0 { wishLight = light }) [AsItLooks, Lightest]
    end   <- settle b wishes0 { wishLight = Lightest }
    (ok2, s2) <- frames b wishes0 { wishLight = Lightest } (lightIs Lightest)
    made  <- readMVar ready
    let shown = lightsOf (s2 ++ end : reverse more ++ s1 ++ reverse early)
    pure ([ "many clicks: not ready after a minute: " ++ brief (s2 ++ s1 ++ seen) | not (there && ok && ok2) ]
       ++ [ "many clicks: models with the levels " ++ show shown ++ " were shown" | shown /= [AsItLooks, Lightest] ]
       ++ [ "many clicks: made were " ++ show (reverse made) | reverse made /= [AsItLooks, Lightest] ])

-- | A click while the file is being read, and one just after Blender has written it again: at the end it is the newest version with the levels
-- of the last click.
clicksBetween :: FilePath -> IO [String]
clicksBetween dir = do
  gate  <- newEmptyMVar
  begun <- newEmptyMVar
  withBench plainTools { toolEvery = 20000, toolRead = \path -> tryPutMVar begun () >> readMVar gate >> readModelFile path, toolLevels = \light _ plan -> pure (boxLevels light plan) } $ \b -> do
    path <- write dir "Between.glb" (house 6)
    openFile (benchLook b) path
    early <- oneFrame b wishes0
    takeMVar begun
    click <- oneFrame b wishes0 { wishLight = Lighter }
    putMVar gate ()
    (ok1, s1) <- frames b wishes0 { wishLight = Lighter } (lightIs Lighter)
    _     <- write dir "Between.glb" (house 5)
    (ok2, s2) <- frames b wishes0 { wishLight = Lightest } (\s -> lightIs Lightest s && tall s == Just 5)
    end   <- settle b wishes0 { wishLight = Lightest }
    pure ([ "between: a click while the file is read gives " ++ brief s1 ++ " with " ++ show (trianglesOf s1) ++ " triangles" | not ok1 || trianglesOf s1 /= map (12 *) (boxesOf Lighter) ]
       ++ [ "between: before that there were models with the levels " ++ show (lightsOf (s1 ++ [click, early])) | lightsOf (s1 ++ [click, early]) /= [Lighter] ]
       ++ [ "between: a click after the file has changed gives " ++ brief s2 ++ ", high " ++ show (tall end) | not ok2 || tall end /= Just 5 || trianglesOf [end] /= map (12 *) (boxesOf Lightest) ])
  where tall s = (\m -> let Vec3 _ _ z = modelSize m in fromIntegral (round (100 * z) :: Int) / 100 :: Double) <$> shownModel s

-- | A click while a newer version is being read, and then that version disappears. The model of before gets the levels, and the window does
-- not say for the rest of the day that it is reading.
clickAndGone :: FilePath -> IO [String]
clickAndGone dir = do
  reads' <- newMVar (0 :: Int)
  begun  <- newEmptyMVar
  let reading path = do
        n <- modifyMVar reads' (\n -> pure (n + 1, n + 1))
        if n == 2 then putMVar begun () >> threadDelay 600000000 >> throwIO (ErrorCall "not stopped") else readModelFile path
  withBench plainTools { toolEvery = 20000, toolRead = reading, toolLevels = \light _ plan -> pure (boxLevels light plan) } $ \b -> do
    path <- write dir "Gone.glb" (house 6)
    openFile (benchLook b) path
    (there, seen) <- frames b wishes0 (lightIs AsItLooks)
    _     <- write dir "Gone.glb" (house 5)
    takeMVar begun
    (told, s1) <- frames b wishes0 (\s -> shownFile s == ReadingFile "Gone.glb")
    removeFile path
    (ok, s2)   <- frames b wishes0 { wishLight = Lighter } (lightIs Lighter)
    end   <- settle b wishes0 { wishLight = Lighter }
    pure ([ "gone: not ready after a minute: " ++ brief (s1 ++ seen) | not (there && told) ]
       ++ [ "gone: after the click it is " ++ brief s2 ++ ", and later " ++ brief [end] | not ok || shownFile end /= FileIsRead "Gone.glb" || trianglesOf [end] /= map (12 *) (boxesOf Lighter) ])

-- | Levels that cannot be made, because of a mistake of ours or because there is no time: the model of now stays, nobody waits for ever, and
-- the next click works.
cannotBeMade :: FilePath -> IO [String]
cannotBeMade dir = concat <$> forM [("a mistake", \_ -> throwIO (ErrorCall "planted by the test")), ("nothing made", pure)] (\(what, bad) ->
  withBench plainTools { toolLevels = \light _ plan -> if light == Lighter then bad plan else pure (boxLevels light plan) } $ \b -> do
    path <- write dir "Cannot.glb" (house 6)
    openFile (benchLook b) path
    (there, seen) <- frames b wishes0 (lightIs AsItLooks)
    first'        <- oneFrame b wishes0 { wishLight = Lighter }
    (ok1, s1)     <- frames b wishes0 { wishLight = Lighter } (not . shownMaking)
    (ok2, s2)     <- frames b wishes0 { wishLight = Lightest } (lightIs Lightest)
    let now = take 1 s1
    pure ([ "cannot: " ++ what ++ ": not ready after a minute: " ++ brief seen | not there ]
       ++ [ "cannot: " ++ what ++ ": the window does not hear that it is tried" | not (shownMaking first') ]
       ++ [ "cannot: " ++ what ++ ": then it is " ++ brief s1 ++ " with the levels " ++ show (lightsOf now)
          | not ok1 || lightsOf now /= [AsItLooks] || map modelOf now /= map modelOf (take 1 seen) || trianglesOf now /= trianglesOf seen || map shownFile now /= [FileIsRead "Cannot.glb"] ]
       ++ [ "cannot: " ++ what ++ ": the next click gives " ++ brief s2 | not ok2 ]))

-- | Not a test: for each file the land impact and the triangles of the four levels with each of the three buttons, and how long it took from the
-- click (the first time with reading the file). The levels are the real ones. No picture is drawn.
measure :: [FilePath] -> IO ()
measure files = void (timeout 1000 (threadDelay 100000)) >> forM_ files (\path -> do     -- the same first wait as in 'testing'
  left <- withBench usualTools $ \b -> do
    openFile (benchLook b) path
    forM_ [minBound .. maxBound] $ \light -> do
      t0 <- getMonotonicTimeNSec
      (there, seen) <- frames b usualWishes { wishLight = light } (\s -> notRead s || is light s)
      t1 <- getMonotonicTimeNSec
      putStrLn ("MEASURE " ++ takeFileName path ++ " " ++ show light ++ ": " ++ (case shownModel =<< listToMaybe seen of
        Just m | there, any (is light) (take 1 seen) ->
          "land impact " ++ show (impactAbout (modelImpact m)) ++ " (shape " ++ showFFloat (Just 2) (impactShape (modelImpact m)) (", physics " ++ maybe "?" (\x -> showFFloat (Just 2) x "") (impactSolid (modelImpact m)))
            ++ "), triangles " ++ show (map detailTriangles (modelDetails m)) ++ ", " ++ milliseconds (t1 - t0)
        _ -> "nothing: " ++ brief seen))
    pure []
  mapM_ putStrLn left)
  where is light s = fmap modelLight (shownModel s) == Just light && not (shownMaking s) && (case shownFile s of { FileIsRead _ -> True; _ -> False })

-- | Writes what people see from where each lower level begins, with each look: <folder>/<model>_<look>_<level>.ppm. The eye stands at the same
-- place for all looks, and the picture is as high as a usual screen, so the model is as large as in the world.
pictures :: FilePath -> [FilePath] -> IO ()
pictures folder files = void (timeout 1000 (threadDelay 100000)) >> forM_ files (\path -> do
  left <- withBench usualTools { toolOthers = False } $ \b -> do
    openFile (benchLook b) path
    forM_ [minBound .. maxBound] $ \light -> do
      let big = usualWishes { wishBig = (1400, 1080), wishLight = light }
      (_, seen) <- frames b big (\s -> notRead s || (fmap modelLight (shownModel s) == Just light && not (shownMaking s) && (case shownFile s of { FileIsRead _ -> True; _ -> False })))
      forM_ (zip [1 :: Int ..] [ detailFrom d | Just m <- [shownModel =<< listToMaybe seen], d <- drop 1 (modelDetails m) ]) $ \(level, away) -> do
        _     <- settle b big { wishAway = Just (1.0005 * away) }
        given <- readIORef (benchGiven b)
        forM_ (take 1 (filter ((== bigSlot) . givenSlot) given)) $ \g -> do
          let name = takeWhile (/= '.') (takeFileName path) ++ "_" ++ show light ++ "_" ++ show level ++ ".ppm"
              side = "P6\n" ++ show (givenWidth g) ++ " " ++ show (givenHeight g) ++ "\n255\n"
              rows = [ givenPixels g VS.! (4 * i + c) | i <- [0 .. givenWidth g * givenHeight g - 1], c <- [0, 1, 2] ]
          BS.writeFile (folder </> name) (BS.pack (map (fromIntegral . fromEnum) side ++ rows))
          putStrLn ("PICTURE " ++ name ++ " from " ++ showFFloat (Just 1) away " m")
    pure []
  mapM_ putStrLn left)

-- | Somebody turns a model for half a second that takes 40 ms for each picture. He sees it turn, in quick pictures, and at
-- the end there is a good one.
turning :: FilePath -> IO [String]
turning dir = withBench plainTools { toolDraw = \cancel view parts materials -> threadDelay 40000 >> drawPreview cancel view parts materials } $ \b -> do
  path <- write dir "Turning.glb" (fileOf chair)
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 complete
  _      <- settle b wishes0
  before <- length <$> readIORef (benchGiven b)
  gaps   <- newIORef 0
  start  <- getMonotonicTimeNSec
  let turn n lastly = do
        _   <- oneFrame b wishes0 { wishYaw = fromIntegral (n :: Int) / 100 }
        now <- getMonotonicTimeNSec
        modifyIORef' gaps (max (now - lastly))
        if now > start + 500000000 then pure n else threadDelay 4000 >> turn (n + 1) now
  (end, quick) <- during b (turn 1 start)
  given  <- readIORef (benchGiven b)
  gap    <- readIORef gaps
  (_, after) <- during b (settle b wishes0 { wishYaw = fromIntegral end / 100 })
  let arrived = length given - before
      samples = map (viewSamples . drawnView)
  -- When this program had to stand still for a while, the painter was right to take that for a rest.
  putStrLn ("  turned for half a second: " ++ show arrived ++ " pictures arrived, the longest frame took " ++ milliseconds gap)
  pure ([ "turning: not ready after a minute: " ++ brief seen | not there ]
        ++ [ "turning: only " ++ show arrived ++ " pictures arrived in half a second" | arrived < 2 ]
        ++ [ "turning: the pictures have " ++ show (samples quick) ++ " samples" | gap < 80000000, any (/= 1) (samples quick) ]
        ++ [ "turning: at the end come " ++ show (samples after) ++ " samples" | take 1 (reverse (samples (filter ((== 320) . viewWidth . drawnView) after))) /= [4] ])

-- ------------------------------------------------------------------------------------------------ 8. how long a call takes

calls :: Int
calls = 100000

manyCalls :: FilePath -> IO [String]
manyCalls dir = withBench plainTools $ \b -> do
  path <- write dir "Calls.glb" (fileOf chair)
  openFile (benchLook b) path
  (there, seen) <- frames b wishes0 complete
  let go n longest whole
        | n >= calls = pure (longest, whole)
        | otherwise  = do
            wishes <- evaluate (force wishes0 { wishYaw = fromIntegral n / 5000 })
            t0     <- getMonotonicTimeNSec
            _      <- tick (benchLook b) wishes >>= evaluate
            t1     <- getMonotonicTimeNSec
            go (n + 1) (max longest (t1 - t0)) (whole + (t1 - t0))
  (longest, whole) <- go 0 0 0
  putStrLn ("  " ++ show calls ++ " calls of tick while the model turns: the longest took " ++ milliseconds longest ++ ", all together " ++ milliseconds whole)
  pure [ "calls: not ready after a minute: " ++ brief seen | not there ]

milliseconds :: (Integral a) => a -> String
milliseconds t = showFFloat (Just 3) (fromIntegral t / 1.0e6 :: Double) " ms"

-- ------------------------------------------------------------------------------------------------ the run

-- | What is bent, and the rule that has to notice it.
bends :: [(String, Bend, String)]
bends = [("--neg-lazy", HandsOverUnfinished, "unfinished"), ("--neg-no-counter", TakesOldAnswers, "old answer")]

bendable :: Bend -> FilePath -> IO [String]
bendable bend dir = (++) <$> whoWorks bend dir <*> lateAnswer bend dir

tests :: [(String, FilePath -> IO [String])]
tests =
  [ ("a good file", goodFile), ("only what has changed", onlyChanges), ("levels", ownLevels), ("textures", texturesLater), ("refused", refusedStays), ("broken files", broken)
  , ("a file that is followed", follows), ("a file that comes later", comesLater), ("points beside the file", pointsBeside), ("many files", manyFiles), ("a slow file", overtaken), ("closing", closes), ("after closing", nothingAfter)
  , ("too heavy", tooHeavy), ("our own errors", mistakes), ("a log that takes nothing", noLog), ("size and nearness", sizeAndNearness), ("what is worn", worn), ("loose leaves", looseLeaves), ("lighter levels", clicks), ("five clicks at once", manyClicks), ("clicks in between", clicksBetween), ("a click, and the file is gone", clickAndGone), ("levels that cannot be made", cannotBeMade), ("a number on each button", threeNumbers), ("a number that never comes", stuckNumber), ("turning", turning), ("calls", manyCalls), ("who works and what counts", bendable NoBend) ]

main :: IO ()
main = run `catch` \e -> case fromException e of
  Just code -> throwIO (code :: ExitCode)
  Nothing   -> putStrLn ("UPLOAD_LOOK_SELFTEST CRASH " ++ take 400 (show (e :: SomeException))) >> exitWith (ExitFailure 3)

run :: IO ()
run = do
  hSetEncoding stdout utf8
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of { "--measure" : files -> measure files; "--pictures" : folder : files -> pictures folder files; _ -> testing args }

testing :: [String] -> IO ()
testing args = do
  let how     = case [ b | (a, b, _) <- bends, a `elem` args ] of { b : _ -> b; [] -> NoBend }
      strange = [ a | a <- args, "--" `isPrefixOf` a, a `notElem` [ a' | (a', _, _) <- bends ] ]
  unless (null strange) (putStrLn ("UPLOAD_LOOK_SELFTEST unknown switch " ++ unwords strange) >> exitWith (ExitFailure 3))
  tmp   <- getTemporaryDirectory
  stamp <- getMonotonicTimeNSec
  let dir = tmp </> ("opengirl-upload-look-" ++ show stamp)
  createDirectoryIfMissing True dir
  -- The runtime starts a thread for its clock when somebody waits for the first time. It has to be there before we count.
  void (timeout 1000 (threadDelay 100000))
  wrong <- (if how /= NoBend then bendable how dir else do
    found  <- concat <$> forM tests (\(name, test) -> stage name (test dir))
    missed <- concat <$> forM bends (\(switch, bend, rule) -> do
      noticed <- bendable bend dir
      let rules = nub (map (takeWhile (/= ':')) noticed)
      pure [ "bent: " ++ switch ++ " is noticed by " ++ show rules ++ " instead of " ++ show [rule] | rules /= [rule] ])
    pure (found ++ missed)) `finally` removePathForcibly dir
  finish wrong ("tests=" ++ show (length tests) ++ " bent=" ++ show (length bends) ++ " opened=" ++ show opened ++ " calls=" ++ show calls)

stage :: String -> IO a -> IO a
stage name act = do
  t0 <- getMonotonicTimeNSec
  x  <- act
  t1 <- getMonotonicTimeNSec
  putStrLn ("  " ++ name ++ ": " ++ showFFloat (Just 1) (fromIntegral (t1 - t0) / 1.0e9 :: Double) " s")
  pure x

-- | One line at the end. A bad run lists what is wrong first, and the last line names the first of it.
finish :: [String] -> String -> IO ()
finish wrong told = case wrong of
  []        -> putStrLn ("UPLOAD_LOOK_SELFTEST PASS " ++ told)
  first : _ -> do
    forM_ (take 20 wrong) (putStrLn . ("  WRONG " ++) . take 400)
    when (length wrong > 20) (putStrLn ("  and " ++ show (length wrong - 20) ++ " more"))
    putStrLn ("UPLOAD_LOOK_SELFTEST FAIL " ++ take 300 first)
    exitWith (ExitFailure 1)
