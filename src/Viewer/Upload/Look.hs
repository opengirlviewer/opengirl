{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The work behind the upload window. It reads the file, reads it again when Blender has written it again, and draws what
-- the window would like to see. The viewer never waits for any of this.
--
-- Two threads work. The reader reads files and gets the model ready, which takes seconds. The painter draws, up to 100 ms
-- for one picture, so the old model can still be turned while a new file is read. The render thread calls 'tick' once in
-- every frame: it says what it would like to see, and takes what has become ready.
--
-- When the window wishes lighter levels, the reader makes them again from what it has read, and the model takes the place of
-- the one before as a newer version of the file does: the old pictures stay until the new ones are there.
--
-- PIN classes. Reader and painter: PIN_SOLE_FORCER(upload). What one of them has made is worked out completely before
-- another thread gets it ('finished'), so two threads never meet in a value that is only half worked out. The drawing
-- itself: FREE, plain data in and plain data out. Pixels for the engine: PIN_RENDER, inside 'tick' and nowhere else.
module Viewer.Upload.Look
  ( Look, newLook, closeLook, openFile, tick
    -- * For the test
  , newLookWith, Tools(..), usualTools, Bend(..), Stamp
  ) where

import Control.Concurrent (forkIO, killThread, myThreadId, throwTo)
import Control.Concurrent.MVar (MVar, isEmptyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.DeepSeq (NFData(..), force)
import Control.Exception (AsyncException(ThreadKilled), Exception(..), SomeAsyncException, SomeException, asyncExceptionFromException, asyncExceptionToException, bracket, evaluate, throwIO, try, uninterruptibleMask_)
import Control.Monad (foldM, forM_, unless, void, when)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IM
import Data.List (find, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import Data.Word (Word64, Word8)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (labelThread)
import GHC.Generics (Generic)
import System.FilePath (dropExtension, dropTrailingPathSeparator, replaceExtension, takeExtension, takeFileName)
import System.Timeout (timeout)

import Viewer.SafeFile (getTimeAndSize)
import Viewer.Skeleton (JointDef(..), cvBaseScales, cvRestRotTable, defaultRestWorldMatrices, defaultSkeleton, jointNameIndex)
import Viewer.Upload.Asset (Asset(..), Block(..), blockName)
import Viewer.Upload.Check (checkScene)
import Viewer.Upload.Glb (readModelFile)
import Viewer.Upload.Model
import Viewer.Upload.Plan (Family(..), Placement(..), Plan(..), Planned(..), familiesOf, makePlan)
import Viewer.Upload.Preview hiding (Look(..))
import qualified Viewer.Upload.Preview as Preview (Look(..))
import Viewer.Upload.Rig (usualRig)
import Viewer.Upload.Shape (Box(..), boxAround, boxMiddle, boxSides, eachRow, visibleParts, zipVec)
import Viewer.Upload.Shown
import Viewer.Upload.Levels (aboutLevels, manyLeaves, withOwnLevels)
import Viewer.Upload.Solid (detailsOf, impactOf, levelAt, offered, refusedFindings, withSolid)
import Viewer.Upload.Words (counted, exportAgain, withFewerNames)

-- ------------------------------------------------------------------------------------------------ what the test can exchange

data Tools = Tools
  { toolRead     :: !(FilePath -> IO (Either Finding (Scene, [Finding])))
  , toolStamp    :: !(FilePath -> IO (Maybe Stamp))
  , toolDraw     :: !(Cancel -> PreviewView -> [PreviewPart] -> [PreviewMaterial] -> IO (Either Text PreviewResult))
  , toolLevels   :: !(Lightness -> IO () -> Plan -> IO Plan)
  , toolOthers   :: !Bool         -- ^ what the land impact would be with the other levels is worked out too, before anybody asks
  , toolEvery    :: !Int          -- ^ microseconds from one look at the file to the next
  , toolPatience :: !Word64       -- ^ nanoseconds that one drawing may take
  , toolBend     :: !Bend
  }

-- | When a file was written last, and how many bytes it has.
type Stamp = (UTCTime, Integer)

-- | What a bug would do. The test has to notice it.
data Bend
  = NoBend
  | HandsOverUnfinished     -- ^ values go to other threads as they are, not worked out
  | TakesOldAnswers         -- ^ what is found out about a file counts even when a newer file has been opened since
  deriving (Show, Eq, Enum, Bounded)

usualTools :: Tools
usualTools = Tools readModelFile getTimeAndSize drawPreview withOwnLevels True 1000000 5000000000 NoBend

-- | So long after the last change the picture is drawn once more, and well.
restTime :: Word64
restTime = 120000000

-- ------------------------------------------------------------------------------------------------ between the threads

-- | The work of one window. Every field belongs to the render thread alone, or is a letter box between two threads.
data Look = Look
  { lookTools       :: !Tools
  , lookPut         :: !(Slot -> Int -> Int -> VS.Vector Word8 -> IO ())
  , lookBoard       :: !(IORef Board)                   -- ^ only the render thread
  , lookPaths       :: !(MVar FilePath)                 -- ^ any thread -> render thread: a file that somebody opened
  , lookAsks        :: !(MVar Ask)                      -- ^ render thread -> reader
  , lookNews        :: !(MVar News)                     -- ^ reader -> render thread
  , lookOrders      :: !(MVar Order)                    -- ^ render thread -> painter
  , lookPainted     :: !(MVar (IM.IntMap Painted))      -- ^ painter -> render thread: finished pictures by slot. Never empty for long
  , lookReport      :: !(IORef Report)                  -- ^ painter -> render thread; only the painter writes it
  , lookRunning     :: !(IORef (Maybe Running))         -- ^ the drawing that is under way; only the painter writes it
  , lookCallReader  :: !(MVar ())                       -- ^ wakes the reader
  , lookCallPainter :: !(MVar ())                       -- ^ wakes the painter
  }

-- | The files are numbered in the order in which they were opened. Only answers with the newest number count. The number of the
-- file that is open, once more: our levels for it should be as light as this.
data Ask = Ask !Int !FilePath !Lightness | NoMoreAsks

-- | All that is known about a file so far, so a letter that is lost because a newer one came does no harm.
data News = News
  { newsAsk     :: !Int
  , newsFile    :: !FileNow
  , newsFailed  :: !(Maybe Lightness)   -- ^ nothing with such levels will come
  , newsSubject :: !(Maybe Subject)     -- ^ the newest version that can be drawn
  } deriving (Generic, NFData)

-- | What to draw from, what the window would like to see, and when that changed last.
data Order = Order !(Maybe Subject) !Wishes !Word64 | NoMoreOrders

data Painted = Painted
  { paintedWanted :: !Wanted
  , paintedWidth  :: !Int
  , paintedHeight :: !Int
  , paintedPixels :: !(VS.Vector Word8)
  } deriving (Generic, NFData)

data Running = Running
  { runningCancel :: !Cancel
  , runningOf     :: !Int               -- ^ number of the model
  , runningQuick  :: !Bool              -- ^ one sample for each pixel, for somebody who turns the model
  , runningSince  :: !Word64
  }

-- | What went wrong while the model with this number was drawn.
data Report = Report
  { reportOf    :: !Int
  , reportHeavy :: !Bool
  , reportWords :: !(Maybe Finding)
  } deriving (Eq, Generic, NFData)

-- | Puts a letter into its box. A newer one takes the place of one that nobody has fetched. This never waits.
post :: MVar a -> a -> IO ()
post box letter = do
  _      <- tryTakeMVar box
  posted <- tryPutMVar box letter
  unless posted (post box letter)

ring :: MVar () -> IO ()
ring bell = void (tryPutMVar bell ())

-- | Works a value out completely, before another thread can see it.
finished :: NFData a => Look -> a -> IO a
finished look x
  | toolBend (lookTools look) == HandsOverUnfinished = pure x
  | otherwise                                        = evaluate (force x)

-- | Whatever goes wrong inside becomes an answer. Only the end of the thread goes through.
caught :: IO a -> IO (Either SomeException a)
caught act = try act >>= \got -> case got of
  Left e | Just ThreadKilled <- fromException e -> throwIO ThreadKilled
  _                                             -> pure got

-- | For us, in the log. The window says it in plain words.
complain :: String -> SomeException -> IO ()
complain what e = note (what ++ ": " ++ take 300 (show e))

-- | A line in the log. That it cannot be written (a full disk, a closed console) must not end a thread.
note :: String -> IO ()
note text = try (putStrLn ("[UPLOAD-LOOK] " ++ text)) >>= either unlessStopped pure
  where
    unlessStopped e | Just stop <- fromException e = throwIO (stop :: SomeAsyncException)
                    | otherwise                    = pure ()

-- ------------------------------------------------------------------------------------------------ what is drawn

-- | A model as far as it is ready. The reader hands it over again each time there is more of it ('prepare').
data Subject = Subject
  { subjectNumber    :: !Int
  , subjectUsual     :: !Double                 -- ^ metres: from there the whole model fits the large picture
  , subjectMiddle    :: !Vec3
  , subjectFigure    :: !Bool                   -- ^ the model is large enough for the figure beside it
  , subjectParts     :: ![PreviewPart]          -- ^ as the file has it: everything until it is planned, then only what cannot go up
  , subjectMaterials :: ![PreviewMaterial]
  , subjectDressed   :: !Bool                   -- ^ the materials have their textures
  , subjectReady     :: !(Maybe Ready)          -- ^ once it is planned
  } deriving (Generic, NFData)

data Ready = Ready
  { readyFacts  :: !ShownModel                              -- ^ with the usual shape, from the usual distance
  , readyPlan   :: !Plan
  , readyLevels :: !(M.Map (Int, Block) [PreviewPart])      -- ^ each level that has been read back, by asset, in the cube of the asset
  , readySolids :: ![(Solidity, (Impact, [PreviewPart]))]   -- ^ for each shape that is offered; the usual one first
  }

instance NFData Ready where
  rnf (Ready facts (Plan assets placements refused) levels solids) =
    rnf facts `seq` rnf [ (source, asset, unknown, own) | Planned source asset unknown own <- assets ]
    `seq` rnf [ (name, asset, position, turn, scale) | Placement name asset position turn scale <- placements ]
    `seq` rnf refused `seq` rnf levels `seq` rnf solids

-- | Everything that a picture depends on. An equal one would give the same picture, so only a different one is drawn.
data Wanted = Wanted
  { wantedOf     :: !Int                -- ^ number of the model
  , wantedReady  :: !Bool               -- ^ made from the assets, not from the file
  , wantedDress  :: !Bool               -- ^ with textures
  , wantedWidth  :: !Int
  , wantedHeight :: !Int
  , wantedWhat   :: !What
  } deriving (Show, Eq, Generic, NFData)

data What
  = Large !Page !Double !Double !Double !Double !(Maybe Solidity)   -- ^ distance, yaw, pitch, zoom; and the shape, on its page
  | FromAfar !Int                                                   -- ^ what people see where this level begins
  | Bumped !Solidity                                                -- ^ a physics shape over the model
  deriving (Show, Eq, Generic, NFData)

-- | The pictures that the window would like to have, the most important one first.
wantedPictures :: Subject -> Wishes -> [(Slot, Wanted)]
wantedPictures subject wishes =
  -- The engine takes no picture with a side over 4096.
  [ (slot, Wanted { wantedOf = subjectNumber subject, wantedReady = isJust ready, wantedDress = subjectDressed subject, wantedWidth = min 4096 w, wantedHeight = min 4096 h, wantedWhat = what })
  | (slot, (w, h), what) <- (bigSlot, wishBig wishes, large) : maybe [] small ready, w > 0, h > 0 ]
  where
    ready   = subjectReady subject
    page    = wishPage wishes
    large   = Large page (awayOf subject wishes) (within (-1000) 1000 (wishYaw wishes)) (within (-2) 2 (wishPitch wishes)) (within 0.05 50 (wishZoom wishes))
                (if page == SolidPage then chosen wishes <$> ready else Nothing)
    small r = [ (detailSlot n, wishSmall wishes, FromAfar n) | n <- [0 .. 3] ] ++ [ (solidSlot solid, wishSolids wishes, Bumped solid) | (solid, _) <- readySolids r ]

-- | A number between two others. What is no number at all becomes the lower one, because it would never equal itself and
-- the picture would be drawn again and again.
within :: Double -> Double -> Double -> Double
within low high x
  | x > low   = if x < high then x else high
  | otherwise = low

-- | From where the large picture is seen. A slider rounds a little, so its ends lie a hair further out.
awayOf :: Subject -> Wishes -> Double
awayOf subject wishes = case wishAway wishes of
  Just away | away >= 0.999 * nearest, away <= 1.001 * farthest -> within nearest farthest away
  _                                                             -> subjectUsual subject
  where (nearest, farthest) = maybe (subjectUsual subject / 2, 100000) (modelReach . readyFacts) (subjectReady subject)

-- | The shape that counts now.
chosen :: Wishes -> Ready -> Solidity
chosen wishes ready = case wishSolid wishes of
  Just solid | isJust (lookup solid (readySolids ready)) -> solid
  _                                                      -> modelSolid (readyFacts ready)

-- | Where a level begins, for the largest object.
beginning :: Ready -> Int -> Double
beginning ready n = maybe 0 detailFrom (listToMaybe (drop n (modelDetails (readyFacts ready))))

-- | The parts and materials of a picture. Nothing = one of its levels has not been read back yet.
--
-- Each object is seen with the level that Second Life would show at this distance for its own size, so there can be a
-- near level and a far one in the same picture.
makingOf :: Subject -> Wanted -> Maybe ([PreviewPart], [PreviewMaterial])
makingOf subject wanted = case (wantedWhat wanted, subjectReady subject) of
  (Large page away _ _ _ solid, Just ready) -> (if page == SolidPage then under ready solid else plain) <$> placed ready (seenFrom ready away)
  (Large page _ _ _ _ _, Nothing)           -> Just ((if page == SolidPage then faint else id) (plain (subjectParts subject)))
  (FromAfar n, Just ready)                  -> plain <$> placed ready (seenFrom ready (beginning ready n))
  (Bumped solid, Just ready)                -> under ready (Just solid) <$> placed ready (const HighBlock)
  (_, Nothing)                              -> Nothing
  where
    plain parts = (parts, subjectMaterials subject)
    -- A hair further out: exactly where a level begins, rounding must not give the one before it. 'levelAt' gets the plan
    -- only once, so it looks through it only once.
    seenFrom ready away = let level = levelAt (readyPlan ready) in \p -> level p (1.0001 * away)
    under ready solid parts =
      let (grey, greys) = faint (plain parts)
      in (grey ++ maybe [] snd (solid >>= \s -> lookup s (readySolids ready)), greys)
    placed ready level = (subjectParts subject ++) . concat <$> mapM one (planPlacements (readyPlan ready))
      where
        assets = V.fromList (map plannedAsset (planAssets (readyPlan ready)))
        one p  = do
          asset <- assets V.!? placementAsset p
          parts <- M.lookup (placementAsset p, standIn asset (level p)) (readyLevels ready)
          Just [ part { previewWorld = placeOf p } | part <- parts ]

-- | The level that is shown where this one is wanted: when the asset does not have it the next lower one, and if there is
-- none the next higher one. 'planParts' has the same rule.
standIn :: Asset -> Block -> Block
standIn asset wanted = fromMaybe HighBlock (find (brings asset) ([wanted, pred wanted .. LowestBlock] ++ [succ wanted .. HighBlock]))

brings :: Asset -> Block -> Bool
brings asset block = maybe False (> 0) (lookup (blockName block) (assetBlocks asset))

-- | The model in plain grey, so that only the shape over it has a colour. What a picture cuts out of a surface stays cut out.
faint :: ([PreviewPart], [PreviewMaterial]) -> ([PreviewPart], [PreviewMaterial])
faint (parts, materials) = (map grey parts, map pale materials ++ [clay])
  where
    grey part = case previewLook part of
      Preview.Surface k | k < 0 -> part { previewLook = Preview.Surface (length materials) }
      _                         -> part
    pale m = case (previewAlpha m, previewColour m) of
      (Opaque, _)          -> clay
      (_, (_, _, _, thin)) -> m { previewColour = (0.32, 0.32, 0.34, thin) }
    clay = PreviewMaterial (0.32, 0.32, 0.34, 1) (0, 0, 0) 0 1 Opaque Nothing

-- ------------------------------------------------------------------------------------------------ from where

-- | The large picture without its distance: 45 degrees from top to bottom. One that is narrower than usual shows as much
-- from left to right as the usual one, so the model never sticks out.
largeView :: Int -> Int -> Bool -> PreviewView
largeView w h figure = (usualView w h)
  { viewLens = FocalPixels (min (fromIntegral h) (fromIntegral w / usualShape) / (2 * tan (pi / 8))), viewFlags = WithGround : [ WithFigure | figure ] }

-- | The large picture is so many times as wide as it is high.
usualShape :: Double
usualShape = 1.7

viewFor :: Subject -> Wanted -> Bool -> [PreviewPart] -> IO (Either Text PreviewView)
viewFor subject wanted fine parts = fmap (\view -> view { viewSamples = if fine then 4 else 1 }) <$> case wantedWhat wanted of
  Large page away yaw pitch zoom _ -> do
    -- As long as it is drawn from the file, it looks the way it does there, and mostly that is the usual one.
    let usual  = (if wantedReady wanted then facing else id) (largeView w h (subjectFigure subject))
        turned = usual { viewYaw = viewYaw usual + yaw, viewPitch = viewPitch usual + pitch
                       , viewFlags = viewFlags usual ++ [ WithWire | page == TrianglesPage ] ++ [ WithInsideOut | page == InsideOutPage ] }
    fmap (larger zoom . (\view -> view { viewDistance = away })) <$> fitPreview turned parts
  -- As large as on a screen of 1080 lines with the usual 60 degrees of Second Life. What would not fit is seen from further away.
  FromAfar n -> fmap (\view -> view { viewDistance = max (maybe 0 (`beginning` n) (subjectReady subject)) (viewDistance view) })
                  <$> fitPreview (facing (usualView w h)) { viewLens = FocalPixels 935, viewFlags = [WithGround] } parts
  Bumped _   -> fitPreview (usualView w h) { viewFlags = [WithGround] } parts
  where
    (w, h) = (wantedWidth wanted, wantedHeight wanted)
    -- What people wear looks along X once it hangs on the body ("Viewer.Upload.Rig"), whatever way it looks in the file.
    facing view = if any previewWorn parts then view { viewYaw = viewYaw view + pi / 2 } else view
    -- The middle of the picture lies between the model and the figure. So it moves towards the model while somebody zooms in,
    -- just so much that the model stays where it is on the screen.
    larger zoom view = view
      { viewTarget = zipVec (\m t -> m + (t - m) / max 1 zoom) (subjectMiddle subject) (viewTarget view)
      , viewLens   = case viewLens view of { FocalPixels f -> FocalPixels (zoom * f); lens -> lens } }

-- ------------------------------------------------------------------------------------------------ the render thread

-- | What the render thread knows.
data Board = Board
  { boardOpen    :: !Bool
  , boardAsked   :: !Int                    -- ^ number of the file that was opened last
  , boardPath    :: !FilePath
  , boardLight   :: !Lightness              -- ^ how light the reader was told to make our levels
  , boardFile    :: !FileNow
  , boardSubject :: !(Maybe Subject)        -- ^ the model in the pictures
  , boardFrom    :: !Int                    -- ^ number of the file it comes from
  , boardFailed  :: !(Maybe Lightness)      -- ^ nothing with such levels will come
  , boardWishes  :: !Wishes
  , boardMoved   :: !Word64                 -- ^ when the wishes or the model changed last
  , boardShows   :: !(IM.IntMap Wanted)     -- ^ what the engine has in each slot
  }

-- | Starts the two threads. The function gets finished pictures: slot, width, height, and red green blue alpha with the
-- top row first. It is called inside 'tick' and nowhere else.
newLook :: (Slot -> Int -> Int -> VS.Vector Word8 -> IO ()) -> IO Look
newLook = newLookWith usualTools
{-# INLINABLE newLook #-}

newLookWith :: Tools -> (Slot -> Int -> Int -> VS.Vector Word8 -> IO ()) -> IO Look
newLookWith tools put = do
  -- The reader needs the tables of the body, and so do the avatars of the viewer. So they are worked out before it starts. The
  -- places at rest are for the attachment points ("Left Ear").
  let each table = V.foldl' (flip seq) () table
  evaluate (rnf (map jdName (V.toList defaultSkeleton), jointNameIndex) `seq` each cvBaseScales `seq` each cvRestRotTable `seq` each defaultRestWorldMatrices)
  look <- evaluate =<< Look tools put <$> newIORef (Board True 0 "" AsItLooks NoFile Nothing 0 Nothing usualWishes 0 IM.empty) <*> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar
            <*> newMVar IM.empty <*> newIORef (Report 0 False Nothing) <*> newIORef Nothing <*> newEmptyMVar <*> newEmptyMVar
  forM_ [("upload-read", reader), ("upload-draw", painter)] $ \(name, work) -> do
    thread <- forkIO (work look)
    labelThread thread name
  pure look
{-# INLINABLE newLookWith #-}

-- | Ends everything, also in the middle of reading or drawing. After this no picture is handed over. On the render thread;
-- it does not wait until the two threads have ended.
closeLook :: Look -> IO ()
closeLook look = do
  board <- readIORef (lookBoard look)
  when (boardOpen board) $ do
    writeIORef (lookBoard look) $! board { boardOpen = False, boardSubject = Nothing, boardShows = IM.empty }
    post (lookAsks look) NoMoreAsks
    post (lookOrders look) NoMoreOrders
    ring (lookCallReader look)
    ring (lookCallPainter look)
    readIORef (lookRunning look) >>= mapM_ (cancelDrawing . runningCancel)
{-# INLINABLE closeLook #-}

-- | Any thread may call this. The next 'tick' sees it.
openFile :: Look -> FilePath -> IO ()
openFile look path = evaluate (force path) >>= post (lookPaths look)
{-# INLINABLE openFile #-}

-- | Once in every frame, on the render thread. It takes what is ready, and never waits.
tick :: Look -> Wishes -> IO Shown
tick look asked = do
  board <- readIORef (lookBoard look)
  if not (boardOpen board) then pure nothingShown else do
    now    <- getMonotonicTimeNSec
    wishes <- evaluate (force asked)
    opened <- tryTakeMVar (lookPaths look) >>= askFor look board (wishLight wishes)
    news   <- tryTakeMVar (lookNews look)
    let bend    = toolBend (lookTools look)
        told    = maybe opened (accept bend opened) news
        number  = subjectNumber <$> boardSubject told
        changed = wishes /= boardWishes board || number /= (subjectNumber <$> boardSubject board)
        seen    = told { boardWishes = wishes, boardMoved = if changed then now else boardMoved board }
    when (changed || isJust news) $ do
      order <- evaluate (Order (boardSubject seen) wishes (boardMoved seen))
      post (lookOrders look) order
      ring (lookCallPainter look)
    -- A quick picture may go on when the view changes. Somebody who turns the model sends a new view in every frame, and
    -- would otherwise never see one.
    running <- readIORef (lookRunning look)
    forM_ running $ \r -> when (number /= Just (runningOf r) || changed && not (runningQuick r) || now > runningSince r + toolPatience (lookTools look))
      (cancelDrawing (runningCancel r))
    -- Before the pixels go out: if the window fails there, we still know which file was asked for.
    writeIORef (lookBoard look) $! seen
    handed <- handOne look number seen
    report <- readIORef (lookReport look)
    let mine  = number == Just (reportOf report)
        after | mine && reportHeavy report = handed { boardShows = IM.empty }
              -- A picture of the version before must not stand beside the numbers of one that cannot be drawn.
              | mine && fmap findingKind (reportWords report) == Just DamagedPart = handed { boardShows = IM.filter ((== number) . Just . wantedOf) (boardShows handed) }
              | otherwise = handed
    writeIORef (lookBoard look) $! after
    evaluate (shownOf after (if mine then report else Report 0 False Nothing))
{-# INLINABLE tick #-}

-- | Somebody has opened a file: from now on only answers with its number count. Or the window wishes other levels for the one that is
-- open: then it keeps its number, and whatever is said about it still counts.
askFor :: Look -> Board -> Lightness -> Maybe FilePath -> IO Board
askFor look board light opened = case opened of
  Just path -> send board { boardAsked = boardAsked board + 1, boardPath = path, boardFile = ReadingFile (nameOf path) }
  Nothing
    | boardAsked board > 0 && light /= boardLight board -> send board
    | otherwise                                         -> pure board
  where
    send new = do
      ask <- evaluate (Ask (boardAsked new) (boardPath new) light)
      post (lookAsks look) ask
      ring (lookCallReader look)
      pure new { boardLight = light, boardFailed = Nothing }

-- | What the reader has found out. Without a new model the old one stays in the pictures.
accept :: Bend -> Board -> News -> Board
accept bend board news
  | newsAsk news /= boardAsked board && bend /= TakesOldAnswers = board
  | otherwise = case newsSubject news of
      -- The bare shapes of another file do not push out a model that is ready. It stays until the new one is ready too.
      Just subject | isNothing (subjectReady subject), Just old <- boardSubject board, isJust (subjectReady old) -> told
      -- A newer version of the same file: the old pictures stay until the new ones are there.
      Just subject -> told { boardSubject = Just subject, boardFrom = newsAsk news, boardShows = if boardFrom board == newsAsk news then boardShows board else IM.empty }
      -- The one before was never ready, and now nobody is working on it any more.
      Nothing | FileNotRead {} <- newsFile news, maybe False (isNothing . subjectReady) (boardSubject board) -> told { boardSubject = Nothing, boardShows = IM.empty }
              | otherwise -> told
  where told = board { boardFile = newsFile news, boardFailed = newsFailed news }

-- | Hands over one finished picture, the large one first. A picture of an older model is thrown away.
handOne :: Look -> Maybe Int -> Board -> IO Board
handOne look number board = do
  ready <- tryTakeMVar (lookPainted look)
  case IM.minViewWithKey . IM.filter ((== number) . Just . wantedOf . paintedWanted) <$> ready of
    Nothing                              -> pure board              -- the painter is just putting one in
    Just Nothing                         -> board <$ putMVar (lookPainted look) IM.empty
    Just (Just ((slot, picture), other)) -> do
      rest <- evaluate other
      putMVar (lookPainted look) rest
      lookPut look slot (paintedWidth picture) (paintedHeight picture) (paintedPixels picture)
      pure board { boardShows = IM.insert slot (paintedWanted picture) (boardShows board) }

shownOf :: Board -> Report -> Shown
shownOf board report = Shown
  { shownFile    = boardFile board
  , shownModel   = case boardSubject board of
      Just subject | Just ready <- subjectReady subject ->
        let facts = readyFacts ready
            solid = chosen wishes ready
        in Just $! facts { modelSolid = solid, modelAway = awayOf subject wishes, modelImpact = maybe (modelImpact facts) fst (lookup solid (readySolids ready))
                         , modelFindings = modelFindings facts ++ maybeToList (reportWords report) }
      _ -> Nothing
  , shownFilled  = IM.keys (boardShows board)
  , shownDrawing = not (reportHeavy report || failed)
      && or [ IM.lookup slot (boardShows board) /= Just wanted | Just subject <- [boardSubject board], (slot, wanted) <- wantedPictures subject wishes, slot == bigSlot ]
  , shownHeavy   = reportHeavy report
  -- A model of the file before has the levels that it has: the reader does not know it any more.
  , shownMaking  = boardFrom board == boardAsked board && boardFailed board /= Just light && or [ modelLight (readyFacts ready) /= light | Just ready <- [subjectReady =<< boardSubject board] ] }
  where
    wishes = boardWishes board
    light  = wishLight wishes
    failed = fmap findingKind (reportWords report) == Just DamagedPart

nameOf :: FilePath -> Text
nameOf = T.pack . takeFileName . dropTrailingPathSeparator

-- ------------------------------------------------------------------------------------------------ the painter

data Next
  = Idle
  | Later !Int                                                          -- ^ in so many microseconds
  | Paint !Slot !Wanted !Bool ([PreviewPart], [PreviewMaterial])        -- ^ True = well, with four samples

-- | The first picture that is missing and can be drawn. While something moves only the large one is drawn, and quickly.
-- When all has been at rest for a moment it is drawn once more, and then the small ones follow.
nextOf :: Word64 -> Subject -> Wishes -> Word64 -> IM.IntMap (Wanted, Bool) -> Next
nextOf now subject wishes moved done = case missing of
  picture : _              -> picture
  [] | resting             -> Idle
     | otherwise           -> Later (fromIntegral ((moved + restTime - now) `quot` 1000) + 1)
  where
    resting = now >= moved + restTime
    missing = [ Paint slot wanted resting making | (slot, wanted) <- wantedPictures subject wishes, resting || slot == bigSlot, needed slot wanted, Just making <- [makingOf subject wanted] ]
    needed slot wanted = case IM.lookup slot done of
      Just (there, fine) | there == wanted -> resting && not fine
      _                                    -> True

painter :: Look -> IO ()
painter look = go Nothing IM.empty (Report 0 False Nothing)
  where
    tools = lookTools look
    call  = lookCallPainter look
    go :: Maybe Order -> IM.IntMap (Wanted, Bool) -> Report -> IO ()
    go before done report = do
      newer <- tryTakeMVar (lookOrders look)
      now   <- getMonotonicTimeNSec
      case maybe before Just newer of
        Just NoMoreOrders -> pure ()
        order@(Just (Order (Just subject) wishes moved)) | not (reportHeavy report && reportOf report == subjectNumber subject) -> do
          choice <- caught (evaluate (nextOf now subject wishes moved done))
          case choice of
            Right (Paint slot wanted fine making) -> paint subject slot wanted fine making done report >>= uncurry (go order)
            Right (Later wait)                    -> timeout wait (takeMVar call) >> go order done report
            Right Idle                            -> takeMVar call >> go order done report
            Left e                                -> do
              told <- broken report (subjectNumber subject) (Left e)
              takeMVar call
              go order done told
        order -> takeMVar call >> go order done report

    paint subject slot wanted fine (parts, materials) done report = do
      cancel  <- newCancel
      since   <- getMonotonicTimeNSec
      running <- evaluate (Running cancel number (not fine) since)
      -- We say first that we are drawing, and look then for a newer order. 'tick' does it the other way round, so one of the
      -- two always notices the other.
      atomicWriteIORef (lookRunning look) (Just running)
      newer   <- not <$> isEmptyMVar (lookOrders look)
      got     <- if newer then pure (Right (Left "")) else
                   caught (viewFor subject wanted fine parts >>= either (pure . Left) (\view -> toolDraw tools cancel view parts materials))
      atomicWriteIORef (lookRunning look) Nothing
      ended   <- getMonotonicTimeNSec
      stopped <- isCancelled cancel
      case got of
        Right (Right result) -> do
          ready <- finished look (Painted wanted (resultWidth result) (resultHeight result) (resultPixels result))
          modifyMVar_ (lookPainted look) (evaluate . IM.insert slot ready)
          told  <- if slot /= bigSlot then pure report else publish report (Report number False (if resultLeftOut result > 0 then Just tooMuch else Nothing))
          pure (IM.insert slot (wanted, fine) done, told)
        _ | newer || stopped && ended < since + toolPatience tools -> pure (done, report)
          | stopped                                                -> (,) done <$> publish report (Report number True Nothing)
          -- It counts as drawn. Trying the same again would only fail again.
          | otherwise                                              -> (,) (IM.insert slot (wanted, True) done) <$> (if slot == bigSlot then broken report number got else report <$ logged got)
      where number = subjectNumber subject

    -- The window hears about trouble with the large picture; a small one just stays empty.
    broken before number got = do
      let why  = case got of { Right (Left words') -> words'; _ -> "Something in this viewer went wrong, and that is our mistake." }
          next = Report number False (Just (Finding DamagedPart GoodToKnow [] ("A picture of this model could not be drawn. " <> why) []))
      unless (next == before) (logged got)
      publish before next

    logged = either (complain "a picture") (either (note . ("a picture: " ++) . T.unpack) (const (pure ())))

    publish before next
      | next == before = pure before
      | otherwise      = finished look next >>= \ready -> ready <$ atomicWriteIORef (lookReport look) ready

    tooMuch = Finding ObjectHeavy GoodToKnow [] "This model has more triangles than we can draw here, so a part of it is missing in the picture. Everything else still works." []

-- ------------------------------------------------------------------------------------------------ the reader

-- | The file that was opened last.
data Followed = Followed
  { followAsk     :: !Int
  , followPath    :: !FilePath
  , followLight   :: !Lightness           -- ^ how light our levels should be
  , followRead    :: !(Maybe Stamps)      -- ^ of the version that was read
  , followSeen    :: !(Maybe Stamps)      -- ^ at the last look
  , followTold    :: !FileNow             -- ^ what the window was told last
  , followFailed  :: !(Maybe Lightness)   -- ^ nothing with such levels will come
  , followVersion :: !(Maybe Version)     -- ^ the last version that could be read
  , followSubject :: !(Maybe Subject)     -- ^ and what was made of it
  , followWeighed :: ![(Lightness, [(Solidity, Impact)])]   -- ^ of the same version: 'modelLights'
  }

-- | What was read: the scene, what the reader of files says about it, and the plan with nothing but the levels that the file brings. All
-- other levels can be made from that without the file. It never leaves the reader.
data Version = Version !Scene ![Finding] Plan

-- | Of the file, and of the .bin beside a .gltf.
type Stamps = (Stamp, Maybe Stamp)

-- | Somebody has opened another file or closed the window, so nobody needs the rest of this work. It comes from another
-- thread, and whoever catches all that goes wrong has to let it through like the others of that kind.
data Newer = Newer deriving (Show)

instance Exception Newer where
  toException   = asyncExceptionToException
  fromException = asyncExceptionFromException

unlessNewer :: Look -> IO ()
unlessNewer look = do
  none <- isEmptyMVar (lookAsks look)
  unless (none || toolBend (lookTools look) == TakesOldAnswers) (throwIO Newer)

-- | Work that ends at once when there is a newer letter for the reader, also in the middle of a long calculation. A small
-- thread watches the bell meanwhile; 'timeout' is made in the same way.
untilNewer :: Look -> IO a -> IO a
untilNewer look = untilNewerOr look Nothing

-- | This work also ends when something else has happened. The small thread asks for that as often as the reader looks at the file.
untilNewerOr :: Look -> Maybe (IO Bool) -> IO a -> IO a
untilNewerOr look happened work
  | toolBend (lookTools look) == TakesOldAnswers = work
  | otherwise = do
      me <- myThreadId
      bracket (forkIO (watch me)) (uninterruptibleMask_ . killThread) (const work)
  where
    bell = lookCallReader look
    -- It can only be stopped while it waits. So the bell is never lost between the two lines.
    watch me = do
      if isJust happened then void (timeout (toolEvery (lookTools look)) (takeMVar bell)) else takeMVar bell
      none <- isEmptyMVar (lookAsks look)
      over <- if none then fromMaybe (pure False) happened else True <$ ring bell
      if over then throwTo me Newer else watch me

tell :: Look -> News -> IO ()
tell look news = finished look news >>= post (lookNews look)

reader :: Look -> IO ()
reader look = go 1 Nothing
  where
    tools = lookTools look
    call  = lookCallReader look
    -- The number is the one for the next model.
    go :: Int -> Maybe Followed -> IO ()
    go number followed = do
      quiet <- isEmptyMVar (lookAsks look)
      case followed of
        Just f | quiet, not (changed f (followSeen f)), light : _ <- notWeighed f, Just read' <- followVersion f, Just now <- followSubject f -> weigh number f read' now light
        _ -> listen number followed

    listen number followed = do
      -- With a file to look after it wakes up by itself. A network drive that sleeps holds up only this thread.
      if isJust followed then void (timeout (toolEvery tools) (takeMVar call)) else takeMVar call
      ask <- tryTakeMVar (lookAsks look)
      case (ask, followed) of
        (Just NoMoreAsks, _)     -> pure ()
        (Just (Ask n _ light), Just f)
          | n == followAsk f, Just read' <- followVersion f, Just now <- followSubject f -> otherLevels number f { followLight = light, followFailed = Nothing } read' now
        (Just (Ask n path light), _) -> do
          stamp <- stampOf path
          version number (Followed n path light Nothing stamp (ReadingFile (nameOf path)) Nothing Nothing Nothing [])
        (Nothing, Nothing)       -> go number Nothing
        (Nothing, Just f)        -> do
          stamp <- stampOf (followPath f)
          -- And nobody has written on it since the last look.
          if changed f stamp && stamp == followSeen f then version number f else go number (Just f { followSeen = stamp })

    -- The file is not the one that was read any more. When it is gone nothing changes.
    changed f stamp = isJust stamp && stamp /= followRead f

    -- The points of a .gltf lie in a .bin beside it, and an exporter may write that one last. So both have to be at rest, and when
    -- one of the two is new the model is read again.
    stampOf path = do
      own    <- lookAt path
      beside <- if map toLower (takeExtension path) == ".gltf" then lookAt (replaceExtension path "bin") else pure Nothing
      pure (fmap (\stamp -> (stamp, beside)) own)
    lookAt path = either (const Nothing) id <$> caught (toolStamp tools path)

    -- Reads the file as it is now. Its stamp was taken before that, so if somebody writes on it meanwhile the next looks notice.
    version number f = do
      begun <- if cannotOpen (followTold f) then pure f else say f (ReadingFile name)
      got   <- caught (untilNewer look (toolRead tools (followPath f) >>= either (pure . Left) (fmap Right . ready begun)))
      case got of
        Right (Right (read', subject)) -> go (number + 1) (Just (withOwnWeight begun { followRead = followSeen f, followTold = FileIsRead name, followFailed = Nothing, followVersion = Just read', followSubject = Just subject, followWeighed = [] }))
        Right (Left why)      -> failed begun why
        -- When somebody wants other levels meanwhile, the version of before gets them first, and with it the window hears again what it has heard
        -- about that one. The new version is read after that, or never, if it has gone by then.
        Left e | Just Newer <- fromException e -> go (number + 1) (Just begun { followTold = followTold f })
               | otherwise                     -> complain "a file" e >> failed begun (ourMistake name)
      where
        name = nameOf (followPath f)
        ready begun (scene, notes) = do
          let read' = Version scene notes (makePlan usualRig scene)
          (,) read' <$> prepare look number begun { followWeighed = [] } (FileIsRead name) Nothing read'
        failed begun why = do
          after <- say begun { followFailed = Just (followLight f) } ((if isJust (followSubject f) then NewerNotRead else FileNotRead) name why)
          -- Somebody may hold on to the file only for a moment, so we try again at the next look, and say nothing about it.
          go (number + 1) (Just after { followRead = if cannotOpen (followTold after) then followRead f else followSeen f })

    -- The model of now gets other levels. The file is not read for that, so it does not matter what has become of it, and nobody is told that
    -- it has changed. When it goes wrong the model of now stays, and the window hears that it need not wait.
    otherLevels number f read' now
      -- Somebody has changed his mind in time. The window may have got the other one already, so it is told again.
      | fmap (modelLight . readyFacts) (subjectReady now) == Just (followLight f) = still f >> go number (Just f)
      | otherwise = do
          got <- caught (untilNewer look (prepare look number f (followTold f) (Just now) read'))
          case got of
            Right subject -> go (number + 1) (Just (withOwnWeight f { followSubject = Just subject }))
            Left e | Just Newer <- fromException e -> go (number + 1) (Just f)
                   | otherwise                     -> do
                       complain "other levels" e
                       let after = f { followFailed = Just (followLight f) }
                       still after
                       go (number + 1) (Just after)
      where still f' = tell look (News (followAsk f') (followTold f') (followFailed f') (Just now))

    -- What the land impact would be with the other levels. Nobody has asked for it yet, so it comes after everything else, and a letter ends it.
    -- A new version of the file ends it too: with a heavy model this takes longer than anybody wants to wait for what he has just exported.
    weigh number f read' now light = do
      got <- caught (untilNewerOr look (Just (changed f <$> stampOf (followPath f))) (weightsOf look read' light))
      case got of
        Right weights -> learnt weights
        -- What has ended it comes first. If it weighed again at once, that would go on for ever. A letter need not wait for the file.
        Left e | Just Newer <- fromException e -> isEmptyMVar (lookAsks look) >>= \quiet -> if quiet then seenAgain else listen number (Just f)
               | otherwise                     -> complain "the land impact of other levels" e >> learnt []
      where
        seenAgain = stampOf (followPath f) >>= \stamp -> listen number (Just f { followSeen = stamp })
        learnt weights = do
          let weighed = (light, weights) : followWeighed f
              same    = now { subjectReady = (\r -> r { readyFacts = (readyFacts r) { modelLights = weighed } }) <$> subjectReady now }
          tell look (News (followAsk f) (followTold f) (followFailed f) (Just same))
          go number (Just f { followWeighed = weighed, followSubject = Just same })

    notWeighed f = [ light | toolOthers tools, Just ready <- [subjectReady =<< followSubject f], mayBeLighter (readyFacts ready)
                           , light <- [minBound .. maxBound], isNothing (lookup light (followWeighed f)) ]

    -- For the levels that were just made the numbers are there already.
    withOwnWeight f = case subjectReady =<< followSubject f of
      Just ready | light <- modelLight (readyFacts ready), own <- force (map (fmap fst) (readySolids ready)) ->
        own `seq` f { followWeighed = (light, own) : filter ((/= light) . fst) (followWeighed f) }
      _ -> f

    say f told
      | told == followTold f = pure f
      | otherwise            = f { followTold = told } <$ tell look (News (followAsk f) told (followFailed f) (followSubject f))

    cannotOpen told = case told of
      FileNotRead _ why  -> findingKind why == FileNotOpened
      NewerNotRead _ why -> findingKind why == FileNotOpened
      _                  -> False

ourMistake :: Text -> Finding
ourMistake name = Finding StrangeText MustFix [name] "Something in this viewer went wrong with this file. That is our mistake, not yours."
  ["Try it once more. If it happens again, please send us the file, so that we can put it right."]

-- | Gets everything ready that the window shows of a version of a file. At the end the window is told this about the file.
--
-- A file that somebody has just opened is shown step by step: the bare shapes, then what would be sent with all its numbers,
-- then the other levels. The textures come last, because reading them can take longer than all the rest. A newer version of a
-- file that is already in the pictures takes its place in one go.
--
-- When the model of now is given, only our levels are to be made anew. Its textures stay.
prepare :: Look -> Int -> Followed -> FileNow -> Maybe Subject -> Version -> IO Subject
prepare look number f final now (Version scene' notes' bare') = everything scene' notes'
  where
    name  = nameOf (followPath f)
    again = isJust (followSubject f)
    say told subject = tell look (News (followAsk f) told Nothing (Just subject))
    levels' = toolLevels (lookTools look) (followLight f) (unlessNewer look) bare'
    step subject = do
      unlessNewer look
      unless again (say (ReadingFile name) subject)
      pure subject

    everything scene notes = do
      let shown         = map familyObject (fst (familiesOf (sceneObjects scene)))
          around        = boxRound [ boxWhere (restPlacement scene o) (map partPositions (visibleParts mesh)) | o <- shown, Just mesh <- [sceneMeshes scene V.!? objectMeshId o] ]
          -- Beside a ring the figure would make a dot of the ring.
          figure        = maybe False ((\(Vec3 x y z) -> maximum [x, y, z] >= 0.25) . boxSides) around
          (parts, bare) = sceneParts scene
          textured      = V.any ((>= 0) . materialColourMap) (sceneMaterials scene)
      -- It fails when a part stands a thousand kilometres away, for example. The pictures say so later; the checks are worth more.
      away    <- either (const 10) viewDistance <$> fitPreview (largeView 1700 1000 figure) parts
      sketch  <- step (Subject number away (maybe (Vec3 0 0 0) boxMiddle around) figure parts bare (not textured) Nothing)
      high    <- orStop (levelOf bare' HighBlock)
      -- What the file does not bring we make. If that goes wrong the model stays as it is, and the window says what is missing. But a model that
      -- is there already is better than one without our levels, so then all of this is given up. (With the true look there may be none.)
      plan    <- if isNothing now then fromMaybe bare' <$> attempt "levels" levels' else levels'
      when (isJust now && followLight f /= AsItLooks && all (null . plannedMade) (planAssets plan)) (throwIO (userError "no level could be made"))
      solids  <- catMaybes <$> mapM (\solid -> unlessNewer look >> attempt ("shape " ++ show solid) (solidFor scene plan solid)) (offered scene plan)
      (usual, (impact, _)) <- orStop (maybe (Left "no physics shape can be made") Right (listToMaybe solids))
      let details = detailsOf plan
          levels  = M.fromList high
          sent    = boxRound [ boxWhere (placeOf p) (map previewPositions (M.findWithDefault [] (placementAsset p, HighBlock) levels)) | p <- planPlacements plan ]
          -- On the body it looks along X ("Viewer.Upload.Rig"), so there the width of what is worn lies along Y.
          asSeen (Vec3 x y z) = if any (any previewWorn . snd) high then Vec3 y x z else Vec3 x y z
          facts   = ShownModel
            { modelNumber   = number
            , modelName     = case shown of { [o] | not (T.null (T.strip (objectName o))) -> objectName o; _ -> T.pack (dropExtension (takeFileName (followPath f))) }
            , modelSize     = fromMaybe (Vec3 0 0 0) (listToMaybe (catMaybes [asSeen . boxSides <$> sent, boxSides <$> around]))
            , modelWorn     = any previewWorn parts
            , modelObjects  = length (planPlacements plan)
            , modelFindings = together (notes ++ aboutLevels plan (checkScene scene) ++ refusedFindings plan)
            , modelDetails  = details
            , modelSolids   = map fst solids
            , modelSolid    = usual
            , modelAway     = away
            -- One can always go so near that the largest object shows its high level. Half the usual distance is too far away for
            -- that when a small thing stands beside the figure, or when many things stand far apart.
            , modelReach    = (minimum (away / 2 : [ 0.9 * from | from : _ <- [filter (> 0) (map detailFrom details)] ]), max (2 * away) (1.4 * maximum (0 : map detailFrom details)))
            , modelImpact   = impact
            , modelLeaves   = manyLeaves plan
            , modelLight    = followLight f
            , modelLights   = followWeighed f }
      ready   <- step sketch { subjectParts = leftOut scene plan, subjectReady = Just (Ready facts plan levels solids) }
      whole   <- foldM (lower plan) ready [MediumBlock, LowBlock, LowestBlock]
      dressed <- if not textured then pure whole else do
        materials <- maybe (fromMaybe bare <$> attempt "textures" (readMaterials scene)) (pure . subjectMaterials) now
        let told r = r { readyFacts = facts { modelFindings = together (modelFindings facts ++ notShown scene materials (modelFindings facts)) } }
        pure whole { subjectMaterials = materials, subjectDressed = True, subjectReady = told <$> subjectReady whole }
      unlessNewer look
      dressed <$ say final dressed

    lower plan subject block = do
      more <- orStop (levelOf plan block)
      if null more then pure subject else
        step subject { subjectReady = (\r -> r { readyLevels = M.union (M.fromList more) (readyLevels r) }) <$> subjectReady subject }

-- | A sentence of a function that gives none of what we need becomes the end of this work.
orStop :: Either Text a -> IO a
orStop = either (throwIO . userError . T.unpack) pure

-- | Something that is nice to have.
attempt :: String -> IO a -> IO (Maybe a)
attempt what act = caught act >>= either failed (pure . Just)
  where
    failed e | Just Newer <- fromException e = throwIO Newer
             | otherwise                     = Nothing <$ complain what e

solidFor :: Scene -> Plan -> Solidity -> IO (Solidity, (Impact, [PreviewPart]))
solidFor scene plan solid = do
  let other = withSolid solid scene plan
  parts <- orStop (planParts other PhysicsBlock)
  evaluate (force (solid, (impactOf other, parts)))

-- | The land impact with levels that are as light as this, for each shape that is offered. Nothing at all when we can make no such levels:
-- then a click changes nothing either ('prepare').
weightsOf :: Look -> Version -> Lightness -> IO [(Solidity, Impact)]
weightsOf look (Version scene _ bare) light = do
  plan <- toolLevels (lookTools look) light (unlessNewer look) bare
  if light /= AsItLooks && all (null . plannedMade) (planAssets plan) then pure [] else catMaybes <$> mapM (weight plan) (offered scene plan)
  where weight plan solid = unlessNewer look >> attempt ("the weight with " ++ show solid) (evaluate (force (solid, impactOf (withSolid solid scene plan))))

-- | One level of all assets that have it, each read back once, however many objects use it.
levelOf :: Plan -> Block -> Either Text [((Int, Block), [PreviewPart])]
levelOf plan block = sequence [ (,) (k, block) <$> planParts (Plan [planned] [inItsCube] []) block | (k, planned) <- zip [0 ..] (planAssets plan), brings (plannedAsset planned) block ]
  where inItsCube = Placement "" 0 (Vec3 0 0 0) (Quat 0 0 0 1) (Vec3 1 1 1)

placeOf :: Placement -> Affine
placeOf p = fromTRS (placementPosition p) (placementTurn p) (placementScale p)

-- | Objects that cannot go up. No asset has them, so they are drawn as the file has them: what has to be fixed must not
-- disappear from the picture.
leftOut :: Scene -> Plan -> [PreviewPart]
leftOut scene plan = concat [ objectParts scene o | o <- map familyObject (fst (familiesOf (sceneObjects scene))), S.member (objectName o) refused, S.notMember (objectName o) sent ]
  where
    refused = S.fromList (map fst (planRefused plan))
    sent    = S.fromList (map placementName (planPlacements plan))

-- | Pictures that 'readMaterials' has left out, and about which nobody has said anything yet. Otherwise a creator would look
-- for a mistake in the file when the model stays without its texture here.
notShown :: Scene -> [PreviewMaterial] -> [Finding] -> [Finding]
notShown scene materials told =
  [ withFewerNames (Finding PictureFormat GoodToKnow names (counted (length names) "picture" "pictures" <> " cannot be shown here (too large, too many, or damaged). We show the model without "
      <> (if length names == 1 then "it." else "them."))
      ["Open it in Blender in the Image Editor. If it looks right there, choose Image > Resize (at most 2048 x 2048), then Image > Save As.", exportAgain])
  | not (null names) ]
  where
    said  = S.fromList (concat [ findingWhere f | f <- told, findingKind f == PictureFormat ])
    names = S.toList (S.fromList [ imageName image | (m, shown) <- zip (V.toList (sceneMaterials scene)) materials, isNothing (previewTexture shown)
                                 , Just image <- [sceneImages scene V.!? materialColourMap m], not (BS.null (imageBytes image)), S.notMember (imageName image) said ])

-- | The box around the points of one object where it stands. We ask all of its points: the corners of a turned box lie further
-- out than what is in it, and a ball would be 1.4 times as wide.
boxWhere :: Affine -> [VS.Vector Float] -> Maybe Box
boxWhere place = boxAround . map (eachRow (applyPoint place))

-- | The box around all of them.
boxRound :: [Maybe Box] -> Maybe Box
boxRound boxes = case catMaybes boxes of
  []            -> Nothing
  first : other -> Just (foldl' (\(Box low high) (Box low' high') -> Box (zipVec min low low') (zipVec max high high')) first other)

-- | The worst first. Two of them can know the same trouble, the reader and the plan for example; then the first one says it.
together :: [Finding] -> [Finding]
together = sortOn findingLevel . foldl' add []
  where
    add kept new = if any (covers new) kept then kept else kept ++ [new]
    -- One that names nothing speaks of the whole file. One that is less bad never stands for a worse one.
    covers new old = findingKind new == findingKind old && findingLevel old <= findingLevel new
      && (null (findingWhere old) || S.fromList (findingWhere new) `S.isSubsetOf` S.fromList (findingWhere old))
