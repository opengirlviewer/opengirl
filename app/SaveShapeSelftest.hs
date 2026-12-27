-- | save-shape-selftest (lane-AVATAR, 2026-12-22): Viewer.Avatar.SaveShape against a server in memory. No grid, no
-- GPU. Exit 0 = every check PASS; each NEG is a broken routine that the same checks must reject.
--
-- The server has an inventory, an outfit folder full of links, a store for texts, and it paints the avatar some
-- seconds after it was asked to. Its clock moves only when a save waits or asks for something. After every save
-- 'wrongs' compares the whole inventory with the one before, and holds every sentence the person reads against what
-- the server has. A sentence it does not know is wrong by itself.
--
-- 1. Both jobs without trouble: exactly the wished change, against a text and numbers written by hand.
-- 2. Every request of both jobs, one after the other, goes wrong in every way there is ('Fault'). Then every kind of
--    request goes wrong each time. Then, at the moment of each request, the line is cut for 20 s or for good, or the
--    login ends.
-- 3. Cases with the very words of the end: rights, no shape, two shapes, strangers in the folder, a name that is
--    there already, other viewers that rename, change and wear things meanwhile, a window that shows another shape than
--    the worn one, a server that is deaf or half done.
-- 4. QuickCheck: several troubles at once.
-- 5. NEG: a routine that wears too early, two that wear over a shape somebody put on meanwhile, one that says "saved"
--    without a look, one that copies again, one that goes by the numbers alone.
-- 6. Names. 7. One save at a time, and effects that never come back.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (throwIO)
import Control.Monad (forM, forM_, forever, unless)
import Data.Bits (complement)
import qualified Data.ByteString as B
import Data.ByteString.Builder (stringUtf8, toLazyByteString)
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (isInfixOf, isPrefixOf, nub, nubBy, sort, sortOn, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Timeout (timeout)
import Test.QuickCheck (Args (..), Gen, Testable, choose, counterexample, elements, forAll, ioProperty, isSuccess,
                        listOf, output, quickCheckWithResult, stdArgs, vectorOf)

import LLCommon.UUID (LLUUID (..), nullUUID)
import Viewer.Avatar.SaveShape
import Viewer.Avatar.ShapeTable (ShapeParam (..), shapeParam, shapeParams, toWireByte)
import Viewer.Avatar.Wearable (parseWearable, wearableParams)
import Viewer.Inventory (InventoryItem (..))
import Viewer.VisualParamData (VisualParamDef (..), wireVisualParams)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

data Tally = Tally { tFails :: !(IORef Int), tAll :: !(IORef Int) }

check :: Tally -> String -> Bool -> IO ()
check t name ok = do
  putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
  modifyIORef' (tAll t) (+ 1)
  unless ok (modifyIORef' (tFails t) (+ 1))

-- | PASS when nothing is wrong; else the first things that are.
clean :: Tally -> String -> [String] -> IO ()
clean t name bad = check t (name ++ concatMap ("\n      " ++) (take 6 bad)) (null bad)

law :: Testable p => Tally -> String -> p -> IO ()
law t name p = do
  r <- quickCheckWithResult stdArgs { maxSuccess = 400, chatty = False } p
  check t name (isSuccess r)
  unless (isSuccess r) (putStrLn (output r))

-- ---------------------------------------------------------------------------
-- The inventory before a save
-- ---------------------------------------------------------------------------

u :: Int -> LLUUID
u n = LLUUID (B.pack (replicate 13 0 ++ [ fromIntegral (n `div` d `mod` 256) | d <- [65536, 256, 1] ]))

-- | The folder of the outfit, the one of the body parts, and two more.
cof, bodyParts, clothes, objects :: LLUUID
cof       = u 10
bodyParts = u 11
clothes   = u 12
objects   = u 13

-- | An item with all rights. Its asset has the item's own number plus 200.
thing :: String -> Int -> LLUUID -> Int -> Int -> Int -> InventoryItem
thing name k folder kind invKind flags = InventoryItem
  { iiName = name, iiItemId = u k, iiAssetId = u (k + 200), iiParentId = folder
  , iiType = kind, iiInvType = invKind, iiFlags = flags, iiDesc = "about " ++ name
  , iiCreatorId = u 2, iiOwnerId = u 1, iiGroupId = nullUUID, iiCreatedAt = 1700000000 + k
  , iiPermBase = 0x7FFFFFFF, iiPermOwner = 0x7FFFFFFF, iiPermGroup = 0, iiPermEvery = 0, iiPermNext = 0x00082000
  , iiSaleType = 0, iiSalePrice = 10, iiLastOwnerId = u 2 }

anna, skin, hair, eyes, shirt, hat, bob, letter :: InventoryItem
anna   = thing "Anna" 100 bodyParts 13 18 0
skin   = thing "Skin" 101 bodyParts 13 18 1
hair   = thing "Hair" 102 bodyParts 13 18 2
eyes   = thing "Eyes" 103 bodyParts 13 18 3
shirt  = thing "Shirt" 104 clothes 5 18 4
hat    = thing "Hat" 105 objects 6 6 0
bob    = thing "Bob" 106 bodyParts 13 18 0
letter = thing "Note to self" 107 bodyParts 7 7 0

-- | A link in the outfit folder.
linkTo :: Int -> InventoryItem -> InventoryItem
linkTo k it = it { iiItemId = u k, iiAssetId = iiItemId it, iiParentId = cof, iiType = 24 }

isLink, isShape :: InventoryItem -> Bool
isLink it  = iiType it == 24
isShape it = iiType it == 13 && iiFlags it == 0

-- | The text of a shape: name, Height (33) and Head Size (682) as given, everything else always the same.
shapeText :: String -> String -> String -> B8.ByteString
shapeText name height headSize = B8.pack (unlines
  [ "LLWearable version 22", name, "worn every day | since 2009"
  , "\tpermissions 0", "\t{"
  , "\t\tbase_mask\t7fffffff", "\t\towner_mask\t7fffffff", "\t\tgroup_mask\t00000000"
  , "\t\teveryone_mask\t00000000", "\t\tnext_owner_mask\t00082000"
  , "\t\tcreator_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77", "\t\towner_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77"
  , "\t\tlast_owner_id\t3d1f0a52-7c11-4e0e-9a35-6b1f5a0c2d77", "\t\tgroup_id\t00000000-0000-0000-0000-000000000000"
  , "\t}"
  , "\tsale_info\t0", "\t{", "\t\tsale_type\tnot", "\t\tsale_price\t10", "\t}"
  , "type 0", "parameters 6"
  , "33 " ++ height, "38 -.2", "105 .36", "682 " ++ headSize, "795 .25", "1105 0"
  , "textures 0" ])

annaText, bobText :: B8.ByteString
annaText = shapeText "Anna" ".1" ".5"
bobText  = shapeText "Bob" "1.5" ".9"

-- | What the person moved, and all the numbers of the shape afterwards.
moved, allNumbers :: IM.IntMap Float
moved      = IM.fromList [(33, 0.8), (682, 0.3)]
allNumbers = IM.fromList [(33, 0.8), (38, -0.2), (105, 0.36), (682, 0.3), (795, 0.25), (1105, 0)]

-- | Anna's sliders before, as the window has them: from the server's bytes. Height .1 is byte 142, and that is .0945.
annaSliders :: IM.IntMap Float
annaSliders = IM.fromList [(33, 0.0945), (38, -0.2), (105, 0.36), (682, 0.5), (795, 0.25)]

-- | The same window, but so many sliders more, which stand somewhere else than in Anna's text.
strange :: Int -> IM.IntMap Float
strange n = IM.union annaSliders (IM.fromList (take n [ (spId p, spMax p) | p <- shapeParams, IM.notMember (spId p) allNumbers ]))

-- | The slider bytes the server makes of a text. A number that is not in it counts as 128 here.
bytesOf :: B8.ByteString -> [Word8]
bytesOf text =
  [ fromMaybe 128 (toWireByte <$> shapeParam k <*> lookup k numbers) | k <- sort (map vpId wireVisualParams) ]
  where
    numbers = [ (k, weight w) | [a, w] <- map words afterCount, (k, "") <- reads a ]
    afterCount = drop 1 (dropWhile (not . isPrefixOf "parameters") (lines (B8.unpack text)))
    weight :: String -> Float
    weight ('-' : r) = negate (weight r)
    weight s = case reads ('0' : s) of
      (x, "") : _ -> x
      _           -> 0

-- ---------------------------------------------------------------------------
-- The server
-- ---------------------------------------------------------------------------

data World = World
  { wClock   :: !Double
  , wItems   :: !(Map.Map LLUUID InventoryItem)              -- the whole inventory, the links of the outfit too
  , wTexts   :: !(Map.Map LLUUID B8.ByteString)              -- the assets
  , wVersion :: !Int                                         -- the version of the outfit folder
  , wBaked   :: !Shown                                       -- what everyone sees
  , wHeard   :: !(Maybe Shown)                               -- the last appearance that reached us
  , wLater   :: !(Map.Map (Double, Int) (World -> World))    -- what is still to happen, and when
  , wSerial  :: !Int                                         -- for new ids
  , wFewest  :: !Int                                         -- the fewest shapes the outfit ever linked
  , wQuirk   :: !Quirk
  , wDown    :: !(Maybe (Double, Double))                    -- from when to when the line is cut
  , wLogout  :: !(Maybe Double)                              -- when the login ends
  , wCalls   :: ![(Double, Call)]                            -- every request, newest first
  , wTrouble :: !Bool                                        -- something went wrong with one of them
  , wSteps   :: ![SaveStep]                                  -- newest first
  , wGiven   :: !(Map.Map LLUUID LLUUID)                     -- item -> the upload it was asked to take
  , wKept    :: ![(FilePath, B8.ByteString)]                 -- the files on the person's computer, newest first
  , wFolder  :: !(Maybe [InventoryItem])                     -- the last read of a folder, if it worked
  , wOutfit  :: !(Maybe [InventoryItem])                     -- the shapes in the last read of the outfit, if it worked
  , wPuzzles :: ![String]                                    -- requests that must not be
  }

data Quirk
  = Normal
  | Deaf         -- its appearance messages never reach us
  | NoBake       -- it never paints
  | LostBake     -- the first time it should paint, nothing comes of it
  | HalfWear     -- it links a new shape and does not get rid of the old link
  | SecondWear   -- it gets rid of the old link only when it is asked to put the new shape on once more
  | AsciiNames   -- it writes "?" for every letter that is not plain
  deriving (Eq, Show)

data Call = ReadOutfit | ReadFolder | ReadText | KeepOld | Upload | CopyItem | SetAsset | Wear | BakeAgain
  deriving (Eq, Show, Enum, Bounded)

home :: World
home = World
  { wClock = 100
  , wItems = Map.fromList [ (iiItemId it, it) | it <- outfit ++ [bob, letter] ++ zipWith linkTo [200 ..] outfit ]
  , wTexts = Map.fromList [(iiAssetId anna, annaText), (iiAssetId bob, bobText)]
  , wVersion = 40, wBaked = old, wHeard = Just old, wLater = Map.empty, wSerial = 0, wFewest = 1
  , wQuirk = Normal, wDown = Nothing, wLogout = Nothing, wCalls = [], wTrouble = False, wSteps = []
  , wGiven = Map.empty, wKept = [], wFolder = Nothing, wOutfit = Nothing, wPuzzles = [] }
  where
    outfit = [anna, skin, hair, eyes, shirt, hat]
    old = Shown { shVersion = 40, shBytes = bytesOf annaText }

-- | Time goes by, and what was still to happen by then happens, each thing at its own time.
passing :: Double -> World -> World
passing secs w0 = go w0
  where
    end = wClock w0 + secs
    go w = case Map.minViewWithKey (wLater w) of
      Just (((at, _), act), rest) | at <= end -> go (act w { wLater = rest, wClock = max at (wClock w) })
      _ -> w { wClock = end }

-- | Something that will happen so many seconds from now.
after :: Double -> (World -> World) -> World -> World
after secs act w = w { wLater = Map.insert (wClock w + secs, wSerial w) act (wLater w), wSerial = wSerial w + 1 }

isDown, loggedOut :: World -> Bool
isDown w    = maybe False (\(from, to) -> wClock w >= from && wClock w < to) (wDown w)
loggedOut w = maybe False (wClock w >=) (wLogout w)

with :: [InventoryItem] -> World -> World
with items w = w { wItems = foldr (\it -> Map.insert (iiItemId it) it) (wItems w) items }

without :: [LLUUID] -> World -> World
without ids w = w { wItems = foldr Map.delete (wItems w) ids }

-- | The outfit's links to shapes, oldest first.
shapeLinks :: World -> [InventoryItem]
shapeLinks w = [ it | it <- Map.elems (wItems w), iiParentId it == cof, isShapeLink w it ]

isShapeLink :: World -> InventoryItem -> Bool
isShapeLink w it = isLink it && maybe False isShape (Map.lookup (iiAssetId it) (wItems w))

outfitNow :: World -> Outfit
outfitNow w = Outfit
  { ofFolder = cof
  , ofItems = links ++ [ it | l <- links, Just it <- [Map.lookup (iiAssetId l) (wItems w)] ]
  , ofVersion = Just (wVersion w) }
  where links = folderNow cof w

folderNow :: LLUUID -> World -> [InventoryItem]
folderNow folder w = [ it | it <- Map.elems (wItems w), iiParentId it == folder ]

-- | The id the server gives an asset. Any rule both sides know will do here; the real one belongs to the upload.
assetOf :: LLUUID -> LLUUID
assetOf upload = LLUUID (B.map complement (uuidBytes upload))

svCopy :: LLUUID -> String -> World -> World
svCopy k name w = case Map.lookup k (wItems w) of
  Just it -> with [it { iiItemId = u (1000 + wSerial w), iiName = written }] w { wSerial = wSerial w + 1 }
  Nothing -> w
  where written = if wQuirk w == AsciiNames then map (\c -> if c > '~' then '?' else c) name else name

-- | Only a text that is really stored can go into an item.
svSetAsset :: LLUUID -> LLUUID -> World -> World
svSetAsset k asset w
  | Map.member asset (wTexts w) = w { wItems = Map.adjust (\it -> it { iiAssetId = asset }) k (wItems w) }
  | otherwise = w

addLink :: InventoryItem -> World -> World
addLink it w = with [linkTo (1000 + wSerial w) it] w { wSerial = wSerial w + 1, wVersion = wVersion w + 1 }

dropLinks :: [InventoryItem] -> World -> World
dropLinks old w = left { wVersion = wVersion w + length old, wFewest = min (wFewest w) (length (shapeLinks left)) }
  where left = without (map iiItemId old) w

-- | What 'Viewer.InventoryHandler.bodyPartWear' does: the new link first, then the old ones go, then the bake. A shape
-- that is linked already gets no second link, but the others beside it go.
svWear :: LLUUID -> World -> World
svWear k w = case Map.lookup k (wItems w) of
  Just it | k `notElem` map iiAssetId old ->
    svBake ((if wQuirk w `elem` [HalfWear, SecondWear] then id else dropLinks old) (addLink it w))
  Just _ | not (null others), wQuirk w /= HalfWear -> svBake (dropLinks others w)
  _ -> w
  where
    old    = shapeLinks w
    others = filter ((/= k) . iiAssetId) old

-- | The worn shape is linked anew, so that the version goes up.
svRelink :: LLUUID -> World -> World
svRelink k w = case (Map.lookup k (wItems w), filter ((== k) . iiAssetId) (shapeLinks w)) of
  (Just it, old@(_ : _)) -> svBake (dropLinks old (addLink it w))
  _                      -> w

-- | The server paints what the newest shape link says, and we hear of it a second later.
svBake :: World -> World
svBake w = case reverse (shapeLinks w) of
  _ | wQuirk w == LostBake -> w { wQuirk = Normal }
  l : _ | wQuirk w /= NoBake
        , Just it <- Map.lookup (iiAssetId l) (wItems w), Just text <- Map.lookup (iiAssetId it) (wTexts w) ->
          let new = Shown { shVersion = wVersion w, shBytes = bytesOf text }
          in after 5 (hear new) (after 4 (\v -> v { wBaked = new }) w)
  _ -> w
  where hear new v = if wQuirk v == Deaf || isDown v then v else v { wHeard = Just new }

-- ---------------------------------------------------------------------------
-- Requests, and what goes wrong with them
-- ---------------------------------------------------------------------------

data Fault
  = Fails                -- it is refused, and we hear that
  | AnswerLost           -- it is done, and we hear nothing for 30 s
  | RequestLost          -- it is not done, and the answer is good; a lost datagram looks like that
  | Throws               -- it is done, and an exception comes instead of the answer
  | AnswerLate !Double   -- it is done, and the answer takes so many seconds
  | DoneLate !Double     -- we hear a refusal, and so many seconds later it is done all the same
  | Hangs                -- nothing is done, and nothing ever comes back
  deriving (Eq, Show)

-- | All but 'Hangs', which costs real time.
faults :: [Fault]
faults = [Fails, AnswerLost, RequestLost, Throws, AnswerLate 20, AnswerLate 100, DoneLate 5, DoneLate 600]

-- | The server as a save sees it. The first argument says what goes wrong with the n-th request.
effectsOn :: (Int -> Call -> Maybe Fault) -> IORef World -> SaveEffects
effectsOn plan ref = SaveEffects
  { fxReadOutfit = reading ReadOutfit (Right . outfitNow) (\o w -> w { wOutfit = shapesIn <$> o })
  , fxReadFolder = \folder -> reading ReadFolder (Right . folderNow folder) (\rows w -> w { wFolder = rows })
  , fxReadText   = \asset -> reading ReadText (maybe (Left "HTTP 404") Right . Map.lookup asset . wTexts) (\_ w -> w)
    -- No request to the server, but it can go wrong like one. It reads the file back before it says that it is there.
  , fxKeepOld    = \_ text -> do
      n <- length . wKept <$> readIORef ref
      let file = keptFile n
      said <- writing KeepOld (\w -> w { wKept = (file, text) : wKept w }) file
      there <- elem file . map fst . wKept <$> readIORef ref
      pure (if there then said else Left "there is no such file")
  , fxNewId      = atomicModifyIORef' ref (\w -> (w { wSerial = wSerial w + 1 }, u (5000 + wSerial w)))
  , fxUpload     = \upload text ->
      writing Upload (\w -> w { wTexts = Map.insert (assetOf upload) text (wTexts w) }) (assetOf upload)
  , fxCopyItem   = \it name -> writing CopyItem (svCopy (iiItemId it) name) ()
  , fxSetAsset   = \k upload -> do
      modifyIORef' ref (\w -> w { wGiven = Map.insert k upload (wGiven w) })
      writing SetAsset (svSetAsset k (assetOf upload)) ()
  , fxWear       = \it -> do
      modifyIORef' ref $ \w -> w
        { wPuzzles = [ "worn before its numbers were seen in it" | not (numbersSeen (iiItemId it) w) ] ++ wPuzzles w }
      writing Wear (svWear (iiItemId it)) ()
  , fxBakeAgain  = \it -> writing BakeAgain (svRelink (iiItemId it)) ()
  , fxShown      = wHeard <$> readIORef ref
  , fxSameLogin  = not . loggedOut <$> readIORef ref
  , fxSleep      = modifyIORef' ref . passing
  , fxStep       = \s -> modifyIORef' ref (\w -> w { wSteps = s : wSteps w })
  , fxLog        = \_ -> pure ()
  }
  where
    shapesIn o = nubBy (\a b -> iiItemId a == iiItemId b) (filter isShape (ofItems o))
    numbersSeen k w = maybe False (any (\it -> iiItemId it == k && iiAssetId it /= iiAssetId anna)) (wFolder w)
    timePasses secs = modifyIORef' ref (passing secs)

    begin :: Call -> IO (Maybe Fault, World)
    begin call = do
      w <- readIORef ref
      let fault = if isDown w then Just Fails else plan (length (wCalls w)) call
      writeIORef ref w
        { wCalls   = (wClock w, call) : wCalls w
        , wTrouble = wTrouble w || isJust fault
        , wPuzzles = [ "a request in another login" | loggedOut w ] ++ wPuzzles w }
      pure (fault, w)

    -- What a read shows is the state at the moment it was asked for.
    reading :: Call -> (World -> Either String a) -> (Maybe a -> World -> World) -> IO (Either String a)
    reading call look remember = do
      (fault, w) <- begin call
      let answer = look w
          good secs = do
            modifyIORef' ref (remember (either (const Nothing) Just answer) . passing secs)
            pure answer
          bad secs = modifyIORef' ref (remember Nothing . passing secs)
      case fault of
        Nothing             -> good 0.3
        Just (AnswerLate d) -> good d
        Just AnswerLost     -> bad 30 >> pure (Left "timed out")
        Just Throws         -> bad 0.3 >> throwIO (userError "the line broke")
        Just Hangs          -> bad 0.3 >> forever (threadDelay 1000000)
        Just _              -> bad 0.3 >> pure (Left "HTTP 503")

    writing :: Call -> (World -> World) -> a -> IO (Either String a)
    writing call change answer = do
      (fault, _) <- begin call
      let done = modifyIORef' ref change
      case fault of
        Nothing             -> done >> timePasses 0.3 >> pure (Right answer)
        Just Fails          -> timePasses 0.3 >> pure (Left "Second Life refused")
        Just AnswerLost     -> done >> timePasses 30 >> pure (Left "Second Life did not answer")
        Just RequestLost    -> timePasses 0.3 >> pure (Right answer)
        Just Throws         -> done >> timePasses 0.3 >> throwIO (userError "the line broke")
        Just (AnswerLate d) -> done >> timePasses d >> pure (Right answer)
        Just (DoneLate d)   -> modifyIORef' ref (after d change) >> timePasses 1 >> pure (Left "Second Life refused")
        Just Hangs          -> forever (threadDelay 1000000)

-- ---------------------------------------------------------------------------
-- Stories
-- ---------------------------------------------------------------------------

data Story = Story
  { stJob    :: SaveJob
  , stMadeOn :: IM.IntMap Float                             -- the saved numbers of the window
  , stText   :: B8.ByteString                               -- what the shape has to say afterwards, by hand
  , stWorld  :: World
  , stPlan   :: Int -> Call -> Maybe Fault
  , stOthers :: [(Double, World -> World)]                  -- what other viewers do, seconds after the start
  , stBend   :: IORef World -> SaveEffects -> SaveEffects   -- what a broken routine does differently
  , stScale  :: Double                                      -- see 'saveShapeScaled'
  }

data Run = Run
  { rStory  :: Story
  , rBefore :: World      -- the start, with what other viewers do in the meantime already done
  , rEnd    :: World      -- the end of the save
  , rLater  :: World      -- when everything late has happened too
  , rSaid   :: SaveEnd
  }

asNew, inWorn :: SaveJob
asNew  = SaveJob { jobKind = SaveAsNew "Anna, tall", jobShape = Just (iiItemId anna), jobNumbers = moved }
inWorn = SaveJob { jobKind = SaveInWorn, jobShape = Just (iiItemId anna), jobNumbers = moved }

jobName :: SaveJob -> String
jobName job = case jobKind job of
  SaveAsNew _ -> "new shape"
  SaveInWorn  -> "worn shape"

-- | A story without trouble.
calm :: SaveJob -> Story
calm job = Story
  { stJob = job, stMadeOn = annaSliders
  , stText = case jobKind job of
      SaveAsNew _ -> shapeText "Anna, tall" ".8" ".3"
      SaveInWorn  -> shapeText "Anna" ".8" ".3"
  , stWorld = home, stPlan = \_ _ -> Nothing, stOthers = [], stBend = \_ fx -> fx, stScale = 1 }

play :: Story -> IO Run
play st = do
  ref <- newIORef (foldr (\(at, act) -> after at act) (stWorld st) (stOthers st))
  said <- saveShapeScaled (stScale st) (stBend st ref (effectsOn (stPlan st) ref)) (stMadeOn st) (stJob st)
  end <- readIORef ref
  pure Run { rStory = st, rBefore = foldl (\w (_, act) -> act w) (stWorld st) (stOthers st)
           , rEnd = end, rLater = passing 1000000 end, rSaid = said }

-- ---------------------------------------------------------------------------
-- What may not be
-- ---------------------------------------------------------------------------

-- | The items that were not there before and that no other viewer brought, links aside.
arrivals :: Run -> World -> [InventoryItem]
arrivals r w = [ it | it <- Map.elems (wItems w), not (isLink it), Map.notMember (iiItemId it) (wItems (rBefore r)) ]

-- | Where the numbers belong.
targets :: Run -> World -> [InventoryItem]
targets r w = case jobKind (stJob (rStory r)) of
  SaveAsNew _ -> arrivals r w
  SaveInWorn  -> [ it | Just it <- [Map.lookup (iiItemId anna) (wItems w)] ]

-- | Is this item's text the one the job is for?
holds :: Run -> InventoryItem -> Bool
holds r it = Map.lookup (iiAssetId it) (wTexts (rLater r)) == Just (stText (rStory r))

-- | The worn shape as other viewers leave it.
original :: Run -> InventoryItem
original r = fromMaybe anna (Map.lookup (iiItemId anna) (wItems (rBefore r)))

inventory :: World -> [String]
inventory = map show . Map.elems . wItems

-- | Everything that is wrong after a save. Nothing may be.
wrongs :: Run -> [String]
wrongs r = concat
  [ wPuzzles end
  , judge (claims r) (endText said)
  , [ "gone or changed: " ++ iiName it | it <- Map.elems (wItems before), not (isShapeLink before it), not (kept it) ]
  , [ show (length new) ++ " new shapes" | length new > most ]
  , [ "a new item that is no copy: " ++ show it | it <- new, not (copied it) ]
  , [ "the outfit was without a shape" | wFewest later < 1 ]
  , [ "a shape in the outfit that does not belong there" | any ((`notElem` known) . iiAssetId) (shapeLinks later) ]
  , [ "a shape that somebody put on meanwhile is off again"
    | any (`notElem` worn later) (filter (`notElem` worn start) (worn before)) ]
  , case endShape said of
      Nothing -> [ "saved, and the window does not hear it" | isSaved ]
      Just s  -> [ "not saved, and the window hears it is" | not isSaved ]
                 ++ [ "the window hears of a shape without the numbers"
                    | not (maybe False (holds r) (Map.lookup (ssItem s) (wItems end))) ]
  , [ "it says Not saved, and the numbers arrive later" | endResult said == NotSaved, any (holds r) (targets r later) ]
  , [ "the worn shape was written, and its old text is in no file"
    | most == 0, SetAsset `elem` map snd (wCalls end)
    , Map.lookup (iiAssetId anna) (wTexts end) `notElem` map (Just . snd) (wKept end) ]
  , [ "it took " ++ show spent ++ " s" | spent > 1500 ]
  , [ show (length (wCalls end)) ++ " requests" | length (wCalls end) > 100 ]
  ]
  where
    said   = rSaid r
    before = rBefore r
    end    = rEnd r
    later  = rLater r
    new    = arrivals r later
    start  = stWorld (rStory r)
    worn   = map iiAssetId . shapeLinks
    spent  = wClock end - wClock start
    -- The changes were made on Anna. Numbers in a new shape that is not worn don't end them, numbers in Anna do.
    isSaved = endResult said `elem` ([SavedAndShown, SavedNotShown] ++ [ SavedNotWorn | most == 0 ])
    known  = iiItemId anna : map iiAssetId (shapeLinks before) ++ map iiItemId new
    most   = case jobKind (stJob (rStory r)) of
      SaveAsNew _ -> 1
      SaveInWorn  -> 0
    -- An old item is as it was. Only the worn shape may have the new text, when that is the job.
    kept it = case Map.lookup (iiItemId it) (wItems later) of
      Nothing  -> False
      Just now -> show now == show it
                  || (most == 0 && iiItemId it == iiItemId anna && holds r now
                      && show now { iiAssetId = iiAssetId it } == show it)
    -- A new item is the worn shape under another name, with the old text or the new one. (Somebody may have moved it.)
    copied it = show it { iiItemId = iiItemId old, iiName = iiName old, iiAssetId = iiAssetId old, iiParentId = iiParentId old }
                  == show old
                && (iiAssetId it == iiAssetId old || holds r it)
      where old = original r

-- | What is wrong with a text: sentences that are not true, and sentences nobody checks.
judge :: [(String, Bool)] -> String -> [String]
judge _ "" = []
judge known text =
  case [ (said, true, rest) | (said, true) <- sortOn (negate . length . fst) known, Just rest <- [stripPrefix said text] ] of
    (said, true, rest) : _ -> [ "not true: " ++ said | not true ] ++ judge known (dropWhile (== ' ') rest)
    []                     -> [ "nobody checks: " ++ text ]

-- | Every sentence a save may end with, and whether it is true on the server. What is said about a moment ("so far",
-- "still") is held against the state in the last read that worked: a save can't know better.
claims :: Run -> [(String, Bool)]
claims r = concat
  [ [ ("Not saved: " ++ why ++ ".", fact && unsaved) | (why, fact) <- reasons r ]
  , [ ("Nothing was changed.", none [CopyItem, SetAsset, Wear, BakeAgain] && inventory (rLater r) == inventory (rBefore r))
    , ("What you wear was not changed.", none [Wear, BakeAgain])
    , ("Everyone sees it now.", isNew (wBaked end) && shBytes (wBaked end) == wanted)
    , ("The server has not shown it yet.", gone || not (maybe False (\s -> isNew s && shBytes s == wanted) (wHeard end)))
    , ("It has either the old or the new numbers.", all (\it -> plain it || holds r it) (targets r end))
    , ("We couldn't check if you are wearing it.", gone || isNothing (wOutfit end))
    , ("You put on another shape in the meantime, and that one stays on.",
        Wear `notElem` takeWhile (/= ReadOutfit) calls
          && maybe False (any (\it -> not (isTarget it) && iiItemId it `notElem` map iiAssetId (shapeLinks start))) (wOutfit end))
    , ("Saved.", jobKind job == SaveInWorn && any (holds r) (targets r end))
    ]
  , [ (inFile file, Just text == Map.lookup (iiAssetId anna) (wTexts end)) | (file, text) <- wKept end ]
  , concat
    [ [ ("Saved as " ++ q x ++ ".", x `elem` savedAs && maybe False (any isTarget) (wOutfit end))
      , ("Your outfit still lists " ++ q x ++ " too.", maybe False (elem x) wearing && x `notElem` savedAs)
      , ("The new shape " ++ q x ++ " is in your inventory, but we couldn't put it on.", x `elem` savedAs && unworn)
      , ("The new shape " ++ q x ++ " is in your inventory.", x `elem` savedAs)
      , ("Saved in " ++ q x ++ ", but you are not wearing it any more.",
          any (\it -> iiName it == x && holds r it) (targets r end) && unworn && none [BakeAgain])
      , (unproven x ++ "it still had its old numbers, but the new numbers may still arrive.",
          jobKind job == SaveInWorn && SetAsset `elem` calls && any (\it -> iiName it == x && plain it) seen)
      , ("You are still wearing " ++ q x ++ ".", wearing == Just [x])
      , (couldNot x ++ "because Second Life stopped answering.", gone || isNothing (wFolder end))
      , (couldNot x ++ "because it is no longer in its folder.", isJust (wFolder end) && null seen)
      , ("Not saved: more than one new shape named " ++ q x ++ " came up, so we stopped.", length (twins x) > 1 && unsaved)
      , ("They are only copies of " ++ q x ++ ".", x `elem` oldNames && all plain (concatMap twins names))
      ]
    | x <- names ]
  , concat
    [ [ ("You are still wearing " ++ q x ++ " and " ++ q y ++ ".", wearing == Just [x, y])
      , ("If " ++ q x ++ " still turns up, it is only a copy of " ++ q y ++ ".",
          Just x == typed && y `elem` oldNames && none [SetAsset] && all plain (arrivals r (rLater r)))
      , (unproven x ++ "it was only a copy of " ++ q y ++ ", but the new numbers may still arrive.",
          y `elem` oldNames && SetAsset `elem` calls && any (\it -> iiName it == x && plain it) seen)
      , (q x ++ " is in your inventory, but so far it is only a copy of " ++ q y ++ ".",
          y `elem` oldNames && none [SetAsset] && any (\it -> iiName it == x && plain it) seen)
      ]
    | x <- names, y <- names ]
  ]
  where
    job   = stJob (rStory r)
    start = stWorld (rStory r)
    end   = rEnd r
    gone  = loggedOut end
    calls = map snd (wCalls end)
    none kinds = not (any (`elem` calls) kinds)
    typed = case jobKind job of
      SaveAsNew name -> Just name
      SaveInWorn     -> Nothing
    oldNames = [iiName anna, iiName (original r)]
    names = nub (maybe id (:) typed (oldNames ++ map iiName (filter isShape (concatMap (Map.elems . wItems) [rBefore r, end]))))
    wanted  = bytesOf (stText (rStory r))
    isNew s = shVersion s > shVersion (wBaked start)
    plain it = iiAssetId it == iiAssetId (original r)
    isTarget it = iiItemId it `elem` map iiItemId (targets r end)
    seen    = filter isTarget (fromMaybe [] (wFolder end))
    unsaved = not (any (holds r) seen)
    savedAs = [ iiName it | it <- arrivals r end, holds r it ]
    wearing = map iiName <$> wOutfit end
    unworn  = maybe False (not . any isTarget) (wOutfit end)
    twins x = [ it | it <- fromMaybe [] (wFolder end), isShape it, iiName it == x, Map.notMember (iiItemId it) (wItems start) ]
    couldNot x = "We couldn't check if " ++ q x ++ " was saved, "
    unproven x = "We couldn't confirm that " ++ q x ++ " was saved: the last time we looked, "

-- | Where the old numbers are.
inFile :: FilePath -> String
inFile file = "The numbers it had before are in this file: " ++ file

keptFile :: Int -> FilePath
keptFile n = "C:\\kept\\" ++ show n ++ ".txt"

q :: String -> String
q s = "\"" ++ s ++ "\""

-- | Why something is not saved, and whether that is so.
reasons :: Run -> [(String, Bool)]
reasons r =
  [ ("the new shape needs a name", case jobKind job of { SaveAsNew name -> all (`elem` " |\t") name; SaveInWorn -> False })
  , ("we couldn't find the shape you are wearing", null worn)
  , ("you are wearing another shape now", maybe False (`notElem` worn) (jobShape job))
  , ("your outfit lists more than one shape. Wear the one you want to keep, then save again", length (nub worn) > 1)
  , ("this shape can't be changed", iiPermOwner shape == 0x7FFFBFFF)
  , ("this shape can't be copied", iiPermOwner shape == 0x7FFF7FFF)
  , ("we couldn't read \"Anna\"", troubled || Map.lookup (iiAssetId shape) (wTexts start) /= Just annaText)
  , ("these numbers don't fit into a shape", any isNaN (IM.elems (jobNumbers job)))
  , ("these sliders still belong to the shape you wore before. Wait until you see the new one on yourself, then save again"
    , IM.size (IM.difference (stMadeOn (rStory r)) annaSliders) >= 10)
  , ("OpenGirl couldn't write the old numbers into a file on this computer", troubled)
  , ("OpenGirl made no id for this save", Upload `notElem` map snd (wCalls end))
  , ("\"Anna\" is not the same as a moment ago", iiAssetId (original r) /= iiAssetId shape)
  , ("you were logged out", loggedOut end)
  , ("something went wrong inside OpenGirl", troubled)
  , ("Second Life did not answer", troubled)
  , ("Second Life refused", troubled)
  , ("Second Life stopped answering", loggedOut end || isNothing (wFolder end))
  , ("the new shape did not arrive in your inventory", maybe False (all known) (wFolder end))
  ]
  where
    job   = stJob (rStory r)
    start = stWorld (rStory r)
    end   = rEnd r
    worn  = map iiAssetId (shapeLinks start)
    shape = fromMaybe anna (Map.lookup (iiItemId anna) (wItems start))
    troubled = wTrouble end || loggedOut end
    known it = Map.member (iiItemId it) (wItems (rBefore r))

-- ---------------------------------------------------------------------------
-- 1. Without trouble
-- ---------------------------------------------------------------------------

calmCases :: Tally -> IO ()
calmCases t = do
  new <- play (calm asNew)
  let end   = rEnd new
      fresh = arrivals new end
      told  = endShape (rSaid new)
  clean t "new shape: nothing else in the inventory changed, and every sentence is true" (wrongs new)
  check t "new shape: Saved as \"Anna, tall\". Everyone sees it now."
    (endResult (rSaid new) == SavedAndShown && endText (rSaid new) == "Saved as \"Anna, tall\". Everyone sees it now.")
  check t "new shape: one item more, beside the old one, and it is worn in its place"
    (map iiName fresh == ["Anna, tall"] && map iiParentId fresh == [bodyParts]
     && map iiAssetId (shapeLinks end) == map iiItemId fresh)
  check t "new shape: its text is the old text with another name and two other numbers"
    (map (\it -> Map.lookup (iiAssetId it) (wTexts end)) fresh == [Just (shapeText "Anna, tall" ".8" ".3")])
  check t "new shape: the window hears which item it is and all its numbers"
    (fmap ssItem told == listToMaybe (map iiItemId fresh) && fmap ssName told == Just "Anna, tall"
     && fmap ssNumbers told == Just allNumbers)
  check t "new shape: the steps come in order" (reverse (wSteps end) == stepsOf (jobKind asNew))

  old <- play (calm inWorn)
  let now  = Map.lookup (iiItemId anna) (wItems (rEnd old))
      told' = endShape (rSaid old)
  clean t "worn shape: nothing else in the inventory changed, and every sentence is true" (wrongs old)
  check t "worn shape: Saved. Everyone sees it now."
    (endResult (rSaid old) == SavedAndShown && endText (rSaid old) == "Saved. Everyone sees it now. " ++ inFile (keptFile 0))
  check t "worn shape: its old text is in a file before anything is sent"
    (wKept (rEnd old) == [(keptFile 0, annaText)]
     && take 1 (filter (`elem` [KeepOld, Upload]) (map snd (reverse (wCalls (rEnd old))))) == [KeepOld])
  check t "worn shape: its text is the old text with two other numbers"
    ((now >>= \it -> Map.lookup (iiAssetId it) (wTexts (rEnd old))) == Just (shapeText "Anna" ".8" ".3"))
  check t "worn shape: it is still the one that is worn, once"
    (map iiAssetId (shapeLinks (rEnd old)) == [iiItemId anna])
  check t "worn shape: the window hears of the same item with all its numbers"
    (fmap ssItem told' == Just (iiItemId anna) && fmap ssName told' == Just "Anna" && fmap ssNumbers told' == Just allNumbers)
  check t "worn shape: the steps come in order" (reverse (wSteps (rEnd old)) == stepsOf (jobKind inWorn))
  check t "every step has words of its own"
    (length (nub (map stepText [minBound .. maxBound])) == length [minBound .. maxBound :: SaveStep])

-- ---------------------------------------------------------------------------
-- 2. Trouble everywhere
-- ---------------------------------------------------------------------------

-- | Play the stories; everything that is wrong, with the name of its story and the words of its end. The ends are
-- collected as well.
playAll :: IORef [(String, SaveResult)] -> [(String, Story)] -> IO [String]
playAll ends stories = concat <$> forM stories (\(name, st) -> do
  r <- play st
  modifyIORef' ends ((jobName (stJob st), endResult (rSaid r)) :)
  pure [ name ++ ": " ++ bad ++ "  (" ++ endText (rSaid r) ++ ")" | bad <- wrongs r ])

-- | This fault at the n-th request, and nowhere else.
onlyAt :: Int -> Fault -> Int -> Call -> Maybe Fault
onlyAt n fault k _ = if k == n then Just fault else Nothing

troubleCases :: Tally -> IO ()
troubleCases t = do
  ends <- newIORef []
  forM_ [asNew, inWorn] $ \job -> do
    quiet <- play (calm job)
    let requests = reverse (wCalls (rEnd quiet))
        who      = jobName job ++ ": "
        each     = " at the moment of each of the " ++ show (length requests) ++ " requests"
        starting = [ (show call ++ " at " ++ show at, at) | (at, call) <- requests ]
    forM_ faults $ \fault -> do
      bad <- playAll ends [ ("request " ++ show n ++ ", " ++ show call, (calm job) { stPlan = onlyAt n fault })
                          | (n, (_, call)) <- zip [0 ..] requests ]
      clean t (who ++ show fault ++ " for each of the " ++ show (length requests) ++ " requests in turn") bad
    forM_ faults $ \fault -> do
      bad <- playAll ends [ ("every " ++ show kind, (calm job) { stPlan = \_ call -> if call == kind then Just fault else Nothing })
                          | kind <- [minBound .. maxBound] ]
      clean t (who ++ show fault ++ " for every request of one kind") bad
    cut <- playAll ends [ (name, (calm job) { stWorld = home { wDown = Just (at, at + 20) } }) | (name, at) <- starting ]
    clean t (who ++ "the line is cut for 20 s" ++ each) cut
    dead <- playAll ends [ (name, (calm job) { stWorld = home { wDown = Just (at, 1e9) } }) | (name, at) <- starting ]
    clean t (who ++ "the line is cut for good" ++ each) dead
    out <- playAll ends [ (name, (calm job) { stWorld = home { wLogout = Just at } }) | (name, at) <- starting ]
    clean t (who ++ "the login ends" ++ each) out

    -- One read that goes wrong costs time and nothing else.
    slow <- forM [ (n, fault) | (n, (_, call)) <- zip [0 ..] requests, call `elem` [ReadOutfit, ReadFolder, ReadText]
                              , fault <- [Fails, AnswerLost, Throws, AnswerLate 20] ] $ \(n, fault) -> do
      r <- play (calm job) { stPlan = onlyAt n fault }
      pure [ "request " ++ show n ++ ", " ++ show fault ++ ": " ++ endText (rSaid r) | endResult (rSaid r) /= SavedAndShown ]
    clean t (who ++ "one read that goes wrong never stops the save") (concat slow)
  seen <- readIORef ends
  let every who = all (\end -> (jobName who, end) `elem` seen)
  -- One trouble is not enough any more for a new shape that nobody sees: we ask a second time.
  check t "new shape: these troubles brought up every kind of end that is left"
    (every asNew [SavedAndShown, SavedNotWorn, NotSaved, NotSure])
  check t "new shape: not one of these troubles keeps the others from seeing it"
    ((jobName asNew, SavedNotShown) `notElem` seen)
  check t "worn shape: these troubles brought up every kind of end that is left"
    (every inWorn [SavedAndShown, SavedNotShown, NotSaved, NotSure])

-- ---------------------------------------------------------------------------
-- 3. Cases, with the very words
-- ---------------------------------------------------------------------------

-- | A story, and the end a person has to read.
tells :: Tally -> String -> Story -> SaveResult -> String -> IO ()
tells t name st result text = do
  r <- play st
  clean t name $ concat
    [ wrongs r
    , [ "it ended as " ++ show (endResult (rSaid r)) | endResult (rSaid r) /= result ]
    , [ "it said: " ++ endText (rSaid r) | endText (rSaid r) /= text ] ]

-- | What another viewer does in the middle of the first request of this kind. The run without trouble gives the time.
meanwhile :: Run -> Call -> (World -> World) -> [(Double, World -> World)]
meanwhile r call act = take 1 [ (at - wClock home + 0.1, act) | (at, c) <- reverse (wCalls (rEnd r)), c == call ]

-- | Another viewer puts on Bob instead of Anna.
toBob :: World -> World
toBob w = with [linkTo 250 bob] ((without [u 200] w) { wVersion = wVersion w + 2 })

-- | The same, and whatever shape is on comes off, the new one too.
bobInstead :: World -> World
bobInstead w = with [linkTo 250 bob] ((without (map iiItemId (shapeLinks w)) w) { wVersion = wVersion w + 2 })

rename :: String -> String -> World -> World
rename from to w = w { wItems = Map.map (\it -> if iiName it == from && not (isLink it) then it { iiName = to } else it) (wItems w) }

storyCases :: Tally -> IO ()
storyCases t = do
  new <- play (calm asNew)
  old <- play (calm inWorn)
  let new' = calm asNew
      old' = calm inWorn
      on act st = st { stWorld = act (stWorld st) }
      always kind fault _ call = if call == kind then Just fault else Nothing
      savedNew = "Saved as \"Anna, tall\". Everyone sees it now."
      savedOld = "Saved. Everyone sees it now." ++ nowInFile
      nowInFile = ' ' : inFile (keptFile 0)
      cant why = "Not saved: " ++ why ++ ". Nothing was changed."

  let fixed  = with [anna { iiPermOwner = 0x7FFFBFFF }]    -- all rights but "modify", 0x4000
      single = with [anna { iiPermOwner = 0x7FFF7FFF }]    -- all rights but "copy", 0x8000
  tells t "no right to change: no new shape" (on fixed new') NotSaved (cant "this shape can't be changed")
  tells t "no right to change: no save in the worn shape" (on fixed old') NotSaved (cant "this shape can't be changed")
  tells t "no right to copy: no new shape" (on single new') NotSaved (cant "this shape can't be copied")
  tells t "no right to copy: the worn shape can still be saved" (on single old') SavedAndShown savedOld
  check t "the window greys its buttons with the same words"
    (map (notAllowed (SaveAsNew "x")) [anna, anna { iiPermOwner = 0x7FFFBFFF }, anna { iiPermOwner = 0x7FFF7FFF }]
       == [Nothing, Just "this shape can't be changed", Just "this shape can't be copied"]
     && notAllowed SaveInWorn anna { iiPermOwner = 0x7FFF7FFF } == Nothing)

  let bare  = without [u 200]
      both  = with [linkTo 250 bob]
      twice = with [linkTo 250 anna]
      anyShape st = st { stJob = (stJob st) { jobShape = Nothing } }
  tells t "no shape is worn: no new shape" (on bare new') NotSaved (cant "we couldn't find the shape you are wearing")
  tells t "no shape is worn: no save" (on bare old') NotSaved (cant "we couldn't find the shape you are wearing")
  tells t "another shape is worn than the one in the window"
    new' { stJob = asNew { jobShape = Just (iiItemId bob) } } NotSaved (cant "you are wearing another shape now")
  tells t "two shapes in the outfit: the one of the window is copied, and only the new one is worn afterwards"
    (on both new') SavedAndShown savedNew
  tells t "two shapes in the outfit: the one of the window gets the numbers" (on both old') SavedAndShown savedOld
  tells t "two shapes in the outfit and the window does not say which" (anyShape (on both new')) NotSaved
    (cant "your outfit lists more than one shape. Wear the one you want to keep, then save again")
  tells t "two links to the same shape are one shape, for a new one" (anyShape (on twice new')) SavedAndShown savedNew
  tells t "two links to the same shape are one shape, for the worn one" (anyShape (on twice old')) SavedAndShown savedOld

  let like it k name = it { iiItemId = u k, iiName = name }
      strangers = with [ (like hat 9001 "Anna, tall") { iiParentId = bodyParts }   -- an object with our name
                       , like bob 9002 "Anna, tall"                                -- another shape with our name
                       , like anna 9003 "Anna 2" ]                                 -- a copy of the same shape, other name
      leftovers = with [like anna 108 "Anna, tall", like bob 109 "Anna, tall"]
  tells t "three things of others land in the folder at the same moment: ours is found"
    new' { stOthers = meanwhile new CopyItem strangers } SavedAndShown savedNew
  tells t "another copy of the same name lands at the same moment: none of the two is touched"
    new' { stOthers = meanwhile new CopyItem (with [like anna 9004 "Anna, tall"]) } NotSaved
    ("Not saved: more than one new shape named \"Anna, tall\" came up, so we stopped. They are only copies of \"Anna\"."
     ++ " You are still wearing \"Anna\".")
  tells t "the name is there twice already: the new one is found by its id" (on leftovers new') SavedAndShown savedNew

  tells t "the new shape is renamed in the middle: it is found by its id, under its new name"
    new' { stOthers = meanwhile new SetAsset (rename "Anna, tall" "Anna, very tall") } SavedAndShown
    "Saved as \"Anna, very tall\". Everyone sees it now."
  tells t "the worn shape is renamed in the middle and the new one can't be put on"
    new' { stOthers = meanwhile new Upload (rename "Anna" "Anna (old)"), stPlan = always Wear Fails } SavedNotWorn
    "The new shape \"Anna, tall\" is in your inventory, but we couldn't put it on. You are still wearing \"Anna (old)\"."
  tells t "the worn shape is renamed in the middle: it keeps its new name"
    old' { stOthers = meanwhile old Upload (rename "Anna" "Anna (old)") } SavedAndShown savedOld
  let elsewhere = with [anna { iiAssetId = iiAssetId bob }]
  tells t "the worn shape is saved by another viewer in the middle: that save stays"
    old' { stOthers = meanwhile old Upload elsewhere } NotSaved (cant "\"Anna\" is not the same as a moment ago")
  tells t "the same for a new shape" new' { stOthers = meanwhile new Upload elsewhere } NotSaved
    (cant "\"Anna\" is not the same as a moment ago")
  tells t "another shape is put on in the middle: it stays on"
    old' { stOthers = meanwhile old SetAsset toBob } SavedNotWorn ("Saved in \"Anna\", but you are not wearing it any more." ++ nowInFile)
  off <- play old' { stOthers = meanwhile old SetAsset toBob }
  check t "and the window hears that Anna has the numbers now"
    (fmap ssItem (endShape (rSaid off)) == Just (iiItemId anna) && fmap ssNumbers (endShape (rSaid off)) == Just allNumbers)
  check t "NEG: the window hears nothing of it -> REJECTED"
    ("saved, and the window does not hear it" `elem` wrongs off { rSaid = (rSaid off) { endShape = Nothing } })
  let third = new' { stOthers = meanwhile new SetAsset toBob }
  tells t "another shape is put on before the new one is: it stays on" third SavedNotWorn
    "The new shape \"Anna, tall\" is in your inventory. You put on another shape in the meantime, and that one stays on."
  unworn <- play third
  check t "and it is the only one, and nobody asked to put the new one on"
    (map iiAssetId (shapeLinks (rLater unworn)) == [iiItemId bob] && Wear `notElem` map snd (wCalls (rEnd unworn)))
  forM_ [("in its place", bobInstead), ("beside it for a moment", toBob)] $ \(how, act) ->
    tells t ("another shape is put on right after the new one, " ++ how ++ ": it stays on")
      new' { stOthers = meanwhile new Wear act } SavedNotWorn
      "The new shape \"Anna, tall\" is in your inventory. You put on another shape in the meantime, and that one stays on."

  let notShown = cant ("these sliders still belong to the shape you wore before. Wait until you see the new one on yourself,"
                         ++ " then save again")
  forM_ [("no new shape", new'), ("no save in the worn shape", old')] $ \(what, st) ->
    tells t ("ten sliders of the window stand elsewhere in the worn shape: " ++ what) st { stMadeOn = strange 10 } NotSaved notShown
  tells t "nine of them, and it is saved" new' { stMadeOn = strange 9 } SavedAndShown savedNew
  blindly <- play new' { stMadeOn = IM.empty }
  check t "NEG: nobody compares the sliders with the worn shape -> REJECTED" (endText (rSaid blindly) /= notShown)

  tells t "the new shape is moved to another folder in the middle"
    new' { stOthers = meanwhile new SetAsset (\w -> w { wItems = Map.map (\it ->
             if iiName it == "Anna, tall" then it { iiParentId = clothes } else it) (wItems w) }) } NotSure
    "We couldn't check if \"Anna, tall\" was saved, because it is no longer in its folder. You are still wearing \"Anna\"."

  -- Second Life says no, or nothing, and does it ten minutes later all the same.
  let slowly st = st { stPlan = always SetAsset (DoneLate 600) }
  tells t "the numbers arrive long after the last look: worn shape" (slowly old') NotSure
    ("We couldn't confirm that \"Anna\" was saved: the last time we looked, it still had its old numbers, but the new numbers"
     ++ " may still arrive." ++ nowInFile)
  tells t "the numbers arrive long after the last look: new shape" (slowly new') NotSure
    ("We couldn't confirm that \"Anna, tall\" was saved: the last time we looked, it was only a copy of \"Anna\", but the new"
     ++ " numbers may still arrive. You are still wearing \"Anna\".")
  tardy <- mapM (play . slowly) [old', new']
  check t "and ten minutes later they are there"
    (all (\r -> not (any (holds r) (targets r (rEnd r))) && any (holds r) (targets r (rLater r))) tardy)

  let quirk k = on (\w -> w { wQuirk = k })
      unseen  = "Saved as \"Anna, tall\". The server has not shown it yet."
  tells t "the server's answer gets lost: new shape" (quirk Deaf new') SavedNotShown unseen
  tells t "the server's answer gets lost: worn shape" (quirk Deaf old') SavedNotShown ("Saved. The server has not shown it yet." ++ nowInFile)
  tells t "the server never paints: new shape" (quirk NoBake new') SavedNotShown unseen
  tells t "the server never paints: worn shape" (quirk NoBake old') SavedNotShown ("Saved. The server has not shown it yet." ++ nowInFile)
  tells t "the first request to paint gets lost: new shape" (quirk LostBake new') SavedAndShown savedNew
  tells t "the first request to paint gets lost: worn shape" (quirk LostBake old') SavedAndShown ("Saved. Everyone sees it now." ++ nowInFile)
  bakes <- forM [(k, st) | k <- [Normal, LostBake, NoBake], st <- [new', old']] $ \(k, st) ->
    length . filter ((== BakeAgain) . snd) . wCalls . rEnd <$> play (quirk k st)
  check t "the server is asked once more to paint us when nothing came, never a third time" (bakes == [0, 1, 1, 2, 1, 2])
  let noFile = old' { stPlan = \_ call -> if call == KeepOld then Just Fails else Nothing }
  tells t "the old numbers can't be kept in a file: no save" noFile NotSaved
    (cant "OpenGirl couldn't write the old numbers into a file on this computer")
  unkept <- play noFile
  check t "and nothing is sent then" (all (`elem` [ReadOutfit, ReadFolder, ReadText, KeepOld]) (map snd (wCalls (rEnd unkept))))
  tells t "the old link stays in the outfit" (quirk HalfWear new') SavedAndShown (savedNew ++ " Your outfit still lists \"Anna\" too.")
  tells t "the old link stays until the new shape is put on once more" (quirk SecondWear new') SavedAndShown savedNew
  asks <- forM [Normal, SecondWear, HalfWear] $ \k -> length . filter ((== Wear) . snd) . wCalls . rEnd <$> play (quirk k new')
  check t "the new shape is put on once, a second time when the old link is still there, never a third time" (asks == [1, 2, 2])
  tells t "a server that writes names in plain letters: ours is found all the same"
    (quirk AsciiNames new') { stJob = asNew { jobKind = SaveAsNew "Sch\246ne Anna" }, stText = shapeText "Sch ne Anna" ".8" ".3" }
    SavedAndShown "Saved as \"Sch?ne Anna\". Everyone sees it now."

  let texted text = on (\w -> w { wTexts = Map.insert (iiAssetId anna) text (wTexts w) })
      unread = cant "we couldn't read \"Anna\""
      skinText = B8.pack (unlines (map (\l -> if l == "type 0" then "type 1" else l) (lines (B8.unpack annaText))))
  tells t "the shape's text is no shape text" (texted (B8.pack "404 not found") old') NotSaved unread
  tells t "the shape's text is one of a skin" (texted skinText new') NotSaved unread
  tells t "the shape's text is not there" (on (\w -> w { wTexts = Map.empty }) old') NotSaved unread
  tells t "a number that is none" old' { stJob = inWorn { jobNumbers = IM.fromList [(33, 0 / 0)] } } NotSaved
    (cant "these numbers don't fit into a shape")
  tells t "no id for the upload" new' { stBend = \_ fx -> fx { fxNewId = pure nullUUID } } NotSaved
    (cant "OpenGirl made no id for this save")
  let already = old' { stJob = inWorn { jobNumbers = IM.fromList [(33, 0.1), (682, 0.5)] }, stText = annaText }
  tells t "the worn shape has these numbers already: that is a save, and only the bake is asked for" already SavedAndShown "Saved. Everyone sees it now."
  again <- play already
  check t "and nothing is sent for it but that"
    (filter (`notElem` [ReadOutfit, ReadFolder, ReadText]) (map snd (wCalls (rEnd again))) == [BakeAgain])

  nameless <- play new' { stJob = asNew { jobKind = SaveAsNew " | " } }
  check t "a name with nothing in it: refused before anything is asked"
    (endText (rSaid nameless) == cant "the new shape needs a name" && null (wCalls (rEnd nameless)) && null (wrongs nameless))
  tells t "steps and log lines that throw don't stop a save"
    new' { stBend = \_ fx -> fx { fxStep = \_ -> throwIO (userError "no window"), fxLog = \_ -> throwIO (userError "no disk") } }
    SavedAndShown savedNew

  -- The log line of a save is what a later login is compared with, so it must be the text the server got.
  said <- newIORef []
  logged <- play new' { stBend = \_ fx -> fx { fxLog = \line -> modifyIORef' said (line :) } }
  sent <- (\ls -> [ numbers | line <- ls, Just numbers <- [stripPrefix "sending " line] ]) <$> readIORef said
  let line text = either id (numbersLine . wearableParams) (parseWearable text)
      stored = [ line (Map.findWithDefault B.empty (iiAssetId it) (wTexts (rLater logged))) | it <- targets logged (rLater logged) ]
  clean t "the log names every number that was sent, as the server stored it"
    ([ "sent " ++ show sent ++ ", stored " ++ show stored | sent /= stored || length sent /= 1 ]
     ++ [ "the old numbers give the same line" | sent == [line annaText] ])

-- ---------------------------------------------------------------------------
-- 4. Several troubles at once
-- ---------------------------------------------------------------------------

lawCases :: Tally -> IO ()
lawCases t =
  law t "up to five troubles, a cut line, a quirk: nothing is lost and no sentence is false" $
    forAll troubles $ \(isNew, list, quirk, down) -> ioProperty $ do
      let job = if isNew then asNew else inWorn
      r <- play (calm job) { stPlan = \n _ -> lookup n list, stWorld = home { wQuirk = quirk, wDown = down } }
      let bad = wrongs r
      pure (counterexample (unlines (endText (rSaid r) : bad)) (null bad))
  where
    troubles :: Gen (Bool, [(Int, Fault)], Quirk, Maybe (Double, Double))
    troubles = do
      many <- choose (1, 5)
      list <- vectorOf many ((,) <$> choose (0, 30) <*> elements faults)
      isNew <- elements [True, False]
      quirk <- elements [Normal, Normal, Normal, Deaf, HalfWear, LostBake]
      from <- choose (100, 150)
      long <- choose (1, 60)
      down <- elements [Nothing, Nothing, Just (from, from + long)]
      pure (isNew, list, quirk, down)

-- ---------------------------------------------------------------------------
-- 5. Broken routines
-- ---------------------------------------------------------------------------

-- | The broken routine must be caught with this fault, and the real one must be clean in the same story.
rejects :: Tally -> String -> Story -> String -> IO ()
rejects t name st fault = do
  bent <- play st
  real <- play st { stBend = \_ fx -> fx }
  check t ("NEG: " ++ name ++ " -> REJECTED") (any (fault `isInfixOf`) (wrongs bent))
  clean t "     and the real one is clean in the same story" (wrongs real)

brokenCases :: Tally -> IO ()
brokenCases t = do
  quiet <- play (calm asNew)
  let copyAt = length (takeWhile (/= CopyItem) (map snd (reverse (wCalls (rEnd quiet)))))
      -- Wears the new item before it is given its numbers.
      early ref fx = fx { fxSetAsset = \k upload -> do
        w <- readIORef ref
        mapM_ (fxWear fx) (Map.lookup k (wItems w))
        fxSetAsset fx k upload }
      -- Goes by what was worn at the start until it has asked to put the new shape on.
      blind ref fx = fx { fxReadOutfit = do
        o <- fxReadOutfit fx
        w <- readIORef ref
        pure (if Wear `elem` map snd (wCalls w) then o else outfitNow home <$ o) }
      -- Never sees Bob in the outfit, so it asks for the new shape again when he has taken its place.
      careless _ fx = fx { fxReadOutfit =
        fmap (\o -> o { ofItems = [ it | it <- ofItems o, iiItemId bob `notElem` [iiItemId it, iiAssetId it] ] }) <$> fxReadOutfit fx }
      -- Takes it for granted that an item has what it was asked to take.
      believing ref fx = fx { fxReadFolder = \folder -> do
        rows <- fxReadFolder fx folder
        w <- readIORef ref
        let given it = maybe it (\upload -> it { iiAssetId = assetOf upload }) (Map.lookup (iiItemId it) (wGiven w))
        pure (map given <$> rows) }
      -- Asks again when no answer comes.
      again _ fx = fx { fxCopyItem = \it name -> fxCopyItem fx it name >>= either (const (fxCopyItem fx it name)) (pure . Right) }
      -- Takes any answer of the server for a new one.
      byNumbers ref fx = fx { fxShown = do
        s <- fxShown fx
        w <- readIORef ref
        pure ((\x -> x { shVersion = 1000 + round (wClock w) }) <$> s) }
  rejects t "a routine that wears the new shape before its numbers are in it"
    (calm asNew) { stBend = early } "worn before its numbers were seen in it"
  rejects t "a routine that puts the new shape on over one that somebody put on meanwhile"
    (calm asNew) { stBend = blind, stOthers = meanwhile quiet SetAsset toBob } "a shape that somebody put on meanwhile is off again"
  rejects t "a routine that puts the new shape on once more over one that came right after it"
    (calm asNew) { stBend = careless, stOthers = meanwhile quiet Wear bobInstead } "a shape that somebody put on meanwhile is off again"
  rejects t "a routine that says \"saved\" without a look (new shape)"
    (calm asNew) { stBend = believing, stPlan = \_ call -> if call == SetAsset then Just Fails else Nothing }
    "not true: Saved as \"Anna, tall\"."
  rejects t "a routine that says \"saved\" without a look (worn shape)"
    (calm inWorn) { stBend = believing, stPlan = \_ call -> if call == SetAsset then Just Fails else Nothing }
    "not true: Saved."
  rejects t "a routine that copies again after a lost answer"
    (calm asNew) { stBend = again, stPlan = onlyAt copyAt AnswerLost } "2 new shapes"
  rejects t "a routine that writes no file and says it did"
    (calm inWorn) { stBend = \_ fx -> fx { fxKeepOld = \_ _ -> pure (Right (keptFile 0)) } } "its old text is in no file"
  rejects t "a routine that goes by the numbers alone"
    (calm asNew) { stBend = byNumbers, stWorld = home { wQuirk = NoBake }, stText = shapeText "Anna, tall" ".1" ".5"
                 , stJob = asNew { jobNumbers = IM.fromList [(33, 0.1), (682, 0.5)] } }
    "not true: Everyone sees it now."
  check t "NEG: a sentence that is on no list -> REJECTED" (not (null (judge (claims quiet) "Saved as \"Anna, tall\". Well done!")))

-- ---------------------------------------------------------------------------
-- 6. Names
-- ---------------------------------------------------------------------------

nameCases :: Tally -> IO ()
nameCases t = do
  let is want typed = cleanShapeName typed == Right want
      xs n = replicate n 'x'
  check t "name: spaces at both ends go" (is "Anna, tall" "  Anna, tall \t")
  check t "name: a bar, a tab and a line break become spaces" (is "a b c d" "a|b\tc\nd")
  check t "name: 63 letters stay, the 64th goes" (is (xs 63) (xs 64))
  check t "name: of 40 umlauts (80 bytes) 31 fit" (is (replicate 31 '\228') (replicate 40 '\228'))
  check t "name: of 16 smileys (64 bytes) 15 fit" (is (replicate 15 '\128512') (replicate 16 '\128512'))
  check t "name: a cut leaves neither half a letter nor a space at the end"
    (is (xs 62) (xs 62 ++ "\228") && is (xs 62) (xs 62 ++ " y"))
  check t "name: nothing left is refused" (all (either (const True) (const False) . cleanShapeName) ["", "   ", "|", "\n\t | "])
  law t "name: at most 63 bytes, no bar, nothing below a space, no space at the ends, and clean is clean" $
    forAll (listOf (elements "ab |\t\228\8364\128512")) $ \typed -> case cleanShapeName typed of
      Left _     -> all (`elem` " |\t") typed
      Right name -> BL.length (toLazyByteString (stringUtf8 name)) <= 63
                    && all (\c -> c >= ' ' && c /= '|') name
                    && take 1 name /= " " && take 1 (reverse name) /= " "
                    && cleanShapeName name == Right name

-- ---------------------------------------------------------------------------
-- 7. One save at a time, and effects that never come back
-- ---------------------------------------------------------------------------

-- | The view once the save is over, after ten seconds at the latest.
waitForEnd :: Saver -> IO SaveView
waitForEnd saver = go (1000 :: Int)
  where
    go n = do
      v <- viewSave saver
      case v of
        SaveRunning _ | n > 0 -> threadDelay 10000 >> go (n - 1)
        _                     -> pure v

saverCases :: Tally -> IO ()
saverCases t = do
  saver <- newSaver
  gate <- newEmptyMVar
  ref <- newIORef home
  other <- newIORef home
  let fx = effectsOn (\_ _ -> Nothing) ref
      slow = fx { fxReadText = \asset -> takeMVar gate >> fxReadText fx asset }
      says text v = case v of
        SaveEnded e -> endText e == text
        _           -> False
  idle <- viewSave saver
  first <- startSave saver slow annaSliders asNew
  busy <- viewSave saver
  second <- startSave saver (effectsOn (\_ _ -> Nothing) other) annaSliders inWorn
  forgetSave saver
  still <- viewSave saver
  putMVar gate ()
  ended <- waitForEnd saver
  quiet <- wCalls <$> readIORef other
  check t "a save starts, and the window sees that it runs" (idle == SaveIdle && first && busy == SaveRunning StepLook)
  check t "a second press while it runs does nothing" (not second && null quiet && still == busy)
  check t "its end waits for the window" (says "Saved as \"Anna, tall\". Everyone sees it now." ended)
  forgetSave saver
  empty <- viewSave saver
  third <- startSave saver fx annaSliders inWorn
  next <- waitForEnd saver
  check t "once the end is read the next save can start"
    (empty == SaveIdle && third && says "Not saved: you are wearing another shape now. Nothing was changed." next)

  ends <- newIORef []
  forM_ [asNew, inWorn] $ \job -> do
    calmRun <- play (calm job)
    let requests = zip [0 ..] (map snd (reverse (wCalls (rEnd calmRun))))
    bad <- timeout 120000000 (playAll ends
      [ ("request " ++ show n ++ ", " ++ show call, (calm job) { stPlan = onlyAt n Hangs, stScale = 0.005 }) | (n, call) <- requests ])
    clean t (jobName job ++ ": each of the " ++ show (length requests) ++ " requests in turn never comes back, and the save still ends")
      (fromMaybe ["a save never ended"] bad)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  t <- Tally <$> newIORef 0 <*> newIORef 0
  calmCases t
  troubleCases t
  storyCases t
  lawCases t
  brokenCases t
  nameCases t
  saverCases t
  bad <- readIORef (tFails t)
  n <- readIORef (tAll t)
  if bad == 0
    then putStrLn ("save-shape-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("save-shape-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure
