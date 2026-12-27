{-# LANGUAGE BangPatterns      #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.LiveScript: zero-hands live legs. DEV FLAVOR ONLY (cabal -f +dev-tools -> BG_DEV_TOOLS).
--
-- == Steps
--
-- @OPENGIRL_LIVE_SCRIPT=\<file\>@ runs one step per line, in order, in a live session:
--
-- > wait <s> | wear <item> | rez <item> <dx> <dy> <dz> | unpack <box item>
-- > touch <rezzed item> start|stop | run <s> | stand | return <rezzed item> | logout
-- > open <panel> | shut <panel> | click <widget id> | type <widget id> <text>
-- > shape-read | shape-slide <param id> <0..100> | shape-saved <s> | shape-free | shape-wear <item id>
-- > shape-worn <item id> <asset id> | anyway | all-good
-- > shape-restore | outfit-ask | outfits-list | outfit-round
-- > where | sky <preset> | look <turn> <metres> <height> | ground-sit
--
-- Blank lines and lines whose first word starts with @#@ are skipped. An item name is the
-- inventory name exactly (its words re-joined by one space); a "rezzed item" is one this
-- script rezzed. @run@ is auto-run (RUN speed, "Viewer.AutoRun"), never a walk. The steps after a line @anyway@
-- run even when one before it failed or stopped: they put back what the script changed.
--
-- The shape steps are for "My avatar" (Viewer.GUI.AvatarWindow). They read and wear with what a save there uses
-- (Viewer.Avatar.Live.saveHookRef), never from our cache:
--
-- * @shape-read@ prints the outfit, the worn shape and every number of its text as the server has them now.
-- * @shape-slide@ lets a slider go at a value, @shape-saved@ waits until the save has ended and everyone sees it.
-- * @shape-free@ wears a shape that may be changed and copied, unless the worn one may; @shape-wear@ wears one by its
--   item id. Both look only into folders the inventory tree has.
-- * @shape-worn@ stops unless exactly this shape is worn and still has this asset: before a step that changes the
--   worn shape itself.
-- * @shape-restore@ puts the numbers of the newest file in Viewer.Avatar.SaveWiring.keptShapes back into the worn shape
--   and reads them from the server again. It takes only a file this script made, about this shape.
--
-- The outfit steps try what the Outfits panel does, against the real server:
--
-- * @outfit-ask@ asks for the worn shape, for the link to it and for an id nobody has. It only reads.
-- * @outfits-list@ writes down what every saved outfit holds, and the server's version number of its folder. It only
--   reads. Once before and once after a test it shows that no outfit of this person was written to.
-- * @outfit-round@ saves what is worn as two outfits, wears the one and then the other, saves into the first again and
--   throws both into the Trash. After each of these the outfit folder has to name the outfit that was saved or worn last.
--   It writes only on what it made itself, by id, and on that name; at its end the outfit folder has to hold and name
--   what it did at its beginning.
--
-- The steps for a picture of our own avatar (the picture is taken from outside while the script waits):
--
-- * @where@ prints its place and size as the server has them, the height numbers it is drawn with and the ground
--   under it. The first one, while the avatar stands, also sets the height of the floor for @look@.
-- * @look@ puts the camera beside it: turned this many degrees from its front, this far away, level, this many
--   metres above that floor. The middle of the picture is then exactly that high.
-- * @sky@ is the sky preset of the menu (0 = the server's, 2 = midday). @ground-sit@ is "Sit" in the menu of our
--   own avatar; @stand@ ends it.
--
-- == Prints (never a name, never a uuid; the exceptions are [LIVE-SHAPE] and [OFLIVE], which have to name what must come back)
--
-- > [LIVE-SCRIPT] start steps=<N> | parse fail line=<k> | no file | step <k>: <error> | end rc=ok|fail|stop n=<k> t=<s>
-- > [LIVE-STEP] n=<k> op=<op> rc=ok|fail|stop t=<s>       (t = seconds since the script started)
-- > [LIVE-GRANT] skip mask=0x<hex> reason=task|mask
-- > [LIVE-SHAPE] outfit .. | worn item=.. asset=.. rights=0x.. name=.. | numbers .. | picture .. | save ended: ..
-- > [LIVE-SHAPE] restore: <n> numbers from <file>, <k> changed since | restore FAIL: <why>
-- > [LIVE-SHAPE] restored from <file>: <n> numbers, all equal | FAIL: <id>=<file>/<server> ..
-- > [LIVE-POS] at <x> <y> <z> size <m> parent <id> turned <deg> | floor <z> ground <z> | lift <numbers> root <m>
-- > [OFLIVE] ask shape|link|made-up id <id>: HTTP <number>, there, type <asset>/<inventory> | gone | no answer
-- > [OFLIVE] own: <folder> "<name>" version <n>, <n> thing(s) | own: <n> outfit(s) listed
-- > [OFLIVE] own: <folder, short> holds <thing> type <n> to <its target> "<name>"
-- > [OFLIVE] before: .. | gesture: .. | saved .. | wear: ..
-- > [OFLIVE] name after <step>: <n> link(s), leads to "<name>"
-- > [OFLIVE] worn after <step>: <n> link(s), as they should be; <n> folder row(s) in the reply, ..
-- > [OFLIVE] list A after <step>: <n> link(s), as they should be       (B, too; and before <step>)
-- > [OFLIVE] <one of these three>, missing: .. | <one of these three>, too much: ..
-- > [OFLIVE] round PASS | round FAIL: <why>
--
-- Any fail or stop ends the script: no retry, no second variant. Only the steps after the next @anyway@ still run,
-- and the end line keeps the first fail or stop. What stands between @all-good@ and the next @anyway@ runs only when
-- no step before was a fail or a stop.
--
-- == Grant, unpack, rez (Envy rulings 2026-11-18, lane-BUG handoff alpha-fr)
--
-- * Grant is not a step. A Script Permission toast is accepted ONLY when its task id is the
--   last touched object's full id AND its asked mask is exactly PERMISSION_TRIGGER_ANIMATION
--   (16). The accept is the user's own Grant click, replayed as a ButtonClicked event through
--   the existing toast handler. Anything else: no answer + one skip line.
-- * Unpack accepts the box's own Object Offer toast (IM 9 -> answer 10, the existing Accept
--   path), matched by the box's object name. None up yet: one touch of the box, then 30 s.
--   No task-inventory copy.
-- * Rez: one FetchInventory2 for the item's masks / flags / sale fields, then RezObject
--   (Low 293, zerocoded, BypassRaycast 1, RayStart = own position, RayEnd = own position +
--   offset, CRC 0). Our object = a new root prim near RayEnd whose ObjectPropertiesFamily reply
--   says owner == us and name == the item (matched here, never printed). None in 30 s = stop.
--
-- == Threads / PIN class (CLAUDE.md PIN TAXONOMY)
--
-- * 'liveScriptTick' is PIN_RENDER: once per frame at the UI-event dispatch point, before
--   runUIEventDispatch. All runner state is render-thread only; it is also the SOLE FORCER of
--   the env read 'lsPath'. Per frame: one clock read, the inbox swap, one gsNextToastId read.
--   The toast list is read only when gsNextToastId changed; the nearby query runs at most once
--   per second, only inside a rez wait (30 s at most).
-- * 'liveScriptOnProps' (recv thread) and the FetchInventory2 worker (forkIO, HTTP + parse only)
--   are FREE: each appends ONE fully forced POD event to the inbox, the render thread drains it
--   (the paletteInvalidQueueRef shape). The worker's inputs are forced on the render thread
--   before the fork, so no thunk is shared.
-- * A shape or outfit step has a worker of its own, too ('workerFor'). It calls what the window "My avatar" and the
--   Outfits panel call off the render thread, and it reads and publishes the inventory tree as they do.
--
-- [DEVTOOLS] The user flavor compiles the same exports as no-op stubs: the env is never read.
module Viewer.LiveScript
  ( LiveCtx(..)
  , liveScriptTick
  , liveScriptOnProps
  ) where

import           Data.IORef              (IORef)
import qualified Data.Map.Strict         as Map
import           Data.Word               (Word32)
import           LLCommon.UUID           (LLUUID)
import           Viewer.Avatar.RootLift  (RootLift)
import           Viewer.Avatar.SaveShape (SaveView)
import           Viewer.Camera           (CameraState)
import           Viewer.GUI.PanelState   (GUIState, InventoryState)
import           Viewer.UdpCircuit       (UdpConfig)
import           Viewer.UITypes          (UIEvent)

#ifdef BG_DEV_TOOLS
import           Control.Concurrent      (forkIO, newEmptyMVar, takeMVar, threadDelay, tryPutMVar)
import           Control.Exception       (SomeException, evaluate, fromException, try)
import           Control.Monad           (foldM, forM_, unless, void, when)
import           Data.Bits               ((.&.), shiftR)
import           Data.Either             (fromRight, isRight)
import           Data.IORef              (atomicModifyIORef', atomicWriteIORef, modifyIORef', newIORef, readIORef, writeIORef)
import           Data.Int                (Int32)
import           Data.List               (find, intercalate, isPrefixOf, sort)
import           Data.Maybe              (fromMaybe, isNothing, listToMaybe, mapMaybe)
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Char8   as BS8
import qualified Data.ByteString.Lazy    as LBS
import qualified Data.IntMap.Strict      as IM
import qualified Data.Set                as Set
import qualified Data.Text               as T
import qualified Data.Text.Encoding      as TE
import           Data.Time               (addUTCTime, defaultTimeLocale, formatTime, getCurrentTime, getZonedTime)
import qualified Data.Vector             as V
import           Data.Word               (Word8)
import           Foreign.Marshal.Alloc   (allocaBytes)
import           Foreign.Storable        (peekElemOff)
import           GHC.Clock               (getMonotonicTime)
import           GHC.Float               (castFloatToWord32)
import           Numeric                 (showFFloat, showHex)
import           System.Directory        (doesFileExist, getModificationTime, listDirectory)
import           System.Environment      (lookupEnv)
import           System.FilePath         ((</>), takeExtension)
import           System.IO               (hFlush, stdout)
import           System.IO.Error         (ioeGetErrorString, isUserError)
import           System.IO.Unsafe        (unsafePerformIO)
import           System.Timeout          (timeout)
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import qualified Viewer.ReplayHttpClient as HC

import           LLCommon.LLSD           (LLSD(..), asInteger, asString, asUUID)
import           LLCommon.LLSDSerialize  (deserialize)
import           LLCommon.UUID           (LLUUID(..), generateUUID, isNull, nullUUID, uuidFromString, uuidToString)
import           LLMessage.ZeroCoding    (setZeroCodingFlag, zeroCodeEncode)
import           Viewer.AutoRun          (startAutoRun, stopAutoRun)
import           LLAppearance.WearableType (EWearableType(WT_SHAPE))
import           Viewer.Avatar.CameraLook (frontYaw, headingOf)
import           Viewer.Avatar.Live      (saveHookRef)
import           Viewer.Avatar.RootLift  (rootDz, rootOnSeat)
import           Viewer.Avatar.SaveShape ( Outfit(..), SaveEffects(..), SaveEnd(..), SaveJob(..), SaveKind(..), SaveResult(..)
                                         , SaveView(..), Shown(..), notAllowed, numbersLine, saveShape, wornShapes )
import           Viewer.Avatar.SaveWiring (keptShapes)
import           Viewer.Avatar.ShapeEdit (shownByServer)
import           Viewer.Avatar.Wearable  (parseWearable, wearableName, wearableParams, wearableType)
import           Viewer.Camera           (CameraState(..), slToEnginePos)
import           Viewer.CofWriter        ( BatchMode(..), CofDel(..), CofRec(..), ItemAnswer(..), NewLink(..), TreeRec(..), aisAddLinks
                                         , aisAskItem, aisNameOutfit, aisRemoveCofLink, aisUrl, bodyPartSlot, bodyPartSlots
                                         , cofRecords, llsdRequest, slotLinks, slotName, withCofWrite )
import           Viewer.GUI.AvatarWindow (sliderId)
import           Viewer.GUI.PanelState   ( GUIState(..), InventoryState(..), ServerOutfit(..), ToastAction(..)
                                         , ToastNotification(..), findMyOutfitsFolder, inventoryIndexOf, serverOutfitRows )
import qualified Viewer.GUI.WidgetIds    as WidgetIds
import           Viewer.HttpThrottle     (httpLbsCaptured)
import           Viewer.RLVLocks         (RLVOrigin(..), rlvGateAttach)
import           Viewer.IMDialog         (objectOfferTitle)
import           Viewer.Inventory        ( InventoryFolder(..), InventoryItem(..), fetchSettledFolderR, fetchWholeFolderR
                                         , stripXmlDecl )
import           Viewer.InventoryHandler (cofResync, deleteServerOutfit, fetchFolderReplace, isOutfitFolder, wearServerOutfitNow)
import           Viewer.InventoryModel   (InvEntry(..), InventoryIndex(..))
import qualified Viewer.OutfitStore      as OS
import           Viewer.SceneFFI         ( cSceneObjectSize, cToSceneObject, sceneFindByUUID
                                         , sceneGetNearbyObjects, sceneGetObject )
import           Viewer.SceneTypes       (SceneObject(..))
import           Viewer.ScriptPermissions (decodeScriptPermPayload, permissionTriggerAnimation)
import           Viewer.UdpCircuit       ( UdpConfig(..), nextSeq, sendRequestObjectProperties
                                         , sendReturnObject, sendRezMultipleAttachments, udpSendSafe )
import           Viewer.UIFFI            (setInputBuf)
import           Viewer.UITypes          (UIEvent(..))
#endif

-- | What the runner needs from the frame. Lazy fields: the user flavor never builds it.
data LiveCtx = LiveCtx
  { lcGui     :: GUIState
  , lcInv     :: InventoryState
  , lcUdp     :: UdpConfig
  , lcAgentId :: LLUUID
  , lcCapsRef :: IORef (Map.Map String String)   -- ^ region-current caps (FetchInventory2)
  , lcTouch   :: Word32 -> IO ()                  -- ^ vaTouchObject
  , lcStand   :: IO ()                            -- ^ vaStandUp
  , lcLogout  :: IO ()                            -- ^ vaLogout
  , lcSave    :: IO SaveView                      -- ^ where the save in "My avatar" stands
  , lcGroundSit :: IO ()                          -- ^ vaGroundSit
  , lcCamera  :: IORef CameraState
  , lcGroundAt :: Float -> Float -> IO (Maybe Float)   -- ^ height of the land at x, y of the region
  , lcLift    :: IORef (Map.Map LLUUID RootLift)  -- ^ the height numbers the avatars are drawn with
  }

#ifndef BG_DEV_TOOLS
{-# INLINE liveScriptTick #-}
liveScriptTick :: LiveCtx -> IO [UIEvent]
liveScriptTick _ = pure []

{-# INLINE liveScriptOnProps #-}
liveScriptOnProps :: Word32 -> LLUUID -> String -> IO ()
liveScriptOnProps _ _ _ = pure ()
#else

data Step
  = SWait !Double | SWear !T.Text | SRez !T.Text !Float !Float !Float | SUnpack !T.Text
  | STouch !T.Text !Bool | SRun !Double | SStand | SReturn !T.Text | SLogout
  | SPanel !T.Text !Bool | SClick !Word32 | SType !Word32 !T.Text
  | SShapeRead | SShapeSlide !Int !Float | SShapeSaved !Double | SShapeFree | SShapeWear !LLUUID
  | SShapeWorn !LLUUID !LLUUID | SAnyway | SAllGood
  | SShapeRestore | SOutfitAsk | SOutfitsList | SOutfitRound
  | SWhere | SSky !Int | SLook !Float !Float !Float | SGroundSit

opName :: Step -> String
opName s = case s of
  SWait _         -> "wait"
  SWear _         -> "wear"
  SRez {}         -> "rez"
  SUnpack _       -> "unpack"
  STouch _ True   -> "touch-start"
  STouch _ False  -> "touch-stop"
  SRun _          -> "run"
  SStand          -> "stand"
  SReturn _       -> "return"
  SLogout         -> "logout"
  SPanel _ True   -> "open"
  SPanel _ False  -> "shut"
  SClick _        -> "click"
  SType _ _       -> "type"
  SShapeRead      -> "shape-read"
  SShapeSlide _ _ -> "shape-slide"
  SShapeSaved _   -> "shape-saved"
  SShapeFree      -> "shape-free"
  SShapeWear _    -> "shape-wear"
  SShapeWorn _ _  -> "shape-worn"
  SAnyway         -> "anyway"
  SAllGood        -> "all-good"
  SShapeRestore   -> "shape-restore"
  SOutfitAsk      -> "outfit-ask"
  SOutfitsList    -> "outfits-list"
  SOutfitRound    -> "outfit-round"
  SWhere          -> "where"
  SSky _          -> "sky"
  SLook {}        -> "look"
  SGroundSit      -> "ground-sit"

-- | Left = parse fail; Right Nothing = a blank / comment line.
parseStep :: T.Text -> Either () (Maybe Step)
parseStep raw = case T.words raw of
  []                                -> Right Nothing
  (w : _) | T.isPrefixOf "#" w      -> Right Nothing
  ["wait", s]                       -> secs SWait s
  ["run", s]                        -> secs SRun s
  ["stand"]                         -> Right (Just SStand)
  ["logout"]                        -> Right (Just SLogout)
  ["anyway"]                        -> Right (Just SAnyway)
  ["all-good"]                      -> Right (Just SAllGood)
  ["open", p]                       -> Right (Just (SPanel p True))
  ["shut", p]                       -> Right (Just (SPanel p False))
  ["click", i] | Just n <- num i    -> Right (Just (SClick (round n)))
  ("type" : i : txt@(_ : _)) | Just n <- num i -> Right (Just (SType (round n) (T.unwords txt)))
  ["shape-read"]                    -> Right (Just SShapeRead)
  ["shape-slide", p, v] | Just n <- num p, Just x <- num v, x >= 0, x <= 100
                                    -> Right (Just (SShapeSlide (round n) (realToFrac x)))
  ["shape-saved", s]                -> secs SShapeSaved s
  ["shape-free"]                    -> Right (Just SShapeFree)
  ["shape-wear", i] | Just u <- uuidFromString (T.unpack i) -> Right (Just (SShapeWear u))
  ["shape-worn", i, a] | Just u <- uuidFromString (T.unpack i), Just v <- uuidFromString (T.unpack a)
                                    -> Right (Just (SShapeWorn u v))
  ["shape-restore"]                 -> Right (Just SShapeRestore)
  ["outfit-ask"]                    -> Right (Just SOutfitAsk)
  ["outfits-list"]                  -> Right (Just SOutfitsList)
  ["outfit-round"]                  -> Right (Just SOutfitRound)
  ["where"]                         -> Right (Just SWhere)
  ["ground-sit"]                    -> Right (Just SGroundSit)
  ["sky", p] | Just n <- num p, n `elem` [0 .. 4] -> Right (Just (SSky (round n)))
  ["look", a, d, h] | Just t <- num a, Just m <- num d, m >= 0.5, m <= 20, Just u <- num h, u >= 0, u <= 5
                                    -> Right (Just (SLook (realToFrac t) (realToFrac m) (realToFrac u)))
  ("wear" : n@(_ : _))              -> Right (Just (SWear (T.unwords n)))
  ("unpack" : n@(_ : _))            -> Right (Just (SUnpack (T.unwords n)))
  ("return" : n@(_ : _))            -> Right (Just (SReturn (T.unwords n)))
  ("touch" : rest@(_ : _ : _))      -> case last rest of
    "start" -> Right (Just (STouch (T.unwords (init rest)) True))
    "stop"  -> Right (Just (STouch (T.unwords (init rest)) False))
    _       -> Left ()
  ("rez" : rest)
    | length rest >= 4
    , [Just dx, Just dy, Just dz] <- map num (drop (length rest - 3) rest)
    -> Right (Just (SRez (T.unwords (take (length rest - 3) rest))
                         (realToFrac dx) (realToFrac dy) (realToFrac dz)))
  _                                 -> Left ()
  where
    num :: T.Text -> Maybe Double
    num t = case reads (T.unpack t) of
      [(v, "")] -> Just v
      _         -> Nothing
    secs k s = case num s of
      Just v | v >= 0 -> Right (Just (k v))
      _               -> Left ()

-- | Left k = line k does not parse (1-based).
parseAll :: [T.Text] -> Either Int [Step]
parseAll ls = go (zip [1 ..] ls) []
  where
    go [] acc = Right (reverse acc)
    go ((k, l) : rest) acc = case parseStep l of
      Left ()        -> Left k
      Right Nothing  -> go rest acc
      Right (Just s) -> go rest (s : acc)

-- | One FetchInventory2 item: every RezObject InventoryData field we can fill.
data Item = Item
  { itItem, itFolder, itCreator, itOwner, itGroup :: !LLUUID
  , itBase, itOwnerM, itGroupM, itEvery, itNext   :: !Word32
  , itType, itInvType                             :: !Int32
  , itFlags                                       :: !Word32
  , itSaleType                                    :: !Word8
  , itSalePrice                                   :: !Int32
  , itName, itDesc                                :: !T.Text
  , itCreated                                     :: !Int32
  }

-- | Inbox events (FREE: fully forced POD, appended off-thread, drained on the render thread).
-- 'EvShape' is the answer of a step's worker: the number of the step, and whether it went well.
data Ev = EvProps !Word32 !LLUUID !T.Text | EvFetched !(Maybe Item) | EvShape !Int !Bool

data Cur
  = CWait !Double
  | CRun !Double
  | CRezFetch !T.Text !(Float, Float, Float) !Double
  | CRezFind !T.Text !(Float, Float, Float) !Double !Double !(Set.Set Word32) !(Set.Set Word32)
    -- ^ name, RayEnd, sent at, next poll, root lids there before the rez, lids asked
  | CUnpack !T.Text !Double
  | CShape !Double            -- ^ a shape or outfit step waits for its worker, until then
  | CSaved !Double !Double    -- ^ the save is watched since, until then

data RS = RS
  { rsSteps    :: ![(Int, Step)]
  , rsN        :: !Int
  , rsOp       :: !String
  , rsT0       :: !Double
  , rsCur      :: !(Maybe Cur)
  , rsRezzed   :: !(Map.Map T.Text (Word32, LLUUID))
  , rsTouched  :: !(Maybe LLUUID)
  , rsToastGen :: !Word32
  , rsSeen     :: !(Set.Set Word32)
  , rsClicks   :: ![UIEvent]
  , rsDone     :: !Bool
  , rsBad      :: !(Maybe String)   -- ^ The first fail or stop.
  , rsFloor    :: !(Maybe Float)    -- ^ Height of the floor under us (the first @where@).
  }

{-# NOINLINE lsPath #-}
lsPath :: Maybe FilePath
lsPath = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_LIVE_SCRIPT"
  pure $ case v of
    Just p | not (null p) -> Just p
    _                     -> Nothing

{-# NOINLINE lsStateRef #-}
lsStateRef :: IORef (Maybe RS)
lsStateRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE lsInbox #-}
lsInbox :: IORef [Ev]
lsInbox = unsafePerformIO (newIORef [])

-- | True while a script runs: the recv-thread tap enqueues nothing otherwise.
{-# NOINLINE lsArmed #-}
lsArmed :: IORef Bool
lsArmed = unsafePerformIO (newIORef False)

say :: String -> IO ()
say s = putStrLn s >> hFlush stdout

liveScriptOnProps :: Word32 -> LLUUID -> String -> IO ()
liveScriptOnProps lid owner name = do
  armed <- readIORef lsArmed
  when armed $ do
    let !ev = EvProps lid owner (T.pack name)
    atomicModifyIORef' lsInbox (\xs -> (ev : xs, ()))

liveScriptTick :: LiveCtx -> IO [UIEvent]
liveScriptTick ctx = case lsPath of
  Nothing -> pure []
  Just path -> do
    mst <- readIORef lsStateRef
    case mst of
      Nothing -> loadScript path >> pure []
      Just st0
        | rsDone st0 -> pure []
        | otherwise -> do
            now <- getMonotonicTime
            evs <- atomicModifyIORef' lsInbox (\xs -> ([], reverse xs))
            st1 <- toastPass ctx now st0
            st2 <- foldM (onEvent ctx now) st1 evs
            st3 <- if rsDone st2 then pure st2 else advance ctx now st2
            when (rsDone st3) $ atomicWriteIORef lsArmed False
            writeIORef lsStateRef (Just st3 { rsClicks = [] })
            pure (reverse (rsClicks st3))

loadScript :: FilePath -> IO ()
loadScript path = do
  now <- getMonotonicTime
  let base = RS [] 0 "" now Nothing Map.empty Nothing 0 Set.empty [] True Nothing Nothing
  ok <- doesFileExist path
  r <- if not ok then pure Nothing
       else either (const Nothing) Just <$> (try (BS.readFile path) :: IO (Either SomeException BS.ByteString))
  case r of
    Nothing -> say "[LIVE-SCRIPT] no file" >> writeIORef lsStateRef (Just base)
    Just bytes -> case TE.decodeUtf8' bytes of
      Left _ -> say "[LIVE-SCRIPT] parse fail line=0" >> writeIORef lsStateRef (Just base)
      Right txt -> case parseAll (T.lines (T.dropWhile (== '\xFEFF') txt)) of
        Left k -> say ("[LIVE-SCRIPT] parse fail line=" ++ show k) >> writeIORef lsStateRef (Just base)
        Right steps -> do
          say ("[LIVE-SCRIPT] start steps=" ++ show (length steps))
          atomicWriteIORef lsArmed True
          writeIORef lsStateRef (Just base { rsSteps = zip [1 ..] steps, rsDone = False })

secsSince :: Double -> RS -> String
secsSince now st = showFFloat (Just 1) (now - rsT0 st) ""

stepLine :: Double -> RS -> String -> IO ()
stepLine now st rc = say $ "[LIVE-STEP] n=" ++ show (rsN st) ++ " op=" ++ rsOp st
                        ++ " rc=" ++ rc ++ " t=" ++ secsSince now st

endLine :: Double -> RS -> IO ()
endLine now st = say $ "[LIVE-SCRIPT] end rc=" ++ fromMaybe "ok" (rsBad st) ++ " n=" ++ show (rsN st)
                       ++ " t=" ++ secsSince now st

okStep :: Double -> RS -> IO RS
okStep now st = stepLine now st "ok" >> pure st { rsCur = Nothing }

-- | A fail or a stop ends the script, or goes on after the next @anyway@.
endStep :: String -> Double -> RS -> IO RS
endStep rc now st = do
  stepLine now st rc
  case dropWhile (notAnyway . snd) (rsSteps st) of
    []   -> endLine now bad >> pure bad { rsDone = True }
    rest -> pure bad { rsSteps = rest }
  where
    bad = st { rsCur = Nothing, rsBad = Just (fromMaybe rc (rsBad st)) }
    notAnyway s = case s of { SAnyway -> False; _ -> True }

click :: Word32 -> RS -> RS
click bid st = st { rsClicks = ButtonClicked bid : rsClicks st }

acceptId :: ToastNotification -> Maybe Word32
acceptId t = case [ taId a | a <- tnActions t
                  , Just (_, WidgetIds.ToastYes) <- [WidgetIds.toastButtonAt (fromIntegral (taId a))] ] of
  (i : _) -> Just i
  []      -> Nothing

isOfferFrom :: T.Text -> ToastNotification -> Bool
isOfferFrom box t = T.unpack (tnTitle t) == objectOfferTitle
                    && T.isPrefixOf (box <> ": ") (tnMessage t)

-- | New toasts only (gsNextToastId moved): the grant rule, and the unpack offer match.
toastPass :: LiveCtx -> Double -> RS -> IO RS
toastPass ctx now st0 = do
  gen <- readIORef (gsNextToastId (lcGui ctx))
  if gen == rsToastGen st0 then pure st0 else do
    toasts <- readIORef (gsToasts (lcGui ctx))
    let fresh = [ t | t <- toasts, not (Set.member (tnId t) (rsSeen st0)) ]
        st1 = st0 { rsToastGen = gen, rsSeen = Set.fromList (map tnId toasts) }
    foldM one st1 fresh
  where
    one st t
      | T.unpack (tnTitle t) == "Script Permission" =
          case decodeScriptPermPayload (tnData t) of
            Nothing -> skip (0 :: Word32) "task" >> pure st
            Just (task, _item, q)
              | fmap uuidBytes (rsTouched st) /= Just (BS.take 16 task) -> skip q "task" >> pure st
              | q /= permissionTriggerAnimation -> skip q "mask" >> pure st
              | otherwise -> pure (maybe st (`click` st) (acceptId t))
      | Just (CUnpack box _) <- rsCur st, isOfferFrom box t, Just i <- acceptId t =
          okStep now (click i st)
      | otherwise = pure st
    skip q why = say $ "[LIVE-GRANT] skip mask=0x" ++ showHex q "" ++ " reason=" ++ why

onEvent :: LiveCtx -> Double -> RS -> Ev -> IO RS
onEvent ctx now st ev = case (ev, rsCur st) of
  (EvFetched Nothing, Just (CRezFetch {})) -> endStep "fail" now st
  (EvShape k ok, Just (CShape _)) | k == rsN st -> if ok then okStep now st else endStep "stop" now st
  (EvFetched (Just it), Just (CRezFetch nm (dx, dy, dz) _)) -> do
    mpos <- selfPos ctx
    case mpos of
      Nothing -> endStep "fail" now st
      Just (px, py, pz) -> do
        let end = (px + dx, py + dy, pz + dz)
        before <- Set.fromList . map soLocalID <$> nearbyRoots end
        -- RayStart = RayEnd = end: the region refused ObjectAdd with RayStart = where we
        -- stand (leg hlself3, 2026-12-07); RezObject takes the same convention.
        sendRezObject (lcUdp ctx) it end end
        pure st { rsCur = Just (CRezFind nm end now (now + 1) before Set.empty) }
  (EvProps lid owner nm', Just (CRezFind nm _ _ _ _ asked))
    | Set.member lid asked, owner == lcAgentId ctx, nm' == nm -> do
        mo <- sceneGetObject lid
        case mo of
          Nothing -> pure st
          Just c -> okStep now st { rsRezzed = Map.insert nm (lid, soFullID (cToSceneObject c)) (rsRezzed st) }
  _ -> pure st

advance :: LiveCtx -> Double -> RS -> IO RS
advance ctx now st = case rsCur st of
  Just c -> stepCur ctx now st c
  Nothing -> case rsSteps st of
    [] -> endLine now st >> pure st { rsDone = True }
    ((k, s) : rest) -> startStep ctx now st { rsSteps = rest, rsN = k, rsOp = opName s } s

startStep :: LiveCtx -> Double -> RS -> Step -> IO RS
startStep ctx now st s = case s of
  SWait d -> pure st { rsCur = Just (CWait (now + d)) }
  SRun d -> startAutoRun >> pure st { rsCur = Just (CRun (now + d)) }
  SStand -> lcStand ctx >> okStep now st
  SGroundSit -> lcGroundSit ctx >> okStep now st
  SSky p -> writeIORef (gsSkyPreset (lcGui ctx)) p >> okStep now st
  SWhere -> selfObject ctx >>= maybe (endStep "fail" now st) (whereAmI ctx now st)
  SLook turn dist up -> selfObject ctx >>= \me -> case (rsFloor st, facing =<< me) of
    (Just floorZ, Just heading) -> do
      -- The camera turns about the avatar's eyes ("camPos"); the pan takes both ends down to the height asked for.
      modifyIORef' (lcCamera ctx) $ \c ->
        let (_, eyeY, _) = camPos c
            (_, wantY, _) = slToEnginePos (0, 0, floorZ + up)
        in c { camYaw = frontYaw heading + turn, camPitch = 0, camPitchRelief = 0, camDist = dist
             , camFocus = Just (camPos c), camPanX = 0, camPanY = wantY - eyeY, camPanZ = 0, camFirstPerson = False }
      okStep now st
    _ -> endStep "fail" now st
  SAnyway -> okStep now st
  SAllGood -> maybe okStep (const (endStep "skip")) (rsBad st) now st
  SLogout -> do
    st' <- okStep now st
    endLine now st'
    lcLogout ctx
    pure st' { rsDone = True }
  SWear nm -> do
    mi <- findItem ctx nm
    case mi of
      Nothing -> endStep "fail" now st
      Just iid -> do
        -- RLV B1 (entry point L1, dev flavor): the same lock check as the GUI
        -- wear paths; a refused wear fails the step.
        gate <- readIORef (invRlvGate (lcInv ctx))
        how <- rlvGateAttach gate RLVUser "L1" Nothing False
        case how of
          Nothing -> endStep "fail" now st
          Just _ -> do
            -- Add flag (0x80) on the default point: joins what is there (silentWearAdd's packet).
            sendRezMultipleAttachments (lcUdp ctx) (lcAgentId ctx)
              [(iid, lcAgentId ctx, 0x80, 0, 0, 0, 0, "", "")]
            okStep now st
  SRez nm dx dy dz -> do
    mi <- findItem ctx nm
    caps <- readIORef (lcCapsRef ctx)
    case (mi, Map.lookup "FetchInventory2" caps) of
      (Just iid, Just url) -> do
        _ <- evaluate (length url)          -- forced here: the worker shares no thunk
        let !agent = lcAgentId ctx
        void $ forkIO (fetchWorker url iid agent)
        pure st { rsCur = Just (CRezFetch nm (dx, dy, dz) now) }
      _ -> endStep "fail" now st
  SUnpack box -> case Map.lookup box (rsRezzed st) of
    Nothing -> endStep "fail" now st
    Just (lid, _) -> do
      toasts <- readIORef (gsToasts (lcGui ctx))
      case [ i | t <- toasts, isOfferFrom box t, Just i <- [acceptId t] ] of
        (i : _) -> okStep now (click i st)
        []      -> lcTouch ctx lid >> pure st { rsCur = Just (CUnpack box now) }
  STouch nm _ -> case Map.lookup nm (rsRezzed st) of
    Nothing -> endStep "fail" now st
    Just (lid, fid) -> lcTouch ctx lid >> okStep now st { rsTouched = Just fid }
  SReturn nm -> case Map.lookup nm (rsRezzed st) of
    Nothing -> endStep "fail" now st
    Just (lid, _) -> do
      sendReturnObject (lcUdp ctx) lid
      okStep now st { rsRezzed = Map.delete nm (rsRezzed st) }
  SPanel p open -> modifyIORef' (gsPanelOpen (lcGui ctx)) (Map.insert p open) >> okStep now st
  SClick i -> okStep now (click i st)
  SType i txt -> setInputBuf i (T.unpack txt) >> okStep now st
  SShapeSlide pid v -> okStep now st { rsClicks = SliderChanged (sliderId pid + 1) v : rsClicks st }
  SShapeSaved d -> pure st { rsCur = Just (CSaved now (now + d)) }
  SShapeRead -> shapeWorker now st readShape
  SShapeWorn iid aid -> shapeWorker now st $ \fx -> fxReadOutfit fx >>= \outfit -> do
    let ok = [ (iiItemId it, iiAssetId it) | Right o <- [outfit], it <- wornShapes o ] == [(iid, aid)]
    shapeSay (if ok then "worn: the expected shape" else "worn: NOT the expected shape")
    pure ok
  SShapeFree -> foldersWith ctx ((== 13) . ieAssetType) >>= shapeWorker now st . freeShape
  SShapeWear iid -> foldersWith ctx ((== uuidToString iid) . ieItemId) >>= \homes ->
    shapeWorker now st $ \fx -> itemsIn fx homes >>= wearOne fx . listToMaybe . filter ((== iid) . iiItemId)
  SShapeRestore
    | age > 300 -> shapeSay "restore FAIL: too late in this login, nothing was written" >> endStep "stop" now st
    | otherwise -> workerFor 240 now st (restoreShape age)
  SOutfitAsk -> let !inv = lcInv ctx in shapeWorker now st (outfitAsk inv)
  SOutfitsList -> let { !inv = lcInv ctx; !me = lcAgentId ctx } in shapeWorker now st (const (outfitsList me inv))
  SOutfitRound
    | age > 410 -> outfitSay "round FAIL: too late in this login, nothing was written" >> endStep "stop" now st
    | otherwise -> do
        let !gs  = lcGui ctx
            !udp = lcUdp ctx
            !me  = lcAgentId ctx
            !inv = lcInv ctx
        workerFor 240 now st (const (outfitRound gs udp me inv))
  where
    -- Seconds since the script began. The live kit closes the viewer 760 s after its start, and the login takes some of
    -- them. By then the person's own shape has to be back on, and no outfit may be half done: what writes for long is
    -- not begun late.
    !age = now - rsT0 st

stepCur :: LiveCtx -> Double -> RS -> Cur -> IO RS
stepCur ctx now st c = case c of
  CWait t | now >= t -> okStep now st
  CRun t | now >= t -> stopAutoRun >> okStep now st
  CRezFetch _ _ t0 | now - t0 > 35 -> endStep "fail" now st
  CRezFind nm end sent poll before asked
    | now - sent > 30 -> endStep "stop" now st
    | now >= poll -> do
        roots <- nearbyRoots end
        let new = [ o | o <- roots, not (Set.member (soLocalID o) before)
                      , not (Set.member (soLocalID o) asked) ]
        mapM_ (sendRequestObjectProperties (lcUdp ctx) . soFullID) new
        let asked' = foldr (Set.insert . soLocalID) asked new
        pure st { rsCur = Just (CRezFind nm end sent (now + 1) before asked') }
  CUnpack _ t0 | now - t0 > 30 -> endStep "stop" now st
  CShape t | now > t -> endStep "stop" now st
  CSaved t0 t -> lcSave ctx >>= \v -> case v of
    SaveEnded end -> do
      shapeSay ("save ended: " ++ show (endResult end))
      if endResult end == SavedAndShown then okStep now st else endStep "stop" now st
    SaveIdle | now - t0 > 10 -> endStep "stop" now st    -- the button was grey, or the click went nowhere
    _ | now > t   -> endStep "stop" now st
      | otherwise -> pure st
  _ -> pure st

-- ---------------------------------------------------------------------------
-- The shape steps
-- ---------------------------------------------------------------------------

shapeSay :: String -> IO ()
shapeSay = say . ("[LIVE-SHAPE] " ++)

-- | Do this with the server on a thread of its own, for two minutes at most. False or an exception ends the script.
shapeWorker :: Double -> RS -> (SaveEffects -> IO Bool) -> IO RS
shapeWorker = workerFor 120

-- | The same for so many seconds. An answer that comes after them belongs to no step any more; it carries the number of
-- its own one, so the next step does not take it.
workerFor :: Double -> Double -> RS -> (SaveEffects -> IO Bool) -> IO RS
workerFor secs now st act = readIORef saveHookRef >>= \hook -> case hook of
  Nothing -> shapeSay "this login can't save" >> endStep "fail" now st
  Just fx -> do
    let !k = rsN st
    void $ forkIO $ do
      r <- try (act fx) :: IO (Either SomeException Bool)
      either (\e -> say ("[LIVE-SCRIPT] step " ++ show k ++ ": " ++ told e)) (const (pure ())) r
      let !ok = fromRight False r
      atomicModifyIORef' lsInbox (\xs -> (EvShape k ok : xs, ()))
    pure st { rsCur = Just (CShape (now + secs)) }

-- | What an exception says, for the log. That of a broken connection holds the address of the request, a line or two
-- down, so it is cut.
told :: SomeException -> String
told e = case fromException e of
  Just io | isUserError io -> ioeGetErrorString io
  _                        -> "an error in OpenGirl: " ++ takeWhile (/= '\n') (take 160 (show e))

-- | The folders that hold such an item, forced here: the worker shares no thunk.
foldersWith :: LiveCtx -> (InvEntry -> Bool) -> IO [LLUUID]
foldersWith ctx wanted = do
  nodes <- readIORef (invNodes (lcInv ctx))
  let item e = case e of { InvEntryItem{} -> wanted e; _ -> False }
      found = mapMaybe uuidFromString [ f | (f, es) <- Map.toList nodes, any item es ]
  _ <- evaluate (foldr seq () found)
  pure found

itemsIn :: SaveEffects -> [LLUUID] -> IO [InventoryItem]
itemsIn fx folders = concat <$> mapM (fmap (fromRight []) . fxReadFolder fx) folders

free :: InventoryItem -> Bool
free = isNothing . notAllowed (SaveAsNew "")

readShape :: SaveEffects -> IO Bool
readShape fx = fxReadOutfit fx >>= \outfit -> case outfit of
  Left why -> shapeSay ("no outfit: " ++ why) >> pure False
  Right o -> do
    let links = sort (map (take 8 . uuidToString . crTarget) (cofRecords (ofFolder o) (ofItems o)))
    shapeSay ("outfit version=" ++ maybe "?" show (ofVersion o) ++ " links=" ++ show (length links) ++ ": " ++ unwords links)
    case wornShapes o of
      [it] -> do
        shapeSay ("worn item=" ++ uuidToString (iiItemId it) ++ " asset=" ++ uuidToString (iiAssetId it)
                  ++ " rights=0x" ++ showHex (iiPermOwner it) "" ++ " name=" ++ show (iiName it))
        text <- fxReadText fx (iiAssetId it)
        case wearableParams <$> (text >>= parseWearable) of
          Left why -> shapeSay ("no text: " ++ why) >> pure False
          Right numbers -> do
            shapeSay (numbersLine numbers)
            shown <- fxShown fx
            shapeSay ("picture " ++ maybe "none yet" (\s -> "version=" ++ show (shVersion s) ++ " same="
                                                            ++ show (shownByServer numbers (shBytes s))) shown)
            pure True
      its -> shapeSay ("worn shapes: " ++ show (length its)) >> pure False

freeShape :: [LLUUID] -> SaveEffects -> IO Bool
freeShape folders fx = fxReadOutfit fx >>= \outfit -> case wornShapes <$> outfit of
  Left why -> shapeSay ("no outfit: " ++ why) >> pure False
  Right worn | any free worn -> shapeSay "the worn shape may be changed and copied" >> pure True
             | otherwise -> do
    rows <- itemsIn fx folders
    shapeSay "the worn shape may not be changed and copied"
    wearOne fx (listToMaybe [ r | r <- rows, bodyPartSlot r == Just WT_SHAPE, free r ])

wearOne :: SaveEffects -> Maybe InventoryItem -> IO Bool
wearOne _ Nothing = shapeSay "no such shape in the folders we know" >> pure False
wearOne fx (Just it) = do
  r <- fxWear fx it
  shapeSay ("wear item=" ++ uuidToString (iiItemId it) ++ either (": " ++) (const ": answered") r)
  pure (isRight r)

-- | The proof that a kept file is good: put its numbers back into the worn shape with the save of the window, and read
-- them from the server again. The newest file counts. It has to be younger than this script (@age@ seconds) and about the
-- worn shape, and at least one number has to have changed since, or there would be nothing to see.
restoreShape :: Double -> SaveEffects -> IO Bool
restoreShape age fx = do
  began <- addUTCTime (realToFrac (negate age)) <$> getCurrentTime
  -- The file with the unsaved changes lies in the same folder.
  files <- map (keptShapes </>) . filter (\f -> takeExtension f == ".txt" && take 8 f /= "unsaved ") <$> listDirectory keptShapes
  dated <- mapM (\f -> (\t -> (t, f)) <$> getModificationTime f) files
  outfit <- fxReadOutfit fx
  case (wornShapes <$> outfit, reverse (sort (filter ((>= began) . fst) dated))) of
    (Left why, _) -> no ("no outfit: " ++ why)
    (_, []) -> no ("no file in " ++ keptShapes ++ " is younger than this script")
    (Right [it], (_, file) : _) -> do
      kept <- parseWearable <$> BS.readFile file
      worn <- numbersOf it
      case (kept, worn) of
        (Left why, _) -> no (file ++ " can't be read: " ++ why)
        (_, Left why) -> no ("no text of the worn shape: " ++ why)
        (Right text, Right have)
          | wearableType text /= fromEnum WT_SHAPE || wearableName text /= BS8.pack (iiName it) ->
              no (file ++ " is not about the worn shape")
          | null (apart numbers have) -> no (file ++ " holds what the shape has now")
          | otherwise -> do
              shapeSay ("restore: " ++ show (IM.size numbers) ++ " numbers from " ++ file ++ ", "
                        ++ show (length (apart numbers have)) ++ " changed since")
              _ <- saveShape fx SaveJob { jobKind = SaveInWorn, jobShape = Just (iiItemId it), jobNumbers = numbers }
              back <- newText it 3
              let (end, ok) = case apart numbers <$> back of
                    Left why -> ("FAIL: " ++ why, False)
                    Right [] -> (show (IM.size numbers) ++ " numbers, all equal", True)
                    Right ks -> ("FAIL: " ++ unwords ks ++ " (file/server)", False)
              shapeSay ("restored from " ++ file ++ ": " ++ end)
              pure ok
          where numbers = wearableParams text
    (Right its, _) -> no ("worn shapes: " ++ show (length its))
  where
    no why = shapeSay ("restore FAIL: " ++ why) >> pure False
    numbersOf it = fmap wearableParams . (>>= parseWearable) <$> fxReadText fx (iiAssetId it)
    -- The numbers of the same shape once it has another text. The server may need a moment, so there are a few looks.
    newText :: InventoryItem -> Int -> IO (Either String (IM.IntMap Float))
    newText old looks = do
      outfit <- fxReadOutfit fx
      r <- case wornShapes <$> outfit of
        Left why -> pure (Left why)
        Right [it] | iiItemId it == iiItemId old, iiAssetId it /= iiAssetId old -> numbersOf it
        Right _ -> pure (Left "the worn shape did not get another text")
      case r of
        Left _ | looks > 1 -> fxSleep fx 3 >> newText old (looks - 1)
        _ -> pure r

-- | The numbers that are not the same in both, or not in both, each with its two values.
apart :: IM.IntMap Float -> IM.IntMap Float -> [String]
apart a b = [ show k ++ "=" ++ at a ++ "/" ++ at b
            | k <- IM.keys (IM.union a b), IM.lookup k a /= IM.lookup k b
            , let at = maybe "none" show . IM.lookup k ]

-- ---------------------------------------------------------------------------
-- The outfit steps
-- ---------------------------------------------------------------------------

outfitSay :: String -> IO ()
outfitSay = say . ("[OFLIVE] " ++)

short :: LLUUID -> String
short = take 8 . uuidToString

-- | Go no further. 'told' gives the reason back.
stop :: String -> IO a
stop = ioError . userError

orStop :: String -> Either String a -> IO a
orStop what = either (\why -> stop (what ++ ": " ++ unaddressed why)) pure

-- | The text of a broken connection holds the address of the request, and that is nothing for a log.
unaddressed :: String -> String
unaddressed why = if "HTTP error" `isPrefixOf` why then "the connection broke" else why

-- | Ask for three ids the way a Wear asks for the things of an outfit: the worn shape, the link to it in the outfit
-- folder, and an id nobody has. The answer has no HTTP number in it, so each is asked for once more to print it.
outfitAsk :: InventoryState -> SaveEffects -> IO Bool
outfitAsk inv fx = do
  outfit <- fxReadOutfit fx
  ais <- readIORef (invAisCapUrl inv)
  madeUp <- generateUUID
  bad <- case (\o -> slotLinks (cofRecords (ofFolder o) (ofItems o)) WT_SHAPE) <$> outfit of
    Left why -> pure ["no outfit: " ++ why]
    Right [] -> pure ["no shape is worn"]
    Right (r : _)
      | null ais -> pure ["this region gave no InventoryAPIv3"]
      | otherwise -> do
          let ask :: String -> LLUUID -> IO ItemAnswer
              ask what item = do
                number <- llsdRequest "GET" (aisUrl ais ("/item/" ++ uuidToString item)) Nothing
                answer <- aisAskItem ais (crTarget r) item
                outfitSay ("ask " ++ what ++ " " ++ short item ++ ": "
                           ++ either (const "no HTTP number") (\(status, _, _) -> "HTTP " ++ show status) number
                           ++ ", " ++ answered answer)
                pure answer
          shape <- ask "shape" (crTarget r)
          _ <- ask "link" (crLink r)
          nobody <- ask "made-up id" madeUp
          pure ([ "the worn shape is not there" | not (isShape shape) ] ++ [ "a made-up id is there" | ItemThere _ <- [nobody] ])
  unless (null bad) $ outfitSay ("ask FAIL: " ++ intercalate "; " bad)
  pure (null bad)
  where
    isShape a = case a of { ItemThere t -> trAssetType t == 13; _ -> False }
    answered a = case a of
      ItemThere t    -> "there, type " ++ show (trAssetType t) ++ "/" ++ show (trInvType t)
      ItemGone       -> "gone"
      ItemNoAnswer _ -> "no answer"

-- | What every saved outfit holds, read from the server now: a line for the outfit with the server's version number of
-- its folder, which goes up with every change, and a line for each thing in it.
outfitsList :: LLUUID -> InventoryState -> IO Bool
outfitsList me inv = do
  cap <- readIORef (invFetchCapUrl inv)
  myOutfits <- findMyOutfitsFolder <$> readIORef (invNodes inv)
  mine <- maybe (stop "My Outfits is not known") pure (myOutfits >>= uuidFromString)
  (folders, _) <- orStop "My Outfits could not be read" =<< fewLooks (fetchWholeFolderR cap me mine) (const True)
  let own = sort [ (ifFolderId f, ifName f, ifVersion f) | f <- folders, ifParentId f == mine ]
  forM_ own $ \(fid, name, version) -> do
    (_, rows) <- orStop (show name ++ " could not be read") =<< fewLooks (fetchSettledFolderR cap me fid) (const True)
    let things = sort [ (iiItemId it, iiType it, iiAssetId it, iiName it) | it <- rows, iiParentId it == fid ]
    outfitSay ("own: " ++ uuidToString fid ++ " " ++ show name ++ " version " ++ show version ++ ", "
               ++ show (length things) ++ " thing(s)")
    forM_ things $ \(it, kind, target, what) -> outfitSay ("own: " ++ short fid ++ " holds " ++ uuidToString it
      ++ " type " ++ show kind ++ " to " ++ uuidToString target ++ " " ++ show what)
  True <$ outfitSay ("own: " ++ show (length own) ++ " outfit(s) listed")

-- | What a folder links, by the id of the thing: its name, and the ids of the links to it.
type Links = Map.Map LLUUID (String, [LLUUID])

-- | The links of this asset type (24 = to an item, 25 = to a folder) in a fresh reply about their folder.
linksOf :: Int -> LLUUID -> [InventoryItem] -> Links
linksOf kind folder rows = Map.fromListWith (\(_, new) (name, old) -> (name, old ++ new))
  [ (iiAssetId l, (fromMaybe (iiName l) (Map.lookup (iiAssetId l) names), [iiItemId l]))
  | l <- rows, iiType l == kind, iiParentId l == folder ]
  where names = Map.fromList [ (iiItemId it, iiName it) | it <- rows, iiType it `notElem` [24, 25] ]

linkCount :: Links -> Int
linkCount = sum . map (length . snd) . Map.elems

-- | The same things, each with one link: what a Save writes.
once :: Links -> Links
once = Map.map (\(name, links) -> (name, take 1 links))

-- | How many folder links there are, and the names of the folders they lead to.
leadsTo :: Links -> String
leadsTo links = show (linkCount links) ++ " link(s), leads to "
                ++ (if Map.null links then "nothing" else intercalate ", " (map (show . fst) (Map.elems links)))

-- | What a person would have to put right: a line for each thing that has too few links or too many.
unlike :: Links -> Links -> [String]
unlike want now =
  [ "missing: " ++ thing t name | (t, (name, links)) <- Map.toList want, length links > count t now ]
  ++ [ "too much: " ++ thing t name ++ ", link " ++ unwords (map uuidToString links)
     | (t, (name, links)) <- Map.toList now, length links > count t want ]
  where
    count t = maybe 0 (length . snd) . Map.lookup t
    thing t name = short t ++ " " ++ show name

-- | A gesture of ours that is not in the Trash and not linked yet: its id, inventory type and name.
gestureFor :: InventoryState -> Links -> IO (Maybe (LLUUID, Int, String))
gestureFor inv linked = do
  nodes <- readIORef (invNodes inv)
  trash <- uuidToString <$> readIORef (invTrashFolderId inv)
  let parents = OS.parentMap nodes
      thrownAway f = f == trash || trash `elem` OS.ancestorsOf parents f
  pure (listToMaybe [ (u, ieInvType e, ieName e)
                    | (f, es) <- Map.toList nodes, e@InvEntryItem{} <- es, ieAssetType e == 21, not (thrownAway f)
                    , Just u <- [uuidFromString (ieItemId e)], Map.notMember u linked ])

-- | The server may need a moment to show what was just written, so there are up to three looks. The last one counts.
fewLooks :: IO (Either String a) -> (a -> Bool) -> IO (Either String a)
fewLooks ask good = go (3 :: Int)
  where
    go looks = do
      r <- ask
      if looks <= 1 || either (const False) good r then pure r else threadDelay 3000000 >> go (looks - 1)

-- | Does the Current Outfit name the outfit that is worn? The "Save" of Linden's viewer writes what is worn into the outfit
-- that the folder link there leads to ('aisNameOutfit'), so after a Wear or a Save there has to be exactly one, to that
-- outfit. This saves what is worn as two test outfits, A and B, puts a gesture more into A, wears A, wears B and saves into
-- A, and after each of these it looks at what is worn and at the name. No Wear may change what A or B holds, and the last
-- Save changes only A.
--
-- This writes only on what it made itself: the two outfits, by the ids that their own saves gave back, the link to a gesture
-- that was not linked before, and the folder link. Whatever goes wrong after a save, the clearing up is still tried: the
-- folder link leads where it led at the beginning, A and B go into the Trash, and a last look compares what is worn and the
-- name with the beginning. The last line says PASS, or what a person has to look at.
--
-- It should take about 90 s on a good day: some 75 requests, one after the other. A step that would begin so late that the
-- worker's time ('startStep') no longer holds the clearing up is left out (@inTime@).
outfitRound :: GUIState -> UdpConfig -> LLUUID -> InventoryState -> IO Bool
outfitRound gs udp me inv = do
  began <- getMonotonicTime
  wrongs <- newIORef ([] :: [String])
  made <- newIORef ([] :: [(LLUUID, String)])   -- the test outfits: folder and name
  let wrong :: String -> IO ()
      wrong why = modifyIORef' wrongs (why :)
      -- What goes wrong in a part is noted, and what stands after the part still runs.
      part :: IO () -> IO ()
      part act = try act >>= either (wrong . told) pure
      -- What stands after this in its part begins within so many seconds, or not at all.
      inTime :: Double -> String -> IO ()
      inTime secs what = do
        took <- subtract began <$> getMonotonicTime
        when (took > secs) $ stop ("the server is too slow today, so " ++ what)
  part $ do
    ais <- readIORef (invAisCapUrl inv)
    cap <- readIORef (invFetchCapUrl inv)
    trash <- readIORef (invTrashFolderId inv)
    cofId <- readIORef (invCofFolderId inv)
    myOutfits <- findMyOutfitsFolder <$> readIORef (invNodes inv)
    (cof, mine) <- maybe (stop "the outfit folder or My Outfits is not known; nothing was written") pure
                         ((,) <$> (cofId >>= uuidFromString) <*> (myOutfits >>= uuidFromString))
    when (null ais || null cap || isNull trash) $ stop "no way to write, or no Trash; nothing was written"
    let -- The outfit folder, never while a Wear is half done. The first read has to be whole. The later ones are compared
        -- with it, so there a reply that stays the same when it is asked for twice will do, as for a Wear or a Save: a
        -- count of the server that does not fit must not hide the name.
        wornFirst, wornNow :: IO (Either String ([InventoryFolder], [InventoryItem]))
        wornFirst = withCofWrite (fetchWholeFolderR cap me cof)
        wornNow   = withCofWrite (fetchSettledFolderR cap me cof)
        -- The server's outfits, put into our tree, where Wear and Delete look for them.
        outfits :: IO [ServerOutfit]
        outfits = do
          _ <- orStop "My Outfits could not be read"
                 =<< fewLooks (fetchFolderReplace inv cap me (uuidToString mine) mine) (const True)
          serverOutfitRows <$> readIORef (invNodes inv) <*> readIORef (invFetched inv)
        rowOf :: LLUUID -> IO (Maybe ServerOutfit)
        rowOf fid = find ((== uuidToString fid) . srvFolderId) <$> outfits
        -- Folder links with the names of the folders they lead to, by id: ours, those in our tree, or else the link's own.
        titled :: Links -> IO Links
        titled links = do
          ours <- readIORef made
          folders <- iiFolders <$> (readIORef (invNodes inv) >>= inventoryIndexOf inv)
          let title t own = fromMaybe (maybe own ieName (Map.lookup (uuidToString t) folders)) (lookup t ours)
          pure (Map.mapWithKey (\t (own, ids) -> (title t own, ids)) links)
        -- Nobody has seen yet if the server sends the folder that a folder link leads to along with the outfit folder.
        folderRows :: [InventoryFolder] -> String
        folderRows fs = "; " ++ show (length fs) ++ " folder row(s) in the reply, "
                        ++ show (length [ () | f <- fs, ifParentId f == cof ]) ++ " of them in the outfit folder"
        -- One line when the links are as they have to be, else a line for each thing that is not.
        compared :: String -> String -> Links -> Links -> IO Bool
        compared what more want now = case unlike want now of
          []  -> True <$ outfitSay (what ++ ": " ++ show (linkCount now) ++ " link(s), as they should be" ++ more)
          off -> do
            mapM_ (outfitSay . ((what ++ ", ") ++)) off
            False <$ wrong (what ++ ": " ++ intercalate ", " off)
        -- What is worn, and the name, in one read.
        look :: String -> Links -> Links -> IO ()
        look at want lead = do
          let things = linksOf 24 cof . snd
              leads  = linksOf 25 cof . snd
          r <- fewLooks wornNow (\got -> null (unlike want (things got)) && null (unlike lead (leads got)))
          case r of
            Left why -> wrong ("the outfit could not be read " ++ at ++ ": " ++ unaddressed why)
            Right got -> do
              _ <- compared ("worn " ++ at) (folderRows (fst got)) want (things got)
              now <- titled (leads got)
              outfitSay ("name " ++ at ++ ": " ++ leadsTo now)
              let off = unlike lead now
              mapM_ (outfitSay . (("name " ++ at ++ ", ") ++)) off
              unless (null off) $ wrong ("name " ++ at ++ ": " ++ leadsTo now ++ "; it has to be " ++ leadsTo lead)
        -- What a test outfit holds.
        holds :: String -> LLUUID -> Links -> IO Bool
        holds what fid want = do
          let things = linksOf 24 fid . snd
          r <- fewLooks (fetchWholeFolderR cap me fid) (null . unlike want . things)
          case r of
            Left why  -> False <$ wrong (what ++ ": it could not be read: " ++ unaddressed why)
            Right got -> compared what "" want (things got)
        -- Save what is worn, the way the Outfits panel does. Gives back the outfit's folder.
        save :: String -> OS.SaveTo -> IO LLUUID
        save title to = do
          index <- readIORef (invNodes inv) >>= inventoryIndexOf inv
          saved <- OS.saveOutfitToServer cap ais me cof mine (isOutfitFolder index) title to
          let left = case to of
                OS.SaveNew _  -> "; an outfit of this name with nothing in it may be left in My Outfits"
                OS.SaveInto _ -> ""
          case saved of
            OS.SaveDone f n       -> f <$ outfitSay ("saved " ++ show title ++ ", " ++ show n ++ " items, folder "
                                                     ++ uuidToString f)
            OS.SaveMismatch f k n -> f <$ wrong (show title ++ " was saved with " ++ show k ++ " of " ++ show n ++ " items")
            OS.SaveRefused why    -> stop ("nothing was saved in " ++ show title ++ ": " ++ unaddressed why)
            OS.SaveFailed why     -> stop ("the save of " ++ show title ++ " broke off: " ++ unaddressed why ++ left)
        -- A new test outfit. Only one that was not there before is ours, and only ours goes into the Trash.
        newOutfit :: String -> IO LLUUID
        newOutfit title = do
          there <- map srvFolderId <$> outfits
          fid <- save title (OS.SaveNew title)
          when (uuidToString fid `elem` there) $ stop "the save gave back an outfit that was there before, so it was left alone"
          fid <$ modifyIORef' made ((fid, title) :)
        -- Wear a test outfit. A Wear takes off what the outfit lacks, so the outfit has to hold everything first.
        wear :: String -> LLUUID -> Double -> Links -> Links -> IO ()
        wear which fid secs want lead = do
          whole <- holds ("list " ++ which ++ " before wear " ++ which) fid (once want)
          unless whole $ stop ("test outfit " ++ which ++ " was not worn")
          row <- rowOf fid >>= maybe (stop ("My Outfits does not list test outfit " ++ which ++ ", so it was not worn")) pure
          inTime secs ("test outfit " ++ which ++ " was not worn")
          box <- newEmptyMVar
          wearServerOutfitNow gs udp me inv BatchReplace row (void . tryPutMVar box)
          line <- fromMaybe "no word after 60 seconds" <$> timeout 60000000 (takeMVar box)
          outfitSay ("wear: " ++ line)
          unless ("[Outfit] Loaded: " `isPrefixOf` line) $
            wrong ("the wear of test outfit " ++ which ++ " did not end well: " ++ line)
          look ("after wear " ++ which) want lead
        -- Twice at most, because the message for it has no answer and can get lost.
        throwAway :: LLUUID -> String -> Int -> IO ()
        throwAway fid title done = rowOf fid >>= \row -> case row of
          Just o  | done < 2 -> deleteServerOutfit gs udp me inv o >> throwAway fid title (done + 1)
          Nothing | done > 0 -> outfitSay (show title ++ " is not in My Outfits any more")
          _ -> stop (show title ++ " could not be thrown away")

    (folders, rows) <- orStop "the outfit could not be read, nothing was written" =<< fewLooks wornFirst (const True)
    index <- readIORef (invNodes inv) >>= inventoryIndexOf inv
    names <- titled (linksOf 25 cof rows)
    let before  = linksOf 24 cof rows
        doubled = [ slotName s | s <- bodyPartSlots, length (slotLinks (cofRecords cof rows) s) > 1 ]
        kindOf t = case Map.lookup (uuidToString t) (iiFolders index) of
          Just (InvEntryFolder _ _ 47) -> ""
          Just _                       -> " (no outfit)"
          Nothing                      -> " (not in our tree)"
    outfitSay ("before: " ++ show (linkCount before) ++ " links")
    forM_ (Map.toList before) $ \(t, (name, links)) ->
      outfitSay ("before: " ++ short t ++ " " ++ show name ++ ", link " ++ unwords (map short links))
    outfitSay ("before: " ++ show (linkCount names) ++ " folder link(s)"
               ++ concat [ ", leads to " ++ uuidToString t ++ " " ++ show name ++ kindOf t | (t, (name, _)) <- Map.toList names ]
               ++ folderRows folders)
    unless (null doubled) $
      stop ("there is more than one " ++ unwords doubled ++ ", and a Wear would take one off; nothing was written")
    gesture <- gestureFor inv before
    outfitSay ("gesture: " ++ show (length [ () | it <- rows, iiType it == 21 ]) ++ " worn, "
               ++ maybe "no other in the inventory"
                        (\(g, _, name) -> short g ++ " " ++ show name ++ " goes into test outfit A too") gesture)
    stamp <- formatTime defaultTimeLocale "OpenGirl test %Y-%m-%d %H%M%S" <$> getZonedTime
    let titleA  = stamp ++ " A"
        titleB  = stamp ++ " B"
        brought = maybe Map.empty (\(g, _, name) -> Map.singleton g (name, [nullUUID])) gesture
        withIt  = Map.union before brought
        -- A link to a folder that is no outfit stays through every Wear and Save.
        others  = Map.filterWithKey (\t _ -> not (isOutfitFolder index t)) names
        linkTo fid title = Map.insert fid (title, [nullUUID]) others
        -- The Wear of B takes the gesture off, because B lacks it. When its link is still there, it goes here.
        gestureOff :: IO ()
        gestureOff = forM_ gesture $ \(g, _, name) -> do
          (_, now) <- orStop ("nobody could see if the gesture " ++ show name ++ " is still in the outfit")
                        =<< fewLooks wornNow (const True)
          forM_ (maybe [] snd (Map.lookup g (linksOf 24 cof now))) $ \link -> do
            off <- withCofWrite (aisRemoveCofLink ais cap me cof link)
            case off of
              DelOk _ -> outfitSay ("gesture: its link " ++ short link ++ " is off again") >> cofResync inv me cof
              _       -> wrong ("the link " ++ uuidToString link ++ " to the gesture " ++ show name ++ " did not come off")
        -- The folder links lead where they led at the beginning. Of all the others only those to the test outfits go.
        nameBack :: [LLUUID] -> IO ()
        nameBack ours = withCofWrite $ do
          now <- either (const []) snd <$> fewLooks (fetchSettledFolderR cap me cof) (const True)
          let nameIt fid title = aisNameOutfit ais cap me cof (`elem` ours) fid title now
          if Map.null names then nameIt nullUUID Nothing
          else forM_ (Map.toList names) $ \(t, (title, _)) -> nameIt t (Just title)

    -- The numbers for inTime: about when these steps begin on a day twice as slow as a good one, and 20 to 30 s more.
    part $ do
      a <- newOutfit titleA
      look "after save A" before (linkTo a titleA)
      inTime 50 "test outfit B was not saved"
      b <- newOutfit titleB
      look "after save B" before (linkTo b titleB)
      part $ do
        forM_ gesture $ \(g, invType, name) -> orStop "test outfit A did not take the gesture"
                                               =<< aisAddLinks ais a [NewLink g invType name ""]
        _ <- holds "list B before wear A" b (once before)
        wear "A" a 75 withIt (linkTo a titleA)
      part (wear "B" b 110 before (linkTo b titleB))
      part gestureOff
      _ <- holds "list A after wear B" a (once withIt)
      inTime 150 "nothing was saved into test outfit A"
      _ <- save titleA (OS.SaveInto a)
      look "after save into A" before (linkTo a titleA)
      _ <- holds "list A after save into A" a (once before)
      void (holds "list B after save into A" b (once before))

    ours <- reverse <$> readIORef made
    unless (null ours) $ do
      part (nameBack (map fst ours))
      forM_ ours $ \(fid, title) ->
        try (throwAway fid title 0) >>= either (\e -> wrong (told e ++ "; look in My Outfits for " ++ show title ++ ", folder "
                                                             ++ uuidToString fid)) pure
      part (look "after clean-up" before (Map.union others (once names)))
  bad <- reverse <$> readIORef wrongs
  outfitSay (if null bad then "round PASS" else "round FAIL: " ++ intercalate "; " bad)
  pure (null bad)

-- | Exactly one inventory item with this name (deduplicated by item id), else Nothing.
findItem :: LiveCtx -> T.Text -> IO (Maybe LLUUID)
findItem ctx nm = do
  nodes <- readIORef (invNodes (lcInv ctx))
  let s = T.unpack nm
      hits = Set.toList (Set.fromList [ ieItemId e | es <- Map.elems nodes, e@InvEntryItem{} <- es
                                                   , ieName e == s ])
  pure $ case hits of
    [iid] -> uuidFromString iid
    _     -> Nothing

-- | Our avatar; Nothing when absent or seated on an object (then its place counts from the seat).
selfObject :: LiveCtx -> IO (Maybe SceneObject)
selfObject ctx = do
  lid <- sceneFindByUUID (lcAgentId ctx)
  if lid == 0 then pure Nothing else do
    mo <- sceneGetObject lid
    pure $ case cToSceneObject <$> mo of
      Just o | soParentID o == 0 -> Just o
      _                          -> Nothing

-- | Its region position.
selfPos :: LiveCtx -> IO (Maybe (Float, Float, Float))
selfPos ctx = fmap (\o -> (soPosX o, soPosY o, soPosZ o)) <$> selfObject ctx

-- | Where its nose points, in radians.
facing :: SceneObject -> Maybe Float
facing o = headingOf (soRotX o) (soRotY o) (soRotZ o) (soRotW o)

-- | The [LIVE-POS] line. The server's place of an avatar on its feet is the middle of its size, so the floor is half
-- the size below. "root" = how far the drawn root stands from that place because of the avatar's height numbers.
whereAmI :: LiveCtx -> Double -> RS -> SceneObject -> IO RS
whereAmI ctx now st o = do
  ground <- lcGroundAt ctx (soPosX o) (soPosY o)
  lift <- Map.lookup (lcAgentId ctx) <$> readIORef (lcLift ctx)
  let floorZ = soPosZ o - soScaleZ o / 2
      m v = showFFloat (Just 3) (v :: Float) ""
  say $ "[LIVE-POS] at " ++ unwords (map m [soPosX o, soPosY o, soPosZ o]) ++ " size " ++ m (soScaleZ o)
     ++ " parent " ++ show (soParentID o) ++ " turned " ++ maybe "?" (m . (* (180 / pi))) (facing o)
     ++ " | floor " ++ m floorZ ++ " ground " ++ maybe "?" m ground
     ++ " | lift " ++ maybe "none yet" show lift ++ " root " ++ m (rootDz (rootOnSeat (soParentID o)) (soScaleZ o) lift)
  okStep now st { rsFloor = Just (fromMaybe floorZ (rsFloor st)) }

-- | Root prims within 5 m of a point. The engine query returns the FIRST n in range, not the
-- nearest n (OpenGirl.hs objectsRaw cap note), so the cap is wide: 2048.
nearbyRoots :: (Float, Float, Float) -> IO [SceneObject]
nearbyRoots (x, y, z) = allocaBytes (maxN * cSceneObjectSize) $ \buf -> do
  n <- sceneGetNearbyObjects x y z 5 buf (fromIntegral maxN)
  os <- mapM (fmap cToSceneObject . peekElemOff buf) [0 .. fromIntegral n - 1]
  pure [ o | o <- os, soParentID o == 0, soPCode o == 9 ]
  where maxN = 2048 :: Int

fetchWorker :: String -> LLUUID -> LLUUID -> IO ()
fetchWorker url iid agent = do
  res <- try (fetchItem url iid agent) :: IO (Either SomeException (Maybe Item))
  ev <- case res of
    Right (Just it) -> do
      it' <- evaluate it
      pure $! EvFetched (Just it')
    _ -> pure $! EvFetched Nothing
  atomicModifyIORef' lsInbox (\xs -> (ev : xs, ()))

fetchItem :: String -> LLUUID -> LLUUID -> IO (Maybe Item)
fetchItem url iid agent = do
  mgr <- HC.newManager TLS.tlsManagerSettings
  req0 <- HC.parseRequest url
  let body = BS8.pack $ concat
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<llsd><map><key>items</key><array><map>"
        , "<key>item_id</key><uuid>", uuidToString iid, "</uuid>"
        , "<key>owner_id</key><uuid>", uuidToString agent, "</uuid>"
        , "</map></array></map></llsd>\n" ]
      req = req0 { HC.method = "POST"
                 , HC.requestBody = HC.RequestBodyBS body
                 , HC.requestHeaders = [ ("Content-Type", "application/llsd+xml")
                                       , ("Accept", "application/llsd+xml") ]
                 , HC.responseTimeout = HC.responseTimeoutMicro (30 * 1000000) }
  resp <- httpLbsCaptured req mgr
  let status = HT.statusCode (HC.responseStatus resp)
  if status < 200 || status >= 300 then pure Nothing else
    case deserialize (stripXmlDecl (LBS.toStrict (HC.responseBody resp))) of
      Left _     -> pure Nothing
      Right llsd -> pure (firstItem iid llsd)

firstItem :: LLUUID -> LLSD -> Maybe Item
firstItem iid (LLSDMap m) = case Map.lookup "items" m of
  Just (LLSDArray v) | not (V.null v) -> case toItem (V.head v) of
    Just it | itItem it == iid, itItem it /= nullUUID -> Just it
    _ -> Nothing
  _ -> Nothing
firstItem _ _ = Nothing

toItem :: LLSD -> Maybe Item
toItem (LLSDMap m) = Just Item
  { itItem      = u "item_id" m
  , itFolder    = u "parent_id" m
  , itCreator   = u "creator_id" perms
  , itOwner     = u "owner_id" perms
  , itGroup     = u "group_id" perms
  , itBase      = w "base_mask" perms
  , itOwnerM    = w "owner_mask" perms
  , itGroupM    = w "group_mask" perms
  , itEvery     = w "everyone_mask" perms
  , itNext      = w "next_owner_mask" perms
  , itType      = i "type" m
  , itInvType   = i "inv_type" m
  , itFlags     = w "flags" m
  , itSaleType  = fromIntegral (i "sale_type" sale)
  , itSalePrice = i "sale_price" sale
  , itName      = s "name"
  , itDesc      = s "desc"
  , itCreated   = i "created_at" m
  }
  where
    sub k = case Map.lookup k m of
      Just (LLSDMap x) -> x
      _                -> Map.empty
    perms = sub "permissions"
    sale  = sub "sale_info"
    u k mm = asUUID (Map.findWithDefault LLSDUndefined k mm)
    i k mm = asInteger (Map.findWithDefault (LLSDInteger 0) k mm)
    w k mm = fromIntegral (i k mm) :: Word32
    s k = T.pack (asString (Map.findWithDefault (LLSDString "") k m))
toItem _ = Nothing

-- | RezObject (Low 293, Zerocoded; public message template, sha8 FC165E5C, :6560-6605).
sendRezObject :: UdpConfig -> Item -> (Float, Float, Float) -> (Float, Float, Float) -> IO ()
sendRezObject cfg it start end = do
  sq <- nextSeq cfg
  let ub (LLUUID b) = BS.unpack b
      u32 :: Word32 -> [Word8]
      u32 x = [ fromIntegral (x `shiftR` k) | k <- [0, 8, 16, 24] ]
      u32be :: Word32 -> [Word8]
      u32be x = [ fromIntegral (x `shiftR` k) | k <- [24, 16, 8, 0] ]
      i32 :: Int32 -> [Word8]
      i32 = u32 . fromIntegral
      v3 (a, b, c) = concatMap (u32 . castFloatToWord32) [a, b, c]
      var1 t = let b = BS.unpack (BS.take 254 (TE.encodeUtf8 t)) ++ [0] in fromIntegral (length b) : b
      nul = replicate 16 0 :: [Word8]
      copyable = itOwnerM it .&. 0x8000 /= 0       -- PERM_COPY: a no-copy item leaves inventory
      body = concat
        [ [0xFF, 0xFF, 0x01, 0x25]                                   -- Low 293 RezObject
        , ub (ucAgentId cfg), ub (ucSessionId cfg), nul              -- AgentData (GroupID null)
        , nul, [1], v3 start, v3 end, nul                            -- FromTaskID, BypassRaycast, rays
        , [0], [0], [if copyable then 0 else 1]                      -- EndIsIntersection, Selected, Remove
        , u32 (itFlags it), u32 (itGroupM it), u32 (itEvery it), u32 (itNext it)
        , ub (itItem it), ub (itFolder it), ub (itCreator it), ub (itOwner it), ub (itGroup it)
        , u32 (itBase it), u32 (itOwnerM it), u32 (itGroupM it), u32 (itEvery it), u32 (itNext it)
        , [0], nul                                                   -- GroupOwned, TransactionID
        , [fromIntegral (itType it)], [fromIntegral (itInvType it)]
        , u32 (itFlags it), [itSaleType it], i32 (itSalePrice it)
        , var1 (itName it), var1 (itDesc it), i32 (itCreated it), u32 0 ]   -- CRC 0
      raw = BS.pack ([0x40] ++ u32be sq ++ [0] ++ body)               -- LL_RELIABLE_FLAG
  sock <- readIORef (ucSocketRef cfg)
  _ <- udpSendSafe "liveRez" sock (setZeroCodingFlag (zeroCodeEncode raw))
  pure ()
#endif
