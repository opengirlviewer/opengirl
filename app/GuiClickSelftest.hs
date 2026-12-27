{-# LANGUAGE OverloadedStrings #-}
-- | gui-click-selftest (lane-GUI, 2026-12-21): a click does what the button under it says.
--
-- The real panels are rendered on a real GUIState, a button is found by the text on it (never by its number), and its
-- click goes through the two passes one frame makes: Panels.processUIEvents, then EventHandlers.handleUIEvents. The
-- ViewerActions stub records; no renderer, socket or login is used.
--
--   A  Friends: the All / [Online] filter only filters (it could end the friendship in row 51), and Remove on row 51
--      removes that friend after its second click, which counts only once the person could read the question; a
--      friend who logs on between the drawing and the click changes nothing about who is hit.
--   P  Money: Cancel is the first button of the Pay window in every state; a quick amount above L$50 asks first; Grant
--      on a script's "take L$" asks again, with the object and its owner; a button that costs L$ counts only after
--      0.7 s on screen with what it pays now, a freeze is no reading time, and until then it is greyed.
--   B  Joining a group: the group's own reply (Low 352, a whole UDP packet through the real handlePacket) gives its
--      fee; a Join Group click asks first, in Group Search and in Search; only the button that names the fee joins,
--      only 0.7 s after it was first drawn, and never on the line of Cancel and Try again.
--   W  IM pop-outs: the window's id is the conversation: not the unread count, the name, or the place in the list.
--   D  Groups: every button of every row acts on the group drawn on that row, with and without a search text; the
--      member, role, title and notice replies (Low 367, 372, 376, 59) are read as the public template lays them out.
--   IDS every window open at once, every list long: no two different widgets of a frame may answer to one id. The
--      overlaps known today are listed in 'knownOverlaps'; a new one fails, and so does a listed one that is gone.
--      NEG: --ids-neg gives the filter button the id of a Remove button, as it was, and must FAIL.
module Main where

import qualified OpenGirl.Env
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.Bits (shiftR)
import Data.IORef
import Data.List (intercalate, isPrefixOf, nub)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Data.Word (Word32)
import GHC.Clock (getMonotonicTime)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive,
                         withCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Timeout (timeout)

import LLCommon.UUID (LLUUID, nullUUID, uuidBytes, uuidFromString, uuidToString)
import Viewer.GUI.AreaSearch (AreaSearchState (..), SearchResult (..), newAreaSearchState)
import qualified Viewer.GUI.EventHandlers as EH
import Viewer.GUI.ChatPanel (renderGroupChatPanel)
import Viewer.GUI.EventSearch (EventSearchResult (..), EventSearchState (..))
import Viewer.GUI.GroupSearch (GroupSearchResult (..), GroupSearchState (..), renderGroupSearch)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState
import Viewer.GUI.Panels (PanelContext (..), processUIEvents, renderAllPanels, renderFriends)
import Viewer.GUI.PlacesSearch (PlacesSearchResult (..), PlacesSearchState (..))
import Viewer.GUI.UnifiedSearch (renderUnifiedSearch)
import qualified Viewer.PayPrice as PayPrice
import qualified Viewer.GUI.WidgetIds as W
import qualified Viewer.ScriptPermissions as SP
import Viewer.Terrain (newTerrainState)
import Viewer.UIFFI (setInputBuf)
import Viewer.UITypes
import Viewer.UdpCircuit (UdpConfig (..), handlePacket, newUdpConfig, sendInstantMessage, sendPayAvatar, sendPayObject)

-- ---------------------------------------------------------------------------------------------------------------
-- Tally, ids, clicks

data Tally = Tally (IORef Int) (IORef Int)

check :: Tally -> String -> Bool -> IO ()
check (Tally p f) what ok = do
  modifyIORef' (if ok then p else f) (+ 1)
  putStrLn ((if ok then "ok   " else "FAIL ") ++ what)

-- | The n-th id of a family, as the panels hold it.
uid :: Int -> Int -> String
uid family n = pad 8 family ++ "-0000-4000-8000-" ++ pad 12 n
  where pad k v = let h = showHex v "" in replicate (k - length h) '0' ++ h

uuidOf :: String -> LLUUID
uuidOf s = maybe (error ("test id is not a UUID: " ++ s)) id (uuidFromString s)

-- | What the engine reports for a use of the widget. Different kinds never meet in a handler.
data Kind = KClick | KSlide | KCheck | KCombo | KMenu | KTab | KText | KSplit | KMap | KTree
  deriving (Eq, Ord, Show)

-- | (kind, id, text on it) of a widget the person can use.
widget :: UICmd -> Maybe (Kind, Word32, T.Text)
widget c = case c of
  BeginWindowClose i t             -> Just (KClick, i, "X " <> t)
  Button i t                       -> Just (KClick, i, t)
  ButtonToolbar i t _              -> Just (KClick, i, t)
  ButtonRow i t                    -> Just (KClick, i, t)
  ListRow i t _                    -> Just (KClick, i, t)
  ButtonCompact i t                -> Just (KClick, i, t)
  ButtonWrap i t                   -> Just (KClick, i, t)
  ButtonWaiting i t _              -> Just (KClick, i, t)
  ColorButtonWrap i t _ _ _        -> Just (KClick, i, t)
  TextButton i t _ _ _             -> Just (KClick, i, t)
  ButtonSized i t _ _              -> Just (KClick, i, t)
  ColorButton i t _ _ _            -> Just (KClick, i, t)
  ColorButtonSized i t _ _ _ _ _   -> Just (KClick, i, t)
  ColorButtonSizedTxt i t _ _ _ _ _ _ _ _ -> Just (KClick, i, t)
  Kit op i t _ _ _
    | i == 0                       -> Nothing
    | op == KitSearchField         -> Just (KText, i, t)
    | op == KitShapeSlider         -> Just (KSlide, i, t)
    | otherwise                    -> Just (KClick, i, t)
  SliderFloat i t _ _ _            -> Just (KSlide, i, t)
  SliderFloatDb i t _ _ _          -> Just (KSlide, i, t)
  SliderFloatInt i t _ _ _         -> Just (KSlide, i, t)
  Checkbox i t _                   -> Just (KCheck, i, t)
  ComboBegin i t _                 -> Just (KCombo, i, t)
  ComboBeginPreview i t _          -> Just (KCombo, i, t)
  MenuItem i t _                   -> Just (KMenu, i, t)
  TabItem i t _                    -> Just (KTab, i, t)
  TabItemClosable i t _            -> Just (KTab, i, t)
  InputText i t                    -> Just (KText, i, t)
  InputTextMulti i t _             -> Just (KText, i, t)
  InputTextChat i t _              -> Just (KText, i, t)
  InputTextPersist i t _           -> Just (KText, i, t)
  InputPassword i t _              -> Just (KText, i, t)
  HSplitter i _ _                  -> Just (KSplit, i, "")
  VSplitter i _ _                  -> Just (KSplit, i, "")
  MapClickArea i _ _               -> Just (KMap, i, "")
  TreePush i t                     -> Just (KTree, i, t)
  _                                -> Nothing

-- | The ids of the buttons whose text starts so.
buttonsWith :: T.Text -> [UICmd] -> [Word32]
buttonsWith pre cmds = [i | Just (KClick, i, t) <- map widget cmds, pre `T.isPrefixOf` t]

data Rig = Rig { rGs :: GUIState, rVa :: EH.ViewerActions, rDid :: IORef [String] }

newRig :: IO Rig
newRig = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  did <- newIORef []
  let note what u = modifyIORef' did (++ [what ++ " " ++ uuidToString u])
      va = EH.ViewerActions
        { EH.vaRemoveFriend = note "remove"
        , EH.vaJoinGroup = note "join"
        , EH.vaRequestGroupProfile = note "groupinfo"
        , EH.vaRequestGroupMembers = note "members"
        , EH.vaActivateGroup = note "activate"
        , EH.vaLeaveGroup = note "leave"
        , EH.vaRequestGroupNotices = note "notices"
        , EH.vaSendIM = \to _ _ _ dialog -> note ("im" ++ show dialog) to
        , EH.vaSendPay = \to person amount -> note ("pay " ++ show person ++ " " ++ show amount) to
        , EH.vaGrantScriptPerm = \task _ mask -> note ("grant " ++ show mask) task
        }
  pure (Rig gs va did)

-- | One frame's event handling, the way the viewer does it (UIEventDispatch).
frame :: Rig -> [UIEvent] -> IO ()
frame r evs = do
  processUIEvents (rGs r) evs
  EH.handleUIEvents (rGs r) (rVa r) "Synthetic" "Tester" evs

-- | Click the one button whose text starts so, in what is drawn now. Nothing = clicked; Just = why not.
clickOn :: Rig -> (GUIState -> IO [UICmd]) -> T.Text -> IO (Maybe String)
clickOn r render label = do
  cmds <- render (rGs r)
  case nub (buttonsWith label cmds) of
    [i] -> do
      res <- try (frame r [ButtonClicked i]) :: IO (Either SomeException ())
      pure (either (\e -> Just ("the click on \"" ++ T.unpack label ++ "\" threw: " ++ take 120 (show e))) (const Nothing) res)
    []  -> pure (Just ("no button \"" ++ T.unpack label ++ "\""))
    is  -> pure (Just (show (length is) ++ " buttons \"" ++ T.unpack label ++ "\""))

-- ---------------------------------------------------------------------------------------------------------------
-- A. Friends

friends :: Int -> Int -> Map.Map String FriendInfo
friends online offline = Map.fromList
  [ (uid 0xF1 n, FriendInfo ("Friend " <> T.pack (show n)) (n <= online) 0 0) | n <- [1 .. online + offline] ]

friendsSection :: Tally -> IO ()
friendsSection t = do
  forM_ [("51 friends offline", 0, 51, 4), ("60 friends online", 60, 0, 2), ("60 friends online, 6 clicks", 60, 0, 6)
        , ("20 online, 120 offline", 20, 120, 8)] $ \(what, on, off, clicks) -> do
    r <- newRig
    writeIORef (gsFriends (rGs r)) (friends on off)
    outcomes <- forM [1 .. clicks :: Int] $ \n -> do
      before <- readIORef (gsFriendsOnlineOnly (rGs r))
      err <- clickOn r renderFriends (if before then "[Online]" else "All")
      after <- readIORef (gsFriendsOnlineOnly (rGs r))
      pure (n, err, before /= after)
    did <- readIORef (rDid r)
    left <- Map.size <$> readIORef (gsFriends (rGs r))
    check t ("A1 " ++ what ++ ": " ++ show clicks ++ " clicks on the filter remove nobody; got " ++ show did)
      (null did && left == on + off)
    check t ("A2 " ++ what ++ ": every click switches the filter once") (and [e == Nothing && moved | (_, e, moved) <- outcomes])
  r <- newRig
  writeIORef (gsFriends (rGs r)) (friends 0 60)
  e1 <- clickOn r renderFriends "Remove##fr50"
  armed <- readIORef (rDid r)
  readTime
  e2 <- clickOn r renderFriends "Sure? Remove"
  did <- readIORef (rDid r)
  filterOn <- readIORef (gsFriendsOnlineOnly (rGs r))
  check t ("A3 Remove on row 51 asks once more, then removes that friend; got " ++ show (e1, armed, e2, did))
    (e1 == Nothing && null armed && e2 == Nothing && did == ["remove " ++ uid 0xF1 51] && not filterOn)
  r4 <- newRig
  writeIORef (gsFriends (rGs r4)) (friends 0 60)
  e3 <- clickOn r4 renderFriends "Remove##fr50"
  e4 <- clickOn r4 renderFriends "Sure? Remove"
  did4 <- readIORef (rDid r4)
  check t ("A4 a double click on Remove removes nobody; got " ++ show (e3, e4, did4)) (e3 == Nothing && e4 == Nothing && null did4)
  r5 <- newRig
  writeIORef (gsFriends (rGs r5)) (friends 0 60)
  drawn <- buttonsWith "Remove##fr50" <$> renderFriends (rGs r5)
  modifyIORef' (gsFriends (rGs r5)) (Map.adjust (\fi -> fi { fiOnline = True }) (uid 0xF1 60))
  frame r5 (map ButtonClicked drawn)
  readTime
  e5 <- clickOn r5 renderFriends "Sure? Remove"
  did5 <- readIORef (rDid r5)
  check t ("A5 a friend logs on between the drawing and the click: the person drawn there is removed; got " ++ show (length drawn, e5, did5))
    (length drawn == 1 && did5 == ["remove " ++ uid 0xF1 51])

-- | The time a person needs to read a question.
readTime :: IO ()
readTime = threadDelay 800000

-- | A person looks at a window for a moment while the viewer draws it: ten frames, 0.1 s apart.
watch :: Rig -> (GUIState -> IO [UICmd]) -> IO ()
watch r render = forM_ [1 .. 10 :: Int] $ \_ -> render (rGs r) >> threadDelay 100000

-- ---------------------------------------------------------------------------------------------------------------
-- P. Money

-- | The commands of the window whose title ends so, out of the whole frame.
window :: T.Text -> GUIState -> IO [UICmd]
window end gs = go <$> renderAllPanels gs (emptyCtx Nothing)
  where
    opens c = case c of
      BeginWindow title        -> end `T.isSuffixOf` title
      BeginWindowClose _ title -> end `T.isSuffixOf` title
      _                        -> False
    go cmds = case break opens cmds of
      (_, [])    -> []
      (_, w : r) -> w : takeWhile (not . isEnd) r
    isEnd c = case c of { EndWindow -> True; _ -> False }

-- | The first button a window offers after the X in its title.
firstButton :: [UICmd] -> Maybe T.Text
firstButton cmds = case [ l | Just (KClick, _, l) <- map widget cmds, not ("X " `T.isPrefixOf` l) ] of
  (l : _) -> Just (T.takeWhile (/= '#') l)
  []      -> Nothing

texts :: [UICmd] -> T.Text
texts cmds = T.unwords ([ s | UIText s <- cmds ] ++ [ s | ColorText s _ _ _ <- cmds ])

-- | [GCPANEL] The Group Chat panel, one click per button, with a hundred people nearby (its buttons had their numbers).
groupChatSection :: Tally -> IO ()
groupChatSection t = do
  r <- newRig
  let gs = rGs r
      club = raw (uid 0x61 1)
  writeIORef (gsNearby gs) [ NearbyAvatar (T.pack (uid 0xA1 n)) (T.pack ("Avatar " ++ show n)) 1 2 3 | n <- [1 .. 100] ]
  guiAddGroupIMMessage gs club "Avatar 1" "hello" False
  guiAddGroupChatSession gs club "Club"
  guiGroupChatAgentEnter gs club (T.pack (uid 0xA1 1)) "Avatar 1"
  -- "Clear" only asks; the yes is a button of its own.
  asked <- clickOn r (renderGroupChatPanel (const [])) "Clear"
  kept <- maybe False (not . Seq.null . isMessages) . Map.lookup club <$> readIORef (gsIMSessions gs)
  forM_ [ ("Clear them", \s -> asked == Nothing && kept && maybe False (Seq.null . isMessages) s)
        , ("Mute", maybe False isMuted), ("Pop Out", maybe False isWindowOpen)
        , ("People", const True), ("Mute##pm", const True) ] $ \(label, done) -> do
    why <- clickOn r (renderGroupChatPanel (const [])) label
    sessions <- readIORef (gsIMSessions gs)
    check t ("GC the panel's " ++ T.unpack label ++ maybe "" (": " ++) why)
      (why == Nothing && done (Map.lookup club sessions) && all (== club) (Map.keys sessions))
  silent <- maybe 0 (Set.size . gcMutedParticipants) . Map.lookup club <$> readIORef (gsGroupChatSessions gs)
  check t "GC the person's Mute reached the list" (silent == 1)
  close <- (\cmds -> [ i | ButtonWrap i "X" <- cmds ]) <$> renderGroupChatPanel (const []) gs
  frame r (map ButtonClicked close)
  left <- Map.size <$> readIORef (gsIMSessions gs)
  check t ("GC the panel's X; got " ++ show (length close, left)) ((length close, left) == (1, 0))

moneySection :: Tally -> IO ()
moneySection t = do
  let person = uid 0xA1 1
      object = uid 0xA2 1
      pay = window "##hs_pay"
      openPerson = do { r <- newRig; guiOpenPayDialog (rGs r) (uuidOf person) "Ann Example" True; pure r }
  -- P1: Cancel first, whatever the window shows.
  r1 <- openPerson
  c1 <- firstButton <$> pay (rGs r1)
  r2 <- newRig
  guiOpenPayDialog (rGs r2) (uuidOf object) "Vendor" False
  c2 <- firstButton <$> pay (rGs r2)
  took <- guiApplyPayPrice (rGs r2) (PayPrice.PayPrice (uuidOf object) (-2) [20, 40, 60, 80])
  c3 <- firstButton <$> pay (rGs r2)
  check t ("P1 Cancel is the first button: person, object waiting for prices, prices in; got " ++ show (c1, c2, took, c3))
    (took && all (== Just "Cancel") [c1, c2, c3])
  -- P2: a big quick amount asks; a yes in the same instant is not an answer; a yes later pays that amount, once.
  watch r1 pay
  e1 <- clickOn r1 pay "L$100"
  asked <- readIORef (rDid r1)
  c4 <- firstButton <$> pay (rGs r1)
  e2 <- clickOn r1 pay "Yes, pay L$100"
  atOnce <- readIORef (rDid r1)
  watch r1 pay
  e3 <- clickOn r1 pay "Yes, pay L$100"
  did1 <- readIORef (rDid r1)
  closed <- null <$> pay (rGs r1)
  check t ("P2 L$100 asks before it is paid; got " ++ show (e1, asked, c4)) (e1 == Nothing && null asked && c4 == Just "Cancel")
  check t ("P3 a yes in the same instant pays nothing; got " ++ show (e2, atOnce)) (e2 == Nothing && null atOnce)
  check t ("P4 yes pays that person L$100 once and closes; got " ++ show (e3, did1, closed))
    (e3 == Nothing && did1 == ["pay True 100 " ++ person] && closed)
  -- P5: Cancel on the question; P6: a small amount needs one click.
  r5 <- openPerson
  watch r5 pay
  e5 <- clickOn r5 pay "L$500"
  watch r5 pay
  e5c <- clickOn r5 pay "Cancel"
  did5 <- readIORef (rDid r5)
  closed5 <- null <$> pay (rGs r5)
  check t ("P5 Cancel on the L$500 question pays nothing and closes; got " ++ show (e5, e5c, did5, closed5))
    (e5 == Nothing && e5c == Nothing && null did5 && closed5)
  r6 <- openPerson
  watch r6 pay
  small <- buttonsExact "L$10" <$> pay (rGs r6)
  frame r6 (concat [ [ButtonClicked i, ButtonClicked i] | i <- small ])   -- both halves of a double click in one frame
  did6 <- readIORef (rDid r6)
  check t ("P6 L$10 is paid with one click, once; got " ++ show (small, did6)) (length small == 1 && did6 == ["pay True 10 " ++ person])
  -- P7..P10: a script asks to take L$ (0x2), through the toast the viewer makes.
  let debit = window "##hs_debitask"
      ask mask = do
        r <- newRig
        _ <- guiAddQuestionToast (rGs r) "Script Permission" (T.pack (SP.scriptPermPromptBody "Vendor" "Bob Example" mask))
               ("Grant", "Deny")
               (SP.encodeScriptPermPayload (raw object) (raw (uid 0xA3 1)) mask <> "Vendor\0Bob Example") 120
        pure r
      whole r = renderAllPanels (rGs r) (emptyCtx Nothing)
      grantToast r = clickOn r (const (whole r)) "Grant"
  r7 <- ask 0x2
  g1 <- grantToast r7
  granted <- readIORef (rDid r7)
  q <- debit (rGs r7)
  check t ("P7 Grant on \"take L$\" grants nothing yet; got " ++ show (g1, granted)) (g1 == Nothing && null granted)
  check t ("P8 the second question names the owner before the object (its name could hold a false owner), Cancel first; got " ++ show (texts q, firstButton q))
    ("Vendor" `T.isInfixOf` snd (T.breakOn "Owner: \"Bob Example\"" (texts q)) && firstButton q == Just "Cancel")
  y1 <- clickOn r7 debit "Yes, let it take L$"
  early <- readIORef (rDid r7)
  watch r7 debit
  y2 <- clickOn r7 debit "Yes, let it take L$"
  late <- readIORef (rDid r7)
  check t ("P9 a yes in the same instant grants nothing, a yes after reading grants; got " ++ show (y1, early, y2, late))
    (y1 == Nothing && null early && y2 == Nothing && late == ["grant 2 " ++ object])
  r8 <- ask 0x2
  _ <- grantToast r8
  readTime
  n1 <- clickOn r8 debit "Cancel"
  did8 <- readIORef (rDid r8)
  gone <- null <$> debit (rGs r8)
  still <- length <$> readIORef (gsToasts (rGs r8))
  check t ("P10 Cancel grants nothing and leaves the toast; got " ++ show (n1, did8, gone, still))
    (n1 == Nothing && null did8 && gone && still == 1)
  r9 <- ask 0x10
  _ <- grantToast r9
  did9 <- readIORef (rDid r9)
  check t ("P11 a permission that takes no L$ is granted with one click; got " ++ show did9) (did9 == ["grant 16 " ++ object])
  -- P12: the double click that opens the Pay window lands on a button that was not there before.
  r12 <- openPerson
  _ <- pay (rGs r12)
  e12 <- clickExact r12 pay "L$10"
  did12 <- readIORef (rDid r12)
  check t ("P12 a click on a quick amount that just appeared pays nothing; got " ++ show (e12, did12)) (e12 == Nothing && null did12)
  -- P13: the amount under the pointer changes: typed, and filled in by the object.
  r13 <- openPerson
  _ <- pay (rGs r13)
  setInputBuf 17050 "25"
  watch r13 pay
  setInputBuf 17050 "250"
  e13 <- clickOn r13 pay "Pay L$250"
  did13 <- readIORef (rDid r13)
  watch r13 pay
  e13b <- clickOn r13 pay "Pay L$250"
  did13b <- readIORef (rDid r13)
  check t ("P13 a changed amount starts the 0.7 s again, then pays once; got " ++ show (e13, did13, e13b, did13b))
    (e13 == Nothing && null did13 && e13b == Nothing && did13b == ["pay True 250 " ++ person])
  r14 <- newRig
  guiOpenPayDialog (rGs r14) (uuidOf object) "Vendor" False
  watch r14 pay
  _ <- guiApplyPayPrice (rGs r14) (PayPrice.PayPrice (uuidOf object) 40 [-1, -1, -1, -1])
  e14 <- clickOn r14 pay "Pay L$40"
  did14 <- readIORef (rDid r14)
  watch r14 pay
  e14b <- clickOn r14 pay "Pay L$40"
  did14b <- readIORef (rDid r14)
  check t ("P14 an amount the object just filled in pays nothing at once, then once; got " ++ show (e14, did14, e14b, did14b))
    (e14 == Nothing && null did14 && e14b == Nothing && did14b == ["pay False 40 " ++ object])
  -- P15, P16: a freeze inside a double click, before the first frame with the question and right after it.
  let freeze = threadDelay 1000000
      frozen start render yes = forM [False, True] $ \drawnFirst -> do
        r <- start
        when drawnFirst $ () <$ render (rGs r)
        freeze
        e <- clickOn r render yes
        (,) e <$> readIORef (rDid r)
  p15 <- frozen (do { r <- openPerson; watch r pay; _ <- clickOn r pay "L$100"; pure r }) pay "Yes, pay L$100"
  check t ("P15 a freeze inside a double click pays nothing; got " ++ show p15) (p15 == [(Nothing, []), (Nothing, [])])
  p16 <- frozen (do { r <- ask 0x2; _ <- grantToast r; pure r }) debit "Yes, let it take L$"
  check t ("P16 a freeze inside a double click grants nothing; got " ++ show p16) (p16 == [(Nothing, []), (Nothing, [])])
  -- P17: what the engine is told: f[1] = 1 on a uiButton is a greyed one.
  r17 <- openPerson
  let greyed cmds = [ f1 == 1 | c <- cmds, Just (KClick, i, _) <- [widget c], i /= 17001, i >= 17000, i < 17015, let (_, f1, _, _) = crF (cmdToRaw c) ]
  new17 <- greyed <$> pay (rGs r17)
  watch r17 pay
  old17 <- greyed <$> pay (rGs r17)
  check t ("P17 the paying buttons are greyed until they count; got " ++ show (new17, old17))
    (length new17 == 5 && and new17 && length old17 == 5 && not (or old17))
  -- P18, P19: what a payment says in the bytes that go out. The packet: 10 bytes of head (the message number last), agent, session and
  -- payer (16 each), the receiver (16), flags (1), the amount (4), two permission bytes, the type (4).
  withWire $ \cfg received -> do
    let says pkt = (BS.take 4 (BS.drop 6 pkt), BS.take 16 (BS.drop 58 pkt), BS.take 4 (BS.drop 75 pkt), BS.take 4 (BS.drop 81 pkt))
        payment to amount kind = Just (BS.pack [0xFF, 0xFF, 0x01, 0x37], raw to, le32 amount, le32 kind)
    sendPayObject cfg (uuidOf object) 25 ""
    toObject <- fmap says <$> received
    check t ("P18 L$25 to an object goes out as type 5008, to that object; got " ++ show toObject) (toObject == payment object 25 5008)
    sendPayAvatar cfg (uuidOf person) 250 ""
    toPerson <- fmap says <$> received
    check t ("P19 L$250 to a person goes out as type 5001, to that person; got " ++ show toPerson) (toPerson == payment person 250 5001)

-- ---------------------------------------------------------------------------------------------------------------
-- W. IM pop-outs

-- | What ImGui makes the window's id from: the text from the last "###", else all of it. A title has 127 bytes.
imguiId :: T.Text -> BS.ByteString
imguiId title = case [ i | i <- [BS.length sent - 3, BS.length sent - 4 .. 0], BS.take 3 (BS.drop i sent) == "###" ] of
  (i : _) -> BS.drop i sent
  []      -> sent
  where sent = BS.take 127 (TE.encodeUtf8 title)

-- | What ImGui shows of a title.
shownTitle :: T.Text -> T.Text
shownTitle = fst . T.breakOn "##" . TE.decodeUtf8Lenient . BS.take 127 . TE.encodeUtf8

popoutSection :: Tally -> IO ()
popoutSection t = do
  r <- newRig
  let gs = rGs r
      ann = raw (uid 0xC1 5)
      conv name unread = IMSession { isPartnerName = name, isMessages = Seq.empty, isScrollBottom = False, isUnread = unread
                                   , isGroup = False, isWindowOpen = True, isTyping = False, isOurTyping = False, isMuted = False }
      titles sessions = do
        writeIORef (gsIMSessions gs) (Map.fromList sessions)
        cmds <- renderAllPanels gs (emptyCtx Nothing)
        pure [ w | BeginWindowClose i w <- cmds, Just (_, W.IMClose) <- [W.imButtonAt (fromIntegral i)] ]
  modifyIORef' (gsPanelOpen gs) (Map.insert "IM" True)
  counts <- forM [0, 1, 2, 120] $ \n -> titles [(ann, conv "Ann Example" n)]
  check t ("W1 one window whatever the unread count; got " ++ show counts)
    (all ((== 1) . length) counts && length (nub (map (map imguiId) counts)) == 1)
  check t "W2 the count is still in the title" (map (map shownTitle) counts
    == [["Ann Example"], ["Ann Example (1)"], ["Ann Example (2)"], ["Ann Example (120)"]])
  shifted <- titles [(raw (uid 0xB1 1), conv "Earlier" 0), (ann, conv "Ann Example" 0)]
  check t ("W3 a conversation that sorts in front changes nothing; got " ++ show shifted)
    (map imguiId (concat (take 1 counts)) == map imguiId (drop 1 shifted))
  twins <- titles [(ann, conv "Ann Example" 0), (raw (uid 0xC1 6), conv "Ann Example" 1)]
  check t ("W4 two people with one name have two windows; got " ++ show twins) (length twins == 2 && length (nub (map imguiId twins)) == 2)
  forM_ ["A##B", "A###B", "Tail#", "Tail##", T.replicate 60 "\x65E5"] $ \name -> do
    odd1 <- titles [(ann, conv name 0), (raw (uid 0xC1 6), conv name 3)]
    let letters = T.filter (`notElem` ("# " :: String))
    check t ("W5 the name " ++ show (T.take 8 name) ++ ": two windows, the name and the count are readable; got " ++ show odd1)
      (length (nub (map imguiId odd1)) == 2 && map imguiId (take 1 odd1) == map imguiId (concat (take 1 counts))
        && all (\w -> T.take 5 (letters name) `T.isPrefixOf` letters (shownTitle w)) odd1
        && any (" (3)" `T.isSuffixOf`) (map shownTitle odd1))

-- | The ids of the buttons with exactly this text.
buttonsExact :: T.Text -> [UICmd] -> [Word32]
buttonsExact label cmds = nub [ i | Just (KClick, i, l) <- map widget cmds, l == label ]

-- | Click the button with exactly this text.
clickExact :: Rig -> (GUIState -> IO [UICmd]) -> T.Text -> IO (Maybe String)
clickExact r render label = do
  cmds <- render (rGs r)
  case buttonsExact label cmds of
    [i] -> frame r [ButtonClicked i] >> pure Nothing
    is  -> pure (Just (show (length is) ++ " buttons \"" ++ T.unpack label ++ "\""))

-- ---------------------------------------------------------------------------------------------------------------
-- Packets (public message template order)

-- | Flags 0, sequence number, no extra header, a Low message number, the body.
packet :: Word32 -> Word32 -> [BS.ByteString] -> BS.ByteString
packet sq msg body = BS.concat (BS.pack ([0] ++ be sq ++ [0, 0xFF, 0xFF] ++ drop 2 (be msg)) : body)
  where be w = [ fromIntegral (w `shiftR` k) | k <- [24, 16, 8, 0] ]

le32 :: Int -> BS.ByteString
le32 w = BS.pack [ fromIntegral (w `shiftR` k) | k <- [0, 8, 16, 24] ]

u8 :: Int -> BS.ByteString
u8 = BS.singleton . fromIntegral

-- | Variable 1 / Variable 2: the length with the closing NUL counted, the UTF-8 text, the NUL.
var1, var2 :: T.Text -> BS.ByteString
var1 s = let b = BS.snoc (TE.encodeUtf8 s) 0 in u8 (BS.length b) <> b
var2 s = let b = BS.snoc (TE.encodeUtf8 s) 0 in BS.take 2 (le32 (BS.length b)) <> b

-- | GroupProfileReply (Low 352).
profileReply :: String -> T.Text -> Int -> Bool -> BS.ByteString
profileReply gid name fee open = packet 1 352
  [ raw (uid 0xAA 1), raw gid, var1 name, var2 "A charter", u8 1, var1 "Member", BS.replicate 8 255, raw (uid 0x64 1)
  , raw (uid 0xA1 7), le32 fee, u8 (if open then 1 else 0), le32 0, le32 1234, le32 5, u8 1, u8 0, raw (uid 0x65 1) ]

withConfig :: (UdpConfig -> IO a) -> IO a
withConfig act = withWire (\cfg _ -> act cfg)

-- | The same, with what the simulator would receive next (Nothing = nothing came in half a second).
withWire :: (UdpConfig -> IO (Maybe BS.ByteString) -> IO a) -> IO a
withWire act = do
  terrain <- newTerrainState
  let udp = Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol
  bracket udp Socket.close $ \receiver -> bracket udp Socket.close $ \sock -> do
    Socket.bind receiver (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.getSocketName receiver >>= Socket.connect sock
    cfg <- newUdpConfig sock nullUUID nullUUID 0 terrain
    act cfg (timeout 500000 (SocketBS.recv receiver 4096))

-- ---------------------------------------------------------------------------------------------------------------
-- B. Joining a group

-- | The two places with a Join Group button, each with the test group as its selected result.
joinPlaces :: [(String, GUIState -> IO [UICmd])]
joinPlaces =
  [ ("Group Search", renderGroupSearch . gsGroupSearchSt)
  , ("Search > Groups", renderUnifiedSearch) ]

joinSection :: Tally -> IO ()
joinSection t = do
  let club = uid 0x61 1
      other = uid 0x61 2
      -- The production reader, then the production store: what the wiring does with a reply.
      deliver r cfg bytes = do
        writeIORef (ucOnGroupProfileReply cfg) $ \g name charter listed founder fee open money members roles ->
          guiSetGroupProfile (rGs r) (GroupProfileData (uuidToString g) (T.pack name) (T.pack charter) (uuidToString founder) ""
                                        members roles fee open listed money)
        handlePacket cfg bytes
      question r = renderAllPanels (rGs r) (emptyCtx Nothing)
      said cmds = [ x | UIText x <- cmds ]
  withConfig $ \cfg -> do
    seen <- newIORef []
    writeIORef (ucOnGroupProfileReply cfg) $ \g name charter _ founder fee open _ members roles ->
      modifyIORef' seen (++ [(uuidToString g, name, charter, uuidToString founder, (fee, open, members, roles))])
    handlePacket cfg (profileReply club "Club" 250 True)
    got <- readIORef seen
    check t ("B1 the profile reply reads as sent; got " ++ show got)
      (got == [(club, "Club", "A charter", uid 0xA1 7, (250, True, 1234, 5))])
    forM_ joinPlaces $ \(place, render) -> do
      let start = do
            r <- newRig
            let gss = gsGroupSearchSt (rGs r)
            writeIORef (gssResults gss) (Seq.fromList [GroupSearchResult (T.pack club) "Club" 10 0, GroupSearchResult (T.pack other) "Other" 10 0])
            writeIORef (gssSelectedIdx gss) (Just 0)
            writeIORef (ussActiveTab (gsUnifiedSearch (rGs r))) SearchGroups
            e <- clickOn r render "Join Group"
            pure (r, e)
          joins r = filter ("join" `isPrefixOf`) <$> readIORef (rDid r)
      (r1, e1) <- start
      j1 <- joins r1
      asked <- elem ("groupinfo " ++ club) <$> readIORef (rDid r1)
      check t ("B2 " ++ place ++ ": Join Group sends no join and asks the group for its fee; joined " ++ show j1 ++ show e1)
        (e1 == Nothing && null j1 && asked)
      before <- question r1
      check t ("B3 " ++ place ++ ": no join button before the fee is known")
        (null (buttonsWith "Join" [ c | c <- before, isJoinQuestion c ]) && not (null (buttonsWith "Cancel##gjoin" before)))
      deliver r1 cfg (profileReply other "Other" 5 True)
      stillWaiting <- question r1
      check t ("B4 " ++ place ++ ": another group's reply does not answer the question") (null (buttonsWith "Join for" stillWaiting))
      deliver r1 cfg (profileReply club "Club" 250 True)
      q1 <- question r1
      c0 <- clickOn r1 (const (question r1)) "Join for L$250##gjoin"
      j0 <- joins r1
      check t ("B5a " ++ place ++ ": a yes in the same instant joins nothing; got " ++ show (c0, j0)) (c0 == Nothing && null j0)
      watch r1 (const (question r1))
      c1 <- clickOn r1 (const (question r1)) "Join for L$250##gjoin"
      j2 <- joins r1
      check t ("B5 " ++ place ++ ": the question names group and fee, and its button joins once; got " ++ show (c1, j2))
        ("Join Club for L$250?" `elem` said q1 && c1 == Nothing && j2 == ["join " ++ club])
      afterYes <- question r1
      check t ("B6 " ++ place ++ ": the question is gone after yes") (null (buttonsWith "Cancel##gjoin" afterYes))
      forM_ [("Cancel##gjoin", "Cancel"), ("X Join group", "the window X")] $ \(label, what) -> do
        (r, _) <- start
        deliver r cfg (profileReply club "Club" 250 True)
        c <- clickOn r (const (question r)) label
        q <- question r
        j <- joins r
        check t ("B7 " ++ place ++ ": " ++ what ++ " closes the question and joins nothing; got " ++ show (c, j))
          (c == Nothing && null j && null (buttonsWith "Join for" q))
      (rFree, _) <- start
      deliver rFree cfg (profileReply club "Club" 0 True)
      qFree <- question rFree
      watch rFree (const (question rFree))
      cFree <- clickOn rFree (const (question rFree)) "Join##gjoin"
      jFree <- joins rFree
      check t ("B8 " ++ place ++ ": a free group says so and joins on yes") ("Join Club? It is free." `elem` said qFree && cFree == Nothing && jFree == ["join " ++ club])
      (rShut, _) <- start
      deliver rShut cfg (profileReply club "Club" 0 False)
      qShut <- question rShut
      check t ("B9 " ++ place ++ ": a closed group has no join button, only Close")
        (null [ i | l <- ["Join for", "Join##"], i <- buttonsWith l qShut ] && length (buttonsWith "Close##gjoin" qShut) == 1)
      (rMute, _) <- start
      threadDelay 10300000
      qMute <- question rMute
      cMute <- clickOn rMute (const (question rMute)) "Try again##gjoin"
      didMute <- readIORef (rDid rMute)
      check t ("B10 " ++ place ++ ": no reply for 10 s = nothing to join, Try again asks once more; got " ++ show didMute)
        ("Couldn't get this group's joining fee. Nothing was charged." `elem` said qMute && null [ i | l <- ["Join for", "Join##"], i <- buttonsWith l qMute ]
          && length (buttonsWith "Try again##gjoin" (cancelLine qMute)) == 1
          && cMute == Nothing && didMute == ["groupinfo " ++ club, "groupinfo " ++ club])
      -- A reply after 10.5 s, while the person is clicking. 'oldGuard' = the rule before, 0.7 s after the click on Join
      -- Group, would have let this click pay.
      (rLate, _) <- start
      modifyIORef' (gsGroupJoinAsk (rGs rLate)) (fmap (\a -> a { gjaAskedAt = gjaAskedAt a - 10.5 }))
      qLate <- question rLate
      deliver rLate cfg (profileReply club "Club" 250 True)
      threadDelay 900000   -- the frame stalls: the reply is here, nothing is drawn yet
      oldGuard <- (\now -> maybe False (\a -> now - gjaAskedAt a >= 0.7)) <$> getMonotonicTime <*> readIORef (gsGroupJoinAsk (rGs rLate))
      cLate <- clickOn rLate (const (question rLate)) "Join for L$250##gjoin"
      jLate <- joins rLate
      check t ("B11 " ++ place ++ ": a late reply under a click on Try again joins nothing; got " ++ show (cLate, jLate, oldGuard))
        (length (buttonsWith "Try again##gjoin" qLate) == 1 && oldGuard && cLate == Nothing && null jLate)
      qFee <- question rLate
      watch rLate (const (question rLate))
      cLate2 <- clickOn rLate (const (question rLate)) "Join for L$250##gjoin"
      jLate2 <- joins rLate
      check t ("B12 " ++ place ++ ": the same button joins once the fee could be read; got " ++ show (cLate2, jLate2))
        (cLate2 == Nothing && jLate2 == ["join " ++ club]
          && length (buttonsWith "Join for" qFee) == 1 && null (buttonsWith "Join for" (cancelLine qFee)))
  where
    isJoinQuestion c = case widget c of { Just (KClick, _, l) -> "##gjoin" `T.isSuffixOf` l; _ -> False }
    -- The question's first line: Cancel and what stands beside it.
    cancelLine = takeWhile (\c -> case c of { Separator -> False; _ -> True })
               . dropWhile (\c -> null (buttonsWith "Cancel##gjoin" [c]))

-- ---------------------------------------------------------------------------------------------------------------
-- G. Group information, and the server's empty answers

-- | DirGroupsReply (Low 38), GroupMembersReply (Low 367), GroupRoleDataReply (Low 372), with their blocks.
dirGroupsReply, membersReply, rolesReply :: [BS.ByteString] -> BS.ByteString
dirGroupsReply blocks = packet 2 38 ([ raw (uid 0xAA 1), raw (uid 0xAB 1), u8 (length blocks) ] ++ blocks)
membersReply blocks = packet 3 367 ([ raw (uid 0xAA 1), raw (uid 0x61 1), raw (uid 0xAB 1), le32 (length blocks), u8 (length blocks) ] ++ blocks)
rolesReply blocks = packet 4 372 ([ raw (uid 0xAA 1), raw (uid 0x61 1), raw (uid 0xAB 1), le32 (length blocks), u8 (length blocks) ] ++ blocks)

groupInfoSection :: Tally -> IO ()
groupInfoSection t = withConfig $ \cfg -> do
  let club = uid 0x61 1
      other = uid 0x61 2
      none = uuidToString nullUUID
      found gid name = BS.concat [ raw gid, var1 name, le32 12, le32 0 ]
      member who = BS.concat [ raw who, le32 0, var1 "Online", BS.replicate 8 0, var1 "Member", u8 0 ]
      role rid name = BS.concat [ raw rid, var1 name, var1 "", var1 "", BS.replicate 8 0, le32 3 ]
      -- A blank text comes with its NUL or without.
      blanks = [ ("empty texts", u8 0), ("a NUL as text", var1 "") ]
      wire r = do
        writeIORef (ucOnDirGroupsReply cfg) (guiAddGroupSearchResults (rGs r))
        writeIORef (ucOnGroupMembersReply cfg) $ \g _ ms -> guiSetGroupMembers (rGs r) (uuidToString g)
          [ GroupMemberInfo (uuidToString a) (T.pack (uuidToString a)) (T.pack title) online owner | (a, title, online, owner) <- ms ]
        writeIORef (ucOnGroupProfileReply cfg) $ \g name charter listed founder fee open money members roles ->
          guiSetGroupProfile (rGs r) (GroupProfileData (uuidToString g) (T.pack name) (T.pack charter) (uuidToString founder) ""
                                        members roles fee open listed money)
      searching = do
        r <- newRig
        wire r
        writeIORef (ussActiveTab (gsUnifiedSearch (rGs r))) SearchGroups
        writeIORef (gssSearching (gsGroupSearchSt (rGs r))) True
        pure r
      info = window "Group Info##hs"
  forM_ blanks $ \(what, blank) -> do
    r <- searching
    handlePacket cfg (dirGroupsReply [BS.concat [raw none, blank, le32 0, le32 0]])
    unified <- texts <$> renderUnifiedSearch (rGs r)
    alone <- texts <$> renderGroupSearch (gsGroupSearchSt (rGs r))
    check t ("G1 nothing found (" ++ what ++ "): no row, and both search windows say so")
      ("No results" `T.isInfixOf` unified && not ("Searching" `T.isInfixOf` unified) && "0 results" `T.isInfixOf` alone)
    r2 <- newRig
    wire r2
    writeIORef (gsGroups (rGs r2)) [GroupInfo club "Club" ""]
    handlePacket cfg (membersReply [BS.concat [raw none, le32 0, blank, BS.replicate 8 0, blank, u8 0]])
    cmds <- renderGroupsPanel (rGs r2)
    check t ("G2 a hidden member list (" ++ what ++ "): no member, and the tab counts none")
      (null (buttonsWith "Profile##gm" cmds) && "No members to show." `T.isInfixOf` texts cmds
        && "Members" `elem` [ l | Just (KTab, _, l) <- map widget cmds ])
    seen <- newIORef []
    writeIORef (ucOnGroupRoleDataReply cfg) (\_ roles -> writeIORef seen [ n | (_, n, _, _, _) <- roles ])
    handlePacket cfg (rolesReply [BS.concat [raw none, blank, blank, blank, BS.replicate 8 0, le32 0]])
    hidden <- readIORef seen
    handlePacket cfg (rolesReply [role none "Everyone", role (uid 0x62 1) "Officers"])
    shown <- readIORef seen
    check t ("G3 hidden roles (" ++ what ++ ") are no role, the Everyone role stays; got " ++ show (hidden, shown))
      (null hidden && shown == ["Everyone", "Officers"])
  r <- searching
  handlePacket cfg (dirGroupsReply [found club "Club", found other "Other"])
  handlePacket cfg (membersReply [member (uid 0xA1 1), member (uid 0xA1 2)])
  members <- fmap length . Map.lookup club <$> readIORef (gsGroupMembers (rGs r))
  c1 <- clickOn r renderUnifiedSearch "Club"
  handlePacket cfg (profileReply club "Club" 250 True)
  w1 <- info (rGs r)
  check t ("G4 real rows and members stay, and selecting a group opens no window; got " ++ show (members, c1)) (members == Just 2 && c1 == Nothing && null w1)
  c2 <- clickOn r renderUnifiedSearch "View Info"
  _ <- info (rGs r)
  w2 <- info (rGs r)
  check t ("G5 View Info opens Group Info for a group we are not in; got " ++ show c2) (c2 == Nothing && "Club" `T.isInfixOf` texts w2)
  c3 <- clickOn r renderUnifiedSearch "View Info"
  away <- info (rGs r)
  back <- info (rGs r)
  check t ("G6 View Info with the window open behind Search: it appears anew, so in front; got " ++ show c3)
    (c3 == Nothing && null away && "Club" `T.isInfixOf` texts back)
  c4 <- clickOn r renderUnifiedSearch "Other"
  wait <- info (rGs r)
  handlePacket cfg (profileReply other "Other" 0 True)
  w4 <- info (rGs r)
  check t ("G7 another group selected: the open window says it is loading, then shows that group; got " ++ show c4)
    (c4 == Nothing && "Loading group info..." `T.isInfixOf` texts wait && not ("Club" `T.isInfixOf` texts wait) && "Other" `T.isInfixOf` texts w4)
  forM_ ["X Group Info", "Close##gprofile"] $ \label -> do
    _ <- clickOn r renderUnifiedSearch "View Info"
    _ <- info (rGs r)
    c <- clickOn r info label
    gone <- info (rGs r)
    detail <- texts <$> renderUnifiedSearch (rGs r)
    check t ("G8 " ++ T.unpack label ++ " closes the window and Search keeps the details; got " ++ show c)
      (c == Nothing && null gone && not ("Loading group profile" `T.isInfixOf` detail))
  forM_ [("Group Search: View Info", renderGroupSearch . gsGroupSearchSt, "View Info"), ("Groups: Info", renderGroupsPanel, "Info##gr0")] $ \(what, render, label) -> do
    rg <- searching
    writeIORef (gsGroups (rGs rg)) [GroupInfo club "Club" ""]
    handlePacket cfg (dirGroupsReply [found club "Club"])
    writeIORef (gssSelectedIdx (gsGroupSearchSt (rGs rg))) (Just 0)
    c <- clickOn rg render label
    handlePacket cfg (profileReply club "Club" 250 True)
    _ <- info (rGs rg)
    w <- info (rGs rg)
    check t ("G9 " ++ what ++ " opens Group Info; got " ++ show c) (c == Nothing && "Club" `T.isInfixOf` texts w)
  rj <- searching
  handlePacket cfg (dirGroupsReply [found club "Club"])
  writeIORef (gssSelectedIdx (gsGroupSearchSt (rGs rj))) (Just 0)
  j <- clickOn rj renderUnifiedSearch "Join Group"
  x <- clickOn rj (const (renderAllPanels (rGs rj) (emptyCtx Nothing))) "Cancel##gjoin"
  handlePacket cfg (profileReply club "Club" 250 True)
  late <- info (rGs rj) >> info (rGs rj)
  check t ("G10 a fee that comes after Cancel opens no window; got " ++ show (j, x)) (j == Nothing && x == Nothing && null late)

-- ---------------------------------------------------------------------------------------------------------------
-- D. Groups

-- | The Groups window alone, through the frame the viewer draws.
renderGroupsPanel :: GUIState -> IO [UICmd]
renderGroupsPanel gs = do
  writeIORef (gsPanelOpen gs) (Map.insert "Groups" True (Map.map (const False) PanelSpec.defaultPanelState))
  renderAllPanels gs (emptyCtx Nothing)

groupsSection :: Tally -> IO ()
groupsSection t = do
  -- The server's order is not the name order, and an account can hold 140 groups.
  let count = 140
      groups = [ GroupInfo (uid 0x61 n) ("Group " ++ show ((n * 37) `mod` 1009)) (if even n then "Officer" else "") | n <- [1 .. count] ]
      rows cmds = [ (T.unpack name, [ (T.takeWhile (/= '#') l, i) | Just (KClick, i, l) <- map widget (takeWhile notRow rest) ])
                  | TableNextCol : UIText name : rest <- tailsOf cmds ]
      notRow c = case c of { TableEnd -> False; UIText _ -> False; _ -> True }
      tailsOf xs = case xs of { [] -> []; (_ : ys) -> xs : tailsOf ys }
  forM_ [("no search", "", count), ("search \"officer\"", "officer", 70)] $ \(what, needle, least) -> do
    r <- newRig
    writeIORef (gsGroups (rGs r)) groups
    writeIORef (gsGroupsSearch (rGs r)) needle
    drawn <- filter (not . null . snd) . rows <$> renderGroupsPanel (rGs r)
    check t ("D1 " ++ what ++ ": " ++ show (length drawn) ++ " rows with buttons are drawn") (length drawn == least)
    wrong <- fmap concat $ forM drawn $ \(name, buttons) -> do
      let gid = head ([ giGroupId g | g <- groups, giName g == name ] ++ ["?"])
          expect label = case label of
            "Chat"     -> Just ["im15 " ++ gid]
            "Info"     -> Just ["groupinfo " ++ gid]
            "Members"  -> Just ["members " ++ gid]
            "Active"   -> Just ["activate " ++ gid]
            "Leave..." -> Just []
            _          -> Nothing
      fmap concat $ forM buttons $ \(label, i) -> case expect label of
        Nothing -> pure [name ++ ": unknown button " ++ T.unpack label]
        Just want -> do
          writeIORef (rDid r) []
          writeIORef (gsIMSessions (rGs r)) Map.empty
          writeIORef (gsGroupLeaveConfirm (rGs r)) Nothing
          frame r [ButtonClicked i]
          did <- readIORef (rDid r)
          sessions <- Map.keys <$> readIORef (gsIMSessions (rGs r))
          leaving <- readIORef (gsGroupLeaveConfirm (rGs r))
          let ok = did == want && sessions == [ raw gid | label == "Chat" ] && leaving == (if label == "Leave..." then Just gid else Nothing)
          pure [ name ++ " " ++ T.unpack label | not ok ]
    check t ("D2 " ++ what ++ ": every button acts on the group of its row; wrong: " ++ show (length wrong) ++ " " ++ show (take 6 wrong)) (null wrong)
  -- The Notices tab's own two buttons
  r <- newRig
  writeIORef (gsGroups (rGs r)) (take 3 groups)
  c1 <- clickOn r renderGroupsPanel "Refresh Notices"
  did1 <- readIORef (rDid r)
  check t ("D3 Refresh Notices asks every group; got " ++ show (c1, did1)) (c1 == Nothing && did1 == [ "notices " ++ giGroupId g | g <- take 3 groups ])
  c2 <- clickOn r renderGroupsPanel "Send Notice"
  open <- readIORef (gsNoticeSending (rGs r))
  check t ("D4 Send Notice opens its window; got " ++ show c2) (c2 == Nothing && open)
  noticeSection t
  withConfig $ \cfg -> do
    let g = uid 0x61 1; me = raw (uid 0xAA 1); none = BS.replicate 16 0
        catch ref cb = writeIORef ref cb
    out <- newIORef []
    let note x = modifyIORef' out (++ [x])
        take1 = readIORef out >>= \x -> writeIORef out [] >> pure x
    catch (ucOnGroupMembersReply cfg) (\gid total ms -> note (show (uuidToString gid, total, [ (uuidToString a, title, on, owner) | (a, title, on, owner) <- ms ])))
    catch (ucOnGroupRoleDataReply cfg) (\gid roles -> note (show (uuidToString gid, roles)))
    catch (ucOnGroupTitlesReply cfg) (\gid titles -> note (show (uuidToString gid, titles)))
    catch (ucOnGroupNoticesListReply cfg) (\gid ns -> note (show (uuidToString gid, [ (uuidToString n, ts, from, subj, att, ty) | (n, ts, from, subj, att, ty) <- ns ])))
    let expectOne name want bytes = do
          handlePacket cfg bytes
          got <- take1
          check t ("D5 " ++ name ++ " reads as sent" ++ (if got == [want] then "" else "; got " ++ take 300 (show got))) (got == [want])
    expectOne "the member list" (show (g, 3 :: Int, [ (uid 0xA1 n, "Title " ++ show n, n == 1, n == 2) | n <- [1 .. 3 :: Int] ])) $ packet 2 367
      ([ me, raw g, none, le32 3, u8 3 ] ++ concat [ [ raw (uid 0xA1 n), le32 0, var1 (if n == 1 then "Online" else "12/20/2026"), BS.replicate 8 0
                                                    , var1 ("Title " <> T.pack (show n)), u8 (if n == 2 then 1 else 0) ] | n <- [1 .. 3] ])
    expectOne "the role list" (show (g, [ (uid 0x66 n, "Role " ++ show n, "T", "D", n * 10) | n <- [1 .. 2 :: Int] ])) $ packet 3 372
      ([ me, raw g, none, le32 2, u8 2 ] ++ concat [ [ raw (uid 0x66 n), var1 ("Role " <> T.pack (show n)), var1 "T", var1 "D", BS.replicate 8 0, le32 (n * 10) ] | n <- [1 .. 2] ])
    expectOne "the title list" (show (g, [ (uid 0x66 n, "Title " ++ show n, n == 2) | n <- [1 .. 2 :: Int] ])) $ packet 4 376
      ([ me, raw g, none, u8 2 ] ++ concat [ [ var1 ("Title " <> T.pack (show n)), raw (uid 0x66 n), u8 (if n == 2 then 1 else 0) ] | n <- [1 .. 2] ])
    expectOne "the notice list" (show (g, [ (uid 0x63 n, n, "Ann Bee", "Subject " ++ show n, n == 1, n) | n <- [1 .. 2 :: Int] ])) $ packet 5 59
      ([ me, raw g, u8 2 ] ++ concat [ [ raw (uid 0x63 n), le32 n, var2 "Ann Bee", var2 ("Subject " <> T.pack (show n)), u8 (if n == 1 then 1 else 0), u8 n ] | n <- [1 .. 2] ])

-- | A notice, from the click on the group to the bytes on the wire. The expected packet is written out here from the
-- public message template (Low 254), not built with the viewer's own builder.
noticeSection :: Tally -> IO ()
noticeSection t = withWire $ \cfg received -> do
  let gid = uid 0x61 2
      zeros n = BS.replicate n 0
      expected subject body = BS.concat
        [ BS.pack [0, 0xFF, 0xFF, 0, 254], zeros 16, zeros 16      -- agent and session (null in this test)
        , u8 0, raw gid, le32 0, zeros 16, zeros 12                -- from group, to, estate, region, position
        , u8 0, u8 32, zeros 16, le32 0                            -- online, group notice, a null id, no time
        , var1 "Synthetic Tester", var2 (subject <> "|" <> body)
        , BS.pack [1, 0, 0] ]                                      -- the bucket: one zero byte = nothing attached
      send subject body = do
        r0 <- newRig
        let r = r0 { rVa = (rVa r0) { EH.vaSendIM = sendInstantMessage cfg } }
        writeIORef (gsGroups (rGs r)) (take 3 (groupList 3))
        writeIORef (gsNoticeSending (rGs r)) True
        setInputBuf 9462 (T.unpack subject)
        setInputBuf 9463 (T.unpack body)
        drawn <- window "Send Notice##hs" (rGs r)
        err <- clickOn r (window "Send Notice##hs") "Group 2##gn"
        wire <- received
        open <- readIORef (gsNoticeSending (rGs r))
        let said = or [ "too long" `T.isInfixOf` l | ColorText l _ _ _ <- drawn ]
        pure (err, fmap (BS.drop 5) wire, open, said)           -- without the flags and the sequence number
      goes what subject body = do
        (err, wire, open, said) <- send subject body
        check t ("N1 " ++ what ++ ": the packet is the template's, byte for byte; got " ++ show (err, wire, open, said))
          (err == Nothing && wire == Just (expected subject body) && not open && not said)
      stays what subject body = do
        (err, wire, open, said) <- send subject body
        check t ("N2 " ++ what ++ ": nothing goes out, the window stays and says why; got " ++ show (err, fmap BS.length wire, open, said))
          (err == Nothing && wire == Nothing && open && said)
  goes "a plain notice" "Party tonight" "Doors open at nine"
  goes "no message" "Party tonight" ""
  goes "a subject of 63 bytes" (T.replicate 63 "s") (T.replicate 200 "m")
  stays "a subject of 64 bytes" (T.replicate 64 "s") "text"
  stays "32 letters of 2 bytes" (T.replicate 32 "\1078") "text"
  setInputBuf 9462 ""
  setInputBuf 9463 ""

-- ---------------------------------------------------------------------------------------------------------------
-- IDS. The whole frame

-- | An overlap: the two windows, the kind, the first and last id both use, and why it still stands.
data Overlap = Overlap T.Text T.Text Kind Word32 Word32 String

knownOverlaps :: [Overlap]
knownOverlaps =
  -- one control drawn in two windows: both clicks do the same
  [ Overlap "##statsbar" "##toolbar" KClick 7023 7023 "IM"
  , Overlap "##statsbar" "(no window)" KClick 7012 7012 "music on / off"
  , Overlap "Currently Worn##hs" "Outfits##hs" KClick 32000 32000 "Save Outfit"
  , Overlap "Currently Worn##hs" "Outfits##hs" KText 32002 32002 "the outfit's name"
  , Overlap "Environment##hs" "Preferences##hs" KClick 19090 19094 "time of day"
  , Overlap "Environment##hs" "Preferences##hs_centered" KClick 19090 19094 "time of day"
  , Overlap "Performance  [Ctrl+P]##hs" "Preferences##hs" KSlide 6001 6001 "draw distance"
  , Overlap "Performance  [Ctrl+P]##hs" "Preferences##hs_centered" KSlide 6001 6001 "draw distance"
  ] ++
  [ Overlap "Preferences##hs" "Preferences##hs_centered" k 6000 19999 "the same page" | k <- [KClick, KSlide, KCheck, KCombo] ] ++
  -- one window: the title's X and the button that closes it; the rows of an open list, told apart by their place
  -- (the 40 groups have the slots 0 to 39)
  [ Overlap w w KClick i i "close" | n <- [1 .. 3], let w = "Avatar " <> T.pack (show n) <> "###im_" <> T.pack (uid 0xA1 n)
                                   , let i = fromIntegral (W.imButton (39 + n) W.IMClose) ] ++
  [ Overlap "Log Out##hs_logout_confirm" "Log Out##hs_logout_confirm" KClick 29011 29011 "No"
  , Overlap "People Search##hs" "People Search##hs" KClick 31040 31040 "the sort order"
  -- WRONG, not fixed yet: in a list longer than 100 these rows answer as the buttons under it
  , Overlap "Group Search##hs" "Group Search##hs" KClick 21200 21201 "row 101, 102 = View Info, Join Group"
  , Overlap "Places Search##hs" "Places Search##hs" KClick 16900 16901 "row 101, 102 = Teleport, Show on Map"
  , Overlap "Search  [Ctrl+F]##hs" "Search  [Ctrl+F]##hs" KClick 23200 23201 "row 101, 102 = Next, Back"
  , Overlap "Search  [Ctrl+F]##hs" "Search  [Ctrl+F]##hs" KClick 23300 23301 "row 201, 202 = View, IM / Join / Teleport"
  ]

-- | Every widget of the frame with the window it is in.
placed :: [UICmd] -> [(T.Text, Kind, Word32, T.Text)]
placed = go []
  where
    go _ [] = []
    go ws (c : cs) =
      let ws' = case c of
            BeginWindow title        -> title : ws
            BeginWindowClose _ title -> title : ws
            EndWindow                -> drop 1 ws
            _                        -> ws
          here = case ws' of { (w : _) -> w; [] -> "(no window)" }
      in [ (here, k, i, l) | Just (k, i, l) <- [widget c] ] ++ go ws' cs

-- | (window, window, kind) -> the ids both answer to. One action drawn twice in a window (same text) is no overlap.
overlaps :: [UICmd] -> Map.Map (T.Text, T.Text, Kind) (Set.Set Word32)
overlaps cmds = Map.fromListWith Set.union
  [ ((min wa wb, max wa wb, k), Set.singleton i)
  | ((k, i), users) <- Map.toList byId
  , let us = Set.toList users
  , (a, (wa, _)) <- zip [0 :: Int ..] us, (b, (wb, _)) <- zip [0 ..] us, a < b ]
  where byId = Map.fromListWith Set.union [ ((k, i), Set.singleton (w, l)) | (w, k, i, l) <- placed cmds ]

fill :: GUIState -> InventoryState -> IO PanelContext
fill gs inv = do
  now <- getCurrentTime
  let txt s n = s <> T.pack (show n)
      place n = Landmark (txt "Old place " n) (txt "Region " n) 1 2 3 ""
  modifyIORef' (gsPanelOpen gs) (Map.map (const True))
  setOurs gs
  writeIORef (gsFriends gs) (friends 60 70)
  writeIORef (gsNearby gs) [ NearbyAvatar (T.pack (uid 0xA1 n)) (txt "Avatar " n) 1 2 3 | n <- [1 .. 130] ]
  writeIORef (gsMuted gs) (Set.fromList [ uid 0xA1 n | n <- [1 .. 130] ])
  writeIORef (gsGroups gs) (groupList 140)
  writeIORef (gsGroupMembers gs) (Map.fromList
    [ (uid 0x61 g, [ GroupMemberInfo (uid 0xA2 (g * 1000 + n)) (txt "Member " n) "" (even n) False | n <- [1 .. 120] ]) | g <- [1, 2] ])
  writeIORef (gsGroupProfile gs) (Just (GroupProfileData (uid 0x61 1) "Group" "Charter" (uid 0xA1 1) "Founder" 5 3 250 True True 0))
  writeIORef (gsGroupInfo gs) (GroupInfoOpen (uid 0x61 1))
  writeIORef (gsGroupTitles gs) (Map.singleton (uid 0x61 1) [ GroupTitleInfo (uid 0x62 n) (txt "Title " n) (n == 1) | n <- [1 .. 10] ])
  writeIORef (gsGroupNotices gs) (Seq.fromList
    [ GroupNotice (raw (uid 0x61 1)) "Group" "Sender" (txt "Subject " n) "" "12:00" (raw (uid 0x63 n)) | n <- [1 .. 100 :: Int] ])
  writeIORef (gsNoticeSending gs) True
  forM_ [1 .. 40] $ \n -> guiOpenIMSession gs (raw (uid 0xA1 n)) (txt "Avatar " n)
  forM_ [1 .. 40] $ \n -> guiOpenGroupIMSession gs (raw (uid 0x61 n)) (txt "Group " n)
  forM_ [1 .. 40] $ \n -> guiAddGroupChatSession gs (raw (uid 0x61 n)) (txt "Group " n)
  forM_ [1 .. 40] $ \g -> forM_ [1 .. 130] $ \n -> guiGroupChatAgentEnter gs (raw (uid 0x61 g)) (T.pack (uid 0xA1 n)) (txt "Avatar " n)
  writeIORef (gsGroupPeopleShown gs) True
  forM_ [1 .. 3] $ \n -> guiOpenIMWindow gs (raw (uid 0xA1 n))
  forM_ [1 .. 130 :: Word32] $ \n -> guiDerenderWithName gs n (txt "Object " n)
  writeIORef (gsOldLocalBookmarks gs) (map place [1 .. 150 :: Int])
  writeIORef (gsOldBookmarksOpen gs) True
  writeIORef (gsFavorites gs) (map place [1 .. 12 :: Int])
  writeIORef (gsServerLandmarks gs) (ServerLandmarks (Just (uid 0x71 0)) []
    [ ServerLandmark (txt "Place " n) "" (T.pack (uid 0x71 n)) (T.pack (uid 0x72 n)) "" Nothing | n <- [1 .. 150 :: Int] ])
  writeIORef (gsTeleportHistory gs) (Seq.fromList [ TeleportEntry (txt "Region " n) 1 2 3 "12:00" | n <- [1 .. 60 :: Int] ])
  writeIORef (gsProfile gs) (Just (AvatarProfile (uid 0xA1 1) "Avatar 1" (uid 0 0) (uid 0 0) "About" "1/1/2010" 0 (uid 0 0) "" "" True))
  writeIORef (gsProfilePicks gs) [ ProfilePick (uid 0x81 n) (txt "Pick " n) (T.replicate 300 "d") "Region" (1, 2, 3) | n <- [1 .. 30] ]
  writeIORef (gsScriptDialog gs) (Just (ScriptDialogData (raw (uid 0x91 1)) "Object" "Choose" 7 [ txt "Choice " n | n <- [1 .. 12 :: Int] ]))
  writeIORef (gsAboutOpen gs) True
  writeIORef (gsCommandsOpen gs) True
  writeIORef (gsPrefsCenteredOpen gs) True
  writeIORef (gsLogoutConfirmOpen gs) True
  guiOpenContextMenu gs (ContextMenuData 5 (uuidOf (uid 0x91 5)) "Object" "Prim" 100 100 0 [] 0 True True True False Nothing)
  guiSetPick gs (PickedObject 5 (uuidOf (uid 0x91 5)) "Object" 1 2 3 "Prim" "" "" "" 0 0 2 10)
  writeIORef (gsPendingNotifs gs) [ PendingNotification 1 PendingTPOffer "Avatar 1" "Come" (raw (uid 0xA1 1)) (raw (uid 0x92 1)) BS.empty now ]
  writeIORef (gsActiveModal gs) (Just 1)
  let answer n = fromIntegral . W.toastButton (fromIntegral n)
  writeIORef (gsToasts gs) [ ToastNotification n "Teleport Offer" "Come" [ToastAction "Accept" (answer n W.ToastYes), ToastAction "Decline" (answer n W.ToastNo)]
                               (addUTCTime 600 now) (BS.replicate 32 1) | n <- [1 .. 8] ]
  let gss = gsGroupSearchSt gs; pls = gsPlacesSearch gs; ess = gsEventSearch gs
  writeIORef (gssResults gss) (Seq.fromList [ GroupSearchResult (T.pack (uid 0x61 n)) (txt "Found group " n) n 0 | n <- [1 .. 202] ])
  writeIORef (gssSelectedIdx gss) (Just 0)
  writeIORef (gssPageOffset gss) 100
  writeIORef (plssResults pls) (Seq.fromList [ PlacesSearchResult (T.pack (uid 0x73 n)) (txt "Found place " n) 0 False False | n <- [1 .. 202] ])
  writeIORef (plssSelectedIdx pls) (Just 0)
  writeIORef (plssPageOffset pls) 100
  writeIORef (essResults ess) (Seq.fromList [ EventSearchResult n (txt "Event " n) "12/21" 0 0 "" | n <- [1 .. 202] ])
  writeIORef (essSelectedEvent ess) (Just 1)
  writeIORef (essPageOffset ess) 100
  areas <- newAreaSearchState
  writeIORef (asResults areas) [ SearchResult (fromIntegral n) (T.pack (uid 0x91 n)) (uuidOf (uid 0x91 n)) 1 "Prim" (txt "Object " n) 1 2 3 | n <- [1 .. 201] ]
  -- The panel searches the scene on every tenth build; the test scene is empty, so stay off that build.
  writeIORef (asFrameCounter areas) 1
  pure (emptyCtx (Just inv)) { pcAreaSearch = Just areas }
  where
    setOurs g = guiSetOurAgentId g (uid 0xAA 1)

emptyCtx :: Maybe InventoryState -> PanelContext
emptyCtx inv = PanelContext
    { pcFrameCount = 1, pcFps = 60, pcObjectCount = 1, pcDrawCalls = 1, pcTexCount = 1, pcSceneObjects = []
    , pcCamPos = (0, 0, 0), pcAreaSearch = Nothing, pcFrameMs = 16, pcGpuMs = 8, pcCpuMs = 8
    , pcTexStats = (1, 0, 0), pcMeshStats = (1, 0, 0), pcCulledCount = 0, pcTotalObjects = 1, pcRegionName = "Region"
    , pcNetStats = (0, 0, 0, 0), pcNetRates = (0, 0, 0, 0), pcMeshCount = 0, pcSculptCount = 0, pcAvatarCount = 0
    , pcCamFwd = (1, 0, 0), pcBalance = 100, pcInventory = inv, pcParcelName = "Parcel", pcWinWidth = 1920
    , pcWinHeight = 1080, pcAnimStats = (0, 0, 0), pcAnimPlaying = 0, pcRegionHandle = 0, pcSimAccess = 13 }

-- | The raw 16 bytes, as sessions and notices are keyed.
raw :: String -> BS.ByteString
raw = uuidBytes . uuidOf

groupList :: Int -> [GroupInfo]
groupList k = [ GroupInfo (uid 0x61 n) ("Group " ++ show n) "Member" | n <- [1 .. k] ]

-- | The frame, once per tab of the windows that draw one tab at a time.
frames :: GUIState -> PanelContext -> IO [(String, [UICmd])]
frames gs ctx = do
  let areaBuild = forM_ (pcAreaSearch ctx) $ \a -> writeIORef (asFrameCounter a) 1
      draw what = do
        areaBuild
        cmds <- renderAllPanels gs ctx
        pure (what, cmds)
  -- Three windows wait a few builds for the engine's work area, which never comes here: run the wait out.
  forM_ [1 .. 400 :: Int] $ \_ -> areaBuild >> renderAllPanels gs ctx
  search <- forM [SearchPeople, SearchGroups, SearchPlaces, SearchEvents] $ \tab -> do
    writeIORef (ussActiveTab (gsUnifiedSearch gs)) tab
    draw ("search tab " ++ show tab)
  prefs <- forM [0 .. 5] $ \tab -> writeIORef (gsPrefsActiveTab gs) tab >> draw ("preferences tab " ++ show tab)
  perf <- forM [0 .. 2] $ \tab -> writeIORef (gsPerfActiveTab gs) tab >> draw ("performance tab " ++ show tab)
  pure (search ++ prefs ++ perf)

idsSection :: Tally -> Bool -> Bool -> IO ()
idsSection t plant listOnly = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  inv <- newInventoryState
  ctx <- fill gs inv
  fs0 <- frames gs ctx
  let taken = take 1 [ i | (_, cmds) <- fs0, (_, KClick, i, l) <- placed cmds, "Remove##fr" `T.isPrefixOf` l ]
      old = BeginWindow "Friends##hs" : [ Button i "All" | i <- taken ] ++ [EndWindow]
      fs = [ (what, if plant then cmds ++ old else cmds) | (what, cmds) <- fs0 ]
      found = Map.unionsWith Set.union (map (overlaps . snd) fs)
      drawn = Set.fromList [ w | (_, cmds) <- fs, (w, _, _, _) <- placed cmds ]
      widgets = Set.size (Set.fromList [ (w, k, i) | (_, cmds) <- fs, (w, k, i, _) <- placed cmds ])
      covers (a, b, k) i (Overlap wa wb wk lo hi _) = (a, b, k) == (min wa wb, max wa wb, wk) && i >= lo && i <= hi
      new = Map.filter (not . Set.null) (Map.mapWithKey (\key -> Set.filter (\i -> not (any (covers key i) knownOverlaps))) found)
      gone = [ o | o <- knownOverlaps, not (or [ covers key i o | (key, is) <- Map.toList found, i <- Set.toList is ]) ]
      line (a, b, k) is = T.unpack a ++ " / " ++ T.unpack b ++ " " ++ show k ++ " " ++ runs (Set.toAscList is)
  putStrLn ("IDS " ++ show (length fs) ++ " frames, " ++ show (Set.size drawn) ++ " windows, " ++ show widgets ++ " widgets, "
            ++ show (sum (map Set.size (Map.elems found))) ++ " ids with two owners, " ++ show (length knownOverlaps) ++ " known overlaps")
  when listOnly $ do
    forM_ (Set.toList drawn) $ \w -> putStrLn ("IDS window " ++ T.unpack w)
    forM_ (Map.toList found) $ \(key, is) -> do
      putStrLn ("IDS overlap " ++ line key is)
      forM_ (take 2 (Set.toAscList is)) $ \i ->
        putStrLn ("IDS    " ++ show i ++ " = " ++ show (take 4 (nub [ (w, l) | (_, cmds) <- fs, (w, k', i', l) <- placed cmds, i' == i, (\(_, _, k) -> k' == k) key ])))
  -- The sweep is evidence only if the long lists were really drawn.
  forM_ [ ("Friends##hs", "Remove##fr", 99), ("Nearby  [Ctrl+N]##hs", "P##nb", 90), ("Groups  [Ctrl+G]##hs", "Chat##gr", 90)
        , ("Group Search##hs", "Found group", 90), ("Places Search##hs", "Found place", 90), ("Event Search##hs", "Event ", 90)
        , ("Search  [Ctrl+F]##hs", "Found group", 90), ("Derender List##hs", "Show", 90), ("Area Search  [Ctrl+B]##hs", "", 90) ] $
    \(w, pre, least) -> do
      let n = maximum (0 : [ length (nub [ i | (w', KClick, i, l) <- placed cmds, w' == w, pre `T.isPrefixOf` l ]) | (_, cmds) <- fs ])
      check t ("IDS drew a long list in " ++ T.unpack w ++ ": " ++ show n ++ " (at least " ++ show (least :: Int) ++ ")") (n >= least)
  check t ("IDS no new overlap" ++ concat [ "\n       NEW " ++ line key is | (key, is) <- Map.toList new ]) (Map.null new)
  check t ("IDS every listed overlap is still there" ++ concat [ "\n       GONE, delete its line: " ++ show (a, b, k, lo, hi) | Overlap a b k lo hi _ <- gone ]) (null gone)

-- | 1,2,3,7 as "1-3,7".
runs :: [Word32] -> String
runs = intercalate "," . go
  where
    go [] = []
    go (x : xs) = let (end, rest) = extend x xs in (if end == x then show x else show x ++ "-" ++ show end) : go rest
    extend x (y : ys) | y == x + 1 = extend y ys
    extend x ys = (x, ys)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let plant = args == ["--ids-neg"]
      listOnly = args == ["--ids-list"]
  unless (null args || plant || listOnly) (error "expected no arguments, --ids-neg or --ids-list")
  tmp <- getTemporaryDirectory
  let scratch = tmp </> "gui-click-selftest-scratch"
  createDirectoryIfMissing True scratch
  p <- newIORef 0
  f <- newIORef 0
  let t = Tally p f
  withCurrentDirectory scratch $ do
    unless (plant || listOnly) (friendsSection t >> groupChatSection t >> moneySection t >> popoutSection t >> joinSection t >> groupsSection t >> groupInfoSection t)
    idsSection t plant listOnly
  removeDirectoryRecursive scratch
  passes <- readIORef p
  fails <- readIORef f
  if fails == 0
    then putStrLn ("PASS gui-click: " ++ show passes ++ " checks")
    else putStrLn ("FAIL gui-click: " ++ show fails ++ " of " ++ show (passes + fails) ++ " checks") >> exitFailure
