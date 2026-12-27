{-# LANGUAGE OverloadedStrings #-}
-- | Inbound message wiring: UDP callbacks → GUIState mutations.
-- Extracted from WorldDemo.hs for cross-branch portability.
-- Each function takes GUIState + parsed message fields. No SimConnection, no UDP types.
module Viewer.GUI.MessageWiring
  ( wireChat
  , isLslBridgeProtocol
  , wireOnlineNotification
  , replayFriendOnlineSnapshot
  , wireNearbyUpdate
  , wireNameReply
  , wireGroupNameReply
  , wireInstantMessage
  , answerWhenBusy
  , wireStoredMessage
  , wireGroupNoticesList
  , wireObjectProperties
  , wireMoneyBalance
  , wireScriptDialog
  , wireLoadURL
  , wireScriptTeleport
  , wireSimStats
  , wireParcelProperties
  , wireInventoryNames
  , wireAvatarProperties
  , wireGroupList
  , wireAgentGroupDataUpdate
  -- ChatterBox EQG wiring
  , wireChatterBoxInvitation
  , wireChatterBoxSessionStart
  , wireChatterBoxSessionEvent
  , wireChatterBoxAgentListUpdate
    -- Social enhancements
  , wireProfilePicks
  , wireFriendRightsUpdate
  ) where

import Viewer.LaunchManifest (maskAvatarName, maskGroupId)
import Data.IORef
import Data.List (find, isInfixOf, isPrefixOf)
import Data.Word (Word8, Word32)
import Data.Bits ((.&.))
import Control.Monad (forM_, unless, when, void)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import GHC.Clock (getMonotonicTime)
import Data.Char (toLower)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID(..), isNull, uuidBytes, uuidToString, uuidFromString)
import Viewer.GUI.PanelState
import qualified Viewer.GroupNoticeBody as GNB
import qualified Viewer.IMDialog as IMD
import qualified Viewer.OfflineMessages as OM
import qualified Viewer.SmallFileWriter as SFW
import Viewer.IMDialog (IMRoute(..))
import Viewer.ParcelMusicCore (ParcelGeneral(..), parcelToastPerms)
import Viewer.NameLookup (LookupKind(..), claimLookups, parcelLookups)
import qualified Viewer.ScriptPrompts as ScriptPrompts
import Viewer.AlertMessage (alertToast)
import Viewer.InventoryDirty (noCopyOfferAnswered)

-- | Translate the LL WIRE ChatType byte (0=whisper, 1=normal/say, 2=shout) to the
-- viewer-INTERNAL chat code (1=say, 2=shout, 3=whisper) used by the chat
-- filter/render. Only whisper differs: wire 0 -> internal 3. say(1)->1 and
-- shout(2)->2 are unchanged. Apply ONLY to Agent/Object chat — a wire-0 message
-- from System is a system line, NOT a whisper.
wireToInternalChatType :: Int -> Int
wireToInternalChatType 0 = 3   -- whisper: wire 0 -> internal 3
wireToInternalChatType n = n   -- say(1)->1, shout(2)->2, others unchanged

-- | The Firestorm LSL bridge object owner-says its URL/auth handshake into local chat:
-- object source (2), owner-say (8), object name "#Firestorm LSL Bridge v<ver>", body carrying
-- <bridgeURL>/<bridgeAuth>/<bridgeVer> tags. Deliberately narrow: all four must hold, so any
-- other chat from any object (including other owner-say) still shows.
isLslBridgeProtocol :: Int -> Int -> String -> String -> Bool
isLslBridgeProtocol sourceType chatType fromName message =
  sourceType == 2 && chatType == 8
    && "#Firestorm LSL Bridge" `isPrefixOf` fromName
    && any (`isInfixOf` message) ["<bridgeURL>", "<bridgeAuth>", "<bridgeVer>"]
{-# INLINE isLslBridgeProtocol #-}

-- | Wire ChatFromSimulator → GUIState.
-- sourceType 6 = system alert. Incoming chatType is the LL WIRE ChatType byte.
-- LL ChatSourceType: 0=System, 1=Agent, 2=Object.
wireChat :: GUIState -> (String -> IO ()) -> String -> String -> Int -> Int -> String -> IO ()
wireChat gs logConsole srcId fromName sourceType chatType message = do
  muted <- guiIsMuted gs srcId
  -- ⭐ TYPING INDICATORS ARE NOT SPEECH (2026-08-02).
  -- LL delivers CHAT_TYPE_START_TYPING (4) and CHAT_TYPE_STOP_TYPING (5) over
  -- ChatFromSimulator with a DELIBERATELY EMPTY Message body. We were passing
  -- them to guiAddChat like any other line, so every keystroke burst from a
  -- nearby avatar produced a chat entry showing their NAME AND NO TEXT — which
  -- is exactly the "other people's speech comes out blank" yeuph reported.
  --
  -- Measured on a live capture in a busy sim: of 26 ChatFromSimulator events,
  -- 8 were type 4 and 8 were type 5 — 62% of all chat lines were this noise,
  -- against 7 real utterances. The parser was never at fault; msgLen=0 is the
  -- CORRECT decode of a typing event, and real speech decoded fine alongside it
  -- (srcType=1 chatType=1 msgLen=35 in the same log).
  --
  -- There is no nearby-chat typing UI to feed these to (isTyping is per-IM-
  -- session and driven separately), so they are dropped rather than rendered.
  let isTypingEvent = chatType == 4 || chatType == 5
      -- ⭐ AND THE GENERAL GUARD, added after the type-4/5 fix did NOT clear the
      -- symptom (yeuph, same session: "Resident C ... it's just blank",
      -- "Resident D ... it's blank"). Some OTHER wire chatType also arrives with an
      -- empty body — CHAT_AUDIBLE_NOT strips the text for out-of-range speech, and
      -- there may be more. Rather than keep enumerating chatTypes one incident at a
      -- time, drop ANY wire chat event with no message body: an empty body is never
      -- content, whatever produced it. Enumerating the known-bad list is a fix that
      -- has to be re-opened for every case you did not think of.
      isEmptyBody = all (== ' ') message
      -- CHAT_TYPE_DEBUG_MSG (6): the sim's SCRIPT-ERROR channel, not conversation.
      -- Real viewers gate this behind a "show script errors" preference and route it
      -- to its own window; it does not belong in local chat. Ours was rendering all
      -- of it, and it is exactly the noise yeuph flagged (2026-08-02) -- every one of
      -- "[BODY] Legacy (m) (1.2)", "[EDIT] (1.1)", ".LeLutka.Head.Chloe 3.0" and
      -- "JIAN Bear Prop" was chatType 6, 11 of 63 events in one session. The
      -- name-repeated-in-the-body look he also asked about is the SIM'S own
      -- script-error formatting ("<object> [script:<name>] Script run-time error"),
      -- not something we add -- and it stops mattering once these leave the panel.
      -- Still logged to the in-viewer console, so nothing is lost for debugging.
      isScriptDebug = chatType == 6
      -- The Firestorm LSL bridge object owner-says its own URL/auth handshake into local chat
      -- (srcType=2 object, chatType=8 owner-say, object name "#Firestorm LSL Bridge v<ver>").
      -- It is protocol traffic for that viewer, not conversation: hide it, log it.
      isBridgeProtocol = isLslBridgeProtocol sourceType chatType fromName message
  -- Make the enumeration build ITSELF as a diagnostic instead of as a maintenance
  -- burden (C/ 2026-08-02). The suppression above is type-INDEPENDENT and true by
  -- construction; this line only reports which types are actually showing up empty.
  -- Types 4/5 are known and expected, so they stay silent and this stays low-volume:
  -- the only thing that can print here is a type we have NOT accounted for, which
  -- means the next "why is this line blank" already has its answer in the log rather
  -- than needing another instrumented build and another relog from yeuph.
  when (isEmptyBody && not isTypingEvent) $
    putStrLn $ "[CHAT-EMPTY] suppressed empty-body chat: srcType=" ++ show sourceType
            ++ " chatType=" ++ show chatType ++ " from=" ++ maskAvatarName fromName
  -- [CHATRX] One line per NON-TYPING chat event, so "is everyone's chat coming
  -- through?" is answerable per-person without another instrumented build. Typing
  -- events are excluded because they are the high-volume class and carry nothing.
  unless isTypingEvent $
    putStrLn $ "[CHATRX] srcType=" ++ show sourceType ++ " chatType=" ++ show chatType
            ++ " len=" ++ show (length message) ++ " from=" ++ show (maskAvatarName fromName)
            -- How many letters are not plain ASCII, so a UTF-8 round trip can be checked against [CHATTX].
            -- Never which ones ([SEC-5]): for a Japanese or Russian writer those ARE the text.
            ++ (let n = length (filter ((> 127) . fromEnum) message)
                in if n == 0 then "" else " nonAscii=" ++ show n)
  when (isScriptDebug && not isEmptyBody) $
    logConsole $ "[Script] " ++ fromName ++ ": " ++ message
  when (isBridgeProtocol && not isEmptyBody) $
    putStrLn $ "[CHAT-BRIDGE] suppressed LSL-bridge handshake from " ++ show (maskAvatarName fromName)
            ++ " len=" ++ show (length message)
  unless (muted || isTypingEvent || isEmptyBody || isScriptDebug || isBridgeProtocol) $ do
    if sourceType == 6
      then do
        guiLogWarn gs ("[Alert] " ++ message)
        guiAddChat gs "[SYSTEM]" message 0
        -- [ALERT-TOAST] 2026-12-08: the console and the chat line are history, and Chat is usually closed,
        -- so an alert ("Failed to place object ...") was never SEEN. It also shows as a toast (top right,
        -- the user's toast time). UDP receive thread, like the IM toasts below; addToast is atomic.
        case alertToast message of
          Just (title, body) -> do
            dur <- readIORef (gsToastDuration gs)
            void (guiAddToast gs title body [] BS.empty dur)
          Nothing -> pure ()
      else do
        -- Translate wire->internal ONLY for Agent(1)/Object(2) chat, so a genuine
        -- wire-0 whisper from an avatar/object becomes internal 3 (filterable,
        -- rendered as a whisper). System(0) wire-0 stays type 0 = system line.
        let internalChatType =
              if sourceType == 1 || sourceType == 2
                then wireToInternalChatType chatType
                else chatType
        -- normalizeAvatarName: strip the legacy " Resident" surname so the stored
        -- sender matches gsNameCache/gsNearby (which wireNameReply already strips).
        -- Without this the name-click lookup missed for exactly those avatars.
        let displayName = normalizeAvatarName fromName
        -- Record WHO said it, not just what they are called (yeuph 2026-09-13).
        -- normalizeAvatarName above was an earlier attempt at the same bug from
        -- the name side, and it only fixed the " Resident" class; clicking a
        -- name in chat still missed for residents whose chat name and radar name
        -- differ in some other way. srcId is the sender's key -- the same value
        -- guiIsMuted is already keyed on above -- so carry it and let the click
        -- resolve by key.
        --
        -- Only for Agent chat (sourceType 1). For an object (2) srcId is the
        -- OBJECT, and focusing the prim when you clicked a person's name would
        -- be a worse failure than doing nothing; those rows keep an empty source
        -- and fall back to the name match.
        let srcKey = if sourceType == 1 then srcId else ""
        guiAddChatFrom gs displayName srcKey message internalChatType
        guiChatNews gs
        logConsole $ "[Chat] " ++ displayName ++ ": " ++ message

-- | How many buffered presence entries the buddy-list seed has replayed so far
-- this session. Reported as `replayed=` on every notification line so one run
-- log answers "did the login snapshot arrive, and did it land?".
{-# NOINLINE friendOnlineReplayedRef #-}
friendOnlineReplayedRef :: IORef Int
friendOnlineReplayedRef = unsafePerformIO (newIORef 0)

-- | Wire OnlineNotification / OfflineNotification → GUIState.
--
-- Takes the WHOLE AgentBlock batch of one message. The sim's login presence
-- snapshot is a multi-block message listing every friend already online; a live
-- toggle is a one-block message. Both arrive here.
--
-- Entries for friends not yet in @gsFriends@ are counted as @buffered@ and left
-- alone: they are already recorded in the protocol-layer presence snapshot, and
-- the buddy-list seed replays them via 'replayFriendOnlineSnapshot'. Without
-- that the whole login snapshot vanished, because the seed runs hundreds of
-- lines of init AFTER the receive loop starts.
wireOnlineNotification :: GUIState -> (String -> IO ()) -> [String] -> Bool -> IO ()
wireOnlineNotification gs logConsoleInfo idStrs isOnline = do
  friends <- readIORef (gsFriends gs)
  let known      = filter (`Map.member` friends) idStrs
      buffered   = length idStrs - length known
      statusWord = if isOnline then "online" else "offline"
  mapM_ (\i -> guiSetFriendOnline gs i isOnline) known
  replayed <- readIORef friendOnlineReplayedRef
  putStrLn $ if isOnline
    then "[Friends] OnlineNotification: " ++ show (length idStrs) ++ " online"
      ++ " (buffered=" ++ show buffered ++ " replayed=" ++ show replayed ++ ")"
    else "[Friends] OfflineNotification: " ++ show (length idStrs)
  hFlush stdout
  -- A one-block message is a live toggle: name it, chat it, toast it, exactly
  -- as before. A multi-block message is the login snapshot — announcing thirty
  -- friends one toast at a time would bury the screen, so it gets one summary
  -- line and no toasts.
  case known of
    [idStr] | length idStrs == 1 -> do
      mName <- guiLookupName gs idStr
      let displayName = maybe idStr id mName
      logConsoleInfo $ "[Friends] " ++ displayName ++ " is now " ++ statusWord
      guiAddChat gs "[Friends]" (displayName ++ " is now " ++ statusWord) 0
      _ <- guiAddToast gs (T.pack displayName)
             (T.pack $ "is now " ++ statusWord) [] BS.empty 5
      pure ()
    _ -> unless (null known) $ do
      let summary = show (length known) ++ " friends are " ++ statusWord
      logConsoleInfo $ "[Friends] " ++ summary
      guiAddChat gs "[Friends]" summary 0

-- | Apply the protocol-layer presence snapshot to the freshly seeded friends
-- map. Called once immediately after the login buddy-list seed, which inserts
-- every buddy with online=False and would otherwise clobber anything the
-- notifications had already set.
--
-- The caller passes the snapshot (from @Viewer.UdpCircuit.friendOnlineSnapshot@)
-- so this module stays free of UDP types.
replayFriendOnlineSnapshot :: GUIState -> [(String, Bool)] -> IO ()
replayFriendOnlineSnapshot gs snapshot = do
  friends <- readIORef (gsFriends gs)
  let applicable = [ e | e@(i, _) <- snapshot, Map.member i friends ]
      onlineIds  = [ i | (i, True)  <- applicable ]
      offlineIds = [ i | (i, False) <- applicable ]
  mapM_ (\(i, o) -> guiSetFriendOnline gs i o) applicable
  modifyIORef' friendOnlineReplayedRef (+ length applicable)
  replayed <- readIORef friendOnlineReplayedRef
  putStrLn $ "[Friends] OnlineNotification: " ++ show (length onlineIds) ++ " online"
          ++ " (buffered=" ++ show (length onlineIds)
          ++ " replayed=" ++ show replayed ++ ")"
  unless (null offlineIds) $
    putStrLn $ "[Friends] OfflineNotification: " ++ show (length offlineIds)
  hFlush stdout
  unless (null onlineIds) $
    guiAddChat gs "[Friends]" (show (length onlineIds) ++ " friends online") 0

-- | Wire CoarseLocationUpdate → GUIState.
wireNearbyUpdate :: GUIState -> [(Word8,Word8,Word8)] -> [String] -> Int -> IO ()
wireNearbyUpdate gs positions idStrs youIdx = do
  let count = min (length positions) (length idStrs)
  guiUpdateNearby gs (take count positions) (take count idStrs) youIdx

-- | Wire UUIDNameReply → GUIState.
wireNameReply :: GUIState -> String -> String -> String -> IO ()
wireNameReply gs idStr firstName lastName = do
  let name = if lastName == "Resident" then firstName
             else firstName ++ " " ++ lastName
  guiSetFriendName gs idStr name
  guiCacheName gs idStr name
  -- Update group member names if this agent is in any loaded group
  modifyIORef' (gsGroupMembers gs) $ Map.map $ \members ->
    map (\gmi -> if gmiAgentId gmi == idStr
                 then gmi { gmiName = T.pack name }
                 else gmi) members
  -- Update group profile founder name if matching
  modifyIORef' (gsGroupProfile gs) $ fmap $ \gpd ->
    if gpdFounderId gpd == idStr
    then gpd { gpdFounderName = T.pack name }
    else gpd

-- | Wire UUIDGroupNameReply → GUIState (About Land's group names).
wireGroupNameReply :: GUIState -> String -> String -> IO ()
wireGroupNameReply = guiCacheGroupName

-- | [BUSY-ONCE] Busy mode: the one line that says so.  Its kind is the one for automatic answers (20), which no viewer
-- answers.  A person gets it once until busy mode is switched, and only for words of their own (kind 0): never for an
-- automatic answer, an object, a message of the grid itself (no sender), nor anybody on the block list.  After Linden's
-- viewer 6ecec63: llimprocessing.cpp:534-567, llimview.cpp:4058, llagent.cpp:1627.  That viewer does not answer what the
-- grid had stored while we were away either.  This function cannot tell, so call it only where a live message comes in
-- ('ucOnIM'), never from 'wireInstantMessage': a login would then send answers.  What goes to everybody does get the
-- answer here; our parser does not hand us that mark.
answerWhenBusy :: GUIState -> (String -> Int -> IO ()) -> BS.ByteString -> String -> Int -> IO ()
answerWhenBusy gs send person personIdStr dialog = do
  busy <- readIORef (gsBusyMode gs)
  muted <- guiIsMuted gs personIdStr
  when (busy && not muted && dialog == 0 && BS.any (/= 0) person) $ do
    had <- atomicModifyIORef' (gsBusyAnswered gs) $ \s -> (Set.insert person s, Set.member person s)
    unless had $ do
      line <- readIORef (gsBusyMessage gs)
      send (T.unpack line) 20

-- | A group's list of notices, without their texts: 'gnBody' comes from text already fetched this session
-- (GroupNoticeRequest, IM 37), else stays empty. An entry without an id is no notice (the answer of a group that has
-- none) and is left out. Gives the number of notices. Receive thread.
wireGroupNoticesList :: GUIState -> LLUUID -> [(LLUUID, Word32, String, String, Bool, Word8)] -> IO Int
wireGroupNoticesList gs groupId listed = do
  let groupIdStr = uuidToString groupId
      notices = [ n | n@(noticeId, _, _, _, _, _) <- listed, not (isNull noticeId) ]
  myGroups <- readIORef (gsGroups gs)
  let groupName = maybe groupIdStr giName (find ((== groupIdStr) . giGroupId) myGroups)
  bodies <- GNB.nbBodies <$> readIORef (gsNoticeBodies gs)
  forM_ notices $ \(noticeId, sent, fromName, subject, _hasAttach, _assetType) -> do
    let nid = uuidBytes noticeId
        notice = GroupNotice
          { gnGroupId   = nid  -- reuse for notice ID
          , gnGroupName = T.pack groupName
          , gnSender    = T.pack fromName
          , gnSubject   = T.pack subject
          , gnBody      = Map.findWithDefault T.empty nid bodies
          , gnTime      = if sent == 0 then T.empty else T.pack (storedTimeText (posixSecondsToUTCTime (fromIntegral sent)))
          , gnNoticeId  = nid
          }
    atomicModifyIORef' (gsGroupNotices gs) $ \s ->
      let s' = s Seq.|> notice
      in (if Seq.length s' > 200 then Seq.drop 1 s' else s', ())
  pure (length notices)

-- | A message written while we were offline ("Viewer.OfflineMessages"), after the block list has loaded. Receive thread.
-- Returns when its raw copy may go.
wireStoredMessage :: GUIState -> (String -> IO ()) -> (String -> IO ()) -> OM.StoredIM -> IO (OM.Leave (IO SFW.Saved))
wireStoredMessage gs logConsole logConsoleInfo m = do
  let from = uuidToString (OM.siFrom m)
      name = OM.siName m
      text = OM.siText m
      route = IMD.imRoute (OM.siDialog m)
      written = posixSecondsToUTCTime (fromIntegral (OM.siTime m))
      key = uuidBytes (OM.siFrom m)
      usual t = wireInstantMessage gs logConsole logConsoleInfo key (uuidBytes (OM.siId m)) from name t (OM.siDialog m)
      atLogout act = act >> pure OM.LeaveAtLogout
  blocked <- guiIsMuted gs from
  -- [KEEP-STORED] This PC's file has the blocks of every account used here. Whom only that file blocks is not shown
  -- either (a block made with an older version stands nowhere else), but the message is not thrown away.
  own <- Set.member from <$> readIORef (gsBlockedByAccount gs)
  let shown = storedTimeText written
      fate = OM.storedFate blocked route
  putStrLn ("[OFFLINE-IM] type=" ++ show (OM.siDialog m) ++ " " ++ show fate ++ (if blocked && not own then ", copy kept" else ""))
  hFlush stdout
  case fate of
    OM.StoredDrop  -> pure (if own then OM.LeaveNow else OM.LeaveNot)
    OM.StoredStale -> atLogout $ guiAddChat gs "[System]" (OM.staleLine shown route name text) 0 >> guiNoteAway gs
    OM.StoredText  -> do
      -- [RE-LIVE] Not into gsLastIMFrom: this one arrives after the first live lines, and "/re" would go to its writer.
      logged <- guiAddIMMessageAt gs (Just written) key (T.pack name) (T.pack text) False
      logConsoleInfo $ "[IM] (" ++ shown ++ ") " ++ name ++ ": " ++ text
      guiNoteAway gs
      pure (maybe OM.LeaveAtLogout OM.LeaveAfter logged)
    OM.StoredChatLine -> atLogout $ usual ("(" ++ shown ++ ") " ++ text) >> guiNoteAway gs
    OM.StoredNotice   -> atLogout $ wireGroupNotice gs logConsoleInfo (Just written) (uuidBytes (OM.siId m)) name text >> guiNoteAway gs
    OM.StoredAsUsual  -> atLogout $ usual text

-- | A group notice (32) into the notices list: when it was written (Nothing = now), group, sender, text.
wireGroupNotice :: GUIState -> (String -> IO ()) -> Maybe UTCTime -> BS.ByteString -> String -> String -> IO ()
wireGroupNotice gs logConsoleInfo mWritten groupKey fromName message = do
  -- Message format: "subject|body" or just "subject" (split at the FIRST '|': GNB, QC'd)
  let (subject, body) = GNB.splitNoticeMessage (T.pack message)
      groupIdStr = uuidToString (LLUUID groupKey)
  groups <- readIORef (gsGroups gs)
  let groupName = case [giName g | g <- groups, giGroupId g == groupIdStr] of
        (n:_) -> T.pack n
        []    -> T.pack fromName
  guiAddGroupNoticeAt gs mWritten groupKey groupName (T.pack fromName) subject body
  logConsoleInfo $ "[GroupNotice] " ++ fromName ++ ": " ++ T.unpack subject

-- | Wire ImprovedInstantMessage → GUIState.
-- partnerKey/groupKey are raw 16-byte ByteStrings.
-- The wire Dialog byte is routed through 'IMD.imRoute' (the one table, keyed by the
-- LLMessage.InstantMessage names = the protocol docs' numbering); nothing here sends.
wireInstantMessage :: GUIState -> (String -> IO ()) -> (String -> IO ())
                   -> BS.ByteString -> BS.ByteString -> String -> String -> String -> Int -> IO ()
wireInstantMessage gs logConsole logConsoleInfo partnerKey groupKey fromAgentIdStr fromName message dialog = do
  muted <- guiIsMuted gs fromAgentIdStr
  ourAgent <- readIORef (gsOurAgentId gs)
  let route = IMD.imRoute dialog
  if muted && IMD.imRouteMutable route
    then pure ()
    else case route of
      RouteP2P -> do  -- P2P instant message (0)
        guiAddIMMessage gs partnerKey (T.pack fromName) (T.pack message) False
        writeIORef (gsLastIMFrom gs) (Just (partnerKey, T.pack fromName))
        logConsoleInfo $ "[IM] " ++ fromName ++ ": " ++ message
        -- Toast notification if this session isn't the active IM tab and not muted
        activeTab <- readIORef (gsActiveIMTab gs)
        imOpen <- do
          panels <- readIORef (gsPanelOpen gs)
          return $ Map.lookup "IM" panels == Just True
        sessions <- readIORef (gsIMSessions gs)
        let isActive = activeTab == Just partnerKey && imOpen || maybe False isWindowOpen (Map.lookup partnerKey sessions)
            sessionMuted = case Map.lookup partnerKey sessions of
              Just s  -> isMuted s
              Nothing -> False
        unless (isActive || sessionMuted) $ do
          dur <- readIORef (gsToastDuration gs)
          let preview = take 80 message
          _ <- guiAddToast gs (T.pack fromName)
                 (T.pack preview) [] BS.empty dur
          pure ()
      -- [IMC-3] Once we are in a group's chat the grid sends our own lines back too; the tab shows them already.
      RouteSessionSend | not (null ourAgent), fromAgentIdStr == ourAgent -> logConsoleInfo "[GroupIM] The group has our line"
      RouteSessionSend -> do  -- Group session message (17)
        let groupLabel = T.pack fromName
            -- #2a (2026-09-12): the sender name is shown by the renderer via the
            -- label (renderGCMsg), so baking "fromName: " into the body too rendered
            -- group chat as "Name: Name: message". Body carries the message only.
            msgText = T.pack message
        guiAddGroupIMMessage gs groupKey groupLabel msgText False
        logConsoleInfo $ "[GroupIM] " ++ fromName ++ ": " ++ message
        -- Toast notification if group session isn't the active IM tab and not muted
        activeTab <- readIORef (gsActiveIMTab gs)
        imOpen <- do
          panels <- readIORef (gsPanelOpen gs)
          return $ Map.lookup "IM" panels == Just True
        sessions <- readIORef (gsIMSessions gs)
        let isActive = activeTab == Just groupKey && imOpen || maybe False isWindowOpen (Map.lookup groupKey sessions)
            sessionMuted = case Map.lookup groupKey sessions of
              Just s  -> isMuted s
              Nothing -> False
        unless (isActive || sessionMuted) $ do
          dur <- readIORef (gsToastDuration gs)
          let preview = take 80 message
          _ <- guiAddToast gs (T.pack $ "[G] " ++ fromName)
                 (T.pack preview) [] BS.empty dur
          pure ()
      RouteObjectOffer -> do  -- An object offers an item (9): Accept (10) / Decline (11) toast
        -- The chat line records the offer; it claims nothing about delivery (the answer's outcome
        -- line follows it). A toast that times out sends nothing: the offer also waits in the
        -- pending-notification queue (like a teleport offer), so it can still be answered there.
        -- A store object's quoted name + SLURL shows as the name, then "at <region>"
        -- ('IMD.objectOfferParse'); the raw message stays in the pending notification and the log.
        let place = maybe "" (" " ++) (IMD.objectOfferPlace message)
        guiAddChat gs (IMD.objectOfferSender fromName) (IMD.objectOfferText message ++ place) 1
        logConsoleInfo $ "[FromTask] " ++ fromName ++ " offers: " ++ message
        void $ guiAddPendingNotif gs PendingObjectOffer
          (T.pack fromName) (T.pack message) (BS.take 16 partnerKey) (BS.take 16 groupKey) BS.empty
        _ <- guiAddQuestionToast gs (T.pack IMD.objectOfferTitle)
          -- One line each: the offer (+ the place), then what Decline does (OB4 t0061 ran them together).
          (T.pack $ fromName ++ ": " ++ IMD.objectOfferText message ++ place ++ "\n" ++ IMD.objectOfferDeclineNote)
          (T.pack "Accept", T.pack "Decline") (IMD.objectOfferPayload partnerKey groupKey) 120
        pure ()
      RouteObjectIM -> do  -- Object IM (19) or an object's alert IM (31): local chat
        guiAddChat gs fromName message 1 >> guiChatNews gs
        logConsoleInfo $ "[ObjectIM] " ++ fromName ++ ": " ++ message
      RouteConsole -> do  -- Console and chat history (21)
        guiAddChat gs "[System]" message 0 >> guiChatNews gs
        logConsoleInfo $ "[Console] " ++ fromName ++ ": " ++ message
      RouteLureOffer -> do  -- Teleport lure (offer) (22)
        logConsoleInfo $ "[TP Offer] " ++ fromName ++ ": " ++ message
        let tpMsg = if null message then "Come join me!" else message
        void $ guiAddPendingNotif gs PendingTPOffer
          (T.pack fromName) (T.pack tpMsg)
          partnerKey groupKey BS.empty
        dur <- readIORef (gsToastDuration gs)
        void $ guiAddToast gs (T.pack "Teleport Offer")
          (T.pack $ fromName ++ ": " ++ tpMsg) [] BS.empty dur
      RouteLureAccepted -> do  -- Teleport lure accepted by recipient (23)
        logConsoleInfo $ "[Teleport] " ++ fromName ++ " accepted your teleport offer"
        guiAddChat gs "[System]" (fromName ++ " accepted your teleport offer") 0 >> guiChatNews gs
      RouteLureDeclined -> do  -- Teleport lure declined by recipient (24)
        logConsoleInfo $ "[Teleport] " ++ fromName ++ " declined your teleport offer"
        guiAddChat gs "[System]" (fromName ++ " declined your teleport offer") 0 >> guiChatNews gs
      RouteTeleportRequest -> do  -- Someone asks us to offer them a teleport (26)
        logConsoleInfo $ "[TP Request] " ++ fromName ++ " wants to teleport to you"
        void $ guiAddPendingNotif gs PendingTPRequest
          (T.pack fromName)
          (T.pack $ if null message then "Wants to teleport to you" else message)
          partnerKey groupKey BS.empty
        dur <- readIORef (gsToastDuration gs)
        -- Unlogged: the pending notification's history line keeps the sender's own message.
        void $ guiAddToastUnlogged gs (T.pack "Teleport Request")
          (T.pack $ fromName ++ " wants to teleport to you") [] BS.empty dur
      RouteFriendOffer -> do  -- Friendship offered (38)
        logConsoleInfo $ "[Friendship] " ++ fromName ++ " offered friendship"
        let frMsg = if null message then "Wants to be your friend" else message
        _ <- guiAddPendingNotif gs PendingFriend
          (T.pack fromName) (T.pack frMsg)
          partnerKey groupKey BS.empty
        dur <- readIORef (gsToastDuration gs)
        -- Unlogged: the pending notification's history line keeps the sender's own message.
        _ <- guiAddToastUnlogged gs (T.pack "Friendship Request")
          (T.pack $ fromName ++ " wants to be your friend") [] BS.empty dur
        pure ()
      RouteInventoryOffer -> do  -- Inventory item offered by an avatar (4)
        logConsoleInfo $ "[Inventory] " ++ fromName ++ " offered: " ++ message
        -- UDP thread is the ONLY forcer of this list (PIN_SOLE_FORCER): the strings' spines and the new
        -- list spine are forced here before it is published; the Chars were already forced by the
        -- logConsoleInfo line above (same thread), so the render thread reads evaluated data only.
        length message `seq` length fromName `seq`
          modifyIORef' (gsInvOfferLog gs) (\l -> let l' = take 200 ((message, fromName) : l) in length l' `seq` l')
        let payload = partnerKey <> groupKey
        _ <- guiAddQuestionToast gs (T.pack "Inventory Offer")
          (T.pack $ fromName ++ " offers: " ++ message)
          (T.pack "Accept", T.pack "Decline") payload 120
        pure ()
      RouteInventoryAccepted -> do  -- The recipient accepted our inventory offer (5)
        logConsoleInfo $ "[Inventory] " ++ fromName ++ " accepted your inventory offer"
        void (noCopyOfferAnswered fromAgentIdStr)   -- a no-copy item: read its folder again
        guiAddChat gs "[System]" (fromName ++ " accepted your inventory offer") 0 >> guiChatNews gs
      RouteMessageBox -> do  -- MessageBox (system notification) (1)
        guiAddChat gs "[System]" message 0 >> guiChatNews gs
        logConsoleInfo $ "[System] " ++ fromName ++ ": " ++ message
      RouteGotoURL -> do  -- "Go to this URL" (28): a chat line; it opens only when the user clicks it
        logConsoleInfo $ "[URL] " ++ fromName ++ ": " ++ message
        guiAddChat gs fromName ("[URL] " ++ message) 1 >> guiChatNews gs
      RouteFriendAccepted -> do  -- Friendship accepted (39)
        logConsoleInfo $ "[Friendship] " ++ fromName ++ " accepted your friendship"
        guiAddFriend gs fromAgentIdStr fromName True 1 1  -- both see each other online, as on our own accept
      RouteFriendDeclined ->  -- Friendship declined (40)
        logConsoleInfo $ "[Friendship] " ++ fromName ++ " declined your friendship"
      RouteGroupInvite -> do  -- Group invitation (3): shown, not answerable yet (no buttons = no join, no fee)
        autoDecline <- readIORef (gsAutoDeclineGroupInvites gs)
        if autoDecline
          then logConsoleInfo $ "[Groups] Auto-declined group invite from " ++ fromName
          else do
            logConsoleInfo $ "[Groups] " ++ fromName ++ " invited you to a group (shown only; joining from OpenGirl isn't supported yet)"
            let invMsg = if null message then "You've been invited to join a group" else message
            dur <- readIORef (gsToastDuration gs)
            _ <- guiAddToast gs (T.pack "Group Invitation")
              (T.pack $ fromName ++ ": " ++ invMsg ++ "\nJoining from OpenGirl isn't supported yet.")
              [] BS.empty dur
            pure ()
      RouteGroupNotice -> do  -- Group notice (32)
        wireGroupNotice gs logConsoleInfo Nothing groupKey fromName message
        -- Toast notification
        _ <- guiAddToast gs (T.pack "Group Notice")
               (T.pack (fromName ++ ": ") <> fst (GNB.splitNoticeMessage (T.pack message)))
               [] BS.empty 15
        pure ()
      RouteNoticeText -> do  -- Group notice text we asked for (37; GroupNoticeRequest from the Groups "Read" button)
        -- Lands on a notice only when it is unambiguously that notice's (GNB.matchNoticeReply: the
        -- IM's ID = a requested notice id, else exactly one requested subject fits); otherwise dropped.
        -- Text only: an attachment on the notice is never accepted, declined or answered here.
        r <- atomicModifyIORef' (gsNoticeBodies gs) $ \nb ->
          let (res, nb') = GNB.applyNoticeReply groupKey (T.pack message) nb in (nb', res)
        case r of
          Right (nid, body) -> do
            -- B2b: atomic update (callback thread). Seq's fmap is lazy per element, so every row is
            -- forced HERE (foldr seq): no thunk of this update is left for the render thread to force.
            atomicModifyIORef' (gsGroupNotices gs) $ \s ->
              let s' = fmap (\gn -> if gnNoticeId gn == nid && T.null (gnBody gn) then gn { gnBody = body } else gn) s
              in foldr seq (s', ()) s'
            logConsoleInfo $ "[GroupNotice] Text received from " ++ fromName
                             ++ " (" ++ show (T.length body) ++ " chars)"
          Left why ->
            logConsoleInfo $ "[GroupNotice] Requested text " ++ why ++ ", not shown: " ++ take 60 message
      RouteInventoryDeclined -> do  -- The recipient declined our inventory offer (6)
        logConsoleInfo $ "[Inventory] " ++ fromName ++ " declined your inventory offer"
        -- A declined no-copy item is shown where the server puts it: those folders are read again.
        noCopy <- noCopyOfferAnswered fromAgentIdStr
        _ <- guiAddToast gs (T.pack "Offer Declined")
               (T.pack $ fromName ++ " declined your inventory offer"
                 ++ (if noCopy then ". If you had only one, look in its old folder, your Trash and Lost and Found." else ""))
               [] BS.empty (if noCopy then 20 else 8)
        pure ()
      RouteBusyReply -> do  -- Busy (do-not-disturb) auto-response (20)
        -- Show the busy response as a regular IM (grey text would be nice but we just mark it)
        let busyMsg = if null message then "(Busy auto-response)" else message
        guiAddIMMessage gs partnerKey (T.pack fromName) (T.pack $ "[Busy] " ++ busyMsg) False
        logConsoleInfo $ "[IM] " ++ fromName ++ " is busy: " ++ busyMsg
      RouteRegionRestart -> do  -- Region restart notification (kept on 12: see Viewer.IMDialog)
        -- Message contains seconds until restart
        let secs = case readMaybe message :: Maybe Int of
              Just s  -> s
              Nothing -> 120  -- default 2 min if parse fails
        now <- getCurrentTime
        let deadline = addUTCTime (fromIntegral secs) now
        writeIORef (gsRegionRestart gs) (Just deadline)
        guiAddChat gs "[SYSTEM]" ("Region restarting in " ++ show secs ++ " seconds!") 0
        logConsoleInfo $ "[Region] Restart in " ++ show secs ++ "s"
        _ <- guiAddToast gs "Region Restart"
               (T.pack $ "This region will restart in " ++ show (secs `div` 60) ++ " minutes")
               [] BS.empty (fromIntegral (min 30 secs))
        pure ()
      RouteGroupNotice33 -> do  -- 33 (kept: see Viewer.IMDialog) generic group notification
        guiAddChat gs "[Group]" (fromName ++ ": " ++ message) 0 >> guiChatNews gs
        logConsoleInfo $ "[GroupNotify] " ++ fromName ++ ": " ++ message
      RouteTypingStart -> guiSetIMTyping gs partnerKey True   -- Typing start (41)
      RouteTypingStop  -> guiSetIMTyping gs partnerKey False  -- Typing stop (42)
      RouteUnhandled -> logConsole $ "[IM] Unhandled dialog=" ++ show dialog
                      ++ " from " ++ fromName ++ ": " ++ message

-- | Wire ObjectPropertiesFamily → GUIState.
-- objectLookup resolves localId → fullID UUID string. ownerNameRequest sends a name request for the owner.
wireObjectProperties :: GUIState -> (String -> IO ()) -> String -> Word32 -> String -> String -> String
                     -> String -> Word32 -> Word32 -> Word8 -> Int
                     -> (String -> IO ()) -> IO ()
wireObjectProperties gs _logConsole fullIdStr localId name ownerStr desc
                     groupStr ownerMask nextOwnerMask saleType salePrice
                     ownerNameRequest = do
  unless (null name) $
    guiCacheObjectName gs fullIdStr (T.pack name)
  -- The object menu opened on this object asked for these properties: tell it whether the
  -- object is ours ("Attach to Skull" is offered only then) and what it is called.
  ourAgent <- readIORef (gsOurAgentId gs)
  guiSetContextMenuOwned gs localId
    (not (null ourAgent) && map toLower ownerStr == map toLower ourAgent)
    (ownerMask .&. 0x8000 /= 0)   -- [STEP-A] PERM_COPY: gates "Take Copy"
    name
  -- Duet 81: a tip-jar click opened the Pay window before the name was known; name it now.
  unless (null fullIdStr) $ guiSetPayDialogName gs fullIdStr name
  maybePick <- readIORef (gsPickedObject gs)
  case maybePick of
    Just po | poLocalID po == localId -> do
      let po' = po { poName = if null name then poName po else T.pack name
                   , poOwnerUUID = T.pack ownerStr
                   , poDescription = T.pack desc
                   , poGroupUUID = T.pack groupStr
                   , poOwnerMask = ownerMask
                   , poNextOwnerMask = nextOwnerMask
                   , poSaleType = saleType
                   , poSalePrice = salePrice
                   }
      guiSetPick gs po'
      unless (null ownerStr || ownerStr == "00000000-0000-0000-0000-000000000000") $ do
        cached <- guiLookupName gs ownerStr
        case cached of
          Just _  -> pure ()
          Nothing -> ownerNameRequest ownerStr
    _ -> pure ()
  -- Also update BuildState if this object is currently selected
  bs <- readIORef (gsBuildState gs)
  when (localId `elem` bsSelectedObjects bs) $ do
    let permC = ownerMask .&. 0x00008000 /= 0  -- PERM_COPY
        permM = ownerMask .&. 0x00004000 /= 0  -- PERM_MODIFY
        permT = ownerMask .&. 0x00002000 /= 0  -- PERM_TRANSFER
    let ownerName = case ownerStr of
          "" -> "(unknown)"
          _  -> ownerStr
    mOwnerName <- guiLookupName gs ownerStr
    let ownerDisplay = T.pack (case mOwnerName of { Just n -> n; Nothing -> ownerName })
    guiSetBuildObjectProperties (gsBuildState gs)
      (T.pack name) (T.pack desc) ownerDisplay permC permM permT

-- | Wire MoneyBalanceReply → GUIState.
wireMoneyBalance :: GUIState -> (String -> IO ()) -> Int -> String -> IO ()
wireMoneyBalance gs logConsoleInfo balance desc = do
  oldBal <- readIORef (gsBalance gs)
  guiSetBalance gs balance
  unless (null desc) $ do
    logConsoleInfo $ "[L$] Balance: " ++ show balance ++ " (" ++ desc ++ ")"
    -- Show toast if balance changed and we have a description
    let diff = balance - oldBal
    when (diff /= 0) $ do
      let diffStr = if diff > 0 then "+L$" ++ show diff else "L$" ++ show diff
      _ <- guiAddToast gs (T.pack diffStr)
             (T.pack desc) [] BS.empty 6
      pure ()

-- | Wire ScriptDialog → GUIState.
wireScriptDialog :: GUIState -> (String -> IO ()) -> BS.ByteString -> String -> String -> Int -> [String] -> IO ()
wireScriptDialog gs logConsole objectIdBytes objName message channel buttons = do
  let sd = ScriptDialogData
        { sdObjectID = objectIdBytes
        , sdObjectName = T.pack objName
        , sdMessage = T.pack message
        , sdChannel = channel
        , sdButtons = map T.pack buttons
        }
  guiSetScriptDialog gs sd
  logConsole $ "[Dialog] " ++ objName ++ ": " ++ message

-- | Wire LoadURL (Low 194) → the llLoadURL prompt (Viewer.ScriptPrompts). The prompt replaces an earlier one and
-- opens nothing by itself. The owner's name (a group's when OwnerIsGroup) is asked for once per session, only when
-- no name is known (Viewer.NameLookup.claimLookups); the prompt shows the UUID until the reply lands.
wireLoadURL :: GUIState -> ([(LookupKind, LLUUID)] -> IO ()) -> (String -> IO ()) -> ScriptPrompts.LoadURLMsg -> IO ()
wireLoadURL gs requestNames logConsole m = do
  guiSetLoadURL gs m
  resolve <- guiPartyResolver gs
  let known k u = resolve k u /= Nothing
      kind = if ScriptPrompts.luOwnerIsGroup m then GroupName else AgentName
  claimed <- atomicModifyIORef' (gsNameLookupsSent gs) $ \sent ->
    let (now, sent') = claimLookups known sent [(kind, ScriptPrompts.luOwnerID m)] in (sent', now)
  unless (null claimed) $ requestNames claimed
  logConsole $ "[LoadURL] " ++ T.unpack (ScriptPrompts.luObjectName m) ++ " offers a link: " ++ T.unpack (ScriptPrompts.luURL m)

-- | Wire ScriptTeleportRequest (Low 195) → the llMapDestination prompt (Viewer.ScriptPrompts). Runs on the UDP
-- thread, the sole forcer of the offer (PIN_SOLE_FORCER(gsScriptTpPrompt)): the parser already evaluated it fully and
-- 'guiSetScriptTp' publishes it; hs-render only reads it. A new offer replaces an unanswered one. Replacements are
-- counted in one-minute windows and a window that replaced any is logged once when it closes, so an object that
-- spams offers shows in the log without one line per offer.
wireScriptTeleport :: GUIState -> (String -> IO ()) -> ScriptPrompts.ScriptTeleportMsg -> IO ()
wireScriptTeleport gs logConsole m = do
  replaced <- guiSetScriptTp gs m
  now <- getMonotonicTime
  closed <- guiStepScriptTpWindow gs now replaced
  case closed of
    Just n -> putStrLn $ "[SCRIPTTP] " ++ show n
      ++ " unanswered map-destination offer(s) were replaced by newer ones in the last window (60 s or longer)"
    Nothing -> pure ()
  logConsole $ "[MapDestination] " ++ T.unpack (ScriptPrompts.stObjectName m) ++ " suggests a teleport to "
    ++ T.unpack (ScriptPrompts.scriptTpPlace m)

-- | Wire SimStats → GUIState.
wireSimStats :: GUIState -> Float -> Float -> Float -> Int -> Int -> IO ()
wireSimStats = guiUpdateSimStats

-- | Wire ParcelProperties → GUIState. @general@ arrives forced (EventQueue: sole forcer).
-- requestNames sends the name lookups About Land still needs (owner, group): each
-- UUID once per session, only if no name is known (Viewer.NameLookup.claimLookups).
wireParcelProperties :: GUIState -> ([(LookupKind, LLUUID)] -> IO ()) -> String -> String -> String -> ParcelGeneral -> IO ()
wireParcelProperties gs requestNames pName pDesc musicURL general = do
  oldParcel <- readIORef (gsParcelName gs)
  let newParcel = T.pack pName
  writeIORef (gsParcelName gs) newParcel
  writeIORef (gsParcelDesc gs) (T.pack pDesc)
  writeIORef (gsParcelMusicURL gs) $! T.pack musicURL   -- forced here: this thread and the render thread both read it
  writeIORef (gsParcelGeneral gs) $! general
  -- UDP and EQ both deliver parcel data, so the sent set is claimed atomically.
  resolve <- guiPartyResolver gs
  let known k u = resolve k u /= Nothing
  claimed <- atomicModifyIORef' (gsNameLookupsSent gs) $ \sent ->
    let (now, sent') = claimLookups known sent (parcelLookups general) in (sent', now)
  unless (null claimed) $ requestNames claimed
  -- Show parcel change toast when entering a new parcel (skip initial empty→set)
  when (not (T.null oldParcel) && oldParcel /= newParcel && not (T.null newParcel)) $ do
    -- MAP-4: About Land's own rows (Viewer.ParcelMusicCore.parcelPermRows): build=0x40, scripts=0x2.
    -- The old values (build=0x2, script=0x4) decoded ALLOW_OTHER_SCRIPTS / FOR_SALE.
    let permStr = T.pack (parcelToastPerms (pgFlags general))
        descLine = if null pDesc || pDesc == " " then "" else "\n" <> T.pack pDesc
        musicLine = if null musicURL then "" else "\nMusic: " <> T.pack (take 60 musicURL)
    _ <- guiAddToast gs ("Parcel: " <> newParcel) (permStr <> descLine <> musicLine) [] BS.empty 5.0
    -- Record teleport history on parcel change (covers TPs + region crossings)
    regionName <- readIORef (gsRegionNameCache gs)
    (cx, cy, cz) <- readIORef (gsCamPosCache gs)
    guiAddTeleportHistory gs regionName cx cy cz
    pure ()

-- | Received tab: names for the last owners a fetch reply named. Called by the fetch merge when the
-- reply lands (InventoryHandler.mergeFetchResultWith), never from the frame. Each id is asked once per
-- session and only if no name is known (claimLookups over the same sent set About Land uses); our own
-- id is never asked. The ids are parsed UUIDs (strict bytes); the reply fills gsNameCache through
-- wireNameReply on the UDP thread, as for every other name.
wireInventoryNames :: GUIState -> ([LLUUID] -> IO ()) -> [LLUUID] -> IO ()
wireInventoryNames _ _ [] = pure ()
wireInventoryNames gs requestNames owners = do
  ourAgent <- readIORef (gsOurAgentId gs)
  resolve <- guiPartyResolver gs
  let known k u = resolve k u /= Nothing
      wanted = [ (AgentName, u) | u <- owners, uuidToString u /= ourAgent ]
  claimed <- atomicModifyIORef' (gsNameLookupsSent gs) $ \sent ->
    let (now, sent') = claimLookups known sent wanted in (sent', now)
  unless (null claimed) $ requestNames [ u | (_, u) <- claimed ]

-- | Wire AvatarPropertiesReply → GUIState.
-- partnerNameRequest sends a name request for the partner UUID if not cached.
-- The FL picture, FL text and profile URL are kept for profile Save (it sends every field back).
wireAvatarProperties :: GUIState -> String -> String -> String -> String -> String -> String -> String
                     -> String -> Word32 -> Bool -> (String -> IO ()) -> IO ()
wireAvatarProperties gs avIdStr imageId flImageId partnerId aboutText flAboutText bornOn profileURL flags
                     readToEnd partnerNameRequest = do
  nameCache <- readIORef (gsNameCache gs)
  let name = case Map.lookup avIdStr nameCache of
        Just n  -> n
        Nothing -> avIdStr
  guiSetProfile gs $ AvatarProfile
    { apAvatarId  = avIdStr
    , apName      = name
    , apImageId   = imageId
    , apPartnerId = partnerId
    , apAboutText = aboutText
    , apBornOn    = bornOn
    , apFlags     = flags
    , apFLImageId   = flImageId
    , apFLAboutText = flAboutText
    , apProfileURL  = profileURL
    , apReadToEnd   = readToEnd
    }
  unless (null partnerId || partnerId == "00000000-0000-0000-0000-000000000000") $
    unless (Map.member partnerId nameCache) $
      partnerNameRequest partnerId

-- | Populate groups list from login data.
wireGroupList :: GUIState -> (String -> IO ()) -> [(String, String, String)] -> IO ()
wireGroupList gs logConsoleInfo groups = do
  let groupInfos = [ GroupInfo gid gname gtitle | (gid, gname, gtitle) <- groups ]
  writeIORef (gsGroups gs) groupInfos
  guiRetitleGroupSessions gs
  putStrLn $ "[Groups] Login seed: " ++ show (length groups) ++ " groups"
  hFlush stdout
  logConsoleInfo $ "[Groups] Loaded " ++ show (length groups) ++ " groups from login"

{-# INLINE wireAgentGroupDataUpdate #-}
-- | Wire AgentGroupDataUpdate (event queue or UDP) → @gsGroups@.
--
-- This is the AUTHORITATIVE group list and it REPLACES what is there. The
-- login reply's @group-list@ is only a seed: it is optional, often partial,
-- and on some accounts absent entirely — which is how the Groups button ended
-- up showing notice badges over an empty table (owner report, 2026-09-13).
--
-- The event carries no group TITLE, so the title already held for a given
-- GroupID is carried forward (login seed, or a later GroupTitlesReply) and a
-- group we are seeing for the first time gets "". UUID strings are compared
-- case-folded because the login seed and the wire decoders do not have to
-- agree on hex case.
--
-- @transport@ is "eq" or "udp" and only tags the log line.
wireAgentGroupDataUpdate :: GUIState -> (String -> IO ()) -> String
                         -> [(String, String)] -> IO ()
wireAgentGroupDataUpdate gs logConsoleInfo transport groups = do
  existing <- readIORef (gsGroups gs)
  let titles = Map.fromList [ (lowerStr (giGroupId gi), giTitle gi)
                            | gi <- existing, not (null (giTitle gi)) ]
      groupInfos = [ GroupInfo gid gname
                       (Map.findWithDefault "" (lowerStr gid) titles)
                   | (gid, gname) <- groups ]
  writeIORef (gsGroups gs) groupInfos
  -- A group IM that arrived before this list is titled with the group id; name it now.
  guiRetitleGroupSessions gs
  -- stdout, not just the in-viewer console: this is the line that tells us
  -- from a run log whether the list ever arrived at all.
  putStrLn $ "[Groups] AgentGroupDataUpdate: " ++ show (length groupInfos)
          ++ " groups (" ++ transport ++ ")"
  hFlush stdout
  logConsoleInfo $ "[Groups] " ++ show (length groupInfos) ++ " groups"

{-# INLINE lowerStr #-}
-- | ASCII lowercase — UUID hex only, so no locale/Unicode concerns.
lowerStr :: String -> String
lowerStr = map toLower

-- ---------------------------------------------------------------------------
-- ChatterBox EQG event wiring
-- ---------------------------------------------------------------------------

{-# INLINE sessionKeyOf #-}
-- | Session-key encoding for the group-chat maps.
--
-- ⚠ LOAD-BEARING, and it was wrong here until 2026-08-02. @gsIMSessions@ and
-- @gsGroupChatSessions@ are keyed by the UUID's RAW 16 BYTES (@uuidBytes@) —
-- see @wireInstantMessage@ below and @CallbackWiring.hs@'s ChatterBox lambda.
-- @ChatPanel.hs@ INTERSECTS the two maps:
--
-- > Map.filterWithKey (\\k s -> isGroup s && Map.member k gcSessions) sessions
--
-- so any writer using a different encoding is invisible to the panel rather
-- than merely misfiled. These three wireChatterBox* functions previously keyed
-- by @BS8.pack sessionIdStr@ (the 36-CHARACTER STRING), so simply un-shadowing
-- them — the fix the 2026-07-26 bug hunt prescribed — would have reproduced the
-- exact "No group conversations" symptom it was meant to cure, while also
-- minting a duplicate IM session under the string key. Convert at the boundary.
sessionKeyOf :: String -> Maybe BS.ByteString
sessionKeyOf = fmap uuidBytes . uuidFromString

{-# INLINE wireChatterBoxInvitation #-}
-- | Wire ChatterBoxInvitation EQG event → GUIState.
-- Creates the group IM session and a GroupChatSession entry.
-- sessionID, fromID, fromName, message, dialogType
wireChatterBoxInvitation :: GUIState -> (String -> IO ()) -> String -> String
                         -> String -> String -> Int -> IO ()
wireChatterBoxInvitation gs logConsole sessionIdStr fromId fromName message dialogType = do
  ourAgent <- readIORef (gsOurAgentId gs)
  case (dialogType, sessionKeyOf sessionIdStr, sessionKeyOf fromId) of
    (22, Just lureKey, Just senderKey) ->
      wireInstantMessage gs logConsole logConsole senderKey lureKey
        fromId fromName message dialogType
    (26, Just requestKey, Just senderKey) ->
      wireInstantMessage gs logConsole logConsole senderKey requestKey
        fromId fromName message dialogType
    (22, _, _) -> logConsole $ "[TP Offer] ChatterBoxInvitation has invalid UUIDs"
    (26, _, _) -> logConsole $ "[TP Request] ChatterBoxInvitation has invalid UUIDs"
    (_, Nothing, _) -> logConsole $ "[GroupChat] Invitation: bad session UUID: "
                                  ++ maskGroupId sessionIdStr
    (_, Just _, _) | not (null ourAgent), fromId == ourAgent -> pure ()   -- [IMC-3] our own line, back from the grid
    (_, Just sessionKey, _) -> do
      -- [IMC-3] An invitation = the grid does not count us in this chat: the next line we type asks first.
      guiGroupNotJoined gs sessionKey
      -- [GROUP-BLOCKED] A blocked person's line shows nowhere, as in a chat we are in ('wireInstantMessage').
      blocked <- guiIsMuted gs fromId
      unless blocked $ groupLine sessionKey
  where
    groupLine sessionKey = do
      let groupLabel = T.pack fromName
          -- ChatterBoxInvitation delivers session MESSAGES as well as genuine
          -- invitations (the name is historical), and in practice the message
          -- case dominates. Render it as a chat line, NOT as "Invitation: ...";
          -- the previous body of this function used the latter, which is one
          -- reason it was bypassed by an inline lambda instead of being called.
          -- The renderer prefixes the line's sender label (imFrom = fromName here), so the body
          -- carries the message only; "fromName: " in the body rendered "Name: Name: message"
          -- (the dialog-17 path fixed the same double label in #2a, 2026-09-12).
          msgText = T.pack message
      -- 1. The IM-map entry. This half already worked via the inline lambda.
      guiAddGroupIMMessage gs sessionKey groupLabel msgText False
      -- 2. ⭐ THE MISSING WRITE. ChatPanel.hs intersects gsIMSessions with
      --    gsGroupChatSessions, and NOTHING wrote the latter — so the Group
      --    Chat panel read "No group conversations" forever while these very
      --    messages landed correctly in the IM window. That divergence is why
      --    it presented as buggy rather than as never-wired.
      guiAddGroupChatSession gs sessionKey groupLabel
      -- 3. Toast, unless the session is already the focused tab or is muted.
      activeTab <- readIORef (gsActiveIMTab gs)
      panels    <- readIORef (gsPanelOpen gs)
      sessions  <- readIORef (gsIMSessions gs)
      let imOpen   = Map.lookup "IM" panels == Just True
          isActive = activeTab == Just sessionKey && imOpen || maybe False isWindowOpen (Map.lookup sessionKey sessions)
          sessionMuted = maybe False isMuted (Map.lookup sessionKey sessions)
      unless (isActive || sessionMuted) $ do
        dur <- readIORef (gsToastDuration gs)
        _ <- guiAddToast gs (T.pack $ "[G] " ++ fromName)
               (T.pack (take 80 message)) [] BS.empty dur
        pure ()
      logConsole $ "[GroupChat] Invitation for session " ++ maskGroupId sessionIdStr
                ++ " from " ++ fromName ++ " (dialog=" ++ show dialogType ++ ")"

{-# INLINE wireChatterBoxSessionStart #-}
-- | Wire ChatterBoxSessionStartReply EQG event → GUIState.
-- sessionID, success
wireChatterBoxSessionStart :: GUIState -> (String -> IO ()) -> String -> Bool -> IO ()
wireChatterBoxSessionStart gs logConsole sessionIdStr success =
  case sessionKeyOf sessionIdStr of
    Nothing -> logConsole $ "[GroupChat] SessionStart: bad session UUID: "
                         ++ maskGroupId sessionIdStr
    Just sessionKey -> do
      waiting <- guiGroupStartAnswer gs sessionKey success
      if success
        then do
          -- [IMC-3] The Group Chat panel lists what is in this map.  Only an invitation used to put a chat there, and
          -- somebody who is in the chat gets none.
          title <- maybe "" isPartnerName . Map.lookup sessionKey <$> readIORef (gsIMSessions gs)
          guiAddGroupChatSession gs sessionKey title
          -- Mark session as active
          modifyIORef' (gsGroupChatSessions gs) $
            Map.adjust (\gc -> gc { gcSessionActive = True }) sessionKey
          logConsole $ "[GroupChat] Session started: " ++ maskGroupId sessionIdStr
        else do
          -- Session failed — notify via system message in the session
          guiAddGroupIMMessage gs sessionKey "System"
            (groupNotSent "This group's chat could not be opened." waiting) False
          logConsole $ "[GroupChat] Session start FAILED: " ++ maskGroupId sessionIdStr

{-# INLINE wireChatterBoxSessionEvent #-}
-- | [IMC-3] Wire ChatterBoxSessionEventReply → GUIState: the grid took a line of ours (nothing to do) or refused it.
-- sessionID, event ("message" = a line), error code, success
wireChatterBoxSessionEvent :: GUIState -> (String -> IO ()) -> String -> String -> String -> Bool -> IO ()
wireChatterBoxSessionEvent gs logConsole sessionIdStr event err success = unless success $ do
  logConsole $ "[GroupChat] The grid refused " ++ show event ++ " (" ++ show err ++ "): " ++ maskGroupId sessionIdStr
  case sessionKeyOf sessionIdStr of
    Just sessionKey | event `elem` ["message", "message_session_event"] -> do
      guiGroupNotJoined gs sessionKey
      guiAddGroupIMMessage gs sessionKey "System"
        ("Your message did not reach the group. "
         <> (if err `elem` ["muted", "muted_error"] then "A group moderator has turned off your text chat."
                                                    else "Please send it again.")) False
    _ -> pure ()

{-# INLINE wireChatterBoxAgentListUpdate #-}
-- | Wire ChatterBoxSessionAgentListUpdates EQG event → GUIState.
-- sessionID, [(agentID, transition "ENTER"/"LEAVE")]
-- It fills the Group Chat panel's list of people and nothing else.  The grid names everybody in the chat once it has let
-- us in, then each one who comes or goes.  Each used to be a line in the tab ("X joined the session."), counted as unread:
-- a tab keeps 500 lines, so a big group's people pushed the talk out of it, and they opened a closed tab again.
-- askNames asks the grid for the names of those we do not know yet; the answers come through wireNameReply.
wireChatterBoxAgentListUpdate :: GUIState -> (String -> IO ()) -> ([LLUUID] -> IO ())
                              -> String -> [(String, String)] -> IO ()
wireChatterBoxAgentListUpdate gs logConsole askNames sessionIdStr agents =
  case sessionKeyOf sessionIdStr of
    Nothing -> logConsole $ "[GroupChat] AgentList: bad session UUID: "
                         ++ maskGroupId sessionIdStr
    Just sessionKey -> applyUpdates sessionKey
  where
    applyUpdates sessionKey = do
      nameCache <- readIORef (gsNameCache gs)
      mapM_ (\(agentId, transition) -> do
        let agentName = case Map.lookup agentId nameCache of
              Just n  -> T.pack n
              Nothing -> T.pack (take 8 agentId ++ "...")
        case transition of
          "ENTER" -> guiGroupChatAgentEnter gs sessionKey (T.pack agentId) agentName
          "LEAVE" -> guiGroupChatAgentLeave gs sessionKey (T.pack agentId)
          _ -> pure ()
        ) agents
      askNames [ who | (agentId, "ENTER") <- agents, not (Map.member agentId nameCache)
                     , Just who <- [uuidFromString agentId] ]
      logConsole $ "[GroupChat] Agent list update for session " ++ maskGroupId sessionIdStr
                ++ ": " ++ show (length agents) ++ " changes"

-- | Wire AvatarPicksReply → GUIState.
-- Called with the parsed picks for the currently viewed profile.
wireProfilePicks :: GUIState -> (String -> IO ()) -> String -> [(String, String, String, String, Float, Float, Float)] -> IO ()
wireProfilePicks gs logConsoleInfo avIdStr picks = do
  maybeProfile <- readIORef (gsProfile gs)
  case maybeProfile of
    Just prof | apAvatarId prof == avIdStr -> do
      let ppList = [ ProfilePick
                     { ppPickId    = pid
                     , ppName      = T.pack pname
                     , ppDesc      = T.pack pdesc
                     , ppSimName   = T.pack psim
                     , ppPosGlobal = (px, py, pz)
                     }
                   | (pid, pname, pdesc, psim, px, py, pz) <- picks ]
      guiSetProfilePicks gs ppList
      logConsoleInfo $ "[Profile] Loaded " ++ show (length picks) ++ " picks for " ++ apName prof
    _ -> logConsoleInfo $ "[Profile] Picks for " ++ avIdStr ++ " ignored (different profile open)"
{-# INLINE wireProfilePicks #-}

-- | [RIGHTS] ChangeUserRights: what one side of a friendship lets the other do has changed.  The message names who GIVES the
-- rights and who gets them: a friend's change names the friend first and us second, and our own change comes back to us with us
-- first and the friend second (github.com/secondlife/viewer, indra/newview/llcallingcard.cpp, LLAvatarTracker::processChange).
-- We read the second one only, as the friend who gave us the rights: our own change stood on the friend's side of the list, and
-- a friend's change was never seen.
wireFriendRightsUpdate :: GUIState -> (String -> IO ()) -> LLUUID -> LLUUID -> LLUUID -> Int -> IO ()
wireFriendRightsUpdate gs logConsoleInfo ourselves giver receiver rights = do
  let weGive = giver == ourselves
      friend = uuidToString (if weGive then receiver else giver)
      change fi = if weGive then fi { fiRightsGiven = rights } else fi { fiRightsHas = rights }
      may = [ word | (right, word) <- [(friendRightCanSeeOnline, "online"), (friendRightCanSeeMap, "map"), (friendRightCanModifyObjects, "edit")]
                   , rights .&. right /= 0 ]
  -- Atomic: names and online marks are written from other threads (B2b).
  known <- atomicModifyIORef' (gsFriends gs) $ \friends ->
    (Map.adjust change friend friends, fiName <$> Map.lookup friend friends)
  case known of
    Just name -> logConsoleInfo $ "[Friends] " ++ (if weGive then "You let " ++ T.unpack name else T.unpack name ++ " lets you")
                   ++ ": " ++ (if null may then "nothing" else unwords may)
    Nothing -> pure ()
{-# INLINE wireFriendRightsUpdate #-}
