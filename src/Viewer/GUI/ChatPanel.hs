{-# LANGUAGE OverloadedStrings #-}
-- | Group IM chat panel with per-session tabs, unread badges,
-- typing indicators, and per-participant mute.
-- Wired via ChatterBox EQG events dispatched in EventQueue.hs.
module Viewer.GUI.ChatPanel
  ( renderGroupChatPanel
  , handleGroupChatEvent
  , ChatBoxes, chatBoxes, chatBoxMap, chatBoxOwner, chatBoxLine
  , chatWindowSize, imClearCmds
  ) where

import Control.Monad (forM_)
import Data.IORef
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Word (Word32)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
import qualified Data.ByteString as BS
import System.IO.Unsafe (unsafePerformIO)

import Viewer.UIFFI (setInputBuf)
import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand, panelWindowWithTitle)
import Viewer.GUI.PanelState
import qualified Viewer.GUI.WidgetIds as W

-- | The panel's tab strip and its search box; its tabs are 'W.IMGroupTab', its buttons 'W.groupChatButton'.
gcTabBarId, gcSearchInputId :: Word32
gcTabBarId      = 9100
gcSearchInputId = 9101

-- The conversations' text boxes ----------------------------------------------

-- [CHATBOX] Every conversation has ONE text box from its first drawing until it closes, and it is the same one in its
-- tab, in its pop-out window and in the Group Chat panel. The boxes used to be numbered by the conversation's place in
-- the list (key order), and the places shift when another one opens. So a line went to whoever had the place by the time
-- Enter arrived (the list on screen is up to 5 frames old), and the box lost the keyboard while you were typing in it.

-- | Conversation to text box. The engine keeps a buffer of its own for each of 1100-1199 (engine/ui_input_buffers.h).
type ChatBoxes = Map.Map BS.ByteString Word32

-- | The box given out last, and who has which. PIN_RENDER: drawing and UI events, both on hs-render.
{-# NOINLINE chatBoxesRef #-}
chatBoxesRef :: IORef (Word32, ChatBoxes)
chatBoxesRef = unsafePerformIO (newIORef (1199, Map.empty))

{-# INLINE chatBoxes #-}
-- | For drawing: these are all the conversations now. A new one gets an empty box, one that has closed gives its box
-- back, and all others keep theirs. A box that came back is the last to be given out again. With more than 100
-- conversations the newest ones have none ('chatBoxLine' says so).
chatBoxes :: [BS.ByteString] -> IO ChatBoxes
chatBoxes keys = do
  (lastBox, boxes) <- readIORef chatBoxesRef
  if Map.keys boxes == keys then pure boxes else do
    let kept  = Map.restrictKeys boxes (Set.fromList keys)
        taken = Set.fromList (Map.elems kept)
        given = zip (filter (`Map.notMember` kept) keys)
                    (filter (`Set.notMember` taken) ([lastBox + 1 .. 1199] ++ [1100 .. lastBox]))
        now   = Map.union kept (Map.fromList given)
        final = if null given then lastBox else snd (last given)
    forM_ given $ \(_, box) -> setInputBuf box ""
    now `seq` final `seq` writeIORef chatBoxesRef (final, now)
    pure now

{-# INLINE chatBoxMap #-}
-- | Who has which box, as drawn last.
chatBoxMap :: IO ChatBoxes
chatBoxMap = snd <$> readIORef chatBoxesRef

{-# INLINE chatBoxOwner #-}
-- | The conversation this box belongs to.
chatBoxOwner :: Word32 -> IO (Maybe BS.ByteString)
chatBoxOwner box = (\boxes -> listToMaybe [ key | (key, b) <- Map.toList boxes, b == box ]) <$> chatBoxMap

{-# INLINE chatBoxLine #-}
-- | The text box of this conversation; it grows up to this many rows (0 = one row).
chatBoxLine :: ChatBoxes -> BS.ByteString -> Float -> UICmd
chatBoxLine boxes key rows = case Map.lookup key boxes of
  Just box -> InputTextChat box "" rows
  Nothing  -> UIText "100 conversations are open. Close one to write here."

{-# INLINE chatWindowSize #-}
-- | The size a window with a conversation has when it opens for the first time, and the smallest it can have, in pixels at
-- interface scale 1. Both grow with the scale, as the text and the buttons do: in plain pixels they left no room for a
-- single line of messages. The smallest size keeps about five lines. The engine holds the window to it whenever it draws
-- it, so a smaller size from a saved layout grows too, and it caps both to the screen.
chatWindowSize :: Float -> (Float, Float) -> (Float, Float) -> [UICmd]
chatWindowSize scale (w, h) (minW, minH) =
  [SetWindowSize (w * scale) (h * scale), SetWindowMinSize (minW * scale) (minH * scale)]

{-# INLINE imClearCmds #-}
-- | "Clear", and the question it asks first, with the name in it: there is no way back. The words come where "Clear" was
-- and "Keep them" stands first, so a double click on "Clear" never says yes.
imClearCmds :: Bool -> (W.IMButton -> Word32) -> Text -> [UICmd]
imClearCmds asked btn name
  | asked     = [ UIText ("Clear all messages with " <> name <> "? This can't be undone.")
                , ButtonWrap (btn W.IMClearNo) "Keep them", SameLine, ButtonWrap (btn W.IMClearYes) "Clear them" ]
  | otherwise = [ SameLine, ButtonWrap (btn W.IMClear) "Clear" ]

{-# INLINE renderGroupChatPanel #-}
-- | Render the Group IM panel. Shows a tab bar with one tab per
-- active group chat session, unread badges, typing indicators,
-- participant lists with per-participant mute, and message history.
--
-- @renderBody@ draws a message body: Panels passes the 1:1 IM path
-- (@renderTextWithURLs . replaceEmoji@), which splits long text to the 127-byte
-- UI field and makes URLs clickable. It lives in Panels, which imports this module.
renderGroupChatPanel :: (Text -> [UICmd]) -> GUIState -> IO [UICmd]
renderGroupChatPanel renderBody gs = do
  guiRetitleGroupSessions gs
  sessions   <- readIORef (gsIMSessions gs)
  boxes      <- chatBoxes (Map.keys sessions)
  imSlots    <- guiIMSlots gs (Map.keys sessions)
  gcSessions <- readIORef (gsGroupChatSessions gs)
  activeKey  <- readIORef (gsGroupChatActiveTab gs)
  gcSearch   <- readIORef (gsGroupChatSearch gs)
  scale      <- readIORef (gsUiScale gs)
  names      <- readIORef (gsNameCache gs)
  peopleShown <- readIORef (gsGroupPeopleShown gs)
  clearAsk   <- readIORef (gsIMClearAsk gs)
  -- NAMED-1: one-shot force-select. Use this frame's value, then clear so ImGui
  -- owns the selection on subsequent frames (no every-frame SetSelected fighting clicks).
  forceSelect <- readIORef (gsGroupChatTabForceSelect gs)
  writeIORef (gsGroupChatTabForceSelect gs) False

  -- Filter to group-only IM sessions
  let groupSessions = Map.filterWithKey (\k s -> isGroup s
                        && Map.member k gcSessions) sessions
      -- The list of people gets its own room, so the messages keep theirs.
      placed people = chatWindowSize scale (540, 500 + peopleRoom people) (380, 400 + peopleRoom people)
  if Map.null groupSessions
    then return $ placed [] ++
                [
                -- ### so the empty-state window shares ImGui identity with the
                -- populated one below; with "##" the two titles hashed differently
                -- and the window was destroyed/recreated (losing dock, size and
                -- position) the moment the first group conversation arrived.
                  panelWindowCommand "GroupChat"
                , ColorText "No group conversations" 0.5 0.5 0.5
                , UIText "Join a group chat from the Groups panel,"
                , UIText "or wait for a ChatterBox invitation."
                , EndWindow
                ]
    else do
      let sessionList = Map.toList groupSessions
          -- Resolve current tab
          currentTab = case activeKey of
            Just k | Map.member k groupSessions -> k
            _ -> fst (head sessionList)
          totalUnread = sum [isUnread s | (_, s) <- sessionList]
          -- ### NOT ## -- same defect as the Messages window (Panels.hs imTitle):
          -- a count inside a '##' label is part of the ImGui window IDENTITY, so
          -- the window is destroyed and recreated on every count change, losing
          -- dock, size, position, scrollback and tab selection. See the comment
          -- there for the self-sustaining tab loop this produces.
          winTitle = if totalUnread > 0
                     then "Group Chat (" <> T.pack (show totalUnread) <> ")###grp_chat"
                     else "Group Chat (" <> T.pack (show (length sessionList)) <> ")###grp_chat"
          -- Tab bar
          tabCmds = [TabBarBegin gcTabBarId "##gc_tabs"]
                 ++ concatMap (renderGCTab forceSelect currentTab imSlots) sessionList
                 ++ [TabBarEnd]
          -- Search
          searchCmds = [ColorText "Search:" 0.5 0.5 0.5, SameLine, InputText gcSearchInputId ""]
          searchLower = T.toLower gcSearch
          -- Active conversation content
          activeSess = Map.lookup currentTab groupSessions
          activeGC   = Map.lookup currentTab gcSessions
          people     = if peopleShown then maybe [] (take 200 . groupPeople names) activeGC else []
      slots <- guiFriendSlots gs (map (T.unpack . fst) people)
      let contentCmds = case activeSess of
            Nothing -> [ColorText "Select a group conversation" 0.5 0.5 0.5]
            Just sess -> renderGCContent renderBody scale boxes sess activeGC currentTab searchLower names
                           (imClearCmds (clearAsk == Just currentTab) (imNumber imSlots currentTab) (isPartnerName sess))
                           peopleShown [ (who, name, Map.findWithDefault 0 (T.unpack who) slots) | (who, name) <- people ]

      -- Clear scroll flag and unread for active tab
      case activeSess of
        Just sess | isScrollBottom sess || isUnread sess > 0 ->
          modifyIORef' (gsIMSessions gs) $
            Map.adjust (\s -> s { isScrollBottom = False, isUnread = 0 }) currentTab
        _ -> pure ()

      return $ placed people ++ [ panelWindowWithTitle "GroupChat" winTitle ] ++ tabCmds ++ searchCmds ++ contentCmds
               ++ [ EndWindow ]

{-# INLINE renderGCTab #-}
-- | Render a single group chat tab with unread badge.
-- [GROUP-TABS] Its number and its ImGui identity are the conversation's own ('W.IMGroupTab'). They were the tab's place:
-- a group that came in and sorted in front of the open one took over its highlight, while the messages and the text box
-- stayed the open one's. A click on the new tab was no news to the engine, and a line meant for it went to the other group.
renderGCTab :: Bool -> BS.ByteString -> Map.Map BS.ByteString Int -> (BS.ByteString, IMSession) -> [UICmd]
renderGCTab forceSelect currentTab imSlots (key, sess) =
  let name   = isPartnerName sess
      unread = isUnread sess
      badge  = if unread > 0 then " (" <> T.pack (show unread) <> ")" else ""
      tabId  = imNumber imSlots key W.IMGroupTab
      isSel  = forceSelect && key == currentTab
      msgCount = Seq.length (isMessages sess)
      tipText  = "[Group] " <> name <> "\n"
              <> T.pack (show msgCount) <> " messages"
  -- NAMED-1: pin the hashed tab identity with a stable ###gc_tab_<id> suffix so the
  -- unread badge changing the visible label doesn't make ImGui drop/recreate the tab.
  -- ⛔ Was "##" until 2026-08-02, which does NOT isolate the ID (ImGui hashes the
  -- whole string for "##", only the tail for "###") — so this pin was a no-op and
  -- the badge stayed inside the hash. Same defect as Panels.hs im_tab; see the
  -- long note there.
  in [ TabItem tabId (name <> badge <> "###gc_tab_" <> T.pack (show tabId)) isSel
     , Tooltip tipText
     , TabItemEnd
     ]

{-# INLINE renderGCContent #-}
-- | Render the content area for the active group chat session.
renderGCContent :: (Text -> [UICmd]) -> Float -> ChatBoxes -> IMSession -> Maybe GroupChatSession
                -> BS.ByteString -> Text -> Map.Map String String -> [UICmd] -> Bool -> [(Text, Text, Int)] -> [UICmd]
renderGCContent renderBody scale boxes sess mGC sessionKey searchLower names clear peopleShown people =
  let allMsgs = toList (isMessages sess)
      filtered = if T.null searchLower then allMsgs
                 else filter (\m -> searchLower `T.isInfixOf` T.toLower (imFrom m)
                                 || searchLower `T.isInfixOf` T.toLower (imText m)) allMsgs
      -- A line has only its sender's name, and the grid writes "Name Resident" where the lists say "Name".
      plainName   = T.pack . normalizeAvatarName . T.unpack
      mutedPeople = maybe Set.empty gcMutedParticipants mGC
      mutedNames  = maybe Set.empty (\gc -> Set.map (plainName . groupPersonName names gc) mutedPeople) mGC
      visibleMsgs = if Set.null mutedPeople then filtered
                    else filter (\m -> not (plainName (imFrom m) `Set.member` mutedNames)) filtered
      msgs = drop (max 0 (length visibleMsgs - 200)) visibleMsgs
      msgLines = concatMap (renderGCMsg renderBody) msgs
      -- Typing indicator
      typingNames = case mGC of
        Just gc -> Set.toList (gcTypingParticipants gc)
        Nothing -> []
      typingLine = case typingNames of
        [] -> []
        [n] -> [ColorText (n <> " is typing...") 0.5 0.5 0.7]
        ns  -> [ColorText (T.intercalate ", " (take 3 ns) <> " are typing...") 0.5 0.5 0.7]
      scrollCmd = if isScrollBottom sess then [SetScrollY 999999.0] else []
      -- [GCPANEL] The buttons belong to the conversation whose text box is drawn under them. One without a box (more than
      -- 100 conversations are open) has none; 'chatBoxLine' says why.
      buttonId p slot b = fromIntegral (W.groupChatButton p slot b) :: Word32
      place = subtract 1100 . fromIntegral <$> Map.lookup sessionKey boxes :: Maybe Int
      buttons = maybe [] (\p ->
        let button (b, label) = [SameLine, ButtonWrap (buttonId p 0 b) label]
        in concatMap button [ (W.GroupChatPeople, (if peopleShown then "Hide people (" else "People (") <> count <> ")###gc_people")
                            | peopleCount > 0 ]
           ++ clear
           ++ concatMap button [ (W.GroupChatMute, muteLabel), (W.GroupChatPopOut, "Pop Out"), (W.GroupChatClose, "X") ]) place
      msgCountText = T.pack (show (length msgs)) <> " msgs"
      mutedTag = if isMuted sess
                 then [ColorText "[Muted] " 0.7 0.3 0.3, SameLine]
                 else []
      muteLabel = if isMuted sess then "Unmute" else "Mute"
      peopleCount = maybe 0 (Map.size . gcParticipantIds) mGC
      count = T.pack (show peopleCount)
  in mutedTag
  ++ [ ColorText msgCountText 0.4 0.4 0.4 ] ++ buttons
  ++ maybe [] (\p -> renderGroupPeople scale sessionKey (\slot -> buttonId p slot W.GroupChatMutePerson)
                       mutedPeople people peopleCount) place
  ++ [ BeginChild (guiConvChildLabel "##gc_msgs_" sessionKey) 0 (negate (46 * scale)) False
     ] ++ msgLines ++ typingLine ++ scrollCmd
  -- Per-frame auto-follow; the one-shot scrollCmd above only fires on the frame a
  -- message lands or a tab switch re-arms it (yeuph 2026-09-13).
  ++ [ ScrollFollowBottom ]
  ++ [ EndChild
     , Separator
     , chatBoxLine boxes sessionKey 0
     ]

{-# INLINE groupPersonName #-}
-- | What a person in this conversation is called now. The grid lists them by id, and most names come later.
groupPersonName :: Map.Map String String -> GroupChatSession -> Text -> Text
groupPersonName names gc who =
  maybe (Map.findWithDefault who who (gcParticipantIds gc)) T.pack (Map.lookup (T.unpack who) names)

{-# INLINE groupPeople #-}
-- | The people the grid lists in this conversation: (agent id, name), by name.
groupPeople :: Map.Map String String -> GroupChatSession -> [(Text, Text)]
groupPeople names gc =
  sortOn (T.toLower . snd) [ (who, groupPersonName names gc who) | who <- Map.keys (gcParticipantIds gc) ]

{-# INLINE peopleRoom #-}
-- | How high the list of people is, at interface scale 1: up to four rows of one button each, then it scrolls.
peopleRoom :: [a] -> Float
peopleRoom people = if null people then 0 else 34 * fromIntegral (min 4 (length people)) + 6

{-# INLINE renderGroupPeople #-}
-- | The list of people over the messages, each with a Mute that hides their lines in this conversation.
renderGroupPeople :: Float -> BS.ByteString -> (Int -> Word32) -> Set.Set Text -> [(Text, Text, Int)] -> Int -> [UICmd]
renderGroupPeople scale sessionKey muteId mutedPeople people peopleCount
  | null people = []
  | otherwise = [ BeginChild (guiConvChildLabel "##gc_people_" sessionKey) 0 ((peopleRoom people - 6) * scale) False ]
      ++ concatMap row people
      ++ [ UIText ("and " <> T.pack (show more) <> " more") | more > 0 ]
      ++ [ EndChild ]
  where
    more = peopleCount - length people
    row (who, name, slot) =
      let off  = who `Set.member` mutedPeople
          grey = if off then 0.5 else 0.9
      in [ Button (muteId slot) ((if off then "Unmute##pm" else "Mute##pm") <> T.pack (show slot))
         , SameLine, ColorText name grey grey grey ]

{-# INLINE renderGCMsg #-}
-- | Render a single group chat message. Laid out as 1:1 IM's renderIMMsg: the body
-- (renderBody) brings its own leading SameLine. It was one UIText, which kept only
-- 127 bytes of a message and drew URLs as plain text.
renderGCMsg :: (Text -> [UICmd]) -> IMMessage -> [UICmd]
renderGCMsg renderBody im =
  let timePrefix = "[" <> imTime im <> "] "
      (nr, ng, nb) = if imIsMe im then (0.6, 0.8, 1.0) else (1.0, 0.8, 0.4)
  in [ ColorText timePrefix 0.4 0.4 0.4
     , SameLine
     , ColorText (imFrom im <> ": ") nr ng nb
     ] ++ renderBody (imText im)

{-# INLINE handleGroupChatEvent #-}
-- | Handle UI events from the group chat panel.
-- Returns a list of action descriptions for the caller to process.
handleGroupChatEvent :: GUIState -> UIEvent -> IO [Text]
handleGroupChatEvent gs evt = case evt of
  -- Tab selection
  TabChanged tid _tabIdx | Just (slot, W.IMGroupTab) <- W.imButtonAt (fromIntegral tid) -> do
    found <- guiIMAtSlot gs slot
    forM_ found $ \(key, _) -> do
      writeIORef (gsGroupChatActiveTab gs) (Just key)
      guiClearIMUnread gs key
      -- The message child is shared by every tab, so the new conversation
      -- inherits the old one's scroll offset and lands mid-history. Re-arm the
      -- bottom kick for the tab we just moved to (yeuph 2026-09-13).
      guiPinIMScrollBottom gs key
    return []

  -- [GCPANEL] A button acts on the conversation it was drawn for, whichever is open by the time the click arrives.
  ButtonClicked bid | Just (place, slot, button) <- W.groupChatButtonAt (fromIntegral bid) -> do
    writeIORef (gsIMClearAsk gs) Nothing   -- as in Messages: any other button ends the question that "Clear" asks
    owner <- chatBoxOwner (fromIntegral (1100 + place))
    forM_ owner $ \key -> case button of
      W.GroupChatPeople -> modifyIORef' (gsGroupPeopleShown gs) not
      W.GroupChatMute -> do
        _ <- guiToggleIMMute gs key
        pure ()
      W.GroupChatPopOut -> guiOpenIMWindow gs key
      -- As the X of its tab in Messages; the next line from the group brings it back in both windows.
      W.GroupChatClose -> do
        guiRemoveIMSession gs key
        writeIORef (gsGroupChatActiveTab gs) Nothing
        writeIORef (gsGroupChatTabForceSelect gs) True  -- NAMED-1: re-arm so ImGui follows to the new head tab
      W.GroupChatMutePerson -> do
        slots <- readIORef (gsFriendSlots gs)
        forM_ [ who | (who, s) <- Map.toList slots, s == slot ] (guiToggleGroupChatParticipantMute gs key . T.pack)
    return []

  _ -> return []
