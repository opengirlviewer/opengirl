{-# LANGUAGE OverloadedStrings #-}
-- | Group IM chat panel with per-session tabs, unread badges,
-- typing indicators, and per-participant mute.
-- Wired via ChatterBox EQG events dispatched in EventQueue.hs.
module Viewer.GUI.ChatPanel
  ( renderGroupChatPanel
  , handleGroupChatEvent
  ) where

import Data.IORef
import Data.Word (Word32)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
import qualified Data.ByteString as BS

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand, panelWindowWithTitle)
import Viewer.GUI.PanelState

-- | ID base for group chat panel widgets (9100-9399 range).
gcTabBarId, gcSearchInputId :: Word32
gcTabBarId      = 9100
gcSearchInputId = 9101

-- | Base IDs for per-session buttons (offset by session index).
gcCloseBaseId, gcMuteBaseId, gcClearBaseId, gcPopOutBaseId :: Word32
gcCloseBaseId   = 9200
gcMuteBaseId    = 9210
gcClearBaseId   = 9220
gcPopOutBaseId  = 9230

-- | Base ID for per-session message input fields.
gcInputBaseId :: Word32
gcInputBaseId   = 9300

-- | Base ID for per-participant mute buttons within a session.
gcParticipantMuteBaseId :: Word32
gcParticipantMuteBaseId = 9350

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
  gcSessions <- readIORef (gsGroupChatSessions gs)
  activeKey  <- readIORef (gsGroupChatActiveTab gs)
  gcSearch   <- readIORef (gsGroupChatSearch gs)
  -- NAMED-1: one-shot force-select. Use this frame's value, then clear so ImGui
  -- owns the selection on subsequent frames (no every-frame SetSelected fighting clicks).
  forceSelect <- readIORef (gsGroupChatTabForceSelect gs)
  writeIORef (gsGroupChatTabForceSelect gs) False

  -- Filter to group-only IM sessions
  let groupSessions = Map.filterWithKey (\k s -> isGroup s
                        && Map.member k gcSessions) sessions
  if Map.null groupSessions
    then return [ SetWindowSize 520 350
                -- ### so the empty-state window shares ImGui identity with the
                -- populated one below; with "##" the two titles hashed differently
                -- and the window was destroyed/recreated (losing dock, size and
                -- position) the moment the first group conversation arrived.
                , panelWindowCommand "GroupChat"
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
                 ++ concatMap (renderGCTab forceSelect currentTab) (zip [0..] sessionList)
                 ++ [TabBarEnd]
          -- Search
          searchCmds = [ColorText "Search:" 0.5 0.5 0.5, SameLine, InputText gcSearchInputId ""]
          searchLower = T.toLower gcSearch
          -- Active conversation content
          activeSess = Map.lookup currentTab groupSessions
          activeGC   = Map.lookup currentTab gcSessions
          contentCmds = case activeSess of
            Nothing -> [ColorText "Select a group conversation" 0.5 0.5 0.5]
            Just sess -> renderGCContent renderBody gs sess activeGC currentTab
                           (zip [0..] sessionList) searchLower

      -- Clear scroll flag and unread for active tab
      case activeSess of
        Just sess | isScrollBottom sess || isUnread sess > 0 ->
          modifyIORef' (gsIMSessions gs) $
            Map.adjust (\s -> s { isScrollBottom = False, isUnread = 0 }) currentTab
        _ -> pure ()

      return $ [ SetWindowSize 520 350
               , panelWindowWithTitle "GroupChat" winTitle
               ] ++ tabCmds ++ searchCmds ++ contentCmds
               ++ [ EndWindow ]

{-# INLINE renderGCTab #-}
-- | Render a single group chat tab with unread badge.
renderGCTab :: Bool -> BS.ByteString -> (Int, (BS.ByteString, IMSession)) -> [UICmd]
renderGCTab forceSelect currentTab (idx, (key, sess)) =
  let name   = isPartnerName sess
      unread = isUnread sess
      badge  = if unread > 0 then " (" <> T.pack (show unread) <> ")" else ""
      tabId  = gcTabBarId + 1 + fromIntegral idx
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
renderGCContent :: (Text -> [UICmd]) -> GUIState -> IMSession -> Maybe GroupChatSession
                -> BS.ByteString -> [(Int, (BS.ByteString, IMSession))]
                -> Text -> [UICmd]
renderGCContent renderBody _gs sess mGC sessionKey sessionList searchLower =
  let allMsgs = toList (isMessages sess)
      filtered = if T.null searchLower then allMsgs
                 else filter (\m -> searchLower `T.isInfixOf` T.toLower (imFrom m)
                                 || searchLower `T.isInfixOf` T.toLower (imText m)) allMsgs
      -- Apply per-participant mute filtering
      mutedParticipants = case mGC of
        Just gc -> gcMutedParticipants gc
        Nothing -> Set.empty
      visibleMsgs = filter (\m -> not (imFrom m `Set.member` mutedParticipants)) filtered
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
      activeIdx = case findSessionIdx sessionKey sessionList of
                    Just i  -> i
                    Nothing -> 0
      inputId  = gcInputBaseId + fromIntegral activeIdx
      clearId  = gcClearBaseId + fromIntegral activeIdx
      closeId  = gcCloseBaseId + fromIntegral activeIdx
      muteId   = gcMuteBaseId + fromIntegral activeIdx
      popOutId = gcPopOutBaseId + fromIntegral activeIdx
      msgCountText = T.pack (show (length msgs)) <> " msgs"
      mutedTag = if isMuted sess
                 then [ColorText "[Muted] " 0.7 0.3 0.3, SameLine]
                 else []
      muteLabel = if isMuted sess then "Unmute" else "Mute"
      -- Participant count
      participantCount = case mGC of
        Just gc -> Set.size (gcParticipants gc)
        Nothing -> 0
      participantInfo = if participantCount > 0
                        then " | " <> T.pack (show participantCount) <> " participants"
                        else ""
  in mutedTag
  ++ [ ColorText (msgCountText <> participantInfo) 0.4 0.4 0.4
     , SameLine, Button clearId "Clear"
     , SameLine, Button muteId muteLabel
     , SameLine, Button popOutId "Pop Out"
     , SameLine, Button closeId "X"
     ]
  ++ renderParticipantBar mGC activeIdx
  ++ [ BeginChild (guiConvChildLabel "##gc_msgs_" sessionKey) 0 (-46) False
     ] ++ msgLines ++ typingLine ++ scrollCmd
  -- Per-frame auto-follow; the one-shot scrollCmd above only fires on the frame a
  -- message lands or a tab switch re-arms it (yeuph 2026-09-13).
  ++ [ ScrollFollowBottom ]
  ++ [ EndChild
     , Separator
     , InputTextChat inputId "" 0
     ]

{-# INLINE renderParticipantBar #-}
-- | Render a collapsible participant list with per-participant mute buttons.
renderParticipantBar :: Maybe GroupChatSession -> Int -> [UICmd]
renderParticipantBar Nothing _ = []
renderParticipantBar (Just gc) activeIdx =
  let participants = Set.toAscList (gcParticipants gc)
      mutedSet     = gcMutedParticipants gc
  in if null participants then []
     else [ TreePush (9390 + fromIntegral activeIdx)
              ("Participants (" <> T.pack (show (length participants)) <> ")")
          ]
       ++ concatMap (\(pidx, pName) ->
            let isMutedP = pName `Set.member` mutedSet
                muteBtn = gcParticipantMuteBaseId + fromIntegral (activeIdx * 20 + pidx)
                muteLabel = if isMutedP then "Unmute##pm" else "Mute##pm"
                nameColor = if isMutedP then (0.5, 0.5, 0.5) else (0.9, 0.9, 0.9)
                (r, g, b) = nameColor
            in [ ColorText pName r g b
               , SameLine
               , Button muteBtn (muteLabel <> T.pack (show pidx))
               ]
          ) (zip [0 :: Int ..] (take 30 participants))  -- limit display to 30
       ++ [TreePop]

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
  TabChanged tid _tabIdx -> do
    sessions <- readIORef (gsIMSessions gs)
    gcSessions <- readIORef (gsGroupChatSessions gs)
    let groupSessions = Map.filterWithKey (\k s -> isGroup s
                          && Map.member k gcSessions) sessions
        sessionList = Map.toList groupSessions
        -- Tab IDs start at gcTabBarId + 1
        idx = fromIntegral tid - fromIntegral gcTabBarId - 1
    if idx >= 0 && idx < length sessionList
      then do
        let (key, _) = sessionList !! idx
        writeIORef (gsGroupChatActiveTab gs) (Just key)
        guiClearIMUnread gs key
        -- The message child is shared by every tab, so the new conversation
        -- inherits the old one's scroll offset and lands mid-history. Re-arm the
        -- bottom kick for the tab we just moved to (yeuph 2026-09-13).
        guiPinIMScrollBottom gs key
        return []
      else return []

  -- Close button
  ButtonClicked bid
    | bid >= gcCloseBaseId && bid < gcCloseBaseId + 10 -> do
        activeKey <- readIORef (gsGroupChatActiveTab gs)
        case activeKey of
          Just key -> do
            guiCloseIMSession gs key
            guiRemoveGroupChatSession gs key
            writeIORef (gsGroupChatActiveTab gs) Nothing
            writeIORef (gsGroupChatTabForceSelect gs) True  -- NAMED-1: re-arm so ImGui follows to the new head tab
            return ["closed_group_chat"]
          Nothing -> return []

  -- Clear button
    | bid >= gcClearBaseId && bid < gcClearBaseId + 10 -> do
        activeKey <- readIORef (gsGroupChatActiveTab gs)
        case activeKey of
          Just key -> do
            modifyIORef' (gsIMSessions gs) $
              Map.adjust (\s -> s { isMessages = Seq.empty }) key
            return []
          Nothing -> return []

  -- Mute/Unmute session button
    | bid >= gcMuteBaseId && bid < gcMuteBaseId + 10 -> do
        activeKey <- readIORef (gsGroupChatActiveTab gs)
        case activeKey of
          Just key -> do
            _ <- guiToggleIMMute gs key
            return []
          Nothing -> return []

  -- Pop out button
    | bid >= gcPopOutBaseId && bid < gcPopOutBaseId + 10 -> do
        activeKey <- readIORef (gsGroupChatActiveTab gs)
        case activeKey of
          Just key -> do
            guiOpenIMWindow gs key
            return []
          Nothing -> return []

  -- Per-participant mute buttons
    | bid >= gcParticipantMuteBaseId && bid < gcParticipantMuteBaseId + 200 -> do
        activeKey <- readIORef (gsGroupChatActiveTab gs)
        case activeKey of
          Just key -> do
            gcSessions <- readIORef (gsGroupChatSessions gs)
            case Map.lookup key gcSessions of
              Just gc -> do
                let relIdx = fromIntegral bid - fromIntegral gcParticipantMuteBaseId
                    partIdx = relIdx `mod` 20
                    participants = Set.toAscList (gcParticipants gc)
                if partIdx >= 0 && partIdx < length participants
                  then do
                    let pName = participants !! partIdx
                    guiToggleGroupChatParticipantMute gs key pName
                    return []
                  else return []
              Nothing -> return []
          Nothing -> return []

  _ -> return []

-- | Find session index in the list.
findSessionIdx :: BS.ByteString -> [(Int, (BS.ByteString, a))] -> Maybe Int
findSessionIdx key pairs = case [i | (i, (k, _)) <- pairs, k == key] of
  (i:_) -> Just i
  []    -> Nothing
{-# INLINE findSessionIdx #-}
