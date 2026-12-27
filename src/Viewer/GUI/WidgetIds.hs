-- | Viewer.GUI.WidgetIds — central, authoritative widget-ID band allocation.
--
-- B1 (master §10.1, the @buttonid-full-map@ sweep). Root cause of the GUI
-- collision cluster: four first-match-wins dispatchers iterate the SAME
-- per-frame @[UIEvent]@ (Panels.processUIEvents, EventHandlers.handleUIEvents,
-- InventoryHandler.handleInvEvent, AreaSearch.processAreaSearchEvents) over
-- scattered literal IDs + @base+idx@ / @base+hash%N@ ranges with no registry,
-- so overlaps are invisible at the call site and either shadow (within a pass)
-- or double-fire (across passes).
--
-- THE FIX: every emitter and dispatcher routes its IDs through the named
-- bands below, so collisions become a rename here (and, with
-- @-Woverlapping-patterns@ on the dispatchers, a compile error).
--
-- == Disjoint band map (ascending) ==
--
-- > 2000-2049   panel toggle checkboxes
-- > 3000-3099   search/filter text inputs + sort toggles
-- > 4001        derender: clear-all
-- > 4100-4199   derender: per-row "Show"        (narrowed from 4100-4399 — §10.1)
-- > 4200-4209   inspector actions
-- > 4210-4249   profile actions + picks
-- > 4300-4399   object context menu actions
-- > 4400-4405   annotation tool
-- > 5000-5099   AreaSearch: per-row derender
-- > 5200-5299   AreaSearch: per-row inspect      (moved off BuildTools — §10.1)
-- > 5010-5511   BuildTools / land-tools          (keep clear of 5000-5099/5200-5299)
-- > 7100-7140   menu-bar items  (music=7136, RLV=7137 — M3)
-- > 7000-7099   console/status; 7200-7599 toolbar/minimap/script-dialog
-- > 8500 the tab bar of Messages; 8600 its search box; 8950 "Mark All Read" (the buttons of a conversation: 2100000000)
-- > 9000-9099   friend IM ; 9200-9299 nearby IM ; 9300-9399 nearby profile ;
-- >             9400-9499 group chat ; 9500-9599 friend profile ; etc.
-- > 10000-10099 chat clickable-name      (idx `mod` 100 — was mod 200, §10.1)
-- > 10100-10199 nearby mute
-- > 11500-11999 free (the toasts' buttons until 12-22)
-- > 12000-12899 legacy inventory folder band (unused)
-- > 13000-13139 inventory action buttons + give-picker
-- > 14000-14499 inventory multi-select / drag-drop / tabs / mesh-upload
-- > 15000-15899 legacy inventory item band (unused)
-- > 15000-15301 EventSearch  (the legacy overlap is no longer emitted)
-- > 16000-16399 landmarks ; 16700-16902 places-search
-- > 19000-19199 preferences
-- > 20000-21202 group management + group-search
-- > 22000-22499 universal quick-find
-- > 23000-23399 unified search                   (Outfits MOVED OUT — §10.1)
-- > 25000-25203 dock manager ; 26000-26499 emoji ; 27000-27099 quick-actions
-- > 31000-31401 PEOPLE SEARCH   (RELOCATED off 16400-16699 — §10.1)
-- > 32000-32299 OUTFITS         (RELOCATED off 23000-23399 — §10.1)
-- > 33000-33199 RLV             (RELOCATED off 9100-9399 + wired — §10.1)
-- > 34000-34099 SCRIPT DIALOG   (llDialog reply buttons + Ignore — RELOCATED off the
-- >             7100-7199 menu-bar overlap; ImGui active-id clash, routing already safe)
-- > 34100-34105 SCRIPT PROMPTS  (llTextBox input + Submit; llLoadURL Open + Ignore; llMapDestination Teleport + Ignore — Viewer.ScriptPrompts)
-- > 35000-35053 ELLIE           (input/send/confirm/reject; providers 35010-35031; notice 35032-35033; try-asking 35040-35053)
-- > 35200-35499 free (a conversation's teleport request, Camera and name until 12-23)
-- > 35500-35699 ON AIR BROADCAST (private input buffers 35540-35547)
-- > 36000-36099 ABOUT LAND > MEDIA + its tabs (Viewer.GUI.ParcelMediaForm; boxes 36001-36006)
-- > 36200-36399 GROUP NOTICES: per-row "Read" (asks for the notice text; 200 = list cap)
-- > 36400-36499 PROFILE PICKS: per-pick "More"/"Less" (full description under the row)
-- > 36500-37499 LANDMARKS: server landmark rows (select); 37500-37899 old local bookmarks (select); 37900 its toggle;
-- >             37901-38900 per-row Rename; 38901-39900 per-row Remove (to Trash); 39901 Undo last remove;
-- >             39902 "Add landmark here"; 39903 Teleport (selected row); 39904 Teleport (selected history row)
-- > 40000-44999 INVENTORY item-hash (private 5-digit band — H2/§10.1)
-- > 45000-45999 LANDMARKS: per-row Teleport (lane-GUI 2026-12-17; idx into the rows drawn, landmarkRowSpan wide)
-- > 46000-46999 LIBRARY: Inventory-panel Library rows (lane-GUI 2026-12-18; idx into the rows drawn)
-- > 47000-47009 LIBRARY: the Library item menu (Copy to My Inventory, Copy, Properties, Close)
-- > 48300-49299 GROUPS: per-row Chat / Active / Leave / Members / Info (200 rows each; an account holds up to 140 groups)
-- > 49300-49499 SEND NOTICE: per-group "send to" button (200)
-- > 49500       FRIENDS: the All / [Online] filter button (was 9950 = the Remove button of friend row 51)
-- > 49501-49503 GROUP JOIN question: Join, Try again, Cancel (Panels.renderGroupJoin)
-- > 49504-49505 SCRIPT TAKES L$ question: Yes, Cancel (Panels.renderDebitAsk)
-- > 1000000000-1099999999 INVENTORY exact item-action registry
-- > 1100000000-1199999999 INVENTORY exact folder-action registry
-- > 1200000000-1299999999 PEOPLE exact UUID/action registry (never reused across queries)
-- > 1300000000-1399999999 FRIENDS row buttons: person slot * 8 + action (a slot is one person's for the session)
-- > 1400000000-1499999999 LINK buttons in chat, conversations and groups (a number is one link's for the session)
-- > 1500000000-1899999999 TOASTS: the toast's own number (never used twice) * 4 + button
-- > 1900000000-1999999999 GROUP CHAT panel: (person slot * 100 + place of the conversation's text box) * 8 + action
-- > 2000000000-2099999999 MUTE LIST Unmute: person slot (the same slots)
-- > 2100000000-2147483647 CONVERSATIONS (Messages and their own windows): the conversation's slot * 16 + button
-- > 50000-59999 "My avatar" (Viewer.GUI.AvatarEditor.sliderId, groupId and the ids below them)
--
-- Bands not yet routed through this module are stable + collision-free today;
-- they migrate incrementally. The RELOCATED/exact-registry bands above are active
-- collision fixes; emitters + dispatchers for those move together.
module Viewer.GUI.WidgetIds
  ( -- * Hashing (matches the legacy foldl' h*31+c scheme)
    widgetHash
    -- * Inventory exact frame-local action registry bands
  , invItemBase, invItemSpan, invFolderBase, invFolderSpan
    -- * People Search (RELOCATED 31000-31401)
  , psSearch, psSearchText, psResult, psResultBase, psResultSpan
  , psViewProfile, psIM, psAddFriend, psCopyUuid
  , psPagePrev, psPageNext
  , psActionBase, psActionSpan
    -- * Outfits (RELOCATED 32000-32299; server-outfit rows 32300-32599)
  , outfitSave, outfitOpen, outfitName
  , outfitLoad, outfitLoadBase, outfitDelete, outfitDeleteBase, outfitSpan
  , outfitAdd, outfitAddBase, outfitUpdate, outfitUpdateBase, outfitRename, outfitRenameBase
    -- * RLV (RELOCATED 33000-33199, + needs a wired consumer)
  , rlvToggle, rlvClearAll, rlvClearSource, rlvClearSourceBase, rlvClearSourceSpan
    -- * AreaSearch (inspect moved off BuildTools)
  , asDerender, asDerenderBase, asInspect, asInspectBase, asSpan
    -- * Chat name / nearby mute (disjoint halves of the 10000 decade)
  , chatNameId, nearbyMute, nearbyMuteBase
    -- * Menu items (M3: music vs RLV)
  , menuMusic, menuRLV
    -- * Link buttons
  , urlBase
  , urlSpan
    -- * Script dialog (llDialog reply buttons + Ignore)
  , scriptDialogBtn, scriptDialogIgnore, scriptDialogBase, scriptDialogSpan
    -- * Script prompts (llTextBox, llLoadURL)
  , scriptTextBoxInput, scriptTextBoxSubmit, loadUrlOpen, loadUrlIgnore
  , scriptTpTeleport, scriptTpIgnore
    -- * Ellie v2
  , ellieInput, ellieSend, ellieConfirm, ellieReject
  , ellieProviderSlots, ellieProviderUseBase, ellieProviderSignInBase
  , ellieProviderRefresh, ellieProviderSignOut
  , ellieProvidersToggle, ellieTryAskBase, ellieTryAskDeadBase
  , ellieNoticeOk, ellieNoticeNo
    -- * The buttons and the tab of a conversation in Messages
  , IMButton(..), imButton, imButtonAt
  , broadcastBase, broadcastSpan
    -- * Group notices: per-row "Read"
  , noticeRead, noticeReadBase, noticeReadSpan
    -- * Profile picks: per-pick "More"/"Less" (full description)
  , pickMore, pickMoreBase, pickMoreSpan
    -- * Landmarks panel: server rows + the read-only old-bookmarks section
  , landmarkRow, landmarkRowBase, landmarkRowSpan
  , oldBookmarkRow, oldBookmarkRowBase, oldBookmarkRowSpan, oldBookmarksToggle
  , landmarkRename, landmarkRenameBase, landmarkRemove, landmarkRemoveBase, landmarkUndo, landmarkAddHere
  , landmarkTeleport, tpHistTeleport
  , landmarkRowTeleport, landmarkRowTeleportBase
    -- * Library (Inventory panel): rows + the item menu
  , libRow, libRowBase, libRowSpan
  , libMenuBase, libMenuSpan, libMenuCopyToInv, libMenuCopy, libMenuProperties, libMenuClose
    -- * Groups panel: per-row buttons + the Send Notice group list
  , groupRowSpan, groupChatBase, groupActiveBase, groupLeaveBase, groupMembersBase, groupInfoBase, groupNoticeToBase
  , groupMemberSpan
    -- * Friends panel: the All / [Online] filter
  , friendsOnlineToggle
    -- * Group join question (fee first, then Join)
  , groupJoinYes, groupJoinRetry, groupJoinCancel
    -- * The second question before a script may take L$
  , debitAskYes, debitAskCancel
    -- * Friends row buttons, by person
  , FriendButton (..), friendButton, friendButtonAt
  , GroupChatButton (..), groupChatButton, groupChatButtonAt
  , ToastButton (..), toastButton, toastButtonAt
  , unmuteButton, unmuteButtonAt
  ) where

-- (foldl' comes from Prelude on GHC 9.12 via Data.Foldable.)

-- | Non-negative hash of a string, matching the legacy
-- @abs (foldl' (\\h c -> h*31 + fromEnum c) 0 s)@ used throughout the GUI.
{-# INLINE widgetHash #-}
widgetHash :: String -> Int
widgetHash = abs . foldl' (\h c -> h * 31 + fromEnum c) 0

-- ---------------------------------------------------------------------------
-- Group notices (BoxName-A 2026-10-24): one "Read" button per notice row that has a
-- notice id and no text yet. Index = position in gsGroupNoticeRowIds, written at
-- render time, so a click resolves to the notice id drawn that frame.
-- ---------------------------------------------------------------------------
noticeReadBase, noticeReadSpan :: Int
noticeReadBase = 36200        -- 36200-36399
noticeReadSpan = 200          -- = the notices list cap (CallbackWiring drops past 200)

{-# INLINE noticeRead #-}
noticeRead :: Int -> Int
noticeRead i = noticeReadBase + i

-- ---------------------------------------------------------------------------
-- Profile picks (BoxName-A 2026-10-24): one "More"/"Less" button per pick whose
-- one-line description preview was cut. Index = position in gsPickMoreRowIds,
-- written at render time, so a click resolves to the pick drawn that frame.
-- ---------------------------------------------------------------------------
pickMoreBase, pickMoreSpan :: Int
pickMoreBase = 36400          -- 36400-36499
pickMoreSpan = 100            -- far above the picks one profile can hold

{-# INLINE pickMore #-}
pickMore :: Int -> Int
pickMore i = pickMoreBase + i

-- ---------------------------------------------------------------------------
-- Landmarks panel (Landmarks C1, 2026-11-04). One teleport button per landmark of
-- the account's Landmarks folder, and per entry of the read-only "Old local
-- bookmarks" section. Index = position in gsLandmarkRowsDrawn / gsOldBookmarksDrawn,
-- written at render time, so a click resolves to the row drawn that frame. The old
-- 16000+idx band ran into the delete band at 100 rows; these spans are the row caps.
-- ---------------------------------------------------------------------------
landmarkRowBase, landmarkRowSpan, oldBookmarkRowBase, oldBookmarkRowSpan, oldBookmarksToggle :: Int
landmarkRowBase    = 36500    -- 36500-37499
landmarkRowSpan    = 1000
oldBookmarkRowBase = 37500    -- 37500-37899
oldBookmarkRowSpan = 400
oldBookmarksToggle = 37900

landmarkRenameBase, landmarkRemoveBase, landmarkUndo, landmarkAddHere, landmarkTeleport, tpHistTeleport :: Int
landmarkRenameBase = 37901    -- 37901-38900, idx into the rows drawn (landmarkRowSpan wide)
landmarkRemoveBase = 38901    -- 38901-39900
landmarkUndo       = 39901
landmarkAddHere    = 39902    -- G1 2026-12-13: the panel's "Add landmark here" (same action as status-bar 7015)
landmarkTeleport   = 39903    -- SEARCH-TP 2026-12-13: Teleport to the selected landmark / old bookmark (a row click only selects)
tpHistTeleport     = 39904    -- SEARCH-TP 2026-12-13: Teleport to the selected teleport-history row

{-# INLINE landmarkRename #-}
landmarkRename :: Int -> Int
landmarkRename i = landmarkRenameBase + i

{-# INLINE landmarkRemove #-}
landmarkRemove :: Int -> Int
landmarkRemove i = landmarkRemoveBase + i

{-# INLINE landmarkRow #-}
landmarkRow :: Int -> Int
landmarkRow i = landmarkRowBase + i

-- | Owner 2026-12-17: every landmark row carries its own Teleport (the row's name still only selects).
-- 45000-45999: the free band after the inventory item-hash band (40000-44999); landmarkRowSpan wide.
landmarkRowTeleportBase :: Int
landmarkRowTeleportBase = 45000

{-# INLINE landmarkRowTeleport #-}
landmarkRowTeleport :: Int -> Int
landmarkRowTeleport i = landmarkRowTeleportBase + i

-- ---------------------------------------------------------------------------
-- Library (lane-GUI Library v1, 2026-12-18). One button per Library row drawn in the Inventory
-- panel; index = position in Viewer.Library.lsRows, written at render time, so a click resolves to
-- the row drawn that frame (libRowSpan = Viewer.Library.libRowCap). The item menu has its own ids.
-- 46000-47999 was free (the AvatarEditor's 49960-49980 is the next user above).
-- ---------------------------------------------------------------------------
libRowBase, libRowSpan :: Int
libRowBase = 46000            -- 46000-46999
libRowSpan = 1000

{-# INLINE libRow #-}
libRow :: Int -> Int
libRow i = libRowBase + i

libMenuBase, libMenuSpan, libMenuCopyToInv, libMenuCopy, libMenuProperties, libMenuClose :: Int
libMenuBase       = 47000     -- 47000-47009
libMenuSpan       = 10
libMenuCopyToInv  = 47000
libMenuCopy       = 47001
libMenuProperties = 47002
libMenuClose      = 47003

-- | Groups panel rows: id = base + the row in 'Viewer.GUI.PanelState.groupsRenderOrder', groupRowSpan rows at most.
-- The old bands were 100 wide (9400 / 10300 / 10400 / 20000 / 20300) and an account can hold more groups than that;
-- the 9400 one also covered the Notices tab's own buttons (9454, 9455), which therefore never worked.
groupRowSpan, groupChatBase, groupActiveBase, groupLeaveBase, groupMembersBase, groupInfoBase, groupNoticeToBase :: Int
groupRowSpan      = 200
groupChatBase     = 48300     -- 48300-48499
groupActiveBase   = 48500     -- 48500-48699
groupLeaveBase    = 48700     -- 48700-48899
groupMembersBase  = 48900     -- 48900-49099
groupInfoBase     = 49100     -- 49100-49299
groupNoticeToBase = 49300     -- 49300-49499

-- | Members tab rows with buttons: IM 20100 + row, Profile 20200 + row.
groupMemberSpan :: Int
groupMemberSpan = 100

-- | Friends panel: the All / [Online] filter button. Was 9950, inside the Remove band (9900 + row): a click on the
-- filter was also a click on Remove of friend row 51, and the 2nd one within 5 s ended that friendship.
-- 49500 is free: 48000-48299 is taken by the docked-panel and teleport-history buttons, 49900 up by the AvatarEditor.
friendsOnlineToggle :: Int
friendsOnlineToggle = 49500

-- | The question a Join Group click opens. Yes is drawn only while the group's own reply gives the fee.
groupJoinYes, groupJoinRetry, groupJoinCancel :: Int
groupJoinYes    = 49501
groupJoinRetry  = 49502
groupJoinCancel = 49503

-- | The question before a script may take L$ (Panels.renderDebitAsk).
debitAskYes, debitAskCancel :: Int
debitAskYes    = 49504
debitAskCancel = 49505

-- | A Friends row's buttons carry the PERSON's slot (PanelState.guiFriendSlots), not the row: a friend who logs on
-- between the drawing and the click moves the rows, and a row number then meant somebody else.
data FriendButton = FriendIM | FriendProfile | FriendRequestTP | FriendOfferTP | FriendRemove
  deriving (Eq, Show, Enum, Bounded)

friendButtonBase, friendButtonSpan :: Int
friendButtonBase = 1300000000
friendButtonSpan = 100000000

{-# INLINE friendButton #-}
friendButton :: Int -> FriendButton -> Int
friendButton slot b = friendButtonBase + slot * 8 + fromEnum b

-- | (slot, button) of a friend button's id.
{-# INLINE friendButtonAt #-}
friendButtonAt :: Int -> Maybe (Int, FriendButton)
friendButtonAt i
  | i < friendButtonBase || i >= friendButtonBase + friendButtonSpan = Nothing
  | b > fromEnum (maxBound :: FriendButton) = Nothing
  | otherwise = Just (slot, toEnum b)
  where (slot, b) = (i - friendButtonBase) `divMod` 8

-- | [TOAST-BTN] A button of a toast carries the toast's own number ('Viewer.GUI.PanelState.tnId', never used twice), so a
-- click answers the toast it was drawn on, or nothing when that one is gone.
data ToastButton = ToastYes | ToastNo | ToastDismiss
  deriving (Eq, Show, Enum, Bounded)

toastButtonBase, toastButtonSpan :: Int
toastButtonBase = 1500000000
toastButtonSpan = 400000000

{-# INLINE toastButton #-}
toastButton :: Int -> ToastButton -> Int
toastButton toast b = toastButtonBase + toast * 4 + fromEnum b

-- | (the toast's number, button) of such a button's id.
{-# INLINE toastButtonAt #-}
toastButtonAt :: Int -> Maybe (Int, ToastButton)
toastButtonAt i
  | i < toastButtonBase || i >= toastButtonBase + toastButtonSpan = Nothing
  | b > fromEnum (maxBound :: ToastButton) = Nothing
  | otherwise = Just (toast, toEnum b)
  where (toast, b) = (i - toastButtonBase) `divMod` 4

-- | [GCPANEL] A button of the Group Chat panel carries its conversation (the place of the text box, 0-99, which stays the
-- same while the conversation is open) and, in the list of people, the person's slot, as in Friends. They used to be
-- 9200-9399, the IM and Profile buttons of the people nearby: the X opened a conversation with the first of them.
data GroupChatButton
  = GroupChatPeople | GroupChatMute | GroupChatPopOut | GroupChatClose | GroupChatMutePerson
  deriving (Eq, Show, Enum, Bounded)

groupChatButtonBase, groupChatButtonSpan :: Int
groupChatButtonBase = 1900000000
groupChatButtonSpan = 100000000

{-# INLINE groupChatButton #-}
groupChatButton :: Int -> Int -> GroupChatButton -> Int
groupChatButton place slot b = groupChatButtonBase + (slot * 100 + place) * 8 + fromEnum b

-- | (the conversation's place, person slot, button) of such a button's id.
{-# INLINE groupChatButtonAt #-}
groupChatButtonAt :: Int -> Maybe (Int, Int, GroupChatButton)
groupChatButtonAt i
  | i < groupChatButtonBase || i >= groupChatButtonBase + groupChatButtonSpan = Nothing
  | b > fromEnum (maxBound :: GroupChatButton) = Nothing
  | otherwise = Just (place, slot, toEnum b)
  where (whose, b) = (i - groupChatButtonBase) `divMod` 8
        (slot, place) = whose `divMod` 100

-- | Mute List: a row's Unmute carries the PERSON's slot, as above. It was 10200 + row, 100 wide: the button of row 100
-- and up belonged to somebody else's band, and the account's own list can hold hundreds.
unmuteBase, unmuteSpan :: Int
unmuteBase = 2000000000
unmuteSpan = 100000000

{-# INLINE unmuteButton #-}
unmuteButton :: Int -> Int
unmuteButton slot = unmuteBase + slot

{-# INLINE unmuteButtonAt #-}
unmuteButtonAt :: Int -> Maybe Int
unmuteButtonAt i | i >= unmuteBase && i < unmuteBase + unmuteSpan = Just (i - unmuteBase)
                 | otherwise = Nothing

{-# INLINE oldBookmarkRow #-}
oldBookmarkRow :: Int -> Int
oldBookmarkRow i = oldBookmarkRowBase + i

-- | [IM-WHOSE] A button of a conversation, in Messages or in the conversation's own window, carries the CONVERSATION's
-- slot (PanelState.guiIMSlots), not its place in the list. It used to be band + place in bands of 100: from the 101st
-- conversation on a button had the number of another button of another conversation ("Profile" cleared somebody else's
-- messages, "Save" offered somebody else a teleport), and a new conversation between the drawing and the click moved
-- every place behind it. 'IMTab' is the conversation's tab, 'IMName' the name above the buttons (a double click).
-- 'IMGroupTab' is its tab in the Group Chat panel: a number of its own, because the engine reports a tab only when that
-- number was selected nowhere in the last picture.
data IMButton
  = IMTab | IMName | IMProfile | IMClear | IMClearYes | IMClearNo | IMClose | IMPopOut | IMSave | IMMute
  | IMOfferTP | IMRequestTP | IMCamera | IMGroupTab
  deriving (Eq, Show, Enum, Bounded)

imButtonBase, imButtonSpan :: Int
imButtonBase = 2100000000
imButtonSpan = 47483648        -- up to the last number the engine's 32 bits hold: 2,967,728 conversations in a session

{-# INLINE imButton #-}
imButton :: Int -> IMButton -> Int
imButton slot b = imButtonBase + slot * 16 + fromEnum b

-- | (the conversation's slot, button) of such a button's id.
{-# INLINE imButtonAt #-}
imButtonAt :: Int -> Maybe (Int, IMButton)
imButtonAt i
  | i < imButtonBase || i >= imButtonBase + imButtonSpan = Nothing
  | b > fromEnum (maxBound :: IMButton) = Nothing
  | otherwise = Just (slot, toEnum b)
  where (slot, b) = (i - imButtonBase) `divMod` 16

-- ---------------------------------------------------------------------------
-- Inventory item/folder action bands. Viewer.InventoryModel assigns sequential
-- frame-local IDs and retains each full UUID in an injective reverse table.
-- These high bands are disjoint from every literal/ordinal band below.
-- ---------------------------------------------------------------------------
invItemBase, invItemSpan, invFolderBase, invFolderSpan :: Int
invItemBase   = 1000000000
invItemSpan   = 100000000
invFolderBase = 1100000000
invFolderSpan = 100000000

-- ---------------------------------------------------------------------------
-- People Search — relocated wholesale off 16400-16699 (Landmarks-rename shadow)
-- ---------------------------------------------------------------------------
psSearch, psSearchText, psResultBase, psResultSpan :: Int
psSearch     = 31000
-- Search InputText / getInputBuf id. The engine keys input buffers by id % 16: 31001 shared
-- slot 9 with the Chat input (1001), so the two fields edited one buffer. 31011 = slot 3:
-- no fixed-id InputText uses it (the per-tab IM inputs 1100+i reach it only at i = 7).
psSearchText = 31011
psResultBase = 31100
psResultSpan = 100            -- 31100-31199

{-# INLINE psResult #-}
psResult :: Int -> Int
psResult i = psResultBase + i

psViewProfile, psIM, psAddFriend, psCopyUuid, psPagePrev, psPageNext :: Int
psViewProfile = 31200
psIM          = 31201
psAddFriend   = 31202
psCopyUuid    = 31203
psPagePrev    = 31400
psPageNext    = 31401

-- ---------------------------------------------------------------------------
-- Outfits — relocated off 23000-23399 (Unified Search double-fire)
-- ---------------------------------------------------------------------------
outfitSave, outfitOpen, outfitName, outfitLoadBase, outfitDeleteBase, outfitSpan :: Int
outfitSave       = 32000
outfitOpen       = 32001
outfitName       = 32002
outfitLoadBase   = 32100      -- 32100-32199
outfitDeleteBase = 32200      -- 32200-32299
outfitSpan       = 100

{-# INLINE outfitLoad #-}
outfitLoad :: Int -> Int
outfitLoad i = outfitLoadBase + i

{-# INLINE outfitDelete #-}
outfitDelete :: Int -> Int
outfitDelete i = outfitDeleteBase + i

-- Server outfits (lane-OUTFIT 11-04): per-row Add / Update / Rename. Index =
-- position in gsOutfitRowIds, written at render time, so a click resolves to the
-- outfit folder drawn that frame (as the Group notices "Read" rows do).
outfitAddBase, outfitUpdateBase, outfitRenameBase :: Int
outfitAddBase    = 32300      -- 32300-32399
outfitUpdateBase = 32400      -- 32400-32499
outfitRenameBase = 32500      -- 32500-32599

{-# INLINE outfitAdd #-}
outfitAdd :: Int -> Int
outfitAdd i = outfitAddBase + i

{-# INLINE outfitUpdate #-}
outfitUpdate :: Int -> Int
outfitUpdate i = outfitUpdateBase + i

{-# INLINE outfitRename #-}
outfitRename :: Int -> Int
outfitRename i = outfitRenameBase + i

-- ---------------------------------------------------------------------------
-- RLV — relocated to a dedicated band off 9100-9399 (Nearby/Groups cross-fire);
-- requires a real RLV consumer pass (none existed).
-- ---------------------------------------------------------------------------
rlvToggle, rlvClearAll, rlvClearSourceBase, rlvClearSourceSpan :: Int
rlvToggle          = 33000
rlvClearAll        = 33001
rlvClearSourceBase = 33100    -- 33100-33199
rlvClearSourceSpan = 100

{-# INLINE rlvClearSource #-}
rlvClearSource :: Int -> Int
rlvClearSource i = rlvClearSourceBase + i

-- ---------------------------------------------------------------------------
-- AreaSearch — keep per-row derender at 5000-5099; move inspect to 5200-5299
-- (was 5100-5199, colliding with BuildTools land-tools 5100-5105).
-- ---------------------------------------------------------------------------
asDerenderBase, asInspectBase, asSpan :: Int
asDerenderBase = 5000         -- 5000-5099
asInspectBase  = 5200         -- 5200-5299
asSpan         = 100

{-# INLINE asDerender #-}
asDerender :: Int -> Int
asDerender i = asDerenderBase + i

{-# INLINE asInspect #-}
asInspect :: Int -> Int
asInspect i = asInspectBase + i

-- ---------------------------------------------------------------------------
-- Chat clickable-name vs nearby-mute — split the 10000 decade into disjoint
-- halves. Chat names use mod 100 (10000-10099) so they can never reach the
-- nearby-mute half (10100-10199).
-- ---------------------------------------------------------------------------
nearbyMuteBase :: Int
nearbyMuteBase = 10100

{-# INLINE chatNameId #-}
chatNameId :: Int -> Int
chatNameId i = 10000 + (i `mod` 100)

{-# INLINE nearbyMute #-}
nearbyMute :: Int -> Int
nearbyMute i = nearbyMuteBase + i

-- ---------------------------------------------------------------------------
-- Menu items — M3: 'Music Player' and 'RLV' both emitted 7136 (RLV dead).
-- ---------------------------------------------------------------------------
menuMusic, menuRLV :: Int
menuMusic = 7136
menuRLV   = 7137

-- ---------------------------------------------------------------------------
-- Link buttons in chat, conversations and groups. The drawing marks one with urlBase; Panels.numberLinks gives it
-- urlBase + n, n = 1, 2, .. in the order the links are first seen. A number belongs to one link for the session.
-- Never a hash of the text: two links must not share a number.
-- ---------------------------------------------------------------------------
urlBase, urlSpan :: Int
urlBase = 1400000000
urlSpan = 100000000

-- ---------------------------------------------------------------------------
-- Script dialog (LSL llDialog) — reply buttons + Ignore. Was 7100+idx / 7199,
-- overlapping the 7100-7140 menu-bar items: ImGui active-id cross-talk
-- (mis-hover/click) when a dialog and the menu bar were both visible. Routing
-- was already safe (ButtonClicked vs MenuItemClicked dispatch separately); this
-- removes the ImGui-id clash. Fresh private band in the 33199->40000 gap.
-- ---------------------------------------------------------------------------
scriptDialogBase, scriptDialogSpan, scriptDialogIgnore :: Int
scriptDialogBase   = 34000        -- 34000-34098 reply buttons (idx; LSL caps llDialog at 12)
scriptDialogSpan   = 99
scriptDialogIgnore = 34099        -- "Ignore" (dismiss, no reply)

{-# INLINE scriptDialogBtn #-}
scriptDialogBtn :: Int -> Int
scriptDialogBtn i = scriptDialogBase + i

-- ---------------------------------------------------------------------------
-- Script prompts (lane-DEVTOOLS 2026-12-05): the llTextBox line + Submit (its
-- Ignore is scriptDialogIgnore) and the llLoadURL prompt's Open + Ignore.
-- Free band 34100-34199, after the script dialog's 34000-34099.
-- ---------------------------------------------------------------------------
scriptTextBoxInput, scriptTextBoxSubmit, loadUrlOpen, loadUrlIgnore :: Int
scriptTextBoxInput  = 34100
scriptTextBoxSubmit = 34101
loadUrlOpen         = 34102
loadUrlIgnore       = 34103

-- | The llMapDestination (ScriptTeleportRequest) prompt's Teleport + Ignore (lane-VIDEO 2026-12-13).
scriptTpTeleport, scriptTpIgnore :: Int
scriptTpTeleport    = 34104
scriptTpIgnore      = 34105

-- ---------------------------------------------------------------------------
-- Ellie v2 — one private panel event band.
-- ---------------------------------------------------------------------------
ellieInput, ellieSend, ellieConfirm, ellieReject :: Int
ellieInput = 35000
ellieSend = 35001
ellieConfirm = 35002
ellieReject = 35003

-- Provider selector (2026-09-13). One "Use" and one "Sign in" button per
-- configured provider, plus one Refresh. The bands are indexed by the
-- provider's position in the roster and are capped by 'ellieProviderSlots'.
ellieProviderSlots :: Int
ellieProviderSlots = 8

ellieProviderUseBase, ellieProviderSignInBase, ellieProviderRefresh :: Int
ellieProviderUseBase = 35010     -- 35010-35017
ellieProviderSignInBase = 35020  -- 35020-35027
ellieProviderRefresh = 35030

-- "Sign out" beside Refresh: the provider that is live, when its sign-in is on this PC.
ellieProviderSignOut :: Int
ellieProviderSignOut = 35034

-- [ELLIE-LOOK] bug 3 (2026-12-07): the header's Providers fold, and the "try asking me"
-- buttons (slot i = 'Viewer.Ellie.Types.ellieTryAsking' !! i). The dead band draws the
-- same buttons dimmed when nothing can talk; no handler listens on it.
ellieProvidersToggle, ellieTryAskBase, ellieTryAskDeadBase :: Int
ellieProvidersToggle = 35031
ellieTryAskBase = 35040      -- 35040-35043
ellieTryAskDeadBase = 35050  -- 35050-35053

-- The two buttons under the notice before the first question ('Viewer.Ellie.Notice').
ellieNoticeOk, ellieNoticeNo :: Int
ellieNoticeOk = 35032
ellieNoticeNo = 35033

-- Exact People targets; separate from both inventory registry bands.
psActionBase, psActionSpan :: Int
psActionBase=1200000000
psActionSpan=100000000

broadcastBase, broadcastSpan :: Int
broadcastBase=35500
broadcastSpan=200
