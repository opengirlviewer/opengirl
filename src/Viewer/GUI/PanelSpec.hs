{-# LANGUAGE OverloadedStrings #-}

-- | The single authority for named panel surfaces and top-level transient
-- windows.  Toggle lookup, close lookup, docking capability, persistence,
-- registry documentation, renderer ownership, and gate enumeration all derive
-- from 'panelSpecs'.
module Viewer.GUI.PanelSpec
  ( PanelSpec(..)
  , PanelKind(..)
  , RenderOwner(..)
  , DockPolicy(..)
  , ClosePolicy(..)
  , PanelPersistence(..)
  , WindowIdentity(..)
  , panelSpecs
  , togglePanelSpecs
  , windowPanelSpecs
  , dockablePanelSpecs
  , togglePanelNames
  , windowPanelNames
  , dockablePanelNames
  , panelStateNames
  , defaultPanelState
  , lookupPanelSpec
  , lookupPanelSpecCanonical
  , canonicalPanelName
  , panelToggleIdMaybe
  , panelNameFromToggleId
  , panelCanDock
  , panelPersistenceFor
  , panelWindowCommand
  , panelWindowWithTitle
  , panelWindowWithClose
  , panelWindowTitle
  , expectedCloseId
  , validatePanelSpecs
  ) where

import Data.List (find, group, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)

import Viewer.UITypes (UICmd(..))


data PanelKind = Window | Chrome | Overlay | Modal
  deriving (Eq, Ord, Show)

data RenderOwner = Panels | PanelSubmit | Other !Text
  deriving (Eq, Ord, Show)

data DockPolicy = Dockable | NotDockable !Text
  deriving (Eq, Ord, Show)

data ClosePolicy = WindowX | ToggleOnly | Transient
  deriving (Eq, Ord, Show)

data PanelPersistence = ChromeOpen | DockedOpenOnly | Never
  deriving (Eq, Ord, Show)

-- | The first top-level window command emitted by a surface.  A close ID is
-- intentionally separate from 'toggleId': QuickSearch visibly emits X id 2110
-- while its checkbox/toggle id is 2031.
data WindowIdentity
  = PlainWindow !Text
  | CloseWindow !Word32 !Text
  deriving (Eq, Ord, Show)

data PanelSpec = PanelSpec
  { canonicalName  :: !Text
  , aliases        :: ![Text]
  , kind           :: !PanelKind
  , toggleId       :: !(Maybe Word32)
  , renderOwner    :: !RenderOwner
  , dockPolicy     :: !DockPolicy
  , closePolicy    :: !ClosePolicy
  , persistence    :: !PanelPersistence
  , defaultOpen    :: !Bool
  , expectedWindow :: !(Maybe WindowIdentity)
  } deriving (Eq, Show)


window :: Text -> [Text] -> Word32 -> RenderOwner -> DockPolicy -> Word32 -> Text -> PanelSpec
window name aliasNames tid owner docking closeId title = PanelSpec
  { canonicalName = name
  , aliases = aliasNames
  , kind = Window
  , toggleId = Just tid
  , renderOwner = owner
  , dockPolicy = docking
  , closePolicy = WindowX
  , persistence = DockedOpenOnly
  , defaultOpen = False
  , expectedWindow = Just (CloseWindow closeId title)
  }

chrome :: Text -> Maybe WindowIdentity -> PanelSpec
chrome name windowIdentity = PanelSpec
  { canonicalName = name
  , aliases = []
  , kind = Chrome
  , toggleId = Nothing
  , renderOwner = Panels
  , dockPolicy = NotDockable "launch chrome is not a corner-dock window"
  , closePolicy = ToggleOnly
  , persistence = ChromeOpen
  , defaultOpen = True
  , expectedWindow = windowIdentity
  }

transient :: Text -> PanelKind -> WindowIdentity -> PanelSpec
transient name surfaceKind = transientOwned name surfaceKind Panels

transientOwned :: Text -> PanelKind -> RenderOwner -> WindowIdentity -> PanelSpec
transientOwned name surfaceKind owner windowIdentity = PanelSpec
  { canonicalName = name
  , aliases = []
  , kind = surfaceKind
  , toggleId = Nothing
  , renderOwner = owner
  , dockPolicy = NotDockable "transient surface has no public dock capability"
  , closePolicy = Transient
  , persistence = Never
  , defaultOpen = False
  , expectedWindow = Just windowIdentity
  }

panelsDock, panelSubmitNoDock, utilityNoDock, uploadNoDock :: DockPolicy
panelsDock = Dockable
panelSubmitNoDock = NotDockable "PanelSubmit owner does not apply the corner-dock transform"
utilityNoDock = NotDockable "utility window is rendered outside the corner-dock transform"
-- 2026-12-22 (lane-UPLOAD): two columns that lie side by side in every size (UploadWindow.placesOf). A corner slot is 350 to 700 px
-- wide: the price and the button that costs money would be cut off.
uploadNoDock = NotDockable "it needs the width of two columns; a corner slot would cut off its price and its button"

-- | Migration inventory: the original 43 named toggle surfaces, four launch
-- chrome keys, and every top-level transient/modal emitter in renderAllPanels.
-- Order is stable and is used by canonical JSON and the lifecycle test.
panelSpecs :: [PanelSpec]
panelSpecs =
  [ window "Console" [] 2001 Panels panelsDock 2001 "Console  [Ctrl+J]##hs"
  , window "Chat" [] 2002 Panels panelsDock 2002 "Chat  [Ctrl+H]##chat_panel"
  , window "Friends" [] 2003 Panels panelsDock 2003 "Friends##hs"
  , window "Nearby" [] 2004 Panels panelsDock 2004 "Nearby  [Ctrl+N]##hs"
  , window "AreaSearch" [] 2005 Panels panelsDock 2005 "Area Search  [Ctrl+B]##hs"
  , window "Perf" [] 2006 Panels panelsDock 2006 "Performance  [Ctrl+P]##hs"
  , window "Derender" [] 2007 Panels panelsDock 2007 "Derender List##hs"
  , window "Network" [] 2008 Panels panelsDock 2008 "Network  [Ctrl+K]##hs"
  , window "IM" [] 2009 Panels panelsDock 2009 "Messages  [Ctrl+T]##hs"
  , window "Minimap" [] 2010 Panels panelsDock 2010 "Minimap  [Ctrl+M]##hs"
  , window "Inventory" [] 2011 Panels panelsDock 2011 "Inventory  [Ctrl+I]##hs"
  , window "Groups" [] 2012 Panels panelsDock 2012 "Groups  [Ctrl+G]##hs"
  , window "MeshUpload" [] 2013 Panels uploadNoDock 2013 "Upload a model##mesh_upload"
  , window "EventSearch" ["events"] 2014 Panels panelsDock 2014 "Event Search##hs"
  , window "Landmarks" [] 2015 Panels panelsDock 2015 "Landmarks  [Ctrl+L]##hs"
  , window "PlacesSearch" [] 2017 Panels panelsDock 2017 "Places Search##hs"
  , window "MuteList" [] 2020 Panels panelsDock 2020 "Mute List##hs"
  , window "Worn" [] 2021 Panels panelsDock 2021 "Currently Worn##hs"
  , window "Notifications" [] 2022 Panels panelsDock 2022 "Notifications##hs"
  , window "RecentItems" ["recent"] 2023 Panels panelsDock 2023 "Recent Items##hs"
  , window "AboutLand" [] 2024 Panels panelsDock 2024 "About Land##hs"
  , window "GroupSearch" [] 2025 Panels panelsDock 2025 "Group Search##hs"
  , window "Outfits" [] 2026 Panels panelsDock 2026 "Outfits##hs"
  , window "RegionInfo" [] 2027 Panels panelsDock 2027 "Region Info##hs"
  , window "WorldMap" [] 2018 Panels panelsDock 2018 "World Map##hs"
  , window "PeopleSearch" [] 2016 Panels panelsDock 2016 "People Search##hs"
  , window "QuickSearch" [] 2031 Panels panelsDock 2110 "Quick Find##hs"
  , window "Preferences" [] 2019 Panels panelsDock 2019 "Preferences##hs"
  , window "Environment" [] 2060 Panels panelsDock 2060 "Environment##hs"
  , window "Ellie" ["assistant"] 2061 Panels panelsDock 2061 "Ellie  [Ctrl+E]##ellie"
  , window "DockManager" [] 2032 Panels utilityNoDock 2032 "Dock Manager##hs"
  , window "Emoji" [] 2033 Panels utilityNoDock 2033 "Emoji##hs"
  , window "QuickActions" ["actions"] 2034 Panels utilityNoDock 2034 "Quick Actions##hs"
  -- #5 (2026-09-12): the Escape "game menu". Modeled on QuickActions (Window +
  -- utility, non-dockable); toggle/close id 2029 is free and its WindowX close
  -- policy routes the [X] through the standard manifest close guard.
  , window "GameMenu" [] 2029 Panels utilityNoDock 2029 "Menu##hs_gamemenu"
  -- 2026-09-13: the "Camera" panel (third-person camera defaults), opened by the
  -- Camera button in Preferences > Graphics; Esc closes it (WndProc). Non-dockable
  -- utility window like GameMenu; toggle/close id 2046 is free.
  , window "Camera" [] 2046 Panels utilityNoDock 2046 "Camera##hs_camera"
  -- 2026-09-13: the "Avatars" panel (avatar detail budget + name-tag size/distance/
  -- occlusion), opened by the Avatars button in Preferences > Graphics; Esc closes it.
  -- Same shape as Camera above; toggle/close id 2047 is free.
  , window "Avatars" [] 2047 Panels utilityNoDock 2047 "Avatars##hs_avatars"
  -- 2026-09-13 REWORK: the "Collision Camera" panel (spring-arm camera that keeps
  -- the eye out of walls), opened by the Collision Camera button in Preferences >
  -- Graphics; Esc closes it (WndProc). Same shape as the Camera panel above;
  -- toggle/close id 2048 is free.
  , window "CollisionCamera" [] 2048 Panels utilityNoDock 2048 "Collision Camera##hs_collisioncam"
  -- 2026-09-13: "Ellie Controls" (the Ellie provider selector), opened by the
  -- Ellie entry in the Escape game menu; Esc closes it. Same shape as Camera
  -- above; toggle/close id 2049 is the last free id in the 2000-2049 band.
  , window "EllieControls" [] 2049 Panels utilityNoDock 2049 "Ellie Controls##hs_elliecontrols"
  -- 2026-09-14: "Advanced Graphics" (shadow caster distance + shadow quality), opened
  -- by the Advanced Graphics button in Preferences > Graphics; Esc closes it (WndProc)
  -- with the rest of that family. Same non-dockable utility shape as Camera / Avatars /
  -- CollisionCamera above. 2000-2049 is full, so this takes 2050 -- verified free.
  , window "AdvancedGraphics" [] 2050 Panels utilityNoDock 2050 "Advanced Graphics##hs_advgfx"
  , PanelSpec "ChatOverlay" ["overlay"] Overlay (Just 2035) Panels
      (NotDockable "chat overlay is viewport chrome, not a window") ToggleOnly Never False
      (Just (PlainWindow "##chat_overlay"))
  , window "RLV" [] 2036 PanelSubmit panelSubmitNoDock 2036 "RLV Status##hs"
  , window "Voice" [] 2037 Panels panelsDock 2037 "Voice##hs"
  , window "BabyGrid" [] 2038 Panels panelsDock 2038 "BabyGrid P2P##hs"
  , window "GroupChat" [] 2039 Panels panelsDock 2039 "Group Chat###grp_chat"
  , window "AvatarEditor" [] 2040 PanelSubmit panelSubmitNoDock 2040 "My avatar##hs"
  , window "BuildTools" [] 2041 Panels panelsDock 2041 "Build Tools##hs"
  , window "LandTools" [] 2042 Panels panelsDock 2042 "Land Tools##hs"
  , window "Search" [] 2043 Panels panelsDock 2043 "Search  [Ctrl+F]##hs"
  , window "Music" [] 2044 Panels panelsDock 2044 "Music Player##hs"
  , window "DJ" [] 2045 Panels panelsDock 2045 "On Air##hs"
  , chrome "StatsBar" (Just (PlainWindow "##statsbar"))
  , chrome "MenuBar" Nothing
  , chrome "Panels" (Just (PlainWindow "Panels##hs"))
  , chrome "Toolbar" (Just (PlainWindow "##toolbar"))
  , transient "Inspector" Modal (CloseWindow 2104 "Inspector##hs")
  , transient "Profile" Modal (CloseWindow 2105 "Profile##hs")
  , transient "GroupInfo" Modal (CloseWindow 2106 "Group Info##hs")
  , transient "SendNotice" Modal (CloseWindow 2107 "Send Notice##hs")
  , transient "ContextMenu" Overlay (PlainWindow "##ctx_menu")
  , transient "Annotation" Modal (CloseWindow 4401 "Annotation (Ctrl+Shift+A)")
  , transient "ScriptDialog" Modal (CloseWindow 2100 "Script Dialog##hs")
  -- 2026-12-05 (lane-DEVTOOLS): a script's llLoadURL offer (Viewer.ScriptPrompts), X id 2112 (opens nothing).
  , transient "LoadURL" Modal (CloseWindow 2112 "Load URL##hs_loadurl")
  -- 2026-12-13 (lane-VIDEO): a script's llMapDestination offer (ScriptTeleportRequest), X id 2113 (moves nothing).
  , transient "ScriptTeleport" Modal (CloseWindow 2113 "Map destination##hs_scripttp")
  , transient "PayDialog" Modal (CloseWindow 2102 "Pay##hs_pay")
  , transient "NotificationModal" Modal (CloseWindow 2101 "Notification##hs_notif_modal")
  , transient "Toast" Overlay (PlainWindow "Notification##toast_0")
  , transient "About" Modal (CloseWindow 2109 "About##hs")
  -- 2026-11-10 (alpha, Help > Controls): the Help window, tabs Controls (the controls card) and
  -- Chat commands; canonical name kept, title shows "Help".
  , transient "Commands" Modal (CloseWindow 2108 "Help##hs")
  -- 2026-11-22 [CAMGUIDE]: the first-launch camera guide (Viewer.GUI.CameraGuide), X id 2111.
  -- 2026-12-21 (lane-GUI): the question a Join Group click opens (fee, then Join / Cancel), X id 2114 (joins nothing).
  -- 2026-12-21 (lane-GUI): the second question before a script may take L$, X id 2115 (grants nothing).
  , transient "DebitAsk" Modal (CloseWindow 2115 "Take L$ from your account?##hs_debitask")
  , transient "GroupJoin" Modal (CloseWindow 2114 "Join group##hs_groupjoin")
  , transient "CameraGuide" Modal (CloseWindow 2111 "Camera controls##hs_camguide")
  , transient "AnnotationHint" Overlay (PlainWindow "##annot_hint")
  -- One spec, N live windows: one per popped-out conversation, each with its
  -- own close id (WidgetIds.imButton, the one below is slot 0's). yeuph 2026-09-13: "the panel itself doesn't have an X" - it was a
  -- PlainWindow, so ImGui drew no title-bar close box at all and the only way
  -- out was the inner button. Declared CloseWindow so the manifest states the
  -- X exists; 'panelWindowWithClose' substitutes the per-instance id.
  , transient "IMPopout" Modal (CloseWindow 2100000006 "Resident###im_00000000-0000-0000-0000-000000000000")
  , transient "EventDetail" Modal (PlainWindow "Event: fixture##event_detail")
  , transient "InventoryItemProperties" Modal (PlainWindow "Item Properties##inv_props")
  , transient "InventoryItemContext" Overlay (PlainWindow "Item##inv_ctx")
  , transient "InventoryFolderContext" Overlay (PlainWindow "Folder##inv_ctx")
  , transient "InventoryLibraryContext" Overlay (PlainWindow "Library item##lib_ctx")  -- [LIB] the Library item menu
  , transient "InventoryRename" Modal (PlainWindow "Rename##inv_rename")
  , transient "InventoryGivePicker" Modal (PlainWindow "Give To...##inv_give")
  , transient "RestartWarning" Overlay (PlainWindow "##restart_warn")
  -- 2026-11-04 (gate G1): the On Air badge (Broadcast.renderBroadcastBadge, called from
  -- renderAllPanels every build). It shows while a broadcast is live / failed / uncertain
  -- and the DJ panel's own phase label is not on screen; broadcast state opens it, not a
  -- panel toggle, so it is a transient overlay like Toast and RestartWarning.
  , transient "BroadcastBadge" Overlay (PlainWindow "##dj_live")
  -- 2026-12-13 [CAPTURE] (lane-DEVTOOLS): the REC badge (Panels.renderRecBadge, called from
  -- renderAllPanels every build). It shows while a network capture file is open; capture state
  -- opens it, not a panel toggle. '####' = no background, no inputs (the engine's 4-hash rule):
  -- it never takes a click from the world or a panel under it.
  , transient "RecBadge" Overlay (PlainWindow "####rec_badge")
  -- 2026-12-05 [M31-CRASHCONSENT] (lane-DEVTOOLS): the crash-report consent window
  -- (Viewer.GUI.CrashConsent.consentWindow, drawn in-world while consent is unasked). It
  -- emitted its window outside PanelSpec since CRASHBUNDLE (12-03); consent state opens it,
  -- not a panel toggle, so it is a transient modal like CameraGuide.
  , transient "CrashConsent" Modal (PlainWindow "Crash reports")
  -- 2026-12-09 [TPV-FIX2 item 4] (lane-DEVTOOLS): the first-run questions card (updates, RLV;
  -- Viewer.GUI.FirstRunConsent.firstRunWindow, drawn in-world while either answer is not given).
  -- Answers open it, not a panel toggle: a transient modal like CrashConsent.
  , transient "FirstRunConsent" Modal (PlainWindow "Before you start")
  -- These emitters are compiled but currently have no call path from
  -- renderAllPanels. They remain explicit so re-enabling one cannot silently
  -- create a surface outside the manifest and gate inventory.
  , transientOwned "AnnotationHoverOverlay" Overlay (Other "unwired helper")
      (PlainWindow "####annot_hover_overlay")
  , transientOwned "FavoritesBar" Overlay (Other "unwired helper")
      (PlainWindow "##favbar")
  , transientOwned "InventorySelectionActions" Overlay (Other "unwired helper")
      (PlainWindow "Selection Actions##inv_multi")
  , transientOwned "InventoryDragIndicator" Overlay (Other "unwired helper")
      (PlainWindow "##inv_drag_indicator")
  , transientOwned "BuildScriptEditor" Modal (Other "unwired helper")
      (PlainWindow "Script Editor##hs")
  , transientOwned "ScriptViewer" Modal (Other "unwired helper")
      (PlainWindow "Script: fixture##script_viewer")
  , transientOwned "LoginMenu" Modal (Other "LoginMenu")
      (PlainWindow "##login-menu")
  , PanelSpec "Stats" [] Chrome Nothing (Other "legacy inert /stats state key")
      (NotDockable "legacy /stats writes state but has no renderer") ToggleOnly Never False Nothing
  ]

togglePanelSpecs :: [PanelSpec]
togglePanelSpecs = filter (isJust . toggleId) panelSpecs

windowPanelSpecs :: [PanelSpec]
windowPanelSpecs = filter ((== Window) . kind) panelSpecs

dockablePanelSpecs :: [PanelSpec]
dockablePanelSpecs = filter ((== Dockable) . dockPolicy) windowPanelSpecs

togglePanelNames, windowPanelNames, dockablePanelNames, panelStateNames :: [Text]
togglePanelNames = map canonicalName togglePanelSpecs
windowPanelNames = map canonicalName windowPanelSpecs
dockablePanelNames = map canonicalName dockablePanelSpecs
panelStateNames =
  [ canonicalName spec
  | spec <- panelSpecs
  , kind spec == Window || kind spec == Chrome
  ]

defaultPanelState :: Map Text Bool
defaultPanelState = Map.fromList
  [ (canonicalName spec, defaultOpen spec)
  | spec <- panelSpecs
  , kind spec == Window || kind spec == Chrome
  ]

lookupPanelSpec :: Text -> Maybe PanelSpec
lookupPanelSpec name = find ((== name) . canonicalName) panelSpecs

lookupPanelSpecCanonical :: Text -> Maybe PanelSpec
lookupPanelSpecCanonical raw =
  let folded = T.toCaseFold raw
      names spec = canonicalName spec : aliases spec
  in find (any ((== folded) . T.toCaseFold) . names) panelSpecs

canonicalPanelName :: String -> Maybe Text
canonicalPanelName = fmap canonicalName . lookupPanelSpecCanonical . T.pack

panelToggleIdMaybe :: Text -> Maybe Word32
panelToggleIdMaybe name = toggleId =<< lookupPanelSpec name

panelNameFromToggleId :: Word32 -> Maybe Text
panelNameFromToggleId wanted =
  canonicalName <$> find ownsWindowId panelSpecs
  where
    -- The legacy name is retained because it is the public focused-window/X
    -- lookup.  Usually the engine window ID is the toggle ID; QuickSearch is
    -- the one current exception (toggle 2031, emitted X/focus ID 2110).
    ownsWindowId spec =
      toggleId spec == Just wanted
      || (kind spec == Window && expectedCloseId spec == Just wanted)

panelCanDock :: Text -> Bool
panelCanDock name = maybe False ((== Dockable) . dockPolicy) (lookupPanelSpec name)

panelPersistenceFor :: Text -> PanelPersistence
panelPersistenceFor name = maybe Never persistence (lookupPanelSpec name)

panelWindowCommand :: Text -> UICmd
panelWindowCommand name =
  case expectedWindow =<< lookupPanelSpec name of
    Just (PlainWindow title) -> BeginWindow title
    Just (CloseWindow closeId title) -> BeginWindowClose closeId title
    Nothing -> error ("panel has no declared window identity: " ++ T.unpack name)

panelWindowWithTitle :: Text -> Text -> UICmd
panelWindowWithTitle name title =
  case expectedWindow =<< lookupPanelSpec name of
    Just (PlainWindow _) -> BeginWindow title
    Just (CloseWindow closeId _) -> BeginWindowClose closeId title
    Nothing -> error ("panel has no declared window identity: " ++ T.unpack name)

-- | Begin a window whose close id is per-INSTANCE rather than per-panel.
--
-- For surfaces that exist N times over (the IM pop-outs, one per conversation
-- slot): the spec still decides WHETHER the window has a title-bar X, so the
-- manifest stays the single authority, while the caller supplies WHICH id this
-- instance emits. Refuses a spec that declares no X, so the two cannot drift.
panelWindowWithClose :: Text -> Word32 -> Text -> UICmd
panelWindowWithClose name instanceCloseId title =
  case expectedWindow =<< lookupPanelSpec name of
    Just (CloseWindow _ _) -> BeginWindowClose instanceCloseId title
    Just (PlainWindow _) ->
      error ("panel declares no title-bar X: " ++ T.unpack name)
    Nothing -> error ("panel has no declared window identity: " ++ T.unpack name)

-- | The EXACT ImGui window name a panel opens with — the same string
-- 'panelWindowCommand' hands to BeginWindow / BeginWindowClose.
--
-- 2026-09-19 (dC, R93b).  This is what a native placement request must carry.
-- ImGui resolves window names by EXACT match — both 'ImGui::DockBuilderDockWindow'
-- and 'ImGui::SetWindowPos' look the window up by its full name — and the canonical
-- panel name is NOT that name: "Friends" is not "Friends##hs", and "Chat" is not
-- "Chat  [Ctrl+H]##chat_panel".  A float request built from the canonical name
-- therefore finds no window at all and the whole opcode-56 handler is a SILENT
-- NO-OP.  That is why routing /undock through floatNamedPanel (c3d5b676) changed
-- nothing on screen.
panelWindowTitle :: Text -> Maybe Text
panelWindowTitle name =
  case expectedWindow =<< lookupPanelSpec name of
    Just (PlainWindow title) -> Just title
    Just (CloseWindow _ title) -> Just title
    Nothing -> Nothing

expectedCloseId :: PanelSpec -> Maybe Word32
expectedCloseId spec = case expectedWindow spec of
  Just (CloseWindow closeId _) -> Just closeId
  _ -> Nothing

duplicates :: Ord a => [a] -> [a]
duplicates values = [value | grouped@(value:_) <- group (sort values), length grouped > 1]

validatePanelSpecs :: [Text]
validatePanelSpecs =
  let canonicalKeys = map (T.toCaseFold . canonicalName) panelSpecs
      aliasKeys = concatMap (map T.toCaseFold . aliases) panelSpecs
      allNameKeys = canonicalKeys ++ aliasKeys
      ids = mapMaybe toggleId panelSpecs
      emptyEnums =
        [ canonicalName spec
        | spec <- panelSpecs
        , T.null (canonicalName spec)
        ]
      windowWithoutClose =
        [ canonicalName spec
        | spec <- windowPanelSpecs
        , expectedCloseId spec == Nothing || closePolicy spec /= WindowX
        ]
      badDock =
        [ canonicalName spec
        | spec <- panelSpecs
        , dockPolicy spec == Dockable && kind spec /= Window
        ]
  in map ("duplicate panel/alias: " <>) (duplicates allNameKeys)
     ++ map ("duplicate toggle id: " <>) (map (T.pack . show) (duplicates ids))
     ++ map ("empty canonical name: " <>) emptyEnums
     ++ map ("window lacks X identity: " <>) windowWithoutClose
     ++ map ("non-window marked dockable: " <>) badDock
