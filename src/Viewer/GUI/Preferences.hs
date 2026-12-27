{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Enhanced Preferences panel with categorized tabs, search-as-you-type,
-- graphics presets, and JSON export/import.
-- Button/widget IDs: 19000-19199 (extends existing 19000-19099 range).
module Viewer.GUI.Preferences
  ( renderPreferencesPanel
  ) where

import Data.IORef
import Data.Word
import Data.Text (Text)
import qualified Data.Text as T
import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.GUI.PanelState (GUIState(..), PrefsSearchState(..))
import Viewer.Config (searchSettings)

-- | Render the full preferences panel with categorized tabs and search.
-- This replaces the old renderPreferences in Panels.hs.
{-# INLINE renderPreferencesPanel #-}
renderPreferencesPanel :: GUIState -> PrefsSearchState -> IO [UICmd]
renderPreferencesPanel gs pss = do
  -- Read all current settings from GUIState IORef fields
  drawDist    <- readIORef (gsDrawDistance gs)
  soundMuted  <- readIORef (gsWorldSoundMuted gs)
  musicMuted  <- readIORef (gsParcelMusicMuted gs)
  chatFilter  <- readIORef (gsChatFilter gs)
  showTs      <- readIORef (gsShowTimestamps gs)
  busyOn      <- readIORef (gsBusyMode gs)
  awayOn      <- readIORef (gsAwayMode gs)
  toastDur    <- readIORef (gsToastDuration gs)
  chatLogOn   <- readIORef (gsChatLogEnabled gs)
  autoDecObj  <- readIORef (gsAutoDeclineObjects gs)
  autoDecGrp  <- readIORef (gsAutoDeclineGroupInvites gs)
  chatFont    <- readIORef (gsChatFontScale gs)
  maxBw       <- readIORef (gsMaxBandwidth gs)
  autoAfk     <- readIORef (gsAutoAfkMinutes gs)
  chatOverlay <- readIORef (gsChatOverlay gs)
  chatOvlLns  <- readIORef (gsChatOverlayLines gs)
  searchTxt   <- readIORef (prfSearchText pss)

  let isSearching = not (T.null searchTxt)
      matchResults = searchSettings searchTxt

  -- Check which categories have matches
  let catHasMatch :: Text -> Bool
      catHasMatch cat = any (\(c, _, _) -> c == cat) matchResults

  return $
    [ SetWindowSize 420 0
    , panelWindowCommand "Preferences"
    -- Search bar at top
    , InputText 19100 searchTxt
    , Tooltip "Search settings by name"
    ]
    ++
    if isSearching
    then renderSearchResults matchResults drawDist soundMuted musicMuted
           chatFilter showTs busyOn awayOn toastDur chatLogOn autoDecObj
           autoDecGrp chatFont maxBw autoAfk chatOverlay chatOvlLns
    else renderTabbedPrefs drawDist soundMuted musicMuted chatFilter showTs
           busyOn awayOn toastDur chatLogOn autoDecObj autoDecGrp chatFont
           maxBw autoAfk chatOverlay chatOvlLns
    ++
    [ Separator
    , Button 19071 "Save Now"
    , Tooltip "Save all preferences to disk immediately"
    , SameLine
    , Button 19070 "Reset to Defaults"
    , Tooltip "Reset all preferences to factory defaults"
    , SameLine
    , Button 19110 "Export..."
    , Tooltip "Export preferences to JSON file"
    , SameLine
    , Button 19111 "Import..."
    , Tooltip "Import preferences from JSON file"
    , EndWindow
    ]

-- | Render search results: show matching settings with their controls.
{-# INLINE renderSearchResults #-}
renderSearchResults :: [(Text, Text, Text)]
                    -> Float -> Bool -> Bool -> Int -> Bool -> Bool -> Bool
                    -> Float -> Bool -> Bool -> Bool -> Float -> Int -> Int
                    -> Bool -> Int
                    -> [UICmd]
renderSearchResults matches drawDist soundMuted musicMuted chatFilter
    showTs busyOn awayOn toastDur chatLogOn autoDecObj autoDecGrp
    chatFont maxBw autoAfk chatOverlay chatOvlLns =
  let renderMatch (cat, name, desc) = case (cat, name) of
        ("Graphics", "Draw Distance") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 6001 "Draw Distance" drawDist 16 512
          ]
        ("Graphics", "Render Quality") ->
          [ ColorText cat 0.4 0.7 1.0
          , UIText "Presets:"
          , SameLine, ButtonWrap 19030 "Low (64m)"
          , SameLine, ButtonWrap 19031 "Med (128m)"
          , SameLine, ButtonWrap 19032 "High (256m)"
          , SameLine, ButtonWrap 19033 "Ultra (512m)"
          ]
        ("Audio", "Mute World Sounds") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19010 "Mute World Sounds" soundMuted
          ]
        ("Audio", "Mute Parcel Music") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19011 "Mute Parcel Music" musicMuted
          ]
        ("Audio", "Master Volume") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 19130 "Master Volume" 1.0 0.0 1.0
          ]
        ("Audio", "Music Volume") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 19131 "Music Volume" 0.5 0.0 1.0
          ]
        ("Audio", "Sound Effects Volume") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 19132 "SFX Volume" 0.8 0.0 1.0
          ]
        ("Chat", "Show Timestamps") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19024 "Show Timestamps" showTs
          ]
        ("Chat", "Chat Logging") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19040 "Auto-log Chat to File" chatLogOn
          ]
        ("Chat", "Font Scale") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 19050 "Chat Font Scale" chatFont 0.5 2.0
          ]
        ("Chat", "Chat Overlay") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19080 "Chat Overlay Bar" chatOverlay
          ]
        ("Chat", "Overlay Lines") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 19081 "Overlay Lines" (fromIntegral chatOvlLns) 3 20
          ]
        ("Chat", "Chat Filter") ->
          [ ColorText cat 0.4 0.7 1.0
          , UIText "Chat Type Filter"
          , if chatFilter == 0 then ColorButton 19020 "All" 0.15 0.55 0.15 else Button 19020 "All"
          , SameLine, if chatFilter == 1 then ColorButton 19021 "Say" 0.15 0.55 0.15 else Button 19021 "Say"
          , SameLine, if chatFilter == 2 then ColorButton 19022 "Shout" 0.15 0.55 0.15 else Button 19022 "Shout"
          , SameLine, if chatFilter == 3 then ColorButton 19023 "Whisper" 0.15 0.55 0.15 else Button 19023 "Whisper"
          ]
        ("Privacy", "Busy Mode") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19026 "Busy Mode" busyOn
          ]
        ("Privacy", "Away Mode") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19027 "Away Mode" awayOn
          ]
        ("Privacy", "Auto-AFK") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 19043 "Auto-AFK (minutes)" (fromIntegral autoAfk) 0 30
          ]
        ("Privacy", "Auto-decline Objects") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19041 "Auto-decline Object Inventory" autoDecObj
          ]
        ("Privacy", "Auto-decline Groups") ->
          [ ColorText cat 0.4 0.7 1.0
          , Checkbox 19042 "Auto-decline Group Invitations" autoDecGrp
          ]
        ("Network", "Max Bandwidth") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 19060 "Max Bandwidth (kbps)" (fromIntegral maxBw) 100 3000
          ]
        ("Network", "Toast Duration") ->
          [ ColorText cat 0.4 0.7 1.0
          , SliderFloat 19025 "Toast Duration (s)" toastDur 2 30
          ]
        _ ->
          [ ColorText cat 0.4 0.7 1.0
          , UIText (name <> ": " <> desc)
          ]
  in if null matches
     then [ ColorText "No matching settings found." 0.5 0.5 0.5 ]
     else concatMap (\m -> renderMatch m ++ [Separator]) matches

-- | Render the normal tabbed preferences view.
{-# INLINE renderTabbedPrefs #-}
renderTabbedPrefs :: Float -> Bool -> Bool -> Int -> Bool -> Bool -> Bool
                  -> Float -> Bool -> Bool -> Bool -> Float -> Int -> Int
                  -> Bool -> Int
                  -> [UICmd]
renderTabbedPrefs drawDist soundMuted musicMuted chatFilter showTs
    busyOn awayOn toastDur chatLogOn autoDecObj autoDecGrp chatFont
    maxBw autoAfk chatOverlay chatOvlLns =
  -- Graphics tab
  [ TabBarBegin 19000 "##prefs_tabs"
  , TabItem 19001 "Graphics" True
  , SliderFloat 6001 "Draw Distance" drawDist 16 512
  , UIText "Presets:"
  , SameLine, ButtonWrap 19030 "Low (64m)"
  , SameLine, ButtonWrap 19031 "Med (128m)"
  , SameLine, ButtonWrap 19032 "High (256m)"
  , SameLine, ButtonWrap 19033 "Ultra (512m)"
  , Separator
  , ColorText "(Engine-controlled rendering settings)" 0.5 0.5 0.5
  , TabItemEnd
  -- Audio tab
  , TabItem 19002 "Audio" False
  , Checkbox 19010 "Mute World Sounds" soundMuted
  , Checkbox 19011 "Mute Parcel Music" musicMuted
  , Separator
  , SliderFloat 19130 "Master Volume" 1.0 0.0 1.0
  , SliderFloat 19131 "Music Volume" 0.5 0.0 1.0
  , SliderFloat 19132 "SFX Volume" 0.8 0.0 1.0
  , TabItemEnd
  -- Chat tab
  , TabItem 19003 "Chat" False
  , UIText "Chat Type Filter"
  , if chatFilter == 0 then ColorButton 19020 "All" 0.15 0.55 0.15 else Button 19020 "All"
  , SameLine, if chatFilter == 1 then ColorButton 19021 "Say" 0.15 0.55 0.15 else Button 19021 "Say"
  , SameLine, if chatFilter == 2 then ColorButton 19022 "Shout" 0.15 0.55 0.15 else Button 19022 "Shout"
  , SameLine, if chatFilter == 3 then ColorButton 19023 "Whisper" 0.15 0.55 0.15 else Button 19023 "Whisper"
  , Separator
  , Checkbox 19024 "Show Timestamps" showTs
  , Separator
  , Checkbox 19040 "Auto-log Chat to File" chatLogOn
  , ColorText "  Saves to chat_YYYY-MM-DD.log daily" 0.5 0.5 0.5
  , Separator
  , SliderFloat 19050 "Chat Font Scale" chatFont 0.5 2.0
  , Separator
  , Checkbox 19080 "Chat Overlay Bar" chatOverlay
  , ColorText "  Compact chat bar at bottom of screen" 0.5 0.5 0.5
  , SliderFloat 19081 "Overlay Lines" (fromIntegral chatOvlLns) 3 20
  , TabItemEnd
  -- Notify tab
  , TabItem 19004 "Notify" False
  , SliderFloat 19025 "Toast Duration (s)" toastDur 2 30
  , TabItemEnd
  -- Privacy tab
  , TabItem 19005 "Privacy" False
  , Checkbox 19026 "Busy Mode" busyOn
  , ColorText "  Auto-respond to IMs when enabled" 0.5 0.5 0.5
  , Separator
  , Checkbox 19027 "Away Mode" awayOn
  , ColorText "  Show AFK status in status bar" 0.5 0.5 0.5
  , SliderFloat 19043 "Auto-AFK (minutes)" (fromIntegral autoAfk) 0 30
  , ColorText (if autoAfk == 0 then "  Auto-AFK disabled" else "  AFK after " <> T.pack (show autoAfk) <> " min idle") 0.5 0.5 0.5
  , Separator
  , Checkbox 19041 "Auto-decline Object Inventory" autoDecObj
  , ColorText "  Decline scripted object offers automatically" 0.5 0.5 0.5
  , Checkbox 19042 "Auto-decline Group Invitations" autoDecGrp
  , ColorText "  Decline group invitations automatically" 0.5 0.5 0.5
  , TabItemEnd
  -- Network tab
  , TabItem 19006 "Network" False
  , SliderFloat 19060 "Max Bandwidth (kbps)" (fromIntegral maxBw) 100 3000
  , ColorText "  The most data OpenGirl downloads each second (lower = objects and textures load more slowly)" 0.5 0.5 0.5
  , Separator
  , ColorText "Keyboard and mouse: press F1, or Help > Controls." 0.8 0.8 0.8
  , TabItemEnd
  , TabBarEnd
  ]
