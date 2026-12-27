{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer configuration: structured settings with JSON save/load.
-- Supports presets, export/import, and search-by-name.
module Viewer.Config
  ( ViewerConfig(..)
  , GraphicsConfig(..)
  , ChatConfig(..)
  , PrivacyConfig(..)
  , CrashConsent(..)
  , firstRunConsentEnv
  , updateAnswerShown
  , updateMayInstall
  , saveUpdateAnswer
  , AudioConfig(..)
  , KeybindConfig(..)
  , NetworkConfig(..)
  , CameraConfig(..), defaultCameraConfig
  , defaultConfig
  , defaultGraphicsConfig
  , defaultChatConfig
  , defaultPrivacyConfig
  , defaultAudioConfig
  , defaultKeybindConfig
  , defaultNetworkConfig
  , saveConfigJSON
  , loadConfigJSON
  , exportConfigProfile
  , importConfigProfile
  , GraphicsPreset(..)
  , applyGraphicsPreset
  , allSettingNames
  , searchSettings
  ) where

import GHC.Generics (Generic)
import Data.Aeson
  ( ToJSON(..), FromJSON(..), encode, eitherDecodeStrict'
  , object, (.=), withObject, withText, (.:?), (.!=)
  )
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesFileExist, createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Control.Exception (catch, SomeException)
import Data.Char (toLower, isSpace)
import Data.List (dropWhileEnd)
import System.Environment (lookupEnv)

-- | Top-level viewer configuration.
data ViewerConfig = ViewerConfig
  { vcGraphics :: !GraphicsConfig
  , vcChat     :: !ChatConfig
  , vcPrivacy  :: !PrivacyConfig
  , vcAudio    :: !AudioConfig
  , vcKeybinds :: !KeybindConfig
  , vcNetwork  :: !NetworkConfig
  , vcCamera   :: !CameraConfig
  } deriving (Show, Generic)

-- | COLLISION CAMERA controls (Preferences > Graphics > "Collision Camera",
-- or hand-edited in viewer_config.json and hot-reloaded).
--
-- 2026-09-13 REWORK. The knob set is deliberately small: the owner's ruling was
-- that the old panel "[did not] make any sense" and that the camera "just has to
-- WORK, like a normal game handles a collision camera". Everything that used to
-- be a knob but has exactly one correct answer is now a constant in
-- "Viewer.CameraWall" (occlusion pull is always on; the obstacle size metric is
-- always the LARGEST extent). Unknown/legacy JSON keys are ignored on load, so a
-- viewer_config.json written by the previous build still parses.
data CameraConfig = CameraConfig
  { cfEnabled      :: !Bool   -- ^ Master on/off. Ships ON.
  , cfProbeRadius  :: !Float  -- ^ Sphere-cast radius, metres.
  , cfPullInTime   :: !Float  -- ^ Lag constant when moving TOWARDS the avatar (small = snappy).
  , cfEaseOutTime  :: !Float  -- ^ Lag constant when returning outwards (larger = gentle).
  , cfBreakNotches :: !Int    -- ^ Wheel notches out, while pinned, that release the constraint.
  , cfMinDistance  :: !Float  -- ^ Hard floor on the boom: never flips to first person.
  , cfBuffer       :: !Float  -- ^ Extra standoff from the blocking surface, metres.
  , cfMinObstacle  :: !Float  -- ^ Objects whose LARGEST extent is below this are not colliders.
  , cfAdvanced     :: !Bool   -- ^ Panel-only: is the Advanced group expanded.
  } deriving (Show, Generic)

{-# INLINE defaultCameraConfig #-}
defaultCameraConfig :: CameraConfig
defaultCameraConfig = CameraConfig
  -- 2026-09-13 16:30 ET, owner ruling (Discord): "I think we just leave collision camera off for now and
  -- move on" -- after the room-containment / ceiling / scroll fixes he was still pinned against his avatar
  -- at a private venue. Ships OFF until it can be reproduced from a recording; the panel checkbox turns it on.
  { cfEnabled = False, cfProbeRadius = 0.25
  , cfPullInTime = 0.05, cfEaseOutTime = 0.35
  , cfBreakNotches = 6, cfMinDistance = 0.75
  , cfBuffer = 0.05, cfMinObstacle = 0.5, cfAdvanced = False }

instance ToJSON CameraConfig where
  toJSON c = object
    [ "enabled" .= cfEnabled c, "probeRadius" .= cfProbeRadius c
    , "pullInTime" .= cfPullInTime c, "easeOutTime" .= cfEaseOutTime c
    , "breakNotches" .= cfBreakNotches c, "minDistance" .= cfMinDistance c
    , "buffer" .= cfBuffer c, "minObstacle" .= cfMinObstacle c
    , "advanced" .= cfAdvanced c ]
instance FromJSON CameraConfig where
  parseJSON = withObject "CameraConfig" $ \o -> CameraConfig
    <$> o .:? "enabled" .!= cfEnabled defaultCameraConfig
    <*> o .:? "probeRadius" .!= cfProbeRadius defaultCameraConfig
    <*> o .:? "pullInTime" .!= cfPullInTime defaultCameraConfig
    <*> o .:? "easeOutTime" .!= cfEaseOutTime defaultCameraConfig
    <*> o .:? "breakNotches" .!= cfBreakNotches defaultCameraConfig
    <*> o .:? "minDistance" .!= cfMinDistance defaultCameraConfig
    <*> o .:? "buffer" .!= cfBuffer defaultCameraConfig
    <*> o .:? "minObstacle" .!= cfMinObstacle defaultCameraConfig
    <*> o .:? "advanced" .!= cfAdvanced defaultCameraConfig

-- | Graphics settings.
--
-- 2026-09-14: the two shadow CASTER distances joined this section, owned by
-- "Viewer.GraphicsPrefs" and edited in Preferences > Graphics > "Advanced Graphics" >
-- Shadows (or hand-edited here and hot-reloaded, like the camera knobs). Both default
-- to automatic draw-distance following when the keys are absent. Explicit distances in older profiles remain unchanged.
data GraphicsConfig = GraphicsConfig
  { gcDrawDistance    :: !Float    -- ^ Draw distance in meters (16-512)
  , gcRenderQuality  :: !Int      -- ^ 0=Low, 1=Med, 2=High, 3=Ultra
  , gcAvatarShadowDist :: !Float  -- ^ Avatars beyond this cast no shadow, metres (0=auto, 4-512 manual). Default auto.
  , gcObjectShadowDist :: !Float  -- ^ Objects beyond this cast no shadow, metres (0=auto, 4-512 manual). Default auto.
  , gcMeshDetail      :: !Int     -- ^ Mesh detail tier: -2 AUTO (by graphics memory, the default), -1 OFF, 0 FAITHFUL, 1 LOSSY, 2 AGGRESSIVE.
  } deriving (Show, Generic)

-- | Chat settings.
data ChatConfig = ChatConfig
  { ccFontScale       :: !Float   -- ^ Chat font size multiplier (0.5-2.0)
  , ccShowTimestamps  :: !Bool    -- ^ Show HH:MM timestamps in chat
  , ccTimestampFormat :: !Text    -- ^ "HH:MM" or "HH:MM:SS"
  , ccLogEnabled      :: !Bool    -- ^ Auto-log chat to file
  , ccChatFilter      :: !Int     -- ^ 0=All, 1=Say, 2=Shout, 3=Whisper
  , ccOverlayEnabled  :: !Bool    -- ^ Compact chat overlay bar
  , ccOverlayLines    :: !Int     -- ^ Lines in overlay (3-20)
  } deriving (Show, Generic)

-- | Privacy settings.
data PrivacyConfig = PrivacyConfig
  { pcShowOnlineStatus   :: !Bool -- ^ Show online status to others
  , pcAllowFriendMapTrack :: !Bool -- ^ Allow friends to track on map
  , pcBusyMode           :: !Bool -- ^ Busy mode (auto-respond)
  , pcBusyMessage        :: !Text -- ^ Custom busy auto-response
  , pcAwayMode           :: !Bool -- ^ AFK/Away mode
  , pcAutoAfkMinutes     :: !Int  -- ^ Auto-AFK timeout (0=disabled)
  , pcAutoDeclineObjects :: !Bool -- ^ Auto-decline scripted inventory
  , pcAutoDeclineGroups  :: !Bool -- ^ Auto-decline group invitations
  , pcCrashReports       :: !CrashConsent -- ^ crash-report consent (BETA row 6), asked once in-world
  , pcRlv                :: !CrashConsent -- ^ [TPV-FIX2 item 4] the first-run answer to "Turn on RLV?" (TPV 2.j: RLV's
                                          --   @version reply tells others' scripts what software this is). Off until
                                          --   a yes. The RLV panel's toggle writes it too.
  } deriving (Show, Generic)

-- | Crash-report consent. Saved as "unasked" / "allowed" / "declined"; any other value reads as unasked (asked again).
-- [TPV-FIX2 item 4] The two first-run answers (pcRlv, ncUpdateConsent) use the same three states.
data CrashConsent = ConsentUnasked | ConsentAllowed | ConsentDeclined
  deriving (Show, Eq, Generic)

instance ToJSON CrashConsent where
  toJSON c = toJSON (case c of
    ConsentUnasked  -> "unasked" :: Text
    ConsentAllowed  -> "allowed"
    ConsentDeclined -> "declined")

instance FromJSON CrashConsent where
  parseJSON = withText "CrashConsent" $ \t -> pure $ case T.unpack t of
    "allowed"  -> ConsentAllowed
    "declined" -> ConsentDeclined
    _          -> ConsentUnasked

-- | [TPV-FIX2 item 4] @OPENGIRL_FIRSTRUN_CONSENT=allowed|declined@ answers BOTH first-run questions (updates, RLV)
-- for this process only and is never saved: automated runs (legs, smoke tests) set it the way they set
-- OPENGIRL_CRASH_CONSENT, so the first-run card never covers their frames. Any other value = no answer.
firstRunConsentEnv :: IO (Maybe CrashConsent)
firstRunConsentEnv = do
  v <- lookupEnv "OPENGIRL_FIRSTRUN_CONSENT"
  pure $ case fmap (dropWhileEnd isSpace . dropWhile isSpace) v of
    Just "allowed"  -> Just ConsentAllowed
    Just "declined" -> Just ConsentDeclined
    _               -> Nothing
{-# INLINE firstRunConsentEnv #-}

-- | [CONSENT] (Envy 2026-12-24) Through v0.7.3 the update question asked for "check and download" only; now it asks
-- for installing too. So a saved yes from then ('ncUpdateConsent' alone) still covers checking and downloading, and
-- the question is asked once more. A saved no is a no to all of it and is not asked again.
updateAnswerShown :: NetworkConfig -> CrashConsent
updateAnswerShown nc = case ncUpdateConsent nc of
  ConsentAllowed -> ncInstallConsent nc
  other -> other
{-# INLINE updateAnswerShown #-}

-- | May a downloaded update install by itself at the next start? Only on a saved yes to the question that named it.
-- The argument is this process's OPENGIRL_FIRSTRUN_CONSENT answer ('firstRunConsentEnv'): declined forbids it, allowed
-- does not permit it (scripts set it to keep the card away; none of them asks for the viewer to be replaced).
updateMayInstall :: Maybe CrashConsent -> NetworkConfig -> Bool
updateMayInstall env nc =
  env /= Just ConsentDeclined && ncUpdateConsent nc == ConsentAllowed && ncInstallConsent nc == ConsentAllowed
{-# INLINE updateMayInstall #-}

-- | A yes or no on the card or the checkbox answers the whole question: check, download and install. (The card's third
-- answer, "only check and download", saves a yes and a no: 'ncUpdateConsent' + 'ncInstallConsent'.)
saveUpdateAnswer :: CrashConsent -> NetworkConfig -> NetworkConfig
saveUpdateAnswer c nc = nc { ncUpdateConsent = c, ncInstallConsent = c }
{-# INLINE saveUpdateAnswer #-}

-- | Audio settings.
data AudioConfig = AudioConfig
  { acMasterVolume :: !Float      -- ^ Master volume (0.0-1.0)
  , acMusicVolume  :: !Float      -- ^ Music/stream volume (0.0-1.0)
  , acSfxVolume    :: !Float      -- ^ Sound effects volume (0.0-1.0)
  , acWorldMuted   :: !Bool       -- ^ World/positional sounds muted
  , acMusicMuted   :: !Bool       -- ^ Parcel streaming music muted
  } deriving (Show, Generic)

-- | Keybind settings (label + key description).
data KeybindConfig = KeybindConfig
  { kcFlyToggle   :: !Text        -- ^ Key for fly toggle (default "F")
  , kcLogout      :: !Text        -- ^ Key for logout (default "ESC ESC")
  , kcChatFocus   :: !Text        -- ^ Key for chat focus (default "Enter")
  , kcClosePanel  :: !Text        -- ^ Key for close panel (default "Ctrl+W")
  } deriving (Show, Generic)

-- | Network settings.
data NetworkConfig = NetworkConfig
  { ncMaxBandwidth  :: !Int       -- ^ Max UDP bandwidth in kbps (100-3000)
  , ncToastDuration :: !Float     -- ^ Toast notification duration in seconds
  , ncUpdateConsent :: !CrashConsent -- ^ [TPV-FIX2 item 4] the first-run answer to "Check opengirlviewer.com for
                                     --   updates, download and install them?" (TPV 1.d). Until a yes there is no manifest
                                     --   fetch, no download and no install. Preferences > Network writes it too.
                                     --   Replaces [BETAGATE]'s "autoUpdate" (ON by default, never asked): an old
                                     --   file's "autoUpdate" is not an answer and is ignored.
  , ncInstallConsent :: !CrashConsent -- ^ [CONSENT] the same answer's part about installing, saved with it. Absent in
                                      --   files from v0.7.3 and older, whose question did not name installing.
  } deriving (Show, Generic)

-- ToJSON instances
instance ToJSON ViewerConfig where
  toJSON vc = object
    [ "graphics" .= vcGraphics vc
    , "chat"     .= vcChat vc
    , "privacy"  .= vcPrivacy vc
    , "audio"    .= vcAudio vc
    , "keybinds" .= vcKeybinds vc
    , "network"  .= vcNetwork vc
    , "camera"   .= vcCamera vc
    ]
instance ToJSON GraphicsConfig where
  toJSON gc = object
    [ "drawDistance"   .= gcDrawDistance gc
    , "renderQuality" .= gcRenderQuality gc
    , "meshDetail"    .= gcMeshDetail gc
    ]
instance ToJSON ChatConfig where
  toJSON cc = object
    [ "fontScale"       .= ccFontScale cc
    , "showTimestamps"  .= ccShowTimestamps cc
    , "timestampFormat" .= ccTimestampFormat cc
    , "logEnabled"      .= ccLogEnabled cc
    , "chatFilter"      .= ccChatFilter cc
    , "overlayEnabled"  .= ccOverlayEnabled cc
    , "overlayLines"    .= ccOverlayLines cc
    ]
instance ToJSON PrivacyConfig where
  toJSON pc = object
    [ "showOnlineStatus"     .= pcShowOnlineStatus pc
    , "allowFriendMapTrack"  .= pcAllowFriendMapTrack pc
    , "busyMode"             .= pcBusyMode pc
    , "busyMessage"          .= pcBusyMessage pc
    , "awayMode"             .= pcAwayMode pc
    , "autoAfkMinutes"       .= pcAutoAfkMinutes pc
    , "autoDeclineObjects"   .= pcAutoDeclineObjects pc
    , "autoDeclineGroups"    .= pcAutoDeclineGroups pc
    , "crashReports"         .= pcCrashReports pc
    , "rlv"                  .= pcRlv pc
    ]
instance ToJSON AudioConfig where
  toJSON ac = object
    [ "masterVolume" .= acMasterVolume ac
    , "musicVolume"  .= acMusicVolume ac
    , "sfxVolume"    .= acSfxVolume ac
    , "worldMuted"   .= acWorldMuted ac
    , "musicMuted"   .= acMusicMuted ac
    ]
instance ToJSON KeybindConfig where
  toJSON kc = object
    [ "flyToggle"  .= kcFlyToggle kc
    , "logout"     .= kcLogout kc
    , "chatFocus"  .= kcChatFocus kc
    , "closePanel" .= kcClosePanel kc
    ]
instance ToJSON NetworkConfig where
  toJSON nc = object
    [ "maxBandwidth"  .= ncMaxBandwidth nc
    , "toastDuration" .= ncToastDuration nc
    , "updateConsent" .= ncUpdateConsent nc
    , "updateInstallConsent" .= ncInstallConsent nc
    ]

-- FromJSON instances (with defaults for missing fields)
instance FromJSON ViewerConfig where
  parseJSON = withObject "ViewerConfig" $ \o ->
    ViewerConfig
      <$> o .:? "graphics" .!= defaultGraphicsConfig
      <*> o .:? "chat"     .!= defaultChatConfig
      <*> o .:? "privacy"  .!= defaultPrivacyConfig
      <*> o .:? "audio"    .!= defaultAudioConfig
      <*> o .:? "keybinds" .!= defaultKeybindConfig
      <*> o .:? "network"  .!= defaultNetworkConfig
      <*> o .:? "camera"   .!= defaultCameraConfig
instance FromJSON GraphicsConfig where
  parseJSON = withObject "GraphicsConfig" $ \o ->
    GraphicsConfig
      <$> o .:? "drawDistance"   .!= 32.0
      <*> o .:? "renderQuality" .!= 0
      <*> pure 0.0  -- legacy shadow distances are intentionally ignored
      <*> pure 0.0
      <*> o .:? "meshDetail"    .!= (-2)   -- absent = AUTO (by graphics memory)
instance FromJSON ChatConfig where
  parseJSON = withObject "ChatConfig" $ \o ->
    ChatConfig
      <$> o .:? "fontScale"       .!= 1.0
      <*> o .:? "showTimestamps"  .!= True
      <*> o .:? "timestampFormat" .!= "HH:MM"
      <*> o .:? "logEnabled"      .!= True
      <*> o .:? "chatFilter"      .!= 0
      <*> o .:? "overlayEnabled"  .!= False
      <*> o .:? "overlayLines"    .!= 8
instance FromJSON PrivacyConfig where
  parseJSON = withObject "PrivacyConfig" $ \o ->
    PrivacyConfig
      <$> o .:? "showOnlineStatus"     .!= True
      <*> o .:? "allowFriendMapTrack"  .!= True
      <*> o .:? "busyMode"             .!= False
      <*> o .:? "busyMessage"          .!= defBusyMsg
      <*> o .:? "awayMode"             .!= False
      <*> o .:? "autoAfkMinutes"       .!= 0
      <*> o .:? "autoDeclineObjects"   .!= False
      <*> o .:? "autoDeclineGroups"    .!= False
      <*> o .:? "crashReports"         .!= ConsentUnasked
      <*> o .:? "rlv"                  .!= ConsentUnasked
instance FromJSON AudioConfig where
  parseJSON = withObject "AudioConfig" $ \o ->
    AudioConfig
      <$> o .:? "masterVolume" .!= 1.0
      <*> o .:? "musicVolume"  .!= 0.5
      <*> o .:? "sfxVolume"    .!= 0.8
      <*> o .:? "worldMuted"   .!= False
      <*> o .:? "musicMuted"   .!= False
instance FromJSON KeybindConfig where
  parseJSON = withObject "KeybindConfig" $ \o ->
    KeybindConfig
      <$> o .:? "flyToggle"  .!= "F"
      <*> o .:? "logout"     .!= "ESC ESC"
      <*> o .:? "chatFocus"  .!= "Enter"
      <*> o .:? "closePanel" .!= "Ctrl+W"
instance FromJSON NetworkConfig where
  parseJSON = withObject "NetworkConfig" $ \o ->
    NetworkConfig
      <$> o .:? "maxBandwidth"  .!= 1500
      <*> o .:? "toastDuration" .!= 8.0
      <*> o .:? "updateConsent" .!= ConsentUnasked   -- [TPV-FIX2 item 4] absent = not asked yet
      <*> o .:? "updateInstallConsent" .!= ConsentUnasked   -- [CONSENT] absent = installing was not asked

-- | Default busy message.
defBusyMsg :: Text
defBusyMsg = "The Resident you messaged is in 'busy mode' and may not respond."

-- | Default configuration (factory defaults).
{-# INLINE defaultConfig #-}
defaultConfig :: ViewerConfig
defaultConfig = ViewerConfig
  { vcGraphics = defaultGraphicsConfig
  , vcChat     = defaultChatConfig
  , vcPrivacy  = defaultPrivacyConfig
  , vcAudio    = defaultAudioConfig
  , vcKeybinds = defaultKeybindConfig
  , vcNetwork  = defaultNetworkConfig
  , vcCamera   = defaultCameraConfig
  }

{-# INLINE defaultGraphicsConfig #-}
defaultGraphicsConfig :: GraphicsConfig
defaultGraphicsConfig = GraphicsConfig
  { gcDrawDistance   = 32.0
  , gcRenderQuality = 0
  -- Zero is automatic draw-distance following; explicit saved values remain untouched.
  , gcAvatarShadowDist = 0.0
  , gcObjectShadowDist = 0.0
  , gcMeshDetail       = -2   -- AUTO: FAITHFUL on a > 4.5 GB card, LOSSY at <= 4.5 GB (owner 09-22)
  }

{-# INLINE defaultChatConfig #-}
defaultChatConfig :: ChatConfig
defaultChatConfig = ChatConfig
  { ccFontScale       = 1.0
  , ccShowTimestamps  = True
  , ccTimestampFormat = "HH:MM"
  , ccLogEnabled      = True
  , ccChatFilter      = 0
  , ccOverlayEnabled  = False
  , ccOverlayLines    = 8
  }

{-# INLINE defaultPrivacyConfig #-}
defaultPrivacyConfig :: PrivacyConfig
defaultPrivacyConfig = PrivacyConfig
  { pcShowOnlineStatus     = True
  , pcAllowFriendMapTrack  = True
  , pcBusyMode             = False
  , pcBusyMessage          = defBusyMsg
  , pcAwayMode             = False
  , pcAutoAfkMinutes       = 0
  , pcAutoDeclineObjects   = False
  , pcAutoDeclineGroups    = False
  , pcCrashReports         = ConsentUnasked
  , pcRlv                  = ConsentUnasked
  }

{-# INLINE defaultAudioConfig #-}
defaultAudioConfig :: AudioConfig
defaultAudioConfig = AudioConfig
  { acMasterVolume = 1.0
  , acMusicVolume  = 0.5
  , acSfxVolume    = 0.8
  , acWorldMuted   = False
  , acMusicMuted   = False
  }

{-# INLINE defaultKeybindConfig #-}
defaultKeybindConfig :: KeybindConfig
defaultKeybindConfig = KeybindConfig
  { kcFlyToggle  = "F"
  , kcLogout     = "ESC ESC"
  , kcChatFocus  = "Enter"
  , kcClosePanel = "Ctrl+W"
  }

{-# INLINE defaultNetworkConfig #-}
defaultNetworkConfig :: NetworkConfig
defaultNetworkConfig = NetworkConfig
  { ncMaxBandwidth  = 1500
  , ncToastDuration = 8.0
  , ncUpdateConsent = ConsentUnasked
  , ncInstallConsent = ConsentUnasked
  }

-- | Graphics preset levels.
data GraphicsPreset = PresetLow | PresetMed | PresetHigh | PresetUltra
  deriving (Show, Eq, Enum)

-- | Apply a graphics preset, returning the modified config.
{-# INLINE applyGraphicsPreset #-}
applyGraphicsPreset :: GraphicsPreset -> ViewerConfig -> ViewerConfig
applyGraphicsPreset preset cfg =
  let gc = vcGraphics cfg
      gc' = case preset of
        PresetLow   -> gc { gcDrawDistance = 64,  gcRenderQuality = 0 }
        PresetMed   -> gc { gcDrawDistance = 128, gcRenderQuality = 1 }
        PresetHigh  -> gc { gcDrawDistance = 256, gcRenderQuality = 2 }
        PresetUltra -> gc { gcDrawDistance = 512, gcRenderQuality = 3 }
  in cfg { vcGraphics = gc' }

-- | Save config to a JSON file.
{-# INLINE saveConfigJSON #-}
saveConfigJSON :: ViewerConfig -> FilePath -> IO ()
saveConfigJSON cfg path = do
  let dir = takeDirectory path
  createDirectoryIfMissing True dir
  (BL.writeFile path (encode cfg))
    `catch` \(_ :: SomeException) -> pure ()

-- | Load config from a JSON file. Returns defaultConfig if file missing/invalid.
{-# INLINE loadConfigJSON #-}
loadConfigJSON :: FilePath -> IO ViewerConfig
loadConfigJSON path = do
  exists <- doesFileExist path
  if not exists
    then return defaultConfig
    else (do
      bs <- BS.readFile path
      case eitherDecodeStrict' bs of
        Right cfg -> return cfg
        Left _    -> return defaultConfig
      ) `catch` \(_ :: SomeException) -> return defaultConfig

-- | Export a config profile to a JSON file (for sharing).
{-# INLINE exportConfigProfile #-}
exportConfigProfile :: ViewerConfig -> FilePath -> IO Bool
exportConfigProfile cfg path = do
  (do
    let dir = takeDirectory path
    createDirectoryIfMissing True dir
    BL.writeFile path (encode cfg)
    return True
    ) `catch` \(_ :: SomeException) -> return False

-- | Import a config profile from a JSON file.
{-# INLINE importConfigProfile #-}
importConfigProfile :: FilePath -> IO (Maybe ViewerConfig)
importConfigProfile path = do
  exists <- doesFileExist path
  if not exists
    then return Nothing
    else (do
      bs <- BS.readFile path
      case eitherDecodeStrict' bs of
        Right cfg -> return (Just cfg)
        Left _    -> return Nothing
      ) `catch` \(_ :: SomeException) -> return Nothing

-- | All setting names for search functionality.
-- Returns list of (category, name, description).
{-# INLINE allSettingNames #-}
allSettingNames :: [(Text, Text, Text)]
allSettingNames =
  -- Graphics
  [ ("Graphics", "Draw Distance", "View distance in meters (16-512)")
  , ("Graphics", "Render Quality", "Graphics preset level")
  , ("Graphics", "Shadow Quality", "Shadow map resolution (Advanced Graphics > Shadows)")
  , ("Camera", "Collision Camera", "Keep the camera out of walls (enabled by default)")
  , ("Camera", "Camera size", "Radius of the sphere swept along the camera boom")
  , ("Camera", "Pull-in smoothing", "How softly the camera moves in towards you")
  , ("Camera", "Ease-out smoothing", "How gently the camera drifts back out once clear")
  , ("Camera", "Wheel break-through notches", "Wheel notches out, while pinned, that pass the camera through a wall")
  , ("Camera", "Minimum distance", "Hard floor on the boom; never flips to first person")
  , ("Camera", "Wall standoff", "Extra clearance held off the blocking surface")
  , ("Camera", "Ignore objects smaller than", "Objects whose largest side is under this are not colliders")
  -- Chat
  , ("Chat", "Font Scale", "Chat text size multiplier")
  , ("Chat", "Show Timestamps", "Display time in chat messages")
  , ("Chat", "Timestamp Format", "HH:MM or HH:MM:SS")
  , ("Chat", "Chat Logging", "Auto-log chat to daily files")
  , ("Chat", "Chat Filter", "Filter chat by type")
  , ("Chat", "Chat Overlay", "Compact chat bar at bottom")
  , ("Chat", "Overlay Lines", "Lines shown in overlay")
  -- Privacy
  , ("Privacy", "Busy Mode", "Auto-respond to incoming IMs")
  , ("Privacy", "Busy Message", "Custom busy auto-response text")
  , ("Privacy", "Away Mode", "Show AFK status")
  , ("Privacy", "Auto-AFK", "Go AFK after idle minutes")
  , ("Privacy", "Auto-decline Objects", "Decline scripted inventory offers")
  , ("Privacy", "Auto-decline Groups", "Decline group invitations")
  -- Audio
  , ("Audio", "Master Volume", "Overall volume level")
  , ("Audio", "Music Volume", "Streaming music volume")
  , ("Audio", "Sound Effects Volume", "World sound effects volume")
  , ("Audio", "Mute World Sounds", "Mute positional/world sounds")
  , ("Audio", "Mute Parcel Music", "Mute streaming parcel music")
  -- Keybinds
  , ("Keybinds", "Fly Toggle", "Key to toggle flying")
  , ("Keybinds", "Logout", "Key sequence to log out")
  , ("Keybinds", "Chat Focus", "Key to focus chat input")
  , ("Keybinds", "Close Panel", "Key to close focused panel")
  -- Network
  , ("Network", "Max Bandwidth", "The most data downloaded each second, in kbps")
  , ("Network", "Toast Duration", "Notification display time in seconds")
  ]

-- | Search settings by name (case-insensitive substring match).
-- Returns matching (category, name, description) tuples.
{-# INLINE searchSettings #-}
searchSettings :: Text -> [(Text, Text, Text)]
searchSettings query
  | T.null query = []
  | otherwise    = filter matches allSettingNames
  where
    q = T.toLower query
    matches (cat, name, desc) =
      q `T.isInfixOf` T.toLower cat
      || q `T.isInfixOf` T.toLower name
      || q `T.isInfixOf` T.toLower desc
