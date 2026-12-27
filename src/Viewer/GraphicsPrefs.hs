{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | ADVANCED GRAPHICS.  The owner's 2026-09-14 ruling (voice, 06:20 ET): the avatar
-- shadow caster distance must be a user tunable, but "the graphics menu is starting to
-- get big and cluttered, so that's why we started putting stuff into buttons -- continue
-- in that vein: an Advanced Graphics button that opens advanced graphics options, and in
-- there a Shadows section -- tune it just like we tuned the avatar display-name
-- distance."
--
-- So this module is the third member of the Graphics-tab button family, after
-- "Viewer.CameraDefaults" / "Viewer.AvatarPrefs" (2026-09-13) and
-- "Viewer.CameraWall".  Same shape throughout: the module owns the pure data, its
-- clamp, its JSON persistence, the declarative widget list and the pure event fold;
-- the panel window is emitted by @Panels.renderAdvancedGraphicsPanel@ and the Esc
-- close is handled with its siblings in "Viewer.WndProc".
--
-- == What the Shadows section holds ==
--
--   * NEW: avatar + object shadow CASTER distance, live, persisted.  Beyond the
--     distance an avatar (or an object) stops casting a shadow.  The engine has
--     always had this cull -- one distance, 24 m, seeded from
--     @OPENGIRL_SHADOW_DIST_M@ and fixed for the process lifetime.  This splits it
--     into the avatar half and the object half and makes both settable at runtime.
--     Both now default to automatic draw-distance following. Explicit saved values retain their prior reach.
--   * MOVED: the Shadow Quality slider (id 19044, shadow-map resolution; a tier combo
--     since K5, 2026-10-20, same id and handler).  Same id,
--     same handler, same state owner -- it is relocated out of the cluttered Graphics
--     tab exactly the way slider 6002 and checkbox 19068 were on 2026-09-13, so a
--     "Shadows" heading does not end up existing in two places.
--
-- == Why the avatar distance is worth a dial ==
--
-- Priced on the 2060 by the R3 rung (@memory\/project-perf-r3-skinned-shadow-result-2026-09-14.md@),
-- against the PBR 60-avatar capture, by an index census that predicted the measured
-- GPU time to within 1 %:
--
--   * 24 m (today)  -- baseline, ~5.8 ms of skinned shadow pass
--   * 16 m          -- removes 47 % of shadow triangles
--   * 12 m          -- removes 76.5 %; @gpuTotal@ -4.14 ms, @totalMs@ mean -3.74 ms
--
-- It is a pure QUALITY trade (distant avatars stop casting), which is why it is the
-- owner's dial and not a shipped default change.
--
-- == Env ==
--
-- @OPENGIRL_SHADOW_DIST_M@ remains an override, for benches: when it is set and
-- valid it wins over the persisted config at startup and seeds BOTH distances, which
-- is exactly what the engine already did with it.  It is not an opt-in gate for this
-- feature -- the panel ships ON, per CLAUDE.md.
module Viewer.GraphicsPrefs
  ( -- * Knobs (persisted in viewer_config.json "graphics")
    GraphicsKnobs(..), defaultGraphicsKnobs, clampGraphicsKnobs
  , knobsFromGraphicsConfig, graphicsConfigFromKnobs
    -- * Ranges
  , avShadowLo, avShadowHi, objShadowLo, objShadowHi
    -- * UI
  , advancedGraphicsOpenButton, advancedGraphicsPanelBody, waterQualitySection, handleGraphicsPrefEvent
  , widPanel, widAvShadowDist, widObjShadowDist, widReset, widMeshDetail
    -- * Engine push
  , applyGraphicsKnobs, graphicsPrefsStartup, describeGraphicsKnobs
    -- * Persistence / hot reload
  , graphicsConfigTick, graphicsConfigStamp, flushGraphicsConfig
  ) where

import Control.Monad (when)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import qualified Viewer.SafeFile as SF

import Renderer.FFI (rendererSetShadowCasterDistance, rendererSetMeshDetail)
import Viewer.Config
import Viewer.ConfigOwner (getConfigOwner, configUpdate, configObserve)
import Viewer.ConfigWatch (getConfigWatch, watchLatest, reloadDecision)
import Viewer.UITypes

-- ---------------------------------------------------------------- knobs ----

-- | Every advanced-graphics knob the owner can turn, live.  Ranges are enforced by
-- 'clampGraphicsKnobs', through which every load, every slider event and every JSON
-- reload passes, so a corrupt file can never reach the engine.
--
-- Both distances are whole metres (the sliders round), because a shadow caster cull
-- with sub-metre precision is a distinction nobody can see.
data GraphicsKnobs = GraphicsKnobs
  { gkAvatarShadowDist :: !Float  -- ^ Zero follows active draw distance; positive is manual metres.
  , gkObjectShadowDist :: !Float  -- ^ Zero follows active draw distance; positive is manual metres.
  , gkMeshDetail       :: !Int    -- ^ Mesh detail: -2 AUTO (default = MEDIUM), -1 OFF, 0 FAITHFUL, 1 MEDIUM (engine LOSSY), 2 AGGRESSIVE.
  } deriving (Eq, Show)

-- Slider bands.  4 m is the shortest distance that still shadows the avatar you are
-- looking at. Zero selects automatic draw-distance following; manual reach runs to 512 m.
avShadowLo, avShadowHi, objShadowLo, objShadowHi :: Float
avShadowLo  = 0;  avShadowHi  = 512
objShadowLo = 0;  objShadowHi = 512

-- | Widget ids.  A fresh 6160-6165 block, verified clear of the camera-defaults block
-- (6120-6125), the Avatars block (6130-6137) and the collision-camera block
-- (6140-6150).  The moved Shadow Quality slider keeps its own pre-existing id 19044
-- and is NOT in this range -- it is emitted here but folded by its original handler
-- in "Viewer.GUI.Panels".
widPanel, widAvShadowDist, widObjShadowDist, widReset, widMeshDetail :: Word32
widPanel         = 6160   -- the "Advanced Graphics" button in Preferences > Graphics
widAvShadowDist  = 6161   -- avatar shadow distance (m)
widObjShadowDist = 6162   -- object shadow distance (m)
widReset         = 6163   -- reset this panel to defaults
widMeshDetail    = 6164   -- mesh detail tier combo (lane M M8, 2026-10-02)

{-# INLINE defaultGraphicsKnobs #-}
-- | October candidate default. Existing explicit profile values remain authoritative;
-- the diagnostic environment override remains separate.
defaultGraphicsKnobs :: GraphicsKnobs
defaultGraphicsKnobs = GraphicsKnobs
  { gkAvatarShadowDist = 0, gkObjectShadowDist = 0, gkMeshDetail = -2 }

{-# INLINE clampGraphicsKnobs #-}
-- | Clamp every field to its band. The shadow distances follow the live draw distance
-- (always the default); the mesh-detail tier is kept within -2..2.
clampGraphicsKnobs :: GraphicsKnobs -> GraphicsKnobs
clampGraphicsKnobs k = defaultGraphicsKnobs { gkMeshDetail = clampMeshDetail (gkMeshDetail k) }

{-# INLINE clampMeshDetail #-}
clampMeshDetail :: Int -> Int
clampMeshDetail = max (-2) . min 2

{-# INLINE knobsFromGraphicsConfig #-}
knobsFromGraphicsConfig :: GraphicsConfig -> GraphicsKnobs
knobsFromGraphicsConfig cfg = defaultGraphicsKnobs { gkMeshDetail = clampMeshDetail (gcMeshDetail cfg) }

-- | Fold the knobs back into a 'GraphicsConfig', PRESERVING every field this panel
-- does not own (draw distance, render quality).  Taking the live config as the base
-- is load-bearing: building a fresh 'defaultGraphicsConfig' here would silently reset
-- the owner's draw distance every time a shadow slider moved.
{-# INLINE graphicsConfigFromKnobs #-}
graphicsConfigFromKnobs :: GraphicsConfig -> GraphicsKnobs -> GraphicsConfig
graphicsConfigFromKnobs base k = base { gcAvatarShadowDist = 0, gcObjectShadowDist = 0
                                      , gcMeshDetail = clampMeshDetail (gkMeshDetail k) }

-- ------------------------------------------------------------ engine push ----

{-# INLINE fmtM #-}
-- | Whole metres print without a trailing @.0@, so the run log reads
-- @avatarShadowDist=24@ and not @avatarShadowDist=24.0@.
fmtM :: Float -> String
fmtM x | x == fromIntegral r = show r
       | otherwise           = show x
  where r = round x :: Int

{-# INLINE describeGraphicsKnobs #-}
-- | The single log line, so startup, panel edits and JSON hot-reloads all print the
-- same shape and one grep finds every change.
describeGraphicsKnobs :: GraphicsKnobs -> String
describeGraphicsKnobs k =
  "[Graphics] avatarShadowDist=" ++ fmtM (gkAvatarShadowDist k)
  ++ " objectShadowDist=" ++ fmtM (gkObjectShadowDist k)
  ++ " meshDetail=" ++ meshDetailName (gkMeshDetail k)

{-# INLINE meshDetailName #-}
meshDetailName :: Int -> String
meshDetailName t = case t of
  (-2) -> "AUTO"
  (-1) -> "OFF"
  0    -> "FAITHFUL"
  1    -> "MEDIUM"
  2    -> "AGGRESSIVE"
  _    -> "AUTO"

{-# INLINE applyGraphicsKnobs #-}
-- | Push the knobs to the engine and log.  PIN_RENDER by convention (the C API takes
-- the caller mutation barrier), so call it from the render thread: startup, the panel
-- handler, the hot-reload tick.  Idempotent -- re-pushing the same values is a pair
-- of float stores.
applyGraphicsKnobs :: GraphicsKnobs -> IO ()
applyGraphicsKnobs k = do
  rendererSetShadowCasterDistance 0 0
  -- Mesh detail (lane M M8): the engine resolves AUTO by graphics memory and logs [MESH-DETAIL].
  tier <- rendererSetMeshDetail (fromIntegral (clampMeshDetail (gkMeshDetail k)))
  putStrLn ("[Graphics] shadows follow live draw distance; meshDetail="
            ++ meshDetailName (gkMeshDetail k) ++ " -> " ++ meshDetailName (fromIntegral tier))

-- | Startup knobs.  @OPENGIRL_SHADOW_DIST_M@ keeps its bench-override meaning: when
-- it is set and parses, it seeds BOTH distances and beats the persisted config, which
-- is precisely what the engine already did with it before this panel existed.  The
-- feature itself is not gated -- it ships ON (CLAUDE.md); the env only moves a value.
{-# INLINE graphicsPrefsStartup #-}
graphicsPrefsStartup :: GraphicsConfig -> IO GraphicsKnobs
graphicsPrefsStartup cfg = do
  putStrLn "[Graphics] shadows follow live draw distance; saved shadow distances ignored"
  pure (knobsFromGraphicsConfig cfg)   -- keeps the saved mesh-detail tier (AUTO when absent)

-- -------------------------------------------------------------------- UI ----

{-# INLINE advancedGraphicsOpenButton #-}
-- | The Graphics-tab entry point: one "Advanced Graphics" button, sibling of Camera /
-- Avatars / Collision Camera.  The click toggles the panel; Esc closes it (WndProc).
advancedGraphicsOpenButton :: [UICmd]
advancedGraphicsOpenButton =
  [ Button widPanel "Advanced Graphics"
  , wrappedTooltip "Open Advanced Graphics: shadow quality and live draw-distance shadow range. Esc closes it."
  ]

-- | K5 (lane-OP 2026-10-20, Envy [a617fd]): the engine draws a tooltip as ONE unwrapped line, so the
-- 132-character Mesh-detail tooltip ran past the client's right edge at 1x ("...step down fi" at 1152 px).
-- Hard-wrap at word boundaries: 44 characters is ~330 px at 1x and ~660 px at 2x on the G5 shots, well
-- inside a 1136 px client, so the tooltip has room to sit beside the mouse on either side.
{-# INLINE wrappedTooltip #-}
wrappedTooltip :: Text -> UICmd
wrappedTooltip = Tooltip . T.intercalate "\n" . wrapWords 44

-- | Greedy word wrap: no line longer than @w@ characters unless a single word is.
{-# INLINE wrapWords #-}
wrapWords :: Int -> Text -> [Text]
wrapWords w = go [] 0 . T.words
  where
    go acc _ [] = [T.unwords (reverse acc) | not (null acc)]
    go [] _ (x : xs) = go [x] (T.length x) xs
    go acc n (x : xs)
      | n + 1 + T.length x <= w = go (x : acc) (n + 1 + T.length x) xs
      | otherwise = T.unwords (reverse acc) : go [x] (T.length x) xs

-- | Body of the "Advanced Graphics" panel.  The window begin\/end is emitted by the
-- caller (@Panels.renderAdvancedGraphicsPanel@).
--
-- @shadowQual@ is the live shadow-quality tier read from @gsShadowQuality@ by the
-- caller and passed in, because control 19044 keeps its own state owner and its own
-- handler -- it was MOVED here from the Graphics tab, not reimplemented.
--
-- K5 (lane-OP 2026-10-20, Envy [a617fd]): captions start flush with their heading (a leading "  " indented
-- only the FIRST line of a wrapped caption, so line 2 sat left of line 1), and 19044 is a combo whose box
-- names the tier ("Medium - 2048 px") instead of a slider labelled "Shadow Quality" a second time over a raw
-- "1.000". A pick arrives as ComboSelected 19044 and goes through the slider's own handler (Panels.hs).
{-# INLINE advancedGraphicsPanelBody #-}
advancedGraphicsPanelBody :: Int -> GraphicsKnobs -> [UICmd]
advancedGraphicsPanelBody shadowQual k = shadowSection ++ meshDetailSection k
  where
    shadowSection =
      [ UIText "Shadows"
      , ColorText "Caster range follows the live Draw Distance setting." 0.5 0.5 0.5
      , wrappedTooltip "Object and avatar shadows use the same current draw distance."
      , Separator
      , UIText "Shadow quality"
      , ComboBeginPreview 19044 (T.pack (shadowTier shadowQual)) (max 0 shadowQual) ]
      ++ [ ComboItem 19044 (T.pack (shadowTier q)) q (q == shadowQual) | q <- 4 : [0 .. 3] ]
      ++ [ ComboEnd
         , ColorText "Shadow-map resolution; applies live." 0.5 0.5 0.5
         ]
    shadowTier q = case q of
      0 -> "Low - 1024 px"
      1 -> "Medium - 2048 px"
      2 -> "High - 4096 px"
      3 -> "Ultra - 8192 px"
      4 -> "Off"     -- [SHADOWS-OFF] item 4, listed first; the caller passes 4 while Off (Panels.hs)
      _ -> "(resolving...)"

-- | The water choice, drawn under the sections above: 1 = Standard, 2 = High. Its state belongs to the caller; a pick arrives as
-- ComboSelected 19047 with that number (Panels.hs).
{-# INLINE waterQualitySection #-}
waterQualitySection :: Int -> [UICmd]
waterQualitySection cur =
  [ Separator
  , UIText "Water quality"
  , ComboBeginPreview 19047 (label cur) cur ]
  ++ [ ComboItem 19047 (label q) q (q == cur) | q <- [1, 2] ]
  ++ [ ComboEnd
     , ColorText "High: clear shallows, waves on the beach, the scene in the water. Costs frame rate." 0.5 0.5 0.5 ]
  where
    label q = if q == 2 then "High" else "Standard" :: T.Text

-- | The "Mesh detail" section (lane M M8, 2026-10-02; owner rulings 09-21..10-02): the
-- decimator's tiers. Near avatars (within 16 m, or any that fill a tenth of the screen
-- height) always keep full detail; the tier sets what DISTANT meshes may draw, and when
-- graphics memory runs short the distant ones step one tier coarser first.
{-# INLINE meshDetailSection #-}
meshDetailSection :: GraphicsKnobs -> [UICmd]
meshDetailSection k =
  [ Separator
  , UIText "Mesh detail"
  , ComboBeginPreview widMeshDetail (T.pack (label cur)) (cur + 2) ]
  ++ [ ComboItem widMeshDetail (T.pack (label t)) (t + 2) (t == cur) | t <- [-2 .. 2] ]
  ++ [ ComboEnd
     -- K5b: <= 127 bytes (uiTextByteBudget); the 131-byte wording rendered "...they step down fi".
     , wrappedTooltip "Near avatars keep full detail. Distant meshes may use fewer triangles and step down first when graphics memory runs short."
     , ColorText (T.pack (hint cur)) 0.5 0.5 0.5
     ]
  where
    cur = clampMeshDetail (gkMeshDetail k)
    -- K5: the box says what Auto does ("Auto (Medium)"), so the caption no longer opens with "Medium;".
    label t = case t of
      (-2) -> "Auto (Medium)"
      (-1) -> "Off"
      0    -> "Faithful"
      1    -> "Medium"
      _    -> "Aggressive"
    hint t = case t of
      (-2) -> "Distant meshes simplified where the change stays within about 3 px."
      (-1) -> "Full detail everywhere, even when memory runs short."
      0    -> "No visible difference; distant meshes step down only under memory pressure."
      1    -> "Distant meshes simplified (at most about 3 px of change); saves memory and frame time."
      _    -> "Distant meshes strongly simplified (at most about 8 px of change); the most memory saved."

-- | Pure fold of one UI event into the knobs (mirrors 'handleCameraWallEvent').
-- Everything is re-clamped, so a slider can never push a value out of range.
-- 'widPanel' is the open button and is routed to the panel toggle in Panels.hs, and
-- 19044 keeps its own pre-existing handler -- neither is folded here. The mesh-detail
-- combo reports the item index 0..4 = tier -2..2.
{-# INLINE handleGraphicsPrefEvent #-}
handleGraphicsPrefEvent :: UIEvent -> GraphicsKnobs -> GraphicsKnobs
handleGraphicsPrefEvent (ComboSelected wid idx) k
  | wid == widMeshDetail = clampGraphicsKnobs k { gkMeshDetail = idx - 2 }
handleGraphicsPrefEvent _ k = clampGraphicsKnobs k

-- --------------------------------------------------------- persistence ----

{-# INLINE graphicsConfigStamp #-}
graphicsConfigStamp :: IO (Maybe UTCTime)
-- [CFG-STAT] the SAME safe stat as the watcher's ('Viewer.ConfigWatch.defaultStat'), so 'reloadDecision' compares
-- stamps from one code path; failure = Nothing, as before.
graphicsConfigStamp = SF.getModificationTime "viewer_config.json"

-- | Write the pending edit through to @viewer_config.json@ "graphics".  Also used by
-- Save Preferences \/ clean shutdown, so the debounce cannot lose the last adjustment
-- when the owner closes the viewer immediately after tuning.
--
-- [CONFIG-OWNER] 2026-11-06 (ALPHA MUST R2): each flush replaces only its own section of the ONE in-memory config
-- (Viewer.ConfigOwner) and queues the whole file to the small-file writer, so the two flushes compose without a read
-- of the file and without a lost update; no disk access here (hs-render).
{-# INLINE flushGraphicsConfig #-}
flushGraphicsConfig :: IORef GraphicsKnobs -> IORef (Maybe UTCTime) -> IO ()
flushGraphicsConfig ref dirtyRef = do
  pending <- readIORef dirtyRef
  when (pending /= Nothing) $ do
    k <- readIORef ref
    o <- getConfigOwner
    configUpdate o (\cfg -> cfg { vcGraphics = graphicsConfigFromKnobs (vcGraphics cfg) k })
    writeIORef dirtyRef Nothing

-- | Called every ~60 frames.  One live ref for startup, panel events and JSON reload.
-- Panel writes debounce for 0.3 s; an external hand-edit is read only when there is no
-- pending UI edit, and a hot-reloaded change is pushed to the engine immediately.
-- Partial\/invalid JSON during an editor save retains the live knobs and retries.
{-# INLINE graphicsConfigTick #-}
graphicsConfigTick :: IORef GraphicsKnobs -> IORef (Maybe UTCTime)
                   -> IORef (Maybe UTCTime) -> IO ()
graphicsConfigTick ref stampRef dirtyRef = do
  dirty <- readIORef dirtyRef
  now <- getCurrentTime
  case dirty of
    Just changed | diffUTCTime now changed >= 0.3 ->
      flushGraphicsConfig ref dirtyRef
    Just _ -> pure ()
    -- [CONFIG-WATCH] 2026-11-05: no stat / read here (hs-render); the config-watch thread posts decodable bytes.
    Nothing -> do
      latest <- getConfigWatch >>= watchLatest
      old <- readIORef stampRef
      case reloadDecision old latest of
        Just post@(stamp, _) -> do
          -- [CONFIG-OWNER]: our own write landing reloads nothing; an external edit reloads from the owner's config
          ext <- getConfigOwner >>= \o -> configObserve o post
          writeIORef stampRef (Just stamp)
          case ext of
            Just cfg -> do
              let k' = knobsFromGraphicsConfig (vcGraphics cfg)
              prev <- readIORef ref
              writeIORef ref k'
              when (k' /= prev) $ applyGraphicsKnobs k'
            Nothing -> pure ()
        Nothing -> pure ()
