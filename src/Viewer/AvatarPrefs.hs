{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | AVATAR PREFERENCES. The owner's 2026-09-13 spec: Preferences > Graphics had grown
-- cluttered, so the avatar-facing options move out of it into their own non-dockable
-- "Avatars" panel, opened by an "Avatars" button in the Graphics tab — exactly the shape
-- of the "Camera" button/panel added the same day ("Viewer.CameraDefaults").
--
-- The panel hosts:
--
--   * the pre-existing Full-Detail Avatars slider (id 6002) and the Show-avatar-name-tags
--     checkbox (id 19068), MOVED here verbatim — same ids, same handlers, same state. They
--     are window-scoped in ImGui and route by id, so they work identically in the new home.
--   * three NEW name-tag preferences owned by this module: text size (5 steps), draw
--     distance, and occlusion.
--
-- Everything here is DEFAULT-ON per CLAUDE.md: occlusion on, size step 3, distance 16 m.
-- There is no env flag anywhere in this feature.
--
-- Like "Viewer.CameraDefaults", this module owns only the pure data, its clamp, its JSON
-- persistence, the declarative widget list and the pure event fold. The name-tag BUILD
-- (projection, distance reject, Hi-Z occlusion query) lives at the call site in
-- app/OpenGirl.hs; the panel wiring lives in "Viewer.GUI.Panels".
module Viewer.AvatarPrefs
  ( AvatarPrefs(..)
  , defaultAvatarPrefs
  , clampAvatarPrefs
  , avatarPrefsFile
  , loadAvatarPrefs
  , saveAvatarPrefs
  , nameTagFontScale
  , avatarsOpenButton
  , avatarsPanelBody
  , handleAvatarPrefEvent
    -- widget ids (exported so the id block is documented in one place)
  , widPanel, widSize1, widSize5, widOcclude, widDistance
  ) where

import Control.Exception (catch, SomeException)
import Data.Aeson
  ( ToJSON(..), FromJSON(..), encode, eitherDecodeStrict'
  , object, (.=), withObject, (.:?), (.!=)
  )
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import System.Directory (doesFileExist)
import Viewer.SmallFileWriter (MkDir(..), swReplaceBytes)
import Viewer.UITypes

-- | Persisted avatar preferences owned by this module.
--
-- @apTagSize@     : name-tag text size STEP, 1..5. 3 is the default; 4 reproduces the
--                   exact pixel size OpenGirl drew before this preference existed.
-- @apTagOcclude@  : hide a tag when scene geometry covers its anchor. Default True.
-- @apTagDistance@ : metres. Tags farther than this from the camera are not drawn.
--                   Default 16. 0 = draw none (same visible result as unticking the
--                   Show-avatar-name-tags checkbox).
--
-- The D3 body-under-clothing margin (@apClothMargin@, slider 6138, JSON key
-- "clothMargin") was REMOVED with the avatar clothing occlusion cull (lane-CULL Step A,
-- 2026-12-11). An old avatar_prefs.json that still has "clothMargin" loads fine: every
-- key below is optional (@.:?@) and @withObject@ ignores keys it does not ask for.
data AvatarPrefs = AvatarPrefs
  { apTagSize     :: !Int
  , apTagOcclude  :: !Bool
  , apTagDistance :: !Float
  } deriving (Eq, Show)

-- Widget ids. A fresh 6130-6137 block, verified clear of the graphics sliders
-- (6001 draw distance, 6002 avatar budget), the camera-wall sub-panel (6100-6110)
-- and the camera-defaults block (6120-6125).
--
-- 6131..6135 are the five size STEPS in order, so the fold can index them by
-- subtraction rather than five near-identical equations.
widPanel, widSize1, widSize5, widOcclude, widDistance :: Word32
widPanel    = 6130   -- the "Avatars" button in Preferences > Graphics
widSize1    = 6131   -- name-tag size step 1  (6132/6133/6134 = steps 2/3/4)
widSize5    = 6135   -- name-tag size step 5
widOcclude  = 6136   -- "Hide tags behind walls"
widDistance = 6137   -- tag draw distance (m)
-- 6138 was the D3 body-under-clothing margin slider (removed 2026-12-11); not reused.

-- | Distance-slider range. The 128 m ceiling matches the owner's spec; the viewer's own
-- draw distance still bounds what exists to label.
distLo, distHi :: Float
distLo = 0; distHi = 128

{-# INLINE defaultAvatarPrefs #-}
-- | Default-ON, per CLAUDE.md: tags occluded by geometry, size step 3, 16 m.
defaultAvatarPrefs :: AvatarPrefs
defaultAvatarPrefs = AvatarPrefs
  { apTagSize = 3, apTagOcclude = True, apTagDistance = 16 }

{-# INLINE clampAvatarPrefs #-}
-- | Clamp every field to its legal range, mapping NaN/Inf back to the default. Every
-- mutation and every load funnels through this, so a corrupt file can never reach the
-- tag builder.
clampAvatarPrefs :: AvatarPrefs -> AvatarPrefs
clampAvatarPrefs p = p
  { apTagSize     = max 1 (min 5 (apTagSize p))
  , apTagDistance = let d = apTagDistance p
                    in if isNaN d || isInfinite d
                         then apTagDistance defaultAvatarPrefs
                         else max distLo (min distHi d)
  }

{-# INLINE nameTagFontScale #-}
-- | Size step (1..5) -> the font-size MULTIPLIER carried in @DrawTextAt@'s third field
-- and applied by the engine to @ImGui::GetFontSize()@.
--
-- ⚠ STEP 4 IS 1.5 AND THAT IS LOAD-BEARING: 1.5 is the constant the engine hardcoded
-- before this preference existed (renderer_c_api.cpp UI_DRAW_TEXT_AT), so step 4 is
-- BIT-IDENTICAL to the size shipped up to 2026-09-13. The owner's relative ladder
-- (0.6 / 0.8 / 1.0 / 1.25 / 1.6, with 1.25 = "today") is anchored on a base of
-- 1.5 / 1.25 = 1.2, which is what step 3 — the new default — evaluates to.
nameTagFontScale :: Int -> Float
nameTagFontScale s = case max 1 (min 5 s) of
  1 -> 0.72   -- 0.60 x base
  2 -> 0.96   -- 0.80 x base
  3 -> 1.20   -- 1.00 x base  (DEFAULT)
  4 -> 1.50   -- 1.25 x base  (exactly the pre-2026-09-13 size)
  _ -> 1.92   -- 1.60 x base

instance ToJSON AvatarPrefs where
  toJSON p = object
    [ "tagSize"     .= apTagSize p
    , "tagOcclude"  .= apTagOcclude p
    , "tagDistance" .= apTagDistance p
    ]

instance FromJSON AvatarPrefs where
  parseJSON = withObject "AvatarPrefs" $ \o -> fmap clampAvatarPrefs $
    AvatarPrefs
      <$> o .:? "tagSize"     .!= apTagSize defaultAvatarPrefs
      <*> o .:? "tagOcclude"  .!= apTagOcclude defaultAvatarPrefs
      <*> o .:? "tagDistance" .!= apTagDistance defaultAvatarPrefs

-- | Persistence file (viewer working directory, like ui_scale.txt / camera_default.json).
avatarPrefsFile :: FilePath
avatarPrefsFile = "avatar_prefs.json"

{-# INLINE loadAvatarPrefs #-}
-- | Load the persisted prefs; returns the built-in default when the file is missing,
-- unreadable or invalid. Never throws.
loadAvatarPrefs :: IO AvatarPrefs
loadAvatarPrefs =
  (do ex <- doesFileExist avatarPrefsFile
      if not ex
        then pure defaultAvatarPrefs
        else do
          bs <- BS.readFile avatarPrefsFile
          case eitherDecodeStrict' bs of
            Right p -> pure (clampAvatarPrefs p)
            Left _  -> pure defaultAvatarPrefs)
    `catch` \(_ :: SomeException) -> pure defaultAvatarPrefs

{-# INLINE saveAvatarPrefs #-}
-- | Write the prefs to disk. Never throws (a failed write just isn't persisted).
-- [SMALLFILE-WRITER] 2026-11-06 (ALPHA MUST R4): called on hs-render once per effective slider step (Panels.hs), so
-- it only builds the bytes and queues the replace; the writer thread writes them (same bytes) and a newer step
-- supersedes a queued older one. The file's only reader is the startup load.
saveAvatarPrefs :: AvatarPrefs -> IO ()
saveAvatarPrefs p =
  swReplaceBytes avatarPrefsFile NoMkDir (encode (clampAvatarPrefs p))
    `catch` \(_ :: SomeException) -> pure ()

{-# INLINE avatarsOpenButton #-}
-- | The Graphics-tab entry point: one "Avatars" button, sibling of the "Camera" button.
-- The click toggles the "Avatars" panel; Esc closes it (WndProc).
avatarsOpenButton :: [UICmd]
avatarsOpenButton =
  [ Button widPanel "Avatars"
  , Tooltip "Open the Avatars panel: full-detail budget and name-tag size, distance and occlusion. Esc closes it."
  ]

{-# INLINE avatarsPanelBody #-}
-- | Body of the "Avatars" panel. The window begin/end is emitted by the caller
-- (Panels.renderAvatarsPanel).
--
-- @avBudgetUI@ / @avCheapN@ / @showTags@ are read from their existing owners by the
-- caller and passed in, because slider 6002 and checkbox 19068 keep their own state —
-- they were MOVED here from the Graphics tab, not reimplemented.
avatarsPanelBody :: Int -> Int -> Bool -> Bool -> AvatarPrefs -> [UICmd]
avatarsPanelBody avBudgetUI avCheapN showTags faceCam p =
  [ UIText "Avatar detail"
  , SliderFloat 6002 "Full-Detail Avatars" (fromIntegral avBudgetUI) 0 100
  , ColorText (case () of
                 _ | avBudgetUI >= 100 ->
                       "  100 = UNLIMITED: every avatar full pipeline (can stall loading at big crowds)"
                   | avBudgetUI == 0 ->
                       "  0 = ALL avatars cheap (medium LOD where safe, slow pose); currently cheap: "
                         <> T.pack (show avCheapN)
                   | otherwise ->
                       "  nearest " <> T.pack (show avBudgetUI)
                         <> " full pipeline; currently cheap: " <> T.pack (show avCheapN))
              0.5 0.5 0.5
  , Separator
  , UIText "Name tags"
  , Checkbox 19068 "Show avatar name tags" showTags
  , ColorText "  Floating name above each avatar in the world" 0.5 0.5 0.5
  , UIText "Text size"
  ] ++ sizeButtons ++
  [ ColorText ("  " <> sizeHint) 0.5 0.5 0.5
  , SliderFloat widDistance "Tag distance (m)" (apTagDistance p) distLo distHi
  , ColorText (if apTagDistance p <= 0
                 then "  0 = no tags at all (same as unticking the box above)"
                 else "  Tags farther than this from the camera are not drawn. Default 16 m.")
              0.5 0.5 0.5
  , Checkbox widOcclude "Hide tags behind walls" (apTagOcclude p)
  , ColorText "  Skip a tag when a wall, a prim or another avatar covers where it would sit" 0.5 0.5 0.5
  , Separator
  , UIText "Facing"
  , Checkbox 19069 "Face the camera direction while standing" faceCam
  , ColorText "  Off (default): standing still, your avatar keeps facing the way it last walked or turned" 0.5 0.5 0.5
  , ColorText "  On: your avatar turns to face wherever the camera looks - for you and for everyone else" 0.5 0.5 0.5
  ]
  where
    sizeButtons =
      concat [ (if i > 1 then [SameLine] else [])
               ++ [ if apTagSize p == i
                      then ColorButton (widSize1 + fromIntegral (i - 1)) (lbl i) 0.90 0.70 0.30
                      else Button      (widSize1 + fromIntegral (i - 1)) (lbl i) ]
             | i <- [1 .. 5 :: Int] ]
    lbl :: Int -> Text
    lbl i = T.pack (show i)
    sizeHint :: Text
    sizeHint = case apTagSize p of
      1 -> "Smallest"
      2 -> "Small"
      3 -> "Default"
      4 -> "Large (the size OpenGirl used before this setting)"
      _ -> "Largest"

{-# INLINE handleAvatarPrefEvent #-}
-- | Pure fold of one UI event into the prefs (mirrors handleCameraDefaultEvent).
-- Everything is re-clamped so a widget can never push a value out of range. 6130 is the
-- open button and is routed to the panel toggle in Panels.hs, not folded here; 6002 and
-- 19068 keep their own pre-existing handlers and are likewise not folded here.
handleAvatarPrefEvent :: UIEvent -> AvatarPrefs -> AvatarPrefs
handleAvatarPrefEvent e p = clampAvatarPrefs $ case e of
  ButtonClicked   w | w >= widSize1 && w <= widSize5 ->
                        p { apTagSize = fromIntegral (w - widSize1) + 1 }
  CheckboxToggled w _ | w == widOcclude -> p { apTagOcclude = not (apTagOcclude p) }
  SliderChanged   w x | w == widDistance    -> p { apTagDistance = x }
  _ -> p
