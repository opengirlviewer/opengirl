{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | THIRD-PERSON CAMERA DEFAULTS. A small, self-contained viewer preference:
-- a "Camera" button in Preferences > Graphics opens its own centered "Camera"
-- panel (Esc closes it) holding four sliders that set the DEFAULT follow-camera
-- framing (elevation angle, boom distance, and a left/right + height offset),
-- plus a "Reset to defaults" button. Persisted to @camera_default.json@ and
-- applied at renderer-ready / login and on the F3 camera reset.
--
-- This is DISTINCT from the collision-camera / camera-wall feature: it only
-- shapes the resting framing of the ordinary 3rd-person follow camera.
--
-- THE ANGLE IS THE TRUE VIEW TILT (owner, 2026-09-28 20:26). The avatar-follow
-- orbit lifts the eye 0.25 of the boom above the orbit point and looks at the
-- focus (Viewer.Camera.orbitIdealCam), so the internal orbit pitch p is NOT what
-- the user sees: the view is tilted theta = atan ((sin p + 0.25) / cos p) below
-- level, at any distance. The panel shows and sets theta; the ONE seam that turns
-- it into the camera's pitch is 'followPitchForViewAngle'. The built-in default is
-- p = 0 (theta = atan 0.25 = 14.04 deg) at 3.2 m.
--
-- The module owns only the pure data, its clamp, its JSON persistence, the
-- declarative slider list, and the pure event fold — mirroring the shape of
-- "Viewer.CameraWall". The camera MATH (how the offset shifts the eye) lives in
-- "Viewer.Camera"; the wiring (init/reset seeding, live application) lives at
-- the call sites.
module Viewer.CameraDefaults
  ( CameraDefaults(..)
  , defaultCameraDefaults
  , defaultViewAngle
  , followUpBiasRatio
  , followPitchForViewAngle
  , viewAngleForFollowPitch
  , clampCameraDefaults
  , cameraDefaultsFile
  , loadCameraDefaults
  , saveCameraDefaults
  , cameraOpenButton
  , cameraPanelBody
  , handleCameraDefaultEvent
    -- widget ids (exported so the id block is documented in one place)
  , widPanel, widAngle, widDistance, widOffsetLR, widOffsetUp, widReset
  ) where

import Control.Applicative ((<|>))
import Control.Exception (catch, SomeException)
import Data.Aeson
  ( ToJSON(..), FromJSON(..), encode, eitherDecodeStrict'
  , object, (.=), withObject, (.:?), (.!=)
  )
import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import Data.Word (Word32)
import System.Directory (doesFileExist)
import Viewer.SmallFileWriter (MkDir(..), swReplaceBytes)
import Viewer.UITypes

-- | Persisted third-person camera default framing.
--
-- @cdAngle@   : resting VIEW TILT below level (degrees), as the user sees it; 0 =
--               level, positive looks down. The built-in default is
--               'defaultViewAngle' (atan 0.25 = 14.04), i.e. orbit pitch 0.
-- @cdDistance@: resting boom length (metres). 3.2 is the built-in default.
-- @cdOffsetLR@: sideways shift of the whole rig in the camera's horizontal-right
--               direction (metres). Negative = left, positive = right, 0 = centred.
-- @cdOffsetUp@: vertical shift of the whole rig (metres). 0 = default height.
data CameraDefaults = CameraDefaults
  { cdAngle     :: !Float
  , cdDistance  :: !Float
  , cdOffsetLR  :: !Float
  , cdOffsetUp  :: !Float
  } deriving (Eq, Show)

-- Widget ids. A fresh 6120-6125 block: clear of the existing graphics sliders
-- (6001 draw distance, 6002 avatar budget) AND of the camera-wall sub-panel's
-- 6100-6110 block, so the two camera features never collide if both are present.
widPanel, widAngle, widDistance, widOffsetLR, widOffsetUp, widReset :: Word32
widPanel    = 6120
widAngle    = 6121
widDistance = 6122
widOffsetLR = 6123
widOffsetUp = 6124
widReset    = 6125

-- Slider ranges. The view-tilt and distance bands are deliberately narrower than
-- the live mouselook/scroll clamps (-89..89 orbit pitch, 0.1..62): they bound a
-- sensible RESTING framing, while live look/zoom still span the full range on top.
-- -30..60 of view tilt is orbit pitch -42.5..52.8.
angleLo, angleHi, distLo, distHi, offLo, offHi :: Float
angleLo = -30; angleHi = 60
distLo  = 0.5; distHi  = 20
offLo   = -0.5; offHi  = 0.5

{-# INLINE finiteClamp #-}
finiteClamp :: Float -> Float -> Float -> Float -> Float
finiteClamp lo hi def x | isNaN x || isInfinite x = def
                        | otherwise = max lo (min hi x)

-- | The avatar-follow eye sits this fraction of the boom above the orbit point:
-- Viewer.Camera.orbitIdealCam's upBias = 0.75 * dist / 3 (the 0.75 m rear-view
-- height at the historical 3 m boom). The property cameraView_matchesOrbit ties
-- this number to the real eye geometry.
{-# INLINE followUpBiasRatio #-}
followUpBiasRatio :: Float
followUpBiasRatio = 0.25

-- | True view tilt below level (degrees) for an internal orbit pitch (degrees).
{-# INLINE viewAngleForFollowPitch #-}
viewAngleForFollowPitch :: Float -> Float
viewAngleForFollowPitch p =
  atan2 (sin (p * pi / 180) + followUpBiasRatio) (cos (p * pi / 180)) * 180 / pi

-- | The one seam from the panel's view tilt to the camera's orbit pitch (degrees):
-- p = theta - asin (0.25 cos theta), the inverse of 'viewAngleForFollowPitch'.
-- A result within 1e-4 deg of 0 is snapped to exactly 0, so the built-in default
-- (atan 0.25 in Float) gives a camera identical to orbit pitch 0.
{-# INLINE followPitchForViewAngle #-}
followPitchForViewAngle :: Float -> Float
followPitchForViewAngle theta =
  let p = theta - asin (followUpBiasRatio * cos (theta * pi / 180)) * 180 / pi
  in if abs p < 1.0e-4 then 0 else p

-- | atan 0.25 in degrees (14.036): the view tilt of orbit pitch 0.
{-# INLINE defaultViewAngle #-}
defaultViewAngle :: Float
defaultViewAngle = atan followUpBiasRatio * 180 / pi

-- | The built-in default follow camera (owner, Discord 2026-09-28 20:26): exactly
-- what the panel's old 0 gave -- orbit pitch 0, i.e. a 14.04 deg view tilt -- at
-- 3.2 m (was 3.0). Viewer.Camera.defaultThirdPersonPitch is that pitch, 0.
-- Offsets 0. A saved camera_default.json still wins over this.
{-# INLINE defaultCameraDefaults #-}
defaultCameraDefaults :: CameraDefaults
defaultCameraDefaults = CameraDefaults
  { cdAngle = defaultViewAngle, cdDistance = 3.2, cdOffsetLR = 0, cdOffsetUp = 0 }

-- | Clamp every field to its slider range, mapping NaN/Inf back to the default.
-- Every mutation and every load funnels through this so an out-of-range or
-- corrupt value can never reach the camera math.
{-# INLINE clampCameraDefaults #-}
clampCameraDefaults :: CameraDefaults -> CameraDefaults
clampCameraDefaults d = d
  { cdAngle    = finiteClamp angleLo angleHi (cdAngle defaultCameraDefaults) (cdAngle d)
  , cdDistance = finiteClamp distLo  distHi  (cdDistance defaultCameraDefaults) (cdDistance d)
  , cdOffsetLR = finiteClamp offLo   offHi   0 (cdOffsetLR d)
  , cdOffsetUp = finiteClamp offLo   offHi   0 (cdOffsetUp d)
  }

-- JSON: "viewAngle" is the view tilt. "angle" is the LEGACY key and holds the
-- orbit pitch, as every build before 2026-09-28 wrote and read it: a file without
-- "viewAngle" is converted on load, so a saved view never jumps, and "angle" is
-- still written so an older build reading a new file sees the same framing.
instance ToJSON CameraDefaults where
  toJSON d = object
    [ "viewAngle" .= cdAngle d
    , "angle"     .= followPitchForViewAngle (cdAngle d)
    , "distance"  .= cdDistance d
    , "offsetLR"  .= cdOffsetLR d
    , "offsetUp"  .= cdOffsetUp d
    ]

instance FromJSON CameraDefaults where
  parseJSON = withObject "CameraDefaults" $ \o -> do
    view     <- o .:? "viewAngle"
    legacy   <- o .:? "angle"
    distance <- o .:? "distance"  .!= cdDistance defaultCameraDefaults
    offLR    <- o .:? "offsetLR"  .!= 0
    offUp    <- o .:? "offsetUp"  .!= 0
    let angle = fromMaybe (cdAngle defaultCameraDefaults)
                          (view <|> fmap viewAngleForFollowPitch legacy)
    pure (clampCameraDefaults (CameraDefaults angle distance offLR offUp))

-- | Persistence file (viewer working directory, like ui_scale.txt / viewer_config.json).
cameraDefaultsFile :: FilePath
cameraDefaultsFile = "camera_default.json"

-- | Load the persisted defaults; returns the built-in default when the file is
-- missing, unreadable, or invalid. Never throws.
{-# INLINE loadCameraDefaults #-}
loadCameraDefaults :: IO CameraDefaults
loadCameraDefaults =
  (do ex <- doesFileExist cameraDefaultsFile
      if not ex
        then pure defaultCameraDefaults
        else do
          bs <- BS.readFile cameraDefaultsFile
          case eitherDecodeStrict' bs of
            Right d -> pure (clampCameraDefaults d)
            Left _  -> pure defaultCameraDefaults)
    `catch` \(_ :: SomeException) -> pure defaultCameraDefaults

-- | Write the defaults to disk. Never throws (a failed write just isn't persisted).
-- [SMALLFILE-WRITER] 2026-11-06 (ALPHA MUST R3): called on hs-render on every effective step of a camera-default
-- control (Panels.hs), so it only builds the bytes and queues the replace; the writer thread writes them (same bytes)
-- and a newer step supersedes a queued older one. The file's only reader is the startup load.
{-# INLINE saveCameraDefaults #-}
saveCameraDefaults :: CameraDefaults -> IO ()
saveCameraDefaults d =
  swReplaceBytes cameraDefaultsFile NoMkDir (encode (clampCameraDefaults d))
    `catch` \(_ :: SomeException) -> pure ()

-- | The Graphics-tab entry point: one "Camera" button (2026-09-13 owner: a
-- button that opens its own panel, not a checkbox that expands in place). The
-- click toggles the "Camera" panel; Esc closes it (WndProc).
{-# INLINE cameraOpenButton #-}
cameraOpenButton :: [UICmd]
cameraOpenButton =
  [ Separator
  , Button widPanel "Camera"
  , Tooltip "Open the Camera panel: default follow-camera angle, distance and offsets. Esc closes it."
  ]

-- | Body of the "Camera" panel: the four sliders and the reset button. The
-- window begin/end is emitted by the caller (Panels.renderCameraPanel).
{-# INLINE cameraPanelBody #-}
cameraPanelBody :: CameraDefaults -> [UICmd]
cameraPanelBody d =
  [ UIText "Third-person camera default"
  , Tooltip "Resting framing of the follow camera. Applies live and is saved for next launch."
  , Separator
  , SliderFloat widAngle "View angle (deg)" (cdAngle d) angleLo angleHi
  , Tooltip "View tilt below level; 0 = level, 14.04 = built-in default. Positive looks down."
  , SliderFloat widDistance "Distance (m)" (cdDistance d) distLo distHi
  , Tooltip "How far back the camera rests. Scroll-zoom still overrides this live."
  , SliderFloat widOffsetLR "Left / right offset (m)" (cdOffsetLR d) offLo offHi
  , Tooltip "Shift the camera sideways. Negative = left, positive = right, 0 = centred."
  , SliderFloat widOffsetUp "Height offset (m)" (cdOffsetUp d) offLo offHi
  , Tooltip "Raise or lower the camera. 0 = default height."
  , Button widReset "Reset to defaults"
  ]

-- | Pure fold of one UI event into the defaults (mirrors handleCameraWallEvent).
-- Everything is re-clamped so a slider can never push a value out of range. The
-- reset button restores the built-in default. (6120 is the open button and is
-- routed to the panel toggle in Panels.hs, not folded here.)
{-# INLINE handleCameraDefaultEvent #-}
handleCameraDefaultEvent :: UIEvent -> CameraDefaults -> CameraDefaults
handleCameraDefaultEvent e d = clampCameraDefaults $ case e of
  SliderChanged   6121 x -> d { cdAngle = x }
  SliderChanged   6122 x -> d { cdDistance = x }
  SliderChanged   6123 x -> d { cdOffsetLR = x }
  SliderChanged   6124 x -> d { cdOffsetUp = x }
  ButtonClicked   6125   -> defaultCameraDefaults
  _ -> d
