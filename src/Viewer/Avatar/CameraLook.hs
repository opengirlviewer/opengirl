-- | Viewer.Avatar.CameraLook (lane-AVATAR, 2026-12-22): the camera while the window "My avatar" is open. It looks at the
-- whole avatar or at its face from the front, and goes back when the window closes. It never turns or moves the avatar,
-- and it is a guest: the moment the person moves the camera or walks, the camera is theirs again.
--
-- Test: app/AvatarWindowSelftest.hs. PIN class: FREE (pure). The 'Look' lives beside cameraRef; hs-render steps it once
-- per frame (app/OpenGirl.hs, [AVLOOK]).
module Viewer.Avatar.CameraLook
  ( View(..)
  , Look
  , lookStep
  , frontYaw
  , headingOf
  ) where

import Data.Maybe (isNothing)

import Viewer.Avatar.Live (CameraAsk(..))

-- | The part of the camera a person moves (Viewer.Camera.CameraState). Yaw and pitch in degrees, the rest in metres,
-- places in the engine's axes.
data View = View
  { vwYaw         :: !Float
  , vwPitch       :: !Float
  , vwDist        :: !Float
  , vwFocus       :: !(Maybe (Float, Float, Float))   -- ^ Nothing = the avatar.
  , vwPan         :: !(Float, Float, Float)
  , vwFirstPerson :: !Bool
  , vwLocked      :: !Bool                            -- ^ The person has pinned the camera (F5, a picture mode).
  } deriving (Eq, Show)

data Look = Look
  { lkBefore :: !View   -- ^ Where the camera was.
  , lkOurs   :: !View   -- ^ Where the window put it.
  }

-- | The camera yaw that looks an avatar in the face. Its heading is in radians, as the region counts it.
frontYaw :: Float -> Float
frontYaw heading = 90 - heading * 180 / pi

-- | The heading of somebody who is turned like this in the region (a quaternion, x y z w): where the nose points, seen
-- from above, in radians. On a seat that leans, the turn about the upright axis alone would be another direction. Nothing
-- = the nose points straight up or down, as in a bed, and then no side is the front.
headingOf :: Float -> Float -> Float -> Float -> Maybe Float
headingOf x y z w
  | ahead * ahead + left * left < 0.01 = Nothing
  | otherwise = Just (atan2 left ahead)
  where
    -- An avatar looks along its own x axis; this is that axis in the region.
    ahead = w * w + x * x - y * y - z * z
    left  = 2 * (x * y + w * z)

-- | One frame: what the window asks now, the avatar's heading (Nothing = nobody knows it, as long as its seat is not
-- here: the side stays), the place of its eyes, the look under way, the camera.
lookStep :: Maybe CameraAsk -> Maybe Float -> (Float, Float, Float) -> Maybe Look -> View -> (Maybe Look, View)
lookStep ask heading eyes look now
  | vwLocked now = (Nothing, now)
  | otherwise = case ask of
      Nothing      -> (held, here)
      Just CamBack -> (Nothing, maybe here lkBefore held)
      -- The distances of the picture modes F7 and F6. The body a quarter of a metre higher in the picture than with F7:
      -- the bar at the bottom would hide the feet of a tall avatar.
      Just CamBody -> from 3.0 (-0.75)
      Just CamFace -> from 0.75 0
  where
    (held, here) = case look of
      Just l
        -- As long as it looks at us the camera goes where our eyes go (a teleport, a boat, a lift) and keeps what the
        -- person turned and zoomed. Only a look at something else lets go of it.
        | vwFocus now == vwFocus (lkOurs l) -> let o = now { vwFocus = Just eyes } in (Just l { lkOurs = o }, o)
        -- Walking and a teleport let go of the focus. Then only the near distance would be left over.
        | isNothing (vwFocus now), vwDist now == vwDist (lkOurs l) ->
            (Nothing, now { vwDist = vwDist (lkBefore l), vwPitch = vwPitch (lkBefore l) })
      _ -> (Nothing, now)
    from dist up = (Just (Look (maybe here lkBefore held) ours), ours)
      where
        ours = here { vwYaw = maybe (vwYaw here) frontYaw facing, vwPitch = 0, vwDist = dist
                    , vwFocus = Just eyes, vwPan = (0, up, 0), vwFirstPerson = False }
    facing = if maybe False isNaN heading then Nothing else heading
