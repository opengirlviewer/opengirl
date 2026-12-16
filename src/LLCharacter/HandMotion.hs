-- | Hand pose types.
-- Replaces llhandmotion.h.
module LLCharacter.HandMotion
  ( EHandPose(..)
  , pattern MIN_REQUIRED_PIXEL_AREA_HAND
  ) where

-- | Hand pose types.
data EHandPose
  = HAND_POSE_SPREAD
  | HAND_POSE_RELAXED
  | HAND_POSE_POINT
  | HAND_POSE_FIST
  | HAND_POSE_RELAXED_L
  | HAND_POSE_POINT_L
  | HAND_POSE_FIST_L
  | HAND_POSE_RELAXED_R
  | HAND_POSE_POINT_R
  | HAND_POSE_FIST_R
  | HAND_POSE_SALUTE_R
  | HAND_POSE_TYPING
  | HAND_POSE_PEACE_R
  | HAND_POSE_PALM_R
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Minimum pixel area for hand animation.
pattern MIN_REQUIRED_PIXEL_AREA_HAND :: Float
pattern MIN_REQUIRED_PIXEL_AREA_HAND = 10000.0
