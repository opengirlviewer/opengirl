-- | Pose blending constants.
-- Replaces llpose.h.
module LLCharacter.Pose
  ( pattern JSB_NUM_JOINT_STATES
  ) where

import Data.Int (Int32)

-- | Number of joint states in a blender.
pattern JSB_NUM_JOINT_STATES :: Int32
pattern JSB_NUM_JOINT_STATES = 6
