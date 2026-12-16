-- | Joint state for applied transformations.
-- Replaces lljointstate.h.
module LLCharacter.JointState
  ( BlendPhase(..)
  , JointUsage(..)
  , pattern JOINT_USAGE_POS
  , pattern JOINT_USAGE_ROT
  , pattern JOINT_USAGE_SCALE
  ) where

import Data.Word (Word32)

-- | Blend phase for joint states.
data BlendPhase
  = BLEND_INACTIVE
  | BLEND_EASE_IN
  | BLEND_ACTIVE
  | BLEND_EASE_OUT
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Joint usage flags.
data JointUsage = JointUsage
  deriving (Show, Eq)

pattern JOINT_USAGE_POS :: Word32
pattern JOINT_USAGE_POS = 1

pattern JOINT_USAGE_ROT :: Word32
pattern JOINT_USAGE_ROT = 2

pattern JOINT_USAGE_SCALE :: Word32
pattern JOINT_USAGE_SCALE = 4
