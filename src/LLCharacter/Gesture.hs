-- | Gesture types.
-- Replaces llgesture.h, llmultigesture.h.
module LLCharacter.Gesture
  ( EStepType(..)
  , pattern ANIM_FLAG_STOP
  , pattern WAIT_FLAG_TIME
  , pattern WAIT_FLAG_ALL_ANIM
  , pattern WAIT_FLAG_KEY_RELEASE
  ) where

import Data.Word (Word32)

-- | Gesture step types.
data EStepType
  = STEP_ANIMATION
  | STEP_SOUND
  | STEP_CHAT
  | STEP_WAIT
  | STEP_EOF
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern ANIM_FLAG_STOP :: Word32
pattern ANIM_FLAG_STOP = 0x01

pattern WAIT_FLAG_TIME :: Word32
pattern WAIT_FLAG_TIME = 0x01

pattern WAIT_FLAG_ALL_ANIM :: Word32
pattern WAIT_FLAG_ALL_ANIM = 0x02

pattern WAIT_FLAG_KEY_RELEASE :: Word32
pattern WAIT_FLAG_KEY_RELEASE = 0x04
