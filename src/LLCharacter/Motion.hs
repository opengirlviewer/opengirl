-- | Animation motion types.
-- Replaces llmotion.h. Blend types, init status, motion constants.
module LLCharacter.Motion
  ( LLMotionBlendType(..)
  , LLMotionInitStatus(..)
  ) where

-- | Motion blend types.
data LLMotionBlendType
  = NORMAL_BLEND
  | ADDITIVE_BLEND
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Motion initialization status.
data LLMotionInitStatus
  = STATUS_FAILURE
  | STATUS_SUCCESS
  | STATUS_HOLD
  deriving (Show, Eq, Ord, Enum, Bounded)
