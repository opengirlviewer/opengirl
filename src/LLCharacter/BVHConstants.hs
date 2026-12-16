-- | BVH animation constants.
-- Replaces llbvhconsts.h.
module LLCharacter.BVHConstants
  ( EConstraintType(..)
  , EConstraintTargetType(..)
  , pattern MAX_ANIM_DURATION
  ) where

-- | Constraint types.
data EConstraintType
  = CONSTRAINT_TYPE_POINT
  | CONSTRAINT_TYPE_PLANE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Constraint target types.
data EConstraintTargetType
  = CONSTRAINT_TARGET_TYPE_BODY
  | CONSTRAINT_TARGET_TYPE_GROUND
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Maximum animation duration in seconds.
pattern MAX_ANIM_DURATION :: Float
pattern MAX_ANIM_DURATION = 60.0
