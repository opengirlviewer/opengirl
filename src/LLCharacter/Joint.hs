-- | Skeleton joint hierarchy.
-- Replaces lljoint.h. Joint priority, dirty flags, constants.
module LLCharacter.Joint
  ( JointPriority(..)
  , DirtyFlags(..)
  , SupportCategory(..)
  , pattern LL_CHARACTER_MAX_JOINTS_PER_MESH
  , pattern LL_CHARACTER_MAX_ANIMATED_JOINTS
  , pattern LL_MAX_JOINTS_PER_MESH_OBJECT
  , pattern LL_HAND_JOINT_NUM
  , pattern LL_FACE_JOINT_NUM
  , pattern LL_CHARACTER_MAX_PRIORITY
  , pattern LL_MAX_PELVIS_OFFSET
  , pattern LL_JOINT_TRESHOLD_POS_OFFSET
  ) where

import Data.Word (Word32)
import Data.Int (Int32)

-- | Joint priority levels.
data JointPriority
  = USE_MOTION_PRIORITY  -- -1
  | LOW_PRIORITY         -- 0
  | MEDIUM_PRIORITY      -- 1
  | HIGH_PRIORITY        -- 2
  | HIGHER_PRIORITY      -- 3
  | HIGHEST_PRIORITY     -- 4
  | ADDITIVE_PRIORITY    -- 7 (note: gap in C++)
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Dirty flags for joint updates.
data DirtyFlags
  = MATRIX_DIRTY
  | ROTATION_DIRTY
  | POSITION_DIRTY
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Support category for joints.
data SupportCategory
  = SUPPORT_BASE
  | SUPPORT_EXTENDED
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern LL_CHARACTER_MAX_JOINTS_PER_MESH :: Int32
pattern LL_CHARACTER_MAX_JOINTS_PER_MESH = 15

pattern LL_CHARACTER_MAX_ANIMATED_JOINTS :: Word32
pattern LL_CHARACTER_MAX_ANIMATED_JOINTS = 216

pattern LL_MAX_JOINTS_PER_MESH_OBJECT :: Word32
pattern LL_MAX_JOINTS_PER_MESH_OBJECT = 110

pattern LL_HAND_JOINT_NUM :: Word32
pattern LL_HAND_JOINT_NUM = 215  -- MAX_ANIMATED_JOINTS - 1

pattern LL_FACE_JOINT_NUM :: Word32
pattern LL_FACE_JOINT_NUM = 214  -- MAX_ANIMATED_JOINTS - 2

pattern LL_CHARACTER_MAX_PRIORITY :: Int32
pattern LL_CHARACTER_MAX_PRIORITY = 7

pattern LL_MAX_PELVIS_OFFSET :: Float
pattern LL_MAX_PELVIS_OFFSET = 5.0

pattern LL_JOINT_TRESHOLD_POS_OFFSET :: Float
pattern LL_JOINT_TRESHOLD_POS_OFFSET = 0.0001
