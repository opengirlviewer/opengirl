-- | MeanCollisionData replacement — collision event tracking.
-- Replaces mean_collision_data.h.
module LLMessage.MeanCollision
  ( MeanCollisionType(..)
  , MeanCollisionData(..)
  , meanCollisionTimeout
  , maxMeanCollisions
  ) where

import Data.Word (Word32)
import LLCommon.UUID (LLUUID)

-- | Mean collision timeout in seconds.
meanCollisionTimeout :: Float
meanCollisionTimeout = 5.0

-- | Maximum tracked collisions.
maxMeanCollisions :: Int
maxMeanCollisions = 5

-- | Collision type enum matching C++ EMeanCollisionType.
data MeanCollisionType
  = MeanInvalid
  | MeanBump
  | MeanLLPushObject
  | MeanSelectedObjectCollide
  | MeanScriptedObjectCollide
  | MeanPhysicalObjectCollide
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Collision event data.
data MeanCollisionData = MeanCollisionData
  { mcdVictim   :: !LLUUID
  , mcdPerp     :: !LLUUID
  , mcdTime     :: !Double    -- seconds since epoch
  , mcdType     :: !MeanCollisionType
  , mcdMag      :: !Float
  , mcdFullName :: !String
  } deriving (Show, Eq)
