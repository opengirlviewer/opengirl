{-# LANGUAGE PatternSynonyms #-}
-- | Legacy particle system packet structures.
-- Replaces partsyspacket.h. Compressed particle system serialization.
module LLMessage.PartSysPacket
  ( -- * Constants
    pattern PART_SYS_MAX_TIME_IN_USEC
  , pattern MAX_PART_SYS_PACKET_SIZE
    -- * Action flags
  , pattern PART_SYS_SPAWN
  , pattern PART_SYS_BOUNCE
  , pattern PART_SYS_AFFECTED_BY_WIND
  , pattern PART_SYS_AFFECTED_BY_GRAVITY
  , pattern PART_SYS_DAMP_MOTION
    -- * Kill flags
  , pattern PART_SYS_KILL_PLANE
  , pattern PART_SYS_GLOBAL_DIE
  , pattern PART_SYS_DISTANCE_DEATH
  , pattern PART_SYS_TIME_DEATH
    -- * Data
  , PartInitData(..)
  , defaultPartInitData
  ) where

import Data.Word (Word8, Word16, Word64)

-- Constants
pattern PART_SYS_MAX_TIME_IN_USEC :: Word64
pattern PART_SYS_MAX_TIME_IN_USEC = 1000000

pattern MAX_PART_SYS_PACKET_SIZE :: Word16
pattern MAX_PART_SYS_PACKET_SIZE = 256

-- Action flags (byte 1)
pattern PART_SYS_SPAWN :: Word8
pattern PART_SYS_SPAWN = 0x01

pattern PART_SYS_BOUNCE :: Word8
pattern PART_SYS_BOUNCE = 0x02

pattern PART_SYS_AFFECTED_BY_WIND :: Word8
pattern PART_SYS_AFFECTED_BY_WIND = 0x04

pattern PART_SYS_AFFECTED_BY_GRAVITY :: Word8
pattern PART_SYS_AFFECTED_BY_GRAVITY = 0x08

pattern PART_SYS_DAMP_MOTION :: Word8
pattern PART_SYS_DAMP_MOTION = 0x20

-- Kill flags (byte 2)
pattern PART_SYS_KILL_PLANE :: Word8
pattern PART_SYS_KILL_PLANE = 0x01

pattern PART_SYS_GLOBAL_DIE :: Word8
pattern PART_SYS_GLOBAL_DIE = 0x02

pattern PART_SYS_DISTANCE_DEATH :: Word8
pattern PART_SYS_DISTANCE_DEATH = 0x04

pattern PART_SYS_TIME_DEATH :: Word8
pattern PART_SYS_TIME_DEATH = 0x08

-- | Legacy particle system init data.
data PartInitData = PartInitData
  { pidBounceB        :: !Float
  , pidScaleRange     :: !(Float, Float, Float, Float)
  , pidAlphaRange     :: !(Float, Float, Float, Float)
  , pidVelOffset      :: !(Float, Float, Float)
  , pidMaxParticles   :: !Word8
  , pidInitialParticles :: !Word8
  , pidSpawnRange     :: !Float
  , pidSpawnFrequency :: !Float
  , pidSpawnDirection :: !(Float, Float, Float)
  , pidSpawnVelocity  :: !Float
  , pidSpawnVelocityRange :: !Float
  , pidWindWeight     :: !Float
  , pidGravityWeight  :: !Float
  , pidGlobalLifetime :: !Float
  , pidIndividualLifetime :: !Float
  , pidAlphaDecay     :: !Float
  , pidScaleDecay     :: !Float
  , pidDistanceDeath  :: !Float
  , pidDampMotionFactor :: !Float
  } deriving (Show, Eq)

-- | Default particle init data.
defaultPartInitData :: PartInitData
defaultPartInitData = PartInitData
  { pidBounceB = 0.0
  , pidScaleRange = (1.0, 1.0, 1.0, 1.0)
  , pidAlphaRange = (1.0, 1.0, 1.0, 1.0)
  , pidVelOffset = (0.0, 0.0, 0.0)
  , pidMaxParticles = 25
  , pidInitialParticles = 0
  , pidSpawnRange = 1.0
  , pidSpawnFrequency = 1.0
  , pidSpawnDirection = (0.0, 0.0, 1.0)
  , pidSpawnVelocity = 1.0
  , pidSpawnVelocityRange = 0.0
  , pidWindWeight = 0.0
  , pidGravityWeight = 0.0
  , pidGlobalLifetime = 0.0
  , pidIndividualLifetime = 5.0
  , pidAlphaDecay = 1.0
  , pidScaleDecay = 1.0
  , pidDistanceDeath = 100.0
  , pidDampMotionFactor = 0.0
  }
