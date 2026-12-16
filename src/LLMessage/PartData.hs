{-# LANGUAGE PatternSynonyms #-}
-- | LLPartData / LLPartSysData replacement — particle system parameters.
-- Replaces llpartdata.h. Used for particle effects on prims.
module LLMessage.PartData
  ( -- * Particle data
    PartData(..)
  , defaultPartData
    -- * Particle system data
  , PartSysData(..)
  , defaultPartSysData
    -- * Particle flags
  , pattern LL_PART_INTERP_COLOR_MASK
  , pattern LL_PART_INTERP_SCALE_MASK
  , pattern LL_PART_BOUNCE_MASK
  , pattern LL_PART_WIND_MASK
  , pattern LL_PART_FOLLOW_SRC_MASK
  , pattern LL_PART_FOLLOW_VELOCITY_MASK
  , pattern LL_PART_TARGET_POS_MASK
  , pattern LL_PART_TARGET_LINEAR_MASK
  , pattern LL_PART_EMISSIVE_MASK
  , pattern LL_PART_BEAM_MASK
  , pattern LL_PART_RIBBON_MASK
  , pattern LL_PART_DATA_GLOW
  , pattern LL_PART_DATA_BLEND
    -- * Blend functions
  , pattern LL_PART_BF_ONE
  , pattern LL_PART_BF_ZERO
  , pattern LL_PART_BF_DEST_COLOR
  , pattern LL_PART_BF_SOURCE_COLOR
  , pattern LL_PART_BF_ONE_MINUS_DEST_COLOR
  , pattern LL_PART_BF_ONE_MINUS_SOURCE_COLOR
  , pattern LL_PART_BF_SOURCE_ALPHA
  , pattern LL_PART_BF_ONE_MINUS_SOURCE_ALPHA
    -- * Source pattern flags
  , pattern LL_PART_SRC_PATTERN_DROP
  , pattern LL_PART_SRC_PATTERN_EXPLODE
  , pattern LL_PART_SRC_PATTERN_ANGLE
  , pattern LL_PART_SRC_PATTERN_ANGLE_CONE
  , pattern LL_PART_SRC_PATTERN_ANGLE_CONE_EMPTY
    -- * Source flags
  , pattern LL_PART_SRC_OBJ_REL_MASK
  , pattern LL_PART_USE_NEW_ANGLE
    -- * Script parameter IDs
  , LLPSScriptFlag(..)
    -- * Pack/unpack via DataPacker
  , packPartData
  , unpackPartData
  , packPartSysData
  , unpackPartSysData
  ) where

import Data.Word (Word8, Word32)
import Data.Bits ((.&.))

import LLCommon.UUID (LLUUID, nullUUID)
import LLMessage.DataPacker

-- ============================================================
-- Particle flags (U32)
-- ============================================================

pattern LL_PART_INTERP_COLOR_MASK :: Word32
pattern LL_PART_INTERP_COLOR_MASK = 0x01

pattern LL_PART_INTERP_SCALE_MASK :: Word32
pattern LL_PART_INTERP_SCALE_MASK = 0x02

pattern LL_PART_BOUNCE_MASK :: Word32
pattern LL_PART_BOUNCE_MASK = 0x04

pattern LL_PART_WIND_MASK :: Word32
pattern LL_PART_WIND_MASK = 0x08

pattern LL_PART_FOLLOW_SRC_MASK :: Word32
pattern LL_PART_FOLLOW_SRC_MASK = 0x10

pattern LL_PART_FOLLOW_VELOCITY_MASK :: Word32
pattern LL_PART_FOLLOW_VELOCITY_MASK = 0x20

pattern LL_PART_TARGET_POS_MASK :: Word32
pattern LL_PART_TARGET_POS_MASK = 0x40

pattern LL_PART_TARGET_LINEAR_MASK :: Word32
pattern LL_PART_TARGET_LINEAR_MASK = 0x80

pattern LL_PART_EMISSIVE_MASK :: Word32
pattern LL_PART_EMISSIVE_MASK = 0x100

pattern LL_PART_BEAM_MASK :: Word32
pattern LL_PART_BEAM_MASK = 0x200

pattern LL_PART_RIBBON_MASK :: Word32
pattern LL_PART_RIBBON_MASK = 0x400

pattern LL_PART_DATA_GLOW :: Word32
pattern LL_PART_DATA_GLOW = 0x10000

pattern LL_PART_DATA_BLEND :: Word32
pattern LL_PART_DATA_BLEND = 0x20000

-- Blend function constants
pattern LL_PART_BF_ONE :: Word8
pattern LL_PART_BF_ONE = 0

pattern LL_PART_BF_ZERO :: Word8
pattern LL_PART_BF_ZERO = 1

pattern LL_PART_BF_DEST_COLOR :: Word8
pattern LL_PART_BF_DEST_COLOR = 2

pattern LL_PART_BF_SOURCE_COLOR :: Word8
pattern LL_PART_BF_SOURCE_COLOR = 3

pattern LL_PART_BF_ONE_MINUS_DEST_COLOR :: Word8
pattern LL_PART_BF_ONE_MINUS_DEST_COLOR = 4

pattern LL_PART_BF_ONE_MINUS_SOURCE_COLOR :: Word8
pattern LL_PART_BF_ONE_MINUS_SOURCE_COLOR = 5

pattern LL_PART_BF_SOURCE_ALPHA :: Word8
pattern LL_PART_BF_SOURCE_ALPHA = 7

pattern LL_PART_BF_ONE_MINUS_SOURCE_ALPHA :: Word8
pattern LL_PART_BF_ONE_MINUS_SOURCE_ALPHA = 9

-- Source pattern flags
pattern LL_PART_SRC_PATTERN_DROP :: Word8
pattern LL_PART_SRC_PATTERN_DROP = 0x01

pattern LL_PART_SRC_PATTERN_EXPLODE :: Word8
pattern LL_PART_SRC_PATTERN_EXPLODE = 0x02

pattern LL_PART_SRC_PATTERN_ANGLE :: Word8
pattern LL_PART_SRC_PATTERN_ANGLE = 0x04

pattern LL_PART_SRC_PATTERN_ANGLE_CONE :: Word8
pattern LL_PART_SRC_PATTERN_ANGLE_CONE = 0x08

pattern LL_PART_SRC_PATTERN_ANGLE_CONE_EMPTY :: Word8
pattern LL_PART_SRC_PATTERN_ANGLE_CONE_EMPTY = 0x10

-- Source flags
pattern LL_PART_SRC_OBJ_REL_MASK :: Word32
pattern LL_PART_SRC_OBJ_REL_MASK = 0x01

pattern LL_PART_USE_NEW_ANGLE :: Word32
pattern LL_PART_USE_NEW_ANGLE = 0x02

-- ============================================================
-- Script parameter IDs (matching C++ LLPSScriptFlags enum)
-- ============================================================

data LLPSScriptFlag
  = LLPS_PART_FLAGS
  | LLPS_PART_START_COLOR
  | LLPS_PART_START_ALPHA
  | LLPS_PART_END_COLOR
  | LLPS_PART_END_ALPHA
  | LLPS_PART_START_SCALE
  | LLPS_PART_END_SCALE
  | LLPS_PART_MAX_AGE
  | LLPS_SRC_ACCEL
  | LLPS_SRC_PATTERN
  | LLPS_SRC_INNERANGLE
  | LLPS_SRC_OUTERANGLE
  | LLPS_SRC_TEXTURE
  | LLPS_SRC_BURST_RATE
  | LLPS_SRC_BURST_DURATION
  | LLPS_SRC_BURST_PART_COUNT
  | LLPS_SRC_BURST_RADIUS
  | LLPS_SRC_BURST_SPEED_MIN
  | LLPS_SRC_BURST_SPEED_MAX
  | LLPS_SRC_MAX_AGE
  | LLPS_SRC_TARGET_UUID
  | LLPS_SRC_OMEGA
  | LLPS_SRC_ANGLE_BEGIN
  | LLPS_SRC_ANGLE_END
  | LLPS_PART_BLEND_FUNC_SOURCE
  | LLPS_PART_BLEND_FUNC_DEST
  | LLPS_PART_START_GLOW
  | LLPS_PART_END_GLOW
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- Particle data (per-particle template)
-- ============================================================

-- | Per-particle parameters.
data PartData = PartData
  { pdFlags          :: !Word32
  , pdMaxAge         :: !Float
  , pdStartColorR    :: !Float
  , pdStartColorG    :: !Float
  , pdStartColorB    :: !Float
  , pdStartColorA    :: !Float
  , pdEndColorR      :: !Float
  , pdEndColorG      :: !Float
  , pdEndColorB      :: !Float
  , pdEndColorA      :: !Float
  , pdStartScaleX    :: !Float
  , pdStartScaleY    :: !Float
  , pdEndScaleX      :: !Float
  , pdEndScaleY      :: !Float
  , pdStartGlow      :: !Float
  , pdEndGlow        :: !Float
  , pdBlendFuncSrc   :: !Word8
  , pdBlendFuncDst   :: !Word8
  } deriving (Show, Eq)

defaultPartData :: PartData
defaultPartData = PartData
  { pdFlags = 0, pdMaxAge = 0
  , pdStartColorR = 1, pdStartColorG = 1, pdStartColorB = 1, pdStartColorA = 1
  , pdEndColorR = 1, pdEndColorG = 1, pdEndColorB = 1, pdEndColorA = 1
  , pdStartScaleX = 1, pdStartScaleY = 1
  , pdEndScaleX = 1, pdEndScaleY = 1
  , pdStartGlow = 0, pdEndGlow = 0
  , pdBlendFuncSrc = LL_PART_BF_SOURCE_ALPHA
  , pdBlendFuncDst = LL_PART_BF_ONE_MINUS_SOURCE_ALPHA
  }

-- ============================================================
-- Particle system data (emitter parameters)
-- ============================================================

-- | Particle system (emitter) parameters.
data PartSysData = PartSysData
  { psCRC             :: !Word32
  , psFlags           :: !Word32
  , psPattern         :: !Word8
  , psInnerAngle      :: !Float
  , psOuterAngle      :: !Float
  , psAngularVelX     :: !Float
  , psAngularVelY     :: !Float
  , psAngularVelZ     :: !Float
  , psBurstRate       :: !Float
  , psBurstPartCount  :: !Word8
  , psBurstRadius     :: !Float
  , psBurstSpeedMin   :: !Float
  , psBurstSpeedMax   :: !Float
  , psMaxAge          :: !Float
  , psTargetUUID      :: !LLUUID
  , psStartAge        :: !Float
  , psPartAccelX      :: !Float
  , psPartAccelY      :: !Float
  , psPartAccelZ      :: !Float
  , psPartImageID     :: !LLUUID
  , psPartData        :: !PartData
  } deriving (Show, Eq)

defaultPartSysData :: PartSysData
defaultPartSysData = PartSysData
  { psCRC = 0, psFlags = 0
  , psPattern = LL_PART_SRC_PATTERN_DROP
  , psInnerAngle = 0, psOuterAngle = 0
  , psAngularVelX = 0, psAngularVelY = 0, psAngularVelZ = 0
  , psBurstRate = 0.1, psBurstPartCount = 1
  , psBurstRadius = 0, psBurstSpeedMin = 1, psBurstSpeedMax = 1
  , psMaxAge = 0, psTargetUUID = nullUUID, psStartAge = 0
  , psPartAccelX = 0, psPartAccelY = 0, psPartAccelZ = 0
  , psPartImageID = nullUUID
  , psPartData = defaultPartData
  }

-- ============================================================
-- Pack/unpack using DataPacker
-- ============================================================

-- | Pack particle data into a DataPacker.
packPartData :: DataPacker -> PartData -> IO ()
packPartData dp pd = do
  packU32 dp (pdFlags pd)
  packF32 dp (pdMaxAge pd)
  -- Start color RGBA
  packF32 dp (pdStartColorR pd)
  packF32 dp (pdStartColorG pd)
  packF32 dp (pdStartColorB pd)
  packF32 dp (pdStartColorA pd)
  -- End color RGBA
  packF32 dp (pdEndColorR pd)
  packF32 dp (pdEndColorG pd)
  packF32 dp (pdEndColorB pd)
  packF32 dp (pdEndColorA pd)
  -- Scales
  packF32 dp (pdStartScaleX pd)
  packF32 dp (pdStartScaleY pd)
  packF32 dp (pdEndScaleX pd)
  packF32 dp (pdEndScaleY pd)
  -- Glow + blend (only if flags indicate)
  let hasGlow  = (pdFlags pd .&. LL_PART_DATA_GLOW) /= 0
      hasBlend = (pdFlags pd .&. LL_PART_DATA_BLEND) /= 0
  if hasGlow
    then do packF32 dp (pdStartGlow pd); packF32 dp (pdEndGlow pd)
    else pure ()
  if hasBlend
    then do packU8 dp (pdBlendFuncSrc pd); packU8 dp (pdBlendFuncDst pd)
    else pure ()

-- | Unpack particle data from a DataPacker.
unpackPartData :: DataPacker -> IO PartData
unpackPartData dp = do
  flags <- unpackU32 dp
  maxAge <- unpackF32 dp
  scr <- unpackF32 dp; scg <- unpackF32 dp; scb <- unpackF32 dp; sca <- unpackF32 dp
  ecr <- unpackF32 dp; ecg <- unpackF32 dp; ecb <- unpackF32 dp; eca <- unpackF32 dp
  ssx <- unpackF32 dp; ssy <- unpackF32 dp
  esx <- unpackF32 dp; esy <- unpackF32 dp
  let hasGlow  = (flags .&. LL_PART_DATA_GLOW) /= 0
      hasBlend = (flags .&. LL_PART_DATA_BLEND) /= 0
  (sg, eg) <- if hasGlow
    then do g1 <- unpackF32 dp; g2 <- unpackF32 dp; pure (g1, g2)
    else pure (0, 0)
  (bfs, bfd) <- if hasBlend
    then do s <- unpackU8 dp; d <- unpackU8 dp; pure (s, d)
    else pure (LL_PART_BF_SOURCE_ALPHA, LL_PART_BF_ONE_MINUS_SOURCE_ALPHA)
  pure PartData
    { pdFlags = flags, pdMaxAge = maxAge
    , pdStartColorR = scr, pdStartColorG = scg, pdStartColorB = scb, pdStartColorA = sca
    , pdEndColorR = ecr, pdEndColorG = ecg, pdEndColorB = ecb, pdEndColorA = eca
    , pdStartScaleX = ssx, pdStartScaleY = ssy
    , pdEndScaleX = esx, pdEndScaleY = esy
    , pdStartGlow = sg, pdEndGlow = eg
    , pdBlendFuncSrc = bfs, pdBlendFuncDst = bfd
    }

-- | Pack particle system data into a DataPacker.
packPartSysData :: DataPacker -> PartSysData -> IO ()
packPartSysData dp ps = do
  packU32 dp (psCRC ps)
  packU32 dp (psFlags ps)
  packU8  dp (psPattern ps)
  packF32 dp (psInnerAngle ps)
  packF32 dp (psOuterAngle ps)
  packF32 dp (psAngularVelX ps); packF32 dp (psAngularVelY ps); packF32 dp (psAngularVelZ ps)
  packF32 dp (psBurstRate ps)
  packU8  dp (psBurstPartCount ps)
  packF32 dp (psBurstRadius ps)
  packF32 dp (psBurstSpeedMin ps)
  packF32 dp (psBurstSpeedMax ps)
  packF32 dp (psMaxAge ps)
  packUUID dp (psTargetUUID ps)
  packF32 dp (psStartAge ps)
  packF32 dp (psPartAccelX ps); packF32 dp (psPartAccelY ps); packF32 dp (psPartAccelZ ps)
  packUUID dp (psPartImageID ps)
  packPartData dp (psPartData ps)

-- | Unpack particle system data from a DataPacker.
unpackPartSysData :: DataPacker -> IO PartSysData
unpackPartSysData dp = do
  crc <- unpackU32 dp
  flags <- unpackU32 dp
  pat <- unpackU8 dp
  innerA <- unpackF32 dp; outerA <- unpackF32 dp
  avx <- unpackF32 dp; avy <- unpackF32 dp; avz <- unpackF32 dp
  rate <- unpackF32 dp
  count <- unpackU8 dp
  radius <- unpackF32 dp
  smin <- unpackF32 dp; smax <- unpackF32 dp
  maxA <- unpackF32 dp
  target <- unpackUUID dp
  startA <- unpackF32 dp
  pax <- unpackF32 dp; pay <- unpackF32 dp; paz <- unpackF32 dp
  img <- unpackUUID dp
  pd <- unpackPartData dp
  pure PartSysData
    { psCRC = crc, psFlags = flags, psPattern = pat
    , psInnerAngle = innerA, psOuterAngle = outerA
    , psAngularVelX = avx, psAngularVelY = avy, psAngularVelZ = avz
    , psBurstRate = rate, psBurstPartCount = count
    , psBurstRadius = radius, psBurstSpeedMin = smin, psBurstSpeedMax = smax
    , psMaxAge = maxA, psTargetUUID = target, psStartAge = startA
    , psPartAccelX = pax, psPartAccelY = pay, psPartAccelZ = paz
    , psPartImageID = img, psPartData = pd
    }
