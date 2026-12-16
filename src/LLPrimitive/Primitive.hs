-- | Core primitive types and network data parameters.
-- Replaces llprimitive.h. Geometry types, flexible/light/sculpt params, prim flags.
module LLPrimitive.Primitive
  ( LLGeomType(..)
  , NetworkDataType(..)
  , LLLightParams(..)
  , defaultLightParams
  , LLFlexibleObjectData(..)
  , defaultFlexibleData
  , LLSculptParams(..)
  , defaultSculptParams
  , LLReflectionProbeParams(..)
  , defaultReflectionProbeParams
  , pattern PRIM_FLAG_PHANTOM
  , pattern PRIM_FLAG_VOLUME_DETECT
  , pattern PRIM_FLAG_DYNAMIC
  , pattern PRIM_FLAG_AVATAR
  , pattern PRIM_FLAG_SCULPT
  , pattern PRIM_FLAG_COLLISION_CALLBACK
  , pattern PRIM_FLAG_CONVEX
  , pattern PRIM_FLAG_DEFAULT_VOLUME
  , pattern PRIM_FLAG_SITTING
  , pattern PRIM_FLAG_SITTING_ON_GROUND
  , pattern MAX_TES
  , pattern MAX_TE_BUFFER
    -- Light limits
  , pattern LIGHT_MIN_RADIUS
  , pattern LIGHT_DEFAULT_RADIUS
  , pattern LIGHT_MAX_RADIUS
  , pattern LIGHT_MIN_FALLOFF
  , pattern LIGHT_DEFAULT_FALLOFF
  , pattern LIGHT_MAX_FALLOFF
  , pattern LIGHT_MIN_CUTOFF
  , pattern LIGHT_DEFAULT_CUTOFF
  , pattern LIGHT_MAX_CUTOFF
    -- Flexible limits
  , pattern FLEXIBLE_OBJECT_MIN_SECTIONS
  , pattern FLEXIBLE_OBJECT_DEFAULT_NUM_SECTIONS
  , pattern FLEXIBLE_OBJECT_MAX_SECTIONS
    -- Reflection probe flags
  , pattern RP_FLAG_BOX_VOLUME
  , pattern RP_FLAG_DYNAMIC
  , pattern RP_FLAG_MIRROR
  ) where

import Data.Word (Word8, Word32)
import LLCommon.UUID (LLUUID, nullUUID)

-- | Geometry types.
data LLGeomType
  = LLInvalid
  | LLLineLoop
  | LLLineStrip
  | LLTriangles
  | LLTriStrip
  | LLTriFan
  | LLQuads
  | LLQuadStrip
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Network data parameter types.
data NetworkDataType
  = PARAMS_FLEXIBLE
  | PARAMS_LIGHT
  | PARAMS_SCULPT
  | PARAMS_LIGHT_IMAGE
  | PARAMS_RESERVED
  | PARAMS_MESH
  | PARAMS_EXTENDED_MESH
  | PARAMS_RENDER_MATERIAL
  | PARAMS_REFLECTION_PROBE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Prim flags.
pattern PRIM_FLAG_PHANTOM :: Word32
pattern PRIM_FLAG_PHANTOM = 0x1
pattern PRIM_FLAG_VOLUME_DETECT :: Word32
pattern PRIM_FLAG_VOLUME_DETECT = 0x2
pattern PRIM_FLAG_DYNAMIC :: Word32
pattern PRIM_FLAG_DYNAMIC = 0x4
pattern PRIM_FLAG_AVATAR :: Word32
pattern PRIM_FLAG_AVATAR = 0x8
pattern PRIM_FLAG_SCULPT :: Word32
pattern PRIM_FLAG_SCULPT = 0x10
pattern PRIM_FLAG_COLLISION_CALLBACK :: Word32
pattern PRIM_FLAG_COLLISION_CALLBACK = 0x20
pattern PRIM_FLAG_CONVEX :: Word32
pattern PRIM_FLAG_CONVEX = 0x40
pattern PRIM_FLAG_DEFAULT_VOLUME :: Word32
pattern PRIM_FLAG_DEFAULT_VOLUME = 0x80
pattern PRIM_FLAG_SITTING :: Word32
pattern PRIM_FLAG_SITTING = 0x100
pattern PRIM_FLAG_SITTING_ON_GROUND :: Word32
pattern PRIM_FLAG_SITTING_ON_GROUND = 0x200

-- | Maximum texture entries per object.
pattern MAX_TES :: Word32
pattern MAX_TES = 45

-- | Maximum packed TE buffer size.
pattern MAX_TE_BUFFER :: Word32
pattern MAX_TE_BUFFER = 4096

-- Light parameter limits
pattern LIGHT_MIN_RADIUS :: Float
pattern LIGHT_MIN_RADIUS = 0.0
pattern LIGHT_DEFAULT_RADIUS :: Float
pattern LIGHT_DEFAULT_RADIUS = 5.0
pattern LIGHT_MAX_RADIUS :: Float
pattern LIGHT_MAX_RADIUS = 20.0
pattern LIGHT_MIN_FALLOFF :: Float
pattern LIGHT_MIN_FALLOFF = 0.01
pattern LIGHT_DEFAULT_FALLOFF :: Float
pattern LIGHT_DEFAULT_FALLOFF = 1.0
pattern LIGHT_MAX_FALLOFF :: Float
pattern LIGHT_MAX_FALLOFF = 2.0
pattern LIGHT_MIN_CUTOFF :: Float
pattern LIGHT_MIN_CUTOFF = 0.0
pattern LIGHT_DEFAULT_CUTOFF :: Float
pattern LIGHT_DEFAULT_CUTOFF = 0.0
pattern LIGHT_MAX_CUTOFF :: Float
pattern LIGHT_MAX_CUTOFF = 180.0

-- | Flexible object section limits.
pattern FLEXIBLE_OBJECT_MIN_SECTIONS :: Int
pattern FLEXIBLE_OBJECT_MIN_SECTIONS = 0
pattern FLEXIBLE_OBJECT_DEFAULT_NUM_SECTIONS :: Int
pattern FLEXIBLE_OBJECT_DEFAULT_NUM_SECTIONS = 2
pattern FLEXIBLE_OBJECT_MAX_SECTIONS :: Int
pattern FLEXIBLE_OBJECT_MAX_SECTIONS = 3

-- | Reflection probe flags.
pattern RP_FLAG_BOX_VOLUME :: Word8
pattern RP_FLAG_BOX_VOLUME = 0x01
pattern RP_FLAG_DYNAMIC :: Word8
pattern RP_FLAG_DYNAMIC = 0x02
pattern RP_FLAG_MIRROR :: Word8
pattern RP_FLAG_MIRROR = 0x04

-- | Light parameters.
data LLLightParams = LLLightParams
  { lpColorR  :: !Float
  , lpColorG  :: !Float
  , lpColorB  :: !Float
  , lpColorA  :: !Float
  , lpRadius  :: !Float
  , lpFalloff :: !Float
  , lpCutoff  :: !Float
  } deriving (Show, Eq)

-- | Default light parameters.
defaultLightParams :: LLLightParams
defaultLightParams = LLLightParams
  { lpColorR  = 1.0
  , lpColorG  = 1.0
  , lpColorB  = 1.0
  , lpColorA  = 1.0
  , lpRadius  = LIGHT_DEFAULT_RADIUS
  , lpFalloff = LIGHT_DEFAULT_FALLOFF
  , lpCutoff  = LIGHT_DEFAULT_CUTOFF
  }

-- | Flexible object data.
data LLFlexibleObjectData = LLFlexibleObjectData
  { fdSimulateLOD     :: !Int
  , fdGravity         :: !Float
  , fdAirFriction     :: !Float
  , fdWindSensitivity :: !Float
  , fdTension         :: !Float
  , fdUserForceX      :: !Float
  , fdUserForceY      :: !Float
  , fdUserForceZ      :: !Float
  } deriving (Show, Eq)

-- | Default flexible object data.
defaultFlexibleData :: LLFlexibleObjectData
defaultFlexibleData = LLFlexibleObjectData
  { fdSimulateLOD     = FLEXIBLE_OBJECT_DEFAULT_NUM_SECTIONS
  , fdGravity         = 0.3
  , fdAirFriction     = 2.0
  , fdWindSensitivity = 0.0
  , fdTension         = 1.0
  , fdUserForceX      = 0.0
  , fdUserForceY      = 0.0
  , fdUserForceZ      = 0.0
  }

-- | Sculpt parameters.
data LLSculptParams = LLSculptParams
  { spSculptTexture :: !LLUUID
  , spSculptType    :: !Word8
  } deriving (Show, Eq)

-- | Default sculpt parameters.
defaultSculptParams :: LLSculptParams
defaultSculptParams = LLSculptParams
  { spSculptTexture = nullUUID
  , spSculptType    = 0
  }

-- | Reflection probe parameters.
data LLReflectionProbeParams = LLReflectionProbeParams
  { rpAmbiance     :: !Float
  , rpClipDistance  :: !Float
  , rpFlags        :: !Word8
  } deriving (Show, Eq)

-- | Default reflection probe parameters.
defaultReflectionProbeParams :: LLReflectionProbeParams
defaultReflectionProbeParams = LLReflectionProbeParams
  { rpAmbiance    = 0.0
  , rpClipDistance = 0.0
  , rpFlags       = 0
  }
