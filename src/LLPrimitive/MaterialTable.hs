-- | Material physics properties table.
-- Replaces llmaterialtable.h. Friction, restitution, density per material type.
module LLPrimitive.MaterialTable
  ( LLMaterialInfo(..)
  , defaultMaterialInfo
  , getMaterialFriction
  , getMaterialRestitution
  , getMaterialDensity
  , pattern DEFAULT_OBJECT_DENSITY
  , pattern LEGACY_DEFAULT_OBJECT_DENSITY
  , pattern DEFAULT_AVATAR_DENSITY
  , pattern FRICTION_MIN
  , pattern FRICTION_MAX
  , pattern FRICTION_GLASS
  , pattern FRICTION_LIGHT
  , pattern FRICTION_METAL
  , pattern FRICTION_PLASTIC
  , pattern FRICTION_WOOD
  , pattern FRICTION_LAND
  , pattern FRICTION_STONE
  , pattern FRICTION_FLESH
  , pattern FRICTION_RUBBER
  , pattern DEFAULT_FRICTION
  , pattern RESTITUTION_MIN
  , pattern RESTITUTION_MAX
  , pattern RESTITUTION_GLASS
  , pattern RESTITUTION_LIGHT
  , pattern RESTITUTION_METAL
  , pattern RESTITUTION_PLASTIC
  , pattern RESTITUTION_WOOD
  , pattern RESTITUTION_LAND
  , pattern RESTITUTION_STONE
  , pattern RESTITUTION_FLESH
  , pattern RESTITUTION_RUBBER
  , pattern DEFAULT_RESTITUTION
  ) where

import Data.Word (Word8)

-- | Density constants.
pattern DEFAULT_OBJECT_DENSITY :: Float
pattern DEFAULT_OBJECT_DENSITY = 1000.0

pattern LEGACY_DEFAULT_OBJECT_DENSITY :: Float
pattern LEGACY_DEFAULT_OBJECT_DENSITY = 10.0

pattern DEFAULT_AVATAR_DENSITY :: Float
pattern DEFAULT_AVATAR_DENSITY = 445.3

-- | Friction constants.
pattern FRICTION_MIN :: Float
pattern FRICTION_MIN = 0.0
pattern FRICTION_MAX :: Float
pattern FRICTION_MAX = 255.0
pattern FRICTION_GLASS :: Float
pattern FRICTION_GLASS = 0.2
pattern FRICTION_LIGHT :: Float
pattern FRICTION_LIGHT = 0.2
pattern FRICTION_METAL :: Float
pattern FRICTION_METAL = 0.3
pattern FRICTION_PLASTIC :: Float
pattern FRICTION_PLASTIC = 0.4
pattern FRICTION_WOOD :: Float
pattern FRICTION_WOOD = 0.6
pattern FRICTION_LAND :: Float
pattern FRICTION_LAND = 0.78
pattern FRICTION_STONE :: Float
pattern FRICTION_STONE = 0.8
pattern FRICTION_FLESH :: Float
pattern FRICTION_FLESH = 0.9
pattern FRICTION_RUBBER :: Float
pattern FRICTION_RUBBER = 0.95
pattern DEFAULT_FRICTION :: Float
pattern DEFAULT_FRICTION = 0.5

-- | Restitution constants.
pattern RESTITUTION_MIN :: Float
pattern RESTITUTION_MIN = 0.0
pattern RESTITUTION_MAX :: Float
pattern RESTITUTION_MAX = 1.0
pattern RESTITUTION_GLASS :: Float
pattern RESTITUTION_GLASS = 0.4
pattern RESTITUTION_LIGHT :: Float
pattern RESTITUTION_LIGHT = 0.0
pattern RESTITUTION_METAL :: Float
pattern RESTITUTION_METAL = 0.4
pattern RESTITUTION_PLASTIC :: Float
pattern RESTITUTION_PLASTIC = 0.7
pattern RESTITUTION_WOOD :: Float
pattern RESTITUTION_WOOD = 0.5
pattern RESTITUTION_LAND :: Float
pattern RESTITUTION_LAND = 0.16
pattern RESTITUTION_STONE :: Float
pattern RESTITUTION_STONE = 0.4
pattern RESTITUTION_FLESH :: Float
pattern RESTITUTION_FLESH = 0.15
pattern RESTITUTION_RUBBER :: Float
pattern RESTITUTION_RUBBER = 0.9
pattern DEFAULT_RESTITUTION :: Float
pattern DEFAULT_RESTITUTION = 0.4

-- | Material info record.
data LLMaterialInfo = LLMaterialInfo
  { miMCode       :: !Word8
  , miName        :: !String
  , miDensity     :: !Float
  , miFriction    :: !Float
  , miRestitution :: !Float
  , miHPModifier  :: !Float
  , miDamageModifier :: !Float
  , miEPModifier  :: !Float
  } deriving (Show, Eq)

-- | Default material info (stone).
defaultMaterialInfo :: LLMaterialInfo
defaultMaterialInfo = LLMaterialInfo
  { miMCode       = 0  -- LL_MCODE_STONE
  , miName        = "stone"
  , miDensity     = DEFAULT_OBJECT_DENSITY
  , miFriction    = FRICTION_STONE
  , miRestitution = RESTITUTION_STONE
  , miHPModifier  = 1.0
  , miDamageModifier = 1.0
  , miEPModifier  = 1.0
  }

-- | Get friction for a material code.
getMaterialFriction :: Word8 -> Float
getMaterialFriction 0 = FRICTION_STONE
getMaterialFriction 1 = FRICTION_METAL
getMaterialFriction 2 = FRICTION_GLASS
getMaterialFriction 3 = FRICTION_WOOD
getMaterialFriction 4 = FRICTION_FLESH
getMaterialFriction 5 = FRICTION_PLASTIC
getMaterialFriction 6 = FRICTION_RUBBER
getMaterialFriction 7 = FRICTION_LIGHT
getMaterialFriction _ = DEFAULT_FRICTION

-- | Get restitution for a material code.
getMaterialRestitution :: Word8 -> Float
getMaterialRestitution 0 = RESTITUTION_STONE
getMaterialRestitution 1 = RESTITUTION_METAL
getMaterialRestitution 2 = RESTITUTION_GLASS
getMaterialRestitution 3 = RESTITUTION_WOOD
getMaterialRestitution 4 = RESTITUTION_FLESH
getMaterialRestitution 5 = RESTITUTION_PLASTIC
getMaterialRestitution 6 = RESTITUTION_RUBBER
getMaterialRestitution 7 = RESTITUTION_LIGHT
getMaterialRestitution _ = DEFAULT_RESTITUTION

-- | Get density for a material code.
getMaterialDensity :: Word8 -> Float
getMaterialDensity _ = DEFAULT_OBJECT_DENSITY
