-- | Avatar appearance defines.
-- Replaces llavatarappearancedefines.h. Texture, baked, mesh index enums.
module LLAppearance.AppearanceDefines
  ( ETextureIndex(..)
  , EBakedTextureIndex(..)
  , EMeshIndex(..)
  , pattern TEX_NUM_INDICES
  , pattern BAKED_NUM_INDICES
  , pattern MESH_ID_NUM_INDICES
  , pattern AVATAR_HOVER
  ) where

import Data.Int (Int32)

-- | Avatar texture indices.
data ETextureIndex
  = TEX_HEAD_BODYPAINT       -- 0
  | TEX_UPPER_SHIRT          -- 1
  | TEX_LOWER_PANTS          -- 2
  | TEX_EYES_IRIS            -- 3
  | TEX_HAIR                 -- 4
  | TEX_UPPER_BODYPAINT      -- 5
  | TEX_LOWER_BODYPAINT      -- 6
  | TEX_LOWER_SHOES          -- 7
  | TEX_HEAD_BAKED            -- 8
  | TEX_UPPER_BAKED           -- 9
  | TEX_LOWER_BAKED           -- 10
  | TEX_EYES_BAKED            -- 11
  | TEX_LOWER_SOCKS           -- 12
  | TEX_UPPER_JACKET          -- 13
  | TEX_LOWER_JACKET          -- 14
  | TEX_UPPER_GLOVES          -- 15
  | TEX_UPPER_UNDERSHIRT      -- 16
  | TEX_LOWER_UNDERPANTS      -- 17
  | TEX_SKIRT                  -- 18
  | TEX_SKIRT_BAKED            -- 19
  | TEX_HAIR_BAKED             -- 20
  | TEX_LOWER_ALPHA            -- 21
  | TEX_UPPER_ALPHA            -- 22
  | TEX_HEAD_ALPHA             -- 23
  | TEX_EYES_ALPHA             -- 24
  | TEX_HAIR_ALPHA             -- 25
  | TEX_HEAD_TATTOO            -- 26
  | TEX_UPPER_TATTOO           -- 27
  | TEX_LOWER_TATTOO           -- 28
  | TEX_HEAD_UNIVERSAL_TATTOO  -- 29
  | TEX_UPPER_UNIVERSAL_TATTOO -- 30
  | TEX_LOWER_UNIVERSAL_TATTOO -- 31
  | TEX_SKIRT_TATTOO           -- 32
  | TEX_HAIR_TATTOO            -- 33
  | TEX_EYES_TATTOO            -- 34
  | TEX_LEFT_ARM_TATTOO        -- 35
  | TEX_LEFT_LEG_TATTOO        -- 36
  | TEX_AUX1_TATTOO            -- 37
  | TEX_AUX2_TATTOO            -- 38
  | TEX_AUX3_TATTOO            -- 39
  | TEX_LEFT_ARM_BAKED         -- 40
  | TEX_LEFT_LEG_BAKED         -- 41
  | TEX_AUX1_BAKED             -- 42
  | TEX_AUX2_BAKED             -- 43
  | TEX_AUX3_BAKED             -- 44
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern TEX_NUM_INDICES :: Int32
pattern TEX_NUM_INDICES = 45

-- | Baked texture indices.
data EBakedTextureIndex
  = BAKED_HEAD       -- 0
  | BAKED_UPPER      -- 1
  | BAKED_LOWER      -- 2
  | BAKED_EYES       -- 3
  | BAKED_SKIRT      -- 4
  | BAKED_HAIR       -- 5
  | BAKED_LEFT_ARM   -- 6
  | BAKED_LEFT_LEG   -- 7
  | BAKED_AUX1       -- 8
  | BAKED_AUX2       -- 9
  | BAKED_AUX3       -- 10
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern BAKED_NUM_INDICES :: Int32
pattern BAKED_NUM_INDICES = 11

-- | Mesh indices.
data EMeshIndex
  = MESH_ID_HAIR        -- 0
  | MESH_ID_HEAD        -- 1
  | MESH_ID_EYELASH     -- 2
  | MESH_ID_UPPER_BODY  -- 3
  | MESH_ID_LOWER_BODY  -- 4
  | MESH_ID_EYEBALL_LEFT  -- 5
  | MESH_ID_EYEBALL_RIGHT -- 6
  | MESH_ID_SKIRT       -- 7
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern MESH_ID_NUM_INDICES :: Int32
pattern MESH_ID_NUM_INDICES = 8

-- | Avatar hover param ID.
pattern AVATAR_HOVER :: Int32
pattern AVATAR_HOVER = 11001
