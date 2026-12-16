-- | LSL script constants.
-- Replaces lllslconstants.h. Agent flags, prim attributes, types, materials.
module LLPrimitive.LSLConstants
  ( -- Agent info flags
    pattern AGENT_FLYING, pattern AGENT_ATTACHMENTS, pattern AGENT_SCRIPTED
  , pattern AGENT_MOUSELOOK, pattern AGENT_SITTING, pattern AGENT_ON_OBJECT
  , pattern AGENT_AWAY, pattern AGENT_WALKING, pattern AGENT_IN_AIR
  , pattern AGENT_TYPING, pattern AGENT_CROUCHING, pattern AGENT_BUSY
  , pattern AGENT_ALWAYS_RUN, pattern AGENT_AUTOPILOT
    -- Remote data
  , pattern LSL_REMOTE_DATA_CHANNEL, pattern LSL_REMOTE_DATA_REQUEST
  , pattern LSL_REMOTE_DATA_REPLY
    -- Prim attributes
  , pattern LSL_PRIM_TYPE_LEGACY, pattern LSL_PRIM_MATERIAL
  , pattern LSL_PRIM_PHYSICS, pattern LSL_PRIM_TEMP_ON_REZ
  , pattern LSL_PRIM_PHANTOM, pattern LSL_PRIM_POSITION
  , pattern LSL_PRIM_SIZE, pattern LSL_PRIM_ROTATION
  , pattern LSL_PRIM_TYPE, pattern LSL_PRIM_TEXTURE
  , pattern LSL_PRIM_COLOR, pattern LSL_PRIM_BUMP_SHINY
  , pattern LSL_PRIM_FULLBRIGHT, pattern LSL_PRIM_FLEXIBLE
  , pattern LSL_PRIM_TEXGEN, pattern LSL_PRIM_POINT_LIGHT
  , pattern LSL_PRIM_CAST_SHADOWS, pattern LSL_PRIM_GLOW
  , pattern LSL_PRIM_TEXT, pattern LSL_PRIM_NAME
  , pattern LSL_PRIM_DESC, pattern LSL_PRIM_ROT_LOCAL
  , pattern LSL_PRIM_PHYSICS_SHAPE_TYPE, pattern LSL_PRIM_OMEGA
  , pattern LSL_PRIM_POS_LOCAL, pattern LSL_PRIM_LINK_TARGET
  , pattern LSL_PRIM_SLICE
    -- Physics shape types
  , pattern LSL_PRIM_PHYSICS_SHAPE_PRIM, pattern LSL_PRIM_PHYSICS_SHAPE_NONE
  , pattern LSL_PRIM_PHYSICS_SHAPE_CONVEX
    -- Prim type codes
  , pattern LSL_PRIM_TYPE_BOX, pattern LSL_PRIM_TYPE_CYLINDER
  , pattern LSL_PRIM_TYPE_PRISM, pattern LSL_PRIM_TYPE_SPHERE
  , pattern LSL_PRIM_TYPE_TORUS, pattern LSL_PRIM_TYPE_TUBE
  , pattern LSL_PRIM_TYPE_RING, pattern LSL_PRIM_TYPE_SCULPT
    -- Hole types
  , pattern LSL_PRIM_HOLE_DEFAULT, pattern LSL_PRIM_HOLE_CIRCLE
  , pattern LSL_PRIM_HOLE_SQUARE, pattern LSL_PRIM_HOLE_TRIANGLE
    -- Material types
  , pattern LSL_PRIM_MATERIAL_STONE, pattern LSL_PRIM_MATERIAL_METAL
  , pattern LSL_PRIM_MATERIAL_GLASS, pattern LSL_PRIM_MATERIAL_WOOD
  , pattern LSL_PRIM_MATERIAL_FLESH, pattern LSL_PRIM_MATERIAL_PLASTIC
  , pattern LSL_PRIM_MATERIAL_RUBBER, pattern LSL_PRIM_MATERIAL_LIGHT
    -- Shininess
  , pattern LSL_PRIM_SHINY_NONE, pattern LSL_PRIM_SHINY_LOW
  , pattern LSL_PRIM_SHINY_MEDIUM, pattern LSL_PRIM_SHINY_HIGH
    -- TexGen
  , pattern LSL_PRIM_TEXGEN_DEFAULT, pattern LSL_PRIM_TEXGEN_PLANAR
    -- Bump map types
  , pattern LSL_PRIM_BUMP_NONE, pattern LSL_PRIM_BUMP_BRIGHT
  , pattern LSL_PRIM_BUMP_DARK, pattern LSL_PRIM_BUMP_WOOD
  , pattern LSL_PRIM_BUMP_BARK, pattern LSL_PRIM_BUMP_BRICKS
  , pattern LSL_PRIM_BUMP_CHECKER, pattern LSL_PRIM_BUMP_CONCRETE
  , pattern LSL_PRIM_BUMP_TILE, pattern LSL_PRIM_BUMP_STONE
  , pattern LSL_PRIM_BUMP_DISKS, pattern LSL_PRIM_BUMP_GRAVEL
  , pattern LSL_PRIM_BUMP_BLOBS, pattern LSL_PRIM_BUMP_SIDING
  , pattern LSL_PRIM_BUMP_LARGETILE, pattern LSL_PRIM_BUMP_STUCCO
  , pattern LSL_PRIM_BUMP_SUCTION, pattern LSL_PRIM_BUMP_WEAVE
    -- Sculpt types
  , pattern LSL_PRIM_SCULPT_TYPE_SPHERE, pattern LSL_PRIM_SCULPT_TYPE_TORUS
  , pattern LSL_PRIM_SCULPT_TYPE_PLANE, pattern LSL_PRIM_SCULPT_TYPE_CYLINDER
  , pattern LSL_PRIM_SCULPT_TYPE_MASK
  , pattern LSL_PRIM_SCULPT_FLAG_INVERT, pattern LSL_PRIM_SCULPT_FLAG_MIRROR
    -- Link constants
  , pattern LSL_ALL_SIDES, pattern LSL_LINK_ROOT, pattern LSL_LINK_FIRST_CHILD
  , pattern LSL_LINK_SET, pattern LSL_LINK_ALL_OTHERS
  , pattern LSL_LINK_ALL_CHILDREN, pattern LSL_LINK_THIS
    -- Sell modes
  , pattern SELL_NOT, pattern SELL_ORIGINAL, pattern SELL_COPY, pattern SELL_CONTENTS
    -- Payment
  , pattern PAY_PRICE_HIDE, pattern PAY_PRICE_DEFAULT
  , pattern MAX_PAY_BUTTONS
    -- Changed event flags
  , pattern CHANGED_NONE, pattern CHANGED_INVENTORY, pattern CHANGED_COLOR
  , pattern CHANGED_SHAPE, pattern CHANGED_SCALE, pattern CHANGED_TEXTURE
  , pattern CHANGED_LINK, pattern CHANGED_ALLOWED_DROP, pattern CHANGED_OWNER
  , pattern CHANGED_REGION, pattern CHANGED_TELEPORT, pattern CHANGED_MEDIA
    -- Object details
  , pattern OBJECT_NAME, pattern OBJECT_DESC, pattern OBJECT_POS
  , pattern OBJECT_ROT, pattern OBJECT_VELOCITY, pattern OBJECT_OWNER
  , pattern OBJECT_GROUP, pattern OBJECT_CREATOR
    -- String trim
  , pattern STRING_TRIM_HEAD, pattern STRING_TRIM_TAIL, pattern STRING_TRIM
  ) where

import Data.Int (Int32)
import Data.Word (Word32)
-- Note: Int32/Word32 needed for pattern synonyms

-- Agent info flags (U32)
pattern AGENT_FLYING :: Word32
pattern AGENT_FLYING = 0x0001
pattern AGENT_ATTACHMENTS :: Word32
pattern AGENT_ATTACHMENTS = 0x0002
pattern AGENT_SCRIPTED :: Word32
pattern AGENT_SCRIPTED = 0x0004
pattern AGENT_MOUSELOOK :: Word32
pattern AGENT_MOUSELOOK = 0x0008
pattern AGENT_SITTING :: Word32
pattern AGENT_SITTING = 0x0010
pattern AGENT_ON_OBJECT :: Word32
pattern AGENT_ON_OBJECT = 0x0020
pattern AGENT_AWAY :: Word32
pattern AGENT_AWAY = 0x0040
pattern AGENT_WALKING :: Word32
pattern AGENT_WALKING = 0x0080
pattern AGENT_IN_AIR :: Word32
pattern AGENT_IN_AIR = 0x0100
pattern AGENT_TYPING :: Word32
pattern AGENT_TYPING = 0x0200
pattern AGENT_CROUCHING :: Word32
pattern AGENT_CROUCHING = 0x0400
pattern AGENT_BUSY :: Word32
pattern AGENT_BUSY = 0x0800
pattern AGENT_ALWAYS_RUN :: Word32
pattern AGENT_ALWAYS_RUN = 0x1000
pattern AGENT_AUTOPILOT :: Word32
pattern AGENT_AUTOPILOT = 0x2000

-- Remote data constants (S32)
pattern LSL_REMOTE_DATA_CHANNEL :: Int32
pattern LSL_REMOTE_DATA_CHANNEL = 1
pattern LSL_REMOTE_DATA_REQUEST :: Int32
pattern LSL_REMOTE_DATA_REQUEST = 2
pattern LSL_REMOTE_DATA_REPLY :: Int32
pattern LSL_REMOTE_DATA_REPLY = 3

-- Prim attributes (S32)
pattern LSL_PRIM_TYPE_LEGACY :: Int32
pattern LSL_PRIM_TYPE_LEGACY = 1
pattern LSL_PRIM_MATERIAL :: Int32
pattern LSL_PRIM_MATERIAL = 2
pattern LSL_PRIM_PHYSICS :: Int32
pattern LSL_PRIM_PHYSICS = 3
pattern LSL_PRIM_TEMP_ON_REZ :: Int32
pattern LSL_PRIM_TEMP_ON_REZ = 4
pattern LSL_PRIM_PHANTOM :: Int32
pattern LSL_PRIM_PHANTOM = 5
pattern LSL_PRIM_POSITION :: Int32
pattern LSL_PRIM_POSITION = 6
pattern LSL_PRIM_SIZE :: Int32
pattern LSL_PRIM_SIZE = 7
pattern LSL_PRIM_ROTATION :: Int32
pattern LSL_PRIM_ROTATION = 8
pattern LSL_PRIM_TYPE :: Int32
pattern LSL_PRIM_TYPE = 9
pattern LSL_PRIM_TEXTURE :: Int32
pattern LSL_PRIM_TEXTURE = 17
pattern LSL_PRIM_COLOR :: Int32
pattern LSL_PRIM_COLOR = 18
pattern LSL_PRIM_BUMP_SHINY :: Int32
pattern LSL_PRIM_BUMP_SHINY = 19
pattern LSL_PRIM_FULLBRIGHT :: Int32
pattern LSL_PRIM_FULLBRIGHT = 20
pattern LSL_PRIM_FLEXIBLE :: Int32
pattern LSL_PRIM_FLEXIBLE = 21
pattern LSL_PRIM_TEXGEN :: Int32
pattern LSL_PRIM_TEXGEN = 22
pattern LSL_PRIM_POINT_LIGHT :: Int32
pattern LSL_PRIM_POINT_LIGHT = 23
pattern LSL_PRIM_CAST_SHADOWS :: Int32
pattern LSL_PRIM_CAST_SHADOWS = 24
pattern LSL_PRIM_GLOW :: Int32
pattern LSL_PRIM_GLOW = 25
pattern LSL_PRIM_TEXT :: Int32
pattern LSL_PRIM_TEXT = 26
pattern LSL_PRIM_NAME :: Int32
pattern LSL_PRIM_NAME = 27
pattern LSL_PRIM_DESC :: Int32
pattern LSL_PRIM_DESC = 28
pattern LSL_PRIM_ROT_LOCAL :: Int32
pattern LSL_PRIM_ROT_LOCAL = 29
pattern LSL_PRIM_PHYSICS_SHAPE_TYPE :: Int32
pattern LSL_PRIM_PHYSICS_SHAPE_TYPE = 30
pattern LSL_PRIM_OMEGA :: Int32
pattern LSL_PRIM_OMEGA = 32
pattern LSL_PRIM_POS_LOCAL :: Int32
pattern LSL_PRIM_POS_LOCAL = 33
pattern LSL_PRIM_LINK_TARGET :: Int32
pattern LSL_PRIM_LINK_TARGET = 34
pattern LSL_PRIM_SLICE :: Int32
pattern LSL_PRIM_SLICE = 35

-- Physics shape types (S32)
pattern LSL_PRIM_PHYSICS_SHAPE_PRIM :: Int32
pattern LSL_PRIM_PHYSICS_SHAPE_PRIM = 0
pattern LSL_PRIM_PHYSICS_SHAPE_NONE :: Int32
pattern LSL_PRIM_PHYSICS_SHAPE_NONE = 1
pattern LSL_PRIM_PHYSICS_SHAPE_CONVEX :: Int32
pattern LSL_PRIM_PHYSICS_SHAPE_CONVEX = 2

-- Prim type codes (S32)
pattern LSL_PRIM_TYPE_BOX :: Int32
pattern LSL_PRIM_TYPE_BOX = 0
pattern LSL_PRIM_TYPE_CYLINDER :: Int32
pattern LSL_PRIM_TYPE_CYLINDER = 1
pattern LSL_PRIM_TYPE_PRISM :: Int32
pattern LSL_PRIM_TYPE_PRISM = 2
pattern LSL_PRIM_TYPE_SPHERE :: Int32
pattern LSL_PRIM_TYPE_SPHERE = 3
pattern LSL_PRIM_TYPE_TORUS :: Int32
pattern LSL_PRIM_TYPE_TORUS = 4
pattern LSL_PRIM_TYPE_TUBE :: Int32
pattern LSL_PRIM_TYPE_TUBE = 5
pattern LSL_PRIM_TYPE_RING :: Int32
pattern LSL_PRIM_TYPE_RING = 6
pattern LSL_PRIM_TYPE_SCULPT :: Int32
pattern LSL_PRIM_TYPE_SCULPT = 7

-- Hole types (S32)
pattern LSL_PRIM_HOLE_DEFAULT :: Int32
pattern LSL_PRIM_HOLE_DEFAULT = 0x00
pattern LSL_PRIM_HOLE_CIRCLE :: Int32
pattern LSL_PRIM_HOLE_CIRCLE = 0x10
pattern LSL_PRIM_HOLE_SQUARE :: Int32
pattern LSL_PRIM_HOLE_SQUARE = 0x20
pattern LSL_PRIM_HOLE_TRIANGLE :: Int32
pattern LSL_PRIM_HOLE_TRIANGLE = 0x30

-- Material types (S32)
pattern LSL_PRIM_MATERIAL_STONE :: Int32
pattern LSL_PRIM_MATERIAL_STONE = 0
pattern LSL_PRIM_MATERIAL_METAL :: Int32
pattern LSL_PRIM_MATERIAL_METAL = 1
pattern LSL_PRIM_MATERIAL_GLASS :: Int32
pattern LSL_PRIM_MATERIAL_GLASS = 2
pattern LSL_PRIM_MATERIAL_WOOD :: Int32
pattern LSL_PRIM_MATERIAL_WOOD = 3
pattern LSL_PRIM_MATERIAL_FLESH :: Int32
pattern LSL_PRIM_MATERIAL_FLESH = 4
pattern LSL_PRIM_MATERIAL_PLASTIC :: Int32
pattern LSL_PRIM_MATERIAL_PLASTIC = 5
pattern LSL_PRIM_MATERIAL_RUBBER :: Int32
pattern LSL_PRIM_MATERIAL_RUBBER = 6
pattern LSL_PRIM_MATERIAL_LIGHT :: Int32
pattern LSL_PRIM_MATERIAL_LIGHT = 7

-- Shininess (S32)
pattern LSL_PRIM_SHINY_NONE :: Int32
pattern LSL_PRIM_SHINY_NONE = 0
pattern LSL_PRIM_SHINY_LOW :: Int32
pattern LSL_PRIM_SHINY_LOW = 1
pattern LSL_PRIM_SHINY_MEDIUM :: Int32
pattern LSL_PRIM_SHINY_MEDIUM = 2
pattern LSL_PRIM_SHINY_HIGH :: Int32
pattern LSL_PRIM_SHINY_HIGH = 3

-- TexGen (S32)
pattern LSL_PRIM_TEXGEN_DEFAULT :: Int32
pattern LSL_PRIM_TEXGEN_DEFAULT = 0
pattern LSL_PRIM_TEXGEN_PLANAR :: Int32
pattern LSL_PRIM_TEXGEN_PLANAR = 1

-- Bump map types (S32)
pattern LSL_PRIM_BUMP_NONE :: Int32
pattern LSL_PRIM_BUMP_NONE = 0
pattern LSL_PRIM_BUMP_BRIGHT :: Int32
pattern LSL_PRIM_BUMP_BRIGHT = 1
pattern LSL_PRIM_BUMP_DARK :: Int32
pattern LSL_PRIM_BUMP_DARK = 2
pattern LSL_PRIM_BUMP_WOOD :: Int32
pattern LSL_PRIM_BUMP_WOOD = 3
pattern LSL_PRIM_BUMP_BARK :: Int32
pattern LSL_PRIM_BUMP_BARK = 4
pattern LSL_PRIM_BUMP_BRICKS :: Int32
pattern LSL_PRIM_BUMP_BRICKS = 5
pattern LSL_PRIM_BUMP_CHECKER :: Int32
pattern LSL_PRIM_BUMP_CHECKER = 6
pattern LSL_PRIM_BUMP_CONCRETE :: Int32
pattern LSL_PRIM_BUMP_CONCRETE = 7
pattern LSL_PRIM_BUMP_TILE :: Int32
pattern LSL_PRIM_BUMP_TILE = 8
pattern LSL_PRIM_BUMP_STONE :: Int32
pattern LSL_PRIM_BUMP_STONE = 9
pattern LSL_PRIM_BUMP_DISKS :: Int32
pattern LSL_PRIM_BUMP_DISKS = 10
pattern LSL_PRIM_BUMP_GRAVEL :: Int32
pattern LSL_PRIM_BUMP_GRAVEL = 11
pattern LSL_PRIM_BUMP_BLOBS :: Int32
pattern LSL_PRIM_BUMP_BLOBS = 12
pattern LSL_PRIM_BUMP_SIDING :: Int32
pattern LSL_PRIM_BUMP_SIDING = 13
pattern LSL_PRIM_BUMP_LARGETILE :: Int32
pattern LSL_PRIM_BUMP_LARGETILE = 14
pattern LSL_PRIM_BUMP_STUCCO :: Int32
pattern LSL_PRIM_BUMP_STUCCO = 15
pattern LSL_PRIM_BUMP_SUCTION :: Int32
pattern LSL_PRIM_BUMP_SUCTION = 16
pattern LSL_PRIM_BUMP_WEAVE :: Int32
pattern LSL_PRIM_BUMP_WEAVE = 17

-- Sculpt types (S32)
pattern LSL_PRIM_SCULPT_TYPE_SPHERE :: Int32
pattern LSL_PRIM_SCULPT_TYPE_SPHERE = 1
pattern LSL_PRIM_SCULPT_TYPE_TORUS :: Int32
pattern LSL_PRIM_SCULPT_TYPE_TORUS = 2
pattern LSL_PRIM_SCULPT_TYPE_PLANE :: Int32
pattern LSL_PRIM_SCULPT_TYPE_PLANE = 3
pattern LSL_PRIM_SCULPT_TYPE_CYLINDER :: Int32
pattern LSL_PRIM_SCULPT_TYPE_CYLINDER = 4
pattern LSL_PRIM_SCULPT_TYPE_MASK :: Int32
pattern LSL_PRIM_SCULPT_TYPE_MASK = 7
pattern LSL_PRIM_SCULPT_FLAG_INVERT :: Int32
pattern LSL_PRIM_SCULPT_FLAG_INVERT = 64
pattern LSL_PRIM_SCULPT_FLAG_MIRROR :: Int32
pattern LSL_PRIM_SCULPT_FLAG_MIRROR = 128

-- Link constants (S32)
pattern LSL_ALL_SIDES :: Int32
pattern LSL_ALL_SIDES = -1
pattern LSL_LINK_ROOT :: Int32
pattern LSL_LINK_ROOT = 1
pattern LSL_LINK_FIRST_CHILD :: Int32
pattern LSL_LINK_FIRST_CHILD = 2
pattern LSL_LINK_SET :: Int32
pattern LSL_LINK_SET = -1
pattern LSL_LINK_ALL_OTHERS :: Int32
pattern LSL_LINK_ALL_OTHERS = -2
pattern LSL_LINK_ALL_CHILDREN :: Int32
pattern LSL_LINK_ALL_CHILDREN = -3
pattern LSL_LINK_THIS :: Int32
pattern LSL_LINK_THIS = -4

-- Sell modes (S32)
pattern SELL_NOT :: Int32
pattern SELL_NOT = 0
pattern SELL_ORIGINAL :: Int32
pattern SELL_ORIGINAL = 1
pattern SELL_COPY :: Int32
pattern SELL_COPY = 2
pattern SELL_CONTENTS :: Int32
pattern SELL_CONTENTS = 3

-- Payment constants (S32)
pattern PAY_PRICE_HIDE :: Int32
pattern PAY_PRICE_HIDE = -1
pattern PAY_PRICE_DEFAULT :: Int32
pattern PAY_PRICE_DEFAULT = -2
pattern MAX_PAY_BUTTONS :: Int32
pattern MAX_PAY_BUTTONS = 4

-- Changed event flags (U32)
pattern CHANGED_NONE :: Word32
pattern CHANGED_NONE = 0x0
pattern CHANGED_INVENTORY :: Word32
pattern CHANGED_INVENTORY = 0x001
pattern CHANGED_COLOR :: Word32
pattern CHANGED_COLOR = 0x002
pattern CHANGED_SHAPE :: Word32
pattern CHANGED_SHAPE = 0x004
pattern CHANGED_SCALE :: Word32
pattern CHANGED_SCALE = 0x008
pattern CHANGED_TEXTURE :: Word32
pattern CHANGED_TEXTURE = 0x010
pattern CHANGED_LINK :: Word32
pattern CHANGED_LINK = 0x020
pattern CHANGED_ALLOWED_DROP :: Word32
pattern CHANGED_ALLOWED_DROP = 0x040
pattern CHANGED_OWNER :: Word32
pattern CHANGED_OWNER = 0x080
pattern CHANGED_REGION :: Word32
pattern CHANGED_REGION = 0x100
pattern CHANGED_TELEPORT :: Word32
pattern CHANGED_TELEPORT = 0x200
pattern CHANGED_MEDIA :: Word32
pattern CHANGED_MEDIA = 0x800

-- Object detail query constants (S32)
pattern OBJECT_NAME :: Int32
pattern OBJECT_NAME = 1
pattern OBJECT_DESC :: Int32
pattern OBJECT_DESC = 2
pattern OBJECT_POS :: Int32
pattern OBJECT_POS = 3
pattern OBJECT_ROT :: Int32
pattern OBJECT_ROT = 4
pattern OBJECT_VELOCITY :: Int32
pattern OBJECT_VELOCITY = 5
pattern OBJECT_OWNER :: Int32
pattern OBJECT_OWNER = 6
pattern OBJECT_GROUP :: Int32
pattern OBJECT_GROUP = 7
pattern OBJECT_CREATOR :: Int32
pattern OBJECT_CREATOR = 8

-- String trim constants (S32)
pattern STRING_TRIM_HEAD :: Int32
pattern STRING_TRIM_HEAD = 0x01
pattern STRING_TRIM_TAIL :: Int32
pattern STRING_TRIM_TAIL = 0x02
pattern STRING_TRIM :: Int32
pattern STRING_TRIM = 0x03
