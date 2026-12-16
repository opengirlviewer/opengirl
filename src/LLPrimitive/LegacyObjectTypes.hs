-- | Legacy object type constants.
-- Replaces legacy_object_types.h.
module LLPrimitive.LegacyObjectTypes
  ( pattern LEGACY_PLAYER
  , pattern LEGACY_TREE
  , pattern LEGACY_TREE_NEW
  , pattern LEGACY_GRASS
  , pattern LEGACY_PART_SYS
  , pattern LEGACY_PRIMITIVE_VOLUME
  ) where

import Data.Word (Word8)

pattern LEGACY_PLAYER :: Word8
pattern LEGACY_PLAYER = 0x63  -- 'c'

pattern LEGACY_TREE :: Word8
pattern LEGACY_TREE = 0x54  -- 'T'

pattern LEGACY_TREE_NEW :: Word8
pattern LEGACY_TREE_NEW = 0x52  -- 'R'

pattern LEGACY_GRASS :: Word8
pattern LEGACY_GRASS = 0x64  -- 'd'

pattern LEGACY_PART_SYS :: Word8
pattern LEGACY_PART_SYS = 0x50  -- 'P'

pattern LEGACY_PRIMITIVE_VOLUME :: Word8
pattern LEGACY_PRIMITIVE_VOLUME = 0x76  -- 'v'
