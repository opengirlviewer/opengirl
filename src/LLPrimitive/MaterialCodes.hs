-- | Material type codes.
-- Replaces material_codes.h.
module LLPrimitive.MaterialCodes
  ( pattern LL_MCODE_STONE
  , pattern LL_MCODE_METAL
  , pattern LL_MCODE_GLASS
  , pattern LL_MCODE_WOOD
  , pattern LL_MCODE_FLESH
  , pattern LL_MCODE_PLASTIC
  , pattern LL_MCODE_RUBBER
  , pattern LL_MCODE_LIGHT
  , pattern LL_MCODE_END
  , pattern LL_MCODE_MASK
  ) where

import Data.Word (Word8)

pattern LL_MCODE_STONE :: Word8
pattern LL_MCODE_STONE = 0

pattern LL_MCODE_METAL :: Word8
pattern LL_MCODE_METAL = 1

pattern LL_MCODE_GLASS :: Word8
pattern LL_MCODE_GLASS = 2

pattern LL_MCODE_WOOD :: Word8
pattern LL_MCODE_WOOD = 3

pattern LL_MCODE_FLESH :: Word8
pattern LL_MCODE_FLESH = 4

pattern LL_MCODE_PLASTIC :: Word8
pattern LL_MCODE_PLASTIC = 5

pattern LL_MCODE_RUBBER :: Word8
pattern LL_MCODE_RUBBER = 6

pattern LL_MCODE_LIGHT :: Word8
pattern LL_MCODE_LIGHT = 7

pattern LL_MCODE_END :: Word8
pattern LL_MCODE_END = 8

pattern LL_MCODE_MASK :: Word8
pattern LL_MCODE_MASK = 0x0F
