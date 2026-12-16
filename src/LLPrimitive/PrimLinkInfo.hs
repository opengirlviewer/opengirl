-- | Prim linking constraints.
-- Replaces llprimlinkinfo.h.
module LLPrimitive.PrimLinkInfo
  ( canLink
  , pattern MAX_OBJECT_SPAN
  , pattern OBJECT_SPAN_BONUS
  , pattern MAX_PRIMS_PER_OBJECT
  ) where

import Data.Word (Word32)

-- | Maximum span of a linked object.
pattern MAX_OBJECT_SPAN :: Float
pattern MAX_OBJECT_SPAN = 54.0

-- | Bonus applied to span calculations.
pattern OBJECT_SPAN_BONUS :: Float
pattern OBJECT_SPAN_BONUS = 2.0

-- | Maximum prims in a single linked object.
pattern MAX_PRIMS_PER_OBJECT :: Word32
pattern MAX_PRIMS_PER_OBJECT = 256

-- | Check if two objects can be linked given their positions and sizes.
-- distance + size1 + size2 must be less than MAX_OBJECT_SPAN + OBJECT_SPAN_BONUS.
canLink :: Float -> Float -> Float -> Bool
canLink distance size1 size2 =
  distance + size1 + size2 <= MAX_OBJECT_SPAN + OBJECT_SPAN_BONUS
