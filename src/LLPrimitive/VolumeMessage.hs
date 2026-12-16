-- | Volume parameter serialization.
-- Replaces llvolumemessage.h. Stub for volume pack/unpack.
module LLPrimitive.VolumeMessage
  ( constrainProfileParam
  , constrainPathParam
  ) where

-- | Constrain a profile parameter to valid range [0,1].
constrainProfileParam :: Float -> Float
constrainProfileParam = max 0.0 . min 1.0

-- | Constrain a path parameter to valid range [-1,1].
constrainPathParam :: Float -> Float
constrainPathParam = max (-1.0) . min 1.0
