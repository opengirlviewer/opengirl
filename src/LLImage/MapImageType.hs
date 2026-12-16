-- | Map image type enum.
-- Replaces llmapimagetype.h.
module LLImage.MapImageType
  ( EMapImageType(..)
  ) where

-- | Map image types.
data EMapImageType
  = MIT_TERRAIN
  | MIT_POPULAR
  | MIT_OBJECTS
  | MIT_OBJECTS_FOR_SALE
  | MIT_LAND_TO_BUY
  | MIT_OBJECT_NEW
  | MIT_EOF
  deriving (Show, Eq, Ord, Enum, Bounded)
