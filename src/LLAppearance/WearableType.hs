-- | Wearable type enum.
-- Replaces llwearabletype.h.
module LLAppearance.WearableType
  ( EWearableType(..)
  , pattern WT_COUNT
  , pattern WT_INVALID
  , pattern MAX_CLOTHING_LAYERS
  ) where

import Data.Word (Word32)
import Data.Int (Int32)

-- | Wearable types.
data EWearableType
  = WT_SHAPE       -- 0
  | WT_SKIN        -- 1
  | WT_HAIR        -- 2
  | WT_EYES        -- 3
  | WT_SHIRT       -- 4
  | WT_PANTS       -- 5
  | WT_SHOES       -- 6
  | WT_SOCKS       -- 7
  | WT_JACKET      -- 8
  | WT_GLOVES      -- 9
  | WT_UNDERSHIRT  -- 10
  | WT_UNDERPANTS  -- 11
  | WT_SKIRT       -- 12
  | WT_ALPHA       -- 13
  | WT_TATTOO      -- 14
  | WT_PHYSICS     -- 15
  | WT_UNIVERSAL   -- 16
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern WT_COUNT :: Int32
pattern WT_COUNT = 17

pattern WT_INVALID :: Int32
pattern WT_INVALID = 255

-- | Maximum clothing layers.
pattern MAX_CLOTHING_LAYERS :: Word32
pattern MAX_CLOTHING_LAYERS = 60
