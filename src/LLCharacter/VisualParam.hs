-- | Visual parameter types.
-- Replaces llvisualparam.h. Sex enum, param groups.
module LLCharacter.VisualParam
  ( ESex(..)
  , EVisualParamGroup(..)
  , EParamLocation(..)
  , pattern MAX_TRANSMITTED_VISUAL_PARAMS
  ) where

import Data.Int (Int32)

-- | Sex enum for visual params.
data ESex
  = SEX_FEMALE  -- 0x01
  | SEX_MALE    -- 0x02
  | SEX_BOTH    -- 0x03
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Visual parameter groups.
data EVisualParamGroup
  = VISUAL_PARAM_GROUP_TWEAKABLE
  | VISUAL_PARAM_GROUP_ANIMATABLE
  | VISUAL_PARAM_GROUP_TWEAKABLE_NO_TRANSMIT
  | VISUAL_PARAM_GROUP_TRANSMIT_NOT_TWEAKABLE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Parameter location.
data EParamLocation
  = LOC_UNKNOWN
  | LOC_AV_SELF
  | LOC_AV_OTHER
  | LOC_WEARABLE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Maximum transmitted visual params.
pattern MAX_TRANSMITTED_VISUAL_PARAMS :: Int32
pattern MAX_TRANSMITTED_VISUAL_PARAMS = 255
