-- | Keyframe animation constants and types.
-- Replaces llkeyframemotion.h.
module LLCharacter.KeyframeMotion
  ( AssetStatus(..)
  , InterpolationType(..)
  , pattern MIN_REQUIRED_PIXEL_AREA_KEYFRAME
  , pattern MAX_CHAIN_LENGTH
  , pattern KEYFRAME_MOTION_VERSION
  , pattern KEYFRAME_MOTION_SUBVERSION
  ) where

import Data.Int (Int32)

-- | Animation asset load status.
data AssetStatus
  = ASSET_LOADED
  | ASSET_FETCHED
  | ASSET_NEEDS_FETCH
  | ASSET_FETCH_FAILED
  | ASSET_UNDEFINED
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Keyframe interpolation type.
data InterpolationType
  = IT_STEP
  | IT_LINEAR
  | IT_SPLINE
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern MIN_REQUIRED_PIXEL_AREA_KEYFRAME :: Float
pattern MIN_REQUIRED_PIXEL_AREA_KEYFRAME = 40.0

pattern MAX_CHAIN_LENGTH :: Int32
pattern MAX_CHAIN_LENGTH = 4

pattern KEYFRAME_MOTION_VERSION :: Int32
pattern KEYFRAME_MOTION_VERSION = 1

pattern KEYFRAME_MOTION_SUBVERSION :: Int32
pattern KEYFRAME_MOTION_SUBVERSION = 0
