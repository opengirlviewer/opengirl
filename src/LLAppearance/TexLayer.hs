-- | Texture layer types.
-- Replaces lltexlayer.h, lltexlayerparams.h.
module LLAppearance.TexLayer
  ( ERenderPass(..)
  , EColorOperation(..)
  , pattern MAX_COLOR_VALUES
  ) where

import Data.Int (Int32)

-- | Texture layer render passes.
data ERenderPass
  = RP_COLOR
  | RP_BUMP
  | RP_SHINE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Color operation for texture layer params.
data EColorOperation
  = OP_ADD
  | OP_MULTIPLY
  | OP_BLEND
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Maximum color values in a color param.
pattern MAX_COLOR_VALUES :: Int32
pattern MAX_COLOR_VALUES = 20
