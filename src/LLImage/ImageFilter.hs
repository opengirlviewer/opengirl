-- | Image filter types.
-- Replaces llimagefilter.h.
module LLImage.ImageFilter
  ( EStencilBlendMode(..)
  , EStencilShape(..)
  , EScreenMode(..)
  ) where

-- | Stencil blend modes.
data EStencilBlendMode
  = STENCIL_BLEND_MODE_BLEND
  | STENCIL_BLEND_MODE_ADD
  | STENCIL_BLEND_MODE_ABACK
  | STENCIL_BLEND_MODE_FADE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Stencil shapes.
data EStencilShape
  = STENCIL_SHAPE_UNIFORM
  | STENCIL_SHAPE_GRADIENT
  | STENCIL_SHAPE_VIGNETTE
  | STENCIL_SHAPE_SCAN_LINES
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Screen modes.
data EScreenMode
  = SCREEN_MODE_2DSINE
  | SCREEN_MODE_LINE
  deriving (Show, Eq, Ord, Enum, Bounded)
