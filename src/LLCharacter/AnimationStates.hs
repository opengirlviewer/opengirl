-- | Animation state constants.
-- Replaces llanimationstates.h.
module LLCharacter.AnimationStates
  ( pattern MAX_CONCURRENT_ANIMS
  ) where

import Data.Int (Int32)

-- | Maximum concurrent animations.
pattern MAX_CONCURRENT_ANIMS :: Int32
pattern MAX_CONCURRENT_ANIMS = 16
