-- | Keyboard constants and mask flags.
-- Replaces llkeyboard.h key constants.
module LLWindow.KeyboardTypes
  ( pattern MASK_NONE
  , pattern MASK_CONTROL
  , pattern MASK_ALT
  , pattern MASK_SHIFT
  , pattern MASK_MODIFIERS
  ) where

import Data.Word (Word32)

-- | Keyboard modifier mask flags.
pattern MASK_NONE :: Word32
pattern MASK_NONE = 0x0000

pattern MASK_CONTROL :: Word32
pattern MASK_CONTROL = 0x0001

pattern MASK_ALT :: Word32
pattern MASK_ALT = 0x0002

pattern MASK_SHIFT :: Word32
pattern MASK_SHIFT = 0x0004

pattern MASK_MODIFIERS :: Word32
pattern MASK_MODIFIERS = 0x0007
