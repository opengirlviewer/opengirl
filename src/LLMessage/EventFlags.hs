{-# LANGUAGE PatternSynonyms #-}
-- | Event flags.
-- Replaces lleventflags.h.
module LLMessage.EventFlags
  ( pattern EVENT_FLAG_NONE
  , pattern EVENT_FLAG_MATURE
  , pattern EVENT_FLAG_ADULT
  ) where

import Data.Word (Word32)

pattern EVENT_FLAG_NONE :: Word32
pattern EVENT_FLAG_NONE = 0x0000

pattern EVENT_FLAG_MATURE :: Word32
pattern EVENT_FLAG_MATURE = 0x0001

pattern EVENT_FLAG_ADULT :: Word32
pattern EVENT_FLAG_ADULT = 0x0002
