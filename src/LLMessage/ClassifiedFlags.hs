{-# LANGUAGE PatternSynonyms #-}
-- | Classified listing flags.
-- Replaces llclassifiedflags.h.
module LLMessage.ClassifiedFlags
  ( -- * Classified flags
    pattern CLASSIFIED_FLAG_NONE
  , pattern CLASSIFIED_FLAG_MATURE
  , pattern CLASSIFIED_FLAG_UPDATE_TIME
  , pattern CLASSIFIED_FLAG_AUTO_RENEW
    -- * Query filter flags
  , pattern CLASSIFIED_QUERY_FILTER_MATURE
  , pattern CLASSIFIED_QUERY_INC_PG
  , pattern CLASSIFIED_QUERY_INC_MATURE
  , pattern CLASSIFIED_QUERY_INC_ADULT
  , pattern CLASSIFIED_QUERY_INC_NEW_VIEWER
    -- * Constants
  , pattern MAX_CLASSIFIEDS
    -- * Utility functions
  , packClassifiedFlags
  , isCfMature
  , isCfUpdateTime
  , isCfAutoRenew
  ) where

import Data.Word (Word8)
import Data.Int (Int32)
import Data.Bits ((.&.), (.|.))

-- Classified flags (U8)
pattern CLASSIFIED_FLAG_NONE :: Word8
pattern CLASSIFIED_FLAG_NONE = 1

pattern CLASSIFIED_FLAG_MATURE :: Word8
pattern CLASSIFIED_FLAG_MATURE = 2

pattern CLASSIFIED_FLAG_UPDATE_TIME :: Word8
pattern CLASSIFIED_FLAG_UPDATE_TIME = 16

pattern CLASSIFIED_FLAG_AUTO_RENEW :: Word8
pattern CLASSIFIED_FLAG_AUTO_RENEW = 32

-- Query filter flags
pattern CLASSIFIED_QUERY_FILTER_MATURE :: Word8
pattern CLASSIFIED_QUERY_FILTER_MATURE = 2

pattern CLASSIFIED_QUERY_INC_PG :: Word8
pattern CLASSIFIED_QUERY_INC_PG = 4

pattern CLASSIFIED_QUERY_INC_MATURE :: Word8
pattern CLASSIFIED_QUERY_INC_MATURE = 8

pattern CLASSIFIED_QUERY_INC_ADULT :: Word8
pattern CLASSIFIED_QUERY_INC_ADULT = 64

pattern CLASSIFIED_QUERY_INC_NEW_VIEWER :: Word8
pattern CLASSIFIED_QUERY_INC_NEW_VIEWER = 76  -- 4 + 8 + 64

pattern MAX_CLASSIFIEDS :: Int32
pattern MAX_CLASSIFIEDS = 100

-- | Pack classified flags from booleans.
packClassifiedFlags :: Bool -> Bool -> Bool -> Bool -> Word8
packClassifiedFlags autoRenew isPG isMature isAdult =
  (if autoRenew then CLASSIFIED_FLAG_AUTO_RENEW else 0) .|.
  (if isPG then CLASSIFIED_QUERY_INC_PG else 0) .|.
  (if isMature then CLASSIFIED_FLAG_MATURE else 0) .|.
  (if isAdult then CLASSIFIED_QUERY_INC_ADULT else 0)

isCfMature :: Word8 -> Bool
isCfMature flags = (flags .&. CLASSIFIED_FLAG_MATURE) /= 0

isCfUpdateTime :: Word8 -> Bool
isCfUpdateTime flags = (flags .&. CLASSIFIED_FLAG_UPDATE_TIME) /= 0

isCfAutoRenew :: Word8 -> Bool
isCfAutoRenew flags = (flags .&. CLASSIFIED_FLAG_AUTO_RENEW) /= 0
