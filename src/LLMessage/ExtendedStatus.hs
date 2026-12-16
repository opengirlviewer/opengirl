{-# LANGUAGE PatternSynonyms #-}
-- | Extended status codes.
-- Replaces llextendedstatus.h. Status codes with provider group bits.
module LLMessage.ExtendedStatus
  ( -- * Provider group bits
    pattern LLEXT_CURL_RESULT
  , pattern LLEXT_RES_RESULT
  , pattern LLEXT_CACHE_RESULT
    -- * Common status codes
  , pattern LLEXT_NONE
  , pattern LLEXT_NULL_UUID
  , pattern LLEXT_NO_UPSTREAM
  , pattern LLEXT_REQUEST_DROPPED
  , pattern LLEXT_NONEXISTENT_FILE
  , pattern LLEXT_BLOCKED_FILE
    -- * Cache status codes
  , pattern LLEXT_CACHE_CACHED
  , pattern LLEXT_CACHE_CORRUPT
  ) where

import Data.Word (Word32)

-- Provider group bits (top 2 bits)
pattern LLEXT_CURL_RESULT :: Word32
pattern LLEXT_CURL_RESULT = 0x40000000

pattern LLEXT_RES_RESULT :: Word32
pattern LLEXT_RES_RESULT = 0x80000000

pattern LLEXT_CACHE_RESULT :: Word32
pattern LLEXT_CACHE_RESULT = 0xC0000000

-- Common status codes
pattern LLEXT_NONE :: Word32
pattern LLEXT_NONE = 0x00000

pattern LLEXT_NULL_UUID :: Word32
pattern LLEXT_NULL_UUID = 0x10001

pattern LLEXT_NO_UPSTREAM :: Word32
pattern LLEXT_NO_UPSTREAM = 0x10002

pattern LLEXT_REQUEST_DROPPED :: Word32
pattern LLEXT_REQUEST_DROPPED = 0x10003

pattern LLEXT_NONEXISTENT_FILE :: Word32
pattern LLEXT_NONEXISTENT_FILE = 0x10004

pattern LLEXT_BLOCKED_FILE :: Word32
pattern LLEXT_BLOCKED_FILE = 0x10005

-- Cache status codes
pattern LLEXT_CACHE_CACHED :: Word32
pattern LLEXT_CACHE_CACHED = 0xC0000001

pattern LLEXT_CACHE_CORRUPT :: Word32
pattern LLEXT_CACHE_CORRUPT = 0xC0000002
