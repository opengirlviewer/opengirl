{-# LANGUAGE PatternSynonyms #-}
-- | Login flags.
-- Replaces llloginflags.h.
module LLMessage.LoginFlags
  ( -- * Login flags
    pattern LOGIN_FLAG_FIRST_LOGIN
  , pattern LOGIN_FLAG_TRIAL
  , pattern LOGIN_FLAG_STIPEND_SINCE_LOGIN
  , pattern LOGIN_FLAG_ENABLED
  , pattern LOGIN_FLAG_PACIFIC_DAYLIGHT_TIME
  , pattern LOGIN_FLAG_GENDERED
    -- * Login kick flags
  , pattern LOGIN_KICK_OK
  , pattern LOGIN_KICK_NO_AGENT
  , pattern LOGIN_KICK_SESSION_MISMATCH
  , pattern LOGIN_KICK_NO_SIMULATOR
  ) where

import Data.Word (Word32)

-- Login flags
pattern LOGIN_FLAG_FIRST_LOGIN :: Word32
pattern LOGIN_FLAG_FIRST_LOGIN = 1

pattern LOGIN_FLAG_TRIAL :: Word32
pattern LOGIN_FLAG_TRIAL = 2

pattern LOGIN_FLAG_STIPEND_SINCE_LOGIN :: Word32
pattern LOGIN_FLAG_STIPEND_SINCE_LOGIN = 4

pattern LOGIN_FLAG_ENABLED :: Word32
pattern LOGIN_FLAG_ENABLED = 8

pattern LOGIN_FLAG_PACIFIC_DAYLIGHT_TIME :: Word32
pattern LOGIN_FLAG_PACIFIC_DAYLIGHT_TIME = 16

pattern LOGIN_FLAG_GENDERED :: Word32
pattern LOGIN_FLAG_GENDERED = 32

-- Login kick flags
pattern LOGIN_KICK_OK :: Word32
pattern LOGIN_KICK_OK = 0x0

pattern LOGIN_KICK_NO_AGENT :: Word32
pattern LOGIN_KICK_NO_AGENT = 1

pattern LOGIN_KICK_SESSION_MISMATCH :: Word32
pattern LOGIN_KICK_SESSION_MISMATCH = 2

pattern LOGIN_KICK_NO_SIMULATOR :: Word32
pattern LOGIN_KICK_NO_SIMULATOR = 4
