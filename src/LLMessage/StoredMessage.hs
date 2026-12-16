-- | Stored message wrapper for async message sending.
-- Replaces llstoredmessage.h.
module LLMessage.StoredMessage
  ( StoredMessage(..)
  , newStoredMessage
  ) where

import LLCommon.LLSD (LLSD)

-- | A stored message — wraps a message name and LLSD payload for deferred sending.
data StoredMessage = StoredMessage
  { smName    :: !String
  , smMessage :: !LLSD
  } deriving (Show, Eq)

-- | Create a new stored message.
newStoredMessage :: String -> LLSD -> StoredMessage
newStoredMessage = StoredMessage
