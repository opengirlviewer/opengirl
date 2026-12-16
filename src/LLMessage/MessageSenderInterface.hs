-- | Message sender interface.
-- Replaces llmessagesenderinterface.h.
module LLMessage.MessageSenderInterface
  ( MessageSender(..)
  ) where

import Data.Int (Int32)
import LLMessage.Host (LLHost)
import LLMessage.StoredMessage (StoredMessage)

-- | Abstract message sender interface.
class MessageSender a where
  msSendMessage :: a -> LLHost -> StoredMessage -> IO Int32
