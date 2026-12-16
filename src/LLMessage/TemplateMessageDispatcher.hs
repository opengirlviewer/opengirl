-- | Template message dispatcher.
-- Replaces lltemplatemessagedispatcher.h.
module LLMessage.TemplateMessageDispatcher
  ( TemplateMessageDispatcher(..)
  , newTemplateMessageDispatcher
  , tmdDispatch
  ) where

import LLCommon.LLSD (LLSD)

-- | Dispatcher that routes template messages.
data TemplateMessageDispatcher = TemplateMessageDispatcher
  deriving (Show, Eq)

-- | Create a new template message dispatcher.
newTemplateMessageDispatcher :: TemplateMessageDispatcher
newTemplateMessageDispatcher = TemplateMessageDispatcher

-- | Dispatch a message by name. Stub -- returns True if name is non-empty.
tmdDispatch :: TemplateMessageDispatcher -> String -> LLSD -> IO Bool
tmdDispatch _ name _ = pure (not (null name))
