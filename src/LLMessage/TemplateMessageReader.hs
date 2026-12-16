-- | Template-based message reader.
-- Replaces lltemplatemessagereader.h.
module LLMessage.TemplateMessageReader
  ( TemplateMessageReader(..)
  , newTemplateMessageReader
  , tmrGetMessageName
  , tmrGetMessageSize
  , tmrClearMessage
  , tmrIsTrusted
  ) where

import Data.IORef
import Data.Int (Int32)

-- | Template-based message reader state.
data TemplateMessageReader = TemplateMessageReader
  { tmrMsgName    :: !(IORef String)
  , tmrReceiveSize :: !(IORef Int32)
  , tmrTrusted    :: !(IORef Bool)
  }

-- | Create a new template message reader.
newTemplateMessageReader :: IO TemplateMessageReader
newTemplateMessageReader = TemplateMessageReader
  <$> newIORef ""
  <*> newIORef 0
  <*> newIORef False

-- | Get the message name.
tmrGetMessageName :: TemplateMessageReader -> IO String
tmrGetMessageName = readIORef . tmrMsgName

-- | Get the received message size.
tmrGetMessageSize :: TemplateMessageReader -> IO Int32
tmrGetMessageSize = readIORef . tmrReceiveSize

-- | Clear the reader state.
tmrClearMessage :: TemplateMessageReader -> IO ()
tmrClearMessage r = do
  writeIORef (tmrMsgName r) ""
  writeIORef (tmrReceiveSize r) 0
  writeIORef (tmrTrusted r) False

-- | Check if the current message is trusted.
tmrIsTrusted :: TemplateMessageReader -> IO Bool
tmrIsTrusted = readIORef . tmrTrusted
