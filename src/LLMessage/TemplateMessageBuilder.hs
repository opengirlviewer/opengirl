-- | Template-based message builder.
-- Replaces lltemplatemessagebuilder.h.
module LLMessage.TemplateMessageBuilder
  ( TemplateMessageBuilder(..)
  , newTemplateMessageBuilder
  , tmbNewMessage
  , tmbNextBlock
  , tmbClearMessage
  , tmbGetMessageName
  , tmbIsBuilt
  , tmbIsClear
  ) where

import Data.IORef
import Data.Int (Int32)

-- | Template-based message builder state.
data TemplateMessageBuilder = TemplateMessageBuilder
  { tmbMsgName     :: !(IORef String)
  , tmbBlockName   :: !(IORef String)
  , tmbBuilt       :: !(IORef Bool)
  , tmbClear_      :: !(IORef Bool)
  , tmbSendTotal   :: !(IORef Int32)
  }

-- | Create a new template message builder.
newTemplateMessageBuilder :: IO TemplateMessageBuilder
newTemplateMessageBuilder = TemplateMessageBuilder
  <$> newIORef ""
  <*> newIORef ""
  <*> newIORef False
  <*> newIORef True
  <*> newIORef 0

-- | Start a new message.
tmbNewMessage :: TemplateMessageBuilder -> String -> IO ()
tmbNewMessage b name = do
  writeIORef (tmbMsgName b) name
  writeIORef (tmbBlockName b) ""
  writeIORef (tmbBuilt b) False
  writeIORef (tmbClear_ b) False
  writeIORef (tmbSendTotal b) 0

-- | Advance to the next block.
tmbNextBlock :: TemplateMessageBuilder -> String -> IO ()
tmbNextBlock b blockName = writeIORef (tmbBlockName b) blockName

-- | Clear the message.
tmbClearMessage :: TemplateMessageBuilder -> IO ()
tmbClearMessage b = do
  writeIORef (tmbMsgName b) ""
  writeIORef (tmbBlockName b) ""
  writeIORef (tmbBuilt b) False
  writeIORef (tmbClear_ b) True
  writeIORef (tmbSendTotal b) 0

-- | Get the current message name.
tmbGetMessageName :: TemplateMessageBuilder -> IO String
tmbGetMessageName = readIORef . tmbMsgName

-- | Check if the message is built.
tmbIsBuilt :: TemplateMessageBuilder -> IO Bool
tmbIsBuilt = readIORef . tmbBuilt

-- | Check if the builder is clear.
tmbIsClear :: TemplateMessageBuilder -> IO Bool
tmbIsClear = readIORef . tmbClear_
