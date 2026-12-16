-- | LLSD-based message builder.
-- Replaces llsdmessagebuilder.h. Builds messages using LLSD representation.
module LLMessage.LLSDMessageBuilder
  ( LLSDMessageBuilder(..)
  , newLLSDMessageBuilder
  , sdmbNewMessage
  , sdmbNextBlock
  , sdmbClearMessage
  , sdmbGetMessageName
  , sdmbIsBuilt
  , sdmbIsClear
  ) where

import Data.IORef
import LLCommon.LLSD (LLSD(..))

-- | LLSD-based message builder state.
data LLSDMessageBuilder = LLSDMessageBuilder
  { sdmbMessage     :: !(IORef LLSD)
  , sdmbMsgName     :: !(IORef String)
  , sdmbBlockName   :: !(IORef String)
  , sdmbBuilt       :: !(IORef Bool)
  , sdmbClear_      :: !(IORef Bool)
  }

-- | Create a new LLSD message builder.
newLLSDMessageBuilder :: IO LLSDMessageBuilder
newLLSDMessageBuilder = LLSDMessageBuilder
  <$> newIORef LLSDUndefined
  <*> newIORef ""
  <*> newIORef ""
  <*> newIORef False
  <*> newIORef True

-- | Start a new message.
sdmbNewMessage :: LLSDMessageBuilder -> String -> IO ()
sdmbNewMessage b name = do
  writeIORef (sdmbMessage b) LLSDUndefined
  writeIORef (sdmbMsgName b) name
  writeIORef (sdmbBlockName b) ""
  writeIORef (sdmbBuilt b) False
  writeIORef (sdmbClear_ b) False

-- | Advance to the next block.
sdmbNextBlock :: LLSDMessageBuilder -> String -> IO ()
sdmbNextBlock b blockName = writeIORef (sdmbBlockName b) blockName

-- | Clear the message.
sdmbClearMessage :: LLSDMessageBuilder -> IO ()
sdmbClearMessage b = do
  writeIORef (sdmbMessage b) LLSDUndefined
  writeIORef (sdmbMsgName b) ""
  writeIORef (sdmbBlockName b) ""
  writeIORef (sdmbBuilt b) False
  writeIORef (sdmbClear_ b) True

-- | Get the message name.
sdmbGetMessageName :: LLSDMessageBuilder -> IO String
sdmbGetMessageName = readIORef . sdmbMsgName

-- | Check if the message is built.
sdmbIsBuilt :: LLSDMessageBuilder -> IO Bool
sdmbIsBuilt = readIORef . sdmbBuilt

-- | Check if the builder is clear.
sdmbIsClear :: LLSDMessageBuilder -> IO Bool
sdmbIsClear = readIORef . sdmbClear_
