-- | LLSD-based message reader.
-- Replaces llsdmessagereader.h. Reads messages from LLSD representation.
module LLMessage.LLSDMessageReader
  ( LLSDMessageReader(..)
  , newLLSDMessageReader
  , sdmrSetMessage
  , sdmrGetMessageName
  , sdmrClearMessage
  ) where

import Data.IORef
import LLCommon.LLSD (LLSD(..))

-- | LLSD-based message reader state.
data LLSDMessageReader = LLSDMessageReader
  { sdmrMessage  :: !(IORef LLSD)
  , sdmrMsgName  :: !(IORef String)
  }

-- | Create a new LLSD message reader.
newLLSDMessageReader :: IO LLSDMessageReader
newLLSDMessageReader = LLSDMessageReader
  <$> newIORef LLSDUndefined
  <*> newIORef ""

-- | Set the message to read.
sdmrSetMessage :: LLSDMessageReader -> String -> LLSD -> IO ()
sdmrSetMessage r name msg = do
  writeIORef (sdmrMsgName r) name
  writeIORef (sdmrMessage r) msg

-- | Get the message name.
sdmrGetMessageName :: LLSDMessageReader -> IO String
sdmrGetMessageName = readIORef . sdmrMsgName

-- | Clear the reader state.
sdmrClearMessage :: LLSDMessageReader -> IO ()
sdmrClearMessage r = do
  writeIORef (sdmrMessage r) LLSDUndefined
  writeIORef (sdmrMsgName r) ""
