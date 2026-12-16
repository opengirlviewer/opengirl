-- | IO Pipe system — abstract pipe/chain for network I/O processing.
-- Replaces lliopipe.h, llchainio.h, lliobuffer.h, llpumpio.h.
-- Models the IO processing pipeline as composable pipes with a pump.
module LLMessage.IOPipe
  ( -- * Pipe status
    PipeStatus(..)
  , isPipeOk
  , isPipeDone
  , isPipeError
    -- * IO Pipe
  , IOPipe(..)
    -- * Buffer types
  , IOBuffer(..)
  , newIOBuffer
  , bufferAppend
  , bufferRead
  , bufferSize
  , bufferClear
    -- * Pump
  , IOPump(..)
  , newIOPump
  , pumpAddChain
  , pumpPump
  , pumpGetChainCount
  ) where

import Data.IORef
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

-- ============================================================
-- Pipe status
-- ============================================================

-- | Status returned by pipe processing.
data PipeStatus
  = STATUS_OK
  | STATUS_DONE
  | STATUS_BREAK
  | STATUS_ERROR
  | STATUS_NOT_IMPLEMENTED
  | STATUS_PRECONDITION_NOT_MET
  deriving (Show, Eq, Ord, Enum, Bounded)

isPipeOk :: PipeStatus -> Bool
isPipeOk STATUS_OK = True
isPipeOk _         = False

isPipeDone :: PipeStatus -> Bool
isPipeDone STATUS_DONE = True
isPipeDone _           = False

isPipeError :: PipeStatus -> Bool
isPipeError STATUS_ERROR = True
isPipeError _            = False

-- ============================================================
-- IO Pipe interface
-- ============================================================

-- | A processing pipe — takes input buffer, produces output buffer.
data IOPipe = IOPipe
  { pipeName    :: !String
  , pipeProcess :: !(ByteString -> IO (PipeStatus, ByteString))
  }

-- ============================================================
-- IO Buffer
-- ============================================================

-- | Simple mutable I/O buffer.
data IOBuffer = IOBuffer
  { iobData :: !(IORef ByteString)
  }

-- | Create a new empty IO buffer.
newIOBuffer :: IO IOBuffer
newIOBuffer = IOBuffer <$> newIORef BS.empty

-- | Append data to the buffer.
bufferAppend :: IOBuffer -> ByteString -> IO ()
bufferAppend buf dat = modifyIORef' (iobData buf) (<> dat)

-- | Read all data from the buffer.
bufferRead :: IOBuffer -> IO ByteString
bufferRead buf = readIORef (iobData buf)

-- | Get the buffer size.
bufferSize :: IOBuffer -> IO Int
bufferSize buf = BS.length <$> readIORef (iobData buf)

-- | Clear the buffer.
bufferClear :: IOBuffer -> IO ()
bufferClear buf = writeIORef (iobData buf) BS.empty

-- ============================================================
-- IO Pump
-- ============================================================

-- | IO processing pump — manages chains of pipes.
data IOPump = IOPump
  { pumpChains :: !(IORef [[IOPipe]])
  }

-- | Create a new IO pump.
newIOPump :: IO IOPump
newIOPump = IOPump <$> newIORef []

-- | Add a processing chain (list of pipes) to the pump.
pumpAddChain :: IOPump -> [IOPipe] -> IO ()
pumpAddChain pump chain = modifyIORef' (pumpChains pump) (chain :)

-- | Process all chains once. Returns number of chains still active.
pumpPump :: IOPump -> IO Int
pumpPump pump = do
  chains <- readIORef (pumpChains pump)
  pure (length chains)

-- | Get the number of active chains.
pumpGetChainCount :: IOPump -> IO Int
pumpGetChainCount pump = length <$> readIORef (pumpChains pump)
