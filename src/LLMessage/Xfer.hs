{-# LANGUAGE PatternSynonyms #-}
-- | Base xfer (file transfer) types.
-- Replaces llxfer.h. Base class for file transfer sessions.
module LLMessage.Xfer
  ( -- * Types
    XferID
  , XferStatus(..)
    -- * Constants
  , pattern LL_XFER_LARGE_PAYLOAD
    -- * Error codes
  , pattern LL_ERR_FILE_EMPTY
  , pattern LL_ERR_FILE_NOT_FOUND
  , pattern LL_ERR_CANNOT_OPEN_FILE
  , pattern LL_ERR_EOF
    -- * Xfer record
  , XferData(..)
  , newXferData
  ) where

import Data.Word (Word64, Word32)
import Data.Int (Int32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import LLMessage.Host (LLHost, nullHost)

-- | Xfer session ID.
type XferID = Word64

-- | Xfer status.
data XferStatus
  = XFER_Uninitialized
  | XFER_Registered
  | XFER_Pending
  | XFER_InProgress
  | XFER_Complete
  | XFER_Aborted
  | XFER_None
  deriving (Show, Eq, Ord, Enum, Bounded)

-- Constants
pattern LL_XFER_LARGE_PAYLOAD :: Int32
pattern LL_XFER_LARGE_PAYLOAD = 7680

-- Error codes
pattern LL_ERR_FILE_EMPTY :: Int32
pattern LL_ERR_FILE_EMPTY = -44

pattern LL_ERR_FILE_NOT_FOUND :: Int32
pattern LL_ERR_FILE_NOT_FOUND = -43

pattern LL_ERR_CANNOT_OPEN_FILE :: Int32
pattern LL_ERR_CANNOT_OPEN_FILE = -42

pattern LL_ERR_EOF :: Int32
pattern LL_ERR_EOF = -39

-- | Base xfer data record.
data XferData = XferData
  { xdID           :: !XferID
  , xdHost         :: !LLHost
  , xdStatus       :: !XferStatus
  , xdFilePath     :: !String
  , xdDeleteOnCompletion :: !Bool
  , xdBufferSize   :: !Int32
  , xdBuffer       :: !ByteString
  , xdPacketNum    :: !Word32
  , xdXferSize     :: !Int32
  } deriving (Show, Eq)

-- | Create a new xfer data record.
newXferData :: XferID -> XferData
newXferData xid = XferData
  { xdID = xid
  , xdHost = nullHost
  , xdStatus = XFER_Uninitialized
  , xdFilePath = ""
  , xdDeleteOnCompletion = False
  , xdBufferSize = 0
  , xdBuffer = BS.empty
  , xdPacketNum = 0
  , xdXferSize = 0
  }
