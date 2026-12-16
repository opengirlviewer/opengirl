-- | Threaded file system operations.
-- Replaces lllfsthread.h. File operation types and request tracking.
module LLFilesystem.LFSThread
  ( LFSOperation(..)
  , LFSRequest(..)
  , newLFSRequest
  , LFSRequestState(..)
  ) where

import Data.Word (Word64)

-- | File operation types.
data LFSOperation
  = FILE_READ
  | FILE_WRITE
  | FILE_RENAME
  | FILE_REMOVE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Request state.
data LFSRequestState
  = LFS_PENDING
  | LFS_RUNNING
  | LFS_COMPLETE
  | LFS_FAILED
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | File system operation request.
data LFSRequest = LFSRequest
  { lfsHandle    :: !Word64
  , lfsOperation :: !LFSOperation
  , lfsFilename  :: !String
  , lfsOffset    :: !Int
  , lfsBytes     :: !Int
  , lfsBytesRead :: !Int
  , lfsState     :: !LFSRequestState
  } deriving (Show, Eq)

-- | Create a new file operation request.
newLFSRequest :: Word64 -> LFSOperation -> String -> Int -> Int -> LFSRequest
newLFSRequest handle op filename offset bytes = LFSRequest
  { lfsHandle    = handle
  , lfsOperation = op
  , lfsFilename  = filename
  , lfsOffset    = offset
  , lfsBytes     = bytes
  , lfsBytesRead = 0
  , lfsState     = LFS_PENDING
  }
