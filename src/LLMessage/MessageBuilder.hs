-- | Abstract message builder interface.
-- Replaces llmessagebuilder.h. Typeclass for building SL protocol messages.
module LLMessage.MessageBuilder
  ( MessageBuilder(..)
  ) where

import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int8, Int16, Int32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import LLCommon.UUID (LLUUID)

-- | Abstract interface for building protocol messages.
-- Concrete implementations: template-based and LLSD-based.
class MessageBuilder a where
  mbNewMessage    :: a -> String -> IO ()
  mbNextBlock     :: a -> String -> IO ()
  mbRemoveLastBlock :: a -> IO Bool
  mbAddBinaryData :: a -> String -> ByteString -> IO ()
  mbAddBool       :: a -> String -> Bool -> IO ()
  mbAddS8         :: a -> String -> Int8 -> IO ()
  mbAddU8         :: a -> String -> Word8 -> IO ()
  mbAddS16        :: a -> String -> Int16 -> IO ()
  mbAddU16        :: a -> String -> Word16 -> IO ()
  mbAddS32        :: a -> String -> Int32 -> IO ()
  mbAddU32        :: a -> String -> Word32 -> IO ()
  mbAddU64        :: a -> String -> Word64 -> IO ()
  mbAddF32        :: a -> String -> Float -> IO ()
  mbAddF64        :: a -> String -> Double -> IO ()
  mbAddString     :: a -> String -> String -> IO ()
  mbAddUUID       :: a -> String -> LLUUID -> IO ()
  mbAddIPAddr     :: a -> String -> Word32 -> IO ()
  mbAddIPPort     :: a -> String -> Word16 -> IO ()
  mbIsMessageFull :: a -> String -> IO Bool
  mbGetMessageSize :: a -> IO Int32
  mbIsBuilt       :: a -> IO Bool
  mbIsClear       :: a -> IO Bool
  mbBuildMessage  :: a -> IO ByteString
  mbClearMessage  :: a -> IO ()
  mbGetMessageName :: a -> IO String
