{-# LANGUAGE PatternSynonyms #-}
-- | Abstract message reader interface.
-- Replaces llmessagereader.h. Typeclass for reading SL protocol messages.
module LLMessage.MessageReader
  ( MessageReader(..)
    -- * Error constants
  , pattern LL_BLOCK_NOT_IN_MESSAGE
  , pattern LL_VARIABLE_NOT_IN_BLOCK
  , pattern LL_MESSAGE_ERROR
  ) where

import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int8, Int16, Int32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import LLCommon.UUID (LLUUID)

-- Error constants for getSize
pattern LL_BLOCK_NOT_IN_MESSAGE :: Int32
pattern LL_BLOCK_NOT_IN_MESSAGE = -1

pattern LL_VARIABLE_NOT_IN_BLOCK :: Int32
pattern LL_VARIABLE_NOT_IN_BLOCK = -2

pattern LL_MESSAGE_ERROR :: Int32
pattern LL_MESSAGE_ERROR = -3

-- | Abstract interface for reading protocol messages.
-- Concrete implementations: template-based and LLSD-based.
class MessageReader a where
  mrGetBinaryData    :: a -> String -> String -> Int32 -> IO ByteString
  mrGetBool          :: a -> String -> String -> Int32 -> IO Bool
  mrGetS8            :: a -> String -> String -> Int32 -> IO Int8
  mrGetU8            :: a -> String -> String -> Int32 -> IO Word8
  mrGetS16           :: a -> String -> String -> Int32 -> IO Int16
  mrGetU16           :: a -> String -> String -> Int32 -> IO Word16
  mrGetS32           :: a -> String -> String -> Int32 -> IO Int32
  mrGetU32           :: a -> String -> String -> Int32 -> IO Word32
  mrGetU64           :: a -> String -> String -> Int32 -> IO Word64
  mrGetF32           :: a -> String -> String -> Int32 -> IO Float
  mrGetF64           :: a -> String -> String -> Int32 -> IO Double
  mrGetString        :: a -> String -> String -> Int32 -> IO String
  mrGetUUID          :: a -> String -> String -> Int32 -> IO LLUUID
  mrGetIPAddr        :: a -> String -> String -> Int32 -> IO Word32
  mrGetIPPort        :: a -> String -> String -> Int32 -> IO Word16
  mrGetNumberOfBlocks :: a -> String -> IO Int32
  mrGetSize          :: a -> String -> String -> IO Int32
  mrClearMessage     :: a -> IO ()
  mrGetMessageName   :: a -> IO String
  mrGetMessageSize   :: a -> IO Int32
