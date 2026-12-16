-- | LLCipher replacement — cipher interface and implementations.
-- Replaces llcipher.h, llnullcipher.h, llblowfishcipher.h.
-- Provides a cipher typeclass and concrete implementations.
module LLMessage.Cipher
  ( -- * Cipher class
    Cipher(..)
    -- * Null cipher (no-op)
  , NullCipher(..)
    -- * Simple XOR cipher
  , SimpleCipher(..)
  , newSimpleCipher
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits (xor)

-- | Cipher interface — encrypt and decrypt operations.
class Cipher a where
  cipherEncrypt :: a -> ByteString -> ByteString
  cipherDecrypt :: a -> ByteString -> ByteString
  cipherRequiredEncryptionSpace :: a -> Int -> Int

-- | Null cipher — passes data through unchanged.
data NullCipher = NullCipher deriving (Show, Eq)

instance Cipher NullCipher where
  cipherEncrypt _ = id
  cipherDecrypt _ = id
  cipherRequiredEncryptionSpace _ n = n

-- | Simple XOR-based cipher (wraps key for repeating XOR).
data SimpleCipher = SimpleCipher
  { scKey :: !ByteString
  } deriving (Show, Eq)

-- | Create a simple XOR cipher with the given key.
newSimpleCipher :: ByteString -> SimpleCipher
newSimpleCipher = SimpleCipher

instance Cipher SimpleCipher where
  cipherEncrypt (SimpleCipher key) dat
    | BS.null key = dat
    | otherwise   = BS.pack $ zipWith xor (BS.unpack dat) (cycle (BS.unpack key))
  cipherDecrypt = cipherEncrypt  -- XOR is self-inverse
  cipherRequiredEncryptionSpace _ n = n
