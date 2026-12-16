-- | Blowfish cipher stub.
-- Replaces llblowfishcipher.h. The actual cipher uses OpenSSL in C++;
-- here we define the interface for type-checking and future implementation.
module LLMessage.BlowfishCipher
  ( BlowfishCipher(..)
  , newBlowfishCipher
  , bfRequiredEncryptionSpace
  ) where

import qualified Data.ByteString as BS
import Data.Word (Word32)

-- | Blowfish cipher with secret key.
data BlowfishCipher = BlowfishCipher
  { bfSecret :: !BS.ByteString  -- up to 56 bytes per spec
  } deriving (Show, Eq)

-- | Create a new Blowfish cipher with the given secret.
newBlowfishCipher :: BS.ByteString -> BlowfishCipher
newBlowfishCipher = BlowfishCipher

-- | Calculate required encryption space (8-byte block alignment).
bfRequiredEncryptionSpace :: Word32 -> Word32
bfRequiredEncryptionSpace srcLen =
  let remainder = srcLen `mod` 8
  in if remainder == 0 then srcLen else srcLen + (8 - remainder)
