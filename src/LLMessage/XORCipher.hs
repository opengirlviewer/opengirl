-- | LLXORCipher replacement — simple XOR encryption.
-- Used for password/credential encryption in the viewer.
module LLMessage.XORCipher
  ( xorEncrypt
  , xorDecrypt
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits (xor)

-- | XOR-encrypt data with a key. Key is cycled if shorter than data.
xorEncrypt :: ByteString -> ByteString -> ByteString
xorEncrypt key dat
  | BS.null key = dat
  | otherwise = BS.pack $ zipWith xor (BS.unpack dat) (cycle (BS.unpack key))

-- | XOR-decrypt data with a key. XOR is self-inverse, so decrypt = encrypt.
xorDecrypt :: ByteString -> ByteString -> ByteString
xorDecrypt = xorEncrypt
