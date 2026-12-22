-- | seal-gcmsiv-selftest (lane-DEVTOOLS, SEAL gate (b), 2026-12-13): crypton's AES-256-GCM-SIV
-- (Crypto.Cipher.AESGCMSIV, crypton 1.1.3 per tools/remote_build_freeze.txt) against RFC 8452 Appendix C.2
-- known-answer vectors.
--
-- The vector hex below is GENERATED from rfc8452_c2_vectors.txt (sha8 58a52cbb), which awk pulled verbatim out of
-- https://www.rfc-editor.org/rfc/rfc8452.txt (vector1 = text line 1987, vector2 = text line 2178), with every
-- length checked against the RFC's own "(N bytes)" headers. Nothing in the table was typed by hand.
-- The Suite's pyca/cryptography 51.0.1 ran the same file (PASS 2/2), so both ends of a sealed capture agree on
-- the same published answers.
--
-- Per vector, three checks:
--   encrypt  : ciphertext || tag == the RFC result;
--   decrypt  : the RFC result decrypts to the RFC plaintext;
--   tamper   : the RFC result with its last tag byte flipped decrypts to Nothing.
-- Exit 0 + "SEAL-GCMSIV-SELFTEST PASS 2/2" = PASS.
-- NEG (--neg-wrong-result): flips the last byte of every expected result, so all three checks must fail;
-- prints "SEAL-GCMSIV-SELFTEST FAIL ..." and exits 1. A checker that cannot fail proves nothing.
module Main (main) where

import qualified Crypto.Cipher.AESGCMSIV as SIV
import Crypto.Cipher.AES (AES256)
import Crypto.Cipher.Types (AuthTag (..), cipherInit)
import Crypto.Error (CryptoFailable (..))
import Data.Bits (xor)
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isHexDigit)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, stdout)

data Vec = Vec
  { vName   :: String
  , vKey    :: String
  , vNonce  :: String
  , vAad    :: String
  , vPt     :: String
  , vResult :: String
  }

-- Generated from rfc8452_c2_vectors.txt (sha8 58a52cbb); do not edit by hand.
vectors :: [Vec]
vectors =
  [ Vec "vector1"
      "0100000000000000000000000000000000000000000000000000000000000000"
      "030000000000000000000000"
      "010000000000000000000000000000000200"
      "0300000000000000000000000000000004000000"
      "43dd0163cdb48f9fe3212bf61b201976067f342bb879ad976d8242acc188ab59cabfe307"
  , Vec "vector2"
      "b18853f68d833640e42a3c02c25b64869e146d7b233987bddfc240871d7576f7"
      "028ec6eb5ea7e298342a94d4"
      "9c2159058b1f0fe91433a5bdc20e214eab7fecef4454a10ef0657df21ac7"
      "b202b370ef9768ec6561c4fe6b7e7296fa85"
      "857e16a64915a787637687db4a9519635cdd454fc2a154fea91f8363a39fec7d0a49"
  ]

-- | Hex to bytes. An odd length or a non-hex character is a broken table: 'checkTable' refuses it first.
unhex :: String -> BS.ByteString
unhex = BS.pack . go
  where
    go (a : b : rest) = fromIntegral (digitToInt a * 16 + digitToInt b) : go rest
    go _ = []

checkTable :: Vec -> Bool
checkTable v = all ok [vKey v, vNonce v, vAad v, vPt v, vResult v]
            && length (vKey v) == 64 && length (vNonce v) == 24
            && length (vResult v) == length (vPt v) + 32
  where ok s = even (length s) && all isHexDigit s

flipLast :: BS.ByteString -> BS.ByteString
flipLast bs
  | BS.null bs = bs
  | otherwise  = BS.snoc (BS.init bs) (BS.last bs `xor` 1)

checkVec :: Bool -> Vec -> IO Bool
checkVec neg v
  | not (checkTable v) = putStrLn (vName v ++ " TABLE-BROKEN") >> pure False
  | otherwise =
      case (cipherInit (unhex (vKey v)) :: CryptoFailable AES256, SIV.nonce (unhex (vNonce v))) of
        (CryptoPassed aes, CryptoPassed n) -> do
          let pt      = unhex (vPt v)
              aad     = unhex (vAad v)
              expect0 = unhex (vResult v)
              expect  = if neg then flipLast expect0 else expect0
              (AuthTag tagB, ct) = SIV.encrypt aes n aad pt :: (AuthTag, BS.ByteString)
              got     = BS.append ct (BA.convert tagB)
              encOk   = got == expect
              (ctE, tagE) = BS.splitAt (BS.length expect - 16) expect
              decOk   = SIV.decrypt aes n aad ctE (AuthTag (BA.convert tagE)) == Just pt
              tamperOk = SIV.decrypt aes n aad ctE (AuthTag (BA.convert (flipLast tagE)))
                           == (Nothing :: Maybe BS.ByteString)
          putStrLn (vName v ++ " encrypt=" ++ okS encOk ++ " decrypt=" ++ okS decOk ++ " tamper=" ++ okS tamperOk
                    ++ " ptBytes=" ++ show (BS.length pt) ++ " aadBytes=" ++ show (BS.length aad))
          pure (encOk && decOk && tamperOk)
        _ -> putStrLn (vName v ++ " INIT-FAIL") >> pure False
  where okS b = if b then "ok" else "FAIL"

main :: IO ()
main = do
  args <- getArgs
  let neg = "--neg-wrong-result" `elem` args
  rs <- mapM (checkVec neg) vectors
  let nPass = length (filter id rs)
      nAll  = length rs
  if nAll > 0 && nPass == nAll
    then putStrLn ("SEAL-GCMSIV-SELFTEST PASS " ++ show nPass ++ "/" ++ show nAll) >> hFlush stdout
    else do
      putStrLn ("SEAL-GCMSIV-SELFTEST FAIL " ++ show nPass ++ "/" ++ show nAll ++ (if neg then " (NEG --neg-wrong-result)" else ""))
      hFlush stdout
      exitWith (ExitFailure 1)
