{-# LANGUAGE CPP #-}
-- | Viewer.CaptureSeal -- [SEAL] recorded asset bodies are encrypted to the recording PC and
-- Windows user (owner ruling 2026-12-13 14:47 "SEALED RECORDINGS"; SEAL_SPEC r2).
--
-- ONE definition of the sealed format, shared by the writer (Viewer.NetworkCapture, the
-- record-end bundle in Viewer.AssetVacuum) and the replay reader (Viewer.ReplayAssets).
-- Nothing else in the viewer does seal crypto.
--
-- == Format (SEAL_SPEC r2; the Suite readers tools/nrpcap_list.py + nrpcap_avatar_audit.py
-- read the lengths, never the bytes)
--
-- * Cipher: AES-256-GCM-SIV (RFC 8452), crypton 1.1.3 "Crypto.Cipher.AESGCMSIV". Nonce 12
--   random bytes per body; tag 16 bytes. GCM-SIV derives per-nonce keys itself, so a
--   lifetime key with random nonces needs no per-file salt (header byte 25 bit2 stays 0).
-- * Key: 32 random bytes per Windows user, at @%LOCALAPPDATA%\\OpenGirl\\capture_seal.key@,
--   stored as a DPAPI CurrentUser blob ("Viewer.Dpapi", 'FieldCaptureSeal'), plaintext =
--   64 lower-case hex chars. Only the writer creates it; replay never does.
-- * Fingerprint: the first 4 bytes of HMAC-SHA256(key, @"babygirl-capture-seal/v1\\0fp"@).
--   It only speeds up "not my key"; the AEAD tag is the real check.
-- * Capture file header (32 B): byte 24 = privacy (unchanged), byte 25 = seal flags
--   (bit0 asset bodies sealed, bit1 vacuum bundle sealed), bytes 26-29 = fingerprint,
--   bytes 30-31 = 0. The version u32 at byte 8 stays 1.
-- * HTTP_RESP record (tag 0x03): layout unchanged. A sealed body = nonce(12) || ct || tag(16)
--   and its content type gains the parameter @"; x-bg-sealed=1"@.
--   AAD = @"BGSEAL1\\0"@ || reqId u32 LE || status u16 LE || fingerprint(4).
--   (r1 also had the record seq in the AAD; r2 drops it: replay keeps reqId + status, not seq.)
-- * Bundle entry: its own file @<uuid>.<ext>.bgs@ (ext = the clear name's ext) =
--   @"BGSEAL1\\0"@ || fingerprint(4) || nonce(12) || ct || tag(16).
--   AAD = @"BGSEAL1B"@ || ext (ASCII) || 0x00 || uuid (36 ASCII).
--
-- == Failure rules
--
-- * Writer: no key (cannot create or unwrap) = the capture is NOT opened. Never clear bodies.
-- * Reader: no key / fingerprint mismatch / tag failure / malformed = the body is ABSENT
--   ('Left'); ciphertext is never served.
--
-- == Honest limit
--
-- Anyone signed in as the recording Windows user can decrypt. This protects recordings at
-- rest and in transit to other machines; it is not DRM.
--
-- PIN class: FREE (strict ByteString in, strict ByteString out; the key cache is one MVar
-- read). Writer calls run on the HTTP threads inside the capture write lock; reader calls at
-- serve time on the fetch threads. Neither is a frame node.
module Viewer.CaptureSeal
  ( -- * Key
    SealKey
  , SealErr(..)
  , sealKeyFingerprint
  , sealKeyPath
  , loadOrCreateSealKey
  , loadSealKey
    -- * test seams (capture-seal-selftest)
  , loadSealKeyAt
  , loadOrCreateSealKeyAt
  , storeNewKeyAt
  , cachedSealKey
  , setWriterSealKey
  , writerSealKey
  , markLoadedBundleSealed
  , loadedBundleSealed
  , sealKeyFromBytes
    -- * Header (capture file bytes 25-31)
  , sealFlagBodies
  , sealFlagBundle
  , sealHeaderTail
  , sealHeader
    -- * HTTP_RESP bodies
  , sealedCtypeMarker
  , isSealedCtype
  , markSealedCtype
  , stripSealedCtype
  , sealOverhead
  , sealHttpBody
  , sealHttpBodyWithNonce
  , openHttpBody
    -- * Bundle entries
  , bundleSealedSuffix
  , bundleMagic
  , sealBundleBody
  , sealBundleBodyWithNonce
  , openBundleBody
  ) where

import Control.Concurrent.MVar (MVar, newMVar, modifyMVar)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Control.Exception (SomeException, try, evaluate)
import Crypto.Cipher.AES (AES256)
import qualified Crypto.Cipher.AESGCMSIV as SIV
import Crypto.Cipher.Types (AuthTag(..), cipherInit)
import Crypto.Error (CryptoFailable(..))
import Crypto.Hash.Algorithms (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Crypto.Random (getRandomBytes)
import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Char (isHexDigit, digitToInt, intToDigit, toLower)
import qualified Data.Text as T
import Data.Word (Word8, Word16, Word32)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>), takeDirectory)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.DevRoot (userBaseDir)
#if defined(mingw32_HOST_OS)
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt(..))
#endif
import qualified Viewer.Dpapi as Dpapi

-- ============================================================
-- Key
-- ============================================================

-- | An opened seal key: the AES-256 schedule + its 4-byte fingerprint.
data SealKey = SealKey
  { skAes :: !AES256
  , skFp  :: !BS.ByteString
  }

-- | Why a sealed body could not be opened (reader) or a key not had (writer / reader).
data SealErr
  = SealNoKey   -- ^ no key file, or it does not unwrap for this Windows user
  | SealFp      -- ^ the body / file carries another key's fingerprint
  | SealTag     -- ^ the AEAD tag failed (wrong key, moved or altered bytes)
  | SealShort   -- ^ malformed: shorter than its own framing, or a bundle file without the magic
  deriving (Eq, Show)

{-# INLINE sealKeyFingerprint #-}
-- | The key's 4-byte fingerprint (header bytes 26-29, every bundle entry).
sealKeyFingerprint :: SealKey -> BS.ByteString
sealKeyFingerprint = skFp

{-# INLINE sealKeyPath #-}
-- | @%LOCALAPPDATA%\\OpenGirl\\capture_seal.key@ ("Viewer.DevRoot" 'userBaseDir').
sealKeyPath :: FilePath
sealKeyPath = userBaseDir </> "capture_seal.key"

fpLabel :: BS.ByteString
fpLabel = BSC.pack "babygirl-capture-seal/v1\0fp"

-- | Build a key from 32 raw bytes ('Nothing' for any other length). Test seam + the loaders.
sealKeyFromBytes :: BS.ByteString -> Maybe SealKey
sealKeyFromBytes raw
  | BS.length raw /= 32 = Nothing
  | otherwise = case cipherInit raw :: CryptoFailable AES256 of
      CryptoPassed aes -> Just SealKey
        { skAes = aes
        , skFp  = BS.take 4 (BA.convert (hmacGetDigest (hmac raw fpLabel :: HMAC SHA256)))
        }
      CryptoFailed _ -> Nothing

hexEncode :: BS.ByteString -> T.Text
hexEncode = T.pack . concatMap (\w -> [intToDigit (fromIntegral (w `shiftR` 4)), intToDigit (fromIntegral (w .&. 15))]) . BS.unpack

hexDecode :: T.Text -> Maybe BS.ByteString
hexDecode t
  | odd (length s) || not (all isHexDigit s) = Nothing
  | otherwise = Just (BS.pack (go s))
  where
    s = T.unpack t
    go (a : b : rest) = (fromIntegral (digitToInt a) `shiftL` 4 .|. fromIntegral (digitToInt b) :: Word8) : go rest
    go _ = []

-- | Read + unwrap the key file. 'SealNoKey' when it is missing or does not unwrap here.
readKeyFile :: FilePath -> IO (Either SealErr SealKey)
readKeyFile path = do
  r <- try (do ex <- doesFileExist path
               if ex then Just <$> (BS.readFile path >>= evaluate) else pure Nothing)
         :: IO (Either SomeException (Maybe BS.ByteString))
  case r of
    Right (Just blob) -> do
      u <- Dpapi.unseal Dpapi.FieldCaptureSeal blob
      pure $ case u of
        Right hexT | Just raw <- hexDecode hexT, Just k <- sealKeyFromBytes raw -> Right k
        _ -> Left SealNoKey
    _ -> pure (Left SealNoKey)

-- | Reader side: the key of THIS Windows user, never created. Not cached (see 'cachedSealKey').
loadSealKey :: IO (Either SealErr SealKey)
loadSealKey = readKeyFile sealKeyPath

-- | 'loadSealKey' at another path. Test seam (capture-seal-selftest).
loadSealKeyAt :: FilePath -> IO (Either SealErr SealKey)
loadSealKeyAt = readKeyFile

-- | Writer side: the existing key, else a new random one ('storeNewKeyAt'). 'Left' = a one-line
-- reason; the caller then does NOT record (fail closed). An existing key file that does not unwrap
-- is NEVER replaced: it may still open older recordings of this user.
loadOrCreateSealKey :: IO (Either String SealKey)
loadOrCreateSealKey = loadOrCreateSealKeyAt sealKeyPath

-- | 'loadOrCreateSealKey' at another path. Test seam.
loadOrCreateSealKeyAt :: FilePath -> IO (Either String SealKey)
loadOrCreateSealKeyAt path = do
  ex <- either (const False) id <$> (try (doesFileExist path) :: IO (Either SomeException Bool))
  if ex
    then either (const (Left ("key store: " ++ path ++ " does not unwrap for this Windows user"))) Right
           <$> readKeyFile path
    else do
      raw <- getRandomBytes 32 :: IO BS.ByteString
      storeNewKeyAt False path raw

-- | Store a NEW key the way a creator that found no key file does, then answer the key that is ON
-- DISK afterwards (read back through DPAPI), never the one it meant to store. [SEAL] r2 review M2
-- (Envy MUST-FIX): two processes can both find no key and both create one. Each writes its OWN temp
-- file (random name) and MOVES it into place WITHOUT replacing: the first move wins, a later one
-- finds the key there, drops its temp file and uses the winner's key. So no process ever seals
-- with a key that is not on disk. @replace = True@ = the pre-fix move (it replaces): kept ONLY so
-- the selftest can show its race test really hits the race (NEG). Shipped code passes False.
storeNewKeyAt :: Bool -> FilePath -> BS.ByteString -> IO (Either String SealKey)
storeNewKeyAt replace path raw = do
  w <- Dpapi.seal Dpapi.FieldCaptureSeal (hexEncode raw)
  case w of
    Left code -> pure (Left ("key store: DPAPI seal failed (Win32 " ++ show code ++ ")"))
    Right blob -> do
      sfx <- getRandomBytes 6 :: IO BS.ByteString
      let tmp = path ++ ".tmp-" ++ T.unpack (hexEncode sfx)
      wr <- try (do createDirectoryIfMissing True (takeDirectory path)
                    BS.writeFile tmp blob
                    moved <- if replace then renameFile tmp path >> pure True else moveNoReplace tmp path
                    -- not moved = a key another creator stored first: it wins; ours is dropped
                    if moved then pure () else removeFile tmp)
              :: IO (Either SomeException ())
      case wr of
        Left e -> do
          _ <- try (removeFile tmp) :: IO (Either SomeException ())
          pure (Left ("key store: cannot write " ++ path ++ ": " ++ takeWhile (/= '\n') (show e)))
        Right () -> either (const (Left ("key store: " ++ path ++ " written but does not read back"))) Right
                      <$> readKeyFile path

-- | Move @from@ to @to@ only if @to@ does not exist. True = moved; False = @to@ already exists
-- (nothing changed). Any other failure throws. Windows: MoveFileExW without
-- MOVEFILE_REPLACE_EXISTING, one atomic call (directory's renameFile REPLACES on Windows).
moveNoReplace :: FilePath -> FilePath -> IO Bool
#if defined(mingw32_HOST_OS)
moveNoReplace from to =
  withCWString from $ \f -> withCWString to $ \t -> do
    ok <- c_MoveFileExW f t moveFileWriteThrough
    if ok /= 0
      then pure True
      else do
        e <- c_GetLastError
        if e == errorAlreadyExists || e == errorFileExists
          then pure False
          else ioError (userError ("MoveFileExW failed, Win32 error " ++ show e))
  where
    moveFileWriteThrough = 0x8 :: Word32
    errorFileExists = 80 :: Word32
    errorAlreadyExists = 183 :: Word32

foreign import ccall safe "MoveFileExW"
  c_MoveFileExW :: CWString -> CWString -> Word32 -> IO CInt

foreign import ccall unsafe "GetLastError"
  c_GetLastError :: IO Word32
#else
-- No DPAPI off Windows, so no key is ever created here; best effort only.
moveNoReplace from to = do
  ex <- doesFileExist to
  if ex then pure False else renameFile from to >> pure True
#endif

{-# NOINLINE keyCacheRef #-}
keyCacheRef :: MVar (Maybe (Either SealErr SealKey))
keyCacheRef = unsafePerformIO (newMVar Nothing)

-- | Process-wide key: the first call loads (create = True: 'loadOrCreateSealKey', writer;
-- False: 'loadSealKey', reader) and every later call answers the same, so DPAPI runs once.
-- A writer that cannot get a key caches 'SealNoKey'.
cachedSealKey :: Bool -> IO (Either SealErr SealKey)
cachedSealKey create = modifyMVar keyCacheRef $ \cur -> case cur of
  Just r | either (const (not create)) (const True) r -> pure (cur, r)
  _ -> do
    r <- if create then either (const (Left SealNoKey)) Right <$> loadOrCreateSealKey else loadSealKey
    pure (Just r, r)

{-# NOINLINE writerKeyRef #-}
writerKeyRef :: IORef (Maybe SealKey)
writerKeyRef = unsafePerformIO (newIORef Nothing)

-- | The key THIS process records with: set once by "Viewer.NetworkCapture" when a sealed capture opens
-- (capture-only builds) and never cleared, because the record-end asset bundle
-- ("Viewer.ReplayAssets".storeBundleAsset) seals with it after the capture file closes.
setWriterSealKey :: Maybe SealKey -> IO ()
setWriterSealKey = writeIORef writerKeyRef

-- | See 'setWriterSealKey'. Nothing = this process is not sealing. One IORef read.
writerSealKey :: IO (Maybe SealKey)
writerSealKey = readIORef writerKeyRef

{-# NOINLINE loadedBundleSealedRef #-}
loadedBundleSealedRef :: IORef Bool
loadedBundleSealedRef = unsafePerformIO (newIORef False)

-- | [SEAL] DEVTOOLS REPLAY_REVIEW_6ef6559a2 L3: the replay READER calls this when the capture it loads carries
-- header bit1 ('sealFlagBundle'). From then on a build with no writer key refuses to add CLEAR entries to the
-- bundle ("Viewer.ReplayAssets".storeBundleAsset returns False, writes nothing), so a dev vacuum run over a
-- sealed recording cannot leave its bundle half clear. Never cleared: one capture per process.
markLoadedBundleSealed :: IO ()
markLoadedBundleSealed = writeIORef loadedBundleSealedRef True

-- | See 'markLoadedBundleSealed'. One IORef read.
loadedBundleSealed :: IO Bool
loadedBundleSealed = readIORef loadedBundleSealedRef

-- ============================================================
-- Header
-- ============================================================

sealFlagBodies, sealFlagBundle :: Word8
sealFlagBodies = 0x01
sealFlagBundle = 0x02

{-# INLINE sealHeaderTail #-}
-- | Capture header bytes 25-31 (7 B, the reserved run after the privacy byte):
-- flags, fingerprint (4), 0, 0. 'Nothing' (a clear capture) = 7 zero bytes, as before.
sealHeaderTail :: Maybe (Word8, SealKey) -> BS.ByteString
sealHeaderTail Nothing = BS.replicate 7 0
sealHeaderTail (Just (flags, k)) = BS.concat [BS.singleton flags, skFp k, BS.replicate 2 0]

{-# INLINE sealHeader #-}
-- | Parse a capture file header (its first 32 bytes, or more): (bodies sealed, bundle
-- sealed, fingerprint). 'Nothing' if shorter than 32 bytes.
sealHeader :: BS.ByteString -> Maybe (Bool, Bool, BS.ByteString)
sealHeader hdr
  | BS.length hdr < 32 = Nothing
  | otherwise = let b = BS.index hdr 25
                in Just (testBit b 0, testBit b 1, BS.take 4 (BS.drop 26 hdr))

-- ============================================================
-- HTTP_RESP bodies
-- ============================================================

sealedCtypeMarker :: BS.ByteString
sealedCtypeMarker = BSC.pack "; x-bg-sealed=1"

{-# INLINE isSealedCtype #-}
isSealedCtype :: BS.ByteString -> Bool
isSealedCtype = BS.isSuffixOf sealedCtypeMarker

{-# INLINE markSealedCtype #-}
markSealedCtype :: BS.ByteString -> BS.ByteString
markSealedCtype c = c <> sealedCtypeMarker

{-# INLINE stripSealedCtype #-}
stripSealedCtype :: BS.ByteString -> BS.ByteString
stripSealedCtype c
  | isSealedCtype c = BS.take (BS.length c - BS.length sealedCtypeMarker) c
  | otherwise = c

-- | nonce (12) + tag (16): a sealed HTTP body is this much longer than its plaintext.
sealOverhead :: Int
sealOverhead = 28

w32le :: Word32 -> BS.ByteString
w32le w = BS.pack [fromIntegral (w `shiftR` s) | s <- [0, 8, 16, 24]]

w16le :: Word16 -> BS.ByteString
w16le w = BS.pack [fromIntegral w, fromIntegral (w `shiftR` 8)]

httpAad :: SealKey -> Word32 -> Word16 -> BS.ByteString
httpAad k reqId status = BS.concat [BSC.pack "BGSEAL1\0", w32le reqId, w16le status, skFp k]

-- | nonce || ct || tag with the given 12-byte nonce. Test seam (known-answer vectors).
sealHttpBodyWithNonce :: SealKey -> BS.ByteString -> Word32 -> Word16 -> BS.ByteString -> BS.ByteString
sealHttpBodyWithNonce k nonceB reqId status pt = sealWith k nonceB (httpAad k reqId status) pt

-- | Seal one HTTP response body (random nonce).
sealHttpBody :: SealKey -> Word32 -> Word16 -> BS.ByteString -> IO BS.ByteString
sealHttpBody k reqId status pt = do
  n <- getRandomBytes 12 :: IO BS.ByteString
  evaluate (sealHttpBodyWithNonce k n reqId status pt)

-- | Open one sealed HTTP response body (its record's reqId + status are in the AAD).
openHttpBody :: SealKey -> Word32 -> Word16 -> BS.ByteString -> Either SealErr BS.ByteString
openHttpBody k reqId status body
  | BS.length body < sealOverhead = Left SealShort
  | otherwise = openWith k (httpAad k reqId status) body

-- ============================================================
-- Bundle entries
-- ============================================================

-- | A sealed bundle entry is the clear file name plus this suffix: @<uuid>.<ext>.bgs@.
bundleSealedSuffix :: String
bundleSealedSuffix = ".bgs"

bundleMagic :: BS.ByteString
bundleMagic = BSC.pack "BGSEAL1\0"

-- The uuid is bound in its canonical lower-case text form (r2 review L3), so a writer and a reader that
-- spell one uuid in different cases still agree; the KAT uuid is already lower case.
bundleAad :: String -> String -> BS.ByteString
bundleAad ext uuid = BS.concat [BSC.pack "BGSEAL1B", BSC.pack ext, BS.singleton 0, BSC.pack (map toLower uuid)]

-- | The whole @.bgs@ file for one asset, with the given nonce. Test seam.
sealBundleBodyWithNonce :: SealKey -> BS.ByteString -> String -> String -> BS.ByteString -> BS.ByteString
sealBundleBodyWithNonce k nonceB ext uuid pt =
  BS.concat [bundleMagic, skFp k, sealWith k nonceB (bundleAad ext uuid) pt]

-- | The whole @.bgs@ file for one asset (random nonce). @ext@ = the clear name's ext.
sealBundleBody :: SealKey -> String -> String -> BS.ByteString -> IO BS.ByteString
sealBundleBody k ext uuid pt = do
  n <- getRandomBytes 12 :: IO BS.ByteString
  evaluate (sealBundleBodyWithNonce k n ext uuid pt)

-- | Open a @.bgs@ file read for (ext, uuid).
openBundleBody :: SealKey -> String -> String -> BS.ByteString -> Either SealErr BS.ByteString
openBundleBody k ext uuid file
  | BS.length file < 12 + sealOverhead || BS.take 8 file /= bundleMagic = Left SealShort
  | BS.take 4 (BS.drop 8 file) /= skFp k = Left SealFp
  | otherwise = openWith k (bundleAad ext uuid) (BS.drop 12 file)

-- ============================================================
-- AEAD core
-- ============================================================

sealWith :: SealKey -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
sealWith k nonceB aad pt = case SIV.nonce nonceB of
  CryptoPassed n ->
    let (AuthTag tagB, ct) = SIV.encrypt (skAes k) n aad pt :: (AuthTag, BS.ByteString)
    in BS.concat [nonceB, ct, BA.convert tagB]
  -- a 12-byte nonce always passes; anything else is a programming error, never clear bytes
  CryptoFailed e -> error ("CaptureSeal: bad nonce: " ++ show e)

openWith :: SealKey -> BS.ByteString -> BS.ByteString -> Either SealErr BS.ByteString
openWith k aad body =
  let (nonceB, rest) = BS.splitAt 12 body
      (ct, tagB) = BS.splitAt (BS.length rest - 16) rest
  in case SIV.nonce nonceB of
       CryptoPassed n -> maybe (Left SealTag) Right
                           (SIV.decrypt (skAes k) n aad ct (AuthTag (BA.convert tagB)))
       CryptoFailed _ -> Left SealShort
