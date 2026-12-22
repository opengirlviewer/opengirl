{-# LANGUAGE CPP #-}
-- | Viewer.Dpapi -- [LOGIN-STORE] Windows per-user data protection for the two
-- secrets in the login-profile store (lane-MFA 2026-11-13; design
-- @DPAPI_STORE_DESIGN_2026-11-13.md@, Envy READ OK the same day).
--
-- == What it does
--
-- 'seal' turns a secret into bytes that only THIS Windows user on THIS PC can
-- turn back ('unseal').  The work is done by the operating system
-- (CryptProtectData / CryptUnprotectData, crypt32); no key of ours exists.
--
-- == Fixed choices (do not loosen)
--
-- * Flags = CRYPTPROTECT_UI_FORBIDDEN only: no dialog, ever.  Current-user
--   scope.  The LOCAL_MACHINE flag is never passed: it would let every user of
--   the PC open the value.
-- * One constant entropy value per field ('SecretField').  It is not a secret;
--   it stops a sealed value of one field being accepted in the other.
-- * The sealed plaintext is @"BG1\\0" <> utf8 secret@.  The public page for
--   CryptUnprotectData warns that a tampered blob can come back "successfully"
--   with wrong bytes, so 'unseal' requires that prefix, valid UTF-8 and a
--   non-empty secret; anything else is a failure.
-- * A failure is a 'Left' with the Win32 error code, for one log line.  Nothing
--   here throws, prints, or branches on the code.
--
-- == Foreign calls
--
-- The two crypt32 calls are @ccall safe@: they may wait on the system's key
-- service, and a safe call releases the capability (the "Viewer.SafeFile"
-- rule).  GetLastError and LocalFree do no I/O and stay unsafe.
--
-- == Known limit
--
-- The unsealed OS buffer is zeroed before it is freed.  The Haskell copies
-- (ByteString, Text) cannot be zeroed; that is the same as the in-memory
-- password before this module.
module Viewer.Dpapi
  ( SecretField(..)
  , seal
  , unseal
  , dpapiInvalidData
    -- * test seam (m31-gate-phase01): seal bytes WITHOUT the inner prefix
  , sealRawForTest
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)

#if defined(mingw32_HOST_OS)
import Control.Monad (when)
import qualified Data.ByteString.Unsafe as BSU
import Data.Word (Word8)
import Foreign.C.String (CWString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
#endif

-- | Which stored field a sealed value belongs to.
data SecretField
  = FieldPassword
  | FieldMfaTrusted
  | FieldCaptureSeal  -- [SEAL] the per-user capture seal key (Viewer.CaptureSeal, SEAL_SPEC r2 section 2)
  deriving (Eq, Show)

fieldEntropy :: SecretField -> BS.ByteString
fieldEntropy field = case field of
  FieldPassword -> BSC.pack "babygirl-login-profiles/v2\0password"
  FieldMfaTrusted -> BSC.pack "babygirl-login-profiles/v2\0mfa_trusted"
  FieldCaptureSeal -> BSC.pack "babygirl-capture-seal/v1\0key"

innerMagic :: BS.ByteString
innerMagic = BS.pack [0x42, 0x47, 0x31, 0x00]  -- "BG1\0"

-- | ERROR_INVALID_DATA: what 'unseal' reports when the OS call succeeded but
-- the inner check failed (and what the OS itself reports for a damaged blob).
dpapiInvalidData :: Word32
dpapiInvalidData = 13
{-# INLINE dpapiInvalidData #-}

-- | Seal one secret for this Windows user.  'Left' = the Win32 error code.
seal :: SecretField -> Text -> IO (Either Word32 BS.ByteString)
seal field secret = protect field (innerMagic <> TE.encodeUtf8 secret)
{-# INLINE seal #-}

-- | Open a sealed value.  'Left' = the Win32 error code, or
-- 'dpapiInvalidData' when the opened bytes are not one of ours.
unseal :: SecretField -> BS.ByteString -> IO (Either Word32 Text)
unseal field sealed
  | BS.null sealed = pure (Left dpapiInvalidData)
  | otherwise = do
      opened <- unprotect field sealed
      pure $ case opened of
        Left code -> Left code
        Right clear -> case BS.stripPrefix innerMagic clear of
          Just body
            | not (BS.null body)
            , Right text <- TE.decodeUtf8' body -> Right text
          _ -> Left dpapiInvalidData
{-# INLINE unseal #-}

-- | Test seam only: seal raw bytes with NO inner prefix, so the gate can prove
-- 'unseal' refuses a blob the OS opens but that is not one of ours.
sealRawForTest :: SecretField -> BS.ByteString -> IO (Either Word32 BS.ByteString)
sealRawForTest = protect
{-# INLINE sealRawForTest #-}

#if defined(mingw32_HOST_OS)

-- DATA_BLOB on x64: DWORD cbData @0, 4 bytes padding, BYTE* pbData @8; 16 bytes.
data Blob

blobBytes :: Int
blobBytes = 16

foreign import ccall safe "CryptProtectData"
  c_CryptProtectData
    :: Ptr Blob -> CWString -> Ptr Blob -> Ptr () -> Ptr () -> Word32 -> Ptr Blob -> IO CInt
foreign import ccall safe "CryptUnprotectData"
  c_CryptUnprotectData
    :: Ptr Blob -> Ptr CWString -> Ptr Blob -> Ptr () -> Ptr () -> Word32 -> Ptr Blob -> IO CInt
foreign import ccall unsafe "LocalFree"
  c_LocalFree :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "GetLastError"
  c_GetLastError :: IO Word32

-- CRYPTPROTECT_UI_FORBIDDEN (dpapi.h).  The only flag this module passes.
uiForbidden :: Word32
uiForbidden = 0x1

-- | A DATA_BLOB pointing at the ByteString's own (pinned) bytes for the call.
withBlob :: BS.ByteString -> (Ptr Blob -> IO a) -> IO a
withBlob bytes action = BSU.unsafeUseAsCStringLen bytes $ \(pointer, len) ->
  allocaBytes blobBytes $ \blob -> do
    fillBytes blob 0 blobBytes
    pokeByteOff blob 0 (fromIntegral len :: Word32)
    pokeByteOff blob 8 pointer
    action blob

-- | An empty DATA_BLOB for the OS to fill.
withOutBlob :: (Ptr Blob -> IO a) -> IO a
withOutBlob action = allocaBytes blobBytes $ \blob -> do
  fillBytes blob 0 blobBytes
  action blob

-- | Copy the OS-allocated output, optionally zero it, then LocalFree it.
takeBlob :: Bool -> Ptr Blob -> IO BS.ByteString
takeBlob wipe blob = do
  len <- peekByteOff blob 0 :: IO Word32
  pointer <- peekByteOff blob 8 :: IO (Ptr Word8)
  if pointer == nullPtr
    then pure BS.empty
    else do
      bytes <- BS.packCStringLen (castPtr pointer, fromIntegral len)
      when wipe (fillBytes pointer 0 (fromIntegral len))
      _ <- c_LocalFree (castPtr pointer)
      pure bytes

protect :: SecretField -> BS.ByteString -> IO (Either Word32 BS.ByteString)
protect field clear
  | BS.null clear = pure (Left dpapiInvalidData)
  | otherwise =
      withBlob clear $ \inBlob ->
        withBlob (fieldEntropy field) $ \entropy ->
          withOutBlob $ \outBlob -> do
            ok <- c_CryptProtectData inBlob nullPtr entropy nullPtr nullPtr uiForbidden outBlob
            if ok /= 0
              then Right <$> takeBlob False outBlob
              else Left <$> c_GetLastError

unprotect :: SecretField -> BS.ByteString -> IO (Either Word32 BS.ByteString)
unprotect field sealed =
  withBlob sealed $ \inBlob ->
    withBlob (fieldEntropy field) $ \entropy ->
      withOutBlob $ \outBlob -> do
        ok <- c_CryptUnprotectData inBlob nullPtr entropy nullPtr nullPtr uiForbidden outBlob
        if ok /= 0
          then Right <$> takeBlob True outBlob
          else Left <$> c_GetLastError

#else

-- No per-user data protection off Windows: every call fails closed
-- (ERROR_CALL_NOT_IMPLEMENTED).  The store's ACL step already fails there.
protect :: SecretField -> BS.ByteString -> IO (Either Word32 BS.ByteString)
protect field _ = fieldEntropy field `seq` pure (Left 120)

unprotect :: SecretField -> BS.ByteString -> IO (Either Word32 BS.ByteString)
unprotect field _ = fieldEntropy field `seq` pure (Left 120)

#endif
