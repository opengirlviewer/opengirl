{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | [BETAGATE] The checks a downloaded installer must pass before anything may run it (item 42, 2026-12-06):
-- exact size, sha256 equal to the manifest's, and an Authenticode signature that Windows trusts, made by the
-- pinned signer. Every check runs again from disk at the next start, right before the installer is launched.
--
-- Hashing is plain C (cbits/bg_sha256.c). The signature check is WinVerifyTrust (cbits/bg_authenticode.c); on a
-- non-Windows build it reports "unsupported", which REFUSES: no OS check, no install.
--
-- PIN class: FREE. POD in (a path, expected values), POD out (a verdict). Called from the download worker and from
-- the start-up path, never from a frame.
--
-- [ITEM42 F3, 2026-12-07] Verify and launch the SAME bytes ('withVerifiedInstaller'): the staged file is copied
-- into a fresh private folder, the copy is HELD open with write / delete sharing denied, hashed and signature-checked
-- through that one handle, and the caller's launch runs while it is still held. Between the checks and the launch
-- nobody can change, rename or delete the bytes that were checked ('checkInstallerFile' opens by path each time and
-- stays for the download worker, which never launches).
module Viewer.BetaVerify
  ( Sha256Ctx
  , newSha256
  , sha256Update
  , sha256FinalHex
  , sha256Hex
  , sha256File
  , SignatureReport (..)
  , checkSignature
  , CheckedFile (..)
  , checkInstallerFile
  , checkInstallerFileWith
  , HeldFile
  , heldPath
  , withHeldFile
  , sha256Held
  , checkHeldInstaller
  , launchCopyRoot
  , clearLaunchCopies
  , launchCopiesLeft
  , withVerifiedInstaller
  , withCheckedCopy
  ) where

import Control.Exception (SomeException, mask, onException, try)
import Control.Monad (forM_, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word8, Word32, Word64)
import Foreign.C.String (CWString, peekCWString, withCWString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import System.Directory (copyFile, createDirectoryIfMissing, listDirectory, removeDirectoryRecursive)
import System.FilePath (takeFileName, (</>))
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
import Numeric (showHex)

import Viewer.BetaGate (SignerPin, SignerVerdict (..), VerifyCode (..), judgeSigner, verifyCodeFromInt)

data CtxTag
newtype Sha256Ctx = Sha256Ctx (ForeignPtr CtxTag)

foreign import ccall unsafe "bg_sha256_ctx_size" c_ctxSize :: IO CSize
foreign import ccall unsafe "bg_sha256_init" c_init :: Ptr CtxTag -> IO ()
foreign import ccall unsafe "bg_sha256_update" c_update :: Ptr CtxTag -> Ptr Word8 -> CSize -> IO ()
foreign import ccall unsafe "bg_sha256_final" c_final :: Ptr CtxTag -> Ptr Word8 -> IO ()

-- | The OS call can touch the network (revocation lists) and the disk: a SAFE call, never on hs-render.
foreign import ccall safe "bg_authenticode_check"
  c_authenticode :: CWString -> CInt -> CWString -> CInt -> CWString -> CInt
                 -> Ptr Word32 -> Ptr CInt -> Ptr CInt -> IO CInt

-- | [ITEM42 F3] cbits/bg_authenticode.c. The same check, WinVerifyTrust reading through a held handle.
foreign import ccall safe "bg_authenticode_check_handle"
  c_authenticodeHeld :: CWString -> Ptr () -> CInt -> CWString -> CInt -> CWString -> CInt
                     -> Ptr Word32 -> Ptr CInt -> Ptr CInt -> IO CInt

-- | [ITEM42 F3] Open for reading with ONLY read sharing (no write, no delete): 0 = held, 1 = not (+ Windows error;
-- 32 = someone already has it open for writing or deleting), 7 = not Windows.
foreign import ccall safe "bg_hold_open" c_holdOpen :: CWString -> Ptr (Ptr ()) -> Ptr Word32 -> IO CInt
foreign import ccall safe "bg_hold_close" c_holdClose :: Ptr () -> IO ()

-- | [ITEM42 F3] sha256 of a held file, read through its handle from byte 0: 0 = ok, 1 = read failed (+ error), 7.
foreign import ccall safe "bg_sha256_handle"
  c_sha256Held :: Ptr () -> Ptr Word8 -> Ptr Word64 -> Ptr Word32 -> IO CInt

newSha256 :: IO Sha256Ctx
newSha256 = do
  n <- c_ctxSize
  fp <- mallocForeignPtrBytes (fromIntegral n)
  withForeignPtr fp c_init
  pure (Sha256Ctx fp)
{-# INLINE newSha256 #-}

sha256Update :: Sha256Ctx -> BS.ByteString -> IO ()
sha256Update (Sha256Ctx fp) bs =
  withForeignPtr fp $ \ctx -> BSU.unsafeUseAsCStringLen bs $ \(p, len) ->
    c_update ctx (castPtr p) (fromIntegral len)
{-# INLINE sha256Update #-}

-- | Lower-case hex. The context is spent afterwards.
sha256FinalHex :: Sha256Ctx -> IO Text
sha256FinalHex (Sha256Ctx fp) = withForeignPtr fp $ \ctx -> allocaArray 32 $ \out -> do
  c_final ctx out
  hexBytes <$> peekArray 32 out
{-# INLINE sha256FinalHex #-}

hexBytes :: [Word8] -> Text
hexBytes = T.pack . concatMap hex2
  where hex2 b = let s = showHex b "" in if length s == 1 then '0' : s else s

sha256Hex :: BS.ByteString -> IO Text
sha256Hex bs = do
  c <- newSha256
  sha256Update c bs
  sha256FinalHex c
{-# INLINE sha256Hex #-}

-- | Hash a file from disk in 1 MiB reads; also returns its size.
sha256File :: FilePath -> IO (Either Text (Integer, Text))
sha256File path = do
  r <- try $ withBinaryFile path ReadMode $ \h -> do
    size <- hFileSize h
    c <- newSha256
    let loop = do
          chunk <- BS.hGetSome h 1048576
          if BS.null chunk then pure () else sha256Update c chunk >> loop
    loop
    hex <- sha256FinalHex c
    pure (size, hex)
  pure $ case r of
    Left (e :: SomeException) -> Left ("read failed: " <> T.pack (take 120 (show e)))
    Right v -> Right v
{-# INLINE sha256File #-}

data SignatureReport = SignatureReport
  { srCode              :: !VerifyCode
  , srStatus            :: !Word32     -- ^ the raw WinVerifyTrust result, for the log
  , srSigner            :: !Text
  , srIssuer            :: !Text
  , srRevocationUnknown :: !Bool       -- ^ the revocation server could not be reached (checked without it)
  , srTimestamped       :: !Bool
  } deriving (Show, Eq)

-- | Ask Windows about the file's signature. @allowNetwork@ False = cached revocation answers only (the start-up
-- re-check must not wait on the network).
checkSignature :: Bool -> FilePath -> IO SignatureReport
checkSignature allowNetwork path =
  withCWString path $ \p -> signatureReportVia (c_authenticode p (netFlag allowNetwork))
{-# INLINE checkSignature #-}

netFlag :: Bool -> CInt
netFlag b = if b then 1 else 0

-- | The out-parameters of both signature calls (by path, by held handle), read into one report.
signatureReportVia :: (CWString -> CInt -> CWString -> CInt -> Ptr Word32 -> Ptr CInt -> Ptr CInt -> IO CInt)
                   -> IO SignatureReport
signatureReportVia call =
  allocaBytes (2 * 256) $ \signer -> allocaBytes (2 * 256) $ \issuer ->
    alloca $ \statusP -> alloca $ \revP -> alloca $ \tsP -> do
      rc <- call signer 256 issuer 256 statusP revP tsP
      st <- peek statusP
      rv <- peek revP
      ts <- peek tsP
      s <- peekCWString signer
      i <- peekCWString issuer
      pure (SignatureReport (verifyCodeFromInt (fromIntegral rc)) st (T.pack s) (T.pack i) (rv /= 0) (ts /= 0))

data CheckedFile = CheckedFile
  { cfSha256    :: !Text
  , cfSignature :: !SignatureReport
  } deriving (Show, Eq)

-- | Every check, in the order that costs least first: size, sha256, then the signature and the pin. @Left@ names
-- the first one that failed; the file must then not be run (the caller deletes it).
checkInstallerFile :: SignerPin -> Bool -> FilePath -> Integer -> Text -> IO (Either Text CheckedFile)
checkInstallerFile pin allowNetwork = checkInstallerFileWith (checkSignature allowNetwork) pin
{-# INLINE checkInstallerFile #-}

-- | 'checkInstallerFile' with the signature scheme handed in: the viewer hands in WinVerifyTrust
-- ('checkSignature'); beta-update-selftest a scheme whose keys it makes at test time. Size and sha256 are read from
-- disk here, and the pin is judged here ('judgeSigner'), whatever the scheme.
checkInstallerFileWith :: (FilePath -> IO SignatureReport) -> SignerPin -> FilePath -> Integer -> Text
                       -> IO (Either Text CheckedFile)
checkInstallerFileWith signature pin path expectSize expectSha = do
  h <- sha256File path
  judgeInstaller pin expectSize expectSha h (signature path)
{-# INLINE checkInstallerFileWith #-}

-- | The verdict both checks share: size, then sha256, then (only then) the signature and the pin.
judgeInstaller :: SignerPin -> Integer -> Text -> Either Text (Integer, Text) -> IO SignatureReport
               -> IO (Either Text CheckedFile)
judgeInstaller pin expectSize expectSha h signature =
  case h of
    Left why -> pure (Left why)
    Right (size, hex)
      | size /= expectSize -> pure (Left ("size " <> tshow size <> ", manifest says " <> tshow expectSize))
      | hex /= expectSha -> pure (Left ("sha256 " <> hex <> " is not the manifest's " <> expectSha))
      | otherwise -> do
          sig <- signature
          pure $ case judgeSigner pin (srRevocationUnknown sig) (srCode sig) (srSigner sig) (srIssuer sig) of
            SignerAccepted -> Right (CheckedFile hex sig)
            SignerAcceptedRevocationUnreachable -> Right (CheckedFile hex sig)   -- srRevocationUnknown: the caller logs it
            SignerRefused why -> Left (why <> " (status 0x" <> hex32 (srStatus sig) <> ")")
  where
    hex32 w = T.pack (let s = showHex w "" in replicate (8 - length s) '0' ++ s)

tshow :: Show a => a -> Text
tshow = T.pack . show

-- ---------------------------------------------------------------------------------------------------------------
-- [ITEM42 F3] Verify and launch the SAME bytes
-- ---------------------------------------------------------------------------------------------------------------

-- | A file held open for reading with write and delete sharing denied: while it is held, a writer, a renamer or a
-- deleter fails with a sharing violation. Only 'withHeldFile' makes one, and it is closed when that returns.
data HeldFile = HeldFile
  { heldPath   :: !FilePath
  , heldHandle :: !(Ptr ())
  }

-- | Hold @path@ for the duration of @act@. @Left@ = it could not be held (missing, or someone already has it open
-- for writing or deleting: then it cannot be trusted to stay as checked, so the caller refuses).
withHeldFile :: FilePath -> (HeldFile -> IO a) -> IO (Either Text a)
withHeldFile path act =
  withCWString path $ \p -> alloca $ \hP -> alloca $ \errP -> mask $ \restore -> do
    rc <- c_holdOpen p hP errP
    if rc /= 0
      then do
        err <- peek errP
        pure (Left (holdFailure rc err))
      else do
        h <- peek hP
        r <- restore (act (HeldFile path h)) `onException` c_holdClose h
        c_holdClose h
        pure (Right r)
  where
    holdFailure rc err
      | rc == 7 = "hold: not supported on this OS"
      | err == 32 = "hold refused: another process has the file open for writing or deleting (Windows error 32)"
      | otherwise = "hold failed: Windows error " <> tshow err
{-# INLINE withHeldFile #-}

-- | sha256 and size of a held file, read through its handle from byte 0.
sha256Held :: HeldFile -> IO (Either Text (Integer, Text))
sha256Held hf =
  allocaArray 32 $ \out -> alloca $ \sizeP -> alloca $ \errP -> do
    rc <- c_sha256Held (heldHandle hf) out sizeP errP
    if rc == 0
      then do
        bytes <- peekArray 32 out
        size <- peek sizeP
        pure (Right (toInteger size, hexBytes bytes))
      else do
        err <- peek errP
        pure (Left (if rc == 7 then "read failed: not supported on this OS" else "read failed: Windows error " <> tshow err))
{-# INLINE sha256Held #-}

-- | 'checkInstallerFile', every byte read through the held handle (the hash and WinVerifyTrust alike).
checkHeldInstaller :: SignerPin -> Bool -> HeldFile -> Integer -> Text -> IO (Either Text CheckedFile)
checkHeldInstaller pin allowNetwork hf expectSize expectSha = do
  h <- sha256Held hf
  judgeInstaller pin expectSize expectSha h $
    withCWString (heldPath hf) $ \p ->
      signatureReportVia (c_authenticodeHeld p (heldHandle hf) (netFlag allowNetwork))
{-# INLINE checkHeldInstaller #-}

-- | Launch copies live in @<updates>\\launch\\<millis>\\<staged name>@, one fresh folder per launch.
launchCopyRoot :: FilePath -> FilePath
launchCopyRoot updatesDir = updatesDir </> "launch"
{-# INLINE launchCopyRoot #-}

-- | Remove earlier launch copies. One whose installer still runs cannot be removed; that error is ignored and the
-- next call tries again.
clearLaunchCopies :: FilePath -> IO ()
clearLaunchCopies updatesDir = do
  let root = launchCopyRoot updatesDir
  r <- try (listDirectory root)
  case r of
    Left (_ :: SomeException) -> pure ()
    Right subs -> forM_ subs $ \d -> void (try (removeDirectoryRecursive (root </> d)) :: IO (Either SomeException ()))
{-# INLINE clearLaunchCopies #-}

-- | After 'clearLaunchCopies': is one still there, so the installer started from it still runs?
launchCopiesLeft :: FilePath -> IO Bool
launchCopiesLeft updatesDir = do
  r <- try (listDirectory (launchCopyRoot updatesDir))
  pure (either (\(_ :: SomeException) -> False) (not . null) r)
{-# INLINE launchCopiesLeft #-}

-- | The launch-time check. Copies @staged@ into a fresh private folder, holds the copy, runs every check through
-- the held handle, and only if all pass runs @launch@ (given the copy's path, to start) while the copy is STILL
-- held: the bytes started are the bytes checked. A later swap of the staged file cannot reach the copy, and the
-- copy itself cannot be written, renamed or deleted until @launch@ returns. @Left@ = refused (the copy is
-- removed; the caller deletes the staged file). @allowNetwork@ as 'checkInstallerFile'.
withVerifiedInstaller :: SignerPin -> Bool -> FilePath -> FilePath -> Integer -> Text
                      -> (CheckedFile -> FilePath -> IO a) -> IO (Either Text a)
withVerifiedInstaller pin allowNetwork updatesDir staged expectSize expectSha =
  withCheckedCopy updatesDir staged (\hf -> checkHeldInstaller pin allowNetwork hf expectSize expectSha)
{-# INLINE withVerifiedInstaller #-}

-- | The copy / hold / check / launch-under-hold sequence of 'withVerifiedInstaller' with the check as a parameter.
-- The viewer only ever passes 'checkHeldInstaller' (through 'withVerifiedInstaller'); the selftest passes a
-- hash-only check so it can reach the launch step without a signed file and prove the copy is held there.
withCheckedCopy :: FilePath -> FilePath -> (HeldFile -> IO (Either Text c)) -> (c -> FilePath -> IO a)
                -> IO (Either Text a)
withCheckedCopy updatesDir staged checkHeld launch = do
  clearLaunchCopies updatesDir
  stamp <- (round . (* 1000) <$> getPOSIXTime) :: IO Integer
  let sub = launchCopyRoot updatesDir </> show stamp
      copy = sub </> takeFileName staged
      dropCopy = void (try (removeDirectoryRecursive sub) :: IO (Either SomeException ()))
  made <- try (createDirectoryIfMissing True sub >> copyFile staged copy)
  case made of
    Left (e :: SomeException) -> dropCopy >> pure (Left ("launch copy failed: " <> T.pack (take 120 (show e))))
    Right () -> do
      held <- withHeldFile copy $ \hf -> do
        checked <- checkHeld hf
        case checked of
          Left why -> pure (Left why)
          Right cf -> Right <$> launch cf copy
      let r = either Left id held
      either (const dropCopy) (const (pure ())) r
      pure r
{-# INLINE withCheckedCopy #-}
