{-# LANGUAGE CPP #-}
-- | capture-seal-selftest -- [SEAL] SEAL_SPEC r2 framing of Viewer.CaptureSeal, against an
-- INDEPENDENT reference (pyca/cryptography 51.0.1 AESGCMSIV over the same framing, script
-- kept lane-side; its RFC 8452 C.2 vector 1 checked first). crypton itself is pinned against
-- RFC 8452 by seal-gcmsiv-selftest.
--
-- K  known-answer: fingerprint, HTTP body, bundle file, empty body (fixed key 00..1f, nonce 00..0b)
-- R  open the KAT bytes back to the plaintext
-- N  negatives: a flipped byte, another reqId / status / uuid / ext, short, no magic, another key
-- H  header tail + sealHeader; C  ctype marker
-- X  random-nonce round trip; two seals of one plaintext differ
-- D  (Windows) DPAPI key store in a temp LOCALAPPDATA: missing = SealNoKey, create, reload = same
--    fingerprint, a corrupt key file = fail closed AND left untouched
-- NEG: --neg-wrong-result flips the last byte of every expected KAT value: must FAIL (rc 1).
-- No network, no engine. < 1 s. Exit 0 = PASS.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Char (digitToInt)
import Data.IORef
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getArgs, setEnv)
import System.Exit (ExitCode(..), exitWith)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import System.IO.Error (isAlreadyExistsError)

import qualified Viewer.CaptureSeal as CS
import Viewer.AssetUrlClass (isSealedAssetUrl)

unhex :: String -> BS.ByteString
unhex = BS.pack . go
  where go (a : b : r) = fromIntegral (digitToInt a * 16 + digitToInt b) : go r
        go _ = []

flipLast :: BS.ByteString -> BS.ByteString
flipLast bs | BS.null bs = bs
            | otherwise  = BS.snoc (BS.init bs) (BS.last bs `xor` 1)

flipAt :: Int -> BS.ByteString -> BS.ByteString
flipAt i bs = BS.concat [BS.take i bs, BS.singleton (BS.index bs i `xor` 0x80), BS.drop (i + 1) bs]

-- reference values (kat.py, pyca/cryptography 51.0.1, OpenSSL 4.1.1)
kFp, kHttpPt, kHttpBody, kBunPt, kBunFile, kHttpEmpty :: String
kFp        = "14f57b04"
kHttpPt    = "4f70656e4769726c207365616c204b41542076313a2061207465787475726520626f6479"
kHttpBody  = "000102030405060708090a0b62f5821d286fddaf8036048d54ea5b8315c19331fbf55b93d0fc1a19b16ab4a28c82570fc3d1ac698069a1003494031620438290"
kBunPt     = "ff4fff51204f70656e4769726c2062756e646c65204b4154207631"
kBunFile   = "42475345414c310014f57b04000102030405060708090a0bf52320a1cfced66e6481a1b04bd5b4c02bbcec89bf959ae6045e53204dc12149c7bb1f336403343b4d4184"
kHttpEmpty = "000102030405060708090a0b02eb0e9e5ef712f39a3ca9ea0bac5681"

kReq :: CS.SealErr -> Either CS.SealErr BS.ByteString -> Bool
kReq e r = r == Left e

main :: IO ()
main = do
  args <- getArgs
  let neg = "--neg-wrong-result" `elem` args
      expect s = (if neg then flipLast else id) (unhex s)
  -- D needs the temp LOCALAPPDATA before anything reads Viewer.DevRoot.userBaseDir
  tmpRoot <- newRunDir
  setEnv "LOCALAPPDATA" tmpRoot
  passed <- newIORef (0 :: Int)
  failed <- newIORef ([] :: [String])
  let check name ok = do
        putStrLn ((if ok then "ok   " else "FAIL ") ++ name) >> hFlush stdout
        if ok then modifyIORef' passed (+ 1) else modifyIORef' failed (name :)
  case CS.sealKeyFromBytes (BS.pack [0 .. 31]) of
    Nothing -> check "K0 key from 32 bytes" False
    Just k -> do
      let k2 = maybe k id (CS.sealKeyFromBytes (BS.pack [1 .. 32]))
          nonce = BS.pack [0 .. 11]
          uuid = "01234567-89ab-cdef-0123-456789abcdef"
          httpPt = unhex kHttpPt
          bunPt = unhex kBunPt
          httpB = CS.sealHttpBodyWithNonce k nonce 0x01020304 200 httpPt
          bunF = CS.sealBundleBodyWithNonce k nonce "bake.j2c" uuid bunPt
      check "K0 key from 32 bytes; 31 bytes refused" (maybe True (const False) (CS.sealKeyFromBytes (BS.pack [0 .. 30])))
      check "K1 fingerprint" (CS.sealKeyFingerprint k == expect kFp)
      check "K2 HTTP body KAT" (httpB == expect kHttpBody)
      check "K3 bundle file KAT" (bunF == expect kBunFile)
      check "K4 empty HTTP body KAT" (CS.sealHttpBodyWithNonce k nonce 0x01020304 200 BS.empty == expect kHttpEmpty)
      check "K5 sealed length = plaintext + 28" (BS.length httpB == BS.length httpPt + CS.sealOverhead)
      check "R1 open HTTP KAT" (CS.openHttpBody k 0x01020304 200 (unhex kHttpBody) == Right httpPt)
      check "R2 open bundle KAT" (CS.openBundleBody k "bake.j2c" uuid (unhex kBunFile) == Right bunPt)
      check "R3 open empty KAT" (CS.openHttpBody k 0x01020304 200 (unhex kHttpEmpty) == Right BS.empty)
      check "N1 flipped ciphertext byte -> SealTag" (kReq CS.SealTag (CS.openHttpBody k 0x01020304 200 (flipAt 20 httpB)))
      check "N2 flipped tag byte -> SealTag" (kReq CS.SealTag (CS.openHttpBody k 0x01020304 200 (flipLast httpB)))
      check "N3 other reqId -> SealTag" (kReq CS.SealTag (CS.openHttpBody k 0x01020305 200 httpB))
      check "N4 other status -> SealTag" (kReq CS.SealTag (CS.openHttpBody k 0x01020304 206 httpB))
      check "N5 27-byte body -> SealShort" (kReq CS.SealShort (CS.openHttpBody k 1 200 (BS.take 27 httpB)))
      check "N6 another key, HTTP -> SealTag" (kReq CS.SealTag (CS.openHttpBody k2 0x01020304 200 httpB))
      check "N7 bundle under another uuid -> SealTag"
        (kReq CS.SealTag (CS.openBundleBody k "bake.j2c" "01234567-89ab-cdef-0123-456789abcdee" bunF))
      check "N8 bundle under another ext -> SealTag" (kReq CS.SealTag (CS.openBundleBody k "j2c" uuid bunF))
      check "N9 bundle, another key -> SealFp" (kReq CS.SealFp (CS.openBundleBody k2 "bake.j2c" uuid bunF))
      check "N10 bundle without the magic -> SealShort" (kReq CS.SealShort (CS.openBundleBody k "bake.j2c" uuid (BS.drop 1 bunF)))
      check "N11 clear J2C bytes as a bundle -> SealShort" (kReq CS.SealShort (CS.openBundleBody k "j2c" uuid bunPt))
      check "N12 no J2C magic in the sealed file" (not (unhex "ff4fff51" `BS.isInfixOf` bunF))
      let tl = CS.sealHeaderTail (Just (CS.sealFlagBodies + CS.sealFlagBundle, k))
          hdr = BS.concat [BS.replicate 24 0x55, BS.singleton 1, tl]
      check "H1 header tail = 03 fp 00 00" (tl == BS.concat [BS.singleton 3, expect kFp, BS.replicate 2 0])
      check "H2 sealHeader of a sealed header" (CS.sealHeader hdr == Just (True, True, expect kFp))
      check "H3 sealHeader of a clear header" (CS.sealHeader (BS.concat [BS.replicate 24 0x55, BS.singleton 1, CS.sealHeaderTail Nothing])
                                                 == Just (False, False, BS.replicate 4 0))
      check "H4 31-byte header -> Nothing" (CS.sealHeader (BS.take 31 hdr) == Nothing)
      let ct = BSC.pack "image/x-j2c"
      check "C1 ctype mark / is / strip"
        (CS.isSealedCtype (CS.markSealedCtype ct) && not (CS.isSealedCtype ct)
         && CS.stripSealedCtype (CS.markSealedCtype ct) == ct && CS.stripSealedCtype ct == ct
         && CS.markSealedCtype ct == BSC.pack "image/x-j2c; x-bg-sealed=1")
      a <- CS.sealHttpBody k 7 200 httpPt
      b <- CS.sealHttpBody k 7 200 httpPt
      check "X1 random nonce round trip" (CS.openHttpBody k 7 200 a == Right httpPt)
      check "X2 two seals of one plaintext differ" (a /= b)
      c <- CS.sealBundleBody k "mesh" uuid bunPt
      check "X3 random bundle round trip" (CS.openBundleBody k "mesh" uuid c == Right bunPt)
      check "L3 bundle sealed under an UPPER-case uuid opens under the lower-case one"
        (CS.openBundleBody k "bake.j2c" uuid (CS.sealBundleBodyWithNonce k nonce "bake.j2c" "01234567-89AB-CDEF-0123-456789ABCDEF" bunPt)
           == Right bunPt)
  -- S: which URLs the writer seals (r2 review M1, Envy MUST-FIX: every asset body the recording keeps)
  let u = "0c3e1c86-1f05-4ac6-a4b0-0d0e0f101112"
      cap = "https://asset-cdn.glb.agni.lindenlab.com"
      sealedUrls =
        [ ("texture", cap ++ "/?texture_id=" ++ u), ("mesh", cap ++ "/?mesh_id=" ++ u)
        , ("animation", cap ++ "/?animatn_id=" ++ u), ("sound", cap ++ "/?sound_id=" ++ u)
        , ("sound fallback", cap ++ "/?asset_id=" ++ u), ("material", cap ++ "/?material_id=" ++ u)
        , ("landmark", cap ++ "/?landmark_id=" ++ u), ("clothing", cap ++ "/?clothing_id=" ++ u)
        , ("bodypart", cap ++ "/?bodypart_id=" ++ u), ("gesture", cap ++ "/?gesture_id=" ++ u)
        , ("settings", cap ++ "/?settings_id=" ++ u)
        , ("bake", "https://bake-texture.agni.lindenlab.com/texture/" ++ u ++ "/head/" ++ u) ]
      clearUrls =
        [ ("seed cap", "https://simhost.agni.lindenlab.com:12043/cap/" ++ u)
        , ("agent_id param", "https://simhost.agni.lindenlab.com:12043/cap/" ++ u ++ "/?agent_id=" ++ u)
        , ("texture_id without a uuid", cap ++ "/?texture_id=nope") ]
  forM_ sealedUrls $ \(n, url) -> check ("S sealed: " ++ n) (isSealedAssetUrl url)
  forM_ clearUrls $ \(n, url) -> check ("S clear: " ++ n) (not (isSealedAssetUrl url))
  -- D: DPAPI key store (Windows only; elsewhere DPAPI is absent and the writer must refuse)
  let keyFile = CS.sealKeyPath
  check "D0 key path is under the temp LOCALAPPDATA" (take (length tmpRoot) keyFile == tmpRoot)
  r0 <- CS.loadSealKey
  check "D1 no key file -> SealNoKey" (either (== CS.SealNoKey) (const False) r0)
#if defined(mingw32_HOST_OS)
  c1 <- CS.loadOrCreateSealKey
  ex <- doesFileExist keyFile
  r1 <- CS.loadSealKey
  c2 <- CS.loadOrCreateSealKey
  let fpOf = either (const BS.empty) CS.sealKeyFingerprint
      fpOfS = either (const BS.empty) CS.sealKeyFingerprint
  check "D2 create -> key file written" (either (const False) (const True) c1 && ex)
  check "D3 reload (reader) = same fingerprint" (fpOfS c1 /= BS.empty && fpOf r1 == fpOfS c1)
  check "D4 create again = the same key, not a new one" (fpOfS c2 == fpOfS c1)
  blob <- BS.readFile keyFile
  BS.writeFile keyFile (flipAt (BS.length blob `div` 2) blob)
  r2 <- CS.loadSealKey
  c3 <- CS.loadOrCreateSealKey
  blob2 <- BS.readFile keyFile
  check "D5 corrupt key file -> reader SealNoKey" (either (== CS.SealNoKey) (const False) r2)
  check "D6 corrupt key file -> writer refuses (fail closed)" (either (const True) (const False) c3)
  check "D7 corrupt key file left untouched" (blob2 == flipAt (BS.length blob `div` 2) blob)
  -- RACE (r2 review M2, Envy MUST-FIX "fixed WITH a test that hits it"): two creators that both found
  -- no key file. The worst interleaving is forced: A stores, then B stores. B must end up with A's key.
  let raceDir = tmpRoot </> "race"
      keyA = BS.pack [0x41 .. 0x60]
      keyB = BS.pack [0x61 .. 0x80]
      fpRaw = maybe BS.empty CS.sealKeyFingerprint . CS.sealKeyFromBytes
  createDirectoryIfMissing True raceDir
  a1 <- CS.storeNewKeyAt False (raceDir </> "pos.key") keyA
  b1 <- CS.storeNewKeyAt False (raceDir </> "pos.key") keyB
  d1 <- CS.loadSealKeyAt (raceDir </> "pos.key")
  check "R1 race, no-replace move: the second creator gets the FIRST key (the one on disk)"
    (fpOfS a1 == fpRaw keyA && fpOfS b1 == fpRaw keyA && fpOf d1 == fpRaw keyA)
  a2 <- CS.storeNewKeyAt True (raceDir </> "neg.key") keyA
  b2 <- CS.storeNewKeyAt True (raceDir </> "neg.key") keyB
  d2 <- CS.loadSealKeyAt (raceDir </> "neg.key")
  check "R2 race NEG, the pre-fix replacing move: A holds a key that is no longer on disk (the test hits the race)"
    (fpOfS a2 == fpRaw keyA && fpOfS b2 == fpRaw keyB && fpOf d2 == fpRaw keyB)
  -- 8 creators at once, no-replace: every one ends with the same key, and it is the key on disk
  done <- newEmptyMVar
  forM_ [1 .. 8 :: Int] $ \i -> forkIO $ do
    r <- CS.storeNewKeyAt False (raceDir </> "many.key") (BS.pack (map fromIntegral [i .. i + 31]))
    putMVar done (fpOfS r)
  fps <- forM [1 .. 8 :: Int] (const (takeMVar done))
  d3 <- CS.loadSealKeyAt (raceDir </> "many.key")
  check "R3 8 concurrent creators: all hold the key on disk" (fpOf d3 /= BS.empty && all (== fpOf d3) fps)
#else
  c1 <- CS.loadOrCreateSealKey
  check "D2 no DPAPI here -> writer refuses" (either (const True) (const False) c1)
#endif
  removeDirectoryRecursive tmpRoot
  n <- readIORef passed
  bad <- readIORef failed
  unless (null bad) $ do
    putStrLn ("CAPTURE-SEAL-SELFTEST FAIL " ++ show (length bad) ++ " of " ++ show (n + length bad)
              ++ (if neg then " (NEG run: expected)" else ""))
    hFlush stdout
    exitWith (ExitFailure 1)
  putStrLn ("CAPTURE-SEAL-SELFTEST PASS " ++ show n ++ "/" ++ show n)
  hFlush stdout

-- | A new folder under the temp folder, for this run only. Two builds on one box run this program at the same time with
-- one shared temp folder; with a fixed name one run deleted the other's files (12-23, BoxName). createDirectory fails when
-- the folder exists, so two runs never get the same one. The run removes it at its end.
newRunDir :: IO FilePath
newRunDir = do
  base <- getTemporaryDirectory
  let go :: Int -> IO FilePath
      go n = do
        let dir = base </> ("capture-seal-selftest-" ++ show n)
        made <- try (createDirectory dir) :: IO (Either IOException ())
        case made of
          Right () -> pure dir
          Left e | isAlreadyExistsError e && n < 1000 -> go (n + 1)
                 | otherwise -> ioError e
  go 1
