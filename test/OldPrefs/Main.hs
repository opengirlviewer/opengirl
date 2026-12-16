{-# LANGUAGE OverloadedStrings #-}
-- | OLD-PREFS LOAD CHECK (lane-CULL 2026-12-12; Envy: OWED before the Step A land).
--
-- Step A (aa0dd8328) deleted the avatar clothing occlusion cull, and with it the
-- "Hide skin under clothes (cm)" slider (widget 6138) and its avatar_prefs.json key
-- "clothMargin". Alpha users have that key saved. This check runs the REAL
-- Viewer.AvatarPrefs load and save over real files in a fresh temp dir and asserts that an
-- old file carrying the dropped key:
--
--   * does not BREAK: the three live keys keep the user's saved values (the loader does
--     not fall back to the defaults), whatever value the dropped key holds;
--   * does not RESURRECT anything: a re-save through the real writer writes exactly the
--     three live keys (no "clothMargin"), and a reload equals the first load.
--
-- NEG: a truncated old file falls back to the defaults, which differ from the expected
-- record, so the "user's values" check can tell "loaded" from "fell back".
-- Old file shape = what the pre-Step-A ToJSON wrote (tagSize, tagOcclude, tagDistance,
-- clothMargin; src/Viewer/AvatarPrefs.hs @25bc741d0). Headless, no network, < 1 s.
-- Exit 0 = PASS.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (unless)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (newIORef, readIORef, modifyIORef')
import Data.List (sort)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory
  ( createDirectoryIfMissing, doesFileExist, getTemporaryDirectory
  , removeDirectory, removeFile, withCurrentDirectory )
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Viewer.AvatarPrefs
import Viewer.SmallFileWriter (DrainReport(..), swDrainFinalR)

-- | The user's saved values in every old file below. Not the default on any field.
expected :: AvatarPrefs
expected = AvatarPrefs { apTagSize = 5, apTagOcclude = False, apTagDistance = 42.5 }

-- | The first old file: exactly the old writer's four keys, old default margin.
oldFile1 :: BS.ByteString
oldFile1 = "{\"tagSize\":5,\"tagOcclude\":false,\"tagDistance\":42.5,\"clothMargin\":6}"

-- | Old files with the user's values in the live keys and every kind of value in the
-- dropped one (in range, the old ends, out of range, and not a number at all).
oldFiles :: [(String, BS.ByteString)]
oldFiles =
  ("margin 6 (old default)", oldFile1)
  : [ (name, BS8.pack ("{\"tagSize\":5,\"tagOcclude\":false,\"tagDistance\":42.5,\"clothMargin\":" ++ v ++ "}"))
    | (name, v) <- [ ("margin 6.0", "6.0"), ("margin 0 (cull off)", "0"), ("margin 10 (old max)", "10")
                   , ("margin 99.5 (out of the old range)", "99.5"), ("margin -3", "-3")
                   , ("margin string", "\"6\""), ("margin null", "null"), ("margin bool", "true")
                   , ("margin object", "{\"x\":1}"), ("margin array", "[1,2]") ] ]
  ++ [ ("clothMargin first", "{\"clothMargin\":4.5,\"tagSize\":5,\"tagOcclude\":false,\"tagDistance\":42.5}")
     , ("pretty-printed", "{\n  \"clothMargin\": 6,\n  \"tagDistance\": 42.5,\n  \"tagOcclude\": false,\n  \"tagSize\": 5\n}\n") ]

-- | Old files that must load as the defaults.
defaultFiles :: [(String, BS.ByteString)]
defaultFiles =
  [ ("old default save", "{\"tagSize\":3,\"tagOcclude\":true,\"tagDistance\":16,\"clothMargin\":6}")
  , ("only clothMargin", "{\"clothMargin\":3}") ]

-- | NEG input: the first old file cut off inside the dropped key.
negFile :: BS.ByteString
negFile = "{\"tagSize\":5,\"tagOcclude\":false,\"tagDistance\":42.5,\"clothMar"

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  t <- getMonotonicTimeNSec
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("opengirl-oldprefs-selftest-" ++ show t)
  createDirectoryIfMissing True dir
  total <- newIORef (0 :: Int)
  fails <- newIORef (0 :: Int)
  let check :: String -> Bool -> String -> IO ()
      check name ok detail = do
        modifyIORef' total (+ 1)
        unless ok (modifyIORef' fails (+ 1))
        putStrLn ((if ok then "PASS " else "FAIL ") ++ name ++ (if null detail then "" else " | " ++ detail))
      loadFrom :: BS.ByteString -> IO AvatarPrefs
      loadFrom bs = BS.writeFile avatarPrefsFile bs >> loadAvatarPrefs
  putStrLn ("[OLDPREFS] temp dir " ++ dir)
  withCurrentDirectory dir $ do
    pre <- doesFileExist avatarPrefsFile
    check "temp dir starts without avatar_prefs.json" (not pre) ""
    check "expected record is not the default" (expected /= defaultAvatarPrefs) (show expected)
    -- BREAK
    mapM_ (\(name, bs) -> do
             p <- loadFrom bs
             check ("old file, " ++ name ++ " -> the user's values") (p == expected) (show p))
          oldFiles
    mapM_ (\(name, bs) -> do
             p <- loadFrom bs
             check ("old file, " ++ name ++ " -> the defaults") (p == defaultAvatarPrefs) (show p))
          defaultFiles
    -- NEG
    pn <- loadFrom negFile
    check "NEG truncated old file falls back to the defaults (so it would FAIL the user's-values check)"
          (pn == defaultAvatarPrefs && pn /= expected) (show pn)
    -- RESURRECT: load the old file, save through the real writer, read the bytes back.
    p0 <- loadFrom oldFile1
    saveAvatarPrefs p0
    dr <- swDrainFinalR 5000 "oldprefs-selftest"
    check "re-save drained (no timeout, nothing lost)" (not (drTimedOut dr) && null (drLostFiles dr)) ""
    out <- BS.readFile avatarPrefsFile
    check "re-saved file has no clothMargin" (not ("clothMargin" `BS.isInfixOf` out)) (BS8.unpack out)
    case A.eitherDecodeStrict' out of
      Right (A.Object o) ->
        check "re-saved file holds exactly the three live keys"
              (sort (KM.keys o) == sort ["tagDistance", "tagOcclude", "tagSize"]) (show (KM.keys o))
      Right v -> check "re-saved file is a JSON object" False (show v)
      Left e  -> check "re-saved file parses" False e
    p1 <- loadAvatarPrefs
    check "reload after the re-save -> the user's values" (p1 == expected) (show p1)
    removeFile avatarPrefsFile
  removeDirectory dir
  n <- readIORef total
  f <- readIORef fails
  if f == 0
    then putStrLn ("OLDPREFS SELFTEST PASS " ++ show n ++ "/" ++ show n)
    else putStrLn ("OLDPREFS SELFTEST FAIL " ++ show f ++ " of " ++ show n) >> exitFailure
