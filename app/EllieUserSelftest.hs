{-# LANGUAGE OverloadedStrings #-}

-- | [ELLIE-USER] (lane-DEVTOOLS 2026-11-19, P1 option A, Envy ruling). Headless, no login, no network.
-- The shipped roster (ellie-providers.json) is never written by the viewer; the friend's choice lives in
-- ellie-user.json beside it. Real Viewer.Ellie.Config over real files in a temp dir:
--   A  roster + user file      -> the user's provider, no notice
--   B  user names a provider the roster lacks -> roster default + notice
--   C  user file missing       -> roster default, no notice
--   D  user file garbage / an extra key -> roster default + notice (strict)
--   E  a switch writes the user file only: roster bytes unchanged, user file = {"active": "google"}
--   F  NEG: a switch to an unknown provider is refused and the user file is unchanged
--   G  a single-provider roster ignores the user file and refuses a switch
--   H  the upgrade: a new roster (new model) replaces the old one; the kept choice and the new model both arrive,
--      and loading never writes the user file
-- Exit 0 = PASS.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (threadDelay)
import Control.Monad (unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.IORef
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory
import System.Exit (exitFailure)
import System.FilePath ((</>))

import Viewer.Ellie.Config
import Viewer.SmallFileWriter (PendingRead(NotPending), swPending)

cliProvider :: EllieProviderKind -> Aeson.Key -> Text -> Aeson.Value
cliProvider kind executableKey model = Aeson.object
  [ "provider" Aeson..= providerKindName kind
  , "model" Aeson..= model
  , "node_executable" Aeson..= ("node" :: Text)
  , executableKey Aeson..= ("selftest-cli" :: Text)
  , "bridge_script" Aeson..= ("tools/ellie_codex_oauth_bridge.mjs" :: Text)
  , "auth_home" Aeson..= ("%TEMP%/ellie-user-selftest-auth" :: Text)
  , "sandbox_root" Aeson..= ("%TEMP%/ellie-user-selftest-sandbox" :: Text)
  , "response_timeout_ms" Aeson..= (60000 :: Int)
  , "max_response_bytes" Aeson..= (262144 :: Int)
  ]

-- | A three-provider roster whose own active is codex; @codexModel@ marks the kit version.
roster :: Text -> [Text] -> Aeson.Value
roster codexModel names = Aeson.object
  [ "active" Aeson..= ("codex" :: Text)
  , "providers" Aeson..= Aeson.object (concatMap entry names)
  ]
  where
    entry n = case n of
      "codex" -> ["codex" Aeson..= cliProvider CodexOAuth "codex_executable" codexModel]
      "anthropic" -> ["anthropic" Aeson..= cliProvider AnthropicOAuth "claude_executable" "selftest-claude"]
      "google" -> ["google" Aeson..= cliProvider GoogleOAuth "gemini_executable" "selftest-gemini"]
      _ -> []

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  tmp <- getTemporaryDirectory
  let dir = tmp </> "ellie-user-selftest"
      rosterPath = dir </> "ellie-providers.json"
      userPath = ellieUserFileFor rosterPath
      singlePath = dir </> "single" </> "ellie-providers.json"
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True (dir </> "single")

  failures <- newIORef (0 :: Int)
  checks <- newIORef (0 :: Int)
  let check label ok = do
        modifyIORef' checks (+ 1)
        putStrLn ((if ok then "  ok   " else "  FAIL ") ++ label)
        unless ok (modifyIORef' failures (+ 1))
      choice = loadEllieProviderChoice rosterPath userPath
      activeOf r = either (const "<load failed>") (epfActive . fst) r
      noticeOf r = either (const Nothing) snd r
      waitLanded path n = do
        p <- swPending path
        case p of
          NotPending -> pure True
          _ | n <= (0 :: Int) -> pure False
            | otherwise -> threadDelay 100000 >> waitLanded path (n - 1)

  check "user file name is ellie-user.json beside the roster" (userPath == dir </> "ellie-user.json")
  Aeson.encodeFile rosterPath (roster "selftest-codex-v1" ["codex", "anthropic", "google"])

  -- C: no user file
  c <- choice
  check "C missing user file -> roster default codex" (activeOf c == "codex")
  check "C missing user file -> no notice" (isNothing (noticeOf c))

  -- A: user picks anthropic
  BS.writeFile userPath "{\"active\": \"anthropic\"}\n"
  a <- choice
  check "A user file -> anthropic" (activeOf a == "anthropic")
  check "A user file -> no notice" (isNothing (noticeOf a))
  aCfg <- loadEllieChosenConfig rosterPath userPath
  check "A chosen config kind = AnthropicOAuth" (either (const False) ((== AnthropicOAuth) . epcProvider) aCfg)

  -- B: user names a provider the roster lacks
  BS.writeFile userPath "{\"active\": \"openai\"}\n"
  b <- choice
  check "B unknown provider -> roster default codex" (activeOf b == "codex")
  check "B unknown provider -> notice names it"
    (maybe False ("openai" `T.isInfixOf`) (noticeOf b))

  -- D: garbage, and a strict-schema violation
  BS.writeFile userPath "{not json"
  d1 <- choice
  check "D garbage -> roster default codex + notice" (activeOf d1 == "codex" && isJust (noticeOf d1))
  BS.writeFile userPath "{\"active\": \"anthropic\", \"model\": \"x\"}\n"
  d2 <- choice
  check "D extra key -> roster default codex + notice" (activeOf d2 == "codex" && isJust (noticeOf d2))
  check "D parseUserChoice rejects a non-name" (either (const True) (const False) (parseUserChoice "{\"active\": \"Bad Name!\"}"))

  -- E: a switch writes the user file only
  rosterBefore <- BS.readFile rosterPath
  e <- setActiveProviderChoice rosterPath userPath "google"
  check "E switch to google accepted" (either (const False) (const True) e)
  eRead <- choice
  check "E read-through sees google before the disk" (activeOf eRead == "google")
  landedE <- waitLanded userPath 50
  check "E switch reached the disk" landedE
  userBytes <- BS.readFile userPath
  check "E user file holds only the choice" (parseUserChoice userBytes == Right "google")
  rosterAfter <- BS.readFile rosterPath
  check "E roster bytes unchanged by the switch" (rosterAfter == rosterBefore)
  leftover <- doesFileExist (userPath ++ ".switching")
  check "E no .switching temp left" (not leftover)

  -- F: NEG, unknown switch refused, user file unchanged
  f <- setActiveProviderChoice rosterPath userPath "nonexistent"
  check "F NEG unknown switch refused" (either (const True) (const False) f)
  _ <- waitLanded userPath 50
  userAfterF <- BS.readFile userPath
  check "F NEG user file unchanged" (userAfterF == userBytes)

  -- G: single-provider roster
  Aeson.encodeFile singlePath (cliProvider CodexOAuth "codex_executable" "selftest-single")
  BS.writeFile (ellieUserFileFor singlePath) "{\"active\": \"anthropic\"}\n"
  g <- loadEllieProviderChoice singlePath (ellieUserFileFor singlePath)
  check "G single roster ignores the user file" (activeOf g == "default" && isNothing (noticeOf g))
  gSwitch <- setActiveProviderChoice singlePath (ellieUserFileFor singlePath) "codex"
  check "G single roster refuses a switch" (either (const True) (const False) gSwitch)

  -- H: the upgrade. The installer replaces the roster (new codex model); the user file stays.
  BS.writeFile userPath "{\"active\": \"codex\"}\n"
  userBeforeH <- BS.readFile userPath
  Aeson.encodeFile rosterPath (roster "selftest-codex-v2" ["codex", "anthropic", "google"])
  hCfg <- loadEllieChosenConfig rosterPath userPath
  check "H kept choice codex arrives with the NEW model"
    (either (const False) (\cfg -> epcProvider cfg == CodexOAuth && epcModel cfg == "selftest-codex-v2") hCfg)
  BS.writeFile userPath "{\"active\": \"google\"}\n"
  userBeforeH2 <- BS.readFile userPath
  Aeson.encodeFile rosterPath (roster "selftest-codex-v3" ["codex", "anthropic"])
  h2 <- choice
  check "H a dropped provider falls back to the new default + notice" (activeOf h2 == "codex" && isJust (noticeOf h2))
  userAfterH2 <- BS.readFile userPath
  check "H loading never writes the user file" (userAfterH2 == userBeforeH2 && userBeforeH /= userBeforeH2)

  removeDirectoryRecursive dir
  n <- readIORef checks
  bad <- readIORef failures
  if bad == 0
    then putStrLn ("ellie-user-selftest: PASS (" ++ show n ++ " checks)")
    else do
      putStrLn ("ellie-user-selftest: FAIL (" ++ show bad ++ " of " ++ show n ++ " checks)")
      exitFailure
