{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Browser-authenticated vendor-CLI adapter for Ellie.
--
-- One adapter serves all three OAuth providers (Codex CLI, Claude Code CLI,
-- Gemini CLI).  Each has its own tracked, fail-closed stdio bridge; this module
-- only builds the bridge request, runs the bridge under a sanitized
-- environment, and returns capability-free completion data.  No API key, no
-- token, and no viewer capability ever crosses into the bridge process.
module Viewer.Ellie.CliOAuth
  ( mkCliOAuthCompletionProvider
  , buildCliBridgeRequest
  , decodeCliBridgeResponse
  , probeCliOAuthSignIn
  ) where

import Control.Concurrent
  ( forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay
  , tryPutMVar
  )
import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (void)
import Data.Aeson (Value(..), object, (.=), (.:), (.:?))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseEither, withObject)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toUpper)
import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory
  ( createDirectoryIfMissing, doesFileExist, findExecutable )
import System.Environment (getEnvironment)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (Handle, hClose, hFlush, hSetBinaryMode, stdout)
import Viewer.ReplayEgressPolicy (ReplayEgressMode(..), replayEgressMode)
import Viewer.ReplayProcess
  ( CreateProcess(..), ProcessHandle, StdStream(..), createProcess
  , interruptProcessGroupOf, proc, terminateProcess, waitForProcess
  )

import Viewer.Ellie.Config
import Viewer.Ellie.OpenAI
  ( buildCompletionPrompt, buildCompletionPromptWithSchema
  , decodeEllieReplyEnvelope, ellieReplySchema )
import Viewer.Ellie.Types


data ProcessOutcome = ProcessExited !ExitCode | ProcessTimedOut

mkCliOAuthCompletionProvider
  :: EllieProviderConfig
  -> IO (Either ProviderError CompletionProvider)
mkCliOAuthCompletionProvider config@EllieCliOAuthConfig{} = do
  nodePath <- findExecutable (epcNodeExecutable config)
  bridgePresent <- doesFileExist (epcBridgeScript config)
  authPresent <- doesFileExist
    (epcAuthHome config </> providerCredentialFile (epcProvider config))
  case (nodePath, bridgePresent, authPresent) of
    (Nothing, _, _) -> pure . Left . ProviderUnavailable $
      "Node.js is unavailable; Ellie OAuth made zero provider attempts"
    (_, False, _) -> pure . Left . ProviderUnavailable $
      "Ellie OAuth bridge is missing; zero provider attempts"
    (_, _, False) -> pure . Left . ProviderUnavailable $
      "Ellie is not signed in to " <> providerKindName (epcProvider config)
        <> "; run its Sign in button; zero provider attempts"
    (Just nodeExecutable, True, True) -> do
      directoryResult <- try (createDirectoryIfMissing True (epcSandboxRoot config))
        :: IO (Either SomeException ())
      pure $ case directoryResult of
        Left _ -> Left (ProviderUnavailable
          "Ellie OAuth sandbox is unavailable; zero provider attempts")
        Right () -> Right . CompletionProvider $
          completeCliOAuth nodeExecutable config
mkCliOAuthCompletionProvider _ = pure . Left . ProviderUnavailable $
  "Ellie OAuth received the wrong provider config; zero provider attempts"

completeCliOAuth
  :: FilePath
  -> EllieProviderConfig
  -> CompletionRequest
  -> IO (Either ProviderError CompletionReply)
completeCliOAuth nodeExecutable config request =
  case buildCliBridgeRequest config request of
    Left err -> pure (Left err)
    Right requestBytes -> do
      result <- runBridgeProcess
        nodeExecutable
        (epcBridgeScript config)
        (epcResponseTimeoutMs config + 5000)
        (epcMaxResponseBytes config)
        requestBytes
      case result of
        Left err -> pure (Left err)
        Right bytes -> do
          let decoded = decodeCliBridgeResponse bytes
          case decoded of
            Left _ -> mapM_ (\line -> putStrLn line >> hFlush stdout)
                        (bridgeDiagLine (epcProvider config) bytes)
            Right _ -> pure ()
          pure decoded

-- | The bridge wire format is identical for all three CLIs. Codex constrains
-- its own output with @--output-schema@ and so receives the plain prompt;
-- Claude and Gemini have no schema flag, so the schema is carried inside the
-- prompt instead. The schema itself is sent either way so a bridge never has
-- to invent one.
buildCliBridgeRequest
  :: EllieProviderConfig
  -> CompletionRequest
  -> Either ProviderError BS.ByteString
buildCliBridgeRequest config@EllieCliOAuthConfig{} request = do
  prompt <- case epcProvider config of
    CodexOAuth -> buildCompletionPrompt request
    _ -> buildCompletionPromptWithSchema request
  pure . BL.toStrict . Aeson.encode $ object
    [ "cli_executable" .= epcCliExecutable config
    , "cli_arguments" .= ([] :: [Text])
    , "auth_home" .= epcAuthHome config
    , "sandbox_root" .= epcSandboxRoot config
    , "model" .= epcModel config
    , "response_timeout_ms" .= epcResponseTimeoutMs config
    , "max_response_bytes" .= epcMaxResponseBytes config
    , "prompt" .= prompt
    , "output_schema" .= ellieReplySchema
    ]
buildCliBridgeRequest _ _ = Left (ProviderMalformed
  "Ellie OAuth request used the wrong provider config")

decodeCliBridgeResponse :: BS.ByteString -> Either ProviderError CompletionReply
decodeCliBridgeResponse bytes = do
  value <- case Aeson.eitherDecodeStrict' bytes of
    Left _ -> Left (ProviderMalformed "Ellie OAuth bridge response is not JSON")
    Right parsed -> Right (parsed :: Value)
  case parseEither parseBridgeResult value of
    Left _ -> Left (ProviderMalformed "Ellie OAuth bridge response failed strict validation")
    Right (Right envelope) ->
      decodeEllieReplyEnvelope (BL.toStrict (Aeson.encode envelope))
    Right (Left (code, diag)) -> Left (bridgeError code diag)

parseBridgeResult :: Value -> Parser (Either (Text, Maybe Value) Value)
parseBridgeResult = withObject "CliOAuthBridgeResponse" $ \response -> do
  ok <- response .: "ok"
  if (ok :: Bool)
    then do
      assertExactKeys ["ok", "envelope"] response
      Right <$> response .: "envelope"
    else do
      -- [ELLIE-AUTH] a classified failure may carry `diag` (enum/number fields only).
      assertExactKeys
        (if KeyMap.member "diag" response
           then ["ok", "code", "message", "diag"] else ["ok", "code", "message"])
        response
      code <- response .: "code"
      (_message :: Text) <- response .: "message"
      diag <- response .:? "diag"
      pure (Left (code, diag))

-- | One owner-facing line per bridge failure class. [ELLIE-CLASS] every line that
-- has the bridge's diag carries its numbers (exit code, API status, terminal
-- reason), so the next failure names itself on screen, not only in the log.
bridgeError :: Text -> Maybe Value -> ProviderError
bridgeError code diag = case code of
  "timeout" -> ProviderTimeout
  "limit" -> ProviderLimitExceeded
  "malformed" -> ProviderMalformed "Ellie OAuth completion was malformed"
  "policy" -> ProviderMalformed "Ellie OAuth completion attempted a forbidden tool"
  "unavailable" -> ProviderUnavailable "Ellie OAuth provider is unavailable"
  -- [ELLIE-AUTH] the two causes the generic line used to hide.
  "auth" -> ProviderAuth $ named
    "Ellie's sign-in has expired or is missing: open Ellie Controls, press Sign in, then Refresh"
  "cli_version" -> ProviderUnavailable $ named
    "the Claude Code CLI is too old for Ellie: update Claude Code, then press Refresh"
  -- [ELLIE-CLASS] the four it still hid (paper C61DFEB6, Envy GO 2026-12-07).
  "quota" -> ProviderFailed EllieFailQuota $ named
    "Claude's usage limit for Ellie's account is reached: try again later"
  "model" -> ProviderFailed EllieFailModel $ named
    "Ellie's Claude model is not available to this account"
  "busy" -> ProviderFailed EllieFailBusy $ named
    "Claude is busy or failing right now: try again in a minute"
  "network" -> ProviderFailed EllieFailNetwork $ named
    "Ellie could not reach Claude: check the network, then try again"
  _ -> ProviderTransport (named "Ellie OAuth provider failed")
  where
    named line = line <> bridgeDiagSuffix diag

-- | [ELLIE-CLASS] The diag numbers as a readable tail, e.g. " (exit 1, status 429,
-- api_error)". Each field is re-filtered to [A-Za-z0-9_] and 40 characters, as
-- 'bridgeDiagLine' does; null or missing fields are left out; no diag = "".
bridgeDiagSuffix :: Maybe Value -> Text
bridgeDiagSuffix (Just (Object diag)) =
  case [ label <> value | (key, label) <- fields, Just value <- [field key] ] of
    [] -> ""
    parts -> " (" <> T.intercalate ", " parts <> ")"
  where
    fields = [("exit_code", "exit "), ("api_error_status", "status "), ("terminal_reason", "")]
    field key = case KeyMap.lookup key diag of
      Just (String s) ->
        let w = T.take 40 (T.filter (\c -> isAsciiUpper c || isAsciiLower c || isDigit c || c == '_') s)
        in if T.null w then Nothing else Just w
      Just (Number n) -> Just (T.pack (show (round n :: Integer)))
      _ -> Nothing
bridgeDiagSuffix _ = ""

-- | [ELLIE-AUTH] One local stdout line per classified bridge failure, built from
-- the bridge's `diag` enum/number fields only (no CLI text exists there), so a
-- logs zip says whether a failure was auth or cli_version.
bridgeDiagLine :: EllieProviderKind -> BS.ByteString -> Maybe String
bridgeDiagLine kind bytes = case Aeson.decodeStrict' bytes of
  Just (Object response)
    | Just (Bool False) <- KeyMap.lookup "ok" response
    , Just (Object diag) <- KeyMap.lookup "diag" response ->
        Just $ "[ELLIE-DIAG] provider=" ++ word (T.pack (show kind))
          ++ " code=" ++ field (KeyMap.lookup "code" response)
          ++ " exit_code=" ++ field (KeyMap.lookup "exit_code" diag)
          ++ " terminal_reason=" ++ field (KeyMap.lookup "terminal_reason" diag)
          ++ " api_error_status=" ++ field (KeyMap.lookup "api_error_status" diag)
          ++ " cli=unknown"
  _ -> Nothing
  where
    word = take 40 . filter (\c -> isAsciiUpper c || isAsciiLower c || isDigit c || c == '_') . T.unpack
    field value = case value of
      Just (String s) -> let w = word s in if null w then "null" else w
      Just (Number n) -> word (T.pack (show (round n :: Integer)))
      _ -> "null"

-- | [ELLIE-AUTH] Inference-free sign-in probe: the Claude bridge's
-- `--auth-status` mode (`claude auth status` in Ellie's private config dir).
-- Only the Claude bridge has it. [r7] A CLI provider without one answers
-- 'providerAuthWithoutProbe' (Unverifiable = "ready (sign-in not verified)"): r5
-- answered 'EllieAuthUnknown', so after a FINISHED round the header still read
-- "checking sign-in" for Codex and Gemini, with nothing checking.
probeCliOAuthSignIn :: EllieProviderConfig -> IO EllieAuthState
probeCliOAuthSignIn config@EllieCliOAuthConfig{} =
  case providerAuthWithoutProbe (epcProvider config) of
    Just answer -> pure answer
    Nothing -> do
      -- [REPLAY-EGRESS] A replay never spawns the bridge. It answers what a box without
      -- node answers (Unverifiable), so the startup probe cannot reach the process.create
      -- guard in Viewer.ReplayProcess and VOID the leg on a box that has node on PATH.
      -- The guard itself is unchanged.
      egressMode <- replayEgressMode
      nodePath <- if egressMode == ReplayDenyNonLocal
        then pure Nothing
        else findExecutable (epcNodeExecutable config)
      case nodePath of
        Nothing -> pure EllieAuthUnverifiable
        Just nodeExecutable -> do
          let requestBytes = BL.toStrict . Aeson.encode $ object
                [ "cli_executable" .= epcCliExecutable config
                , "auth_home" .= epcAuthHome config
                , "sandbox_root" .= epcSandboxRoot config
                , "response_timeout_ms" .= (15000 :: Int)
                ]
          result <- runBridgeProcessWith nodeExecutable (epcBridgeScript config)
            ["--auth-status"] 20000 65536 requestBytes
          pure $ case result of
            Right bytes -> case Aeson.decodeStrict' bytes of
              Just (Object response)
                | Just (Bool True) <- KeyMap.lookup "ok" response
                , Just (Bool signedIn) <- KeyMap.lookup "logged_in" response ->
                    if signedIn then EllieAuthVerified else EllieAuthRejected
              _ -> EllieAuthUnverifiable
            Left _ -> EllieAuthUnverifiable
probeCliOAuthSignIn _ = pure EllieAuthUnknown

assertExactKeys :: [Text] -> KeyMap.KeyMap Value -> Parser ()
assertExactKeys expected objectValue =
  let actual = sort (map Key.toText (KeyMap.keys objectValue))
  in if actual == sort expected then pure () else fail "bridge response keys drifted"

runBridgeProcess
  :: FilePath -> FilePath -> Int -> Int -> BS.ByteString
  -> IO (Either ProviderError BS.ByteString)
runBridgeProcess nodeExecutable bridgeScript =
  runBridgeProcessWith nodeExecutable bridgeScript []

runBridgeProcessWith
  :: FilePath -> FilePath -> [String] -> Int -> Int -> BS.ByteString
  -> IO (Either ProviderError BS.ByteString)
runBridgeProcessWith nodeExecutable bridgeScript bridgeArgs timeoutMs maxBytes requestBytes = do
  childEnvironment <- safeChildEnvironment
  processResult <- try $ createProcess (proc nodeExecutable (bridgeScript : bridgeArgs))
    { std_in = CreatePipe
    , std_out = CreatePipe
    , std_err = CreatePipe
    , create_group = True
    , env = Just childEnvironment
    }
  case processResult of
    Left (_ :: SomeException) -> pure (Left (ProviderUnavailable
      "Ellie OAuth bridge could not start"))
    Right (Just inputHandle, Just outputHandle, Just errorHandle, processHandle) -> do
      hSetBinaryMode inputHandle True
      outputVar <- newEmptyMVar
      errorVar <- newEmptyMVar
      _ <- forkIO (readHandle outputHandle >>= putMVar outputVar)
      _ <- forkIO (readHandle errorHandle >>= putMVar errorVar)
      writeResult <- try (BS.hPut inputHandle requestBytes >> hFlush inputHandle)
        :: IO (Either SomeException ())
      case writeResult of
        Left exceptionValue -> do
          ignoreException (hClose inputHandle)
          stopProcess processHandle
          putStrLn ("[ELLIE-BRIDGE-WRITE] exception=" ++
            displayException exceptionValue)
          pure (Left (ProviderTransport "Ellie OAuth bridge input write failed"))
        Right () -> do
          closeResult <- try (hClose inputHandle) :: IO (Either SomeException ())
          case closeResult of
            Left exceptionValue -> do
              stopProcess processHandle
              putStrLn ("[ELLIE-BRIDGE-CLOSE] exception=" ++
                displayException exceptionValue)
              pure (Left (ProviderTransport "Ellie OAuth bridge input close failed"))
            Right () -> do
              outcomeVar <- newEmptyMVar
              waiter <- forkIO $ waitForProcess processHandle >>= putMVar outcomeVar . ProcessExited
              timer <- forkIO $ do
                threadDelay (timeoutMs * 1000)
                void (tryPutMVar outcomeVar ProcessTimedOut)
              outcome <- takeMVar outcomeVar
              case outcome of
                ProcessTimedOut -> do
                  stopProcess processHandle
                  killThread waiter
                  pure (Left ProviderTimeout)
                ProcessExited exitCode -> do
                  killThread timer
                  output <- takeMVar outputVar
                  errors <- takeMVar errorVar
                  let totalBytes = BS.length output + BS.length errors
                  if totalBytes > maxBytes
                    then pure (Left ProviderLimitExceeded)
                    else case exitCode of
                      ExitSuccess -> pure (Right output)
                      ExitFailure _ -> pure (Left (ProviderTransport
                        "Ellie OAuth bridge exited unsuccessfully"))
    Right _ -> pure (Left (ProviderTransport
      "Ellie OAuth bridge did not provide private pipes"))

readHandle :: Handle -> IO BS.ByteString
readHandle handle = do
  bytes <- BS.hGetContents handle
  _ <- evaluate (BS.length bytes)
  pure bytes

stopProcess :: ProcessHandle -> IO ()
stopProcess processHandle = do
  ignoreException (interruptProcessGroupOf processHandle)
  ignoreException (terminateProcess processHandle)
  ignoreException (void (waitForProcess processHandle))

ignoreException :: IO () -> IO ()
ignoreException action = void (try action :: IO (Either SomeException ()))

safeChildEnvironment :: IO [(String, String)]
safeChildEnvironment = do
  current <- getEnvironment
  let allowed =
        [ "SystemRoot", "WINDIR", "ComSpec", "PATH", "PATHEXT", "TEMP", "TMP"
        , "USERPROFILE", "LOCALAPPDATA", "APPDATA", "ProgramFiles"
        , "ProgramFiles(x86)", "PROCESSOR_ARCHITECTURE", "NUMBER_OF_PROCESSORS"
        , "HTTP_PROXY", "HTTPS_PROXY", "NO_PROXY", "SSL_CERT_FILE", "SSL_CERT_DIR"
        ]
      allowedFolded = map (map toUpper) allowed
  pure [pair | pair@(name, _) <- current, map toUpper name `elem` allowedFolded]
