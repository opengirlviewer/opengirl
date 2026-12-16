{-# LANGUAGE OverloadedStrings #-}

-- | Two-step sign-in against a MOCK login server (lane-MFA, 2026-11-12).
--
-- A tiny HTTP/1.1 server on 127.0.0.1 decodes each login request with our
-- own XML-RPC codec and answers the way Linden Lab's public login-MFA page
-- documents (https://wiki.secondlife.com/wiki/User:Brad_Linden/Login_MFA):
-- refusal reason @mfa_challenge@ until a code arrives in @token@, then a
-- success carrying @mfa_hash@; a later login that sends that @mfa_hash@ gets
-- in with no code; an invalid one ("0") is challenged again.  The client side
-- is the real 'loginRequest' (request builder, HTTP client, reply classifier)
-- plus the real chooser -> viewer code hand-over and profile store.
--
-- Fixture values are fake and never leave this process.  Offline: nothing
-- but loopback, no engine DLL (links the gate's stubs).
-- Design: LocalDir/mfa/MFA_DESIGN_2026-11-12.md section 8, T2.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO)
import Control.Exception (finally)
import Control.Monad (forever, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isSpace, toLower)
import Data.IORef
import Data.List (isInfixOf)
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import qualified Network.Socket as N
import qualified Network.Socket.ByteString as NB
import System.Directory (doesDirectoryExist, doesFileExist, removeDirectoryRecursive)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)

import LLXml.XMLRPC (decodeMethodCall, lookupStruct, rpcString)
import Viewer.Login
  ( LoginCredentials(..), LoginError(..), loginCredentialsAfterSuccess, loginMfaPrompt
  , loginRequest, loginRetryCredentials )
import Viewer.LoginMachine (fallbackMachineIdentity)
import Viewer.LoginMfa
  ( mfaSecret, mfaTrustedFromReply, mfaWireNames, normaliseMfaCode )
import Viewer.LoginProfiles
  ( LoginProfile(..), LoginProfileStore(..), loginProfileSchema
  , profileMfaTrusted, setProfileMfaTrusted, takeMfaCodeFile, writeMfaCodeFile
  , writeProfileStore )

-- Mock grid state: the one code its "authenticator" shows, and the value it
-- hands out for a correctly answered challenge.  A second code is accepted
-- with NO value in the reply (the public page calls it optional).
mockCode, mockHash, mockCodeNoHash :: String
mockCode = "246810"
mockHash = "mock-hash-1"
mockCodeNoHash = "135791"

-- | What the server saw in one login request.
data Seen = Seen
  { seenMethod :: String
  , seenFirst :: Maybe String
  , seenToken :: Maybe String
  , seenHash :: Maybe String
  }

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  failures <- newIORef (0 :: Int)
  let check name ok = do
        putStrLn ((if ok then "  ok   " else "  FAIL ") ++ name)
        unless ok (modifyIORef' failures (+ 1))

  seenRef <- newIORef []
  listener <- openListener
  port <- N.socketPort listener
  _ <- forkIO (serve seenRef listener)
  let uri = "http://127.0.0.1:" ++ show port ++ "/"
      machine = fallbackMachineIdentity "mfa-mock"
      credsAs first code trusted = LoginCredentials
        { lcFirstName = first, lcLastName = "Resident", lcPassword = "mock-password"
        , lcStart = "last", lcLoginURI = uri
        , lcChannel = "mfa-mock", lcVersion = "0", lcConsents = []
        , lcMfaCode = code, lcMfaTrusted = trusted }
      creds = credsAs "Mock"
      attemptWith c = do
        writeIORef seenRef []
        result <- loginRequest machine c
        seen <- readIORef seenRef
        pure (c, result, case seen of { (s:_) -> Just s; [] -> Nothing })
      attempt code trusted = attemptWith (creds code trusted)
      sent seen token hash = case seen of
        Just s -> seenMethod s == "login_to_simulator" && seenFirst s == Just "Mock"
                    && seenToken s == Just token && seenHash s == Just hash
        Nothing -> False
      opensCodeScreen c r = isJust (either (loginMfaPrompt c) (const Nothing) r)
  putStrLn ("[MFA-MOCK] mock login server at " ++ uri)

  -- Fresh fixture store: one saved profile, nothing remembered yet.
  let storeDir = "mfa_mock_login_profiles"
      storePath = storeDir </> "creds.txt"
      codePath = storeDir </> "mfa_code.txt"
      profile = LoginProfile "fixture" "Mock Resident" "Mock" "Resident" "mock-password" Nothing
  cleanDir storeDir
  stored <- writeProfileStore storePath (LoginProfileStore loginProfileSchema Nothing [profile])
  check "setup: fixture profile store written" (stored == Right ())

  -- 1. First login, nothing saved: both fields go out empty; the grid challenges.
  (c1, r1, s1) <- attempt Nothing Nothing
  check "1 request carries token=\"\" and mfa_hash=\"\"" (sent s1 "" "")
  check "1 reply is the challenge (LoginMfaRequired)" (isMfaRequired r1)
  check "1 chooser opens the code screen" (isJust (either (loginMfaPrompt c1) (const Nothing) r1))

  -- Chooser: the person types "246 810"; it goes to the viewer by the one-shot file.
  handed <- case normaliseMfaCode (T.pack "246 810") of
    Right code -> writeMfaCodeFile codePath "profile:fixture" code
    Left _ -> pure (Right ())
  typed <- takeMfaCodeFile codePath "profile:fixture"
  check "2 code handed chooser -> viewer through the one-shot file" (handed == Right () && typed == mfaSecret mockCode)

  -- 2. Retry with the code: success, and the reply's mfa_hash is read.
  (c2, r2, s2) <- attempt typed Nothing
  check "2 request carries token=<code> and mfa_hash=\"\"" (sent s2 mockCode "")
  let earned = either (const Nothing) (mfaTrustedFromReply mfaWireNames) r2
  check "2 success carries mfa_hash, read by the client" (isSuccess r2 && earned == mfaSecret mockHash)

  -- The viewer keeps it on the profile that logged in.
  savedOk <- case earned of
    Just value -> (== Right ()) <$> setProfileMfaTrusted storePath "fixture" value
    Nothing -> pure False
  onDisk <- profileMfaTrusted storePath "fixture"
  check "2 mfa_hash saved on the profile" (savedOk && onDisk == Just (T.pack mockHash))
  -- [LOGIN-STORE] On disk both secrets are sealed for this Windows user:
  -- neither the password nor the trusted value is in the file as text.
  storeBytes <- BS.readFile storePath
  check "2 store file holds no plaintext password or mfa_hash"
    (not (BS8.pack "mock-password" `BS.isInfixOf` storeBytes)
      && not (BS8.pack mockHash `BS.isInfixOf` storeBytes)
      && BS8.pack "\"mfa_trusted_dpapi\"" `BS.isInfixOf` storeBytes
      && BS8.pack "babygirl-login-profiles/v2" `BS.isInfixOf` storeBytes)

  -- 3. A later login sends the saved value and no code: in, no challenge, no new value.
  let saved = onDisk >>= mfaSecret . T.unpack
  (_, r3, s3) <- attempt Nothing saved
  check "3 request carries token=\"\" and mfa_hash=<saved>" (sent s3 "" mockHash)
  check "3 success without a code" (isSuccess r3)
  check "3 reply had no mfa_hash -> client reads none" (either (const False) (isNothing . mfaTrustedFromReply mfaWireNames) r3)
  stillOnDisk <- profileMfaTrusted storePath "fixture"
  check "3 saved value kept (a reply without one never clears it)" (stillOnDisk == Just (T.pack mockHash))

  -- 4. The docs' test handle: an invalid saved value ("0") forces a new challenge.
  (_, r4, s4) <- attempt Nothing (mfaSecret "0")
  check "4 request carries mfa_hash=\"0\"" (sent s4 "" "0")
  check "4 invalid saved value -> challenge again" (isMfaRequired r4)

  -- 5. A wrong code: a plain refusal, and the code screen reopens for a retype.
  (c5, r5, s5) <- attempt (mfaSecret "111111") Nothing
  check "5 request carries the typed code" (sent s5 "111111" "")
  check "5 wrong code -> plain refusal (not a challenge)" (isPlainRefusal r5)
  check "5 chooser reopens the code screen" (isJust (either (loginMfaPrompt c5) (const Nothing) r5))

  -- 6. Nothing printable carries a fixture secret.
  let shown = show c5 ++ show (creds typed saved) ++ either show (const "") r1 ++ either show (const "") r5
  check "6 no code or saved value in any show" (not (any (`isInfixOf` shown) [mockCode, mockHash, "111111"]))

  -- 7. Review F1: login 2 succeeded but its UDP circuit failed (a dead sim
  -- port), so the viewer logs in again.  The spent code stays home; the
  -- value login 2 earned goes instead, and still comes back with a reply
  -- that has none.  (loginRequest stops before UDP; the retry's credentials
  -- come from the same function loginWithRetry calls.)
  case r2 of
    Left _ -> check "7 setup: login 2 succeeded" False
    Right reply2 -> do
      let (retryCreds, carried) = loginRetryCredentials c2 Nothing reply2
      (_, r7, s7) <- attemptWith retryCreds
      check "7 retry after a UDP failure carries token=\"\" and mfa_hash=<earned>" (sent s7 "" mockHash)
      check "7 retry gets in without a code" (isSuccess r7)
      let carriedAgain = either (const Nothing) (snd . loginRetryCredentials retryCreds carried) r7
      check "7 earned value survives a reply without one" (carriedAgain == mfaSecret mockHash)

  -- 8. Review F3 (g): a code typed for account A is never used by B's login.
  handedA <- case normaliseMfaCode (T.pack mockCode) of
    Right code -> writeMfaCodeFile codePath "profile:fixture" code
    Left _ -> pure (Right ())
  takenByB <- takeMfaCodeFile codePath "profile:other"
  leftOver <- doesFileExist codePath
  check "8 code typed for A is refused by B's read, and deleted" (handedA == Right () && isNothing takenByB && not leftOver)

  -- 9. Review F4 (c): a transport failure while a code is present does not reopen the code screen.
  deadPort <- do
    sock <- openListener
    p <- N.socketPort sock
    N.close sock
    pure p
  let deadCreds = (creds (mfaSecret mockCode) Nothing) { lcLoginURI = "http://127.0.0.1:" ++ show deadPort ++ "/" }
  r9a <- loginRequest machine deadCreds
  check "9 network error with a code -> LoginHttpError, no code screen" (isHttpError r9a && not (opensCodeScreen deadCreds r9a))
  (c9b, r9b, _) <- attemptWith (credsAs "MockHttp500" (mfaSecret mockCode) Nothing)
  check "9 HTTP 500 with a code -> LoginHttpError, no code screen" (isHttpError r9b && not (opensCodeScreen c9b r9b))

  -- 10. Review F4 (d): a refusal that is not about the code or password does not reopen it.
  (c10, r10, _) <- attemptWith (credsAs "MockPresence" (mfaSecret mockCode) Nothing)
  check "10 'presence' refusal with a code -> plain refusal, no code screen" (isPlainRefusal r10 && not (opensCodeScreen c10 r10))

  -- 11. Review 7: a code accepted with NO value in the reply; the caps-empty
  -- re-login then carries neither, is challenged, and the chooser asks again.
  (c11, r11, s11) <- attempt (mfaSecret mockCodeNoHash) Nothing
  check "11 code accepted, reply carries no mfa_hash" (sent s11 mockCodeNoHash "" && isSuccess r11
    && either (const False) (isNothing . mfaTrustedFromReply mfaWireNames) r11)
  let reCreds = loginCredentialsAfterSuccess c11 Nothing
  (_, r11b, s11b) <- attemptWith reCreds
  check "11 re-login sends neither, is challenged, code screen opens" (sent s11b "" "" && isMfaRequired r11b
    && opensCodeScreen reCreds r11b)

  cleanDir storeDir
  bad <- readIORef failures
  if bad == 0
    then putStrLn ("MFA_MOCK_LOGIN PASS challenge=empty-fields code=accepted+hash-saved saved=no-code-kept hash0=challenged wrong-code=code-screen show=redacted"
                   ++ " udp-retry=earned-not-code other-account-code=refused http-error=no-screen other-refusal=no-screen no-hash-relogin=challenged")
    else do
      putStrLn ("MFA_MOCK_LOGIN FAIL " ++ show bad ++ " check(s)")
      hFlush stdout
      exitFailure
  hFlush stdout
  where
    isMfaRequired r = case r of { Left (LoginMfaRequired _) -> True; _ -> False }
    isPlainRefusal r = case r of { Left (LoginDenied _ _) -> True; _ -> False }
    isHttpError r = case r of { Left (LoginHttpError _) -> True; _ -> False }
    isSuccess r = case r of { Right _ -> True; Left _ -> False }

cleanDir :: FilePath -> IO ()
cleanDir dir = do
  exists <- doesDirectoryExist dir
  if exists then removeDirectoryRecursive dir else pure ()

-- Mock login server --------------------------------------------------------

openListener :: IO N.Socket
openListener = do
  sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
  N.setSocketOption sock N.ReuseAddr 1
  N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
  N.listen sock 8
  pure sock

serve :: IORef [Seen] -> N.Socket -> IO ()
serve seenRef listener = forever $ do
  (conn, _) <- N.accept listener
  void $ forkIO (answer seenRef conn `finally` N.close conn)

answer :: IORef [Seen] -> N.Socket -> IO ()
answer seenRef conn = do
  body <- readRequestBody conn
  let reply = case decodeMethodCall (BS8.unpack body) of
        Right (method, [params]) -> do
          let member key = lookupStruct key params >>= rpcString
          Right (Seen method (member "first") (member "token") (member "mfa_hash"))
        Right _ -> Left "expected exactly one param"
        Left err -> Left err
  (status, xml) <- case reply of
    Left err -> pure ("200 OK", refusalXml "mock_bad_request" err)
    Right seen -> do
      modifyIORef' seenRef (seen :)
      pure $ if seenFirst seen == Just "MockHttp500"
        then ("500 Internal Server Error", "mock server error")
        else ("200 OK", decide seen)
  NB.sendAll conn (BS8.pack (concat
    [ "HTTP/1.1 ", status, "\r\nContent-Type: text/xml\r\nContent-Length: "
    , show (length xml), "\r\nConnection: close\r\n\r\n", xml ]))

-- | The documented behaviour.  Both fields absent = a viewer without MFA
-- support (what the grid does then is not documented; the mock refuses so a
-- regression of "always send both" fails loudly).
decide :: Seen -> String
decide seen = case (seenToken seen, seenHash seen) of
  (Just _, Just _) | seenFirst seen == Just "MockPresence" ->
    refusalXml "presence" "You are already logged in. (mock)"
  (Just token, Just hash)
    | hash == mockHash -> successXml []
    | null token -> refusalXml "mfa_challenge" "Enter the code from your authenticator app. (mock)"
    | token == mockCode -> successXml [("mfa_hash", mockHash)]
    | token == mockCodeNoHash -> successXml []
    | otherwise -> refusalXml "key" "We could not log you in: check the password and the code. (mock)"
  _ -> refusalXml "mock_no_mfa_fields" "The request carried no MFA fields. (mock)"

successXml :: [(String, String)] -> String
successXml extra = responseXml $
  [ ("login", "true")
  , ("agent_id", "11111111-2222-3333-4444-555555555555")
  , ("session_id", "66666666-7777-8888-9999-aaaaaaaaaaaa")
  , ("circuit_code", "12345")
  , ("sim_ip", "127.0.0.1")
  , ("sim_port", "13000")
  , ("message", "Welcome to the mock grid.")
  ] ++ extra

refusalXml :: String -> String -> String
refusalXml reason message = responseXml
  [ ("login", "false"), ("reason", reason), ("message", message) ]

responseXml :: [(String, String)] -> String
responseXml members =
  "<?xml version=\"1.0\"?><methodResponse><params><param><value><struct>"
  ++ concatMap member members
  ++ "</struct></value></param></params></methodResponse>"
  where
    member (key, value) =
      "<member><name>" ++ key ++ "</name><value><string>" ++ value ++ "</string></value></member>"

-- | Headers up to the blank line, then exactly Content-Length body bytes.
readRequestBody :: N.Socket -> IO BS.ByteString
readRequestBody conn = go BS.empty
  where
    go acc = case BS.breakSubstring (BS8.pack "\r\n\r\n") acc of
      (headers, rest) | not (BS.null rest) ->
        readBody (contentLength headers) (BS.drop 4 rest)
      _ -> do
        chunk <- NB.recv conn 4096
        if BS.null chunk then pure BS.empty else go (acc <> chunk)
    readBody len acc
      | BS.length acc >= len = pure (BS.take len acc)
      | otherwise = do
          chunk <- NB.recv conn 4096
          if BS.null chunk then pure acc else readBody len (acc <> chunk)

contentLength :: BS.ByteString -> Int
contentLength headers =
  case [ value | line <- BS8.lines headers
               , let (key, value) = BS8.break (== ':') line
               , map toLower (BS8.unpack key) == "content-length" ] of
    (value:_) -> maybe 0 fst (BS8.readInt (BS8.dropWhile (\c -> c == ':' || isSpace c) value))
    [] -> 0
