{-# LANGUAGE OverloadedStrings #-}
-- | Login compliance checks (2026-09-24).  Offline: no network, no engine.
--
--   * mac / id0 are 32 lowercase hex characters and never zeros;
--   * agree_to_tos / read_critical default to False and turn True only for
--     a consent the person gave;
--   * a canned ToS-required XMLRPC reply takes the chooser-dialog path and is
--     never resubmitted by itself: only the Agree click yields a retry.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (unless)
import Data.IORef
import qualified Data.Text as T
import System.Directory (getTemporaryDirectory, removeFile, doesFileExist)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Test.QuickCheck

import LLXml.XMLRPC (XmlRpcValue(..), lookupStruct)
import Viewer.LaunchDisposition
  ( LoginConsent(..), loginConsentArgs, loginConsentsFromArgs, loginMenuHandoffFlag )
import Viewer.Login
  ( LoginCredentials(..), LoginError(..), buildLoginParams, handleLoginResponse
  , loginConsentRequired, loginRefusalRetiresSecret, loginRetryable )
import Viewer.LoginMachine
import Viewer.LoginMenu
import Viewer.LoginProfiles
  ( CredentialError(..), LoginFailureNote(..), RejectedLoginSource(..)
  , emptyProfileStore, takeLoginFailureNote, writeLoginConsentNote
  , writeLoginFailureNote )
import Viewer.UITypes (UICmd(..), UIEvent(..))

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  failures <- newIORef (0 :: Int)
  let check label ok = do
        putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
        unless ok (modifyIORef' failures (+ 1))
      prop label p = do
        r <- quickCheckWithResult stdArgs { maxSuccess = 500, chatty = False } p
        check (label ++ " (" ++ show (numTests r) ++ " cases)") (isSuccess r)

  -- 1. Hash shape -----------------------------------------------------------
  prop "loginIdHash: 32 lowercase hex, never all zeros" $
    \s -> isLoginIdHash (loginIdHash s)
  prop "loginIdHash: deterministic" $
    \s -> loginIdHash s == loginIdHash (s ++ "")
  check "loginIdHash: MD5 vectors (\"\", \"abc\")" $
    loginIdHash "" == "d41d8cd98f00b204e9800998ecf8427e"
      && loginIdHash "abc" == "900150983cd24fb0d6963f7d28e17f72"
  check "isLoginIdHash rejects the old zeros, uppercase and short values" $
    not (isLoginIdHash (replicate 32 '0'))
      && not (isLoginIdHash "D41D8CD98F00B204E9800998ECF8427E")
      && not (isLoginIdHash "d41d8cd98f00b204")
  prop "renderMacAddress: XX:XX:XX:XX:XX:XX" $
    forAll (vectorOf 6 arbitrary) $ \bytes ->
      let rendered = renderMacAddress bytes
      in length rendered == 17
           && all (`elem` ("0123456789ABCDEF:" :: String)) rendered
  check "fallback identity still hashes (never zeros)" $
    let fallback = fallbackMachineIdentity "HOST"
    in isLoginIdHash (miMacHash fallback) && isLoginIdHash (miId0Hash fallback)

  -- 2. Adapter choice --------------------------------------------------------
  let factory = AdapterCandidate 6 "Realtek PCIe GbE" [0x00, 0x1A, 0x2B, 0x3C, 0x4D, 0x5E]
      hyperV = AdapterCandidate 6 "Hyper-V Virtual Ethernet Adapter" [0x00, 0x15, 0x5D, 1, 2, 3]
      randomWifi = AdapterCandidate 71 "Intel Wi-Fi 6" [0x02, 0x11, 0x22, 0x33, 0x44, 0x55]
      zeroed = AdapterCandidate 6 "Broken" [0, 0, 0, 0, 0, 0]
  check "choosePrimaryAdapter prefers a factory physical adapter" $
    choosePrimaryAdapter [hyperV, randomWifi, zeroed, factory] == Just factory
  check "choosePrimaryAdapter falls back to the first usable address" $
    choosePrimaryAdapter [zeroed, hyperV, randomWifi] == Just hyperV
  check "choosePrimaryAdapter: nothing usable -> Nothing" $
    choosePrimaryAdapter [zeroed] == Nothing
  prop "choosePrimaryAdapter never picks a zero or non-6-byte address" $
    \cands -> case choosePrimaryAdapter
                     [AdapterCandidate t (show t) bytes | (t, bytes) <- cands] of
      Nothing -> True
      Just c -> length (acAddress c) == 6 && any (/= 0) (acAddress c)

  -- 3. Platform --------------------------------------------------------------
  check "platform: Windows 11 from build >= 22000, Windows 10 below" $
    windowsProductName 10 0 26200 == "Windows 11"
      && windowsProductName 10 0 19045 == "Windows 10"
      && renderPlatformString 10 0 26200 == "Microsoft Windows 11 (Build 26200)"
      && renderPlatformVersion 10 0 26200 == "10.0.26200"

  -- 4. Request parameters ----------------------------------------------------
  let machine = MachineIdentity
        { miMacHash = loginIdHash "00:1A:2B:3C:4D:5E", miMacSource = "test"
        , miId0Hash = loginIdHash "SERIAL", miId0Source = "test"
        , miPlatform = "Win", miPlatformVersion = "10.0.26200"
        , miPlatformString = renderPlatformString 10 0 26200 }
      creds consents = LoginCredentials
        { lcFirstName = "Test", lcLastName = "Resident", lcPassword = "x"
        , lcStart = "last", lcLoginURI = "https://login.invalid.example/"
        , lcChannel = "login-compliance", lcVersion = "0", lcConsents = consents
        , lcMfaCode = Nothing, lcMfaTrusted = Nothing }
      params = buildLoginParams machine (creds [])
      field k = lookupStruct k params
  check "params: agree_to_tos=False and read_critical=False by default" $
    field "agree_to_tos" == Just (RpcBool False)
      && field "read_critical" == Just (RpcBool False)
  check "params: mac/id0 are the machine hashes, not zeros" $
    field "mac" == Just (RpcString (miMacHash machine))
      && field "id0" == Just (RpcString (miId0Hash machine))
      && all (maybe False (\v -> case v of
               RpcString s -> isLoginIdHash s
               _ -> False) . field) ["mac", "id0"]
  check "params: platform fields are the probed values" $
    field "platform_string" == Just (RpcString "Microsoft Windows 11 (Build 26200)")
      && field "platform_version" == Just (RpcString "10.0.26200")
  prop "params: each consent flag is True exactly when that consent was given" $
    \tos crit ->
      let given = [ConsentTermsOfService | tos] ++ [ConsentCriticalMessage | crit]
          p = buildLoginParams machine (creds given)
      in lookupStruct "agree_to_tos" p == Just (RpcBool tos)
           && lookupStruct "read_critical" p == Just (RpcBool crit)
  identity <- probeMachineIdentity
  putStrLn ("  this machine: " ++ describeMachineIdentity identity)
  check "probeMachineIdentity on this machine yields valid hashes" $
    isLoginIdHash (miMacHash identity) && isLoginIdHash (miId0Hash identity)

  -- 5. Consent markers need the chooser's handoff marker -----------------------
  check "consent flags are ignored without the handoff marker" $
    null (loginConsentsFromArgs ["--legacy-login", "--agree-tos", "--read-critical"])
  prop "consent flags round-trip beside the handoff marker" $
    \tos crit ->
      let given = [ConsentCriticalMessage | crit] ++ [ConsentTermsOfService | tos]
          normal = [c | c <- [minBound .. maxBound], c `elem` given]
      in loginConsentsFromArgs
           (["--login-profile", "p", loginMenuHandoffFlag] ++ loginConsentArgs given)
           == normal

  -- 6. Canned ToS refusal -> dialog path, no auto-resubmit ------------------------
  let tosText = "Terms line one.\nTerms line two."
  tosResult <- handleLoginResponse (cannedRefusal "tos" tosText)
  critResult <- handleLoginResponse (cannedRefusal "critical" "Read me.")
  keyResult <- handleLoginResponse (cannedRefusal "key" "Wrong password.")
  check "canned reason=tos -> LoginTosRequired with the grid text" $ case tosResult of
    Left (LoginTosRequired message) -> message == tosText
    _ -> False
  check "canned reason=critical -> LoginCriticalRequired" $ case critResult of
    Left (LoginCriticalRequired "Read me.") -> True
    _ -> False
  check "canned reason=key stays an ordinary denial (no consent path)" $ case keyResult of
    Left err -> loginConsentRequired err == Nothing
    _ -> False
  check "ToS / critical refusals are never resubmitted by the login retry loop" $
    case (tosResult, critResult) of
      (Left tosErr, Left critErr) -> not (loginRetryable tosErr) && not (loginRetryable critErr)
      _ -> False
  check "loginConsentRequired maps the ToS refusal to ConsentTermsOfService" $
    case tosResult of
      Left err -> loginConsentRequired err == Just (ConsentTermsOfService, tosText)
      _ -> False

  -- Which refusals retire the saved one-click login (Duet 138, 2026-12-17).  The
  -- Second Life Viewer clears the saved credential for reason "key" only
  -- (llstartup.cpp, STATE_LOGIN_PROCESS_RESPONSE); "presence" (still logged in /
  -- being logged out after a crash or a quick relog), "connect" and the rest say
  -- nothing about the password, so the fast path must survive them.  Through the
  -- real reply classifier, so a reason renamed there is caught here.
  presenceResult <- handleLoginResponse (cannedRefusal "presence" "You are already logged in.")
  connectResult <- handleLoginResponse (cannedRefusal "connect" "Region is not available.")
  unknownResult <- handleLoginResponse (cannedRefusal "disabled" "Account is suspended.")
  check "reason=key retires the saved one-click login" $ case keyResult of
    Left err -> loginRefusalRetiresSecret err
    _ -> False
  check "reason=presence keeps the saved one-click login" $ case presenceResult of
    Left err -> not (loginRefusalRetiresSecret err)
    _ -> False
  check "reason=connect keeps the saved one-click login" $ case connectResult of
    Left err -> not (loginRefusalRetiresSecret err)
    _ -> False
  check "any other refusal reason keeps the saved one-click login" $ case unknownResult of
    Left err -> not (loginRefusalRetiresSecret err)
    _ -> False
  check "network / reply / circuit / consent failures keep it" $
    not (any loginRefusalRetiresSecret
      [ LoginHttpError "x", LoginXmlError "x", LoginUdpError "x"
      , LoginTosRequired "x", LoginCriticalRequired "x", LoginMfaRequired "x"
      , LoginUpdateRequired "x" ])
  prop "only a LoginDenied with reason \"key\" retires it" $
    \reason message -> loginRefusalRetiresSecret (LoginDenied reason message) == (reason == "key")

  -- The viewer -> chooser note keeps the consent and the full text.
  tmp <- getTemporaryDirectory
  let notePath = tmp </> "opengirl-login-compliance-note.txt"
  writeLoginConsentNote notePath (RejectedProfile "owner-main")
    ConsentTermsOfService (T.pack tosText)
  note <- takeLoginFailureNote notePath
  check "consent note round-trips (source, consent, multi-line text)" $
    note == Just (LoginFailureNote (RejectedProfile "owner-main") (T.pack tosText)
                    (Just ConsentTermsOfService) False)
  writeLoginFailureNote notePath RejectedLegacy "Wrong password."
  plainNote <- takeLoginFailureNote notePath
  check "plain failure note still has no consent" $
    fmap lfnConsent plainNote == Just Nothing
  leftover <- doesFileExist notePath
  unless (not leftover) (removeFile notePath)

  -- The chooser: the dialog is modal and only Agree yields a retry.
  let base = initialLoginMenuModel 1920 1080 0 (Right emptyProfileStore)
               (Left (CredentialLegacyNotFound [])) []
      prompt = ConsentPrompt ConsentTermsOfService (T.pack tosText)
                 (RejectedProfile "owner-main") []
      dialog = withLoginConsent prompt base
      commands = renderLoginMenu dialog
      buttons = [i | c <- commands, Just i <- [buttonId c]]
      texts = [t | UIText t <- commands]
  check "dialog renders the grid text and exactly Agree + Decline" $
    buttons == [loginConsentAgreeButtonId, loginConsentDeclineButtonId]
      && "Terms line one." `elem` texts && "Terms line two." `elem` texts
  check "Agree -> AgreeLoginConsent, Decline -> DeclineLoginConsent" $
    loginMenuActionForEvent dialog (ButtonClicked loginConsentAgreeButtonId)
        == Just AgreeLoginConsent
      && loginMenuActionForEvent dialog (ButtonClicked loginConsentDeclineButtonId)
        == Just DeclineLoginConsent
  prop "no other event on the dialog does anything (no auto-resubmit)" $
    \widget -> widget /= loginConsentAgreeButtonId && widget /= loginConsentDeclineButtonId ==>
      loginMenuActionForEvent dialog (ButtonClicked widget) == Nothing
        && loginMenuActionForEvent dialog (TextChanged widget) == Nothing
  check "Agree retries with --agree-tos only" $
    loginConsentArgs (consentGrantsAfterAgree prompt) == ["--agree-tos"]
  check "a second prompt keeps the earlier consent" $
    consentGrantsAfterAgree prompt { cpConsent = ConsentCriticalMessage
                                   , cpGranted = [ConsentTermsOfService] }
      == [ConsentTermsOfService, ConsentCriticalMessage]
  let declined = declineLoginConsent dialog
  check "Decline clears the dialog and says why nothing happened" $
    lmConsent declined == Nothing && lmError declined /= Nothing
      && loginMenuActionForEvent declined (ButtonClicked loginConsentAgreeButtonId) == Nothing
  check "without a prompt the chooser renders no consent buttons" $
    not (any (`elem` [loginConsentAgreeButtonId, loginConsentDeclineButtonId])
           [i | c <- renderLoginMenu base, Just i <- [buttonId c]])

  n <- readIORef failures
  if n == 0
    then putStrLn "LOGIN_COMPLIANCE PASS"
    else putStrLn ("LOGIN_COMPLIANCE FAIL count=" ++ show n) >> exitFailure
  where
    buttonId command = case command of
      ColorButtonSized i _ _ _ _ _ _ -> Just i
      ButtonSized i _ _ _ -> Just i
      Button i _ -> Just i
      _ -> Nothing

cannedRefusal :: String -> String -> String
cannedRefusal reason message = concat
  [ "<?xml version=\"1.0\"?><methodResponse><params><param><value><struct>"
  , member "login" "false"
  , member "reason" reason
  , member "message" message
  , "</struct></value></param></params></methodResponse>" ]
  where
    member name value =
      "<member><name>" ++ name ++ "</name><value><string>" ++ value
        ++ "</string></value></member>"

