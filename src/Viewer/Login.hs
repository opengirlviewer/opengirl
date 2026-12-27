{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Login state machine for Second Life XMLRPC login protocol.
-- Performs: XMLRPC login → parse response → open UDP circuit → handshake.
module Viewer.Login
  ( -- * Login types
    LoginCredentials(..)
  , LoginResult
  , LoginError(..)
  , renderLoginFailure
  , passwordRefusedAdvice
  , loginConsentRequired
  , loginRetryable
  , handleLoginResponse
  , classifyLoginReply
  , loginRequest
  , loginHttpOptions
  , loginRetryCredentials
  , loginCredentialsAfterSuccess
  , loginMfaPrompt
  , loginMfaRetypeReasons
  , loginRefusalRetiresSecret
  , SimConnection(..)
  , InventoryFolder(..)
  , LibraryLogin(..)
  , noLibraryLogin
  , parseLibraryLogin
    -- * Login
  , login
    -- * Circuit state persistence (crash recovery)
  , saveCircuitState
  , clearCircuitState
  , logoutAbandonedSession
  , logoutAbandonedCircuit
  , logoutAcceptedReply
    -- * Password hashing
  , hashPassword
  , loginWithPasswordForms
  , effectiveStartLocation
  , buildLoginParams
  , buildLoginParamsWith
    -- * Circuit establishment (for teleport)
  , openUdpCircuit
  , sendCompleteAgentMovement
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, IOException, try)
import System.Timeout (timeout)
import Control.Monad (unless, when)
import Data.Bits (shiftR)
import Data.Char (digitToInt, isDigit, isHexDigit, isSpace)
import Data.IORef
import Data.List (stripPrefix)
import Data.Maybe (fromMaybe, isJust)
import Data.Time.Clock (getCurrentTime, diffUTCTime)
import Data.Word (Word8, Word16, Word32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Digest.Pure.MD5 as MD5
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Foreign (alloca, poke, Ptr, castPtr, nullPtr)
import Foreign.C.Types (CInt(..), CULong(..), CUIntPtr(..))
import System.IO (hClose, openFile, IOMode(..), hGetContents')
import qualified Viewer.ReplaySocket as NS
import qualified Viewer.ReplaySocketByteString as NSB

import LLCommon.UUID (LLUUID, uuidFromString, nullUUID, uuidToString)
import LLCoreHttp.Types (hsStatus, hsMessage)
import LLCoreHttp.Request
import LLCoreHttp.Options
import LLCoreHttp.Headers
import LLCoreHttp.BufferArray (bufferToByteString)
import LLXml.XMLRPC
import Viewer.LaunchDisposition (LoginConsent(..))
import Viewer.LaunchManifest (maskAvatarId, maskAvatarName, maskFolderId)
import Viewer.LoginMachine (MachineIdentity(..), describeMachineIdentity, probeMachineIdentity)
import Viewer.Maturity (noteLoginMaturity)
import Viewer.Release.Endpoints (releaseBuild)
import Viewer.LoginMfa
  ( MfaSecret, MfaWireNames(..), mfaFieldNameKnown, mfaRequestFields
  , mfaTrustedFromReply, mfaWireNames )

-- | Credentials for login.
data LoginCredentials = LoginCredentials
  { lcFirstName :: !String
  , lcLastName  :: !String
  , lcPassword  :: !String     -- ^ The password as typed ('hashPassword' makes what goes out)
  , lcStart     :: !String     -- ^ "last", "home", or "uri:Region&x&y&z"
  , lcLoginURI  :: !String     -- ^ e.g. "https://login.agni.lindenlab.com/cgi-bin/login.cgi"
  , lcChannel   :: !String     -- ^ e.g. "OpenGirl"
  , lcVersion   :: !String     -- ^ e.g. "0.2.0.0"
  , lcConsents  :: ![LoginConsent]
    -- ^ What the person agreed to in the chooser for THIS attempt.  Empty
    -- means @agree_to_tos@ and @read_critical@ both go out False.  Only a
    -- click can fill it (see 'Viewer.LaunchDisposition.loginConsentsFromArgs').
  , lcMfaCode   :: !(Maybe MfaSecret)
    -- ^ The sign-in code the person typed in the chooser for THIS attempt
    -- (one-shot file, see 'Viewer.LoginProfiles.takeMfaCodeFile').
  , lcMfaTrusted :: !(Maybe MfaSecret)
    -- ^ The profile's saved 30-day trusted value from an earlier success.
  } deriving (Show)

-- | A folder from the inventory skeleton returned at login.
data InventoryFolder = InventoryFolder
  { ifFolderId    :: !LLUUID
  , ifParentId    :: !LLUUID
  , ifName        :: !String
  , ifTypeDefault :: !Int     -- ^ -1 = generic, 46 = Current Outfit, etc.
  } deriving (Show)

-- | Successful login result — everything needed to talk to the sim.
data SimConnection = SimConnection
  { scAgentId       :: !LLUUID
  , scSessionId     :: !LLUUID
  , scSecureSession :: !LLUUID
  , scCircuitCode   :: !Word32
  , scSimIP         :: !String
  , scSimPort       :: !Word16
  , scSeedCap       :: !String      -- ^ Seed capability URL
  , scRegionX       :: !Int
  , scRegionY       :: !Int
  , scStartLocation :: !String
  , scLookAt        :: !(Float, Float, Float)
  , scBuddyList     :: ![(String, Int, Int)]  -- ^ (buddy_id, rights_given, rights_has)
  , scMapServerUrl  :: !String       -- ^ Map tile server URL
  , scInventoryRoot :: !LLUUID      -- ^ Root inventory folder UUID
  , scGroupList     :: ![(String, String, String)]  -- ^ (group_id, group_name, group_title)
  , scAppearanceUrl :: !String       -- ^ Baked texture appearance service URL
  , scUdpSocket     :: !NS.Socket   -- ^ Opened UDP socket to sim
  , scInventorySkel :: ![InventoryFolder]  -- ^ Folder tree from login
  , scCOFFolderId   :: !LLUUID             -- ^ Current Outfit Folder UUID (type 46)
  , scMfaTrusted    :: !(Maybe MfaSecret)  -- ^ 30-day trusted value from a two-step sign-in reply
  , scLibrary       :: !LibraryLogin       -- ^ The Linden Library ('noLibraryLogin' when the reply has none)
  } deriving (Show)

-- | The Linden Library from the login reply (lane-GUI Library v1, 2026-12-18). 'loginOptions' always
-- asked for these three fields; nothing read them before. A null root = no Library row in the panel.
data LibraryLogin = LibraryLogin
  { llRoot  :: !LLUUID            -- ^ inventory-lib-root, first entry's folder_id
  , llOwner :: !LLUUID            -- ^ inventory-lib-owner, first entry's agent_id
  , llSkel  :: ![InventoryFolder] -- ^ inventory-skel-lib (the same entry shape as inventory-skeleton)
  , llKeys  :: !String            -- ^ the inner keys the root / owner entries carried (the [LIB] login line)
  } deriving (Show)

-- | No Library: replay login-skip, TP resume, or a reply without the fields.
noLibraryLogin :: LibraryLogin
noLibraryLogin = LibraryLogin nullUUID nullUUID [] ""

-- | Login error types.
data LoginError
  = LoginHttpError    !String          -- ^ HTTP/network failure
  | LoginXmlError     !String          -- ^ XMLRPC parse failure
  | LoginDenied       !String !String  -- ^ reason, message
  | LoginTosRequired  !String          -- ^ Terms of Service to agree to (the grid's text)
  | LoginCriticalRequired !String      -- ^ Critical message to read (the grid's text)
  | LoginMfaRequired  !String          -- ^ MFA challenge
  | LoginUpdateRequired !String        -- ^ Must update viewer
  | LoginUdpError     !String          -- ^ Failed to open UDP circuit
  deriving (Show)

-- | Login result.
type LoginResult = Either LoginError SimConnection

-- | One plain sentence a person can act on, for the chooser's red banner.
-- 'show' on a 'LoginError' is a developer witness and belongs in the log; this
-- is what the human reads.  The grid's own wording wins when it sent any,
-- because it is the only thing that can distinguish "wrong password" from
-- "this account is suspended".  No 'LoginError' constructor carries the
-- password, so nothing here can leak one.
renderLoginFailure :: LoginError -> String
renderLoginFailure loginError = case loginError of
  LoginDenied reason message
    -- The grid's first line says only "Sorry! We couldn't log you in."; the part that helps
    -- is in the bullets below it, so the advice is ours.
    | reason == "key" -> (if blank (headline message) then "The grid refused this login." else headline message)
                         ++ " " ++ passwordRefusedAdvice
    | not (blank (paragraph message)) -> paragraph message
    | not (blank reason) -> "The grid refused this login (" ++ reason ++ ")."
    | otherwise -> "The grid refused this login."
  LoginHttpError detail -> loginServerFailure detail
  LoginXmlError _ ->
    "The login server sent a reply OpenGirl could not read. Try again in a few minutes."
  LoginTosRequired _ ->
    "This account must accept the Terms of Service before it can log in."
  LoginCriticalRequired _ ->
    "The grid has an important message this account must read before it can log in."
  LoginMfaRequired message
    | not (blank (headline message)) -> headline message
    | otherwise -> "This account needs a sign-in code from its authenticator app; log in from OpenGirl's login screen to enter it."
  LoginUpdateRequired message
    | not (blank (paragraph message)) -> paragraph message
    | otherwise -> "The grid requires a newer viewer version."
  LoginUdpError _ ->
    "Your login was accepted, but the region did not answer. It may be down, or a firewall may be blocking OpenGirl. Try again in a minute."
  where
    blank = all isSpace
    -- The complete text is already on stdout via the LOGIN FAILED line, which is where the
    -- whole of it belongs; the banner gets one line or one paragraph of it.
    headline = cut 160 . takeWhile (/= '\n') . dropWhile isSpace
    -- The grid's lines up to the first empty line or bullet, as one line: "The system is
    -- logging you out right now." alone hid "Please wait a minute before you try again."
    -- A line that only leads into the bullets goes with them.
    paragraph raw =
      let (body, rest) = break (\l -> blank l || bullet l) (dropWhile blank (lines raw))
          kept = case rest of
            (l : _) | bullet l, length body > 1 -> init body
            _ -> body
      in cut 240 (unwords (words (unwords kept)))
    bullet l = take 1 (dropWhile isSpace l) `elem` ["*", "-", "\8226", "\226"]   -- a bullet sign, decoded or as its first UTF-8 byte
    cut n text =
      let trimmed = reverse (dropWhile isSpace (reverse text))
      in if length trimmed > n then take (n - 3) trimmed ++ "..." else trimmed

-- | What to do about a refused user name or password: the end of the banner for that refusal
-- and for no other (until 2026-12-22 the chooser printed "Check the password and try again."
-- under every failure, an unplugged network cable included).
passwordRefusedAdvice :: String
passwordRefusedAdvice = "Check the user name and the password, then try again."

-- | The login request got no usable answer.  'loginRequest' writes @HTTP 1: \<exception\>@ (or
-- @HTTP exception: ...@) when there was no HTTP reply at all, else the server's status.  The
-- exception's text is http-client's dump of the whole request, so it goes to the log only; its
-- reason is what follows the request block, and only that part may be searched (the block itself
-- names its timeout setting).  Pure.
loginServerFailure :: String -> String
loginServerFailure detail
  | Just text <- noReply =
      if any (`T.isInfixOf` snd (T.breakOnEnd (T.pack "\n}") (T.pack text))) [T.pack "Timeout", T.pack "timed out"]
        then "The login server did not answer in time. Check your internet connection, or try again in a minute."
        else "OpenGirl could not reach the login server. Check your internet connection, then try again."
  | Just rest <- stripPrefix "HTTP " detail
  , (code, _) <- span isDigit rest, not (null code) =
      "The login server has a problem right now (HTTP " ++ code ++ "). Try again in a few minutes."
  | otherwise = "The login server sent an empty reply. Try again in a few minutes."
  where
    noReply = stripPrefix "HTTP 1: " detail <|> stripPrefix "HTTP exception: " detail
{-# INLINE loginServerFailure #-}

-- | A refusal that only the person can clear by agreeing to something: the
-- consent it needs and the grid's full text to show them.  The viewer never
-- answers one of these by itself.
loginConsentRequired :: LoginError -> Maybe (LoginConsent, String)
loginConsentRequired loginError = case loginError of
  LoginTosRequired message -> Just (ConsentTermsOfService, message)
  LoginCriticalRequired message -> Just (ConsentCriticalMessage, message)
  _ -> Nothing

-- | Which failures 'login' may resubmit by itself.  Only a UDP circuit that
-- did not come up (a stale circuit on the sim).  A ToS or critical-message
-- refusal is NEVER resubmitted here.  It goes back to the person.
loginRetryable :: LoginError -> Bool
loginRetryable (LoginUdpError _) = True
loginRetryable _ = False

-- ============================================================
-- Password hashing
-- ============================================================

-- | The password as it goes to the login server: "$1$" + the MD5 hex of the
-- UTF-8 bytes of its first 16 letters.  [B6] The login screen of Linden's own
-- viewer sends exactly this, so a password that signs in there signs in here:
-- its password box holds 16 characters (not bytes), a 17th is refused, a longer
-- paste is cut, and the MD5 is taken over what the box holds.  We used to hash
-- the whole text, one byte per letter: a different hash for every password with
-- more than 16 letters or with an accent.
-- Read in github.com/secondlife/viewer, release 26.4 (e960123):
-- indra/newview/skins/default/xui/en/panel_login.xml:144,
-- indra/llui/lllineeditor.cpp:1027 (typed) and :1360 (pasted),
-- indra/newview/llpanellogin.cpp:648 and :686.
hashPassword :: String -> String
hashPassword = hashLetters . take loginPasswordLetters

hashLetters :: String -> String
hashLetters sent = "$1$" ++ show (MD5.md5 (LBS.fromStrict (TE.encodeUtf8 (T.pack sent))))

-- | How many letters of a password Linden's login screen sends.
loginPasswordLetters :: Int
loginPasswordLetters = 16

-- | Canonicalize the login protocol's specific-location value.  START_LOC is
-- operator-facing and commonly names a region in human-readable form.  The
-- login server finds the region by its PLAIN name: a multi-word name sent
-- percent-encoded (@uri:Blue%20Moon%20Bay&...@) is not found and the login
-- silently falls back to another region (measured 2026-10-28: 0 of 3 multi-word
-- @%20@ starts landed, vs 8 of 8 plain-space July starts,
-- memory/lanes/lane-ALPHA_URI_START_TABLE_2026-10-28.md).  So the region goes
-- out with plain spaces, and any @%XX@ escapes an operator wrote (the launch
-- chain cannot carry spaces) are decoded first, as UTF-8.  The @uri:@ prefix
-- and the three ampersand-separated coordinates are untouched.  Idempotent for
-- every region whose decoded name holds no @%XX@ sequence (no SL region does).
effectiveStartLocation :: String -> String
effectiveStartLocation raw = case stripPrefix "uri:" raw of
  Just body
    | let (region, coordinates) = break (== '&') body
    , not (null region)
    , length (filter (== '&') coordinates) == 3 ->
        "uri:" ++ decodeRegionComponent region ++ coordinates
  _ -> raw

-- | Decode @%XX@ escapes (UTF-8 bytes) back to characters; everything else is
-- kept as written, and a malformed escape stays literal.
decodeRegionComponent :: String -> String
decodeRegionComponent region =
  T.unpack (TE.decodeUtf8With lenientDecode (BS.pack (bytesOf region)))
  where
    bytesOf [] = []
    bytesOf ('%':high:low:rest)
      | isHexDigit high && isHexDigit low =
          fromIntegral (digitToInt high * 16 + digitToInt low) : bytesOf rest
    bytesOf (character:rest) =
      BS.unpack (TE.encodeUtf8 (T.singleton character)) ++ bytesOf rest

-- ============================================================
-- XMLRPC login
-- ============================================================

-- | Build the XMLRPC login_to_simulator request parameters.  @mac@ and @id0@
-- are this machine's real hashes and the platform fields its real version
-- (see "Viewer.LoginMachine").  @agree_to_tos@ and @read_critical@ are True
-- only for a consent the person gave in the chooser.  The two-step sign-in
-- members ride along only when their names are known ('Viewer.LoginMfa');
-- a name that collided with a core member would lose to it.
buildLoginParams :: MachineIdentity -> LoginCredentials -> XmlRpcValue
buildLoginParams = buildLoginParamsWith mfaWireNames

buildLoginParamsWith :: MfaWireNames -> MachineIdentity -> LoginCredentials -> XmlRpcValue
buildLoginParamsWith names machine creds = RpcStruct
  $ flip Map.union  -- left-biased: the core members below win any name clash
      (Map.fromList (mfaRequestFields names (lcMfaCode creds) (lcMfaTrusted creds)))
  $ Map.fromList
  [ ("first",            RpcString (lcFirstName creds))
  , ("last",             RpcString (lcLastName creds))
  , ("passwd",           RpcString (hashPassword (lcPassword creds)))
  , ("start",            RpcString (effectiveStartLocation (lcStart creds)))
  , ("version",          RpcString (lcChannel creds ++ " " ++ lcVersion creds))
  , ("channel",          RpcString (lcChannel creds))
  , ("platform",         RpcString (miPlatform machine))
  , ("platform_version", RpcString (miPlatformVersion machine))
  , ("platform_string",  RpcString (miPlatformString machine))
  , ("address_size",     RpcInt 64)
  , ("mac",              RpcString (miMacHash machine))
  , ("id0",              RpcString (miId0Hash machine))
  , ("agree_to_tos",     RpcBool (ConsentTermsOfService `elem` lcConsents creds))
  , ("read_critical",    RpcBool (ConsentCriticalMessage `elem` lcConsents creds))
  , ("extended_errors",  RpcBool True)
  , ("last_exec_event",  RpcInt 0)
  , ("options",          RpcArray (map RpcString loginOptions))
  ]

loginOptions :: [String]
loginOptions =
  [ "inventory-root"
  , "inventory-skeleton"
  , "inventory-lib-root"
  , "inventory-lib-owner"
  , "inventory-skel-lib"
  , "initial-outfit"
  , "gestures"
  , "display_names"
  , "buddy-list"
  , "ui-config"
  , "login-flags"
  , "global-textures"
  , "adult_compliant"
  , "max-agent-groups"
  , "map-server-url"
  , "voice-config"
  , "event_categories"
  , "classified_categories"
  ]

-- | Perform XMLRPC login with crash recovery.
-- Fix A: If a stale circuit state file exists from a previous crash,
--   sends LogoutRequest on the old circuit before starting new login.
-- Fix B: If UseCircuitCode fails (sim has stale circuit), retries the
--   entire XMLRPC login sequence up to 3 times with increasing waits.
login :: LoginCredentials -> IO LoginResult
login creds = do
  -- Fix A: Clean up stale circuit from previous crash
  cleanupStaleCircuit
  -- The machine facts are read once and reused by every retry.
  machine <- probeMachineIdentity
  putStrLn (describeMachineIdentity machine)
  putStrLn $ "[Login] consent agree_to_tos="
    ++ show (ConsentTermsOfService `elem` lcConsents creds)
    ++ " read_critical=" ++ show (ConsentCriticalMessage `elem` lcConsents creds)
    ++ (if null (lcConsents creds) then " (no consent given)" else " (given by the person in the login menu)")
  -- Fix B: Retry full login sequence up to 3 times
  loginWithRetry machine creds Nothing Nothing 1

-- | Retry the full login (XMLRPC + UDP circuit) up to maxAttempts times.
-- Each XMLRPC login tells the login server to kick any stale session,
-- giving the sim time to clean up before our UseCircuitCode arrives.
-- A retry only follows an XMLRPC SUCCESS whose UDP circuit failed, so a typed
-- sign-in code is already spent: the retry sends the trusted value that
-- success earned instead ('loginRetryCredentials'), and the connection that
-- finally opens still hands that value back to be saved.
-- @accepted@: the last reply the grid accepted whose region never answered.
loginWithRetry :: MachineIdentity -> LoginCredentials -> Maybe MfaSecret -> Maybe XmlRpcValue -> Int -> IO LoginResult
loginWithRetry machine creds earned accepted attempt = do
  let maxAttempts = 3 :: Int
  when (attempt > 1) $
    putStrLn $ "[Login] Retry attempt " ++ show attempt ++ "/" ++ show maxAttempts
  exchanged <- loginRequest machine creds
  case exchanged of
    Left err -> do
      -- An accepted retry replaces the session before it; a refused or failed one does not.
      mapM_ logoutAcceptedReply accepted
      pure (Left err)
    Right reply -> do
      result <- parseSuccessResponse reply
      case result of
        Left err@(LoginUdpError msg) | loginRetryable err && attempt < maxAttempts -> do
          -- UseCircuitCode failed — sim likely has a stale circuit.
          -- Wait for sim to process the kick from our XMLRPC login, then retry.
          let waitSecs = attempt * 5  -- 5s, 10s
              (retryCreds, earned') = loginRetryCredentials creds earned reply
          putStrLn $ "[Login] UDP circuit failed: " ++ msg
          putStrLn $ "[Login] Waiting " ++ show waitSecs ++ "s for sim to clear stale circuit..."
          threadDelay (waitSecs * 1000000)
          loginWithRetry machine retryCreds earned' (Just reply) (attempt + 1)
        Right sc -> pure (Right sc { scMfaTrusted = scMfaTrusted sc <|> earned })
        Left err@(LoginUdpError _) -> do
          -- Giving up on a login the grid accepted: say goodbye, or the person's next
          -- try can be told "already logged in".
          logoutAcceptedReply reply
          pure (Left err)
        other -> pure other

-- | Log out the session an accepted login reply describes, when its region never
-- answered and we stop trying. The region may only be slow, so the same fire-and-forget
-- logout as 'logoutAbandonedCircuit' (2 s cap) goes to it. A reply without the circuit
-- fields sends nothing.
logoutAcceptedReply :: XmlRpcValue -> IO ()
logoutAcceptedReply reply =
  case (,,,,) <$> str "sim_ip" <*> int "sim_port" <*> int "circuit_code"
              <*> (str "session_id" >>= uuidFromString) <*> (str "agent_id" >>= uuidFromString) of
    Nothing -> pure ()
    Just (simIp, simPort, code, sessionId, agentId) -> do
      putStrLn "[Login] The region never answered: logging out the accepted session"
      _ <- timeout 2000000 $
        sendStaleLogout simIp simPort (fromIntegral code) sessionId agentId
      pure ()
  where
    str k = lookupStruct k reply >>= rpcString
    int k = case lookupStruct k reply of
      Just (RpcInt i)    -> Just i
      Just (RpcString s) -> readMaybeInt s
      _                  -> Nothing

-- | The credentials for a retry after an XMLRPC success whose UDP circuit
-- failed, and the trusted value carried so far: the value this reply earned,
-- else one an earlier attempt earned.  Pure.
loginRetryCredentials :: LoginCredentials -> Maybe MfaSecret -> XmlRpcValue
                      -> (LoginCredentials, Maybe MfaSecret)
loginRetryCredentials creds earned reply =
  let earnedNow = mfaTrustedFromReply mfaWireNames reply <|> earned
  in (loginCredentialsAfterSuccess creds earnedNow, earnedNow)
{-# INLINE loginRetryCredentials #-}

-- | Any re-login after an XMLRPC success (the UDP retry here, the caps-empty
-- re-login in the viewer): the typed code was spent on that success, so it
-- is dropped, and the trusted value it earned rides in its place.  With none
-- earned the re-login carries the saved value (or nothing), and an MFA
-- account is asked for a fresh code.  Pure.
loginCredentialsAfterSuccess :: LoginCredentials -> Maybe MfaSecret -> LoginCredentials
loginCredentialsAfterSuccess creds earned =
  creds { lcMfaCode = Nothing, lcMfaTrusted = earned <|> lcMfaTrusted creds }
{-# INLINE loginCredentialsAfterSuccess #-}

-- | The XMLRPC half of a login: build the request, POST it, classify the
-- reply.  A success is the reply's struct, before any UDP circuit is opened
-- (the mock-login-server test drives exactly this).
loginRequest :: MachineIdentity -> LoginCredentials -> IO (Either LoginError XmlRpcValue)
loginRequest machine creds = do
  putStrLn $ "[Login] Connecting to " ++ lcLoginURI creds
  putStrLn $ "[Login] Agent: " ++ maskAvatarName (lcFirstName creds ++ " " ++ lcLastName creds)
  -- Presence only, never a value.
  let present field = maybe "none" (const "present") (field creds)
      nameState name = if mfaFieldNameKnown name then "known" else "UNKNOWN"
  putStrLn $ "[LOGIN-MFA] code=" ++ present lcMfaCode
          ++ " trusted=" ++ present lcMfaTrusted
          ++ " code_name=" ++ nameState (mwCodeField mfaWireNames)
          ++ " trusted_name=" ++ nameState (mwTrustedField mfaWireNames)

  loginWithPasswordForms (postLogin creds) creds (buildLoginParams machine creds)

-- | Send the login request, and for a password with more than 16 letters maybe a second one.  [B6] The form that
-- Linden's viewer sends ('hashPassword') goes first.  Only when the grid calls it a wrong name or password (reason
-- "key") the whole text is tried, once: that is what OpenGirl used to send, and an update must not lock out
-- anyone it let in.  Every other answer stands.  The sender is an argument so that the gate can count requests.
loginWithPasswordForms :: (XmlRpcValue -> IO (Either LoginError XmlRpcValue)) -> LoginCredentials -> XmlRpcValue
                       -> IO (Either LoginError XmlRpcValue)
loginWithPasswordForms post creds params = do
  firstAnswer <- post params
  case (firstAnswer, params) of
    (Left (LoginDenied "key" _), RpcStruct fields) | not (null (drop loginPasswordLetters (lcPassword creds))) ->
      post (RpcStruct (Map.insert "passwd" (RpcString (hashLetters (lcPassword creds))) fields)) >>= signedIn "whole"
    _ -> signedIn "first 16 letters" firstAnswer
  where
    signedIn form answer = do
      either (const (pure ())) (const (putStrLn ("[Login] password form that signed in: " ++ form))) answer
      pure answer

-- | POST one login request and classify the reply.
postLogin :: LoginCredentials -> XmlRpcValue -> IO (Either LoginError XmlRpcValue)
postLogin creds params = do
  let xmlBody = encodeMethodCall "login_to_simulator" [params]
      bodyBS = BS8.pack xmlBody

  -- POST to login URI
  result <- (try $ do
    ctx <- newHttpContext
    responseRef <- newIORef (Nothing :: Maybe HttpResponse)
    let handler _h resp = writeIORef responseRef (Just resp)
    _ <- httpPost ctx 0 (lcLoginURI creds) bodyBS
           loginHttpOptions
           (appendHeader emptyHeaders "Content-Type" "text/xml")
           handler
    waitForResponse ctx responseRef
    ) :: IO (Either SomeException HttpResponse)

  case result of
    Left e ->
      pure $ Left $ LoginHttpError $ "HTTP exception: " ++ show e
    Right resp ->
      case hrStatus resp of
        st | hsStatus st >= 200 && hsStatus st < 300 ->
          case hrBody resp of
            Nothing -> pure $ Left $ LoginHttpError "Empty response body"
            Just buf -> do
              bodyBytes <- bufferToByteString buf
              pure (classifyLoginReply (BS8.unpack bodyBytes))
        st -> pure $ Left $ LoginHttpError $
          "HTTP " ++ show (hsStatus st) ++ ": " ++ hsMessage st

-- ============================================================
-- Response handling
-- ============================================================

handleLoginResponse :: String -> IO LoginResult
handleLoginResponse xml = either (pure . Left) parseSuccessResponse (classifyLoginReply xml)

-- | A login reply: the grid's refusal, or the success struct.  Pure.
classifyLoginReply :: String -> Either LoginError XmlRpcValue
classifyLoginReply xml =
  case decodeMethodResponse xml of
    Left (code, msg) ->
      Left $ LoginXmlError $
        "XMLRPC fault " ++ show code ++ ": " ++ msg
    Right val ->
      case lookupStruct "login" val >>= rpcString of
        Just "true" -> Right val
        _ -> do
          let reason = fromMaybe "unknown" (lookupStruct "reason" val >>= rpcString)
              message = fromMaybe "Login failed" (lookupStruct "message" val >>= rpcString)
          Left $ case reason of
            "tos"           -> LoginTosRequired message
            "critical"      -> LoginCriticalRequired message
            "mfa_challenge" -> LoginMfaRequired message
            "update"        -> LoginUpdateRequired message
            _               -> LoginDenied reason message
{-# INLINE classifyLoginReply #-}

-- | Should the chooser open its "Sign-in code" screen for this refusal?  The
-- grid's text when yes.  Yes for a challenge, and for a credentials refusal
-- of an attempt that carried a typed code: the public docs say that refusal
-- means "either the password or TOTP token entered was not correct", so the
-- person retypes the code (or Cancels back to the chooser to fix the
-- password) and the password's fast path is not retired.  Any other refusal
-- (already logged in, region down, a lockout) is not helped by another code,
-- so it takes the ordinary failure path.
loginMfaPrompt :: LoginCredentials -> LoginError -> Maybe String
loginMfaPrompt creds err = case err of
  LoginMfaRequired message -> Just message
  LoginDenied reason message
    | isJust (lcMfaCode creds), reason `elem` loginMfaRetypeReasons -> Just message
  _ -> Nothing
{-# INLINE loginMfaPrompt #-}

-- | The refusal reasons that mean "the password or the code was wrong".  The
-- public docs name the message ("LoginFailedAuthenticationFailed"), not the
-- reason value; "key" is the credentials refusal our login already sees.  The
-- live wrong-code case (MFA STEP 3 case 5) confirms it, and a different value
-- only costs the person one more pick of the account (that login is
-- challenged and opens the code screen).
loginMfaRetypeReasons :: [String]
loginMfaRetypeReasons = ["key"]
{-# INLINE loginMfaRetypeReasons #-}

-- | Should this refusal retire the saved one-click login (the chooser's fast
-- path)?  Only the grid's credentials refusal, reason @"key"@ ("the password
-- or the code was wrong"): the Second Life Viewer clears its saved credential
-- for that reason alone (llstartup.cpp, STATE_LOGIN_PROCESS_RESPONSE,
-- clearAuthenticator).  @"presence"@ (the agent is still logged in, or being
-- logged out, after a crash or a quick relog), @"connect"@ (region down) and
-- any other reason say nothing about the secret, and until 2026-12-17 every
-- one of them made the person pick or retype the account although the
-- password was right.  A typed code refused with "key" never reaches here:
-- 'loginMfaPrompt' sends that to the code screen first.  Pure.
loginRefusalRetiresSecret :: LoginError -> Bool
loginRefusalRetiresSecret err = case err of
  LoginDenied reason _ -> reason == "key"
  _ -> False
{-# INLINE loginRefusalRetiresSecret #-}

parseSuccessResponse :: XmlRpcValue -> IO LoginResult
parseSuccessResponse val = do
  let lu k = lookupStruct k val >>= rpcString
      luUUID k = lu k >>= uuidFromString
      -- Handle both RpcInt and RpcString for integer fields
      luInt k = case lookupStruct k val of
        Just (RpcInt i)    -> Just i
        Just (RpcString s) -> readMaybeInt s
        _                  -> Nothing

  case ( luUUID "agent_id"
       , luUUID "session_id"
       , luInt "circuit_code"
       , lu "sim_ip"
       , luInt "sim_port"
       ) of
    (Just agentId, Just sessionId, Just circuitCode, Just simIp, Just simPort) -> do
      putStrLn $ "[Login] Success! Agent: " ++ maskAvatarId (uuidToString agentId)
      putStrLn $ "[Login] Sim: " ++ simIp ++ ":" ++ show simPort
      -- Never the value: with the session id it opens the circuit (Envy 11-04).
      putStrLn "[Login] Circuit: <redacted>"

      -- [MATURITY] Duet 139: what the account may see and its content setting (llstartup.cpp:3958-3972).
      noteLoginMaturity (lu "agent_access_max") (lu "agent_region_access")
      -- [SET-HOME] Where the account's home is, for our own checks. A release build never prints it: people send us their logs.
      unless releaseBuild $ putStrLn ("[HOME] saved home at login: " ++ fromMaybe "none" (lu "home"))
      let secureSession = fromMaybe nullUUID (luUUID "secure_session_id")
          seedCap       = fromMaybe "" (lu "seed_capability")
          regionX       = fromMaybe 0 (luInt "region_x")
          regionY       = fromMaybe 0 (luInt "region_y")
          startLoc      = fromMaybe "unknown" (lu "start_location")
          lookAt        = parseLookAt (fromMaybe "[1,0,0]" (lu "look_at"))
          buddyList     = parseBuddyList val
          mapServerUrl  = fromMaybe "https://map.secondlife.com/" (lu "map-server-url")
          inventoryRoot = parseInventoryRoot val
          groupList     = parseGroupList val
          appearanceUrl = fromMaybe "" (lu "agent_appearance_service")
          invSkel       = parseInventorySkeleton val
          invRoot       = parseInventoryRoot val
          cofId         = findCOFFolder invSkel
          libLogin      = parseLibraryLogin val

      -- The server's own answer on placement: a start it could not honour (a fallback, or a full
      -- region's neighbour) shows here, next to the start we sent.
      putStrLn $ "[Login] response start_location=" ++ startLoc
              ++ " region_x=" ++ show regionX ++ " region_y=" ++ show regionY

      -- Open UDP socket to sim and send UseCircuitCode
      udpResult <- openUdpCircuit simIp (fromIntegral simPort)
                     agentId sessionId (fromIntegral circuitCode)
      case udpResult of
        Left err -> pure $ Left $ LoginUdpError err
        Right sock -> do
          -- NOTE: CompleteAgentMovement is NOT sent here anymore.
          -- It's sent from OpenGirl.hs AFTER the UDP receive loop starts,
          -- to ensure we're already listening when the sim starts streaming objects.
          when (cofId /= nullUUID) $
            putStrLn $ "[Login] COF folder: " ++ maskFolderId (uuidToString cofId)
          putStrLn $ "[Login] Inventory skeleton: " ++ show (length invSkel) ++ " folders"
          -- [LIB] the Linden Library ids are the same for every account (not private); keys = what the
          -- root / owner entries carried, so the first live login confirms the parse.
          putStrLn $ "[LIB] root=" ++ take 8 (uuidToString (llRoot libLogin))
                     ++ " owner=" ++ take 8 (uuidToString (llOwner libLogin))
                     ++ " skel=" ++ show (length (llSkel libLogin)) ++ " keys: " ++ llKeys libLogin
          pure $ Right SimConnection
            { scAgentId       = agentId
            , scSessionId     = sessionId
            , scSecureSession = secureSession
            , scCircuitCode   = fromIntegral circuitCode
            , scSimIP         = simIp
            , scSimPort       = fromIntegral simPort
            , scSeedCap       = seedCap
            , scRegionX       = regionX
            , scRegionY       = regionY
            , scStartLocation = startLoc
            , scLookAt        = lookAt
            , scBuddyList     = buddyList
            , scMapServerUrl  = mapServerUrl
            , scInventoryRoot = inventoryRoot
            , scGroupList     = groupList
            , scAppearanceUrl = appearanceUrl
            , scUdpSocket     = sock
            , scInventorySkel = invSkel
            , scCOFFolderId   = cofId
            , scMfaTrusted    = mfaTrustedFromReply mfaWireNames val
            , scLibrary       = libLogin
            }

    _ -> do
      putStrLn "[Login] Missing required fields in login response"
      pure $ Left $ LoginXmlError "Missing required fields in login response"

-- ============================================================
-- UDP Circuit Setup
-- ============================================================

-- | Open UDP socket to sim, send UseCircuitCode with retry, wait for circuit confirmation.
-- Retries up to 15 times at 3-second intervals. Returns socket only after sim responds.
openUdpCircuit :: String -> Int -> LLUUID -> LLUUID -> Word32
               -> IO (Either String NS.Socket)
openUdpCircuit simIp simPort agentId sessionId circuitCode = do
  putStrLn $ "[Login] Opening UDP circuit to " ++ simIp ++ ":" ++ show simPort

  result <- (try $ do
    let hints = NS.defaultHints { NS.addrSocketType = NS.Datagram }
    addrs <- NS.getAddrInfo (Just hints) (Just simIp) (Just (show simPort))
    case addrs of
      [] -> fail "Could not resolve sim address"
      (addr:_) -> do
        sock <- NS.socket (NS.addrFamily addr) NS.Datagram NS.defaultProtocol
        NS.connect sock (NS.addrAddress addr)
        -- Prevent WSAECONNRESET (10054) on Windows when an ICMP "port unreachable"
        -- arrives. Without this, recvfrom() fails and the socket is effectively dead.
        setSioUdpConnReset sock
        -- 4MB receive buffer — prevents packet loss during bursts and retry delay
        NS.setSocketOption sock NS.RecvBuffer (4 * 1024 * 1024)
        -- M19: RecvTimeOut is MICROSECONDS in `network`; on Windows it is
        -- divided by 1000 into the SO_RCVTIMEO millisecond DWORD, so 500 (µs)
        -- became 0ms = block forever — recv never timed out and retryCircuit's
        -- attempts 2-15 never ran. 3000000µs = 3s per attempt (matches the
        -- "(45s)" = 15*3s budget in retryCircuit's give-up message).
        NS.setSocketOption sock NS.RecvTimeOut 3000000
        let packet = buildUseCircuitCode circuitCode sessionId agentId
        retryCircuit sock packet 1
    ) :: IO (Either SomeException NS.Socket)

  case result of
    Left e -> pure $ Left $ "UDP error: " ++ show e
    Right sock -> pure $ Right sock

-- | Set SIO_UDP_CONNRESET on a Windows UDP socket.
-- This prevents recvfrom() from failing with WSAECONNRESET (10054) when
#if defined(mingw32_HOST_OS)
-- an outbound UDP packet triggers an ICMP "port unreachable" response.
setSioUdpConnReset :: NS.Socket -> IO ()
setSioUdpConnReset sock = NS.withFdSocket sock $ \fd -> do
  alloca $ \(boolPtr :: Ptr CInt) -> do
    poke boolPtr 0  -- FALSE = disable the error reporting
    alloca $ \(retPtr :: Ptr CULong) -> do
      poke retPtr 0
      let sio_udp_connreset = 0x9800000C :: CULong
      ret <- c_WSAIoctl (fromIntegral fd) sio_udp_connreset
                        (castPtr boolPtr) 4
                        nullPtr 0
                        retPtr nullPtr nullPtr
      when (ret /= 0) $
        putStrLn "[Login] WARNING: WSAIoctl SIO_UDP_CONNRESET failed"

-- SOCKET is UINT_PTR on Win64
foreign import ccall unsafe "WSAIoctl"
  c_WSAIoctl :: CUIntPtr -> CULong -> Ptr () -> CULong
             -> Ptr () -> CULong -> Ptr CULong -> Ptr () -> Ptr () -> IO CInt
#else
setSioUdpConnReset :: NS.Socket -> IO ()
setSioUdpConnReset _ = pure ()  -- Not needed on Linux/POSIX
#endif

-- | Send UseCircuitCode and wait for any sim response, retrying up to 15 times.
retryCircuit :: NS.Socket -> BS.ByteString -> Int -> IO NS.Socket
retryCircuit sock packet attempt
  | attempt > 15 = fail "UseCircuitCode: no response after 15 attempts (45s)"
  | otherwise = do
      -- First attempt: RELIABLE (0x40). Retries: RELIABLE+RESENT (0x60), same seq.
      let pkt = if attempt == 1 then packet
                else BS.cons 0x60 (BS.drop 1 packet)  -- set RESENT flag
      -- A transient send failure consumes an attempt instead of killing the
      -- process (uncaught sendBuf IOException took the viewer down 2026-07-06).
      sendR <- try (NSB.send sock pkt) :: IO (Either IOException Int)
      case sendR of
        Left e -> do
          putStrLn $ "[Login] UseCircuitCode send failed (attempt " ++ show attempt ++ "/15): " ++ show e
          threadDelay 3000000  -- match the 3s recv-timeout pacing before retrying
          retryCircuit sock packet (attempt + 1)
        Right _ -> do
          putStrLn $ "[Login] UseCircuitCode sent (attempt " ++ show attempt ++ "/15)"
          -- Wait for ANY response from sim (3-second timeout via SO_RCVTIMEO)
          resp <- try (NSB.recv sock 65536) :: IO (Either SomeException BS.ByteString)
          case resp of
            Right bs | not (BS.null bs) -> do
              putStrLn $ "[Login] Circuit confirmed (" ++ show (BS.length bs) ++ " bytes from sim)"
              pure sock
            _ -> retryCircuit sock packet (attempt + 1)

-- | Build UseCircuitCode UDP message (message ID 0xFFFF0003).
buildUseCircuitCode :: Word32 -> LLUUID -> LLUUID -> BS.ByteString
buildUseCircuitCode circuitCode sessionId agentId =
  BS.pack $ concat
    [ [0x40]                      -- flags: reliable (0x40)
    , packU32BE 1                 -- sequence number
    , [0]                         -- extra (no appended acks)
    , [0xFF, 0xFF, 0x00, 0x03]   -- UseCircuitCode message ID
    , packU32LE circuitCode       -- CircuitCode.Code
    , uuidBytes sessionId         -- CircuitCode.SessionID
    , uuidBytes agentId           -- CircuitCode.ID (agent_id)
    ]

-- | Send CompleteAgentMovement after circuit is established.
sendCompleteAgentMovement :: NS.Socket -> LLUUID -> LLUUID -> Word32 -> IO ()
sendCompleteAgentMovement sock agentId sessionId circuitCode = do
  let packet = BS.pack $ concat
        [ [0x40]                        -- flags: reliable
        , packU32BE 2                   -- sequence number 2
        , [0]                           -- no appended acks
        , [0xFF, 0xFF, 0x00, 0xF9]     -- CompleteAgentMovement msg ID
        , uuidBytes agentId             -- AgentData.AgentID
        , uuidBytes sessionId           -- AgentData.SessionID
        , packU32LE circuitCode         -- AgentData.CircuitCode
        ]
  sendR <- try (NSB.send sock packet) :: IO (Either IOException Int)
  case sendR of
    Left e ->
      -- Non-fatal: the frame-300 auto-recovery (resendCompleteAgentMovement)
      -- re-sends CAM if the receiver never came up.
      putStrLn $ "[Login] CompleteAgentMovement send FAILED (recovery will resend): " ++ show e
    Right _ ->
      putStrLn $ "[Login] CompleteAgentMovement sent (" ++ show (BS.length packet) ++ " bytes)"

-- ============================================================
-- Helpers
-- ============================================================

-- | The login POST's HTTP options: sent once, with a 90 s response timeout.
--
-- The Second Life Viewer never re-sends a login by itself
-- (lllogininstance.cpp, LOGIN_MAX_RETRIES = 0: "Viewer should not
-- automatically retry login") and waits LoginSRVTimeout = 90 s for the reply
-- (lllogininstance.cpp around line 277, settings.xml).  A resubmitted POST can
-- also re-send a one-time code the first attempt already spent, and a grid
-- that is slow under load gets every request again.  A failure is shown to
-- the person, who presses Log in again.  (loginWithRetry's own retry of a
-- failed UDP circuit is separate and unchanged.)
loginHttpOptions :: HttpOptions
loginHttpOptions = defaultHttpOptions { optTimeout = 90, optRetries = 0 }

-- | Poll for HTTP response with a 100-second deadline (just past
-- loginHttpOptions' 90 s timeout, so the HTTP layer's own error wins).
-- Without the deadline, a dropped connection can loop forever.
waitForResponse :: HttpContext -> IORef (Maybe HttpResponse) -> IO HttpResponse
waitForResponse ctx ref = do
  t0 <- getCurrentTime
  let go = do
        _ <- httpUpdate ctx
        mr <- readIORef ref
        case mr of
          Just r  -> pure r
          Nothing -> do
            now <- getCurrentTime
            let elapsed = realToFrac (diffUTCTime now t0) :: Double
            if elapsed > 100
              then fail "waitForResponse: timed out after 100 seconds"
              else do
                threadDelay 10000  -- 10ms poll
                go
  go

-- | Pack Word32 as 4 bytes big-endian.
packU32BE :: Word32 -> [Word8]
packU32BE w =
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 8)
  , fromIntegral w
  ]

-- | Pack Word32 as 4 bytes little-endian.
packU32LE :: Word32 -> [Word8]
packU32LE w =
  [ fromIntegral w
  , fromIntegral (w `shiftR` 8)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 24)
  ]

-- | Extract 16 raw bytes from a UUID.
uuidBytes :: LLUUID -> [Word8]
uuidBytes uuid =
  let s = filter (/= '-') (uuidToString uuid)
  in hexStringToBytes s

hexStringToBytes :: String -> [Word8]
hexStringToBytes [] = []
hexStringToBytes (a:b:rest) = hexToByte a b : hexStringToBytes rest
hexStringToBytes _ = []

hexToByte :: Char -> Char -> Word8
hexToByte a b = fromIntegral (hexDigit a * 16 + hexDigit b)
  where
    hexDigit c
      | c >= '0' && c <= '9' = fromEnum c - fromEnum '0'
      | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
      | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
      | otherwise = 0

parseLookAt :: String -> (Float, Float, Float)
parseLookAt s =
  let cleaned = filter (`notElem` "[] ") s
      parts = splitOn ',' cleaned
  in case mapM readMaybeFloat parts of
    Just [x, y, z] -> (x, y, z)
    _               -> (1, 0, 0)

splitOn :: Char -> String -> [String]
splitOn _ [] = []
splitOn c s = let (w, rest) = break (== c) s
              in w : case rest of
                       []    -> []
                       (_:r) -> splitOn c r

readMaybeInt :: String -> Maybe Int
readMaybeInt s = case reads s of
  [(v, "")] -> Just v
  _         -> Nothing

readMaybeFloat :: String -> Maybe Float
readMaybeFloat s = case reads s of
  [(v, "")] -> Just v
  _         -> Nothing

-- | Parse inventory-skeleton from login response.
-- Returns list of InventoryFolder.
parseInventorySkeleton :: XmlRpcValue -> [InventoryFolder]
parseInventorySkeleton = parseSkeletonKey "inventory-skeleton"

-- | The Library fields of the login reply. Tolerant: a field that is missing or shaped otherwise gives a
-- null id / [] (no Library row), never a failed login. The inner key names are read from no live reply
-- yet (paper risk 1), so an entry whose expected key is absent falls back to its ONLY UUID-valued
-- string, and 'llKeys' names what each entry carried for the first live login to confirm.
parseLibraryLogin :: XmlRpcValue -> LibraryLogin
parseLibraryLogin val = LibraryLogin
  { llRoot  = firstUuid "inventory-lib-root" "folder_id"
  , llOwner = firstUuid "inventory-lib-owner" "agent_id"
  , llSkel  = parseSkeletonKey "inventory-skel-lib" val
  , llKeys  = unwords [ k ++ "=" ++ innerKeys k | k <- ["inventory-lib-root", "inventory-lib-owner"] ]
  }
  where
    firstEntry k = case lookupStruct k val of
      Just (RpcArray (e:_)) -> Just e
      _ -> Nothing
    firstUuid k name = case firstEntry k of
      Just e@(RpcStruct m) -> case lookupStruct name e >>= rpcString >>= uuidFromString of
        Just u -> u
        Nothing -> case [ u | RpcString s <- Map.elems m, Just u <- [uuidFromString s] ] of
          [u] -> u
          _ -> nullUUID
      _ -> nullUUID
    innerKeys k = case firstEntry k of
      Just (RpcStruct m) -> if Map.null m then "{}" else foldr1 (\a b -> a ++ "," ++ b) (Map.keys m)
      Just _ -> "?"
      Nothing -> "-"

-- | One skeleton-shaped login field (a list of folder entries) by its key.
parseSkeletonKey :: String -> XmlRpcValue -> [InventoryFolder]
parseSkeletonKey key val =
  case lookupStruct key val of
    Just (RpcArray entries) ->
      [ InventoryFolder fid pid name tdef
      | entry <- entries
      , Just fidStr <- [lookupStruct "folder_id" entry >>= rpcString]
      , Just fid    <- [uuidFromString fidStr]
      , let pidStr = fromMaybe "" (lookupStruct "parent_id" entry >>= rpcString)
            pid    = fromMaybe nullUUID (uuidFromString pidStr)
            name   = fromMaybe "" (lookupStruct "name" entry >>= rpcString)
            tdef   = fromMaybe (-1) (lookupStruct "type_default" entry >>= rpcInt)
      ]
    _ -> []

-- | Parse inventory-root from login response. Returns root folder UUID.
parseInventoryRoot :: XmlRpcValue -> LLUUID
parseInventoryRoot val =
  case lookupStruct "inventory-root" val of
    Just (RpcArray (entry:_)) ->
      fromMaybe nullUUID (lookupStruct "folder_id" entry >>= rpcString >>= uuidFromString)
    _ -> nullUUID

-- | Find the Current Outfit Folder (type_default = 46) in inventory skeleton.
findCOFFolder :: [InventoryFolder] -> LLUUID
findCOFFolder folders =
  case filter (\f -> ifTypeDefault f == 46) folders of
    (f:_) -> ifFolderId f
    []    -> nullUUID

-- | Parse buddy-list from login response.
-- Returns list of (buddy_id, rights_given, rights_has).
parseBuddyList :: XmlRpcValue -> [(String, Int, Int)]
parseBuddyList val =
  case lookupStruct "buddy-list" val of
    Just (RpcArray entries) ->
      [ (bid, rGiven, rHas)
      | entry <- entries
      , Just bid    <- [lookupStruct "buddy_id" entry >>= rpcString]
      , let rGiven = fromMaybe 0 (lookupStruct "buddy_rights_given" entry >>= rpcInt)
      , let rHas   = fromMaybe 0 (lookupStruct "buddy_rights_has" entry >>= rpcInt)
      ]
    _ -> []

-- | Parse group-list from login response.
-- Returns list of (group_id, group_name, group_title).
parseGroupList :: XmlRpcValue -> [(String, String, String)]
parseGroupList val =
  case lookupStruct "group-list" val of
    Just (RpcArray entries) ->
      [ (gid, gname, gtitle)
      | entry <- entries
      , Just gid    <- [lookupStruct "group_id" entry >>= rpcString]
      , let gname  = fromMaybe "(unknown)" (lookupStruct "group_name" entry >>= rpcString)
      , let gtitle = fromMaybe "" (lookupStruct "group_title" entry >>= rpcString)
      ]
    _ -> []

-- ============================================================
-- Circuit state persistence (crash recovery)
-- ============================================================

circuitStateFile :: String
#if defined(mingw32_HOST_OS)
-- Beside the exe (cwd = exe dir, OpenGirl.hs:3401). A friend PC has no LocalDir,
-- so the old path silently turned crash recovery off there (FRESHPC row 5).
circuitStateFile = "circuit_state.txt"
#else
circuitStateFile = "/tmp/opengirlH_circuit_state.txt"
#endif

-- | Save circuit state after successful login.
-- Called from OpenGirl after login succeeds. If the process crashes,
-- the next launch reads this file and sends LogoutRequest on the old circuit.
saveCircuitState :: SimConnection -> IO ()
saveCircuitState sc = do
  let content = unlines
        [ scSimIP sc
        , show (scSimPort sc)
        , show (scCircuitCode sc)
        , uuidToString (scSessionId sc)
        , uuidToString (scAgentId sc)
        ]
  -- R2-20: tolerate an unwritable circuitStateFile (a read-only install
  -- folder). The sibling clearCircuitState already wraps try;
  -- without it an IOException here propagated on the login-success path (and
  -- TeleportResume) and aborted post-login startup. Crash-recovery is best-effort.
  result <- try (writeFile circuitStateFile content) :: IO (Either SomeException ())
  case result of
    Right () -> putStrLn "[Login] Circuit state saved for crash recovery"
    Left e   -> putStrLn ("[Login] Circuit state save failed (non-fatal): " ++ show e)

-- | Remove circuit state file on clean shutdown.
clearCircuitState :: IO ()
clearCircuitState = do
  _ <- try (writeFile circuitStateFile "") :: IO (Either SomeException ())
  return ()

-- | If a circuit state file exists from a previous crash, open a UDP socket
-- to the old sim and send LogoutRequest to free the stale circuit.
cleanupStaleCircuit :: IO ()
cleanupStaleCircuit = do
  content <- (try $ do
    h <- openFile circuitStateFile ReadMode
    s <- hGetContents' h
    hClose h
    return s
    ) :: IO (Either SomeException String)
  case content of
    Right raw | length raw > 5 -> do  -- non-empty (not cleared)
      putStrLn "[Login] Found stale circuit state from previous crash"
      case lines raw of
        (simIp : portStr : codeStr : sessStr : agentStr : _)
          | Just port <- readMaybeInt portStr
          , Just code <- readMaybeInt codeStr
          , Just sessId <- uuidFromString sessStr
          , Just agentId <- uuidFromString agentStr
          -> do
            putStrLn $ "[Login] Sending LogoutRequest to stale circuit at "
                     ++ simIp ++ ":" ++ show port
            -- Hard 2s timeout: sendStaleLogout can hang on Windows
            -- if recv blocks in an uninterruptible FFI call
            _ <- timeout 2000000 $
              sendStaleLogout simIp port (fromIntegral code) sessId agentId
            clearCircuitState
        _ -> do
          putStrLn "[Login] Stale circuit file malformed, clearing"
          clearCircuitState
    _ -> return ()  -- file doesn't exist or is empty — no stale circuit

-- | Send a LogoutRequest to a sim using saved circuit info from a previous crash.
-- Opens a fresh UDP socket, sends the packet, waits briefly for ACK, closes socket.
sendStaleLogout :: String -> Int -> Word32 -> LLUUID -> LLUUID -> IO ()
sendStaleLogout simIp simPort circuitCode sessionId agentId = do
  result <- (try $ do
    let hints = NS.defaultHints { NS.addrSocketType = NS.Datagram }
    addrs <- NS.getAddrInfo (Just hints) (Just simIp) (Just (show simPort))
    case addrs of
      [] -> putStrLn "[Login] Could not resolve old sim address"
      (addr:_) -> do
        sock <- NS.socket (NS.addrFamily addr) NS.Datagram NS.defaultProtocol
        NS.connect sock (NS.addrAddress addr)
        setSioUdpConnReset sock
        -- Send UseCircuitCode first (seq=1) to re-establish the circuit identity
        let useCircuit = buildUseCircuitCode circuitCode sessionId agentId
        _ <- NSB.send sock useCircuit
        -- Brief pause for sim to process
        threadDelay 100000  -- 100ms
        -- Send LogoutRequest (seq=2)
        let logoutPkt = BS.pack $ concat
              [ [0x40]                        -- RELIABLE
              , packU32BE 2                   -- seq 2
              , [0]                           -- no appended acks
              , [0xFF, 0xFF, 0x00, 0xFC]     -- LogoutRequest (Low #252)
              , uuidBytes agentId
              , uuidBytes sessionId
              ]
        _ <- NSB.send sock logoutPkt
        putStrLn "[Login] Stale LogoutRequest sent (fire-and-forget)"
        -- Don't wait for reply — recv can hang on Windows FFI.
        -- The sim will process the logout regardless.
        NS.close sock
    ) :: IO (Either SomeException ())
  case result of
    Left e -> putStrLn $ "[Login] Stale circuit cleanup failed (non-fatal): " ++ show e
    Right () -> return ()

-- | Log out a session we are about to abandon: the seed caps came back empty and the
-- viewer logs in again (Duet 138 protocol audit, rows S2-10 / S2-4, 2026-12-17). Before
-- this the abandoned session was only forgotten, so the grid kept a ghost of it while the
-- re-login ran, and could answer that re-login "already logged in" (reason presence).
-- The socket is closed first, so from the sim's side this is the crash case, and the
-- logout is the crash recovery's own: UseCircuitCode + LogoutRequest from a fresh socket,
-- fire-and-forget, capped at 2 s.
logoutAbandonedSession :: SimConnection -> IO ()
logoutAbandonedSession sc =
  logoutAbandonedCircuit (scSimIP sc) (scSimPort sc) (scCircuitCode sc) (scSessionId sc) (scAgentId sc)

-- | The send half of 'logoutAbandonedSession', on plain fields so relogin-logout-selftest
-- can aim it at a stub sim.
logoutAbandonedCircuit :: String -> Word16 -> Word32 -> LLUUID -> LLUUID -> IO ()
logoutAbandonedCircuit simIp simPort circuitCode sessionId agentId = do
  putStrLn $ "[Login] Caps empty: logging out the abandoned session at " ++ simIp ++ ":"
           ++ show simPort ++ " before the re-login"
  _ <- timeout 2000000 $
    sendStaleLogout simIp (fromIntegral simPort) circuitCode sessionId agentId
  pure ()
