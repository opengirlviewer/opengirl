{-# LANGUAGE OverloadedStrings #-}

-- | Two-step sign-in (a 6-digit code from an authenticator app) at login.
--
-- Only accounts that turned it on are asked.  The grid refuses the first
-- login with reason @mfa_challenge@; the person types the code in the
-- chooser's "Sign-in code" screen; the retry carries it.  A success reply
-- carries a value that keeps this viewer trusted for that account for 30
-- days, saved on the profile and sent back by every later login.
--
-- Wire names and rules are from Linden Lab's public login-MFA page,
-- https://wiki.secondlife.com/wiki/User:Brad_Linden/Login_MFA (read in a
-- browser 2026-11-12; design: LocalDir/mfa/MFA_DESIGN_2026-11-12.md):
-- request @token@ (the typed code, "" when not answering a challenge) and
-- @mfa_hash@ (the saved value, "" when none), both on EVERY login -- a request
-- without them reads as a viewer without MFA support; the reply's optional
-- @mfa_hash@ is the value to save.
module Viewer.LoginMfa
  ( MfaSecret
  , mfaSecret
  , mfaSecretString
  , MfaWireNames(..)
  , mfaUnknownName
  , mfaWireNames
  , mfaFieldNameKnown
  , mfaCodeScreenAvailable
  , normaliseMfaCode
  , mfaCodeRefusal
  , mfaRequestFields
  , mfaTrustedFromReply
  , mfaCodeMaxAgeSeconds
  , mfaCodeFresh
  ) where

import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, diffUTCTime)

import LLXml.XMLRPC (XmlRpcValue(..), lookupStruct, rpcString)

-- | A typed code or a trusted value.  Never printable: it must not reach a
-- log, the console, a failure note or a test failure.
newtype MfaSecret = MfaSecret String
  deriving (Eq)

instance Show MfaSecret where
  show _ = "MfaSecret<redacted>"

-- | Blank is no secret at all.
mfaSecret :: String -> Maybe MfaSecret
mfaSecret raw
  | all isSpace raw = Nothing
  | otherwise = Just (MfaSecret raw)
{-# INLINE mfaSecret #-}

mfaSecretString :: MfaSecret -> String
mfaSecretString (MfaSecret raw) = raw
{-# INLINE mfaSecretString #-}

-- | The request field that carries the typed code, and the reply field (sent
-- back on later logins) that holds the 30-day trusted value.
data MfaWireNames = MfaWireNames
  { mwCodeField :: !String
  , mwTrustedField :: !String
  } deriving (Eq, Show)

mfaUnknownName :: String
mfaUnknownName = "UNKNOWN-STEP0"
{-# INLINE mfaUnknownName #-}

-- | THE one place the two names live (public docs, see the module header).
mfaWireNames :: MfaWireNames
mfaWireNames = MfaWireNames
  { mwCodeField = "token"
  , mwTrustedField = "mfa_hash"
  }
{-# INLINE mfaWireNames #-}

-- | A name that may go on the wire: filled in, and a plain identifier (a
-- typo'd paste with a space or quote in it does not qualify).
mfaFieldNameKnown :: String -> Bool
mfaFieldNameKnown name =
  name /= mfaUnknownName
    && not (null name)
    && all (\c -> isAlphaNum c || c == '_' || c == '-') name
{-# INLINE mfaFieldNameKnown #-}

-- | The chooser asks for a code only when the code can be sent (always, with
-- the names above; kept as the guard for a names edit gone wrong).
mfaCodeScreenAvailable :: MfaWireNames -> Bool
mfaCodeScreenAvailable = mfaFieldNameKnown . mwCodeField
{-# INLINE mfaCodeScreenAvailable #-}

mfaCodeRefusal :: Text
mfaCodeRefusal = "Type the 6 digits from your authenticator app."
{-# INLINE mfaCodeRefusal #-}

-- | What the person typed, as the grid wants it.  Some apps show the code as
-- two groups of three, so spaces are dropped; then exactly six digits.
normaliseMfaCode :: Text -> Either Text MfaSecret
normaliseMfaCode typed =
  let digits = T.filter (not . isSpace) typed
  in if T.length digits == 6 && T.all isDigit digits
       then Right (MfaSecret (T.unpack digits))
       else Left mfaCodeRefusal
{-# INLINE normaliseMfaCode #-}

-- | The extra login request members.  Every field with a known name goes out
-- on every login, carrying "" when there is no value: the docs read a request
-- without them as a viewer that does not support MFA.  A name that is not a
-- known identifier is never sent.
mfaRequestFields
  :: MfaWireNames -> Maybe MfaSecret -> Maybe MfaSecret -> [(String, XmlRpcValue)]
mfaRequestFields names code trusted =
  [ (name, RpcString (maybe "" mfaSecretString value))
  | (name, value) <- [(mwCodeField names, code), (mwTrustedField names, trusted)]
  , mfaFieldNameKnown name ]
{-# INLINE mfaRequestFields #-}

-- | The trusted value in a success reply, when the name is known.
mfaTrustedFromReply :: MfaWireNames -> XmlRpcValue -> Maybe MfaSecret
mfaTrustedFromReply names reply
  | mfaFieldNameKnown (mwTrustedField names) =
      lookupStruct (mwTrustedField names) reply >>= rpcString >>= mfaSecret
  | otherwise = Nothing
{-# INLINE mfaTrustedFromReply #-}

-- | How old the chooser's one-shot code file may be when the viewer reads it.
mfaCodeMaxAgeSeconds :: Int
mfaCodeMaxAgeSeconds = 120
{-# INLINE mfaCodeMaxAgeSeconds #-}

-- | @mfaCodeFresh now written@: written at most 120 s ago (and not in the
-- future by more than a clock tick).
mfaCodeFresh :: UTCTime -> UTCTime -> Bool
mfaCodeFresh now written =
  let age = realToFrac (diffUTCTime now written) :: Double
  in age <= fromIntegral mfaCodeMaxAgeSeconds && age >= -2
{-# INLINE mfaCodeFresh #-}
