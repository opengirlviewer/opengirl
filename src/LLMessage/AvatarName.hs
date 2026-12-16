-- | LLAvatarName replacement — avatar display name data class.
-- Replaces llavatarname.h.
module LLMessage.AvatarName
  ( AvatarName(..)
  , emptyAvatarName
  , getCompleteName
  , getLegacyName
  , getDisplayName
  , getUserName
  , getAccountName
  , isValidName
  , isDisplayNameDefault
  , avatarNameFromLegacy
  ) where

import Data.Char (toLower)
import Data.List (intercalate, isPrefixOf)

-- | Avatar name record, matching LLAvatarName member variables.
data AvatarName = AvatarName
  { anUsername          :: !String    -- ^ "bobsmith123" or "james.linden"
  , anDisplayName       :: !String    -- ^ "Jose Sanchez" or "James Linden"
  , anLegacyFirstName  :: !String    -- ^ "James" or "bobsmith123"
  , anLegacyLastName   :: !String    -- ^ "Linden" or "Resident"
  , anIsDisplayNameDefault :: !Bool  -- ^ display name matches legacy name
  , anIsTemporaryName  :: !Bool      -- ^ placeholder "???" entry
  , anExpires          :: !Double    -- ^ UNIX epoch seconds, expiration
  , anNextUpdate       :: !Double    -- ^ UNIX epoch seconds, next name change allowed
  } deriving (Show, Eq)

-- | Empty/default avatar name.
emptyAvatarName :: AvatarName
emptyAvatarName = AvatarName "" "" "" "" True False 0 0

-- | Get the complete display name (display + username).
-- If use_parentheses, format as "Display Name (username)".
getCompleteName :: Bool -> AvatarName -> String
getCompleteName useParens an
  | anIsTemporaryName an = "???"
  | anIsDisplayNameDefault an = getLegacyName an
  | useParens = anDisplayName an ++ " (" ++ getUserName False an ++ ")"
  | otherwise = anDisplayName an ++ " " ++ getUserName False an

-- | Get the legacy "First Last" name. Trims "Resident" suffix for
-- single-name accounts.
getLegacyName :: AvatarName -> String
getLegacyName an
  | null (anLegacyLastName an) || anLegacyLastName an == "Resident"
    = anLegacyFirstName an
  | otherwise
    = anLegacyFirstName an ++ " " ++ anLegacyLastName an

-- | Get the display name.
getDisplayName :: AvatarName -> String
getDisplayName = anDisplayName

-- | Get the username. If lowercase is True, forces lowercase.
getUserName :: Bool -> AvatarName -> String
getUserName lc an =
  let uname = anUsername an
  in if lc then map toLower uname else uname

-- | Get the account name (same as username).
getAccountName :: AvatarName -> String
getAccountName = anUsername

-- | Check if the name is valid (non-temporary and not expired).
isValidName :: Double -> AvatarName -> Bool
isValidName maxUnrefreshed an =
  not (anIsTemporaryName an) && anExpires an >= maxUnrefreshed

-- | Check if display name is the default (matches legacy).
isDisplayNameDefault :: AvatarName -> Bool
isDisplayNameDefault = anIsDisplayNameDefault

-- | Construct from a legacy "First Last" string.
avatarNameFromLegacy :: String -> AvatarName
avatarNameFromLegacy fullName =
  let (first, rest) = break (== ' ') fullName
      lastN = if null rest then "Resident" else drop 1 rest
      uname = if lastN == "Resident"
              then map toLower first
              else map toLower first ++ "." ++ map toLower lastN
  in AvatarName
    { anUsername = uname
    , anDisplayName = fullName
    , anLegacyFirstName = first
    , anLegacyLastName = lastN
    , anIsDisplayNameDefault = True
    , anIsTemporaryName = False
    , anExpires = 0
    , anNextUpdate = 0
    }
