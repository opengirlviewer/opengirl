-- | Pure redaction for what the viewer prints: launch-manifest environment
-- values, capability URLs, and the log masks below (residents' names and
-- UUIDs, the Windows user folder inside a path).
module Viewer.LaunchManifest
  ( redactLaunchManifestEnv
  , redactCapUrl
  , maskAvatarId
  , maskAvatarName
  , maskUuidsIn
  , maskUserPath
  , maskFreeText
  , maskGroupId
  , animStateKeysLine
  , logLineHasKey
  , storeOrphanUuidField
  , logTag
  ) where

import Data.Bits (xor, (.&.))
import Data.Char (isHexDigit, toLower, toUpper)
import Data.List (isInfixOf, isPrefixOf, tails)
import Data.Word (Word32)
import Numeric (showHex)


-- | Preserve the environment-variable name for provenance while ensuring
-- token/key-shaped values never reach stdout or any manifest file.
redactLaunchManifestEnv :: (String, String) -> (String, String)
redactLaunchManifestEnv pair@(name, _)
  | any (`isInfixOf` map toUpper name) ["TOKEN", "KEY"] =
      (name, "<redacted>")
  | otherwise = pair
{-# INLINE redactLaunchManifestEnv #-}

-- | Scheme + host (+ port) of a capability URL, never its path or query: the
-- path holds the cap UUID, a bearer secret for the session, and friends post
-- their logs to a shared channel (Envy 11-04). No "://" prints "<unparsed>".
redactCapUrl :: String -> String
redactCapUrl url =
  let (scheme, rest) = break (== ':') url
  in if "://" `isPrefixOf` rest
       then scheme ++ "://" ++ takeWhile (\c -> c /= '/' && c /= '?') (drop 3 rest) ++ "/..."
       else "<unparsed>"
{-# INLINE redactCapUrl #-}

-- ---------------------------------------------------------------------------
-- Log masks: the plain log is what a person attaches to a public bug report.
-- A resident's name or key, and the Windows user folder, never reach it.
-- ---------------------------------------------------------------------------

-- | Four hex digits: the low 16 bits of FNV-1a (32-bit) over the lower-cased
-- text. Stable across runs and across the Haskell and engine logs (the engine's
-- log_mask.h computes the same value), so one avatar keeps one tag in a log; 16
-- bits cannot be turned back into the key or the name.
logTag :: String -> String
logTag s =
  let h = foldl (\acc c -> (acc `xor` fromIntegral (fromEnum (toLower c) .&. 0xFF)) * 16777619)
                (2166136261 :: Word32) s
      x = showHex (h .&. 0xFFFF) ""
  in replicate (4 - length x) '0' ++ x
{-# INLINE logTag #-}

-- | A resident's UUID (36-character text form) as @av#xxxx@.
maskAvatarId :: String -> String
maskAvatarId u = "av#" ++ logTag u
{-# INLINE maskAvatarId #-}

-- | A resident's name (legacy or display) as @name#xxxx@.
maskAvatarName :: String -> String
maskAvatarName n = "name#" ++ logTag n
{-# INLINE maskAvatarName #-}

-- | Every 36-character UUID inside a string (a path, a key list) as @av#xxxx@;
-- everything else unchanged.
maskUuidsIn :: String -> String
maskUuidsIn [] = []
maskUuidsIn str@(c : cs)
  | isUuidText (take 36 str) = maskAvatarId (take 36 str) ++ maskUuidsIn (drop 36 str)
  | otherwise = c : maskUuidsIn cs
  where
    isUuidText u = length u == 36 && and [ if i `elem` [8, 13, 18, 23 :: Int] then ch == '-' else isHexDigit ch
                                        | (i, ch) <- zip [0 ..] u ]
{-# INLINE maskUuidsIn #-}

-- | The folder name after @\\Users\\@ (or @/Users/@, @/home/@), any case, either
-- slash, as @<user>@; a path without one comes back unchanged.
maskUserPath :: String -> String
maskUserPath = go
  where
    go [] = []
    go str@(c : cs)
      | Just n <- userPrefix str =
          let (pre, rest) = splitAt n str
              (_, after) = break (`elem` "\\/") rest
          in pre ++ "<user>" ++ go after
      | otherwise = c : go cs
    userPrefix str = case [ length p | p <- ["\\users\\", "\\users/", "/users\\", "/users/", "/home/"]
                                     , p `isPrefixOf` map toLower (take (length p) str) ] of
      (n : _) -> Just n
      []      -> Nothing
{-# INLINE maskUserPath #-}

-- | Another resident's free text (a profile's about text) as its length only.
maskFreeText :: String -> String
maskFreeText t = "<text " ++ show (length t) ++ " chars>"
{-# INLINE maskFreeText #-}

-- | A group's UUID (36-character text form) as @grp#xxxx@. A land group is not a
-- resident, but the parcel line prints it beside the owner and on group-owned land
-- it IS the owner key, so it gets the same treatment under its own prefix.
maskGroupId :: String -> String
maskGroupId u = "grp#" ++ logTag u
{-# INLINE maskGroupId #-}

-- | The frame-200 animation diagnostic's key list. Every key is an avatar's UUID
-- (36-character text form), ours and everyone else's, so each prints as @av#xxxx@;
-- before 2026-12-15 this line printed the first 8 hex digits of each key.
animStateKeysLine :: [String] -> String
animStateKeysLine keys = "[ANIM-DIAG] animState keys=" ++ show (map maskAvatarId keys)
{-# INLINE animStateKeysLine #-}

-- | Does a log line still carry a key? True when the line holds the whole
-- 36-character UUID, its first 18 characters (8-4-4, the engine's short form) or
-- its first 8 hex digits, in any letter case. The gate's reader for the masked
-- printers: a line that passes this for a foreign key is a leak.
logLineHasKey :: String -> String -> Bool
logLineHasKey uuid36 line =
  let low = map toLower
      l   = low line
      has needle = not (null needle) && any (low needle `isPrefixOf`) (tails l)
  in has (take 8 uuid36)
{-# INLINE logLineHasKey #-}

-- | The @:uuid=@ field of a [STORE-ORPHAN] row: the orphan's own key (36-character
-- text form; Nothing = the bytes did not parse) as @av#xxxx@. The row cannot tell an
-- avatar orphan from an object one, so every orphan key is masked (Envy 2026-12-15:
-- no foreign avatar key in clear in any log line). The mesh id beside it is an asset
-- id and stays as it is.
storeOrphanUuidField :: Maybe String -> String
storeOrphanUuidField u = ":uuid=" ++ maybe "invalid" maskAvatarId u
{-# INLINE storeOrphanUuidField #-}
