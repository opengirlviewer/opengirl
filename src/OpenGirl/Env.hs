-- | [NAME-SCRUB 2026-12-16] The project was renamed to OpenGirl, and every environment
-- setting is now read under its OPENGIRL_* name. An existing setup that still sets the
-- pre-rename name keeps working: 'adoptLegacyEnv', the first statement of every executable's
-- @main@, copies each old-prefix variable to its OPENGIRL_* name when that name is unset or
-- empty (the new name wins when both are set). The old variable is left in place, so code
-- that looks a name up from a config file (e.g. ellie-provider.json's credential_env) still
-- finds an old name there.
--
-- The engine DLL reads its settings through @og_getenv@ (engine/opengirl_env.h), which does
-- the same fallback on its own, because on Windows the C runtime keeps a separate copy of the
-- environment that this module's setEnv does not reach. Scripts use tools/opengirl_env.ps1
-- and tools/opengirl_env.sh.
--
-- 'legacyEnvPrefix' below is the one place this module spells the old prefix: it is on the
-- name-scrub allow list (tools/name_scrub/ALLOW_LIST.md).
module OpenGirl.Env
  ( adoptLegacyEnv
  , adoptedLegacyEnv
  , legacyEnvLine
  , legacyEnvPrefix
  , currentEnvPrefix
  , isOurEnvName
  ) where

import Control.Exception (SomeException, try)
import Data.Char (toUpper)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (intercalate, isPrefixOf)
import System.Environment (getEnvironment, lookupEnv, setEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | The pre-rename prefix, still accepted as a fallback.
legacyEnvPrefix :: String
legacyEnvPrefix = "BABYGIRL_"

-- | The current prefix.
currentEnvPrefix :: String
currentEnvPrefix = "OPENGIRL_"

-- | Is this variable name one of ours, under either prefix? (Case-insensitive: Windows
-- variable names are.)
isOurEnvName :: String -> Bool
isOurEnvName k = any (`isPrefixOf` map toUpper k) [currentEnvPrefix, legacyEnvPrefix]

{-# NOINLINE adoptedRef #-}
adoptedRef :: IORef [(String, Bool)]
adoptedRef = unsafePerformIO (newIORef [])

-- | What the last 'adoptLegacyEnv' found: one entry per old-prefix variable, its new name
-- and whether its value was adopted (False = the new name was already set and wins).
adoptedLegacyEnv :: IO [(String, Bool)]
adoptedLegacyEnv = readIORef adoptedRef

-- | One log line naming every old-prefix variable 'adoptLegacyEnv' found, or Nothing when
-- there was none. The viewer prints it at startup, so a log shows that an old name was honoured.
legacyEnvLine :: IO (Maybe String)
legacyEnvLine = do
  xs <- adoptedLegacyEnv
  pure $ if null xs then Nothing else Just $
    "[ENV] pre-rename " ++ legacyEnvPrefix ++ "* names read as " ++ currentEnvPrefix ++ "* (rename 2026-12-16): "
      ++ intercalate "; " [ if a then k else legacyEnvPrefix ++ drop (length currentEnvPrefix) k ++ " ignored (" ++ k ++ " already set)"
                        | (k, a) <- xs ]

-- | Copy every old-prefix variable to its current name (see the module header). Never
-- throws: on a failure it records nothing and the program goes on with the environment
-- as it is.
adoptLegacyEnv :: IO ()
adoptLegacyEnv = do
  r <- try go :: IO (Either SomeException [(String, Bool)])
  writeIORef adoptedRef (either (const []) id r)
  where
    n = length legacyEnvPrefix
    go = do
      env <- getEnvironment
      let olds = [ (k, v) | (k, v) <- env, map toUpper (take n k) == legacyEnvPrefix ]
      mapM adopt olds
    adopt (k, v) = do
      let new = currentEnvPrefix ++ drop n k
      cur <- lookupEnv new
      if maybe True null cur && not (null v)
        then setEnv new v >> pure (new, True)
        else pure (new, False)
