-- | Logging system replacement — LL_DEBUGS/INFOS/WARNS/ERRS (49 includers).
-- In Haskell we use a simple logging interface rather than C++ macros.
module LLCommon.Error
  ( -- * Log levels
    LogLevel(..)

    -- * Logging functions
  , logDebug, logInfo, logWarn, logErr

    -- * Tagged logging (matching LL_DEBUGS("Tag"))
  , logDebugTag, logInfoTag, logWarnTag, logErrTag
  ) where

import System.IO (hPutStrLn, stderr)

-- | Log level matching C++ LL_DEBUGS/INFOS/WARNS/ERRS.
data LogLevel = LLDebug | LLInfo | LLWarn | LLErr
  deriving (Eq, Ord, Show, Enum, Bounded)

levelPrefix :: LogLevel -> String
levelPrefix LLDebug = "DEBUG"
levelPrefix LLInfo  = "INFO"
levelPrefix LLWarn  = "WARNING"
levelPrefix LLErr   = "ERROR"

logMsg :: LogLevel -> String -> String -> IO ()
logMsg level tag msg =
  let prefix = levelPrefix level
      tagStr = if null tag then "" else " [" ++ tag ++ "]"
  in hPutStrLn stderr (prefix ++ tagStr ++ ": " ++ msg)

logDebug, logInfo, logWarn, logErr :: String -> IO ()
logDebug = logMsg LLDebug ""
logInfo  = logMsg LLInfo ""
logWarn  = logMsg LLWarn ""
logErr   = logMsg LLErr ""

logDebugTag, logInfoTag, logWarnTag, logErrTag :: String -> String -> IO ()
logDebugTag = logMsg LLDebug
logInfoTag  = logMsg LLInfo
logWarnTag  = logMsg LLWarn
logErrTag   = logMsg LLErr
