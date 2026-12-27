-- | capurl-log-selftest (lane-NET 2026-12-21): a failed HTTP call never prints a capability's path.
-- Every http-client failure this viewer can get is built around one cap address, printed through
-- 'showHttpError', and searched for the secret; the host and the reason must still be there. Pure, no network.
-- NEG --neg-raw-show prints with plain 'show' (the code before the fix): must FAIL.
module Main (main) where

import Control.Exception (SomeException, toException)
import Control.Monad (forM, unless)
import qualified Data.ByteString.Char8 as BS8
import Data.Functor (void)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)

import Viewer.HttpErrorText (showHttpError)
import qualified Viewer.ReplayHttpClient as HC

secret, host, capUrl :: String
secret = "0f3c2a51-7b64-4e0d-9c55-d1a2b3c4d5e6"
host   = "simhost-0a1b2c3d4e5f60718.agni.secondlife.io"
capUrl = "https://" ++ host ++ ":12043/cap/" ++ secret

main :: IO ()
main = do
  args <- getArgs
  req <- HC.parseRequest capUrl
  let render :: SomeException -> String
      render = if "--neg-raw-show" `elem` args then show else showHttpError
      http why = toException (HC.HttpExceptionRequest req why)
      resp = HC.synthResponse req 499 BS8.empty BS8.empty
      ioErr = toException (userError ("refused for " ++ capUrl))
      cases =
        [ ("response timeout",   "ResponseTimeout",      http HC.ResponseTimeout)
        , ("connection timeout", "ConnectionTimeout",    http HC.ConnectionTimeout)
        , ("no response",        "NoResponseDataReceived", http HC.NoResponseDataReceived)
        , ("body too short",     "ResponseBodyTooShort", http (HC.ResponseBodyTooShort 5000 10))
        , ("connection failure", "ConnectionFailure",    http (HC.ConnectionFailure ioErr))
        , ("nested",             "InternalException",    http (HC.InternalException (http HC.ConnectionClosed)))
        , ("status code",        "499",                  http (HC.StatusCodeException (void resp) BS8.empty))
        , ("redirects",          "TooManyRedirects 1",   http (HC.TooManyRedirects [resp]))
        , ("bad header",         "InvalidHeader",        http (HC.InvalidHeader (BS8.pack ("Location: " ++ capUrl))))
        , ("bad address",        "bad port",             toException (HC.InvalidUrlException capUrl "bad port"))
        , ("not an HTTP error",  "refused for",          ioErr)
        ]
  bad <- forM cases $ \(name, want, e) -> do
    let s = render e
        leaks = secret `isInfixOf` s || "/cap/" `isInfixOf` s
        ok = not leaks && want `isInfixOf` s && host `isInfixOf` s
    putStrLn $ (if ok then "ok   " else "FAIL ") ++ name ++ (if leaks then " (LEAKS the cap path)" else ": " ++ s)
    pure (if ok then 0 else 1 :: Int)
  let total = length cases
      failed = sum bad
  putStrLn $ "CAPURL-LOG-SELFTEST " ++ (if failed == 0 then "PASS " else "FAIL ")
             ++ show (total - failed) ++ "/" ++ show total
  unless (failed == 0) exitFailure
