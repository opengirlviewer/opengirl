-- | What a failed HTTP call may print. The plain log is what a person sends us or posts, and http-client's own
-- 'show' writes the whole request into it, path included. A capability's path IS the secret: whoever holds the
-- URL acts as that avatar's session until logout. (2026-12-21, seen in the S1-1 stall test's output.)
module Viewer.HttpErrorText
  ( showHttpError
  ) where

import Control.Exception (SomeException, fromException)
import qualified Data.ByteString.Char8 as BS8
import qualified Network.HTTP.Types.Status as HT

import Viewer.LaunchManifest (redactCapUrl, redactUrlsIn)
import qualified Viewer.ReplayHttpClient as HC

-- | Use this for EVERY printed exception that can come out of an HTTP call: the reason plus scheme, host and
-- port, never the path, the query, the headers or a server's bytes. Any other exception prints as 'show' does,
-- with the addresses in it cut to their host. PIN class FREE (pure).
showHttpError :: SomeException -> String
showHttpError e = case fromException e of
  Just (HC.HttpExceptionRequest req why) -> reason why ++ " at " ++ place req
  Just (HC.InvalidUrlException url why)  -> "InvalidUrl " ++ redactCapUrl url ++ ": " ++ why
  Nothing                                -> redactUrlsIn (show e)
  where
    place req = (if HC.secure req then "https" else "http") ++ "://" ++ BS8.unpack (HC.host req)
                ++ ":" ++ show (HC.port req) ++ "/..."
    reason why = case why of
      HC.StatusCodeException resp _  -> "HTTP " ++ show (HT.statusCode (HC.responseStatus resp))
      HC.TooManyRedirects rs         -> "TooManyRedirects " ++ show (length rs)
      HC.ConnectionFailure inner     -> "ConnectionFailure (" ++ showHttpError inner ++ ")"
      HC.InternalException inner     -> "InternalException (" ++ showHttpError inner ++ ")"
      -- These four carry raw header bytes, a request's or a server's (a Location header is an address).
      HC.InvalidStatusLine _         -> "InvalidStatusLine"
      HC.InvalidHeader _             -> "InvalidHeader"
      HC.InvalidRequestHeader _      -> "InvalidRequestHeader"
      HC.ProxyConnectException _ _ s -> "ProxyConnectException " ++ show (HT.statusCode s)
      other                          -> redactUrlsIn (show other)
{-# INLINE showHttpError #-}
