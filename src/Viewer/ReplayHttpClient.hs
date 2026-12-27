module Viewer.ReplayHttpClient
  ( module Base
  , httpLbs
  , httpNoBody
  , responseOpen
  , responseOpenHistory
  , withConnection
  , withResponse
  , withResponseHistory
  , synthResponse
  , withBodyWatch
  ) where

import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Network.HTTP.Client as Base hiding
  ( httpLbs, httpNoBody, responseOpen, responseOpenHistory
  , withConnection, withResponse, withResponseHistory
  )
import qualified Network.HTTP.Client as Raw
import qualified Network.HTTP.Client.Internal as Internal
import qualified Network.HTTP.Types as HT
import Network.Socket (hostAddressToTuple)
import Viewer.ReplayEgressPolicy (ReplayEgressMode(..), guardEndpoint,
                                  replayEgressMode)

httpLbs :: Raw.Request -> Raw.Manager -> IO (Raw.Response LBS.ByteString)
{-# INLINE httpLbs #-}
httpLbs req mgr = guardHttpRequest req (\safe -> Raw.httpLbs safe mgr)

httpNoBody :: Raw.Request -> Raw.Manager -> IO (Raw.Response ())
{-# INLINE httpNoBody #-}
httpNoBody req mgr = guardHttpRequest req (\safe -> Raw.httpNoBody safe mgr)

responseOpen :: Raw.Request -> Raw.Manager -> IO (Raw.Response Raw.BodyReader)
{-# INLINE responseOpen #-}
responseOpen req mgr = guardHttpRequest req (\safe -> Raw.responseOpen safe mgr)

responseOpenHistory
  :: Raw.Request -> Raw.Manager -> IO (Raw.HistoriedResponse Raw.BodyReader)
{-# INLINE responseOpenHistory #-}
responseOpenHistory req mgr =
  guardHttpRequest req (\safe -> Raw.responseOpenHistory safe mgr)

withConnection
  :: Raw.Request -> Raw.Manager -> (Internal.Connection -> IO a) -> IO a
{-# INLINE withConnection #-}
withConnection req mgr action =
  guardHttpRequest req (\safe -> Raw.withConnection safe mgr action)

withResponse
  :: Raw.Request -> Raw.Manager -> (Raw.Response Raw.BodyReader -> IO a) -> IO a
{-# INLINE withResponse #-}
withResponse req mgr action =
  guardHttpRequest req (\safe -> Raw.withResponse safe mgr action)

withResponseHistory
  :: Raw.Request
  -> Raw.Manager
  -> (Raw.HistoriedResponse Raw.BodyReader -> IO a)
  -> IO a
{-# INLINE withResponseHistory #-}
withResponseHistory req mgr action =
  guardHttpRequest req (\safe -> Raw.withResponseHistory safe mgr action)

-- | Construct a replay-only synthetic response without exposing http-client's
-- raw Internal module to ordinary callers. This performs no network action.
synthResponse
  :: Raw.Request
  -> Int
  -> BS8.ByteString
  -> BS8.ByteString
  -> Raw.Response LBS.ByteString
{-# INLINE synthResponse #-}
synthResponse req status ctype body = Internal.Response
  { Internal.responseStatus          = HT.mkStatus status BS8.empty
  , Internal.responseVersion         = HT.http11
  , Internal.responseHeaders         =
      if BS8.null ctype then [] else [(HT.hContentType, ctype)]
  , Internal.responseBody            = LBS.fromStrict body
  , Internal.responseCookieJar       = Raw.createCookieJar []
  , Internal.responseClose'          = Internal.ResponseClose (pure ())
  , Internal.responseOriginalRequest = req
  , Internal.responseEarlyHints      = []
  }

-- | A manager on the same connection pool that reports a response's progress: @tick@ runs when the headers are in
-- and after every body read, @keepClose@ gets the action that closes the response's connection. That action may run
-- on another thread and more than once: http-client releases a pooled connection exactly once.
{-# INLINE withBodyWatch #-}
withBodyWatch :: IO () -> (IO () -> IO ()) -> Raw.Manager -> Raw.Manager
withBodyWatch tick keepClose mgr = mgr
  { Internal.mModifyResponse = \r0 -> do
      r <- Internal.mModifyResponse mgr r0
      keepClose (Raw.responseClose r)
      tick
      pure r { Internal.responseBody = Internal.responseBody r <* tick }
  }

guardHttpRequest req action = do
  mode <- replayEgressMode
  case mode of
    LiveUnrestricted -> action req
    ReplayDenyNonLocal ->
      guardEndpoint "http.request" (isLoopbackRequest req)
        (action (req { Raw.proxy = Nothing, Raw.redirectCount = 0 }))

isLoopbackRequest req =
  isLoopbackHost (Raw.host req)
  && maybe True (isLoopbackHost . Raw.proxyHost) (Raw.proxy req)
  && maybe True isLoopbackAddress (Internal.hostAddress req)

isLoopbackAddress address =
  let (first, _, _, _) = hostAddressToTuple address
  in first == 127

-- Refuse hostnames in replay, including "localhost": only an already-parsed
-- loopback literal is sufficient authority.  This avoids DNS/hosts-file
-- ambiguity while admitting the powered host-local receipts witness.
isLoopbackHost host =
  host == BS8.pack "::1"
  || host == BS8.pack "[::1]"
  || case mapM readOctet (BS8.split '.' host) of
       Just (first : rest) -> first == 127 && length rest == 3
       _ -> False
  where
    readOctet part = case BS8.readInt part of
      Just (n, trailing) | BS8.null trailing && n >= 0 && n <= 255 -> Just n
      _ -> Nothing
