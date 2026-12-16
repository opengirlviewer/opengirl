-- | HTTP request/response system, replacing LLCore::HttpRequest.
-- Async request model: requests are dispatched with a callback handler,
-- completions are delivered during httpUpdate() on the caller's thread.
--
-- Backend: http-client + http-client-tls for real HTTPS.
module LLCoreHttp.Request
  ( -- * HTTP Context
    HttpContext
  , newHttpContext
  , destroyHttpContext
    -- * HTTP Response
  , HttpResponse(..)
  , emptyResponse
    -- * Request methods
  , httpGet
  , httpGetByteRange
  , httpPost
  , httpPut
  , httpDelete
  , httpPatch
    -- * Completion polling
  , httpUpdate
    -- * Stats
  , HttpStats(..)
  , getHttpStats
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, try)
import Data.IORef
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.CaseInsensitive as CI
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import qualified Network.HTTP.Types.Header as HT

import LLCoreHttp.Types
import LLCoreHttp.Headers
import LLCoreHttp.Options
import LLCoreHttp.BufferArray

-- | Callback for completed HTTP requests.
type HttpHandler = HttpHandle -> HttpResponse -> IO ()

-- | Response data delivered to handlers.
data HttpResponse = HttpResponse
  { hrStatus        :: !HttpStatus
  , hrBody          :: !(Maybe BufferArray)
  , hrHeaders       :: !(Maybe HttpHeaders)
  , hrContentType   :: !String
  , hrRequestURL    :: !String
  , hrRequestMethod :: !String
  , hrRetries       :: !Int
  , hrRetries503    :: !Int
  }

emptyResponse :: HttpResponse
emptyResponse = HttpResponse
  { hrStatus        = httpStatusOk
  , hrBody          = Nothing
  , hrHeaders       = Nothing
  , hrContentType   = ""
  , hrRequestURL    = ""
  , hrRequestMethod = ""
  , hrRetries       = 0
  , hrRetries503    = 0
  }

-- | Metrics for HTTP operations.
data HttpStats = HttpStats
  { statRequests  :: !Int
  , statBytesDown :: !Int
  , statBytesUp   :: !Int
  } deriving (Show, Eq)

-- | HTTP context manages the completion queue, TLS manager, and request dispatch.
data HttpContext = HttpContext
  { hcCompletions :: !(TVar [(HttpHandle, HttpResponse, HttpHandler)])
  , hcNextHandle  :: !(IORef HttpHandle)
  , hcStats       :: !(IORef HttpStats)
  , hcActive      :: !(IORef Bool)
  , hcManager     :: !HC.Manager
  }

newHttpContext :: IO HttpContext
newHttpContext = do
  completions <- newTVarIO []
  nextH <- newIORef 1
  stats <- newIORef (HttpStats 0 0 0)
  active <- newIORef True
  mgr <- TLS.newTlsManager
  pure $ HttpContext completions nextH stats active mgr

destroyHttpContext :: HttpContext -> IO ()
destroyHttpContext ctx = writeIORef (hcActive ctx) False

allocHandle :: HttpContext -> IO HttpHandle
allocHandle ctx = do
  h <- readIORef (hcNextHandle ctx)
  modifyIORef' (hcNextHandle ctx) (+1)
  pure h

-- ============================================================
-- Request dispatch
-- ============================================================

-- | Issue an async GET request. Returns a handle immediately.
httpGet :: HttpContext -> PolicyId -> String -> HttpOptions -> HttpHeaders
        -> HttpHandler -> IO HttpHandle
httpGet ctx _policy url opts hdrs handler = do
  h <- allocHandle ctx
  modifyIORef' (hcStats ctx) (\s -> s { statRequests = statRequests s + 1 })
  _ <- forkIO $ dispatchRequest ctx h "GET" url Nothing opts hdrs handler
  pure h

-- | Issue a byte-range GET request.
httpGetByteRange :: HttpContext -> PolicyId -> String -> Int -> Int
                 -> HttpOptions -> HttpHeaders -> HttpHandler -> IO HttpHandle
httpGetByteRange ctx _policy url offset len opts hdrs handler = do
  h <- allocHandle ctx
  modifyIORef' (hcStats ctx) (\s -> s { statRequests = statRequests s + 1 })
  let rangeHdr = "bytes=" ++ show offset ++ "-" ++ show (offset + len - 1)
      hdrs' = appendHeader hdrs "Range" rangeHdr
  _ <- forkIO $ dispatchRequest ctx h "GET" url Nothing opts hdrs' handler
  pure h

-- | Issue an async POST request with a body.
httpPost :: HttpContext -> PolicyId -> String -> BS.ByteString
         -> HttpOptions -> HttpHeaders -> HttpHandler -> IO HttpHandle
httpPost ctx _policy url body opts hdrs handler = do
  h <- allocHandle ctx
  modifyIORef' (hcStats ctx) (\s -> s { statRequests = statRequests s + 1
                                       , statBytesUp = statBytesUp s + BS.length body })
  _ <- forkIO $ dispatchRequest ctx h "POST" url (Just body) opts hdrs handler
  pure h

-- | Issue an async PUT request with a body.
httpPut :: HttpContext -> PolicyId -> String -> BS.ByteString
        -> HttpOptions -> HttpHeaders -> HttpHandler -> IO HttpHandle
httpPut ctx _policy url body opts hdrs handler = do
  h <- allocHandle ctx
  modifyIORef' (hcStats ctx) (\s -> s { statRequests = statRequests s + 1
                                       , statBytesUp = statBytesUp s + BS.length body })
  _ <- forkIO $ dispatchRequest ctx h "PUT" url (Just body) opts hdrs handler
  pure h

-- | Issue an async DELETE request.
httpDelete :: HttpContext -> PolicyId -> String -> HttpOptions -> HttpHeaders
           -> HttpHandler -> IO HttpHandle
httpDelete ctx _policy url opts hdrs handler = do
  h <- allocHandle ctx
  modifyIORef' (hcStats ctx) (\s -> s { statRequests = statRequests s + 1 })
  _ <- forkIO $ dispatchRequest ctx h "DELETE" url Nothing opts hdrs handler
  pure h

-- | Issue an async PATCH request with a body.
httpPatch :: HttpContext -> PolicyId -> String -> BS.ByteString
          -> HttpOptions -> HttpHeaders -> HttpHandler -> IO HttpHandle
httpPatch ctx _policy url body opts hdrs handler = do
  h <- allocHandle ctx
  modifyIORef' (hcStats ctx) (\s -> s { statRequests = statRequests s + 1
                                       , statBytesUp = statBytesUp s + BS.length body })
  _ <- forkIO $ dispatchRequest ctx h "PATCH" url (Just body) opts hdrs handler
  pure h

-- ============================================================
-- Request execution (real http-client-tls backend)
-- ============================================================

-- | Build an http-client Request from our types.
buildRequest :: String -> String -> Maybe BS.ByteString -> HttpOptions
             -> HttpHeaders -> IO HC.Request
buildRequest method url mBody opts hdrs = do
  baseReq <- HC.parseRequest url
  let timeout = if optTimeout opts > 0
                then HC.responseTimeoutMicro (optTimeout opts * 1000000)
                else HC.responseTimeoutMicro (30 * 1000000)  -- 30s default
      reqHeaders = map (\(k, v) -> (CI.mk (BS8.pack k), BS8.pack v))
                       (headersToList hdrs)
      req = baseReq
        { HC.method = BS8.pack method
        , HC.requestHeaders = reqHeaders
        , HC.redirectCount = if optFollowRedirects opts then 10 else 0
        , HC.responseTimeout = timeout
        , HC.requestBody = case mBody of
            Nothing -> HC.RequestBodyBS BS.empty
            Just b  -> HC.RequestBodyBS b
        }
  pure req

-- | Convert http-client response to our HttpResponse.
buildResponse :: String -> String -> HttpOptions -> HC.Response LBS.ByteString
              -> IO HttpResponse
buildResponse method url opts resp = do
  let statusCode = HT.statusCode (HC.responseStatus resp)
      statusMsg  = BS8.unpack (HT.statusMessage (HC.responseStatus resp))
      bodyBS     = LBS.toStrict (HC.responseBody resp)
      respHdrs   = HC.responseHeaders resp
      ct = case lookup HT.hContentType respHdrs of
             Just v  -> BS8.unpack v
             Nothing -> ""
  bodyBuf <- if optHeadersOnly opts
             then pure Nothing
             else Just <$> bufferFromByteString bodyBS
  let mHdrs = if optWantHeaders opts
              then Just $ foldl (\h (k, v) -> appendHeader h (BS8.unpack (CI.original k))
                                                              (BS8.unpack v))
                                emptyHeaders respHdrs
              else Nothing
  pure $ HttpResponse
    { hrStatus        = HttpStatus StatusHttp statusCode statusMsg
    , hrBody          = bodyBuf
    , hrHeaders       = mHdrs
    , hrContentType   = ct
    , hrRequestURL    = url
    , hrRequestMethod = method
    , hrRetries       = 0
    , hrRetries503    = 0
    }

-- | Dispatch a request with retry logic, using http-client-tls.
dispatchRequest :: HttpContext -> HttpHandle -> String -> String
               -> Maybe BS.ByteString -> HttpOptions -> HttpHeaders
               -> HttpHandler -> IO ()
dispatchRequest ctx h method url mBody opts hdrs handler =
  go 0 0
  where
    maxRetries = optRetries opts

    go retryCount retry503Count = do
      result <- try (do
        req <- buildRequest method url mBody opts hdrs
        HC.httpLbs req (hcManager ctx)) :: IO (Either SomeException (HC.Response LBS.ByteString))
      case result of
        Left e ->
          if retryCount < maxRetries
            then do
              let backoff = min (optMaxBackoff opts)
                                (optMinBackoff opts * (2 ^ retryCount))
              threadDelay (backoff * 1000000)
              go (retryCount + 1) retry503Count
            else do
              let resp = emptyResponse
                    { hrStatus        = HttpStatus StatusCurlEasy 1 (show e)
                    , hrRequestURL    = url
                    , hrRequestMethod = method
                    , hrRetries       = retryCount
                    , hrRetries503    = retry503Count
                    }
              enqueue resp

        Right httpResp -> do
          resp <- buildResponse method url opts httpResp
          let code = hsStatus (hrStatus resp)
          -- Update download stats
          case hrBody resp of
            Just buf -> do
              sz <- bufferSize buf
              modifyIORef' (hcStats ctx) (\s -> s { statBytesDown = statBytesDown s + sz })
            Nothing -> pure ()
          -- Retry on retryable status codes
          if isHttpRetryable (hrStatus resp) && retryCount < maxRetries
            then do
              let is503 = code == 503
                  backoff = min (optMaxBackoff opts)
                                (optMinBackoff opts * (2 ^ retryCount))
              threadDelay (backoff * 1000000)
              go (retryCount + 1) (if is503 then retry503Count + 1 else retry503Count)
            else
              enqueue resp { hrRetries = retryCount, hrRetries503 = retry503Count }

    enqueue resp =
      atomically $ modifyTVar' (hcCompletions ctx) ((h, resp, handler) :)

-- ============================================================
-- Completion polling
-- ============================================================

-- | Process completed requests, firing handler callbacks.
-- Returns the number of completions processed.
httpUpdate :: HttpContext -> IO Int
httpUpdate ctx = do
  pending <- atomically $ do
    cs <- readTVar (hcCompletions ctx)
    writeTVar (hcCompletions ctx) []
    pure cs
  mapM_ (\(h, resp, handler) -> handler h resp) pending
  pure (length pending)

-- | Get current HTTP stats.
getHttpStats :: HttpContext -> IO HttpStats
getHttpStats ctx = readIORef (hcStats ctx)
