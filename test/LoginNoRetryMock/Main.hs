-- | Duet 138 (2026-12-17): the login POST is sent once and waits 90 s, as the
-- Second Life Viewer does (lllogininstance.cpp: LOGIN_MAX_RETRIES = 0, "Viewer
-- should not automatically retry login"; LoginSRVTimeout = 90 s).  The real
-- loginRequest against a mock login server on 127.0.0.1 that counts POSTs.
-- No profile store, so it runs on any OS.  Exit 0 = PASS.  Takes about 70 s
-- on the fix (case 3 holds its reply 62 s).
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (finally)
import Control.Monad (forever, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isSpace, toLower)
import Data.IORef
import qualified Network.Socket as N
import qualified Network.Socket.ByteString as NB
import System.Exit (exitFailure)
import System.IO (hFlush, stdout)

import LLXml.XMLRPC (decodeMethodCall, lookupStruct, rpcString)
import Viewer.Login (LoginCredentials(..), LoginError(..), loginRequest)
import Viewer.LoginMachine (fallbackMachineIdentity)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv
  failures <- newIORef (0 :: Int)
  let check name ok = do
        putStrLn ((if ok then "  ok   " else "  FAIL ") ++ name)
        hFlush stdout
        unless ok (modifyIORef' failures (+ 1))

  postsRef <- newIORef (0 :: Int)
  listener <- openListener
  port <- N.socketPort listener
  _ <- forkIO (serve postsRef listener)
  let machine = fallbackMachineIdentity "no-retry-mock"
      creds first = LoginCredentials
        { lcFirstName = first, lcLastName = "Resident", lcPassword = "mock-password"
        , lcStart = "last", lcLoginURI = "http://127.0.0.1:" ++ show port ++ "/"
        , lcChannel = "no-retry-mock", lcVersion = "0", lcConsents = []
        , lcMfaCode = Nothing, lcMfaTrusted = Nothing }
      attempt first = do
        writeIORef postsRef 0
        result <- loginRequest machine (creds first)
        posts <- readIORef postsRef
        pure (result, posts)
      isDenied reason r = case r of
        Left (LoginDenied got _) -> got == reason
        _ -> False
      isHttpError r = case r of
        Left (LoginHttpError _) -> True
        _ -> False

  -- 1. Sanity: a plain refusal, one POST.
  (r1, n1) <- attempt "MockRefuse"
  check ("1 refusal 'key' -> LoginDenied key, " ++ show n1 ++ " POST(s)") (isDenied "key" r1 && n1 == 1)

  -- 2. A 503 is shown to the person, not resubmitted by the HTTP layer.
  (r2, n2) <- attempt "Mock503"
  check ("2 HTTP 503 -> LoginHttpError after ONE POST (saw " ++ show n2 ++ ")") (isHttpError r2 && n2 == 1)

  -- 3. A grid that answers in 62 s is still read, with one POST.
  (r3, n3) <- attempt "MockSlow62"
  check ("3 reply held 62 s -> the grid's answer is read, ONE POST (saw " ++ show n3 ++ ", " ++ either show (const "success") r3 ++ ")")
    (isDenied "presence" r3 && n3 == 1)

  n <- readIORef failures
  if n == 0
    then putStrLn "LOGIN_NO_RETRY PASS"
    else putStrLn ("LOGIN_NO_RETRY FAIL (" ++ show n ++ ")") >> exitFailure

openListener :: IO N.Socket
openListener = do
  sock <- N.socket N.AF_INET N.Stream N.defaultProtocol
  N.setSocketOption sock N.ReuseAddr 1
  N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
  N.listen sock 16
  pure sock

serve :: IORef Int -> N.Socket -> IO ()
serve postsRef listener = forever $ do
  (conn, _) <- N.accept listener
  void $ forkIO (answer postsRef conn `finally` N.close conn)

answer :: IORef Int -> N.Socket -> IO ()
answer postsRef conn = do
  body <- readRequestBody conn
  atomicModifyIORef' postsRef (\k -> (k + 1, ()))
  let first = case decodeMethodCall (BS8.unpack body) of
        Right (_, [params]) -> lookupStruct "first" params >>= rpcString
        _ -> Nothing
  (status, xml) <- case first of
    Just "Mock503" -> pure ("503 Service Unavailable", "mock overloaded")
    Just "MockSlow62" -> do
      threadDelay (62 * 1000000)
      pure ("200 OK", refusalXml "presence" "You are already logged in. (mock, slow)")
    _ -> pure ("200 OK", refusalXml "key" "Wrong password. (mock)")
  NB.sendAll conn (BS8.pack (concat
    [ "HTTP/1.1 ", status, "\r\nContent-Type: text/xml\r\nContent-Length: "
    , show (length xml), "\r\nConnection: close\r\n\r\n", xml ]))

readRequestBody :: N.Socket -> IO BS.ByteString
readRequestBody conn = go BS.empty
  where
    go acc = case BS.breakSubstring (BS8.pack "\r\n\r\n") acc of
      (headers, rest) | not (BS.null rest) ->
        readBody (contentLength headers) (BS.drop 4 rest)
      _ -> do
        chunk <- NB.recv conn 4096
        if BS.null chunk then pure BS.empty else go (acc <> chunk)
    readBody len acc
      | BS.length acc >= len = pure (BS.take len acc)
      | otherwise = do
          chunk <- NB.recv conn 4096
          if BS.null chunk then pure acc else readBody len (acc <> chunk)

contentLength :: BS.ByteString -> Int
contentLength headers =
  case [ value | line <- BS8.lines headers
               , let (key, value) = BS8.break (== ':') line
               , map toLower (BS8.unpack key) == "content-length" ] of
    (value:_) -> maybe 0 fst (BS8.readInt (BS8.dropWhile (\c -> c == ':' || isSpace c) value))
    [] -> 0

refusalXml :: String -> String -> String
refusalXml reason message =
  "<?xml version=\"1.0\"?><methodResponse><params><param><value><struct>"
  ++ concatMap member [("login", "false"), ("reason", reason), ("message", message)]
  ++ "</struct></value></param></params></methodResponse>"
  where
    member (key, value) =
      "<member><name>" ++ key ++ "</name><value><string>" ++ value ++ "</string></value></member>"
