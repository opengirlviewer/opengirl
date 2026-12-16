{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
module Main (main) where
import qualified OpenGirl.Env
import Audio.Broadcast.Config
import Audio.Broadcast.Transport
import Control.Concurrent
import Control.Exception hiding (assert)
import Control.Monad
import qualified Data.ByteString as B
import Data.IORef
import Network.Socket
import qualified Network.Socket.ByteString as N
import System.Exit
import System.IO (hSetBuffering, stdout, BufferMode(..))
import System.Timeout

assert :: Bool -> String -> IO ()
assert yes label = unless yes (throwIO (userError label))

-- Test peers are always ephemeral localhost listeners. No production server or
-- account; request bytes, including the dummy credential, are never printed.
withPeer :: (Socket -> IO ()) -> (Destination -> IO a) -> IO a
withPeer serve use = withSocketsDo $ bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
  bind listener (SockAddrInet 0 (tupleToHostAddress (127,0,0,1)))
  listen listener 1
  address <- getSocketName listener
  port <- case address of SockAddrInet p _ -> pure (fromIntegral p); _ -> fail "IPv4 fixture"
  d <- either (fail . show) pure (destination Icecast "127.0.0.1" port False "/owned-test.mp3" "source" "owned-fixture-only")
  done <- newEmptyMVar
  tid <- forkFinally
    (bracket (accept listener) (close . fst) (\(s,_) -> readHeader s B.empty >> serve s))
    (putMVar done)
  let joinPeer = do
        completed <- timeout 1000000 (readMVar done)
        case completed of
          Just _ -> pure ()
          Nothing -> killThread tid >> void (readMVar done)
  use d `finally` joinPeer
  where
    readHeader s previous
      | B.length previous > 16384 = fail "request budget"
      | B.isInfixOf "\r\n\r\n" previous = pure ()
      | otherwise = do
          chunk <- N.recv s 4096
          when (B.null chunk) (fail "request EOF")
          readHeader s (previous <> chunk)

main :: IO ()
main = OpenGirl.Env.adoptLegacyEnv >> (tests `catch` \(e::SomeException) -> print e >> exitFailure)

tests :: IO ()
tests = do
  hSetBuffering stdout LineBuffering
  putStrLn "CASE actual-source fragmented100/200 natural-close"
  -- A real source write, fragmented100+200, and natural peer EOF on close.
  received <- newEmptyMVar
  withPeer (\s -> do
      N.sendAll s "HTTP/1.1 100 Continue\r\n"
      N.sendAll s "\r\nHTTP/1.1 200 OK\r\n\r\n"
      let readBody bytes = do
            next <- N.recv s 4096
            if B.null next then putMVar received bytes else readBody (bytes <> next)
      readBody B.empty)
    (\d -> withIcecastSink d (\sink -> sink "MP3-test"))
  bytes <- timeout 2000000 (takeMVar received)
  assert (bytes == Just "MP3-test") "actual source bytes not delivered"

  putStrLn "CASE reject-before-source"
  -- Rejection before100 must not begin capture.
  began <- newIORef False
  rejected <- withPeer (\s -> N.sendAll s "HTTP/1.1 401 Unauthorized\r\n\r\n" >> threadDelay 100000)
    (\d -> try (withIcecastSink d (\_ -> writeIORef began True)) :: IO (Either SomeException ()))
  ran <- readIORef began
  assert (either (const True) (const False) rejected && not ran) "authentication started source"

  putStrLn "CASE reject-after100 silent-source cancellation"
  -- Critical:100 followed by rejection while the source produces NO packets.
  -- Old code waited for its silent action forever. Cancellation must join it.
  started <- newEmptyMVar
  closed <- newIORef False
  result <- timeout 2000000 $ withPeer
    (\s -> do
       N.sendAll s "HTTP/1.1 100 Continue\r\n\r\n"
       takeMVar started
       N.sendAll s "HTTP/1.1 403 Forbidden\r\n\r\n"
       threadDelay 100000)
    (\d -> try (withIcecastSink d (\_ ->
       (putMVar started () >> threadDelay 30000000) `finally` writeIORef closed True))
       :: IO (Either SomeException ()))
  joined <- readIORef closed
  assert (case result of Just (Left _) -> joined; _ -> False) "silent source cancellation did not join"

  putStrLn "CASE encoded-backlog refusal"
  -- Producer cannot enqueue more than the fixed encoded backlog in one call.
  overflow <- withPeer
    (\s -> N.sendAll s "HTTP/1.1 200 OK\r\n\r\n" >> void (N.recv s 4096))
    (\d -> try (withIcecastSink d (\sink -> sink (B.replicate 32001 0))) :: IO (Either SomeException ()))
  assert (either (const True) (const False) overflow) "encoded backlog not bounded"
  putStrLn "PASS DJ_TRANSPORT actual-source-bytes fragmented100/200 auth-before-source silent-source-cancel-joined encoded-backlog"
