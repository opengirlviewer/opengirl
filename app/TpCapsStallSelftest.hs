{-# LANGUAGE ScopedTypeVariables #-}
-- | tpcaps-stall-selftest (lane-NET 2026-12-21, audit S1-1): the teleport's seed-capability fetch against a
-- STUB server on 127.0.0.1 that stalls. No grid, no engine, no GPU. ~45 s.
--
-- ONLY A WINDOWS RUN COUNTS. A Windows socket read is a blocking foreign call: an exception thrown at the
-- reading thread (System.Timeout, killThread, http-client's own responseTimeout) lands only when the read
-- returns. Linux waits in the IO manager, where the same exception lands at once.
--
--   A  body stall: 200 + Content-Length 5000, 10 bytes, then silence -> Left within the deadline + 3 s
--   B  header stall: the request is read, nothing is ever answered    -> Left within the deadline + 3 s
--   E  the RTS keeps running during A's wait: a 10 ms ticker keeps >= 90 % of its rate measured just before
--      (relative: Windows rounds a 10 ms sleep up). A guard on the wait, not a failing-first case.
--   G  once the stub drops A's and B's sockets, neither abandoned fetch sends a second POST (6 s watch; the
--      first retry would come after 3 s)
--   C  healthy, same Manager as the abandoned fetches -> the exact map, < 2 s
--   D  a valid map trickled over 15 s -> Right under the SHIPPED teleport deadline (the bound is not too tight)
--
-- Broken-mechanism runs (exit 1 with a FAIL line is the expected outcome):
--   --neg-unbounded      A + B through the plain 'requestCapabilities' (the code before the fix)
--   --neg-naive-timeout  A + B through @timeout deadline (requestCapabilities ..)@ (passes on Linux)
-- --watch=SECONDS        how long A and B wait before they are called stuck (default 12)
module Main (main) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, forever, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (toLower)
import Data.IORef
import Data.List (stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import GHC.Clock (getMonotonicTime)
import qualified Network.HTTP.Client as H
import Network.Socket (Family(AF_INET), SockAddr(SockAddrInet), Socket, SocketOption(ReuseAddr),
                       SocketType(Stream), accept, bind, close, defaultProtocol, listen,
                       setSocketOption, socket, socketPort, tupleToHostAddress, withSocketsDo)
import qualified Network.Socket.ByteString as NSB
import Numeric (showFFloat)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.Info (os)
import System.IO (BufferMode(LineBuffering), hSetBuffering, stdout)
import System.Timeout (timeout)
import Text.Read (readMaybe)

import Viewer.Capabilities (capsTeleportDeadlineUs, requestCapabilities, requestCapabilitiesBounded)

type CapMap = Map.Map String String
type Fetch = Int -> H.Manager -> String -> [String] -> IO (Either String CapMap)

say :: String -> IO ()
say s = putStrLn ("[TPCAPS-STALL-SELFTEST] " ++ s)

fmt :: Double -> String
fmt x = showFFloat (Just 2) x ""

-- ------------------------------------------------------------------ the stub seed capability

data Mode = BodyStall | HeaderStall | Healthy | SlowBody

data Stub = Stub
  { stUrl     :: String
  , stPosts   :: IORef Int     -- requests read in full
  , stRelease :: IORef Bool    -- True = drop the stalled sockets
  }

expectedCaps :: CapMap
expectedCaps = Map.fromList
  [ ("EventQueueGet", "http://127.0.0.1/cap/eqg"), ("InterestList", "http://127.0.0.1/cap/il") ]

capsBody :: BS.ByteString
capsBody = BS8.pack $ "<llsd><map>"
  ++ concat [ "<key>" ++ k ++ "</key><string>" ++ v ++ "</string>" | (k, v) <- Map.toList expectedCaps ]
  ++ "</map></llsd>"

-- | Read one HTTP request; False = the peer closed before a whole one came.
readRequest :: Socket -> IO Bool
readRequest conn = go BS.empty
  where
    go acc = case BS.breakSubstring (BS8.pack "\r\n\r\n") acc of
      (hdr, rest) | not (BS.null rest) -> readBody (contentLength hdr) (BS.drop 4 rest)
      _ -> do
        chunk <- NSB.recv conn 4096
        if BS.null chunk then pure False else go (acc <> chunk)
    readBody len acc
      | BS.length acc >= len = pure True
      | otherwise = do
          chunk <- NSB.recv conn 4096
          if BS.null chunk then pure False else readBody len (acc <> chunk)
    contentLength hdr =
      case [ v | l <- BS8.lines hdr, let (k, v) = BS8.break (== ':') l
               , BS8.map toLower k == BS8.pack "content-length" ] of
        (v : _) -> maybe 0 fst (BS8.readInt (BS8.dropWhile (`elem` ": ") v))
        [] -> 0 :: Int

headerFor :: Int -> BS.ByteString
headerFor len = BS8.pack ("HTTP/1.1 200 OK\r\nContent-Type: application/llsd+xml\r\nContent-Length: "
                          ++ show len ++ "\r\nConnection: close\r\n\r\n")

chunksOf :: Int -> BS.ByteString -> [BS.ByteString]
chunksOf n b | BS.null b = []
             | otherwise = let (x, y) = BS.splitAt n b in x : chunksOf n y

startStub :: Mode -> IO Stub
startStub mode = do
  sock <- socket AF_INET Stream defaultProtocol
  setSocketOption sock ReuseAddr 1
  bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen sock 16
  port <- socketPort sock
  posts <- newIORef 0
  release <- newIORef False
  let holdUntilRelease = do
        done <- readIORef release
        unless done (threadDelay 50000 >> holdUntilRelease)
      answer conn = case mode of
        BodyStall   -> NSB.sendAll conn (headerFor 5000 <> BS8.pack "<llsd><map") >> holdUntilRelease
        HeaderStall -> holdUntilRelease
        Healthy     -> NSB.sendAll conn (headerFor (BS.length capsBody) <> capsBody)
        SlowBody    -> do
          NSB.sendAll conn (headerFor (BS.length capsBody))
          let pieces = chunksOf ((BS.length capsBody + 14) `div` 15) capsBody
          forM_ pieces $ \p -> threadDelay 1000000 >> NSB.sendAll conn p
      serve conn = do
        whole <- readRequest conn
        if whole then atomicModifyIORef' posts (\n -> (n + 1, ())) >> answer conn else pure ()
      quietly act = do
        r <- try act
        case r of
          Left (_ :: SomeException) -> pure ()
          Right () -> pure ()
  _ <- forkIO $ quietly $ forever $ do
    (conn, _) <- accept sock
    forkIO (quietly (serve conn `finally` close conn))
  pure (Stub ("http://127.0.0.1:" ++ show port ++ "/cap/tpcaps-selftest-stub") posts release)

-- ------------------------------------------------------------------ one fetch, watched from outside

-- | The fetch runs on its own thread, so a fetch that never returns is a FAIL line and not a hung test.
-- Nothing = still not back after `watch` seconds.
watched :: Double -> IO (Either String CapMap) -> IO (Maybe (Either String CapMap), Double)
watched watch act = do
  box <- newEmptyMVar
  t0 <- getMonotonicTime
  _ <- forkIO $ do
    r <- try act
    putMVar box (either (\(e :: SomeException) -> Left ("threw: " ++ show e)) id r)
  r <- timeout (round (watch * 1000000)) (takeMVar box)
  t1 <- getMonotonicTime
  pure (r, t1 - t0)

-- | Run `act` with a 10 ms ticker beside it; ticks per second.
withTicker :: IO a -> IO (a, Double)
withTicker act = do
  ticks <- newIORef (0 :: Int)
  tid <- forkIO $ forever $ threadDelay 10000 >> atomicModifyIORef' ticks (\n -> (n + 1, ()))
  t0 <- getMonotonicTime
  r <- act
  t1 <- getMonotonicTime
  n <- readIORef ticks
  killThread tid
  pure (r, fromIntegral n / (t1 - t0))

describe :: Maybe (Either String CapMap) -> String
describe r = case r of
  Nothing        -> "NOT BACK (the calling thread is still stuck)"
  Just (Left e)  -> "Left " ++ show e
  Just (Right m) -> "Right with " ++ show (Map.size m) ++ " caps"

main :: IO ()
main = withSocketsDo $ do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let watch = maybe 12 id (listToMaybe (mapMaybe (\a -> stripPrefix "--watch=" a >>= readMaybe) args)) :: Double
      naive = "--neg-naive-timeout" `elem` args
      unbounded = "--neg-unbounded" `elem` args
      neg = naive || unbounded
      fetch :: Fetch
      fetch | unbounded = \_ mgr url names -> Right <$> requestCapabilities mgr url names
            | naive     = \us mgr url names ->
                maybe (Left "naive timeout fired") Right <$> timeout us (requestCapabilities mgr url names)
            | otherwise = requestCapabilitiesBounded
      names0 = ["EventQueueGet", "InterestList"]
      deadline = 5 :: Double
      deadlineUs = 5000000 :: Int
  say ("os=" ++ os ++ " mechanism=" ++ (if unbounded then "NEG unbounded" else if naive then "NEG naive-timeout" else "bounded")
       ++ " deadline=" ++ fmt deadline ++ " watch=" ++ fmt watch
       ++ (if os == "mingw32" then "" else "  (NOT WINDOWS: a PASS here proves nothing)"))
  fails <- newIORef (0 :: Int)
  oks <- newIORef (0 :: Int)
  let check label ok detail = do
        say ((if ok then "ok   " else "FAIL ") ++ label ++ ": " ++ detail)
        modifyIORef' (if ok then oks else fails) (+ 1)
      stalled r secs = case r of
        Just (Left _) -> secs >= deadline - 0.2 && secs <= deadline + 3
        _             -> False
  mgr <- H.newManager (H.managerSetProxy H.noProxy H.defaultManagerSettings)

  ((), idleRate) <- withTicker (threadDelay 3000000)
  stubA <- startStub BodyStall
  ((ra, ta), waitRate) <- withTicker (watched watch (fetch deadlineUs mgr (stUrl stubA) names0))
  check "A body stall" (stalled ra ta) (describe ra ++ " after " ++ fmt ta ++ " s")
  stubB <- startStub HeaderStall
  (rb, tb) <- watched watch (fetch deadlineUs mgr (stUrl stubB) names0)
  check "B header stall" (stalled rb tb) (describe rb ++ " after " ++ fmt tb ++ " s")

  unless neg $ do
    check "E caller's wait leaves the RTS running" (waitRate >= 0.9 * idleRate)
      ("ticks/s " ++ fmt waitRate ++ " during A, " ++ fmt idleRate ++ " idle")
    writeIORef (stRelease stubA) True
    writeIORef (stRelease stubB) True
    threadDelay 6000000
    pa <- readIORef (stPosts stubA)
    pb <- readIORef (stPosts stubB)
    check "G abandoned fetches never POST again" (pa == 1 && pb == 1)
      ("POSTs seen: body stall " ++ show pa ++ ", header stall " ++ show pb ++ " (want 1 and 1)")
    stubC <- startStub Healthy
    (rc, tc) <- watched watch (fetch deadlineUs mgr (stUrl stubC) names0)
    check "C healthy" (rc == Just (Right expectedCaps) && tc < 2) (describe rc ++ " after " ++ fmt tc ++ " s")
    stubD <- startStub SlowBody
    (rd, td) <- watched 60 (fetch capsTeleportDeadlineUs mgr (stUrl stubD) names0)
    check "D slow body under the shipped deadline" (rd == Just (Right expectedCaps) && td >= 10)
      (describe rd ++ " after " ++ fmt td ++ " s, deadline " ++ fmt (fromIntegral capsTeleportDeadlineUs / 1000000) ++ " s")

  nOk <- readIORef oks
  nFail <- readIORef fails
  let verdict = "passed=" ++ show nOk ++ " failed=" ++ show nFail
  if nFail == 0 then say ("PASS " ++ verdict) else say ("FAIL " ++ verdict) >> exitFailure
