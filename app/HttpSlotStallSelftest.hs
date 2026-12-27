{-# LANGUAGE ScopedTypeVariables #-}
-- | httpslot-stall-selftest (lane-NET 2026-12-22, audit S1-2): asset downloads through the shared per-host slots
-- ('Viewer.HttpThrottle.withHttpSlot') against a STUB server on 127.0.0.1 that stalls. No grid, engine or GPU. ~110 s.
--
-- ONLY A WINDOWS RUN COUNTS. A Windows socket read is a blocking foreign call: an exception thrown at the reading
-- thread lands only when the read returns. Linux waits in the IO manager, where it lands at once.
--
-- The throttle has 2 slots and an idle bound of 2 s. "stream" = httpResponseToOffHeapBS, "lbs" = httpLbsCaptured.
--   A   2 header stalls (stream + lbs) hold both slots -> both callers get ResponseTimeout at the idle bound
--   C   healthy stream fetch right after A             -> 200, body byte-identical, < 1.5 s
--   C2  the same through lbs
--   B   2 body stalls (stream + lbs)                   -> both callers get ResponseTimeout at the idle bound
--   F   B's connections are closed by US while the stub still holds them, and only A's 2 fetches stay abandoned
--   D   slow but steady body over 5 s, stream          -> 200, byte-identical (not cut)
--   E   the same through lbs
--   G   a caller killed during a stall gives its slot back (1-slot throttle, long idle bound)
--   H1  allowance 1: of 2 stalled fetches one gives its slot back at once, the other keeps it (count = 1)
--   H2  once the stub lets go: count 0 and exactly 2 slots again (peak of 5 parallel fetches = 2)
--   I   the SHIPPED bound (newHttpThrottle, 30 s) and a body that keeps moving for 36 s -> 200, byte-identical
--   J1  the shipped size, 24 slots + allowance 96, and 130 header stalls: 120 fetches reach the server, 120 callers
--       are told, 96 stay abandoned, and the other 10 WAIT for a slot (no connection, no worker thread)
--   J2  once the stub lets go: count 0, all 130 callers back, a healthy fetch works
--   K   1200 fetches that end 150-300 ms after their start against a bound of 200 ms, looked at every 50 ms: about a
--       third ends just as the watcher fires. Each one is whole or a ResponseTimeout; count 0 and exactly 24 slots after.
--       The 72 fetches that count the slots run under the same 200 ms bound against an answer after 100 ms, so on a
--       busy PC one may be told rightly: it is asked for again (3 tries), at most 8 times in all, and printed
--   L   a program that ends while 24 fetches are abandoned and 24 more stall (12 headers, 12 bodies) ends by itself,
--       exit code 0
--
-- Broken-mechanism run (exit 1 with a FAIL line is the expected outcome):
--   --neg-unbounded   A + C with the idle bound off (the code before the fix)
--   --neg-no-watch    A + C with the bound on and the watcher thread not started
--
-- Load comparison, bound on against off (replay never takes the new path, so a replay cannot show its cost). The
-- server is its own process, so the CPU time printed is the client's alone:
--   --load-serve PORT BYTES DELAY_MS   serve files of BYTES on kept-open connections until killed
--   --load-fetch PORT BYTES FILES      16 callers, 24 slots; 1 warm-up + 8 pairs of runs; PASS = the median wall
--                                      time with the bound on is at most 10 % above the one with it off. Also
--                                      8 pairs off against off: how far 1.000 moves by itself (no verdict)
module Main (main) where

import Control.Concurrent (forkIO, killThread, setNumCapabilities, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, finally, fromException, throwIO, try)
import Control.Monad (forM, forM_, forever, replicateM, replicateM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.IORef
import Data.List (sort)
import GHC.Clock (getMonotonicTime)
import qualified Network.HTTP.Client as H
import qualified Network.HTTP.Types.Status as HT
import Network.Socket (Family(AF_INET), SockAddr(SockAddrInet), Socket, SocketOption(NoDelay, ReuseAddr),
                       SocketType(Stream), accept, bind, close, defaultProtocol, listen,
                       setSocketOption, socket, socketPort, tupleToHostAddress, withSocketsDo)
import qualified Network.Socket.ByteString as NSB
import Numeric (showFFloat)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode(..), exitFailure, exitWith)
import System.Info (os)
import System.IO (BufferMode(LineBuffering), hSetBuffering, stdout)
import System.Mem (performGC)
import System.Process (createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)

import Viewer.HttpThrottle (HttpThrottle, httpAbandonedCount, httpLbsCaptured, httpResponseToOffHeapBS,
                            newHttpThrottle, newHttpThrottleUnwatched, newHttpThrottleWith, withHttpSlot)

type Answer = (Int, BS.ByteString)
type Fetch = HttpThrottle -> H.Manager -> String -> IO Answer
type Outcome = (Maybe (Either SomeException Answer), Double)

say :: String -> IO ()
say s = putStrLn ("[HTTPSLOT-STALL-SELFTEST] " ++ s)

fmt :: Double -> String
fmt x = showFFloat (Just 2) x ""

-- ------------------------------------------------------------------ the stub asset server

data Mode = HeaderStall | BodyStall | SlowBody Int | Healthy | Gauge Int | Late
  -- SlowBody: us before each tenth of the body. Gauge: us before the answer. Late: 150-300 ms before the headers, another time for each request

data Stub = Stub
  { stUrl     :: String
  , stRelease :: IORef Bool   -- True = drop the header-stalled sockets
  , stClosed  :: IORef Int    -- body-stalled sockets the client closed
  , stNow     :: IORef Int    -- Gauge, HeaderStall: requests in service
  , stPeak    :: IORef Int    -- Gauge, HeaderStall: highest stNow
  }

-- | 300,000 bytes: more than the off-heap reader's first 256 KB buffer, so it grows once.
bodyBytes :: BS.ByteString
bodyBytes = fst (BS.unfoldrN 300000 (\n -> Just (fromIntegral ((n * 31 + n `div` 251) `mod` 256), n + 1)) (0 :: Int))

headerFor :: Int -> BS.ByteString
headerFor len = BS8.pack ("HTTP/1.1 200 OK\r\nContent-Type: image/x-j2c\r\nContent-Length: "
                          ++ show len ++ "\r\nConnection: close\r\n\r\n")

chunksOf :: Int -> BS.ByteString -> [BS.ByteString]
chunksOf n b | BS.null b = []
             | otherwise = let (x, y) = BS.splitAt n b in x : chunksOf n y

-- | Read one GET (no body); False = the peer closed first.
readRequest :: Socket -> IO Bool
readRequest conn = go BS.empty
  where
    go acc
      | BS8.pack "\r\n\r\n" `BS.isInfixOf` acc = pure True
      | otherwise = do
          chunk <- NSB.recv conn 4096
          if BS.null chunk then pure False else go (acc <> chunk)

quietly :: IO () -> IO ()
quietly act = do
  r <- try act
  case r of
    Left (_ :: SomeException) -> pure ()
    Right () -> pure ()

startStub :: Mode -> IO Stub
startStub mode = do
  sock <- socket AF_INET Stream defaultProtocol
  setSocketOption sock ReuseAddr 1
  bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen sock 256
  port <- socketPort sock
  release <- newIORef False
  closed <- newIORef 0
  inService <- newIORef 0
  peak <- newIORef 0
  let bump ref d = atomicModifyIORef' ref (\n -> (n + d, n + d)) :: IO Int
      holdUntilRelease = do
        done <- readIORef release
        unless done (threadDelay 50000 >> holdUntilRelease)
      answer conn = case mode of
        HeaderStall -> do
          n <- bump inService 1
          atomicModifyIORef' peak (\p -> (max p n, ()))
          holdUntilRelease
          _ <- bump inService (-1)
          pure ()
        BodyStall -> do
          NSB.sendAll conn (headerFor (BS.length bodyBytes) <> BS.take 1000 bodyBytes)
          -- Returns only when the client closes its end.
          quietly (NSB.recv conn 16 >> pure ()) `finally` bump closed 1
        SlowBody gapUs -> do
          NSB.sendAll conn (headerFor (BS.length bodyBytes))
          forM_ (chunksOf 30000 bodyBytes) $ \p -> threadDelay gapUs >> NSB.sendAll conn p
        Late -> do
          n <- bump inService 1   -- a running number here
          threadDelay (150000 + (n * 7919) `mod` 150000)
          NSB.sendAll conn (headerFor (BS.length bodyBytes) <> bodyBytes)
        Healthy -> NSB.sendAll conn (headerFor (BS.length bodyBytes) <> bodyBytes)
        Gauge waitUs -> do
          n <- bump inService 1
          atomicModifyIORef' peak (\p -> (max p n, ()))
          threadDelay waitUs
          -- Down before the answer: the client frees its slot as soon as it has the body.
          _ <- bump inService (-1)
          NSB.sendAll conn (headerFor (BS.length bodyBytes) <> bodyBytes)
      serve conn = do
        whole <- readRequest conn
        when whole (answer conn)
  _ <- forkIO $ quietly $ forever $ do
    (conn, _) <- accept sock
    forkIO (quietly (serve conn `finally` close conn))
  pure (Stub ("http://127.0.0.1:" ++ show port ++ "/?texture_id=httpslot-selftest") release closed inService peak)

-- ------------------------------------------------------------------ one fetch, watched from outside

viaStream, viaLbs :: Fetch
viaStream t mgr url = do
  req <- H.parseRequest url
  withHttpSlot t httpResponseToOffHeapBS req mgr
viaLbs t mgr url = do
  req <- H.parseRequest url
  resp <- withHttpSlot t httpLbsCaptured req mgr
  pure (HT.statusCode (H.responseStatus resp), LBS.toStrict (H.responseBody resp))

-- | Start a fetch on its own thread; the returned action waits for it. Nothing = not back after `watch` seconds,
-- so a fetch that never returns is a FAIL line and not a hung test.
start :: Double -> IO Answer -> IO (IO Outcome)
start watch act = do
  box <- newEmptyMVar
  t0 <- getMonotonicTime
  _ <- forkIO $ do
    r <- try act
    t1 <- getMonotonicTime
    putMVar box (r, t1 - t0)
  pure $ do
    m <- timeout (round (watch * 1000000)) (takeMVar box)
    pure (case m of
            Just (r, secs) -> (Just r, secs)
            Nothing -> (Nothing, watch))

run :: Double -> IO Answer -> IO Outcome
run watch act = do
  wait <- start watch act
  wait

describe :: Outcome -> String
describe (r, secs) = (case r of
  Nothing -> "NOT BACK"
  Just (Left e) -> (if isStall e then "ResponseTimeout" else "threw " ++ take 120 (show e))
  Just (Right (st, b)) -> "HTTP " ++ show st ++ " " ++ show (BS.length b) ++ " bytes"
                          ++ (if b == bodyBytes then " identical" else " DIFFERENT")) ++ " after " ++ fmt secs ++ " s"

-- | The failure every caller already handles: http-client's own timeout exception.
isStall :: SomeException -> Bool
isStall e = case fromException e of
  Just (H.HttpExceptionRequest _ H.ResponseTimeout) -> True
  _ -> False

idleS :: Double
idleS = 2

idleUs :: Int
idleUs = 2000000

stalled :: Outcome -> Bool
stalled (Just (Left e), secs) = isStall e && secs >= idleS - 0.2 && secs <= idleS + 3
stalled _ = False

good :: Outcome -> Bool
good (Just (Right (200, b)), _) = b == bodyBytes
good _ = False

-- ------------------------------------------------------------------ load comparison (two processes)

loadBody :: Int -> BS.ByteString
loadBody n = BS.take n (BS.concat (replicate (n `div` BS.length bodyBytes + 1) bodyBytes))

loadServe :: Int -> Int -> Int -> IO ()
loadServe port size delayMs = do
  sock <- socket AF_INET Stream defaultProtocol
  bind sock (SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))
  listen sock 256
  let answer = BS8.pack ("HTTP/1.1 200 OK\r\nContent-Type: image/x-j2c\r\nContent-Length: " ++ show size
                         ++ "\r\n\r\n") <> loadBody size
      serve conn = do
        whole <- readRequest conn
        when whole $ do
          when (delayMs > 0) (threadDelay (delayMs * 1000))
          NSB.sendAll conn answer
          serve conn
  setNumCapabilities 4
  say ("LOAD-SERVE port=" ++ show port ++ " bytes=" ++ show size ++ " delay_ms=" ++ show delayMs)
  forever $ do
    (conn, _) <- accept sock
    setSocketOption conn NoDelay 1
    forkIO (quietly (serve conn `finally` close conn))

loadFetch :: Int -> Int -> Int -> IO ()
loadFetch port size files = do
  setNumCapabilities 6   -- as the viewer
  mgr <- H.newManager (H.managerSetProxy H.noProxy H.defaultManagerSettings { H.managerConnCount = 24 })
  tOn <- newHttpThrottleWith 24 30000000 96
  tOff <- newHttpThrottleWith 24 0 96
  let want = loadBody size
      url = "http://127.0.0.1:" ++ show port ++ "/?texture_id=httpslot-load"
      callers = 16 :: Int
      once t = do
        left <- newIORef files
        bad <- newIORef (0 :: Int)
        performGC
        c0 <- getCPUTime
        t0 <- getMonotonicTime
        boxes <- replicateM callers newEmptyMVar
        let loop = do
              n <- atomicModifyIORef' left (\k -> (k - 1, k))
              when (n > 0) $ do
                r <- try (viaStream t mgr url)
                case r of
                  Right (200, b) | b == want -> pure ()
                  Right _ -> atomicModifyIORef' bad (\k -> (k + 1, ()))
                  Left (_ :: SomeException) -> atomicModifyIORef' bad (\k -> (k + 1, ()))
                loop
        forM_ boxes $ \box -> forkIO (loop `finally` putMVar box ())
        mapM_ takeMVar boxes
        t1 <- getMonotonicTime
        c1 <- getCPUTime
        nBad <- readIORef bad
        pure (t1 - t0, fromIntegral (c1 - c0) / 1e12 :: Double, nBad)
      line name (wall, cpu, nBad) =
        say ("LOAD " ++ name ++ " files=" ++ show files ++ " wall_s=" ++ fmt wall ++ " files_per_s="
             ++ fmt (fromIntegral files / wall) ++ " cpu_s=" ++ fmt cpu ++ " bad=" ++ show nBad)
      median xs = let ys = sort xs
                      n = length ys
                  in (ys !! ((n - 1) `div` 2) + ys !! (n `div` 2)) / 2
  warm <- once tOff
  line "warm-up" warm
  runs <- forM (take 8 (cycle [False, True])) $ \onFirst -> do
    let arm on = do
          r <- once (if on then tOn else tOff)
          line (if on then "on " else "off") r
          pure (on, r)
    x <- arm onFirst
    y <- arm (not onFirst)
    pure [x, y]
  let pick :: Bool -> ((Double, Double, Int) -> Double) -> [Double]
      pick on f = [f r | (o, r) <- concat runs, o == on]
      wallOf (w, _, _) = w
      cpuOf (_, c, _) = c
      badN = sum [n | (_, (_, _, n)) <- concat runs]
      wallRatio = median (pick True wallOf) / median (pick False wallOf)
      cpuRatio = median (pick True cpuOf) / max 0.001 (median (pick False cpuOf))
      ok = badN == 0 && wallRatio <= 1.10
  tOff2 <- newHttpThrottleWith 24 0 96
  noise <- forM (take 8 (cycle [False, True])) $ \aFirst -> do
    x <- once (if aFirst then tOff else tOff2)
    y <- once (if aFirst then tOff2 else tOff)
    pure (if aFirst then (x, y) else (y, x))
  let ratio3 r = showFFloat (Just 3) (r :: Double) ""
      single = [wallOf y / wallOf x | (x, y) <- noise]
      noiseRatio = median (map (wallOf . snd) noise) / median (map (wallOf . fst) noise)
  say ("LOAD NOISE wall off/off=" ++ ratio3 noiseRatio ++ " single pairs " ++ ratio3 (minimum single)
       ++ " to " ++ ratio3 (maximum single))
  say ("LOAD " ++ (if ok then "PASS" else "FAIL") ++ " wall on/off=" ++ showFFloat (Just 3) wallRatio ""
       ++ " cpu on/off=" ++ showFFloat (Just 3) cpuRatio "" ++ " bad=" ++ show badN ++ " (bar: wall <= 1.100, bad 0)")
  unless ok exitFailure

main :: IO ()
main = withSocketsDo $ do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    ["--load-serve", p, b, d] -> loadServe (read p) (read b) (read d)
    ["--load-fetch", p, b, n] -> loadFetch (read p) (read b) (read n)
    ["--exit-with-stalls", h, b] -> exitWithStalls h b
    _ -> selftest args

-- | Row L's child: stalls both given up and still waited for, then the end of 'main'. Exit code 3 = not the state meant.
exitWithStalls :: String -> String -> IO ()
exitWithStalls headerUrl bodyUrl = do
  mgr <- H.newManager (H.managerSetProxy H.noProxy H.defaultManagerSettings)
  given <- newHttpThrottleWith 24 1000000 96
  waiting <- newHttpThrottle
  let stall t url = forkIO (quietly (viaStream t mgr url >> pure ()))
  replicateM_ 24 (stall given headerUrl)
  replicateM_ 12 (stall waiting headerUrl)
  replicateM_ 12 (stall waiting bodyUrl)
  threadDelay 3000000
  left <- httpAbandonedCount given
  unless (left == (if os == "mingw32" then 24 else 0)) (exitWith (ExitFailure 3))

selftest :: [String] -> IO ()
selftest args = do
  let unwatched = "--neg-no-watch" `elem` args
      neg = unwatched || "--neg-unbounded" `elem` args
      watch = 8 :: Double
      -- Linux: the kill lands at once, so nothing stays abandoned.
      stuck n = if os == "mingw32" then n else 0 :: Int
  say ("os=" ++ os ++ " mechanism=" ++ (if unwatched then "NEG no watcher" else if neg then "NEG unbounded" else "bounded") ++ " idle=" ++ fmt idleS
       ++ " watch=" ++ fmt watch ++ (if os == "mingw32" then "" else "  (NOT WINDOWS: a PASS here proves nothing)"))
  fails <- newIORef (0 :: Int)
  oks <- newIORef (0 :: Int)
  let check label ok detail = do
        say ((if ok then "ok   " else "FAIL ") ++ label ++ ": " ++ detail)
        modifyIORef' (if ok then oks else fails) (+ 1)
      pair t mgr url = do
        w1 <- start watch (viaStream t mgr url)
        w2 <- start watch (viaLbs t mgr url)
        o1 <- w1
        o2 <- w2
        pure (o1, o2)
      both (o1, o2) = "stream " ++ describe o1 ++ ", lbs " ++ describe o2
  mgr <- H.newManager (H.managerSetProxy H.noProxy H.defaultManagerSettings)
  t <- if unwatched then newHttpThrottleUnwatched 2 idleUs 8 else newHttpThrottleWith 2 (if neg then 0 else idleUs) 8
  healthy <- startStub Healthy
  -- I runs beside the other rows on its own throttle and is looked at last.
  waitI <- if neg then pure (pure (Nothing, 0)) else do
    tI <- newHttpThrottle
    moving <- startStub (SlowBody 3600000)
    start 60 (viaStream tI mgr (stUrl moving))

  stubA <- startStub HeaderStall
  a@(a1, a2) <- pair t mgr (stUrl stubA)
  check "A header stalls on every slot" (stalled a1 && stalled a2) (both a)
  c <- run watch (viaStream t mgr (stUrl healthy))
  check "C healthy after the stalls, stream" (good c && snd c < 1.5) (describe c)

  unless neg $ do
    c2 <- run watch (viaLbs t mgr (stUrl healthy))
    check "C2 healthy after the stalls, lbs" (good c2 && snd c2 < 1.5) (describe c2)
    stubB <- startStub BodyStall
    b@(b1, b2) <- pair t mgr (stUrl stubB)
    check "B body stalls on every slot" (stalled b1 && stalled b2) (both b)
    threadDelay 2000000
    closedB <- readIORef (stClosed stubB)
    leftA <- httpAbandonedCount t
    check "F body-stalled connections are closed by the client" (closedB == 2 && leftA == stuck 2)
      ("closed " ++ show closedB ++ " (want 2), still abandoned " ++ show leftA ++ " (want " ++ show (stuck 2) ++ ": A's)")
    slow <- startStub (SlowBody 500000)
    d <- run 20 (viaStream t mgr (stUrl slow))
    check "D slow steady body is not cut, stream" (good d && snd d >= 4) (describe d)
    e <- run 20 (viaLbs t mgr (stUrl slow))
    check "E slow steady body is not cut, lbs" (good e && snd e >= 4) (describe e)

    -- G: one slot and a 60 s idle bound, so only the cancel itself can give the slot back in time.
    tG <- newHttpThrottleWith 1 60000000 8
    stubG <- startStub HeaderStall
    caller <- forkIO (quietly (viaStream tG mgr (stUrl stubG) >> pure ()))
    threadDelay 500000
    _ <- forkIO (killThread caller)   -- never wait for the kill: on the old code it does not land
    g <- run watch (viaStream tG mgr (stUrl healthy))
    check "G a killed caller gives its slot back" (good g && snd g < 1.5) (describe g)

    tH <- newHttpThrottleWith 2 idleUs 1
    stubH <- startStub HeaderStall
    h@(h1, h2) <- pair tH mgr (stUrl stubH)
    leftH <- httpAbandonedCount tH
    hc <- run watch (viaStream tH mgr (stUrl healthy))
    check "H1 allowance 1: one slot back, one kept" (stalled h1 && stalled h2 && leftH == stuck 1 && good hc)
      (both h ++ "; abandoned " ++ show leftH ++ " (want " ++ show (stuck 1) ++ "); then " ++ describe hc)
    writeIORef (stRelease stubH) True
    threadDelay 2000000
    leftH2 <- httpAbandonedCount tH
    gauge <- startStub (Gauge 700000)
    waits <- replicateM 5 (start watch (viaStream tH mgr (stUrl gauge)))
    outs <- sequence waits
    peak <- readIORef (stPeak gauge)
    check "H2 every slot given back exactly once" (leftH2 == 0 && all good outs && peak == 2)
      ("abandoned " ++ show leftH2 ++ " (want 0), " ++ show (length (filter good outs)) ++ "/5 fetched, peak "
       ++ show peak ++ " (want 2)")

    -- J: Windows only. On Linux a kill lands at once, so nothing is ever abandoned.
    when (os == "mingw32") $ do
      tJ <- newHttpThrottleWith 24 idleUs 96
      stubJ <- startStub HeaderStall
      told <- newIORef (0 :: Int)
      back <- newIORef (0 :: Int)
      replicateM_ 130 $ forkIO $ do
        r <- try (viaStream tJ mgr (stUrl stubJ))
        case r of
          Left e | isStall e -> atomicModifyIORef' told (\n -> (n + 1, ()))
          _ -> pure ()
        atomicModifyIORef' back (\n -> (n + 1, ()))
      threadDelay 20000000   -- five rounds of 2 s, then nothing may change any more
      toldJ <- readIORef told
      backJ <- readIORef back
      leftJ <- httpAbandonedCount tJ
      peakJ <- readIORef (stPeak stubJ)
      check "J1 past the allowance a fetch waits, no new thread"
        (toldJ == 120 && backJ == 120 && leftJ == 96 && peakJ == 120)
        ("told " ++ show toldJ ++ " (want 120), back " ++ show backJ ++ " (want 120), abandoned " ++ show leftJ
         ++ " (want 96), reached the server " ++ show peakJ ++ " (want 120)")
      writeIORef (stRelease stubJ) True
      threadDelay 3000000
      backJ2 <- readIORef back
      leftJ2 <- httpAbandonedCount tJ
      j <- run watch (viaStream tJ mgr (stUrl healthy))
      check "J2 all of it comes back once the server lets go" (backJ2 == 130 && leftJ2 == 0 && good j)
        ("back " ++ show backJ2 ++ " (want 130), abandoned " ++ show leftJ2 ++ " (want 0); then " ++ describe j)

    setNumCapabilities 6   -- as the viewer: the end and the watcher really run at the same time
    tK <- newHttpThrottleWith 24 200000 2000
    late <- startStub Late
    whole <- newIORef (0 :: Int)
    toldK <- newIORef (0 :: Int)
    wrong <- newIORef (0 :: Int)
    done <- newEmptyMVar
    replicateM_ 48 $ forkIO $ do
      replicateM_ 25 $ do
        r <- try (viaStream tK mgr (stUrl late))
        let ref = case r of
              Right (200, b) | b == bodyBytes -> whole
              Left e | isStall e -> toldK
              _ -> wrong
        atomicModifyIORef' ref (\n -> (n + 1, ()))
      putMVar done ()
    backK <- timeout 90000000 (replicateM_ 48 (takeMVar done))
    threadDelay 2000000
    [nWhole, nTold, nWrong] <- mapM readIORef [whole, toldK, wrong]
    leftK <- httpAbandonedCount tK
    quick <- startStub (Gauge 100000)
    againK <- newIORef (0 :: Int)
    let fetchK :: Int -> IO Answer
        fetchK triesLeft = do
          r <- try (viaStream tK mgr (stUrl quick))
          case r of
            Right a -> pure a
            Left e | isStall e && triesLeft > 1 -> atomicModifyIORef' againK (\n -> (n + 1, ())) >> fetchK (triesLeft - 1)
                   | otherwise -> throwIO e
    outsK <- replicateM 72 (start watch (fetchK 3)) >>= sequence
    peakK <- readIORef (stPeak quick)
    nAgain <- readIORef againK
    check "K a fetch that ends as the watcher fires" (backK /= Nothing && nWhole + nTold == 1200 && nWrong == 0
        && nWhole >= 100 && nTold >= 100 && leftK == 0 && all good outsK
        && nAgain <= 8 && peakK >= 24 && peakK <= 24 + nAgain)   -- a told fetch may still be at the server
      ("whole " ++ show nWhole ++ ", told " ++ show nTold ++ ", wrong " ++ show nWrong ++ " (want 1200 in all, both kinds, 0 wrong), abandoned "
       ++ show leftK ++ " (want 0); then " ++ show (length (filter good outsK)) ++ "/72 fetched, " ++ show nAgain ++ " asked for again (want <= 8), peak "
       ++ show peakK ++ " (want 24, + 1 at most for each asked again)"
       ++ concatMap (\o -> "; not fetched: " ++ describe o) (take 3 (filter (not . good) outsK)))

    stubL <- startStub HeaderStall
    stubL2 <- startStub BodyStall
    exe <- getExecutablePath
    l0 <- getMonotonicTime
    (_, _, _, child) <- createProcess (proc exe ["--exit-with-stalls", stUrl stubL, stUrl stubL2])
    ended <- newEmptyMVar
    _ <- forkIO (waitForProcess child >>= putMVar ended)
    codeL <- timeout 20000000 (takeMVar ended)
    l1 <- getMonotonicTime
    when (codeL == Nothing) (terminateProcess child)
    check "L a program with stalls pending ends by itself" (codeL == Just ExitSuccess && l1 - l0 < 8)
      (show codeL ++ " after " ++ fmt (l1 - l0) ++ " s, 3 s of them its own wait (want ExitSuccess, < 8 s)")

    i <- waitI
    check "I shipped bound, body moving for 36 s is not cut" (good i && snd i >= 33) (describe i)

  nOk <- readIORef oks
  nFail <- readIORef fails
  let verdict = "passed=" ++ show nOk ++ " failed=" ++ show nFail
  if nFail == 0 then say ("PASS " ++ verdict) else say ("FAIL " ++ verdict) >> exitFailure
