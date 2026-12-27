{-# LANGUAGE ScopedTypeVariables #-}
-- | eventqueue-selftest (lane-FRACTAL 2026-11-05; Envy's EQG fix ruling, condition 5): the REAL
-- EventQueueGet loop (Viewer.EventQueue.runEventQueue) against a local STUB endpoint on 127.0.0.1.
-- Real waits, ~5 min: every hold below is the stub's, every backoff is the loop's own.
--   C  502 x5 -> unchanged: re-polled at once, each counted as a timeout.
--   D  a 500 WITH a valid LLSD batch (id 7, one event) is never dispatched (2026-12-17; was "dispatched
--      as today"): fast = an R2-18 error (backoff 3 s), held 10.5 s = an empty poll; every ack stays 0.
--   F  a 200 with an events array but no integer id -> skipped, ack unchanged (was dispatched + ack 0+1).
--   G  a 200 with an id but no events array -> skipped, ack unchanged (was ack 7).
--   H  the same id twice -> the second is dropped as a resend (one backoff), then id 8 is taken.
--   I  a LOWER id than the ack -> "sim reset", accepted: dispatched, and the next poll acks it.
--   J  a 200 without an id HELD 10.5 s x12 = quiet polls: the loop stays alive, no backoff gap, no
--      error line, one warn line (first of the streak) + ONE "held 2xx skip streak 10" line.
-- Only an EnableSimulator event is ever served; the case counts its eqOnChildEvent calls = dispatches.
--   E  boundary: a 500 held 5 s, then a 501 held 10.5 s -> both still R2-18 errors (backoff 3 s, 6 s).
--   A  held 5xx x12 (500 x10, 503, 504; 10.5 s each, unparseable) -> the loop stays alive: a 13th
--      poll comes, no backoff gap, no "unparseable body" line, ONE "held 5xx streak 10" line.
--   B  NEG: fast 500 x10 (answered at once) -> the loop stops ON ITS OWN after poll 10 (R2-18 kept).
-- Each case but B ends the loop through its own stop flag (the stub sets it when its script runs out,
-- then answers 502), so the exit path (phase Stopped + the done=true release) is checked as well.
-- The 5xx bodies are EMPTY: deserialize's guaranteed Left, the same `not parsedOk` branch a sim's HTML
-- or text body takes; every case also counts the "[EQG] LLSD parse error" lines it expects.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forever, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (toLower)
import Data.IORef
import Data.List (isInfixOf)
import GHC.Clock (getMonotonicTime)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import qualified Network.HTTP.Client as H
import Network.Socket (Family(AF_INET), SockAddr(SockAddrInet), Socket, SocketOption(ReuseAddr),
                       SocketType(Stream), accept, bind, close, defaultProtocol, listen,
                       setSocketOption, socket, socketPort, tupleToHostAddress, withSocketsDo)
import qualified Network.Socket.ByteString as NSB
import Numeric (showFFloat)
import System.Exit (exitFailure)
import System.IO (BufferMode(LineBuffering), IOMode(WriteMode), hClose, hFlush, hSetBuffering,
                  hSetEncoding, readFile', stdout, utf8, withFile)
import System.Timeout (timeout)

import qualified Viewer.CircuitHealth as CH
import Viewer.EventQueue (EQCallback(..), runEventQueue)

-- | One scripted answer to a poll: hold (s), HTTP status, body.
data Reply = Reply Double Int BS.ByteString

-- | Per poll the stub saw: (arrived, answered, ack in the request), monotonic seconds.
type Poll = (Double, Double, Int)

data Run = Run
  { rPolls    :: [Poll]
  , rReleases :: [Int]       -- acks of the done=true releases
  , rLog      :: [String]    -- the loop's stdout during the case
  , rEnded    :: Bool        -- runEventQueue returned before the deadline
  , rAlive    :: Bool        -- the stop flag at the end: True = the loop stopped on its own
  , rDispatched :: Int       -- events the loop dispatched (eqOnChildEvent calls)
  , rSnap     :: CH.CircuitHealthSnapshot
  }

assertCase :: String -> Bool -> IO Int
assertCase label passed = do
  unless passed $ do
    putStrLn $ "[EVENTQUEUE-SELFTEST] FAIL " ++ label
    exitFailure
  putStrLn $ "[EVENTQUEUE-SELFTEST] ok " ++ label
  pure 1

note :: String -> IO ()
note s = putStrLn ("[EVENTQUEUE-SELFTEST] " ++ s) >> hFlush stdout

fmt :: Double -> String
fmt x = showFFloat (Just 1) x ""

count :: String -> [String] -> Int
count needle = length . filter (needle `isInfixOf`)

-- | Time from one poll's answer to the next poll's arrival (0 = re-polled at once, else a backoff).
gaps :: [Poll] -> [Double]
gaps ps = zipWith (\(_, answered, _) (arrived, _, _) -> arrived - answered) ps (drop 1 ps)

acks :: [Poll] -> [Int]
acks ps = [ k | (_, _, k) <- ps ]

noCallbacks :: EQCallback
noCallbacks = EQCallback
  { eqOnChildEvent = \_ _ -> pure ()
  , eqOnParcelProperties = \_ _ _ _ _ -> pure ()
  , eqOnTeleportFinish = \_ _ _ _ _ _ -> pure ()
  , eqOnTeleportLocal = \_ _ _ _ _ _ _ -> pure ()
  , eqOnTeleportFailed = \_ _ -> pure ()
  , eqOnGenericMessage = \_ -> pure ()
  , eqOnChatterBoxInvitation = \_ _ _ _ _ -> pure ()
  , eqOnChatterBoxSessionStart = \_ _ -> pure ()
  , eqOnChatterBoxSessionEvent = \_ _ _ _ -> pure ()
  , eqOnChatterBoxAgentListUpdate = \_ _ -> pure ()
  , eqOnCrossedRegion = \_ _ _ _ _ -> pure ()
  , eqOnObjectAnimation = \_ _ -> pure ()
  , eqOnAgentGroupDataUpdate = \_ -> pure ()
  }

-- ------------------------------------------------------------------ the stub EventQueueGet endpoint

releaseMark, ackKey :: BS.ByteString
releaseMark = BS8.pack "<key>done</key><boolean>true</boolean>"
ackKey = BS8.pack "<key>ack</key><integer>"

ackOf :: BS.ByteString -> Int
ackOf body = case BS.breakSubstring ackKey body of
  (_, rest) | not (BS.null rest) -> maybe (-1) fst (BS8.readInt (BS.drop (BS.length ackKey) rest))
  _ -> (-1)

-- | Read one HTTP request; returns its body (Content-Length bytes).
readRequest :: Socket -> IO BS.ByteString
readRequest conn = go BS.empty
  where
    go acc = case BS.breakSubstring (BS8.pack "\r\n\r\n") acc of
      (hdr, rest) | not (BS.null rest) -> readBody (contentLength hdr) (BS.drop 4 rest)
      _ -> do
        chunk <- NSB.recv conn 4096
        if BS.null chunk then pure BS.empty else go (acc <> chunk)
    readBody len acc
      | BS.length acc >= len = pure acc
      | otherwise = do
          chunk <- NSB.recv conn 4096
          if BS.null chunk then pure acc else readBody len (acc <> chunk)
    contentLength hdr =
      case [ v | l <- BS8.lines hdr, let (k, v) = BS8.break (== ':') l
               , BS8.map toLower k == BS8.pack "content-length" ] of
        (v : _) -> maybe 0 fst (BS8.readInt (BS8.dropWhile (`elem` ": ") v))
        [] -> 0

respond :: Socket -> Int -> BS.ByteString -> IO ()
respond conn status body = NSB.sendAll conn $ BS.concat
  [ BS8.pack ("HTTP/1.1 " ++ show status ++ " " ++ reasonPhrase status ++ "\r\n"
              ++ "Content-Length: " ++ show (BS.length body) ++ "\r\n"
              ++ "Connection: close\r\n\r\n")
  , body ]

reasonPhrase :: Int -> String
reasonPhrase s = case s of
  200 -> "OK"
  500 -> "Internal Server Error"
  501 -> "Not Implemented"
  502 -> "Upstream error"
  503 -> "Service Unavailable"
  504 -> "Gateway Timeout"
  _   -> "Status"

-- | The stub on 127.0.0.1 (an OS-picked port). Poll k (1-based) gets script !! (k-1). Past the script,
-- `onScriptEnd` runs FIRST (the case sets the loop's stop flag) and the poll gets a fast 502, so the
-- loop leaves through its own stop-flag path. A done=true release gets a 200 at once.
startStub :: [Reply] -> IO () -> IO (Socket, String, IORef [Poll], IORef [Int])
startStub script onScriptEnd = do
  sock <- socket AF_INET Stream defaultProtocol
  setSocketOption sock ReuseAddr 1
  bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen sock 16
  port <- socketPort sock
  pollsRef <- newIORef []
  releasesRef <- newIORef []
  countRef <- newIORef (0 :: Int)
  let serve conn = do
        body <- readRequest conn
        if BS.null body
          then pure ()  -- a connection that sent no request: not a poll
          else if releaseMark `BS.isInfixOf` body
          then do
            atomicModifyIORef' releasesRef (\rs -> (rs ++ [ackOf body], ()))
            respond conn 200 (BS8.pack "<llsd><undef /></llsd>")
          else do
            arrived <- getMonotonicTime
            k <- atomicModifyIORef' countRef (\n -> (n + 1, n + 1))
            Reply hold status rbody <-
              if k <= length script
                then pure (script !! (k - 1))
                else onScriptEnd >> pure (Reply 0 502 (BS8.pack "Upstream error: "))
            when (hold > 0) $ threadDelay (round (hold * 1000000))
            respond conn status rbody
            answered <- getMonotonicTime
            atomicModifyIORef' pollsRef (\ps -> (ps ++ [(arrived, answered, ackOf body)], ()))
      quietly act = do
        r <- try act
        case r of
          Left (_ :: SomeException) -> pure ()
          Right () -> pure ()
  _ <- forkIO $ quietly $ forever $ do
    (conn, _) <- accept sock
    forkIO (quietly (serve conn `finally` close conn))
  pure (sock, "http://127.0.0.1:" ++ show port ++ "/cap/eqg-selftest-stub", pollsRef, releasesRef)

-- ------------------------------------------------------------------ one case = one real loop

-- | Run an action with stdout sent to a file (the loop logs with putStrLn); returns its lines.
captureStdout :: FilePath -> IO a -> IO (a, [String])
captureStdout path act = do
  hFlush stdout
  saved <- hDuplicate stdout
  r <- withFile path WriteMode $ \h -> do
    hSetEncoding h utf8
    hDuplicateTo h stdout
    act `finally` (hFlush stdout >> hDuplicateTo saved stdout)
  hClose saved
  text <- readFile' path
  pure (r, lines text)

waitFor :: Double -> IO Bool -> IO ()
waitFor secs cond = do
  t0 <- getMonotonicTime
  let go = do
        ok <- cond
        now <- getMonotonicTime
        unless (ok || now - t0 > secs) (threadDelay 50000 >> go)
  go

runCase :: String -> [Reply] -> Double -> IO Run
runCase name script deadline = do
  note ("case " ++ name ++ ": " ++ show (length script) ++ " scripted polls, deadline "
        ++ show (round deadline :: Int) ++ " s")
  mgr <- H.newManager (H.managerSetProxy H.noProxy H.defaultManagerSettings)
  health <- CH.newCircuitHealthAt True 0
  aliveRef <- newIORef True
  dispRef <- newIORef (0 :: Int)
  let countingCallbacks = noCallbacks
        { eqOnChildEvent = \_ _ -> atomicModifyIORef' dispRef (\n -> (n + 1, ())) }
  (sock, url, pollsRef, releasesRef) <- startStub script (writeIORef aliveRef False)
  doneVar <- newEmptyMVar
  t0 <- getMonotonicTime
  (ended, logLines) <- captureStdout ("eventqueue-selftest-" ++ name ++ ".log") $ do
    _ <- forkIO $ do
      res <- try (runEventQueue mgr ("selftest-" ++ name) url aliveRef health countingCallbacks)
      case res of
        Left (e :: SomeException) -> putStrLn ("[EVENTQUEUE-SELFTEST] loop threw: " ++ show e)
        Right () -> pure ()
      putMVar doneVar ()
    finished <- timeout (round (deadline * 1000000)) (takeMVar doneVar)
    -- The exit path's done=true release runs on its own thread: let it land (bounded).
    waitFor 5 (not . null <$> readIORef releasesRef)
    threadDelay 300000
    pure (finished == Just ())
  t1 <- getMonotonicTime
  close sock
  polls <- readIORef pollsRef
  releases <- readIORef releasesRef
  alive <- readIORef aliveRef
  dispatched <- readIORef dispRef
  snap <- CH.circuitHealthPeekAt health t1
  mapM_ (\l -> putStrLn ("  | " ++ l)) logLines
  note ("case " ++ name ++ ": " ++ show (length polls) ++ " polls in " ++ fmt (t1 - t0) ++ " s; holds "
        ++ unwords [ fmt (b - a) | (a, b, _) <- polls ] ++ "; gaps " ++ unwords (map fmt (gaps polls))
        ++ "; acks " ++ show (acks polls) ++ "; releases " ++ show releases
        ++ "; dispatched " ++ show dispatched
        ++ "; eqgTimeouts " ++ show (CH.chsEqgTimeouts snap) ++ "; phase " ++ show (CH.chsEqgPhase snap)
        ++ "; ended " ++ show ended ++ "; stopFlagStillTrue " ++ show alive)
  pure Run { rPolls = polls, rReleases = releases, rLog = logLines, rEnded = ended, rAlive = alive
           , rDispatched = dispatched, rSnap = snap }

exitPathOk :: Run -> [Int] -> Bool
exitPathOk run rel = CH.chsEqgPhase (rSnap run) == CH.EqgStopped && rReleases run == rel

main :: IO ()
main = withSocketsDo $ do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  tStart <- getMonotonicTime
  let unparseable hold status = Reply hold status BS.empty
      upstream = Reply 0 502 (BS8.pack "Upstream error: ")
      -- No <?xml prolog: deserializeXML reads <llsd> at the start only (run 1 on BoxName failed D with one).
      -- One EnableSimulator event: dispatched, it calls eqOnChildEvent (the case counts it).
      oneEvent = "<map><key>message</key><string>EnableSimulator</string><key>body</key><map /></map>"
      batch :: Int -> BS.ByteString
      batch i = BS8.pack ("<llsd><map><key>events</key><array>" ++ oneEvent ++ "</array><key>id</key><integer>"
                          ++ show i ++ "</integer></map></llsd>")
      noId = BS8.pack ("<llsd><map><key>events</key><array>" ++ oneEvent ++ "</array></map></llsd>")
      noEvents = BS8.pack "<llsd><map><key>id</key><integer>7</integer></map></llsd>"

  -- C: 502 = the documented quiet answer: unchanged.
  runC <- runCase "C" (replicate 5 upstream) 15
  nC <- sequence
    [ assertCase "C-ended-by-stop-flag" (rEnded runC && not (rAlive runC))
    , assertCase "C-polls-6" (length (rPolls runC) == 6)
    , assertCase "C-repolled-at-once" (all (< 1.5) (gaps (rPolls runC)))
    , assertCase "C-eqgTimeouts-6" (CH.chsEqgTimeouts (rSnap runC) == 6)
    , assertCase "C-no-parse-lines" (count "LLSD parse error" (rLog runC) == 0
                                     && count "unparseable body" (rLog runC) == 0)
    , assertCase "C-exit-path" (exitPathOk runC [0])
    ]

  -- D (flipped 2026-12-17): a 500 whose body IS a valid batch is never dispatched and never acked.
  -- Fast: an R2-18 error (backoff 3 s). Held 10.5 s: an empty poll (re-polled at once, counts reset).
  runD <- runCase "D" [Reply 0 500 (batch 7), Reply 10.5 500 (batch 7)] 35
  nD <- sequence
    [ assertCase "D-ended-by-stop-flag" (rEnded runD && not (rAlive runD))
    , assertCase "D-not-dispatched" (rDispatched runD == 0)
    , assertCase "D-acks-unchanged-0" (acks (rPolls runD) == [0, 0, 0])
    , assertCase "D-fast-500-one-error" (count "status 500 with an LLSD body (#1): not dispatched, ack 0 kept"
                                           (rLog runD) == 1
                                         && count "with an LLSD body" (rLog runD) == 1)
    , assertCase "D-backoff-then-held-at-once" (case gaps (rPolls runD) of
                                                  [g1, g2] -> g1 >= 2.5 && g2 < 1.5
                                                  _ -> False)
    , assertCase "D-no-parse-lines" (count "LLSD parse error" (rLog runD) == 0
                                     && count "unparseable body" (rLog runD) == 0)
    , assertCase "D-eqgTimeouts-2" (CH.chsEqgTimeouts (rSnap runD) == 2)
    , assertCase "D-exit-path" (exitPathOk runD [0])
    ]

  -- F: a 200 with events but no integer id: skipped, ack unchanged (no invented ack 0+1).
  runF <- runCase "F" [Reply 0 200 noId] 15
  nF <- sequence
    [ assertCase "F-ended-by-stop-flag" (rEnded runF && not (rAlive runF))
    , assertCase "F-not-dispatched" (rDispatched runF == 0)
    , assertCase "F-ack-unchanged-0" (acks (rPolls runF) == [0, 0])
    , assertCase "F-warn-line" (count "status 200 without an integer id (#1): skipped, ack 0 kept" (rLog runF) == 1)
    , assertCase "F-backoff" (case gaps (rPolls runF) of
                                [g1] -> g1 >= 2.5
                                _ -> False)
    , assertCase "F-exit-path" (exitPathOk runF [0])
    ]

  -- G: a 200 with an id but no events array: skipped, ack unchanged (the old loop acked 7).
  runG <- runCase "G" [Reply 0 200 noEvents] 15
  nG <- sequence
    [ assertCase "G-ended-by-stop-flag" (rEnded runG && not (rAlive runG))
    , assertCase "G-not-dispatched" (rDispatched runG == 0)
    , assertCase "G-ack-unchanged-0" (acks (rPolls runG) == [0, 0])
    , assertCase "G-warn-line" (count "status 200 without an events array (#1): skipped, ack 0 kept" (rLog runG) == 1)
    , assertCase "G-exit-path" (exitPathOk runG [0])
    ]

  -- H: id 7, id 7 again, id 8: the repeat is dropped as a resend (one backoff), then 8 is taken.
  runH <- runCase "H" [Reply 0 200 (batch 7), Reply 0 200 (batch 7), Reply 0 200 (batch 8)] 20
  nH <- sequence
    [ assertCase "H-ended-by-stop-flag" (rEnded runH && not (rAlive runH))
    , assertCase "H-dispatched-2" (rDispatched runH == 2)
    , assertCase "H-acks-0-7-7-8" (acks (rPolls runH) == [0, 7, 7, 8])
    , assertCase "H-resend-line" (count "id 7 == last ack: resend dropped (#1)" (rLog runH) == 1
                                  && count "resend dropped" (rLog runH) == 1)
    , assertCase "H-gaps-once-backoff-once" (case gaps (rPolls runH) of
                                               [g1, g2, g3] -> g1 < 1.5 && g2 >= 2.5 && g3 < 1.5
                                               _ -> False)
    , assertCase "H-no-sim-reset" (count "sim reset" (rLog runH) == 0)
    , assertCase "H-exit-path" (exitPathOk runH [8])
    ]

  -- I: id 9 then id 3 (LOWER than the ack): the sim restarted its queue; accepted and acked.
  runI <- runCase "I" [Reply 0 200 (batch 9), Reply 0 200 (batch 3)] 15
  nI <- sequence
    [ assertCase "I-ended-by-stop-flag" (rEnded runI && not (rAlive runI))
    , assertCase "I-dispatched-2" (rDispatched runI == 2)
    , assertCase "I-acks-0-9-3" (acks (rPolls runI) == [0, 9, 3])
    , assertCase "I-sim-reset-line" (count "id 3 < last ack 9: sim reset, accepted" (rLog runI) == 1)
    , assertCase "I-no-backoff" (all (< 1.5) (gaps (rPolls runI)))
    , assertCase "I-exit-path" (exitPathOk runI [3])
    ]

  -- J: a 200 without an id, HELD 10.5 s, x12: quiet polls (only a FAST 2xx skip is an R2-18 error).
  runJ <- runCase "J" (replicate 12 (Reply 10.5 200 noId)) 170
  nJ <- sequence
    [ assertCase "J-alive-after-12-held-skips" (rEnded runJ && not (rAlive runJ) && length (rPolls runJ) == 13)
    , assertCase "J-stub-held-each-10.5s" (all (>= 10.4) [ b - a | (a, b, _) <- take 12 (rPolls runJ) ])
    , assertCase "J-no-backoff" (all (< 1.5) (gaps (rPolls runJ)))
    , assertCase "J-not-dispatched" (rDispatched runJ == 0)
    , assertCase "J-acks-unchanged" (all (== 0) (acks (rPolls runJ)))
    , assertCase "J-no-error-lines" (count "(#" (rLog runJ) == 0 && count "too many" (rLog runJ) == 0)
    , assertCase "J-one-warn-line" (count "status 200 without an integer id, held " (rLog runJ) == 1
                                    && count "a quiet poll, skipped, ack 0 kept" (rLog runJ) == 1)
    , assertCase "J-one-streak-line-at-10" (count "held 2xx skip streak" (rLog runJ) == 1
                                            && count "held 2xx skip streak 10 (status 200" (rLog runJ) == 1)
    , assertCase "J-eqgTimeouts-13" (CH.chsEqgTimeouts (rSnap runJ) == 13)
    , assertCase "J-exit-path" (exitPathOk runJ [0] && count "shutting down (stop flag)" (rLog runJ) == 1)
    ]

  -- E: boundary. Held < 10 s, or a status outside 500/503/504, stays an R2-18 error.
  runE <- runCase "E" [unparseable 5 500, unparseable 10.5 501] 45
  nE <- sequence
    [ assertCase "E-ended-by-stop-flag" (rEnded runE && not (rAlive runE))
    , assertCase "E-polls-3" (length (rPolls runE) == 3)
    , assertCase "E-both-errors" (count "unparseable body (#1), status 500" (rLog runE) == 1
                                  && count "unparseable body (#2), status 501" (rLog runE) == 1)
    , assertCase "E-backoff-3-then-6" (case gaps (rPolls runE) of
                                         [g1, g2] -> g1 >= 2.5 && g2 >= 5.5
                                         _ -> False)
    , assertCase "E-no-held-streak" (count "held 5xx streak" (rLog runE) == 0)
    , assertCase "E-eqgTimeouts-1" (CH.chsEqgTimeouts (rSnap runE) == 1)
    , assertCase "E-exit-path" (exitPathOk runE [0])
    ]

  -- A: held 5xx x12 = quiet polls that expired with the wrong status: the 502 path.
  runA <- runCase "A" (replicate 10 (unparseable 10.5 500) ++ [unparseable 10.5 503, unparseable 10.5 504]) 170
  nA <- sequence
    [ assertCase "A-alive-after-12-held-5xx" (rEnded runA && not (rAlive runA) && length (rPolls runA) == 13)
    , assertCase "A-stub-held-each-10.5s" (all (>= 10.4) [ b - a | (a, b, _) <- take 12 (rPolls runA) ])
    , assertCase "A-no-backoff-errCount-0" (all (< 1.5) (gaps (rPolls runA)))
    , assertCase "A-parse-lines-12" (count "LLSD parse error" (rLog runA) == 12)
    , assertCase "A-no-unparseable-error" (count "unparseable body" (rLog runA) == 0)
    , assertCase "A-one-streak-line-at-10" (count "held 5xx streak" (rLog runA) == 1
                                            && count "held 5xx streak 10 (status 500" (rLog runA) == 1)
    , assertCase "A-eqgTimeouts-13" (CH.chsEqgTimeouts (rSnap runA) == 13)
    , assertCase "A-acks-unchanged" (all (== 0) (acks (rPolls runA)))
    , assertCase "A-exit-path" (exitPathOk runA [0] && count "shutting down (stop flag)" (rLog runA) == 1)
    ]

  -- B: NEG. Fast 500 x10 must still stop the loop on its own (R2-18's backoff + stop kept).
  runB <- runCase "B" (replicate 10 (unparseable 0 500)) 175
  nB <- sequence
    [ assertCase "B-NEG-stopped-on-its-own" (rEnded runB && rAlive runB)
    , assertCase "B-polls-10" (length (rPolls runB) == 10)
    , assertCase "B-stop-line" (count "unparseable body (#10), status 500" (rLog runB) == 1
                                && count "too many parse failures, stopping" (rLog runB) == 1)
    , assertCase "B-backoff-kept" (let gs = gaps (rPolls runB)
                                   in length gs == 9
                                      && and (zipWith (\k g -> g >= 3 * k - 0.5) [1 :: Double ..] gs))
    , assertCase "B-no-held-streak" (count "held 5xx streak" (rLog runB) == 0)
    , assertCase "B-eqgTimeouts-0" (CH.chsEqgTimeouts (rSnap runB) == 0)
    , assertCase "B-exit-path" (exitPathOk runB [0] && count "shutting down" (rLog runB) == 0)
    ]

  tEnd <- getMonotonicTime
  putStrLn $ "[EVENTQUEUE-SELFTEST] passed=" ++ show (sum (nC ++ nD ++ nF ++ nG ++ nH ++ nI ++ nJ ++ nE ++ nA ++ nB))
          ++ " failed=0 stub=127.0.0.1 secs=" ++ fmt (tEnd - tStart)
