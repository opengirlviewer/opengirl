{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import qualified OpenGirl.Env
import Audio.Broadcast.Config
import Audio.Broadcast.Session
import Audio.Broadcast.Icecast
import Audio.Broadcast.PcmQueue
import Control.Concurrent.STM (atomically)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import System.Timeout (timeout)
import qualified Data.ByteString as B
import Control.Monad (unless, forM_)
import qualified Data.Text as T
import Data.Either (isLeft)
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check label ok = unless ok $ putStrLn ("FAIL " ++ label) >> exitFailure

start :: Session -> Session
start s = case begin s of Right (next,_) -> next; Left _ -> error "test setup start"
send :: Event -> Session -> Session
send e s = fst (advance (generation s) e s)
live :: Session
live = foldl (flip send) (start initialSession)
       [PipelineReady,SocketConnected,StreamAccepted,AudioWritten 100]

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  check "Win10 input" (sourceSupport 19045 (InputDevice "endpoint") == Supported)
  check "Win10 system loopback" (sourceSupport 19045 (SystemLoopback "endpoint") == Supported)
  check "Win10 app unavailable" (sourceSupport 19045 (ApplicationTree 1 10) /= Supported)
  check "20348 app supported" (sourceSupport 20348 (ApplicationTree 1 10) == Supported)
  check "PID identity required" (sourceSupport 22631 (ApplicationTree 1 0) /= Supported)
  let mk = destination Icecast "radio.example" 8000 True
  forM_ ["/live\r\nAuthorization: bad","//x?query","/a#fragment","/a%","/a%GG","/a b"] $ \path ->
    check "mount injection/invalid escape" (isLeft (mk path "source" "test-only-secret"))
  check "source credentials rejected" (isLeft (destination Icecast "user@host" 80 False "/m" "source" "x"))
  check "explicit source port" (isLeft (destination Icecast "host" 0 False "/m" "source" "x"))
  check "username colon rejected" (isLeft (mk "/m" "user:name" "x"))
  check "legacy password line rejected" (isLeft (destination ShoutcastLegacy "host" 8001 False "" "source" "x\nadmin"))
  case mk "/live%20set.mp3" "source" "test-only-secret" of
    Left _ -> check "valid destination" False
    Right d -> do
      check "secret redacted" (not (T.isInfixOf "test-only-secret" (T.pack (show d))))
      check "auth serializer sees correct secret" (withDestinationPassword d (== "test-only-secret"))
  check "valid MP3 profile" (mp3Profile 48000 2 128 /= Left InvalidAudioProfile)
  check "invalid audio profile" (isLeft (mp3Profile 96000 6 128))
  check "idle cannot start by worker message" (send PipelineReady initialSession == initialSession)
  check "live needs accepted bytes" (phase (foldl (flip send) (start initialSession)
      [PipelineReady,SocketConnected,AudioWritten 1,StreamAccepted,AudioWritten 0]) == Authenticating)
  check "live after accepted bytes" (phase live == Broadcasting)
  check "duplicate start refused" (isLeft (begin live))
  let old = generation live
      (closing, closeEffects) = advance old (FailedWith NetworkLost) live
  check "network failure closes first" (phase closing == Stopping && closeEffects == [CloseResources old])
  check "no timer restart before closure" (send RetryDue closing == closing)
  let retry = send ResourcesClosed closing
      restarted = send RetryDue retry
  check "reconnect starts fresh generation" (phase restarted == Preparing && generation restarted == old + 1)
  check "old worker cannot promote new session" (fst (advance old PipelineReady restarted) == restarted)
  check "old failure cannot stop new session" (fst (advance old (FailedWith SourceLost) restarted) == restarted)
  let (stopped,_) = stop closing
  check "stop cancels pending retry" (phase (send ResourcesClosed stopped) == Idle)
  check "late retry cannot restart stopped session" (phase (send RetryDue (fst (stop retry))) == Idle)
  let authFail = send ResourcesClosed (send (FailedWith AuthenticationRejected) live)
  check "auth never auto retries" (phase authFail == Failed && send RetryDue authFail == authFail)
  let lostSource = send ResourcesClosed (send (FailedWith SourceLost) live)
  check "source loss never changes source or retries" (phase lostSource == Failed)
  check "new explicit intent can restart failure" (phase (start lostSource) == Preparing)
  -- Exercise event orderings through depth four after STOP.
  let events = [PipelineReady,SocketConnected,StreamAccepted,AudioWritten 1,
                FailedWith NetworkLost,FailedWith WorkerLost,ResourcesClosed,RetryDue]
      states 0 s = [s]
      states n s = s : concatMap (\e -> states (n-1) (send e s)) events
      starts = [initialSession, start initialSession, live, closing, retry, authFail]
  forM_ starts $ \s -> forM_ (states (4::Int) (fst (stop s))) $ \s' ->
    check "stop invariant across event orderings"
      (not (wantsBroadcast s') && elem (phase s') [Idle,Stopping])
  let wire = "HTTP/1.1 100 Continue\r\nServer: fixture\r\n\r\nHTTP/1.0 200 OK\r\n\r\n"
      expectedReply = Response ContinueStreaming "HTTP/1.0 200 OK\r\n\r\n"
      fragmented i = case feedResponse newResponseReader (B.take i wire) of
        Right (NeedMore reader) -> feedResponse reader (B.drop i wire)
        other -> other
  -- Every split before the first header terminator must parse exactly the
  -- same response and preserve the following response without consuming it.
  forM_ [0 .. 39] $ \i -> check "fragmented interim response" (fragmented i == Right expectedReply)
  check "final response" (feedResponse newResponseReader "HTTP/1.0 200 OK\r\n\r\n" == Right (Response (SourceAccepted 200) ""))
  check "auth rejection" (feedResponse newResponseReader "HTTP/1.1 401 Unauthorized\r\n\r\n" == Right (Response (SourceRejected 401) ""))
  check "redirect never auto follows credentials" (feedResponse newResponseReader "HTTP/1.1 302 Found\r\nLocation: http://other\r\n\r\n" == Right (Response (SourceRejected 302) ""))
  forM_ ["HTTP/1.1 20 OK\r\n\r\n","HTTP/1.1 2000 OK\r\n\r\n","HTTP/1.1 200 OK\nInjected: x\r\n\r\n","HTTP/1.1 200 OK\r\nbad-header\r\n\r\n"] $ \bad ->
    check "malformed response refused" (isLeft (feedResponse newResponseReader bad))
  check "bounded response buffering" (feedResponse newResponseReader (B.replicate 16385 65) == Left HeaderTooLarge)
  case destination Icecast "localhost" 8000 False "/owned.mp3" "source" "test-only-secret" >>= either (const (Left InvalidMount)) Right . sourceRequest of
    Left _ -> check "request setup" False
    Right request -> do
      check "request diagnostic redacted" (show request == "SourceRequest <redacted>")
      withSourceRequest request $ \bytes -> do
        check "PUT source route" (B.isPrefixOf "PUT /owned.mp3 HTTP/1.1\r\n" bytes)
        check "source authentication serialized" (B.isInfixOf "Authorization: Basic c291cmNlOnRlc3Qtb25seS1zZWNyZXQ=" bytes)
        check "2.4 baseline not chunked" (not (B.isInfixOf "Transfer-Encoding" bytes))
  case mp3Profile 48000 2 128 of
    Left _ -> check "queue profile" False
    Right profile -> do
      q <- newPcmQueue profile 2
      case q of
        Nothing -> check "queue creation" False
        Just queue -> do
          let pcm = B.replicate 384 42 -- 96 stereo PCM16 frames = 2 ms
          atomically (tryPushPcm queue pcm) >>= check "queue capacity fits" . (== Enqueued)
          atomically (tryPushPcm queue pcm) >>= check "full returns without waiting" . (== Full)
          atomically (tryPushPcm queue (B.singleton 1)) >>= check "alignment required" . (== InvalidPcmAlignment)
          atomically (readPcm queue) >>= check "audio unchanged" . (== Just pcm)
          forM_ [1..100::Int] $ \_ -> atomically (tryPushPcm queue B.empty) >>= check "empty no storage" . (== Enqueued)
          stats <- atomically (pcmQueueStats queue)
          check "bounded accounting" (queuedFrames stats == 0 && capacityFrames stats == 96 && overflowFrames stats == 96 && highWaterFrames stats == 96)
          result <- newEmptyMVar
          _ <- forkIO (atomically (readPcm queue) >>= putMVar result)
          atomically (closePcmQueue queue)
          timeout 2000000 (takeMVar result) >>= check "close wakes consumer" . (== Just Nothing)
          atomically (tryPushPcm queue pcm) >>= check "closed producer refused" . (== Closed)
      q2 <- newPcmQueue profile 2
      case q2 of
        Nothing -> check "second queue" False
        Just queue -> do
          _ <- atomically (tryPushPcm queue (B.replicate 384 42))
          atomically (closePcmQueue queue >> closePcmQueue queue)
          atomically (readPcm queue) >>= check "stop discards stale audio" . (== Nothing)
          stats <- atomically (pcmQueueStats queue)
          check "close idempotent accounting" (discardedOnCloseFrames stats == 96 && queueClosed stats)
  putStrLn "PASS DJ_CORE capabilities/config/lifecycle/stop-ordering/source-protocol/bounded-PCM"
