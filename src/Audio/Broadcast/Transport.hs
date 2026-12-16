{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- Private-fixture Icecast transport. Public source protocol only.
-- TLS destinations are refused until the TLS adapter is implemented.
module Audio.Broadcast.Transport (withIcecastSink, withIcecastSinkObserved, withIcecastSinkTelemetry) where
import Audio.Broadcast.Config
import Audio.Broadcast.Icecast
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString as B
import qualified Data.Text as T
import Network.Socket
import qualified Network.Socket.ByteString as N
import System.Timeout (timeout)

bounded :: String -> IO a -> IO a
bounded label action = timeout 5000000 action >>= maybe (throwIO (userError label)) pure

withIcecastSink :: Destination -> ((B.ByteString -> IO ()) -> IO a) -> IO a
withIcecastSink destinationConfig = withIcecastSinkObserved destinationConfig (\_ _ -> pure ())

withIcecastSinkObserved :: Destination -> (Int -> Bool -> IO ()) -> ((B.ByteString -> IO ()) -> IO a) -> IO a
withIcecastSinkObserved destinationConfig reportWrite = withIcecastSinkTelemetry destinationConfig reportWrite (const (pure ()))

withIcecastSinkTelemetry :: Destination -> (Int -> Bool -> IO ()) -> (Int -> IO ())
                        -> ((B.ByteString -> IO ()) -> IO a) -> IO a
withIcecastSinkTelemetry destinationConfig reportWrite reportQueue action = do
  when (destinationTls destinationConfig) (throwIO (userError "TLS source adapter not yet available"))
  when (destinationFamily destinationConfig /= Icecast) (throwIO (userError "Icecast destination required"))
  -- Plain Icecast is explicit in the profile. TLS is never silently downgraded.
  request <- either (throwIO . userError . show) pure (sourceRequest destinationConfig)
  withSocketsDo $ bracket open close $ \socketHandle -> mask $ \restore -> do
    bounded "source request timeout" (withSourceRequest request (N.sendAll socketHandle))
    permitted <- newEmptyTMVarIO :: IO (TMVar (Either SomeException ()))
    accepted <- newEmptyTMVarIO :: IO (TMVar ())
    failure <- newEmptyTMVarIO :: IO (TMVar SomeException)
    queue <- newTQueueIO :: IO (TQueue B.ByteString)
    queuedBytes <- newTVarIO (0 :: Int)
    finished <- newTVarIO False
    writerDone <- newEmptyTMVarIO :: IO (TMVar (Either SomeException ()))
    let report e = atomically $ do
          void (tryPutTMVar failure e)
          void (tryPutTMVar permitted (Left e))
        responses reader bytes interim = do
          when (interim > 8) (throwIO (userError "too many interim source replies"))
          step <- either (throwIO . userError . show) pure (feedResponse reader bytes)
          case step of
            NeedMore next -> do
              chunk <- N.recv socketHandle 4096
              when (B.null chunk) (throwIO (userError "source server closed response stream"))
              responses next chunk interim
            Response reply rest -> case reply of
              SourceRejected code -> throwIO (userError ("source rejected HTTP " ++ show code))
              ContinueStreaming -> do
                atomically (void (tryPutTMVar permitted (Right ())))
                responses newResponseReader rest (interim+1)
              SourceAccepted _ -> do
                atomically $ do
                  void (tryPutTMVar accepted ())
                  void (tryPutTMVar permitted (Right ()))
                -- Any EOF during publishing is a broken connection.
                let monitor = do
                      chunk <- N.recv socketHandle 4096
                      when (B.null chunk) (throwIO (userError "source server disconnected"))
                      monitor
                monitor
        writeLoop = do
          next <- atomically $
            (readTMVar failure >>= throwSTM) `orElse`
            (do bytes <- readTQueue queue
                modifyTVar' queuedBytes (subtract (B.length bytes))
                pure (Just bytes)) `orElse`
            (readTVar finished >>= check >> pure Nothing)
          case next of
            Nothing -> pure ()
            Just bytes -> do
              bounded "source write timeout" (N.sendAll socketHandle bytes)
              finalAccepted <- atomically (not <$> isEmptyTMVar accepted)
              reportWrite (B.length bytes) finalAccepted
              writeLoop
        sink bytes = do
          peakSample <- atomically $ do
            bad <- tryReadTMVar failure
            maybe (pure ()) throwSTM bad
            done <- readTVar finished
            when done (throwSTM (userError "source sink already closed"))
            n <- readTVar queuedBytes
            -- Two seconds at128kbps, plus one active write.
            when (B.length bytes > 32000-n) (throwSTM (userError "encoded backlog exceeded two seconds"))
            writeTQueue queue (B.copy bytes)
            writeTVar queuedBytes (n+B.length bytes)
            pure (n+B.length bytes)
          reportQueue peakSample
    readerDone <- newEmptyMVar
    readerThread <- forkIO ((responses newResponseReader B.empty 0 `catch` report)
      `finally` putMVar readerDone ())
    writerThread <- forkIO $ do
      result <- try writeLoop
      either report (const (pure ())) result
      atomically (putTMVar writerDone result)
    let cleanup = do
          -- Shutdown alone did not wake a pending Windows receive in the
          -- withheld-auth control. Close the socket before throwTo/join so
          -- cancellation cannot depend on the peer sending or closing.
          -- Socket.close is idempotent; the outer bracket remains the owner.
          shutdown socketHandle ShutdownBoth `catch` (\(_ :: IOException) -> pure ())
          -- A concurrent recv/send entry can race handle reuse; this is worker-local.
          close socketHandle
          killThread readerThread
          killThread writerThread
          takeMVar readerDone
          void (atomically (readTMVar writerDone))
    restore (do
      bounded "source authentication timeout" (atomically (readTMVar permitted)) >>= either throwIO pure
      -- A peer failure must cancel capture even while the source is silent and
      -- never calls the output sink. The action is owned and joined as well.
      bracket
        (do outcome <- newEmptyTMVarIO
            actionThread <- forkFinally (action sink) (atomically . putTMVar outcome)
            pure (actionThread,outcome))
        (\(actionThread,outcome) -> do
            killThread actionThread
            void (atomically (readTMVar outcome)))
        (\(_,outcome) -> do
            result <- atomically $
              (readTMVar failure >>= throwSTM) `orElse`
              (readTMVar outcome >>= either throwSTM pure)
            atomically (writeTVar finished True)
            bounded "source drain timeout" (atomically (readTMVar writerDone)) >>= either throwIO pure
            bounded "source final acceptance timeout" $ atomically $
              (readTMVar failure >>= throwSTM) `orElse` readTMVar accepted
            pure result)
      ) `finally` cleanup
  where
    open = do
      addr:_ <- bounded "source address lookup timeout" $
        getAddrInfo (Just defaultHints{addrSocketType=Stream,addrFamily=AF_INET})
          (Just (T.unpack (destinationHost destinationConfig)))
          (Just (show (destinationPort destinationConfig)))
      bracketOnError (socket (addrFamily addr) Stream defaultProtocol) close $ \s -> do
        bounded "source connect timeout" (connect s (addrAddress addr))
        pure s
