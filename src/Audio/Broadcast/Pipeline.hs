{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
module Audio.Broadcast.Pipeline (runPipeline) where
import Audio.Broadcast.Native
import Audio.Broadcast.Protocol
import Audio.Broadcast.Meter
import Audio.Broadcast.ClockedPcm
import GHC.Clock (getMonotonicTimeNSec)
import Audio.Broadcast.Config (ServerFamily(Icecast), destination)
import Audio.Broadcast.Transport (withIcecastSinkTelemetry)
import Data.Bits ((.&.))
import Data.Maybe (isJust)
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString as B
import qualified Data.Text as T

runPipeline :: Bool -> Source -> TVar Mix -> Profile -> T.Text
            -> TVar Snapshot -> TVar Bool -> IO ()
runPipeline preview source mixRef profile password status stopping = do
  unless (elem (sourceKind source) ["System","Device"] && not (T.null (sourceId source))) $
    throwIO (userError "Select an available device or system endpoint")
  initialMix <- readTVarIO mixRef
  unless (validMix initialMix) (throwIO (userError "Invalid microphone selection or gain"))
  let observed n accepted = atomically $ do
        isStopping <- readTVar stopping
        modifyTVar' status $ \s ->
          s {bytesSent=bytesSent s+fromIntegral n
            ,phaseName=if isStopping then phaseName s else if accepted then "Live" else "Connecting"}
      observedQueue n = atomically $ modifyTVar' status $ \s ->
        s{snapshotHealth=(snapshotHealth s){mp3PeakBytes=max n (mp3PeakBytes (snapshotHealth s))}}
      encode sink = capturePump source mixRef status stopping $ \rate channels next ->
        withEncoder rate channels 128 $ \encoder _ ->
          let loop = next >>= maybe (pure ()) (\bytes -> pushPcm encoder bytes sink >> loop)
          in loop
  if preview then capturePump source mixRef status stopping $ \_ _ next ->
      let loop=next >>= maybe (pure ()) (const loop) in loop
    else do
      unless (profileProtocol profile=="Icecast") (throwIO (userError "SHOUTcast is not yet available"))
      dest <- either (throwIO . userError . show) pure $
        destination Icecast (profileHost profile) (profilePort profile)
          (profileTls profile) (profileMount profile) (profileUser profile) password
      atomically (modifyTVar' status (\s -> s {phaseName="Connecting"}))
      withIcecastSinkTelemetry dest observed observedQueue encode

-- One OS thread owns both WASAPI handles. A separate encoder consumes a
-- one-second bounded PCM queue; neither network nor encoding blocks capture.
-- Active source samples set the pace; a partial block is never padded to follow
-- QPC. Only an idle system-loopback source receives clocked silence after60ms.
-- Device/mic loss and buffering remain bounded. Independent mic-clock drift is
-- still unqualified and is outside the accepted single-source milestone.
capturePump :: Source -> TVar Mix -> TVar Snapshot -> TVar Bool
            -> (Int -> Int -> IO (Maybe B.ByteString) -> IO a) -> IO a
capturePump source mixRef status stopping consume = mask $ \restore -> do
  captureStop <- newTVarIO False
  ready <- newEmptyMVar
  result <- newEmptyTMVarIO :: IO (TMVar (Either SomeException ()))
  queue <- newTQueueIO
  queued <- newTVarIO (0 :: Int)
  _ <- forkOS $ do
    outcome <- try $ withCapture (T.unpack (sourceId source)) (sourceKind source=="System") $ \capture -> do
      initial <- readTVarIO mixRef
      let withMic action = if micEnabled initial
            then withCapture (T.unpack (micEndpoint initial)) False (action . Just)
            else action Nothing
      withMic $ \mic -> do
        let rate=captureRate capture; channels=captureChannels capture
            micCh=maybe 1 captureChannels mic
        when (maybe False ((/=rate) . captureRate) mic) $
          throwIO (userError "Microphone and source sample rates must match")
        atomically $ modifyTVar' status $ \s ->
          s{snapshotHealth=(snapshotHealth s){sourceRateHz=rate,sourceChannels=channels}}
        putMVar ready (Right (rate,channels))
        first <- toInteger <$> getMonotonicTimeNSec
        let appendPacket cap bytes = readCapture cap >>= \packet -> case packet of
              Nothing -> pure (bytes,Nothing)
              Just block -> do
                when (nonfiniteSamples block>0) (throwIO (userError "Non-finite capture sample"))
                let updated=bytes <> packetPcm block
                when (B.length updated > captureRate cap*captureChannels cap*2) $
                  throwIO (userError "Capture/microphone alignment exceeded one second")
                pure (updated,if B.null (packetPcm block) then Nothing else Just block)
            loop sourceBuf micBuf clock micSeen = do
              stop <- atomically ((||) <$> readTVar stopping <*> readTVar captureStop)
              unless stop $ do
                (sb,sourcePacket) <- appendPacket capture sourceBuf
                (mb,micPacket) <- maybe (pure (B.empty,Nothing)) (\c -> appendPacket c micBuf) mic
                -- The source's pending bytes and queued PCM share one budget;
                -- the encoder may additionally own the one block it is processing.
                atomically $ do
                  n <- readTVar queued
                  when (B.length sb > rate*channels*2-n) $
                    throwSTM (userError "PCM backlog exceeded one second")
                  modifyTVar' status $ \s ->
                    s{snapshotHealth=(snapshotHealth s){pcmPeakBytes=max (B.length sb+n) (pcmPeakBytes (snapshotHealth s))}}
                now <- toInteger <$> getMonotonicTimeNSec
                let clock'=if isJust sourcePacket then sourcePacketAt now clock else clock
                    lastSource=sourceLastPacketNs clock'
                    lastMic=if isJust micPacket then now else micSeen
                    frames=div rate 50
                    plan=sourcePlan (sourceKind source=="System") frames (div (B.length sb) (channels*2)) now clock'
                forM_ sourcePacket $ \packet -> atomically $ modifyTVar' status $ \s ->
                  let h=snapshotHealth s
                      discontinuity=packetFlags packet .&. 1 /= 0
                      one flag=if flag then 1 else 0
                  in s{snapshotHealth=h
                    {sourceFramesCaptured=sourceFramesCaptured h+fromIntegral (packetFrames packet)
                    ,sourceSilentCapturedFrames=sourceSilentCapturedFrames h+if packetFlags packet .&. 2 /= 0 then fromIntegral (packetFrames packet) else 0
                    ,sourcePacketCount=sourcePacketCount h+1
                    ,sourceDiscontinuities=sourceDiscontinuities h+one (discontinuity && sourcePacketCount h>0)
                    ,sourceStartupDiscontinuities=sourceStartupDiscontinuities h+one (discontinuity && sourcePacketCount h==0)
                    ,sourceTimestampErrors=sourceTimestampErrors h+one (packetFlags packet .&. 4 /= 0)}}
                when (sourceKind source=="Device" && now-lastSource>1000000000) $
                  throwIO (userError "Selected input stopped producing audio packets")
                when (maybe False (const True) mic && now-lastMic>1000000000) $
                  throwIO (userError "Selected microphone stopped producing audio packets")
                if plan==WaitForPacket then do
                  -- Drain queued small WASAPI packets before sleeping; a fixed
                  -- delay per packet cannot keep up with sub5ms device periods.
                  when (not (isJust sourcePacket) && not (isJust micPacket)) (threadDelay 5000)
                  loop sb mb clock' lastMic
                else do
                  cfg <- readTVarIO mixRef
                  when (micEnabled cfg /= micEnabled initial || micEndpoint cfg /= micEndpoint initial) $
                    throwIO (userError "Stop before changing microphone endpoint")
                  (raw,remaining,missingSource) <- either (throwIO . userError) pure (takeBlock frames channels sb)
                  when (missingSource>0 && plan/=IdleSilenceBlock) $
                    throwIO (userError "Active source was unexpectedly padded")
                  (rawMic,micRemaining,_) <- if micEnabled cfg
                    then either (throwIO . userError) pure (takeBlock frames micCh mb)
                    else pure (B.empty,B.empty,0)
                  mixed <- either (throwIO . userError) pure (mixPcm channels micCh cfg raw rawMic)
                  let input=measure channels raw; output=measure channels mixed
                  atomically $ do
                    size <- readTVar queued
                    when (B.length mixed > rate*channels*2-size) $
                      throwSTM (userError "PCM backlog exceeded one second")
                    writeTQueue queue mixed
                    writeTVar queued (size+B.length mixed)
                    modifyTVar' status $ \s ->
                      let averagedInput=smoothRms (fromIntegral frames/fromIntegral rate) input (inputMeter s)
                          averagedOutput=smoothRms (fromIntegral frames/fromIntegral rate) output (mixMeter s)
                      in s {snapshotHealth=(snapshotHealth s){sourceIdleFrames=sourceIdleFrames (snapshotHealth s)+fromIntegral missingSource,pcmFramesQueued=pcmFramesQueued (snapshotHealth s)+fromIntegral frames,pcmPeakBytes=max (size+B.length mixed) (pcmPeakBytes (snapshotHealth s))}
                        ,inputMeter=averagedInput {clipped=clipped input || clipped (inputMeter s),peakL=max (peakL input) (peakL (inputMeter s)),peakR=max (peakR input) (peakR (inputMeter s))}
                        ,mixMeter=averagedOutput {clipped=clipped output || clipped (mixMeter s),peakL=max (peakL output) (peakL (mixMeter s)),peakR=max (peakR output) (peakR (mixMeter s))}}
                  loop remaining micRemaining (sourceBlockEmitted now clock') lastMic
        -- Idle system output can begin with digital silence; active input starts
        -- once a complete captured20ms block exists.
        loop B.empty B.empty (newSourceClock first) first
    void (tryPutMVar ready (case outcome of Left ex -> Left ex; Right _ -> Left (toException (userError "Capture closed before ready"))))
    atomically (putTMVar result outcome)
  let next = atomically $
        (readTVar stopping >>= check >> pure Nothing)
        `orElse` (readTMVar result >>= either throwSTM (const (pure Nothing)))
        `orElse` (do b <- readTQueue queue
                     modifyTVar' queued (subtract (B.length b))
                     pure (Just b))
      cleanup = do
        atomically (writeTVar captureStop True)
        void (atomically (readTMVar result))
  restore (do
    (rate,channels) <- takeMVar ready >>= either throwIO pure
    consume rate channels next) `finally` cleanup
