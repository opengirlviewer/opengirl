{-# LANGUAGE ScopedTypeVariables #-}
-- Component worker: explicit test files, not a broadcast PASS.
module Main (main) where
import qualified OpenGirl.Env
import Audio.Broadcast.Server (serve)
import Audio.Broadcast.Native
import Audio.Broadcast.Config (ServerFamily(..), destination)
import Audio.Broadcast.Transport (withIcecastSink)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.))
import Data.IORef
import Data.Int (Int16)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
import Text.Read (readMaybe)

main :: IO ()
main = run `catch` \(e :: SomeException) -> do
  hPutStrLn stderr ("DJ_WORKER_FAIL " ++ displayException e)
  exitFailure
run :: IO ()
-- [NAME-SCRUB] adoptLegacyEnv: pre-rename setting names still read (OpenGirl.Env).
run = OpenGirl.Env.adoptLegacyEnv >> getArgs >>= \args -> case args of
  ["--serve"] -> serve
  ["--endpoints"] -> enumerateEndpoints >>= putStrLn
  ["--encode-fixture",path,seconds] -> parseDuration seconds >>= encodeFixture path
  ["--render-soak-fixture",endpoint,seconds] -> do
    duration <- case readMaybe seconds of
      Just n | n>=1 && n<=3900 -> pure n
      _ -> throwIO (userError "owned soak duration must be1..3900seconds")
    frames <- renderFixture endpoint duration
    putStrLn ("OWNED_SOAK_RENDER_COMPLETE peak=0.01 frequencies=997,1999 frames=" ++ show frames)
  ["--render-fixture",endpoint,seconds] -> do
    duration <- parseDuration seconds
    frames <- renderFixture endpoint duration
    putStrLn ("OWNED_RENDER_COMPLETE peak=0.01 frequencies=997,1999 frames=" ++ show frames)
  ["--publish-loopback",endpoint,portText,mount,seconds] -> do
    duration <- parseDuration seconds
    port <- maybe (throwIO (userError "invalid source port")) pure (readMaybe portText)
    terminal <- hIsTerminalDevice stdin
    when terminal (throwIO (userError "test source password must arrive through a private input pipe"))
    password <- TIO.hGetLine stdin
    dest <- either (throwIO . userError . show) pure
      (destination Icecast (T.pack "127.0.0.1") port False (T.pack mount) (T.pack "source") password)
    withIcecastSink dest (captureTo True endpoint duration)
    putStrLn "ICECAST_SOURCE_COMPONENT accepted=true receiverDecoded=false"
  ["--capture-loopback",endpoint,path,seconds] -> parseDuration seconds >>= captureFile True endpoint path
  ["--capture-device",endpoint,path,seconds] -> parseDuration seconds >>= captureFile False endpoint path
  _ -> throwIO (userError "usage: --endpoints | --encode-fixture OUT SECONDS | --render-fixture ENDPOINT SECONDS | --render-soak-fixture ENDPOINT SECONDS | --capture-loopback ENDPOINT OUT SECONDS | --capture-device ENDPOINT OUT SECONDS | --publish-loopback ENDPOINT PORT MOUNT SECONDS")
parseDuration :: String -> IO Int
parseDuration s = case readMaybe s of
  Just n | n >= 1 && n <= 120 -> pure n
  _ -> throwIO (userError "duration must be 1..120 seconds")
encodeFixture :: FilePath -> Int -> IO ()
encodeFixture path seconds = withBinaryFile path WriteMode $ \out ->
  withEncoder 48000 2 128 $ \encoder info -> do
    hPutStrLn stderr ("ENCODER " ++ show info)
    sizes <- forM [0..seconds*100-1] $ \block ->
      pushPcm encoder (fixture block) (B.hPut out)
    tailBytes <- finishEncoder encoder (B.hPut out)
    hFlush out
    let count = sum sizes + tailBytes
    when (count == 0) (throwIO (userError "encoder produced no bytes"))
    putStrLn ("ENCODER_COMPONENT_PASS source=synthetic capture=false rate=48000 channels=2 kbps=128 seconds="
      ++ show seconds ++ " bytes=" ++ show count)
  where
    fixture block = BL.toStrict $ BB.toLazyByteString $
      foldMap (frame block) [0..479]
    frame block i =
      let t = fromIntegral (block*480+i)/48000 :: Double
          sample hz amp = round (amp * sin (2*pi*hz*t)) :: Int16
      in BB.int16LE (sample 997 5000) <> BB.int16LE (sample 1999 3500)

-- Capture never waits on encoding or disk. One-second byte budget, fail on
-- overflow. Normal completion drains queued PCM; cancellation discards it.
captureFile :: Bool -> String -> FilePath -> Int -> IO ()
captureFile loopback endpoint path seconds = withBinaryFile path WriteMode $ \out ->
  captureTo loopback endpoint seconds (B.hPut out)

captureTo :: Bool -> String -> Int -> (B.ByteString -> IO ()) -> IO ()
captureTo loopback endpoint seconds sink = mask $ \restore -> do
  queue <- newTQueueIO :: IO (TQueue B.ByteString)
  queued <- newTVarIO (0 :: Int)
  peak <- newTVarIO (0 :: Int)
  stopping <- newTVarIO False
  result <- newEmptyTMVarIO :: IO (TMVar (Either SomeException (Int,Int,Int,Int)))
  ready <- newEmptyMVar :: IO (MVar (Either SomeException (Int,Int)))
  readySent <- newIORef False
  tid <- forkOS $ do
    r <- try $ withCapture endpoint loopback $ \capture -> do
      let rate=captureRate capture; channels=captureChannels capture; budget=rate*channels*2
      writeIORef readySent True
      putMVar ready (Right (rate,channels))
      start <- getMonotonicTimeNSec
      let untilTime=start + fromIntegral seconds*1000000000
          captureLoop total packets discontinuities silent = do
            now <- getMonotonicTimeNSec
            stop <- readTVarIO stopping
            if now >= untilTime || stop then pure (total,packets,discontinuities,silent) else do
              p <- readCapture capture
              case p of
                Nothing -> threadDelay 5000 >> captureLoop total packets discontinuities silent
                Just packet -> do
                  when (packets == 0 || packetFlags packet .&. 5 /= 0) $
                    hPutStrLn stderr ("CAPTURE_PACKET index=" ++ show packets
                      ++ " priorFrames=" ++ show total ++ " flags=" ++ show (packetFlags packet))
                  when (nonfiniteSamples packet > 0) (throwIO (userError "nonfinite capture samples"))
                  accepted <- atomically $ do
                    n <- readTVar queued
                    let size=B.length (packetPcm packet)
                    if size > budget-n then pure False else do
                      writeTQueue queue (packetPcm packet)
                      writeTVar queued (n+size)
                      modifyTVar' peak (max (n+size))
                      pure True
                  unless accepted (throwIO (userError "PCM queue overflow"))
                  captureLoop (total+packetFrames packet) (packets+1)
                    (discontinuities + if packetFlags packet .&. 1 /= 0 then 1 else 0)
                    (silent + if packetFlags packet .&. 2 /= 0 then packetFrames packet else 0)
      captureLoop 0 0 0 0
    wasReady <- readIORef readySent
    unless wasReady $ putMVar ready (case r of Left e -> Left e; Right _ -> Left (toException (userError "capture ended before ready")))
    atomically (putTMVar result r)
  let cleanup = do
        atomically (writeTVar stopping True)
        -- Nonblocking FFI reads; close on the owning OS thread before returning.
        -- Qualification driver retains a process timeout for broken audio drivers.
        void (atomically (readTMVar result))
      consume encoder count = do
        next <- atomically $
          (do bytes <- readTQueue queue
              modifyTVar' queued (subtract (B.length bytes))
              pure (Just bytes))
          `orElse` (readTMVar result >>= either throwSTM (const (pure Nothing)))
        case next of
          Just bytes -> pushPcm encoder bytes sink >>= \n -> consume encoder (count+n)
          Nothing -> (count+) <$> finishEncoder encoder sink
  restore (do
    dimensions <- takeMVar ready >>= either throwIO pure
    let (rate,channels)=dimensions
    bytes <- withEncoder rate channels 128 $ \encoder info -> do
      hPutStrLn stderr ("ENCODER " ++ show info)
      consume encoder 0
    (frames,packets,discontinuities,silent) <- atomically (readTMVar result) >>= either throwIO pure
    high <- readTVarIO peak
    when (frames==0||bytes==0) (throwIO (userError "empty capture or encoding"))
    putStrLn ("CAPTURE_ENCODE_COMPONENT source=" ++ (if loopback then "selected-loopback" else "selected-device")
      ++ " rate=" ++ show rate ++ " channels=" ++ show channels
      ++ " frames=" ++ show frames ++ " packets=" ++ show packets
      ++ " discontinuities=" ++ show discontinuities ++ " silentFrames=" ++ show silent
      ++ " pcmHighWaterBytes=" ++ show high ++ " mp3Bytes=" ++ show bytes
      ++ " receiverQualification=separate")
    ) `finally` cleanup
  tid `seq` pure ()
