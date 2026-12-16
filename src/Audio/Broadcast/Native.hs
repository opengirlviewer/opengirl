{-# LANGUAGE ForeignFunctionInterface #-}
-- Windows-only worker boundary. Handles stay on their creating OS thread.
module Audio.Broadcast.Native
  ( enumerateEndpoints, Capture, captureRate, captureChannels, CapturePacket(..)
  , withCapture, readCapture, Encoder, EncoderInfo(..), withEncoder
  , pushPcm, drainEncoder, finishEncoder, renderFixture, windowsBuild
  ) where
import Control.Concurrent (runInBoundThread)
import Control.Exception (bracket, throwIO, onException, finally)
import Control.Monad (when, void)
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Int (Int16)
import Data.Word (Word32)
import Foreign hiding (void)
import Foreign.C
import Numeric (showHex)

foreign import ccall safe "bg_dj_endpoints"
  cEndpoints :: Ptr CChar -> CUInt -> IO CInt
foreign import ccall safe "bg_dj_capture_open"
  cCaptureOpen :: CString -> CInt -> Ptr (Ptr ()) -> Ptr CUInt -> Ptr CUInt -> IO CInt
foreign import ccall safe "bg_dj_capture_read"
  cCaptureRead :: Ptr () -> Ptr Int16 -> CUInt -> Ptr CUInt -> Ptr CUInt
               -> Ptr CUInt -> Ptr CUInt -> IO CInt
foreign import ccall safe "bg_dj_capture_close"
  cCaptureClose :: Ptr () -> IO CInt
foreign import ccall safe "bg_dj_encoder_open"
  cEncoderOpen :: CUInt -> CUInt -> CUInt -> Ptr (Ptr ()) -> Ptr CUInt -> Ptr CUInt -> IO CInt
foreign import ccall safe "bg_dj_encoder_push"
  cEncoderPush :: Ptr () -> Ptr CUChar -> CUInt -> IO CInt
foreign import ccall safe "bg_dj_encoder_pull"
  cEncoderPull :: Ptr () -> Ptr CUChar -> CUInt -> Ptr CUInt -> IO CInt
foreign import ccall safe "bg_dj_encoder_end"
  cEncoderEnd :: Ptr () -> IO CInt
foreign import ccall safe "bg_dj_encoder_close"
  cEncoderClose :: Ptr () -> IO CInt

check :: String -> CInt -> IO ()
check stage rc = when (rc < 0) $
  throwIO (userError (stage ++ ": HRESULT 0x" ++ showHex (fromIntegral rc :: Word32) ""))
enumerateEndpoints :: IO String
enumerateEndpoints = runInBoundThread $ allocaBytes 65536 $ \p -> do
  cEndpoints p 65536 >>= check "enumerate endpoints"
  raw <- B.packCString p
  pure (T.unpack (TE.decodeUtf8 raw))

data Capture = Capture !(Ptr ()) !Int !Int !(Ptr Int16)
captureRate :: Capture -> Int
captureRate (Capture _ r _ _) = r
captureChannels :: Capture -> Int
captureChannels (Capture _ _ c _) = c
data CapturePacket = CapturePacket
  { packetPcm :: !B.ByteString, packetFrames :: !Int, packetFlags :: !Word32
  , clippedSamples :: !Int, nonfiniteSamples :: !Int
  } deriving Show
withCapture :: String -> Bool -> (Capture -> IO a) -> IO a
withCapture endpoint loopback action = runInBoundThread $
  bracket acquire release action
  where
    acquire = B.useAsCString (TE.encodeUtf8 (T.pack endpoint)) $ \name ->
      alloca $ \handle -> alloca $ \rate -> alloca $ \ch -> do
        cCaptureOpen name (if loopback then 1 else 0) handle rate ch >>= check "open selected capture"
        p <- peek handle
        r <- fromIntegral <$> peek rate
        channels <- fromIntegral <$> peek ch
        let finish = void (cCaptureClose p)
        (do
          when (notElem r [32000,44100,48000] || notElem channels [1,2]) $
            throwIO (userError "Capture requires mono or stereo at 32, 44.1 or 48 kHz")
          -- One bounded scratch buffer per handle, not a one-second allocation
          -- for every small captured packet. ByteString copies only live data.
          pcm <- mallocBytes (r*channels*2)
          pure (Capture p r channels pcm)) `onException` finish
    release (Capture p _ _ pcm) = (cCaptureClose p >>= check "close capture") `finally` free pcm
readCapture :: Capture -> IO (Maybe CapturePacket)
readCapture (Capture p rate channels pcm) =
  alloca $ \frames -> alloca $ \flags -> alloca $ \clipped -> alloca $ \nonfinite -> do
    rc <- cCaptureRead p pcm (fromIntegral rate) frames flags clipped nonfinite
    check "read capture" rc
    if rc == 1 then pure Nothing else do
      n <- fromIntegral <$> peek frames
      when (n<0 || n>rate) (throwIO (userError "Capture returned an out-of-range frame count"))
      bytes <- B.packCStringLen (castPtr pcm, n * channels * 2)
      Just <$> (CapturePacket bytes n <$> (fromIntegral <$> peek flags)
        <*> (fromIntegral <$> peek clipped) <*> (fromIntegral <$> peek nonfinite))

data Encoder = Encoder !(Ptr ())
data EncoderInfo = EncoderInfo { outputFlags :: !Word32, advertisedOutputBytes :: !Int }
  deriving Show
withEncoder :: Int -> Int -> Int -> (Encoder -> EncoderInfo -> IO a) -> IO a
withEncoder rate channels kbps action = runInBoundThread $
  bracket acquire release (uncurry action)
  where
    acquire = alloca $ \handle -> alloca $ \flags -> alloca $ \size -> do
      cEncoderOpen (fromIntegral rate) (fromIntegral channels) (fromIntegral kbps)
        handle flags size >>= check "open MP3 encoder"
      encoder <- Encoder <$> peek handle
      info <- EncoderInfo <$> (fromIntegral <$> peek flags) <*> (fromIntegral <$> peek size)
      pure (encoder, info)
    release (Encoder p, _) = cEncoderClose p >>= check "close encoder"

-- Caller consumes each output immediately with its bounded downstream sink.
drainEncoder :: Encoder -> (B.ByteString -> IO ()) -> IO Int
drainEncoder (Encoder p) sink = allocaBytes 1048576 $ \buffer -> alloca $ \written ->
  let loop remaining total
        | remaining == 0 = throwIO (userError "encoder output made no bounded progress")
        | otherwise = do
            rc <- cEncoderPull p buffer 1048576 written
            check "pull MP3" rc
            if rc == 1 then pure total else do
              n <- fromIntegral <$> peek written
              when (n > 0) (B.packCStringLen (castPtr buffer,n) >>= sink)
              loop (remaining-1) (total+n)
  in loop (4096 :: Int) 0
pushPcm :: Encoder -> B.ByteString -> (B.ByteString -> IO ()) -> IO Int
pushPcm encoder@(Encoder p) bytes sink = B.useAsCStringLen bytes $ \(buffer,n) -> do
  let push = cEncoderPush p (castPtr buffer) (fromIntegral n)
  rc <- push
  check "push PCM" rc
  if rc /= 1 then drainEncoder encoder sink else do
    emitted <- drainEncoder encoder sink
    when (emitted == 0) (throwIO (userError "encoder refused input without producing output"))
    again <- push
    check "retry PCM" again
    when (again == 1) (throwIO (userError "encoder still refuses same input after drain"))
    (emitted +) <$> drainEncoder encoder sink
finishEncoder :: Encoder -> (B.ByteString -> IO ()) -> IO Int
finishEncoder encoder@(Encoder p) sink = do
  cEncoderEnd p >>= check "finish MP3"
  drainEncoder encoder sink

foreign import ccall safe "bg_dj_render_fixture"
  cRenderFixture :: CString -> CUInt -> Ptr CUInt -> IO CInt
renderFixture :: String -> Int -> IO Int
renderFixture endpoint seconds = runInBoundThread $
  B.useAsCString (TE.encodeUtf8 (T.pack endpoint)) $ \name -> alloca $ \frames -> do
    cRenderFixture name (fromIntegral seconds) frames >>= check "render owned fixture"
    fromIntegral <$> peek frames

foreign import ccall safe "bg_dj_windows_build"
  cWindowsBuild :: IO CUInt
windowsBuild :: IO Int
windowsBuild = fromIntegral <$> cWindowsBuild
