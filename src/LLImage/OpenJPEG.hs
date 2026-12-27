-- | FFI bindings to openjp2.dll for JPEG2000 decoding.
-- Decodes J2C codestream data to RGBA pixel buffers.
module LLImage.OpenJPEG
  ( decodeJ2K
  , decodeJ2KDiscard
  , stopJ2KDecoding
  ) where

import Data.Word (Word8, Word32, Word64)
import Data.Int (Int32, Int64)
import Data.IORef
import Foreign
import Foreign.C.Types
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import LLCommon.OffHeapGauge (trackOffHeapSite, OffHeapSite(..))  -- task #20: off-heap live-byte gauge
import LLImage.J2CHeaderGuard (sizRefusal, guardPsot)

-- ============================================================
-- Opaque pointer types
-- ============================================================

data OPJCodec
data OPJStream
data OPJImage

-- ============================================================
-- opj_image_comp_t layout (from openjpeg.h)
-- ============================================================
-- dx(4) dy(4) w(4) h(4) x0(4) y0(4) prec(4) bpp(4) sgnd(4)
-- resno_decoded(4) factor(4) data(8) alpha(2) + padding(6)
-- Total per component: 56 bytes on 64-bit

compW :: Ptr () -> IO Word32
compW p = peekByteOff p 8

compH :: Ptr () -> IO Word32
compH p = peekByteOff p 12

compPrec :: Ptr () -> IO Word32
compPrec p = peekByteOff p 24  -- dx,dy,w,h,x0,y0 = 6*4=24; prec is the 7th u32

compData :: Ptr () -> IO (Ptr Int32)
compData p = peekByteOff p 48  -- 11 * U32 (44) + 4 padding for 8-byte alignment = 48

compSize :: Int
compSize = 64  -- sizeof(opj_image_comp_t) on 64-bit: 11*4 + 4pad + ptr(8) + U16(2) + 6pad = 64

-- ============================================================
-- opj_image_t layout (from openjpeg.h)
-- ============================================================
-- x0(4) y0(4) x1(4) y1(4) numcomps(4) color_space(4) comps(8)
-- icc_profile_buf(8) icc_profile_len(4)

imageNumComps :: Ptr OPJImage -> IO Word32
imageNumComps p = peekByteOff p 16

imageComps :: Ptr OPJImage -> IO (Ptr ())
imageComps p = peekByteOff p 24  -- 6 * 4 = 24 on 64-bit (after numcomps + padding)

-- | The 16 MP test extractRGBA makes after decode, taken from the header before opj_decode allocates.
-- A codestream of under 1 KB can declare an image of millions of rows, and opj_decode then allocates or
-- touches gigabytes first. Uses a LOWER bound on component 0's decoded size at reduce level r:
-- ceil(ceil(x1/dx)/2^r) - ceil(ceil(x0/dx)/2^r) >= floor(floor((x1-x0)/dx)/2^r) per axis, so it refuses
-- only images extractRGBA refuses anyway. Same rule as the engine's decoder.
headerOverPixelCap :: Ptr OPJImage -> Int -> IO Bool
headerOverPixelCap img reduce = do
  numComps <- imageNumComps img
  compsArr <- imageComps img
  if numComps == 0 || compsArr == nullPtr || reduce < 0 || reduce >= 32
    then pure False
    else do
      x0 <- peekByteOff img 0  :: IO Word32
      y0 <- peekByteOff img 4  :: IO Word32
      x1 <- peekByteOff img 8  :: IO Word32
      y1 <- peekByteOff img 12 :: IO Word32
      dx <- peekByteOff compsArr 0 :: IO Word32
      dy <- peekByteOff compsArr 4 :: IO Word32
      if dx == 0 || dy == 0 || x1 <= x0 || y1 <= y0
        then pure False
        else do
          let w = (toInteger (x1 - x0) `div` toInteger dx) `div` (2 ^ reduce)
              h = (toInteger (y1 - y0) `div` toInteger dy) `div` (2 ^ reduce)
          pure (w * h > 16 * 1024 * 1024)

-- ============================================================
-- Stream callback types
-- ============================================================

type ReadFn = Ptr () -> CSize -> Ptr () -> IO CSize
type SkipFn = Int64 -> Ptr () -> IO Int64
type SeekFn = Int64 -> Ptr () -> IO CInt
type FreeFn = Ptr () -> IO ()

foreign import ccall "wrapper" mkReadFn :: ReadFn -> IO (FunPtr ReadFn)
foreign import ccall "wrapper" mkSkipFn :: SkipFn -> IO (FunPtr SkipFn)
foreign import ccall "wrapper" mkSeekFn :: SeekFn -> IO (FunPtr SeekFn)
foreign import ccall "wrapper" mkFreeFn :: FreeFn -> IO (FunPtr FreeFn)

-- ============================================================
-- OpenJPEG FFI imports (stdcall on Windows)
-- ============================================================

foreign import ccall "opj_create_decompress"
  opj_create_decompress :: CInt -> IO (Ptr OPJCodec)

foreign import ccall "opj_destroy_codec"
  opj_destroy_codec :: Ptr OPJCodec -> IO ()

foreign import ccall "opj_set_default_decoder_parameters"
  opj_set_default_decoder_parameters :: Ptr () -> IO ()

foreign import ccall "opj_setup_decoder"
  opj_setup_decoder :: Ptr OPJCodec -> Ptr () -> IO CInt

foreign import ccall "opj_stream_create"
  opj_stream_create :: CSize -> CInt -> IO (Ptr OPJStream)

foreign import ccall "opj_stream_destroy"
  opj_stream_destroy :: Ptr OPJStream -> IO ()

foreign import ccall "opj_stream_set_read_function"
  opj_stream_set_read_function :: Ptr OPJStream -> FunPtr ReadFn -> IO ()

foreign import ccall "opj_stream_set_skip_function"
  opj_stream_set_skip_function :: Ptr OPJStream -> FunPtr SkipFn -> IO ()

foreign import ccall "opj_stream_set_seek_function"
  opj_stream_set_seek_function :: Ptr OPJStream -> FunPtr SeekFn -> IO ()

foreign import ccall "opj_stream_set_user_data"
  opj_stream_set_user_data :: Ptr OPJStream -> Ptr () -> FunPtr FreeFn -> IO ()

foreign import ccall "opj_stream_set_user_data_length"
  opj_stream_set_user_data_length :: Ptr OPJStream -> Word64 -> IO ()

foreign import ccall "opj_decoder_set_strict_mode"
  opj_decoder_set_strict_mode :: Ptr OPJCodec -> CInt -> IO CInt

foreign import ccall "opj_read_header"
  opj_read_header :: Ptr OPJStream -> Ptr OPJCodec -> Ptr (Ptr OPJImage) -> IO CInt

foreign import ccall "opj_decode"
  opj_decode :: Ptr OPJCodec -> Ptr OPJStream -> Ptr OPJImage -> IO CInt

foreign import ccall "opj_end_decompress"
  opj_end_decompress :: Ptr OPJCodec -> Ptr OPJStream -> IO CInt

foreign import ccall "opj_image_destroy"
  opj_image_destroy :: Ptr OPJImage -> IO ()

-- ============================================================
-- Constants
-- ============================================================

-- | OPJ_CODEC_J2K = 0
pattern OPJ_CODEC_J2K :: CInt
pattern OPJ_CODEC_J2K = 0

-- | Size of opj_dparameters_t (large due to two 4096-char path arrays)
-- cp_reduce(4) + cp_layer(4) + infile(4096) + outfile(4096) +
-- decod_format(4) + cod_format(4) + DA_x0..DA_y1(16) + m_verbose(4) +
-- tile_index(4) + nb_tile_to_decode(4) + jpwl_correct(4) + jpwl_exp_comps(4) +
-- jpwl_max_tiles(4) + flags(4)
dparamsSize :: Int
dparamsSize = 8320  -- over-allocate. The field-sum above is 8248, but the real
                    -- sizeof(opj_dparameters_t) is 8252 on this openjpeg build
                    -- (padding), so 8248 let opj_set_default_decoder_parameters
                    -- overflow the stack buffer by 4 bytes. Over-allocation is
                    -- safe (zeroed; opj writes only its real size); rounded up
                    -- for version slack.

-- ============================================================
-- Memory-backed stream user data
-- ============================================================

-- We store (bufferPtr, size, offsetRef) as user data.
-- Since we can't pass a Haskell triple through void*, we use a StablePtr.

data StreamState = StreamState
  { ssBuf    :: !(Ptr Word8)
  , ssSize   :: !Int
  , ssOffset :: !(IORef Int)
  }

-- ============================================================
-- Decode function
-- ============================================================

-- | The viewer is closing: from here on every decode of this module answers 'Nothing' without calling OpenJPEG.
-- A thread that is inside OpenJPEG when the process ends can hold the C heap's lock, and opengirl.exe then never
-- goes away. The engine's own decodes stop by themselves (j2c::stopped, engine/j2c_decode.h).
stopJ2KDecoding :: IO ()
stopJ2KDecoding = writeIORef j2kStoppedRef True

j2kStoppedRef :: IORef Bool
j2kStoppedRef = unsafePerformIO (newIORef False)
{-# NOINLINE j2kStoppedRef #-}

-- | Decode a JPEG2000 codestream (J2C) to RGBA pixels.
-- Returns (width, height, rgba pixel buffer) or Nothing on failure.
--
-- Before OpenJPEG sees the bytes (LLImage.J2CHeaderGuard, the twin of engine/j2c_header_guard.h):
-- a SIZ whose tile x component grid or total samples would make opj_read_header / opj_decode
-- allocate far past any texture is refused, and OpenJPEG gets a copy whose tile-part length (Psot)
-- does not run past the bytes we hold.
decodeJ2KDiscard :: Int -> ByteString -> IO (Maybe (Int, Int, ForeignPtr Word8))
decodeJ2KDiscard discardLevel j2cIn = do
  stopped <- readIORef j2kStoppedRef
  if stopped then pure Nothing else decodeChecked discardLevel j2cIn

decodeChecked :: Int -> ByteString -> IO (Maybe (Int, Int, ForeignPtr Word8))
decodeChecked discardLevel j2cIn
  | sizRefusal (max 0 discardLevel) j2cIn /= 0 = pure Nothing
  | otherwise = BS.useAsCStringLen (guardPsot j2cIn) $ \(cstr, dataLen) -> do
  -- Allocate decoder parameters (zeroed)
  allocaBytes dparamsSize $ \paramsPtr -> do
    fillBytes paramsPtr 0 dparamsSize
    opj_set_default_decoder_parameters paramsPtr
    -- cp_reduce: resolution-reduction (discard) level. 0 = full res; N skips
    -- the N finest wavelet levels → ~1/4^N the entropy-decode work. Must be set
    -- AFTER opj_set_default_decoder_parameters (which resets it) and BEFORE
    -- opj_setup_decoder. cp_reduce is OPJ_UINT32 at offset 0 of opj_dparameters_t.
    -- OpenJPEG clamps an over-large value to the codestream's available levels.
    pokeByteOff paramsPtr 0 (fromIntegral discardLevel :: Word32)

    -- Create decoder
    decoder <- opj_create_decompress OPJ_CODEC_J2K
    if decoder == nullPtr
      then pure Nothing
      else do
        ok1 <- opj_setup_decoder decoder paramsPtr
        if ok1 == 0
          then do
            opj_destroy_codec decoder
            pure Nothing
          else decodeWithCodec (fromIntegral (fromIntegral discardLevel :: Word32)) decoder (castPtr cstr) dataLen  -- the cp_reduce poked above

-- | Decode at full resolution (discard level 0). Backward-compatible wrapper.
decodeJ2K :: ByteString -> IO (Maybe (Int, Int, ForeignPtr Word8))
decodeJ2K = decodeJ2KDiscard 0

decodeWithCodec :: Int -> Ptr OPJCodec -> Ptr Word8 -> Int -> IO (Maybe (Int, Int, ForeignPtr Word8))
decodeWithCodec reduce decoder bufPtr dataLen = do
  -- Create stream
  stream <- opj_stream_create (fromIntegral dataLen) 1
  if stream == nullPtr
    then do
      opj_destroy_codec decoder
      pure Nothing
    else do
      -- Set up memory-backed stream callbacks
      offsetRef <- newIORef 0
      let state = StreamState bufPtr dataLen offsetRef
      stablePtr <- newStablePtr state

      readFnPtr <- mkReadFn (memReadCB stablePtr)
      skipFnPtr <- mkSkipFn (memSkipCB stablePtr)
      seekFnPtr <- mkSeekFn (memSeekCB stablePtr)
      freeFnPtr <- mkFreeFn (memFreeCB stablePtr)

      opj_stream_set_user_data stream (castStablePtrToPtr stablePtr) freeFnPtr
      opj_stream_set_user_data_length stream (fromIntegral dataLen)
      opj_stream_set_read_function stream readFnPtr
      opj_stream_set_skip_function stream skipFnPtr
      opj_stream_set_seek_function stream seekFnPtr

      -- Enable partial decoding
      _ <- opj_decoder_set_strict_mode decoder 0

      -- Read header
      alloca $ \imagePtrPtr -> do
        poke imagePtrPtr nullPtr
        ok2 <- opj_read_header stream decoder imagePtrPtr
        imagePtr <- peek imagePtrPtr
        tooBig <- if ok2 == 0 || imagePtr == nullPtr then pure False
                  else headerOverPixelCap imagePtr reduce
        if ok2 == 0 || imagePtr == nullPtr
          then do
            cleanup decoder stream readFnPtr skipFnPtr seekFnPtr freeFnPtr
            pure Nothing
          else if tooBig
          then do
            opj_image_destroy imagePtr
            cleanup decoder stream readFnPtr skipFnPtr seekFnPtr freeFnPtr
            pure Nothing
          else do
            -- Decode
            ok3 <- opj_decode decoder stream imagePtr
            _ <- opj_end_decompress decoder stream
            if ok3 == 0
              then do
                opj_image_destroy imagePtr
                cleanup decoder stream readFnPtr skipFnPtr seekFnPtr freeFnPtr
                pure Nothing
              else do
                result <- extractRGBA imagePtr
                opj_image_destroy imagePtr
                cleanup decoder stream readFnPtr skipFnPtr seekFnPtr freeFnPtr
                pure result

cleanup :: Ptr OPJCodec -> Ptr OPJStream -> FunPtr ReadFn -> FunPtr SkipFn -> FunPtr SeekFn -> FunPtr FreeFn -> IO ()
cleanup decoder stream readFn skipFn seekFn freeFn = do
  opj_stream_destroy stream  -- this calls the free callback (freeFn) which frees the StablePtr
  opj_destroy_codec decoder
  freeHaskellFunPtr readFn
  freeHaskellFunPtr skipFn
  freeHaskellFunPtr seekFn
  freeHaskellFunPtr freeFn   -- the free-callback trampoline; invoked by stream_destroy above, now safe to free (was leaked every decode)

-- ============================================================
-- Extract RGBA from decoded image
-- ============================================================

extractRGBA :: Ptr OPJImage -> IO (Maybe (Int, Int, ForeignPtr Word8))
extractRGBA imagePtr = do
  numComps <- imageNumComps imagePtr
  compsArr <- imageComps imagePtr
  if numComps == 0 || compsArr == nullPtr
    then pure Nothing
    else do
      -- Read dimensions from first component
      let comp0 = compsArr
      w <- compW comp0
      h <- compH comp0
      let width  = fromIntegral w :: Int
          height = fromIntegral h :: Int
          pixCount = width * height
      if pixCount == 0 || pixCount > 16 * 1024 * 1024  -- sanity: max 16 megapixels
        then pure Nothing
        else do
          -- Per-component (dataPtr, w, h, prec). A component may be subsampled
          -- (chroma dx/dy>1) and thus SMALLER than comp0, so each is sampled at
          -- its OWN resolution (nearest-neighbor) below — we never index past
          -- its allocation. The NULL/zero check guards opj's non-strict mode
          -- (set above) returning success with a null or short component->data.
          let nc = fromIntegral (min numComps 4) :: Int
          comps <- mapM (\i -> do
                     let cp = compsArr `plusPtr` (i * compSize)
                     dp  <- compData cp
                     cw  <- fromIntegral <$> compW cp
                     ch  <- fromIntegral <$> compH cp
                     prc <- fromIntegral <$> compPrec cp
                     pure (dp, cw :: Int, ch :: Int, prc :: Int)
                   ) [0 .. nc - 1]
          if any (\(dp, cw, ch, _) -> dp == nullPtr || cw <= 0 || ch <= 0) comps
            then pure Nothing
            else do
              -- Allocate RGBA output buffer in C heap (off GHC heap).
              -- mallocBytes + newForeignPtr finalizerFree uses C malloc (not a
              -- GHC-pinned ByteArray#), keeping decoded pixels off GHC's heap.
              outRaw <- mallocBytes (pixCount * 4)
              -- 2026-07-26: site-tagged. The allocation is exact, so payload ==
              -- capacity here; the tag is what lets one cold load say how much
              -- of the off-heap runaway is decoded RGBA rather than downloads.
              outFP <- trackOffHeapSite SiteRgbaDecode (pixCount * 4) (pixCount * 4) outRaw
              withForeignPtr outFP $ \outPtr -> do
                -- Sample one component at output pixel (x,y): nearest-neighbor
                -- into the component's own grid (always in-bounds for any
                -- subsampling), then scale its value from `prec` bits to 8-bit
                -- (a no-op at prec==8, the SL common case).
                let sample (dp, cw, ch, prc) x y = do
                      let cx   = (x * cw) `div` width
                          cy   = (y * ch) `div` height
                          sidx = cy * cw + cx
                      v <- peekElemOff dp sidx
                      let prc'   = if prc < 1 || prc > 16 then 8 else prc
                          maxV   = (2 ^ prc') - 1 :: Int
                          vi     = fromIntegral v :: Int
                          scaled = (max 0 (min maxV vi) * 255) `div` maxV
                      pure (fromIntegral scaled :: Word8)
                let writePixel dstOff x y = do
                      vals <- mapM (\c -> sample c x y) comps
                      case vals of
                        [r,g,b,a] -> do
                          pokeByteOff outPtr dstOff r
                          pokeByteOff outPtr (dstOff+1) g
                          pokeByteOff outPtr (dstOff+2) b
                          pokeByteOff outPtr (dstOff+3) a
                        [r,g,b] -> do
                          pokeByteOff outPtr dstOff r
                          pokeByteOff outPtr (dstOff+1) g
                          pokeByteOff outPtr (dstOff+2) b
                          pokeByteOff outPtr (dstOff+3) (255 :: Word8)
                        [g,a] -> do   -- 2-component grayscale + alpha
                          pokeByteOff outPtr dstOff g
                          pokeByteOff outPtr (dstOff+1) g
                          pokeByteOff outPtr (dstOff+2) g
                          pokeByteOff outPtr (dstOff+3) a
                        [g] -> do
                          pokeByteOff outPtr dstOff g
                          pokeByteOff outPtr (dstOff+1) g
                          pokeByteOff outPtr (dstOff+2) g
                          pokeByteOff outPtr (dstOff+3) (255 :: Word8)
                        _ -> do
                          pokeByteOff outPtr dstOff (128 :: Word8)
                          pokeByteOff outPtr (dstOff+1) (128 :: Word8)
                          pokeByteOff outPtr (dstOff+2) (128 :: Word8)
                          pokeByteOff outPtr (dstOff+3) (255 :: Word8)

                -- No Y-flip needed: JPEG 2000 (OpenJPEG) stores data top-to-bottom
                -- (row 0 = top of image), matching Vulkan's expected layout.
                -- The UV V-flip (1.0-v in dequantizeTC / Volume.hs) handles the
                -- SL→Vulkan texture coordinate convention separately.
                let go y
                      | y >= height = pure ()
                      | otherwise = do
                          let go2 x
                                | x >= width = pure ()
                                | otherwise = do
                                    let dstOff = (y * width + x) * 4
                                    writePixel dstOff x y
                                    go2 (x + 1)
                          go2 0
                          go (y + 1)
                go 0
              pure $ Just (width, height, outFP)

-- ============================================================
-- Memory stream callbacks
-- ============================================================

memReadCB :: StablePtr StreamState -> Ptr () -> CSize -> Ptr () -> IO CSize
memReadCB sp dstBuf nbytes _userData = do
  ss <- deRefStablePtr sp
  off <- readIORef (ssOffset ss)
  if off >= ssSize ss
    then pure (fromIntegral (maxBound :: CSize))  -- EOF = (size_t)-1
    else do
      let avail = ssSize ss - off
          toRead = min (fromIntegral nbytes) avail
      copyBytes (castPtr dstBuf) (ssBuf ss `plusPtr` off) toRead
      writeIORef (ssOffset ss) (off + toRead)
      pure (fromIntegral toRead)

memSkipCB :: StablePtr StreamState -> Int64 -> Ptr () -> IO Int64
memSkipCB sp bytes _userData = do
  ss <- deRefStablePtr sp
  off <- readIORef (ssOffset ss)
  let newOff = off + fromIntegral bytes
  if newOff < 0 || newOff > ssSize ss
    then do
      writeIORef (ssOffset ss) (max 0 (min (ssSize ss) newOff))
      pure (-1)
    else do
      writeIORef (ssOffset ss) newOff
      pure bytes

memSeekCB :: StablePtr StreamState -> Int64 -> Ptr () -> IO CInt
memSeekCB sp offset _userData = do
  ss <- deRefStablePtr sp
  let newOff = fromIntegral offset
  if newOff < 0 || newOff > ssSize ss
    then pure 0  -- OPJ_FALSE
    else do
      writeIORef (ssOffset ss) newOff
      pure 1  -- OPJ_TRUE

memFreeCB :: StablePtr StreamState -> Ptr () -> IO ()
memFreeCB sp _userData = freeStablePtr sp
