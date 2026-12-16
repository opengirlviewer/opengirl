{-# LANGUAGE ForeignFunctionInterface #-}
-- | FEEDBUILD-PLAN: PIN_RENDER scope, control marshal, byte oracle and witness.
-- The non-rigged legacy emitter is already C++; its uncached plan producer runs
-- on the same local POD object and material table as the cache. C++ returns both
-- ordered byte arrays, including object IDs and every face slot, for comparison
-- here. No Haskell scene data is evaluated on another thread. The wrapped build
-- retains its existing safe FFI; the three small control/copy calls are unsafe.
module Viewer.FeedBuildFFI (withFeedBuild, feedBuildPerfFor) where

import Control.Exception (bracket_)
import Control.Monad (unless, when)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.IORef
import Data.Word (Word8, Word32, Word64)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray, withArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

foreign import ccall unsafe "feed_build_plan_abi"
  c_abi :: IO Word32
foreign import ccall unsafe "feed_build_plan_begin"
  c_begin :: Ptr Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "feed_build_plan_end"
  c_end :: Ptr Word64 -> Word32 -> Ptr (Ptr Word8) -> Ptr (Ptr Word8)
        -> Ptr Word32 -> IO Word32
foreign import ccall unsafe "feed_build_plan_cancel"
  c_cancel :: IO ()

{-# NOINLINE options #-}
options :: (Bool, Int, Int, Bool)
options = unsafePerformIO $ do
  on <- (/= Just "0") <$> lookupEnv "OPENGIRL_FEEDBUILD"
  neg <- (== Just "1") <$> lookupEnv "OPENGIRL_FEEDBUILD_NEGCTL"
  let every name fallback = do
        v <- lookupEnv name
        pure $ case v >>= readMaybe of { Just n | n >= 0 -> n; _ -> fallback }
  -- Oracle default-OFF (perf arc; diagnostics-default-off law). Byte-identity is
  -- proven at gate time by forcing OPENGIRL_FEEDBUILD_ORACLE_EVERY>0; opt-in in
  -- production. `due 0` is False, so 0 disables the every-N compare with no cost.
  oracle <- every "OPENGIRL_FEEDBUILD_ORACLE_EVERY" 0
  profile <- every "OPENGIRL_FEEDBUILD_PROFILE_EVERY" 17
  abi <- c_abi
  unless (abi == 65536 + 276) $ ioError (userError "[FEEDBUILD] ABI MISMATCH")
  when (neg && not on) $ ioError (userError "[FEEDBUILD] NEGCTL requires FEEDBUILD ON")
  let effectiveOracle = if neg then 1 else oracle
  putStrLn $ "[FEEDBUILD] " ++ (if on then "ON" else "OFF")
    ++ " plan-cache oracleEvery=" ++ show effectiveOracle
    ++ " profileEvery=" ++ show profile ++ " negctl=" ++ show neg
    ++ " EPS=0 byte comparison; 276 bytes/row"
  hFlush stdout
  pure (on, effectiveOracle, profile, neg)

-- Render-thread-owned state. Frame tags prevent stale leaf values on cache-hit
-- frames that never enter the retained non-rigged builder.
{-# NOINLINE passRef #-}
passRef :: IORef Int
passRef = unsafePerformIO (newIORef 0)
{-# NOINLINE witnessRef #-}
witnessRef :: IORef Witness
witnessRef = unsafePerformIO (newIORef (Witness 0 0 0 0 0 0 0))
-- Strict fields keep the per-build additions from accumulating deferred work.
data Witness = Witness !Word64 !Word64 !Word64 !Word64 !Word64 !Word64 !Word64
{-# NOINLINE perfRef #-}
perfRef :: IORef (Maybe (Word32, Double, Double, Word64, Word64, Word64))
perfRef = unsafePerformIO (newIORef Nothing)

-- | PIN_RENDER. Cadence is in actual build calls, avoiding aliasing with RESYNC
-- frame residues. Negative control changes only the copied reference; even an
-- empty array gets an extra byte, so a NEGCTL run cannot silently pass.
{-# INLINE withFeedBuild #-}
withFeedBuild :: Word32 -> IO a -> IO a
withFeedBuild frame build = do
  let (on, oracleEvery, profileEvery, neg) = options
  pass <- atomicModifyIORef' passRef (\n -> (n + 1, n + 1))
  let due n = n > 0 && pass `mod` n == 0
      oracle = on && due oracleEvery
      profile = due profileEvery
      word b = if b then 1 else 0 :: Word32
      begin = withArray [word on, word oracle, word profile] $ \p -> do
        ok <- c_begin p 3
        unless (ok == 1) $ ioError (userError "[FEEDBUILD] scope refused (nested build or ABI)")
  bracket_ begin c_cancel $ do
    result <- build
    hs0 <- getMonotonicTimeNSec
    (st, got, reference) <- allocaArray 9 $ \sp ->
      alloca $ \gp -> alloca $ \rp -> alloca $ \bp -> do
        ok <- c_end sp 9 gp rp bp
        unless (ok == 1) $ ioError (userError "[FEEDBUILD] result ABI refused")
        stats <- peekArray 9 sp
        n <- peek bp
        g <- peek gp
        r <- peek rp
        when (n `mod` 276 /= 0 || (n > 0 && (g == nullPtr || r == nullPtr))) $
          ioError (userError "[FEEDBUILD] invalid oracle byte span")
        let copy p = if n == 0 then pure BS.empty
                     else BS.packCStringLen (castPtr p, fromIntegral n)
        a <- copy g
        b <- copy r
        pure (stats, a, b)
    case st of
      [calls, hits, misses, refused, rows, hitRows, gateNs, oracleNs, sampled] -> do
        unless (calls == hits + misses + refused
                && rows * 276 == fromIntegral (BS.length got)
                && (oracle || rows == 0)) $
          ioError (userError "[FEEDBUILD] coverage accounting mismatch")
        let ref | not neg = reference
                | BS.null reference = BS.singleton 1
                | otherwise = BS.take 4 reference <> BS.cons
                    (BS.index reference 4 `xor` 1) (BS.drop 5 reference)
            mismatch = oracle && got /= ref
            -- Force the equality before timing it, including equal non-empty arrays.
            bad = if mismatch then 1 else 0 :: Word64
        bad `seq` pure ()
        hs1 <- getMonotonicTimeNSec
        let leafMs = if sampled == 0 then -1 else fromIntegral gateNs / 1000000
            oracleMs = if oracle then fromIntegral (oracleNs + hs1 - hs0) / 1000000 else 0
        writeIORef perfRef (Just (frame, leafMs, oracleMs, calls, hits, refused))
        totals <- atomicModifyIORef' witnessRef $ \(Witness q h oc ob oh m r) ->
          let t = Witness (q + calls) (h + hits) (oc + (if oracle then 1 else 0))
                   (ob + fromIntegral (BS.length got)) (oh + hitRows) (m + bad) (r + refused)
          in (t, t)
        let Witness qs hs checks bytes checkedHits mism refusals = totals
        when (oracle) $ do
          let msg = "[FEEDBUILD-ORACLE] " ++ (if mismatch then "DRIFT" else "OK")
                ++ " f=" ++ show frame ++ " pass=" ++ show pass
                ++ " rows=" ++ show rows ++ " hitRows=" ++ show hitRows
                ++ " bytes=" ++ show (BS.length got) ++ " mismFrames=" ++ show bad
                ++ " EPS=0" ++ (if neg then " NEGCTL" else "")
          putStrLn msg
          when mismatch $ hPutStrLn stderr msg
          hFlush stdout
          when mismatch $ hFlush stderr
        when (pass `mod` 30 == 0 || mismatch) $ do
          putStrLn $ "[FEEDBUILD] f=" ++ show frame ++ " passes=" ++ show pass
            ++ " calls=" ++ show qs ++ " hits=" ++ show hs
            ++ " oracleFrames=" ++ show checks ++ " oracleBytes=" ++ show bytes
            ++ " oracleHitRows=" ++ show checkedHits ++ " mismFrames=" ++ show mism
            ++ " refused=" ++ show refusals ++ " sampled=" ++ show sampled
          hFlush stdout
        when mismatch $ ioError (userError "[FEEDBUILD-ORACLE] byte mismatch; gate failed")
      _ -> ioError (userError "[FEEDBUILD] stats ABI mismatch")
    pure result

-- | PIN_RENDER telemetry. -1 is an unsampled leaf, never a measured zero.
-- On a frame without a build, counts/oracle cost are zero and the leaf is -1.
{-# INLINE feedBuildPerfFor #-}
feedBuildPerfFor :: Int -> IO String
feedBuildPerfFor frame = do
  mp <- readIORef perfRef
  let fmt x = showFFloat (Just 4) x ""
  pure $ case mp of
    Just (f, leaf, oracle, calls, hits, refused) | f == fromIntegral frame ->
      "," ++ fmt leaf ++ "," ++ fmt oracle ++ "," ++ show calls
        ++ "," ++ show hits ++ "," ++ show refused
    _ -> ",-1.0000,0.0000,0,0,0"
