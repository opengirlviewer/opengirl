{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Draw-loop kept-mesh set: serial C++ conversion over frozen key bytes.
-- Design/attribution: _DRAWLOOP_RUNG_DESIGN_2026-09-05.md.
-- The render thread remains the only Haskell forcer. No resource handles cross.
module Viewer.DrawLoopFFI
  ( drawLoopMeshSet, drawLoopCsvHeader, drawLoopPerfFor ) where

import Control.Exception (evaluate)
import Control.Monad (forM, unless, when)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.IORef
import qualified Data.Set as Set
import qualified Data.Vector as V
import Data.Word (Word8, Word32, Word64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peek, peekElemOff)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID, uuidBytes)

foreign import ccall unsafe "drawloop_mesh_set_abi"
  c_abi :: IO Word32
foreign import ccall unsafe "drawloop_mesh_set_run"
  c_run :: Ptr Word8 -> Word32 -> Ptr Word32 -> Word32 -> Ptr Word32 -> IO Word32

data Options = Options !Bool !Int !Int !Bool

{-# NOINLINE options #-}
options :: Options
options = unsafePerformIO $ do
  on <- (/= Just "0") <$> lookupEnv "OPENGIRL_DRAWLOOP"
  neg <- (== Just "1") <$> lookupEnv "OPENGIRL_DRAWLOOP_NEGCTL"
  let every :: String -> IO Int
      every name = do
        v <- lookupEnv name
        pure $ case v >>= readMaybe of { Just n | n >= 0 -> n; _ -> 0 }
  oracle <- every "OPENGIRL_DRAWLOOP_ORACLE_EVERY"
  profile <- every "OPENGIRL_DRAWLOOP_PROFILE_EVERY"
  when (neg && (not on || oracle <= 0)) $
    ioError (userError "[DRAWLOOP] NEGCTL requires DRAWLOOP ON and ORACLE_EVERY>0")
  when on $ do
    abi <- c_abi
    unless (abi == 65552) $ ioError (userError "[DRAWLOOP] mesh-set ABI mismatch")
  when (oracle > 0 || profile > 0) $ do
    putStrLn $ "[DRAWLOOP] " ++ (if on then "ON" else "OFF")
      ++ " serial mesh-set oracleEvery=" ++ show oracle
      ++ " profileEvery=" ++ show profile ++ " negctl=" ++ show neg ++ " EPS=0"
    hFlush stdout
  pure (Options on oracle profile neg)

-- PIN_RENDER: diagnostics only, tagged with the actual frame and actual build.
{-# NOINLINE passRef #-}
passRef :: IORef Int
passRef = unsafePerformIO (newIORef 0)

data Sample = Sample !Int !Double !Double !Double !Double !Double !Int !Int !Int
{-# NOINLINE perfRef #-}
perfRef :: IORef (Maybe Sample)
perfRef = unsafePerformIO (newIORef Nothing)

stamp :: Bool -> IO Word64
stamp enabled = if enabled then getMonotonicTimeNSec else pure 0

-- PIN_SOLE_FORCER(drawloop-kept-mesh-keys). The input is frozen completely before
-- the synchronous FREE C++ node. Reuse the original boxed keys via its indices.
-- A noncanonical key takes the exact legacy path; never truncate or zero-pad it.
buildCpp :: Bool -> Word64 -> [LLUUID]
         -> IO (Set.Set LLUUID, Int, Int, Word64, Word64, Word64)
buildCpp timed t0 mids = do
  let source = V.fromList mids
      n = V.length source
      fits = toInteger n <= toInteger (maxBound :: Word32)
          && n <= ((maxBound :: Int) - 4) `div` 20
      valid = fits && V.all ((== 16) . BS.length . uuidBytes) source
  if not valid
    then do
      t1 <- stamp timed
      s <- evaluate (Set.fromList mids)
      t2 <- stamp timed
      pure (s, n, 2, t1 - t0, 0, t2 - t1)
    else allocaBytes (n * 20 + 4) $ \raw -> do
      let arena = raw :: Ptr Word8
          ip = castPtr (arena `plusPtr` (n * 16)) :: Ptr Word32
          np = castPtr (arena `plusPtr` (n * 20)) :: Ptr Word32
          capacity = fromIntegral n :: Word32
          pack !i
            | i >= n = pure ()
            | otherwise = do
                BSU.unsafeUseAsCString (uuidBytes (source V.! i)) $ \p ->
                  copyBytes (arena `plusPtr` (i * 16)) (castPtr p) 16
                pack (i + 1)
      pack 0
      t1 <- stamp timed
      ok <- c_run arena capacity ip capacity np
      t2 <- stamp timed
      unless (ok == 1) $ ioError (userError "[DRAWLOOP] mesh-set kernel refused validated input")
      count <- peek np :: IO Word32
      when (count > capacity) $
        ioError (userError "[DRAWLOOP] mesh-set output count exceeds capacity")
      sortedKeys <- forM [0 .. fromIntegral count - 1] $ \i -> do
        index <- peekElemOff ip i :: IO Word32
        when (index >= capacity) $
          ioError (userError "[DRAWLOOP] mesh-set index out of bounds")
        pure (source V.! fromIntegral index)
      s <- evaluate (Set.fromDistinctAscList sortedKeys)
      t3 <- stamp timed
      pure (s, n, 1, t1 - t0, t2 - t1, t3 - t2)

-- | PIN_SOLE_FORCER(drawloop-kept-mesh-keys). Called only on first demand inside
-- an existing touch/set or warm bracket. Both diagnostic cadences count fresh
-- builds, avoiding alias with the once-in-four-frame caller. Zero is always off.
{-# INLINE drawLoopMeshSet #-}
drawLoopMeshSet :: Int -> [LLUUID] -> IO (Set.Set LLUUID)
drawLoopMeshSet frame mids = do
  let Options on oracleEvery profileEvery neg = options
      diagnostics = oracleEvery > 0 || profileEvery > 0
  pass <- if diagnostics then atomicModifyIORef' passRef (\n -> (n + 1, n + 1))
                         else pure 0
  let due n = n > 0 && pass `mod` n == 0
      oracle = on && due oracleEvery
      timed = due profileEvery
  t0 <- stamp timed
  (result, inputN, path, packNs, kernelNs, treeNs) <-
    if on then buildCpp timed t0 mids
    else do
      s <- evaluate (Set.fromList mids)
      t1 <- stamp timed
      -- The diagnostic count is forced AFTER the build's clock, never needed
      -- on an uninstrumented legacy call.
      pure (s, length mids, 0, 0, 0, t1 - t0)
  tDone <- stamp timed
  oracle0 <- stamp oracle
  -- PIN_RENDER: same-input reference and count + full ordered byte comparison.
  -- Include the FINAL Haskell set so an index/readback/tree defect is visible.
  (mismatch, checkedBytes) <- if not oracle then pure (False, 0 :: Int) else do
    let reference = Set.fromList mids
        gotBytes = BS.concat (map uuidBytes (Set.toAscList result))
        legacyBytes = BS.concat (map uuidBytes (Set.toAscList reference))
        refBytes | not neg = legacyBytes
                 | BS.null legacyBytes = BS.singleton 1
                 | otherwise = BS.cons (BS.head legacyBytes `xor` 1) (BS.tail legacyBytes)
        equal = Set.size result == Set.size reference && gotBytes == refBytes
    bad <- evaluate (not equal)
    pure (bad, BS.length gotBytes)
  oracle1 <- stamp oracle
  when (timed || oracle) $ do
    let ms ns = fromIntegral ns / 1000000 :: Double
        measured ns = if timed then ms ns else -1
        oracleMs = if oracle then ms (oracle1 - oracle0) else 0
        outN = Set.size result
    writeIORef perfRef (Just (Sample frame (measured (tDone - t0))
      (measured packNs) (measured kernelNs) (measured treeNs) oracleMs inputN outN path))
    when oracle $ do
      let msg = "[DRAWLOOP-ORACLE] " ++ (if mismatch then "DRIFT" else "OK")
            ++ " f=" ++ show frame ++ " build=" ++ show pass
            ++ " input=" ++ show inputN ++ " output=" ++ show outN
            ++ " bytes=" ++ show checkedBytes ++ " path=" ++ show path
            ++ " mism=" ++ (if mismatch then "1" else "0") ++ " EPS=0"
            ++ (if neg then " NEGCTL" else "")
      putStrLn msg
      when mismatch $ hPutStrLn stderr msg
    putStrLn $ "[DRAWLOOP] f=" ++ show frame ++ " build=" ++ show pass
      ++ " path=" ++ show path ++ " input=" ++ show inputN ++ " output=" ++ show outN
      ++ " sampled=" ++ show timed ++ " checkedBytes=" ++ show checkedBytes
    hFlush stdout
    when mismatch $ hFlush stderr
  when mismatch $ ioError (userError "[DRAWLOOP-ORACLE] byte mismatch; gate failed")
  pure result

{-# INLINE drawLoopCsvHeader #-}
drawLoopCsvHeader :: String
drawLoopCsvHeader = ",dlMeshSetMs,dlMeshSetPackMs,dlMeshSetKernelMs,dlMeshSetTreeMs,dlMeshSetOracleMs,dlMeshSetInN,dlMeshSetOutN,dlMeshSetPath"

-- | PIN_RENDER. Unmeasured durations/path are -1; a memo hit cannot inherit the
-- previous frame's build. Path: 0 legacy, 1 C++, 2 malformed/oversized fallback.
{-# INLINE drawLoopPerfFor #-}
drawLoopPerfFor :: Int -> IO String
drawLoopPerfFor frame = do
  m <- readIORef perfRef
  let fmt x = showFFloat (Just 4) x ""
  pure $ case m of
    Just (Sample f total pack kernel tree oracle n out path) | f == frame ->
      concatMap (("," ++) . fmt) [total, pack, kernel, tree, oracle]
        ++ concatMap (("," ++) . show) [n, out, path]
    _ -> ",-1.0000,-1.0000,-1.0000,-1.0000,0.0000,0,0,-1"
