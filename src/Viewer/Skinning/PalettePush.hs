{-# LANGUAGE BangPatterns #-}
-- | Phase C recovery policy and attribution. Every node here is PIN_RENDER.
-- The native action consumes render-frozen POD plus a render-owned registry;
-- it is deliberately serial. Palette application/freeing stays with the caller.
module Viewer.Skinning.PalettePush
  ( PalPushPhase(..), PalPushPerf, palPushTime, palPushStart, palPushEnd
  , palPushRecover, takePalPushPerf, palPushCsvHeader, palPushCsv
  ) where

import Control.Monad (when)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.IORef
import Data.Word (Word32, Word64)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

data Options = Options !Bool !Word64 !Bool !Bool

{-# NOINLINE options #-}
options :: Options
options = unsafePerformIO $ do
  on <- (/= Just "0") <$> lookupEnv "OPENGIRL_PALPUSH"
  cadence <- lookupEnv "OPENGIRL_PALPUSH_ORACLE_EVERY"
  neg <- (== Just "1") <$> lookupEnv "OPENGIRL_PALPUSH_NEGCTL"
  perf <- (== Just "1") <$> lookupEnv "OPENGIRL_PERF_LOG"
  let every :: Word64
      every = case cadence >>= readMaybe :: Maybe Integer of
        Just n | n > 0 && n <= toInteger (maxBound :: Word64) -> fromInteger n
        _ -> 0
  -- No startup output, and NEGCTL alone does not turn diagnostics on.
  pure (Options on every neg (perf || every > 0))

data PalPushPhase = PushCollect | PushFeed | PushMarshal | PushApply
                  | PushHeal | PushRecovery | PushOracle

-- Nanoseconds followed by attempt/native/fallback counts, all per frame.
data PalPushPerf = PalPushPerf !Word64 !Word64 !Word64 !Word64
                             !Word64 !Word64 !Word64 !Word64 !Word64 !Word64

emptyPerf :: PalPushPerf
emptyPerf = PalPushPerf 0 0 0 0 0 0 0 0 0 0

{-# NOINLINE perfRef #-}
perfRef :: IORef PalPushPerf
perfRef = unsafePerformIO (newIORef emptyPerf)

{-# INLINE palPushStart #-}
palPushStart :: IO Word64
palPushStart = case options of
  Options _ _ _ True -> getMonotonicTimeNSec
  _ -> pure 0

{-# INLINE palPushEnd #-}
palPushEnd :: PalPushPhase -> Word64 -> IO ()
palPushEnd phase start = when (start /= 0) $ do
  end <- getMonotonicTimeNSec
  let !dt = end - start
  modifyIORef' perfRef $ \(PalPushPerf a b c d e f g n h r) -> case phase of
    PushCollect  -> PalPushPerf (a+dt) b c d e f g n h r
    PushFeed     -> PalPushPerf a (b+dt) c d e f g n h r
    PushMarshal  -> PalPushPerf a b (c+dt) d e f g n h r
    PushApply    -> PalPushPerf a b c (d+dt) e f g n h r
    PushHeal     -> PalPushPerf a b c d (e+dt) f g n h r
    PushRecovery -> PalPushPerf a b c d e (f+dt) g n h r
    PushOracle   -> PalPushPerf a b c d e f (g+dt) n h r

{-# INLINE palPushTime #-}
palPushTime :: PalPushPhase -> IO a -> IO a
palPushTime phase action = do
  start <- palPushStart
  result <- action
  palPushEnd phase start
  pure result

recordRecovery :: Bool -> IO ()
recordRecovery native = case options of
  Options _ _ _ True -> modifyIORef' perfRef $ \(PalPushPerf a b c d e f g n h r) ->
    PalPushPerf a b c d e f g (n+1) (h + if native then 1 else 0)
                                     (r + if native then 0 else 1)
  _ -> pure ()

-- Oracle-only cumulative witness: attempts, accepted, fallback, comparisons,
-- matrix bytes compared, reported mismatches, real mismatches before NEGCTL.
data Witness = Witness !Word64 !Word64 !Word64 !Word64 !Word64 !Word64 !Word64
{-# NOINLINE witnessRef #-}
witnessRef :: IORef Witness
witnessRef = unsafePerformIO (newIORef (Witness 0 0 0 0 0 0 0))

-- | The two actions must calculate from the same original immutable inputs.
-- Native miss metadata rejects ALL candidate bytes, including partial solves.
-- The caller still performs cache insertion and the original gather exactly once.
-- On a real oracle disagreement the unperturbed legacy output is used.
{-# INLINE palPushRecover #-}
palPushRecover :: Int -> Int -> Ptr Float
               -> (Ptr Float -> IO Bool)
               -> (Ptr Float -> IO (Word32, Bool))
               -> IO Bool
palPushRecover frame floatCount out legacy native = do
  let Options on every neg _ = options
  attempt <- if every > 0
    then atomicModifyIORef' witnessRef $ \(Witness n a b c d e f) ->
      let !n' = n + 1 in (Witness n' a b c d e f, n')
    else pure 0
  let due = every > 0 && attempt `mod` every == 0
      note nativeOK = do
        recordRecovery nativeOK
        when (every > 0) $ modifyIORef' witnessRef $ \(Witness n a b c d e f) ->
          Witness n (a + if nativeOK then 1 else 0)
                    (b + if nativeOK then 0 else 1) c d e f
      fallback = do
        result <- palPushTime PushRecovery (legacy out)
        note False
        when due (emitWitness frame on neg)
        pure result
  if not on || floatCount <= 0
    then fallback
    else allocaArray floatCount $ \candidate -> do
      (!miss, !subst) <- palPushTime PushRecovery (native candidate)
      if miss /= 0
        then fallback
        else do
          let !byteCount = floatCount * 4
              accept = do
                copyBytes out candidate byteCount
                pure (subst, True)
          (!result, !usedNative) <- if not due
            then palPushTime PushRecovery accept
            else palPushTime PushOracle $ allocaArray floatCount $ \reference -> do
              !legacySubst <- legacy reference
              actual <- BS.packCStringLen (castPtr candidate, byteCount)
              truth <- BS.packCStringLen (castPtr reference, byteCount)
              let probe = if neg && not (BS.null truth)
                    then BS.cons (BS.head truth `xor` 1) (BS.tail truth)
                    else truth
                  differing :: BS.ByteString -> BS.ByteString -> Int
                  differing x y = sum (BS.zipWith (\a b -> if a == b then 0 else 1 :: Int) x y)
                  !matrixMism = differing actual probe
                  !flagMism = if subst == legacySubst then 0 else 1 :: Int
                  !mism = matrixMism + flagMism
                  !realMism = differing actual truth + flagMism
              modifyIORef' witnessRef $ \(Witness n a b c d e f) ->
                Witness n a b (c+1) (d+fromIntegral byteCount)
                  (e+fromIntegral mism) (f+fromIntegral realMism)
              putStrLn $ "[PALPUSH-ORACLE] " ++ (if mism == 0 && realMism == 0 then "OK" else "DRIFT")
                ++ " frame=" ++ show frame ++ " attempt=" ++ show attempt
                ++ " cmp=1 matrixBytes=" ++ show byteCount
                ++ " matrixMism=" ++ show matrixMism ++ " flagMism=" ++ show flagMism
                ++ " mism=" ++ show mism ++ " realMism=" ++ show realMism
                ++ " EPS=0 negctl=" ++ (if neg then "1" else "0")
              -- NEGCTL affects only the comparison copy; a true mismatch uses
              -- the ORIGINAL truth, including its substantial flag, for production.
              if realMism == 0
                then accept
                else copyBytes out reference byteCount >> pure (legacySubst, False)
          note usedNative
          when due (emitWitness frame on neg)
          pure result

emitWitness :: Int -> Bool -> Bool -> IO ()
emitWitness frame on neg = do
  Witness n a b c d e f <- readIORef witnessRef
  putStrLn $ "[PALPUSH] frame=" ++ show frame ++ " attempts=" ++ show n
    ++ " native=" ++ show a ++ " fallback=" ++ show b ++ " cmp=" ++ show c
    ++ " matrixBytes=" ++ show d ++ " mism=" ++ show e ++ " realMism=" ++ show f
    ++ " on=" ++ (if on then "1" else "0")
    ++ " negctl=" ++ (if neg then "1" else "0") ++ " workers=0"
  hFlush stdout

-- | Drain on every frame even if its CSV handle is closed.
{-# INLINE takePalPushPerf #-}
takePalPushPerf :: IO PalPushPerf
takePalPushPerf = atomicModifyIORef' perfRef (\s -> (emptyPerf, s))

{-# INLINE palPushCsvHeader #-}
palPushCsvHeader :: String
palPushCsvHeader = ",palPushCollectMs,palPushFeedMs,palPushMarshalMs,palPushApplyMs,palPushHealMs,palPushRecoverMs,palPushOracleMs,palPushRecoverN,palPushNativeN,palPushFallbackN"

{-# INLINE palPushCsv #-}
palPushCsv :: PalPushPerf -> String
palPushCsv (PalPushPerf a b c d e f g n h r) =
  concatMap (\ns -> ',' : showFFloat (Just 6) (fromIntegral ns / 1000000 :: Double) "") [a,b,c,d,e,f,g]
  ++ concatMap (\v -> ',' : show v) [n,h,r]
