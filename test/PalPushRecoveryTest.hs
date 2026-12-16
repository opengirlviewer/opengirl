-- Standalone policy fixture; no renderer, GPU, registry, or viewer launch.
-- Coordinator: runghc -isrc test/PalPushRecoveryTest.hs off|on|oracle|negctl|zero
import Control.Monad (unless)
import Data.IORef
import Data.Word (Word32)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Ptr (Ptr, castPtr)
import System.Environment (getArgs, setEnv)
import qualified Viewer.Skinning.PalettePush as PP

check :: String -> Bool -> IO ()
check name ok = unless ok (ioError (userError ("PALPUSH fixture failed: " ++ name)))

main :: IO ()
main = do
  args <- getArgs
  let mode = case args of { [m] -> m; _ -> "on" }
      enabled = mode /= "off"
      oracle = mode == "oracle" || mode == "negctl"
      n = 159 * 16
      -- Signed zero, NaN payloads, infinities and distinct per-slot words.
      words0 = take n (cycle [0, 0x80000000, 0x7fc00001, 0x7fc00002,
                             0x7f800000, 0xff800000, 0x3f800000] :: [Word32])
      write :: Ptr Float -> [Word32] -> IO ()
      write p xs = pokeArray (castPtr p :: Ptr Word32) (xs :: [Word32])
      readWords :: Ptr Float -> IO [Word32]
      readWords p = peekArray n (castPtr p :: Ptr Word32) :: IO [Word32]
  check "mode" (mode `elem` ["off", "on", "oracle", "negctl", "zero"])
  setEnv "OPENGIRL_PALPUSH" (if enabled then "1" else "0")
  setEnv "OPENGIRL_PALPUSH_ORACLE_EVERY" (if oracle then "1" else "0")
  -- zero proves that NEGCTL does not implicitly arm a zero cadence.
  setEnv "OPENGIRL_PALPUSH_NEGCTL" (if mode `elem` ["negctl", "zero"] then "1" else "0")
  setEnv "OPENGIRL_PERF_LOG" "1"
  legacyCalls <- newIORef (0 :: Int)
  nativeCalls <- newIORef (0 :: Int)
  let legacy p = do
        modifyIORef' legacyCalls (+1)
        write p words0
        pure True
      native p = do
        modifyIORef' nativeCalls (+1)
        write p words0
        pure (0 :: Word32, True)
  allocaArray n $ \out -> do
    result <- PP.palPushRecover 1 n out legacy native
    actual <- readWords out
    check "identical accepted output including NaN payloads" (actual == words0 && result)
    nc <- readIORef nativeCalls
    lc <- readIORef legacyCalls
    check "opt-out does not execute native" (nc == if enabled then 1 else 0)
    check "legacy runs only for opt-out/oracle" (lc == if not enabled || oracle then 1 else 0)

    let missing p = write p (replicate n 0xdeadbeef) >> pure (1 :: Word32, False)
    held <- PP.palPushRecover 2 n out legacy missing
    afterMiss <- readWords out
    check "partial native solve discarded on a remaining miss" (held && afterMiss == words0)

    -- Only oracle modes can detect an intentionally wrong native result.
    if oracle then do
      let badMatrix p = write p (1 : tail words0) >> pure (0 :: Word32, True)
          badFlag p = write p words0 >> pure (0 :: Word32, False)
      _ <- PP.palPushRecover 3 n out legacy badMatrix
      afterDrift <- readWords out
      check "real byte drift uses unperturbed truth" (afterDrift == words0)
      correctedFlag <- PP.palPushRecover 4 n out legacy badFlag
      check "substantial flag participates in oracle" correctedFlag
    else pure ()
  first <- PP.takePalPushPerf
  second <- PP.takePalPushPerf
  let fields = length . filter (== ',')
  check "CSV header/row arity" (fields PP.palPushCsvHeader == fields (PP.palPushCsv first))
  check "drain clears all leaves and counts"
    (PP.palPushCsv second == ",0.000000,0.000000,0.000000,0.000000,0.000000,0.000000,0.000000,0,0,0")
  putStrLn ("PALPUSH fixture PASS mode=" ++ mode)
