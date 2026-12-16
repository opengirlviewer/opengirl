{-# LANGUAGE ForeignFunctionInterface #-}
-- | crashmap-selftest — the crash files survive an abrupt death (lane-HP 2026-10-30, 'Viewer.CrashMap';
-- design memory/lanes/lane-HP_CRASHMAP_DESIGN_2026-10-30.md).
--
--   * QC: 'renderStateLine' is always 64 B, '\n' last, the first min 63 n bytes are the input, the rest spaces.
--   * DEATH arm: a child maps both files through 'Viewer.CrashMap' (the viewer's own code), stores phase 37 then
--     201 and a LONG state line then a SHORT one, then TerminateProcess(self, 3): no RTS shutdown, no hClose, no
--     unmap, like an AV. The parent then requires crash_phase.bin == [201], crash_state.txt == the 64-B image of
--     the SHORT line (no tail of the long one) and exit code 3. A private/copy-on-write view, a malloc'd buffer,
--     "write the file at exit" or first-not-last all fail it.
--   * NEGATIVE CONTROL: a child that TerminateProcess-es right after mapping must leave [0] and 64 zero bytes, so
--     the parent's reads are proven to see THIS run's files, not a stale pass.
-- Exit 0 only when all three hold.
module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (SomeException, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Word (Word8, Word32)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeByteOff)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode(..), exitFailure, exitSuccess, exitWith)
import System.FilePath ((</>))
import System.Process (proc, createProcess, waitForProcess, getCurrentPid)
import Test.QuickCheck
import Viewer.CrashMap (openCrashMap, crashStateBytes, renderStateLine, writeStateLine)

foreign import ccall unsafe "GetCurrentProcess" c_GetCurrentProcess :: IO (Ptr ())
foreign import ccall unsafe "TerminateProcess"  c_TerminateProcess  :: Ptr () -> Word32 -> IO Bool

longLine, shortLine :: String
longLine  = "frame=1234567 tp=123 pal=4567 anim=89012 defer=34567 extra=XYZ"
shortLine = "frame=12 tp=0 pal=7 anim=9 defer=0"

die3 :: IO ()
die3 = do
  hp <- c_GetCurrentProcess
  _ <- c_TerminateProcess hp 3
  exitWith (ExitFailure 99)  -- unreachable unless TerminateProcess failed

child :: Bool -> FilePath -> IO ()
child early dir = do
  ph <- openCrashMap (dir </> "crash_phase.bin") 1
  st <- openCrashMap (dir </> "crash_state.txt") crashStateBytes
  unless early $ do
    pokeByteOff ph 0 (37 :: Word8)
    writeStateLine st longLine
    pokeByteOff ph 0 (201 :: Word8)
    writeStateLine st shortLine
  die3

-- | Run one child arm in a fresh dir; return (exit code, crash_phase.bin, crash_state.txt).
runArm :: String -> IO (ExitCode, BS.ByteString, BS.ByteString)
runArm arm = do
  tmp <- getTemporaryDirectory
  me <- getCurrentPid
  let dir = tmp </> ("crashmap-selftest-" ++ show me ++ "-" ++ drop 2 arm)
  _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
  createDirectoryIfMissing True dir
  exe <- getExecutablePath
  (_, _, _, h) <- createProcess (proc exe [arm, dir])
  ec <- waitForProcess h
  ph <- BS.readFile (dir </> "crash_phase.bin")
  st <- BS.readFile (dir </> "crash_state.txt")
  _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
  pure (ec, ph, st)

prop_stateLine :: Property
prop_stateLine = forAll (listOf (choose (' ', '~'))) $ \s ->
  let out = renderStateLine s
      n = min (crashStateBytes - 1) (length s)
  in cover 5 (length s >= crashStateBytes) "truncated" $ counterexample (show (s, out)) $
       BS.length out == crashStateBytes
    && BS.last out == 10
    && BS.take n out == BS8.pack (take n s)
    && BS.all (== 32) (BS.take (crashStateBytes - 1 - n) (BS.drop n out))

check :: String -> Bool -> String -> IO Bool
check label ok detail = do
  putStrLn ("[CRASHMAP-SELFTEST] " ++ (if ok then "PASS " else "FAIL ") ++ label ++ " " ++ detail)
  pure ok

parent :: IO ()
parent = do
  qc <- quickCheckWithResult stdArgs { maxSuccess = 2000 } prop_stateLine
  okQC <- check "renderStateLine 64 B / pad / truncate" (isSuccess qc) ""
  (ecD, phD, stD) <- runArm "--child-death"
  okD <- check "death arm: last phase + short line after TerminateProcess"
           (ecD == ExitFailure 3 && phD == BS.singleton 201 && stD == renderStateLine shortLine)
           ("exit=" ++ show ecD ++ " phase=" ++ show (BS.unpack phD) ++ " state=" ++ show stD)
  (ecN, phN, stN) <- runArm "--child-early"
  okN <- check "negative control: map then die leaves [0] + 64 zero bytes"
           (ecN == ExitFailure 3 && phN == BS.singleton 0 && stN == BS.replicate crashStateBytes 0)
           ("exit=" ++ show ecN ++ " phase=" ++ show (BS.unpack phN) ++ " stateLen=" ++ show (BS.length stN))
  if okQC && okD && okN
    then putStrLn "crashmap-selftest: PASS" >> exitSuccess
    else putStrLn "crashmap-selftest: FAIL" >> exitFailure

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  case args of
    ["--child-death", dir] -> child False dir
    ["--child-early", dir] -> child True dir
    _                      -> parent
