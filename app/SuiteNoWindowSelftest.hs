{-# LANGUAGE CPP #-}
-- | suite-nowindow-selftest -- [SUITE-NOWIN] the OpenSuite menu's console:false spawn (Viewer.ReplayProcess's
-- spawnNoWindow, used by Viewer.Suite.Run for those rows and for Refresh).
--
-- Q (any OS): 'windowsCommandLine' round-trips: 4000 generated argv lists (spaces, tabs, double quotes, runs of
--   backslashes, empty strings) split back to the same list under the C runtime's rules (a reference splitter
--   written here). Its NEG is planted in every run: plain 'unwords' must fail the same check.
-- S (Windows): a probe script started through spawnNoWindow, exactly as a console:false row starts, from a folder
--   whose path has a space in it. PASS needs all of: the script ran (it wrote its marker file); the exit code came
--   back through getNoWindowExitCode (the script exits 7); its console has no visible window (GetConsoleWindow is
--   zero or IsWindowVisible is false; the marker also records which, for the log).
-- NEG (--neg-detached): the same probe started the OLD way (Viewer.ReplayProcess.createProcess with
--   detach_console = True, the flags Run.hs used for console:false rows): it must FAIL (on the 12-15 button run a
--   detached powershell.exe exited 0 and ran nothing).
-- Exit 0 = PASS. Needs powershell.exe (every Windows box has it). About 5 s (Add-Type in the probe).
module Main (main) where

import Data.Bits (shiftR, xor, (.&.))
import Data.Word (Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, stdout)

import Viewer.ReplayProcess (windowsCommandLine)
#if defined(mingw32_HOST_OS)
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM, unless)
import Data.List (isInfixOf)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))

import Viewer.ReplayProcess
  ( CreateProcess (..), createProcess, getNoWindowExitCode, getProcessExitCode, proc, spawnNoWindow )
#endif

main :: IO ()
main = do
  args <- getArgs
  let neg = "--neg-detached" `elem` args
  (qOk, qLine) <- quotingCheck
  putStrLn qLine
  sOk <- if "--quoting-only" `elem` args then pure True else spawnCheck neg
  hFlush stdout
  if qOk && sOk
    then putStrLn "suite-nowindow-selftest: PASS" >> exitSuccess
    else putStrLn ("suite-nowindow-selftest: FAIL" ++ (if neg then " (NEG detached)" else "")) >> exitFailure

------------------------------------------------------------------------------------------------------------
-- Q: the command line

-- | The C runtime's split of everything after the program name (the 2008+ rules: 2n backslashes + quote = n
-- backslashes and a quote toggle; 2n+1 backslashes + quote = n backslashes and a literal quote; "" inside quotes = a
-- literal quote). Reference only: written from the published rules, not from the code under test.
crtSplit :: String -> [String]
crtSplit = start
  where
    start s = case dropWhile (`elem` " \t") s of
      [] -> []
      s' -> arg False "" s'
    arg q acc s = case s of
      [] -> [reverse acc]
      c : rest
        | c `elem` " \t" && not q -> reverse acc : start rest
        | c == '\\' ->
            let (bs, after) = span (== '\\') s
                n = length bs
            in case after of
                 '"' : r2
                   | even n -> quoteChar q (replicate (n `div` 2) '\\' ++ acc) r2
                   | otherwise -> arg q ('"' : replicate (n `div` 2) '\\' ++ acc) r2
                 _ -> arg q (bs ++ acc) after
        | c == '"' -> quoteChar q acc rest
        | otherwise -> arg q (c : acc) rest
    quoteChar q acc rest
      | q, '"' : r3 <- rest = arg True ('"' : acc) r3   -- "" inside quotes: a literal quote, still quoted
      | otherwise = arg (not q) acc rest

-- | The split of a whole line whose first token is a plain program name.
roundTrips :: ([String] -> String) -> [String] -> Bool
roundTrips render xs = crtSplit (drop (length "prog ") (render ("prog" : xs))) == xs

quotingCheck :: IO (Bool, String)
quotingCheck = do
  let cases = take 4000 (argvs 0x9E3779B97F4A7C15)
      named = [[""], ["a b"], ["a\"b"], ["a\\"], ["a\\\\\"b"], ["C:\\Program Files\\x\\"], ["-File", "C:\\a b\\c.ps1"]]
      bad = [c | c <- named ++ cases, not (roundTrips windowsCommandLine c)]
      negFired = any (not . roundTrips unwords) (named ++ cases)
      ok = null bad && negFired
  pure (ok, "[SUITE-NOWIN] Q quoting " ++ (if null bad then "ok" else "BAD " ++ show (take 3 bad))
              ++ " cases=" ++ show (length named + length cases)
              ++ " NEG(unwords)=" ++ (if negFired then "FIRED" else "DID-NOT-FIRE"))

-- | Deterministic argv lists from a splitmix-style generator (no random package).
argvs :: Word64 -> [[String]]
argvs seed0 = go seed0
  where
    go s = let (n, s1) = pick 5 s
               (xs, s2) = strings n s1
           in xs : go s2
    strings :: Int -> Word64 -> ([String], Word64)
    strings 0 s = ([], s)
    strings k s = let (len, s1) = pick 9 s
                      (str, s2) = chars len s1
                      (rest, s3) = strings (k - 1) s2
                  in (str : rest, s3)
    chars :: Int -> Word64 -> (String, Word64)
    chars 0 s = ("", s)
    chars k s = let (i, s1) = pick (length alphabet) s
                    (rest, s2) = chars (k - 1) s1
                in (alphabet !! i : rest, s2)
    alphabet = "ab \t\"\\\\\\-:.\x00e9"
    pick :: Int -> Word64 -> (Int, Word64)
    pick m s = let s' = s + 0x9E3779B97F4A7C15
                   z1 = (s' `xor` (s' `shiftR` 30)) * 0xBF58476D1CE4E5B9
                   z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
                   z = z2 `xor` (z2 `shiftR` 31)
               in (fromIntegral (z .&. 0x7FFFFFFF) `mod` m, s')

------------------------------------------------------------------------------------------------------------
-- S: the spawn

spawnCheck :: Bool -> IO Bool
#if defined(mingw32_HOST_OS)
spawnCheck neg = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "suite nowindow selftest"       -- a space: the argv goes through windowsCommandLine
      script = dir </> "probe.ps1"
      marker = dir </> "ran.txt"
  _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
  createDirectoryIfMissing True dir
  writeFile script probeScript
  let argv = ["-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File", script, "-Out", marker]
  poll <- if neg
    then do
      (_, _, _, ph) <- createProcess (proc "powershell.exe" argv) { cwd = Just dir, detach_console = True }
      pure (getProcessExitCode ph)
    else do
      nw <- spawnNoWindow (Just dir) "powershell.exe" argv
      pure (getNoWindowExitCode nw)
  code <- waitFor 600 poll                          -- 600 x 100 ms
  ran <- doesFileExist marker
  body <- if ran then readFile marker else pure ""
  let checks =
        [ ("exit came back", code /= Nothing)
        , ("exit code 7", code == Just (ExitFailure 7))
        , ("script ran", ran && "ran" `isInfixOf` body)
        , ("no visible console window", "visible=0" `isInfixOf` body) ]
  rs <- forM checks $ \(name, ok) -> do
    putStrLn ("[SUITE-NOWIN] S " ++ name ++ ": " ++ (if ok then "ok" else "FAIL"))
    pure ok
  putStrLn ("[SUITE-NOWIN] S mode=" ++ (if neg then "detached (NEG)" else "no-window") ++ " exit=" ++ show code
            ++ " marker=" ++ show (filter (/= '\r') (takeWhile (/= '\n') body)))
  unless neg $ do
    _ <- try (removeDirectoryRecursive dir) :: IO (Either SomeException ())
    pure ()
  pure (and rs)
  where
    waitFor :: Int -> IO (Maybe ExitCode) -> IO (Maybe ExitCode)
    waitFor 0 poll = poll
    waitFor k poll = poll >>= maybe (threadDelay 100000 >> waitFor (k - 1) poll) (pure . Just)

-- | The probe: what a console:false row's script can see of its own console, written to -Out, then exit 7.
probeScript :: String
probeScript = unlines
  [ "param([string]$Out)"
  , "$c = 0; $v = 0"
  , "try {"
  , "  Add-Type -Namespace SuiteNoWin -Name Probe -MemberDefinition '[DllImport(\"kernel32.dll\")] public static extern System.IntPtr GetConsoleWindow(); [DllImport(\"user32.dll\")] public static extern bool IsWindowVisible(System.IntPtr h);'"
  , "  $h = [SuiteNoWin.Probe]::GetConsoleWindow()"
  , "  if ($h -ne [IntPtr]::Zero) { $c = 1; if ([SuiteNoWin.Probe]::IsWindowVisible($h)) { $v = 1 } }"
  , "} catch { }"
  , "[IO.File]::WriteAllText($Out, ('ran console=' + $c + ' visible=' + $v))"
  , "exit 7" ]
#else
spawnCheck _ = do
  putStrLn "[SUITE-NOWIN] S needs Windows (CREATE_NO_WINDOW); run with --quoting-only here"
  pure False
#endif
