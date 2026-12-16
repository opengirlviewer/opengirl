{-# LANGUAGE ScopedTypeVariables #-}
-- | config-watch-selftest -- [CONFIG-WATCH] oracle (lane-HP 2026-11-05, FRZ C commit 3; Envy [87dc11] spec).
--
-- The real Viewer.ConfigWatch with a 30 s hold injected INSIDE the stat (the StatAction is exactly where a held
-- metadata query on a stalled volume sits):
--   1. POS: while the watcher is held, 'watchLatest' -- the only thing the camera-wall / graphics ticks call on
--      hs-render -- returns in < 5 ms per call from a bound thread, and keeps returning the last good content.
--   2. After the hold the watcher posts the new content within ~3 s.
--   3. A half-written file (invalid JSON, new stamp) is NOT posted; the next valid save is.
--   4. The posted bytes decode to the values the tick reads.
--   5. NEG: the opt-out (inline on the caller = the old tick's stat) holds >= 30 s. Fails if NEG does not fire.
--   6. (Envy [ecd553] READ) a flush while the watcher is held: after the flush's write + re-stamp + own post, the
--      tick's real decision ('reloadDecision') does NOT reload the previous content. NEG: the same flush without the
--      own post DOES pick the previous content (the snap-back), so the case discriminates.
--   7. (deterministic: an inline watch, the stat gated on an MVar) a poll whose view predates a flush must not
--      replace the flush's own post (the generation guard). NEG: the same with the guard off (constructor arg,
--      'newConfigWatchGuarded'; production is always on) returns the stale stamp.
--   8. The pure decision on the flush's failed-stat path: own stamp kept (s0) with (s0, v1) posted = no reload;
--      a Nothing own stamp would reload v1.
--   9. [CFG-STAT] (lane-HPSCENE 2026-12-13) SafeFile's safe stat equals directory's EXACTLY: closed file, writer
--      handle still open, missing file. NEG: the wrong field (access time set 1 h away) differs.
--  10. [CFG-STAT] 'defaultStat' takes the SAFE route: on a path past 260 characters directory answers, the safe route
--      does not; defaultStat must not. FAILS if this box cannot tell the routes apart (precondition check).
-- (The ticks themselves live in modules that import the engine FFI, so this standalone selftest drives the
-- watch API they call: CameraWall.hs / GraphicsPrefs.hs tick = @getConfigWatch >>= watchLatest@ + a pure decode.)
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO, forkOS, threadDelay, ThreadId)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import Control.Monad (forM, when)
import Data.Aeson (encode, eitherDecodeStrict')
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.Time.Clock (addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getCurrentDirectory, removeDirectoryRecursive)
import qualified System.Directory as D
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (BufferMode(..), IOMode(..), hClose, hFlush, hSetBuffering, openBinaryFile, stdout)
import Viewer.Config
import Viewer.ConfigWatch
import qualified Viewer.SafeFile as SF

holdUs :: Int
holdUs = 30 * 1000000

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  root <- (</> "cfgwatch_selftest") <$> getCurrentDirectory
  ex <- doesDirectoryExist root
  when ex (removeDirectoryRecursive root)
  createDirectoryIfMissing True root
  results <- newIORef ([] :: [(String, Bool)])
  let check name ok detail = do
        putStrLn ("[CFGWATCH-SELFTEST] " ++ (if ok then "PASS " else "FAIL ") ++ name ++ " :: " ++ detail)
        modifyIORef' results ((name, ok) :)
      path = root </> "viewer_config.json"
      cfgDD n = defaultConfig { vcGraphics = (vcGraphics defaultConfig) { gcDrawDistance = n } }
      bytesOf c = BL.toStrict (encode c)
      v1 = bytesOf (cfgDD 64)
      v2 = bytesOf (cfgDD 77)
      v3 = bytesOf (cfgDD 99)
      save bs = BS.writeFile path bs
      latestBytes w = fmap snd <$> watchLatest w

  -- A stat that holds 30 s ONCE when its own flag is armed (then answers truthfully). One flag per watch: the async
  -- watcher keeps polling during the NEG and must not take the NEG's hold.
  armed <- newIORef False
  armedN <- newIORef False
  let heldStatOn flag us p = do
        a <- atomicModifyIORef' flag (\x -> (False, x))
        when a (threadDelay us)
        defaultStat p
      heldStat = heldStatOn armed holdUs
      verName b | b == v1 = "v1" | b == v2 = "v2" | b == v3 = "v3" | otherwise = "other"
      descr d = case d of { Nothing -> "no reload"; Just (_, b) -> "reload " ++ verName b }

  -- ===== cases 1-2: the async watch (the default) =====
  save v1
  w <- newConfigWatchWith True path heldStat
  got1 <- waitFor 5000 ((== Just v1) <$> latestBytes w)
  check "first-poll-posts" got1 "the watcher posted the file's content within 5 s"
  writeIORef armed True
  threadDelay 1500000                     -- the watcher's next poll is now inside the 30 s hold
  tArm <- getMonotonicTimeNSec
  save v2                                 -- a new stamp the held watcher cannot see yet
  (callUs, seen) <- onThread forkOS $ fmap unzip $ forM [1 .. 10 :: Int] $ \_ -> do
    s <- getMonotonicTimeNSec
    b <- latestBytes w
    e <- getMonotonicTimeNSec
    threadDelay 1000000
    pure (fromIntegral ((e - s) `div` 1000) :: Int, b)
  check "tick-path-nonblocking" (all (< 5000) callUs)
    ("watchLatest per-call ms=" ++ showMs callUs ++ " (bound thread; bar < 5 ms; stat held 30 s)")
  check "held-watch-keeps-last-good" (all (== Just v1) seen) "every call during the hold returned the last good content"
  got2 <- waitFor (31000 + 4000) ((== Just v2) <$> latestBytes w)
  tGot <- getMonotonicTimeNSec
  check "posts-new-content-after-hold" got2
    ("new content posted " ++ show ((tGot - tArm) `div` 1000000) ++ " ms after the hold began (hold 30000 ms)")

  -- ===== case 3: a half-written save is not posted; the next valid one is =====
  threadDelay 1100000
  save (BS.take 20 v3)                    -- invalid JSON with a new stamp (an editor mid-save)
  threadDelay 2500000
  half <- latestBytes w
  check "half-written-not-posted" (half == Just v2) "invalid JSON left the last good content in place"
  threadDelay 1100000
  save v3
  got3 <- waitFor 3000 ((== Just v3) <$> latestBytes w)
  check "valid-save-posted" got3 "the next valid save was posted within 3 s"

  -- ===== case 4: the tick's decode of the posted bytes =====
  b3 <- latestBytes w
  let dd = case b3 of
        Just bs -> either (const Nothing) (Just . gcDrawDistance . vcGraphics) (eitherDecodeStrict' bs :: Either String ViewerConfig)
        Nothing -> Nothing
  check "tick-decode-of-posted" (dd == Just 99) ("gcDrawDistance from the posted bytes = " ++ show dd)

  -- ===== case 5: NEG = the opt-out (inline on the caller = the old tick's stat), same 30 s hold =====
  wN <- newConfigWatchWith False path (heldStatOn armedN holdUs)
  writeIORef armedN True
  negUs <- onThread forkOS $ do
    s <- getMonotonicTimeNSec
    _ <- watchLatest wN
    e <- getMonotonicTimeNSec
    pure [fromIntegral ((e - s) `div` 1000) :: Int]
  check "NEG-inline-holds-30s" (all (>= holdUs) negUs)
    ("inline watchLatest ms=" ++ showMs negUs ++ " (must be >= 30000: the old path holds)")

  -- ===== case 6 (READ delta): a flush while the watcher is held (it still has the previous content) =====
  let dirOf n = root </> n
      cfgIn n = dirOf n </> "viewer_config.json"
      shortHold = 5 * 1000000
      flushLike p bytes = BS.writeFile p bytes >> defaultStat p   -- the flush's write + its re-stamp (stampRef := s1)
  mapM_ (createDirectoryIfMissing True . dirOf) ["c6", "c6n", "c7", "c7n"]
  armed6 <- newIORef False
  armed6n <- newIORef False
  -- (a) the fix: the flush posts its own write
  BS.writeFile (cfgIn "c6") v1
  w6 <- newConfigWatchWith True (cfgIn "c6") (heldStatOn armed6 shortHold)
  ok6 <- waitFor 5000 ((== Just v1) <$> latestBytes w6)
  writeIORef armed6 True
  threadDelay 1500000                                   -- the watcher's poll is held; it still holds (s0, v1)
  s1 <- flushLike (cfgIn "c6") v2
  mapM_ (\s -> watchPostOwn w6 s (cfgDD 77)) s1
  d6 <- reloadDecision s1 <$> watchLatest w6
  check "flush-own-post-no-snapback" (ok6 && s1 /= Nothing && descr d6 == "no reload")
    ("tick decision right after the flush = " ++ descr d6 ++ " (must be no reload: v1 would snap the edit back)")
  -- (b) NEG: the same flush WITHOUT the own post (commit 3 as first sent)
  BS.writeFile (cfgIn "c6n") v1
  w6n <- newConfigWatchWith True (cfgIn "c6n") (heldStatOn armed6n shortHold)
  ok6n <- waitFor 5000 ((== Just v1) <$> latestBytes w6n)
  writeIORef armed6n True
  threadDelay 1500000
  s1n <- flushLike (cfgIn "c6n") v2
  d6n <- reloadDecision s1n <$> watchLatest w6n
  check "NEG-no-own-post-snaps-back" (ok6n && descr d6n == "reload v1")
    ("tick decision without the own post = " ++ descr d6n ++ " (must be reload v1: the defect, so case 6 discriminates)")

  -- ===== case 7 (deterministic): a poll that began before the flush must not replace the flush's own post =====
  -- An INLINE watch (no thread: watchLatest polls on the calling thread) whose stat is gated on an MVar. Thread A's
  -- poll reads its generation, then blocks in the stat; main flushes + own-posts; then the gate answers a STALE
  -- stamp, A reads the file (v2) and tries to post. A's return value is what the guard decided.
  let epoch = posixSecondsToUTCTime 0
      runCase7 guardOn dirName = do
        BS.writeFile (cfgIn dirName) v1
        entered <- newEmptyMVar
        gate <- newEmptyMVar
        let gatedStat p = do
              putMVar entered ()
              ans <- takeMVar gate
              case ans of { Nothing -> defaultStat p; Just st -> pure st }
        w7 <- newConfigWatchGuarded guardOn False (cfgIn dirName) gatedStat
        setup <- newEmptyMVar
        _ <- forkIO (watchLatest w7 >>= putMVar setup)
        takeMVar entered >> putMVar gate Nothing             -- one truthful poll: (s0, v1)
        l0 <- takeMVar setup
        resA <- newEmptyMVar
        _ <- forkIO (watchLatest w7 >>= putMVar resA)        -- thread A
        takeMVar entered                                     -- A is inside its stat: its view predates the flush
        threadDelay 100000                                   -- a distinct mtime (Windows file times tick ~15 ms)
        s1 <- flushLike (cfgIn dirName) v2
        mapM_ (\s -> watchPostOwn w7 s (cfgDD 77)) s1
        putMVar gate (Just (Just epoch))                     -- A's stat answers a stale stamp; A reads + tries to post
        lA <- takeMVar resA
        pure (fmap snd l0 == Just v1 && s1 /= Nothing, s1, lA)
      stampName s l = case l of
        Just (t, _) | Just t == s -> "the flush's stamp"
                    | t == epoch -> "the STALE stamp"
        _ -> "other"
  (ok7, s7, l7) <- runCase7 True "c7"
  check "stale-watcher-post-dropped" (ok7 && fmap fst l7 == s7 && fmap snd l7 == Just v2)
    ("guard ON: A returned " ++ stampName s7 l7 ++ " + " ++ maybe "none" (verName . snd) l7 ++ " (must keep the flush's post)")
  (ok7n, s7n, l7n) <- runCase7 False "c7n"
  check "NEG-unguarded-stale-post-wins" (ok7n && fmap fst l7n == Just epoch && fmap snd l7n == Just v2)
    ("guard OFF: A returned " ++ stampName s7n l7n ++ " + " ++ maybe "none" (verName . snd) l7n
       ++ " (must be the stale stamp: the guard is what case 7 measures)")

  -- ===== case 8: the pure decision on the flush's failed-stat path (Envy READ (3)) =====
  -- A flush whose post-write stat fails now leaves the tick's stamp as it was (s0). With the posted (s0, v1) that is
  -- NO reload. A Nothing stamp (the delta's old behaviour) would reload v1 = the snap-back.
  let t0 = posixSecondsToUTCTime 1000
  check "decision-kept-stamp-no-reload" (descr (reloadDecision (Just t0) (Just (t0, v1))) == "no reload")
    ("own = s0, latest = (s0, v1) -> " ++ descr (reloadDecision (Just t0) (Just (t0, v1))))
  check "decision-nothing-stamp-would-reload" (descr (reloadDecision Nothing (Just (t0, v1))) == "reload v1")
    ("own = Nothing, latest = (s0, v1) -> " ++ descr (reloadDecision Nothing (Just (t0, v1)))
       ++ " (why the flush must not store Nothing)")

  -- ===== case 9 [CFG-STAT] (J5 trap 4): SafeFile's safe stat = directory's, EXACTLY (lane-HPSCENE 2026-12-13) =====
  -- The tick's own stamp and the watcher's post must compare equal ('reloadDecision'), and a revert or a mixed build
  -- must not turn every poll into a reload. Closed file, a file whose writer still holds it open, a missing file.
  -- NEG: the wrong field of the same record (access time, set 1 h away) differs, so the equality check can fail.
  let p9 = root </> "stamp9.json"
      oldStat p = either (\(_ :: SomeException) -> Nothing) Just <$> try (D.getModificationTime p)
  BS.writeFile p9 v1
  o9 <- oldStat p9
  n9 <- SF.getModificationTimeM SF.New p9
  check "stat-equal-closed" (o9 /= Nothing && o9 == n9) ("directory = " ++ show o9 ++ ", safe = " ++ show n9)
  h9 <- openBinaryFile (root </> "stamp9open.json") WriteMode
  BS.hPut h9 v2 >> hFlush h9
  threadDelay 50000
  BS.hPut h9 v3 >> hFlush h9
  o9h <- oldStat (root </> "stamp9open.json")
  n9h <- SF.getModificationTimeM SF.New (root </> "stamp9open.json")
  hClose h9
  check "stat-equal-writer-open" (o9h /= Nothing && o9h == n9h)
    ("writer handle open: directory = " ++ show o9h ++ ", safe = " ++ show n9h)
  o9m <- oldStat (root </> "absent9.json")
  n9m <- SF.getModificationTimeM SF.New (root </> "absent9.json")
  check "stat-missing-nothing" (o9m == Nothing && n9m == Nothing) ("directory = " ++ show o9m ++ ", safe = " ++ show n9m)
  case o9 of
    Just t -> D.setAccessTime p9 (addUTCTime 3600 t)
    Nothing -> pure ()
  a9 <- SF.getAccessTimeM SF.New p9
  check "stat-NEG-wrong-field-differs" (a9 /= Nothing && a9 /= o9)
    ("access time " ++ show a9 ++ " vs directory's modification time " ++ show o9 ++ " (must differ)")

  -- ===== case 10 [CFG-STAT] (J5 trap 6): the production stat runs the SAFE route, not directory's =====
  -- No in-process way is known to make GetFileAttributesExW itself block, so no GC-wait oracle can tell a safe import
  -- from an unsafe one here; this case proves WHICH ROUTE 'defaultStat' takes, by the one behaviour only directory's
  -- route has: a resolved path past 260 characters (directory adds the \\?\ prefix, SafeFile does not).
  -- Precondition (else the case cannot discriminate on this box and FAILS saying so): directory answers Just, the
  -- safe route Nothing. Then 'defaultStat' must answer Nothing. A revert of defaultStat to directory's call fails it.
  let deep = foldl (</>) root (replicate 5 (replicate 60 'd'))
      p10 = deep </> "viewer_config.json"
  D.createDirectoryIfMissing True deep
  -- The fixture is written through an explicit \\?\ path: directory's copyFile makes its temp file on the bare path,
  -- which a box that is not long-path-aware refuses past 260 characters (BoxName 2026-12-13: uncaught "CreateFile ...
  -- .copyFile-<uuid>.tmp: does not exist"). A fixture that cannot be written = FAIL with the reason, never a crash.
  fx <- try (BS.readFile p9 >>= BS.writeFile ("\\\\?\\" ++ p10))
  case fx of
    Left (e :: SomeException) -> check "route-fixture-written" False ("could not write the long-path fixture: " ++ show e)
    Right () -> pure ()
  o10 <- oldStat p10
  n10 <- SF.getModificationTimeM SF.New p10
  check "route-precondition-discriminates" (o10 /= Nothing && n10 == Nothing)
    ("path length " ++ show (length p10) ++ ": directory = " ++ show o10 ++ ", safe route = " ++ show n10
       ++ " (Just / Nothing needed, else this box cannot tell the routes apart)")
  d10 <- defaultStat p10
  check "route-defaultStat-is-safe" (d10 == Nothing && o10 /= Nothing)
    ("defaultStat = " ++ show d10 ++ " (directory's route would answer " ++ show o10 ++ ")")

  rs <- readIORef results
  let failed = [ n | (n, False) <- rs ]
  if null failed
    then do
      putStrLn ("[CFGWATCH-SELFTEST] PASS (" ++ show (length rs) ++ " checks; NEG fired)")
      removeDirectoryRecursive root
      exitSuccess
    else do
      putStrLn ("[CFGWATCH-SELFTEST] FAIL: " ++ unwords (reverse failed) ++ " (files kept in " ++ root ++ ")")
      exitFailure

onThread :: (IO () -> IO ThreadId) -> IO a -> IO a
onThread fork act = do
  mv <- newEmptyMVar
  _ <- fork (act >>= putMVar mv)
  takeMVar mv

-- | Poll a condition every 100 ms for at most @ms@.
waitFor :: Int -> IO Bool -> IO Bool
waitFor ms cond = do
  t0 <- getMonotonicTimeNSec
  let go = do
        ok <- cond
        now <- getMonotonicTimeNSec
        if ok then pure True
          else if now - t0 >= fromIntegral ms * 1000000 then pure False
          else threadDelay 100000 >> go
  go

showMs :: [Int] -> String
showMs = show . map (\us -> fromIntegral (us `div` 10) / 100 :: Double)
