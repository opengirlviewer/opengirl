{-# LANGUAGE ScopedTypeVariables #-}
-- | small-file-writer-selftest -- [SMALLFILE-WRITER] oracle (lane-HP 2026-11-05; Envy [4780ce] spec + review (c)).
--
-- The real Viewer.SmallFileWriter with a 30 s sleep injected INSIDE the write action (the hook wraps the disk action
-- exactly where a held NtWriteFile sits):
--   1. POS: the calls the UDP-thread sites make (chat / IM log appends) return in < 5 ms from a plain forkIO thread,
--      and the hs-render calls (tp_diag append, HUD .bin save, a whole-file save) return in < 5 ms from a bound thread.
--   2. read-through: a reader of a path with a queued save sees the NEWEST queued content.
--   3. drain-before-spawn: a 1 s final drain while the writer is held TIMES OUT, names every queued path (lines per
--      append path, every whole-file save) and the one job in flight; after the held write returns, NOTHING queued is
--      on disk (only the in-flight line landed), a write after the seal is refused, and the counters reconcile.
--   4. NEG: the same calls with the opt-out (inline = the old synchronous path) hold >= 30 s. Fails if NEG does not fire.
--   5. coalescing + an un-held final drain: 100 saves of one path -> 1 write + 99 superseded, drain OK, reconciled.
-- Also checks the bytes: the in-flight chat line is UTF-8 (the emoji's F0 9F 98 80) with a CRLF line end.
-- [CONFIG-OWNER] (lane-HP 2026-11-06, ALPHA MUST; Envy [769606] conditions 1 + 3):
--   7. a camera-wall key and a graphics key changed in the same frame, every write held: the file keeps BOTH.
--      NEG: the old read-modify-write with only its write moved to this writer loses the camera key.
--   8. every converted hs-render producer (R1/R2 configUpdate, R3/R4 swReplaceBytes of an encoded section, R5
--      swReplaceBytesVia) returns in < 1 ms from a bound thread with every write held 5 s; R5's read-through.
--      NEG: the same producer on the opt-out (inline, the old synchronous write) holds >= 5 s.
--   9. the hot-reload classification: a held own write landing after a newer edit is NOT reloaded (NEG: the stamp
--      rule alone would reload it); an external edit is adopted once and the other tick gets the owner's config,
--      not the stale file (NEG: the post's own bytes); end to end with the real config-watch thread.
-- (The flushes live in modules that import the engine FFI, so this drives what they call: Viewer.ConfigOwner.)
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO, forkOS, threadDelay, ThreadId)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, forM_, when, unless)
import Data.Aeson (encode, eitherDecodeStrict')
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as LBC
import Data.IORef
import Data.List (sort)
import Data.Maybe (isNothing)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, removeDirectoryRecursive)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (BufferMode(..), hSetBuffering, readFile', stdout)
import System.Mem (performGC)
import Viewer.Config
import Viewer.ConfigOwner
import Viewer.ConfigWatch
import Viewer.SmallFileWriter

holdUs :: Int
holdUs = 30 * 1000000

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  root <- (</> "sfw_selftest") <$> getCurrentDirectory
  ex <- doesDirectoryExist root
  when ex (removeDirectoryRecursive root)
  createDirectoryIfMissing True root
  results <- newIORef ([] :: [(String, Bool)])
  let check name ok detail = do
        putStrLn ("[SFW-SELFTEST] " ++ (if ok then "PASS " else "FAIL ") ++ name ++ " :: " ++ detail)
        modifyIORef' results ((name, ok) :)
      f = (root </>)
      chatP = f "chat_2026-11-06.log"
      imP   = f "im_Someone_2026-11-06.log"
      tpP   = f "tp_diag.log"
      hudP  = f ("hudcache" </> "agent" </> "0123456789abcdef.bin")
      layP  = f ("layouts" </> "mine.layout")
      drainP = f "drain.log"
      saves = map f ["preferences.txt", "dock_layout.txt", "gui_state.txt"]
      sealP = f "after_seal.log"
      negP  = f "neg.log"

  -- ===== cases 1-3: a writer whose every write action sleeps 30 s first =====
  t0 <- getMonotonicTimeNSec
  let hook1 _ act = threadDelay holdUs >> act
  w1 <- newWriterWith True hook1
  installWriter w1
  udpUs <- onThread forkIO $ timeEach
    [ swAppend chatP EncUtf8 (T.pack "[21:00] Greeter: hi \x1F600\n")    -- the writer takes this one: in flight
    , swAppend chatP EncUtf8 (T.pack "[21:00] Greeter: welcome\n")
    , swAppend imP EncUtf8 (T.pack "[21:00] Someone: hey\n") ]
  (rUs, rt) <- onThread forkOS $ do
    us <- timeEach
      [ swAppend tpP EncLocale (T.pack "[LOGOUT] 1-free\n")
      , swReplaceBytes hudP MkDir (LBC.pack (replicate 4000 'h'))
      , swReplace layP EncLocale MkDir (T.pack "Slot.0=v1\n")
      , swReplace layP EncLocale MkDir (T.pack "Slot.0=v2\n") ]
    p <- swPending layP
    pure (us, case p of { PendingText _ t -> T.unpack t; _ -> "<not pending>" })
  check "udp-path-nonblocking" (all (< 5000) udpUs) ("per-call ms=" ++ showMs udpUs ++ " (bar < 5 ms; writer held 30 s)")
  check "hsrender-path-nonblocking" (all (< 5000) rUs) ("per-call ms=" ++ showMs rUs ++ " (bound thread; bar < 5 ms)")
  check "read-through-newest-pending" (rt == "Slot.0=v2\n") ("swPending " ++ layP ++ " = " ++ show rt)

  forM_ [1 .. 50 :: Int] $ \i -> swAppend drainP EncLocale (T.pack ("line " ++ show i ++ "\n"))
  forM_ saves $ \p -> swReplace p EncLocale NoMkDir (T.pack "x\n")
  threadDelay 200000   -- the writer has long taken the first chat line (it sits in the 30 s hold)
  rep <- swDrainFinalR 1000 "selftest-before-spawn"
  let expLines = 1 + 1 + 1 + 50                       -- chat line 2, the IM, tp_diag, drain.log (chat line 1 in flight)
      expFiles = sort (hudP : layP : saves)            -- the layout's v1 is superseded by v2: one path, named once
  check "drain-timed-out" (drTimedOut rep) ("drTimedOut=" ++ show (drTimedOut rep))
  check "drain-names-lost-lines" (drLostLines rep == expLines) ("lost lines=" ++ show (drLostLines rep) ++ " expected " ++ show expLines)
  check "drain-names-lost-files" (sort (drLostFiles rep) == expFiles) ("lost files=" ++ show (sort (drLostFiles rep)))
  check "drain-names-in-flight" (drInFlight rep == Just chatP) ("in-flight=" ++ show (drInFlight rep))
  check "drain-reconciled-at-timeout" (drReconciled rep) "built = written + dropped + lost + queued + in flight"
  swAppend sealP EncLocale (T.pack "must never be written\n")
  swReplace sealP EncLocale NoMkDir (T.pack "nor this\n")

  -- ===== case 4: NEG = the opt-out (inline on the caller, the old synchronous path), same 30 s hook =====
  wN <- newWriterWith False hook1
  installWriter wN
  negDone <- newEmptyMVar
  _ <- forkIO $ do
    us <- timeEach [swAppend negP EncUtf8 (T.pack "[21:00] Greeter: hi\n")]
    putMVar negDone us
  negBoundUs <- onThread forkOS $ timeEach [swAppend tpP EncLocale (T.pack "neg bound\n")]
  negUs <- takeMVar negDone
  check "NEG-inline-holds-30s" (all (>= holdUs) (negUs ++ negBoundUs))
    ("udp-thread ms=" ++ showMs negUs ++ " bound ms=" ++ showMs negBoundUs ++ " (must be >= 30000: the old path holds)")

  -- ===== case 3 continued: the held write has returned; check what reached the disk =====
  waitUntil (t0 + fromIntegral holdUs * 1000 + 1500000000)
  chatBytes <- BS.readFile chatP
  let crlf = BS.pack [13, 10]
      emoji = BS.pack [0xF0, 0x9F, 0x98, 0x80]
  check "in-flight-line-landed-utf8-crlf"
    (BS.count 10 chatBytes == 1 && crlf `BS.isSuffixOf` chatBytes && emoji `BS.isInfixOf` chatBytes)
    ("chat log bytes=" ++ show (BS.length chatBytes) ++ " lines=" ++ show (BS.count 10 chatBytes))
  absent <- mapM (\p -> (,) p <$> doesFileExist p) (imP : drainP : hudP : layP : sealP : saves)
  check "nothing-written-after-drain" (not (any snd absent))
    ("present after the seal: " ++ show [ p | (p, True) <- absent ])
  c1 <- swCountsOf w1
  let g k = maybe (-1) id (lookup k c1)
  check "sealed-refuses-and-reconciles"
    (g "aRefused" == 1 && g "fRefused" == 1 && g "aWritten" == 1 && g "aLost" == expLines
       && g "aBuilt" == g "aWritten" + g "aDropped" + g "aLost"
       && g "fBuilt" == g "fWritten" + g "fSuperseded" + g "fLost")
    (show c1)
  -- tp_diag.log: the NEG's inline line is the only one (the held writer's tp_diag line was discarded at the seal)
  tpTxt <- readFile' tpP
  check "tp-diag-only-neg-line" (lines tpTxt == ["neg bound"]) ("tp_diag.log = " ++ show tpTxt)

  -- ===== case 5: coalescing + an un-held final drain =====
  let gate = f "gate.txt"
      hook2 p act = when (p == gate) (threadDelay 2000000) >> act
  w2 <- newWriterWith True hook2
  installWriter w2
  swReplace gate EncLocale NoMkDir (T.pack "g\n")
  threadDelay 100000
  forM_ [0 .. 99 :: Int] $ \i -> swReplace (f "ui_frost.txt") EncLocale NoMkDir (T.pack (show i))
  swDelete (f "never_existed.txt")
  rep2 <- swDrainFinalR 10000 "selftest-ok"
  frost <- readFile' (f "ui_frost.txt")
  pend <- swPending (f "ui_frost.txt")
  c2 <- swCountsOf w2
  let g2 k = maybe (-1) id (lookup k c2)
  check "coalesce-100-saves-1-write"
    (frost == "99" && g2 "fWritten" == 3 && g2 "fSuperseded" == 99 && g2 "fLost" == 0
       && not (drTimedOut rep2) && drReconciled rep2 && isNotPending pend)
    ("ui_frost.txt=" ++ show frost ++ " " ++ show c2 ++ " timedOut=" ++ show (drTimedOut rep2)
       ++ " reconciled=" ++ show (drReconciled rep2))

  -- ===== case 6 (commit 2): the readers' read-through while every job waits behind a held one =====
  -- The helpers the readers call: loadLayoutPreset / loadPreferences / loadUi* -> swReadString,
  -- listLayoutPresets -> swListDir, deleteLayoutPreset -> swDeleteExisting; plus swSaveLines (every converted save)
  -- and swAppendBytes (the annotation JSONL).
  let gate3 = f "gate3.txt"
      lay2 = f "layouts2"
      aP = lay2 </> "a.layout"
      bP = lay2 </> "b.layout"
      cP = f "plain.txt"
      bakP = f "preferences_backup.txt"
      annP = f ("annotations" </> "x.jsonl")
      hook3 p act = when (p == gate3) (threadDelay 2000000) >> act
  createDirectoryIfMissing True lay2
  writeFile bP "B\n"                 -- on disk before the writer knows the path
  writeFile cP "plain\n"
  w3 <- newWriterWith True hook3
  installWriter w3
  swReplace gate3 EncLocale NoMkDir (T.pack "g\n")
  threadDelay 100000                 -- the gate is in flight (held 2 s); everything below queues behind it
  swReplace aP EncLocale MkDir (T.pack "A1\n")
  rA <- swReadString aP
  l1 <- sort <$> swListDir lay2
  swSaveLines bakP EncLocale NoMkDir $ \putL -> putL "DrawDistance=128" >> putL "BusyMode=False"
  rBak <- swReadString bakP
  rC <- swReadString cP
  dA <- swDeleteExisting aP
  rA2 <- swReadString aP
  dA2 <- swDeleteExisting aP
  dB <- swDeleteExisting bP
  l2 <- swListDir lay2
  dNone <- swDeleteExisting (lay2 </> "never.layout")
  swAppendBytes annP MkDir (LBC.pack "{\"k\":1}\n")
  check "reader-read-through-queued-save" (rA == Just "A1\n") ("swReadString a.layout = " ++ show rA)
  check "reader-listing-merges-queued-save" (l1 == ["a.layout", "b.layout"]) ("swListDir = " ++ show l1)
  check "reader-saveLines-pending" (rBak == Just "DrawDistance=128\nBusyMode=False\n") ("/importprefs read = " ++ show rBak)
  check "reader-disk-when-not-pending" (rC == Just "plain\n") ("swReadString plain.txt = " ++ show rC)
  check "reader-delete-queued-semantics"
    (dA && rA2 == Nothing && not dA2 && dB && null l2 && not dNone)
    ("delete a (queued save)=" ++ show dA ++ " then read=" ++ show rA2 ++ " delete again=" ++ show dA2
       ++ " delete b (disk)=" ++ show dB ++ " listing=" ++ show l2 ++ " delete missing=" ++ show dNone)
  rep3 <- swDrainFinalR 10000 "selftest-readers"
  aGone <- not <$> doesFileExist aP
  bGone <- not <$> doesFileExist bP
  bakBytes <- BS.readFile bakP
  annBytes <- BS.readFile annP
  c3 <- swCountsOf w3
  check "reader-final-disk-state"
    (not (drTimedOut rep3) && drReconciled rep3 && aGone && bGone
       && bakBytes == BS.pack (map (fromIntegral . fromEnum) "DrawDistance=128\r\nBusyMode=False\r\n")
       && annBytes == BS.pack (map (fromIntegral . fromEnum) "{\"k\":1}\n"))
    ("a gone=" ++ show aGone ++ " b gone=" ++ show bGone ++ " backup bytes=" ++ show bakBytes
       ++ " annotation bytes=" ++ show annBytes ++ " " ++ show c3)

  -- ===== case 7 [CONFIG-OWNER] (condition 1): a camera-wall key and a graphics key in ONE frame, writer held =====
  let gate7 = f "gate7.txt"
      cfgP  = f ("c7" </> "viewer_config.json")
      cfgPN = f ("c7n" </> "viewer_config.json")
      bytesOf c = BL.toStrict (encode c)
      decodeCfg bs = either (const Nothing) Just (eitherDecodeStrict' bs :: Either String ViewerConfig)
      camKey c = cfProbeRadius (vcCamera c)
      gfxKey c = gcDrawDistance (vcGraphics c)
      setCam c = c { vcCamera = (vcCamera c) { cfProbeRadius = 0.6 } }      -- the camera-wall flush's update
      setGfx c = c { vcGraphics = (vcGraphics c) { gcDrawDistance = 77 } }  -- the graphics flush's update
      hook7 p act = when (p == gate7) (threadDelay 2000000) >> act
  mapM_ (createDirectoryIfMissing True . f) ["c7", "c7n"]
  BS.writeFile cfgP (bytesOf defaultConfig)
  BS.writeFile cfgPN (bytesOf defaultConfig)
  w7 <- newWriterWith True hook7
  installWriter w7
  o7 <- newConfigOwner cfgP defaultConfig
  swReplace gate7 EncLocale NoMkDir (T.pack "g\n")
  threadDelay 100000                     -- the gate is in flight (held 2 s): both producers' writes queue behind it
  configUpdate o7 setCam
  configUpdate o7 setGfx
  -- NEG: what moving ONLY the write would do: each producer reads the disk (still the old file), sets its section,
  -- queues the whole file
  let rmwOverWriter g = do
        c <- loadConfigJSON cfgPN
        swReplaceBytes cfgPN MkDir (BL.fromStrict (bytesOf (g c)))
  rmwOverWriter setCam
  rmwOverWriter setGfx
  rep7 <- swDrainFinalR 10000 "selftest-config-owner"
  got  <- decodeCfg <$> BS.readFile cfgP
  gotN <- decodeCfg <$> BS.readFile cfgPN
  check "owner-both-keys-survive"
    (not (drTimedOut rep7) && drReconciled rep7 && fmap camKey got == Just 0.6 && fmap gfxKey got == Just 77)
    ("file after the hold: probeRadius=" ++ show (fmap camKey got) ++ " drawDistance=" ++ show (fmap gfxKey got)
       ++ " (must be 0.6 + 77)")
  check "NEG-rmw-over-writer-loses-update"
    (fmap camKey gotN == Just (cfProbeRadius defaultCameraConfig) && fmap gfxKey gotN == Just 77)
    ("write-only move: probeRadius=" ++ show (fmap camKey gotN) ++ " drawDistance=" ++ show (fmap gfxKey gotN)
       ++ " (must have lost 0.6: the defect, so case 7 discriminates)")

  -- ===== case 8 [CONFIG-OWNER] (condition 3): every converted hs-render producer with the writer held =====
  let hold8 = 5 * 1000000
      hook8 _ act = threadDelay hold8 >> act
      p8 n = f ("c8" </> n)
      sectionBytes i = encode ((vcCamera defaultConfig) { cfBuffer = fromIntegral i / 100 })
  createDirectoryIfMissing True (f "c8")
  w8 <- newWriterWith True hook8
  installWriter w8
  o8 <- newConfigOwner (p8 "viewer_config.json") defaultConfig
  performGC
  us8 <- onThread forkOS $ fmap concat $ forM [1 .. 20 :: Int] $ \i -> timeEach
    [ configUpdate o8 (\c -> c { vcCamera = (vcCamera c) { cfProbeRadius = 0.3 + fromIntegral i / 100 } })   -- R1
    , configUpdate o8 (\c -> c { vcGraphics = (vcGraphics c) { gcDrawDistance = 64 + fromIntegral i } })     -- R2
    , swReplaceBytes (p8 "camera_default.json") NoMkDir (sectionBytes i)                                       -- R3
    , swReplaceBytes (p8 "avatar_prefs.json") NoMkDir (sectionBytes i)                                         -- R4
    , swReplaceBytesVia (p8 "ellie-providers.json") (p8 "ellie-providers.json.switching") (sectionBytes i) ]   -- R5
  r5 <- swReadBytes (p8 "ellie-providers.json")
  check "producers-under-1ms-writer-held" (all (< 1000) us8)
    ("max us=" ++ show (maximum us8) ++ " over " ++ show (length us8)
       ++ " calls (R1-R5 shapes x20, bound thread; bar < 1000 us; every write held 5 s)")
  check "via-read-through-newest" (r5 == Just (BL.toStrict (sectionBytes (20 :: Int))))
    ("swReadBytes ellie-providers.json = the 20th queued switch: " ++ show (r5 == Just (BL.toStrict (sectionBytes (20 :: Int)))))
  _ <- swDrainFinalR 1 "selftest-producers (seal; queued writes discarded)"
  wN8 <- newWriterWith False hook8
  installWriter wN8
  oN8 <- newConfigOwner (p8 "neg_viewer_config.json") defaultConfig
  negUs8 <- onThread forkOS $ timeEach [configUpdate oN8 setGfx]
  check "NEG-inline-producer-holds" (all (>= hold8) negUs8)
    ("inline configUpdate ms=" ++ showMs negUs8 ++ " (must be >= 5000: the old synchronous write holds)")

  -- ===== case 9 [CONFIG-OWNER]: the hot-reload classification =====
  let gate9 = f "gate9.txt"
      p9 = f ("c9" </> "viewer_config.json")
      hook9 p act = when (p == gate9) (threadDelay 2000000) >> act
      tOwn = posixSecondsToUTCTime 1000
      tExt = posixSecondsToUTCTime 2000
      tTick = posixSecondsToUTCTime 500             -- the tick's own stamp (startup)
      dd n c = c { vcGraphics = (vcGraphics c) { gcDrawDistance = n } }
  createDirectoryIfMissing True (f "c9")
  w9 <- newWriterWith True hook9
  installWriter w9
  o9 <- newConfigOwner p9 defaultConfig
  swReplace gate9 EncLocale NoMkDir (T.pack "g\n")
  threadDelay 100000
  configUpdate o9 (dd 10)                           -- W1 ...
  configUpdate o9 (dd 20)                           -- ... and W2, queued after it (the knobs are at 20)
  let w1 = bytesOf (dd 10 defaultConfig)
  a1 <- configObserve o9 (tOwn, w1)                 -- the watcher read W1 off the disk before W2 landed
  a1b <- configObserve o9 (tOwn, w1)                -- the other tick, same post
  check "own-write-post-no-reload" (isNothing a1 && isNothing a1b)
    ("held W1 landing after W2 was queued: " ++ (if isNothing a1 && isNothing a1b then "no reload (both ticks)" else "RELOADED"))
  check "NEG-stamp-rule-alone-reloads-W1" (fmap snd (reloadDecision (Just tTick) (Just (tOwn, w1))) == Just w1)
    "the tick's stamp rule without the owner reloads W1 (drawDistance 10 over 20): the snap-back case 9 guards"
  let ext = bytesOf (dd 99 defaultConfig)
  b1 <- configObserve o9 (tExt, ext)                -- the camera tick sees an external edit first
  configUpdate o9 (dd 55)                           -- a graphics flush after the adoption ...
  b2 <- configObserve o9 (tExt, ext)                -- ... then the graphics tick sees the same post
  check "external-edit-adopted" (fmap gfxKey b1 == Just 99)
    ("first tick: drawDistance=" ++ show (fmap gfxKey b1) ++ " (must be 99)")
  check "second-tick-gets-owner-config" (fmap gfxKey b2 == Just 55)
    ("second tick: drawDistance=" ++ show (fmap gfxKey b2) ++ " (must be 55, the flush after the edit)")
  check "NEG-post-bytes-would-snap-back" (fmap gfxKey (decodeCfg ext) == Just 99)
    "the old tick decoded the post itself: 99 over the flush's 55"
  rep9 <- swDrainFinalR 10000 "selftest-classify"
  disk9 <- decodeCfg <$> BS.readFile p9
  cur9 <- configCurrent o9
  check "disk-equals-owner-after-drain" (not (drTimedOut rep9) && fmap gfxKey disk9 == Just 55 && gfxKey cur9 == 55)
    ("disk drawDistance=" ++ show (fmap gfxKey disk9) ++ " owner=" ++ show (gfxKey cur9))
  -- end to end with the real config-watch thread: our landed write is not an edit; a hand edit is
  cw <- newConfigWatchWith True p9 defaultStat
  okPost <- waitFor 5000 ((== Just (bytesOf cur9)) . fmap snd <$> watchLatest cw)
  e1 <- maybe (pure (Just defaultConfig)) (configObserve o9) =<< watchLatest cw
  threadDelay 1100000                               -- a distinct mtime
  BS.writeFile p9 (bytesOf (dd 33 cur9))            -- an editor save
  okPost2 <- waitFor 5000 ((== Just (bytesOf (dd 33 cur9))) . fmap snd <$> watchLatest cw)
  e2 <- maybe (pure Nothing) (configObserve o9) =<< watchLatest cw
  check "watcher-own-write-not-reloaded" (okPost && isNothing e1)
    ("watcher posted our write=" ++ show okPost ++ "; classified " ++ (if isNothing e1 then "ours" else "EXTERNAL"))
  check "watcher-hand-edit-reloaded" (okPost2 && fmap gfxKey e2 == Just 33)
    ("watcher posted the hand edit=" ++ show okPost2 ++ "; reload drawDistance=" ++ show (fmap gfxKey e2))

  rs <- readIORef results
  let failed = [ n | (n, False) <- rs ]
  if null failed
    then do
      putStrLn ("[SFW-SELFTEST] PASS (" ++ show (length rs) ++ " checks; NEG fired)")
      removeDirectoryRecursive root
      exitSuccess
    else do
      putStrLn ("[SFW-SELFTEST] FAIL: " ++ unwords (reverse failed) ++ " (files kept in " ++ root ++ ")")
      exitFailure

isNotPending :: PendingRead -> Bool
isNotPending p = case p of { NotPending -> True; _ -> False }

onThread :: (IO () -> IO ThreadId) -> IO a -> IO a
onThread fork act = do
  mv <- newEmptyMVar
  _ <- fork (act >>= putMVar mv)
  takeMVar mv

-- | Microseconds per action.
timeEach :: [IO ()] -> IO [Int]
timeEach = mapM $ \a -> do
  s <- getMonotonicTimeNSec
  a
  e <- getMonotonicTimeNSec
  pure (fromIntegral ((e - s) `div` 1000))

showMs :: [Int] -> String
showMs = show . map (\us -> fromIntegral (us `div` 10) / 100 :: Double)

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

waitUntil :: Word64 -> IO ()
waitUntil tNs = do
  now <- getMonotonicTimeNSec
  unless (now >= tNs) $ do
    threadDelay 100000
    waitUntil tNs
