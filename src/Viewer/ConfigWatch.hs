{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.ConfigWatch -- [CONFIG-WATCH] (lane-HP 2026-11-05, FRZ C commit 3; Envy [87dc11] ruling: the periodic
-- @viewer_config.json@ stat is FRZ-class file I/O on hs-render = ALPHA MUST).
--
-- The camera-wall and graphics hot-reload ticks (every 60 frames, on hs-render) each called @getModificationTime@ on
-- @viewer_config.json@ and, when the stamp moved, read and decoded the file right there: two metadata queries per 60
-- frames, unconditional, whose cost on a stalled volume nobody measured (BoxName's D:, 95 % full, lifetime
-- ReadLatencyMax 22.4 s). Now ONE watcher thread (@config-watch@) stats the file every second and, when the stamp
-- moves, reads it. It posts @(stamp, bytes)@ only once the bytes decode as a 'ViewerConfig': a half-written editor
-- save is not posted and is retried on the next poll, as the old tick retried. The ticks only read the posted pair and
-- decode those few KB (CPU only); they never touch the disk.
--
-- == PIN class: the watcher is FREE (POD data)
--
-- In: one 'FilePath'. Out: a fully forced stamp and a strict 'BS.ByteString'. It forces nothing it shares with
-- another thread and claims no sole-forcer domain.
--
-- == The flushes (moved 2026-11-06, ALPHA MUST R1 + R2)
--
-- The two flushes (@flushCameraWallConfig@ / @flushGraphicsConfig@) no longer read, write or re-stamp the file on
-- hs-render: they change the one in-memory config ('Viewer.ConfigOwner') and queue the whole file to the small-file
-- writer. The ticks hand every new post to 'Viewer.ConfigOwner.configObserve', which tells our own write (by its
-- bytes) from an external edit.
--
-- == Opt-out
--
-- @OPENGIRL_CONFIG_WATCH_ASYNC=0@: 'watchLatest' stats and reads inline on the caller (the old path, same retry
-- rule). Default ON.
--
-- == Our own writes (Envy [ecd553] READ, commit 3 delta; superseded 2026-11-06 by Viewer.ConfigOwner)
--
-- (History: the flushes no longer call 'watchPostOwn'; it and the generation guard stay for the selftest's cases
-- 6-7 and any future synchronous writer.) A flush wrote the file and re-stamped its tick from the new mtime. Until the watcher's next poll it would still
-- hold the PREVIOUS content under the previous stamp, and the tick's rule (reload when the posted stamp differs from
-- its own) would put the old values back: the user's edit snaps back for up to a poll interval, unbounded on a held
-- disk. So each flush posts what it wrote ('watchPostOwn') right after its re-stamp. Every post bumps a generation;
-- a watcher poll posts only if no other post happened since that poll began, so a poll that started before the
-- flush can never replace the flush's post. The rule stays "differs" (not "newer"): a Windows copy of an older file
-- keeps its older mtime and must still reload.
module Viewer.ConfigWatch
  ( ConfigWatch
  , StatAction
  , defaultStat
  , getConfigWatch
  , newConfigWatchWith
  , newConfigWatchGuarded
  , watchLatest
  , watchPostOwn
  , reloadDecision
  , configWatchAsync
  ) where

import Control.Concurrent (forkIO, forkOS, rtsSupportsBoundThreads, threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, readMVar, modifyMVar)
import Control.DeepSeq (force)
import Control.Exception (SomeException, catch, evaluate)
import Control.Monad (forever, unless, when)
import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, newIORef, readIORef, atomicModifyIORef')
import Data.Time.Clock (UTCTime)
import GHC.Conc (labelThread)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Config (ViewerConfig)
import qualified Viewer.SafeFile as SF

-- | The disk's answer to "when did this file last change". Production: 'defaultStat'. The selftest holds inside it.
type StatAction = FilePath -> IO (Maybe UTCTime)

-- | [CFG-STAT] lane-HPSCENE 2026-12-13 (J1 rank 1 / J5): one SAFE GetFileAttributesExW ('SF.getModificationTime'),
-- not directory's unsafe open + query, so a held volume holds only this thread's OS thread, never a GC sync. Any
-- failure = Nothing, as before. The two init stamps (CameraWall / GraphicsPrefs) use the same function, so the tick's
-- own stamp and the posted one always come from one code path ('reloadDecision' compares them for equality).
{-# INLINE defaultStat #-}
defaultStat :: StatAction
defaultStat = SF.getModificationTime

data ConfigWatch = ConfigWatch
  { cwGuard  :: !Bool   -- the generation guard; production = on (only the selftest's planted NEG turns it off)
  , cwAsync  :: !Bool
  , cwPath   :: !FilePath
  , cwStat   :: !StatAction
  , cwLatest :: !(IORef (Int, Maybe (UTCTime, BS.ByteString)))
    -- (generation, the newest DECODABLE content and its stamp); every post bumps the generation
  }

-- | Is this watch off the caller (the default) or inline (the opt-out)?
{-# INLINE configWatchAsync #-}
configWatchAsync :: ConfigWatch -> Bool
configWatchAsync = cwAsync

-- | A watch on @path@. @async = True@ starts the @config-watch@ thread (one poll a second); @False@ = every
-- 'watchLatest' polls inline on the caller.
{-# INLINE newConfigWatchWith #-}
newConfigWatchWith :: Bool -> FilePath -> StatAction -> IO ConfigWatch
newConfigWatchWith = newConfigWatchGuarded True

-- | Test seam: 'newConfigWatchWith' with the generation guard switchable (@False@ = the selftest's planted NEG only;
-- never an env switch).
{-# INLINE newConfigWatchGuarded #-}
newConfigWatchGuarded :: Bool -> Bool -> FilePath -> StatAction -> IO ConfigWatch
newConfigWatchGuarded guardOn async path stat = do
  ref <- newIORef (0, Nothing)
  let w = ConfigWatch guardOn async path stat ref
  when async $ do
    let fork = if rtsSupportsBoundThreads then forkOS else forkIO
    tid <- fork (forever (pollOnce w `catch` (\(_ :: SomeException) -> pure ()) >> threadDelay 1000000))
    labelThread tid "config-watch"
  pure w

-- | One poll: stat; if the stamp differs from the posted one, read; post only bytes that decode, and only if nothing
-- else was posted since this poll began (the generation it read first is still current).
pollOnce :: ConfigWatch -> IO ()
pollOnce w = do
  (gen0, cur) <- readIORef (cwLatest w)
  st <- cwStat w (cwPath w)
  case st of
    Just s | Just s /= fmap fst cur -> do
      -- [CFG-STAT] the read through SafeFile's SAFE CreateFileW + ReadFile + CloseHandle (H2), not a GHC Handle whose
      -- close is unsafe. Same share mode as before (READ | WRITE); absent or unreadable = Left = retried next poll.
      r <- SF.readStrictE (cwPath w)
      case r of
        Right bytes | decodes bytes -> do
          posted <- evaluate (force (s, bytes))
          atomicModifyIORef' (cwLatest w) $ \now@(g, _) ->
            if not (cwGuard w) || g == gen0
              then let !g' = g + 1 in ((g', Just posted), ())   -- strict: no thunk crosses threads
              else (now, ())                                     -- a newer post (own write) wins
        Right _ -> pure ()                      -- half-written (an editor mid-save): retried next poll
        Left _ -> pure ()                       -- absent / unreadable right now: retried next poll
    _ -> pure ()
  where
    decodes bs = either (const False) (const True) (eitherDecodeStrict' bs :: Either String ViewerConfig)

-- | The newest decodable @(stamp, bytes)@ of the file, or Nothing before the first successful poll. With the default
-- watch this reads an IORef and nothing else; with the opt-out it polls inline first (the old path).
{-# INLINE watchLatest #-}
watchLatest :: ConfigWatch -> IO (Maybe (UTCTime, BS.ByteString))
watchLatest w = do
  unless (cwAsync w) (pollOnce w `catch` \(_ :: SomeException) -> pure ())
  snd <$> readIORef (cwLatest w)

-- | A flush wrote @cfg@ and re-stamped its tick with @stamp@ (the file's mtime after the write): post exactly the
-- bytes it wrote (the same 'encode' 'Viewer.Config.saveConfigJSON' uses) under that stamp, so the tick does not
-- reload the previous content in the window before the watcher's next poll. CPU only; no disk.
{-# INLINE watchPostOwn #-}
watchPostOwn :: ConfigWatch -> UTCTime -> ViewerConfig -> IO ()
watchPostOwn w stamp cfg = do
  posted <- evaluate (force (stamp, BL.toStrict (encode cfg)))
  atomicModifyIORef' (cwLatest w) $ \(g, _) -> let !g' = g + 1 in ((g', Just posted), ())

-- | The hot-reload decision both ticks make (pure, so the selftest checks the real rule): reload the posted content
-- iff it carries a stamp other than the tick's own. "Other", not "newer": a copied-in older file keeps its old mtime.
{-# INLINE reloadDecision #-}
reloadDecision :: Maybe UTCTime -> Maybe (UTCTime, BS.ByteString) -> Maybe (UTCTime, BS.ByteString)
reloadDecision own latest = case latest of
  Just p@(stamp, _) | Just stamp /= own -> Just p
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- The process's watch on viewer_config.json (created on first use, like the small-file writer)
-- ---------------------------------------------------------------------------

{-# NOINLINE globalWatch #-}
globalWatch :: MVar (Maybe ConfigWatch)
globalWatch = unsafePerformIO (newMVar Nothing)

-- | The process's watch on @viewer_config.json@ (relative to the working directory, as every caller names it).
{-# INLINE getConfigWatch #-}
getConfigWatch :: IO ConfigWatch
getConfigWatch = do
  m <- readMVar globalWatch
  case m of
    Just w  -> pure w
    Nothing -> modifyMVar globalWatch $ \m' -> case m' of
      Just w  -> pure (m', w)
      Nothing -> do
        env <- lookupEnv "OPENGIRL_CONFIG_WATCH_ASYNC"
        let async = env /= Just "0"
        w <- newConfigWatchWith async "viewer_config.json" defaultStat
        putStrLn $ "[CONFIG-WATCH] viewer_config.json hot reload: " ++ (if async
          then "stat + read on the config-watch thread (1 s poll)"
          else "INLINE on the caller (OPENGIRL_CONFIG_WATCH_ASYNC=0)")
        hFlush stdout
        pure (Just w, w)
