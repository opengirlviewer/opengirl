-- | Viewer.ConfigOwner -- [CONFIG-OWNER] (lane-HP 2026-11-06, ALPHA MUST R1 + R2; Envy [769606] ruling, condition 1).
--
-- @viewer_config.json@ has two producers, both on hs-render: the camera-wall flush and the graphics flush (0.3 s
-- after a panel edit, and both again on Save Preferences / exit). Each used to READ the file, replace its own section
-- and WRITE the whole file back, synchronously, on hs-render. Moving only the write to the small-file writer would
-- make that a LOST UPDATE: two queued replaces built from two separate reads, each carrying a stale copy of the
-- other's section.
--
-- Now ONE owner holds the merged config in memory, loaded once at startup ('configOwnerStartup', from the read
-- ViewerStateInit already does). A producer changes its section in the owner and enqueues a replace of the WHOLE
-- file, both under the owner's lock, so queue order = change order and the newest queued replace (the only one the
-- writer runs: a newer replace of a path supersedes the older) carries every change. After startup hs-render never
-- reads the file.
--
-- == PIN class: FREE (POD data), one lock
--
-- A producer changes and encodes the config under the lock; the bytes are a strict ByteString, forced before the lock
-- is released ('encode' walks every field, so the stored config is evaluated by the same thread). The writer thread
-- only ever sees those bytes; the config-watch thread never touches the owner. An adopted external config is encoded
-- once on adoption for the same reason.
--
-- == Hot reload keeps CONFIG-WATCH's semantics
--
-- The config-watch thread still stats + reads the file and posts only decodable content; the ticks still look at a
-- post only when its stamp differs from their own. What changed is how our OWN write is recognised. The flush used
-- to write synchronously, re-stamp and post what it wrote ('Viewer.ConfigWatch.watchPostOwn'). Its write now lands
-- later, on the writer thread, so it has no stamp to post. Instead the owner keeps the exact bytes of every write it
-- queued that may still appear on disk (at most 'ownCap', newest first), and 'configObserve' classifies a post:
--
-- * Its bytes are one of ours: OUR write landed. Nothing is reloaded (the tick only adopts the stamp), and every
--   older write is forgotten (one writer, one FIFO: none of them can land after it). This also covers a case the
--   old re-stamp could not: a held write that lands after a newer edit was queued does not snap the knobs back.
-- * Anything else is an EXTERNAL edit: the owner adopts it (the owner follows the disk; writes queued before it are
--   forgotten, so if one of them lands later it reads as the disk's newest content and is adopted in turn), and the
--   tick reloads its section from the owner's config.
--
-- The first tick to see a post classifies it; the other tick gets the same answer (the last post is remembered by
-- its stamp) and the owner's CURRENT config, so an external edit is adopted once and never on top of a flush that
-- came after it.
module Viewer.ConfigOwner
  ( ConfigOwner
  , newConfigOwner
  , installConfigOwner
  , configOwnerStartup
  , getConfigOwner
  , configCurrent
  , configUpdate
  , configObserve
  , ownCap
  ) where

import Control.Concurrent.MVar (MVar, newMVar, readMVar, modifyMVar, modifyMVar_)
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Data.Aeson (encode, eitherDecodeStrict')
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Time.Clock (UTCTime)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Config (ViewerConfig, loadConfigJSON)
import Viewer.SmallFileWriter (MkDir(..), swReplaceBytes)

data OwnerState = OwnerState
  { osCfg  :: !ViewerConfig               -- the merged config: the truth after startup
  , osOwn  :: ![BS.ByteString]            -- our queued writes that may still appear on disk, newest first
  , osSeen :: !(Maybe (UTCTime, Bool))    -- the last post classified: its stamp, True = an external edit
  }

data ConfigOwner = ConfigOwner
  { coPath  :: !FilePath
  , coState :: !(MVar OwnerState)
  }

-- | Own writes remembered. Only the write in flight and the newest queued one can still land (a newer replace
-- supersedes the queued older ones), so this is slack, not a tuning knob.
ownCap :: Int
ownCap = 16

-- | An owner of @path@ holding @cfg@ (the file's content as loaded at startup).
{-# INLINE newConfigOwner #-}
newConfigOwner :: FilePath -> ViewerConfig -> IO ConfigOwner
newConfigOwner path cfg = do
  p <- evaluate (force path)
  ConfigOwner p <$> newMVar (OwnerState cfg [] Nothing)

{-# NOINLINE globalOwner #-}
globalOwner :: MVar (Maybe ConfigOwner)
globalOwner = unsafePerformIO (newMVar Nothing)

-- | Make @o@ the process's owner (startup; the selftest).
{-# INLINE installConfigOwner #-}
installConfigOwner :: ConfigOwner -> IO ()
installConfigOwner o = modifyMVar_ globalOwner (\_ -> pure (Just o))

-- | Startup (ViewerStateInit, right after its one read of the file): the owner of @viewer_config.json@ (relative to
-- the working directory, as every caller names it).
{-# INLINE configOwnerStartup #-}
configOwnerStartup :: ViewerConfig -> IO ()
configOwnerStartup cfg = newConfigOwner "viewer_config.json" cfg >>= installConfigOwner

-- | The process's owner. The viewer installs it at startup; only a caller that never did (none in the viewer) reads
-- the file here, once.
{-# INLINE getConfigOwner #-}
getConfigOwner :: IO ConfigOwner
getConfigOwner = do
  m <- readMVar globalOwner
  case m of
    Just o  -> pure o
    Nothing -> modifyMVar globalOwner $ \m' -> case m' of
      Just o  -> pure (m', o)
      Nothing -> do
        o <- loadConfigJSON "viewer_config.json" >>= newConfigOwner "viewer_config.json"
        pure (Just o, o)

-- | The owner's merged config.
{-# INLINE configCurrent #-}
configCurrent :: ConfigOwner -> IO ViewerConfig
configCurrent o = osCfg <$> readMVar (coState o)

-- | Change the config and queue a replace of the whole file with the result. CPU + one enqueue; never the disk
-- (except with the writer's own opt-out, @OPENGIRL_SMALLFILE_ASYNC=0@, which writes inline as before).
{-# INLINE configUpdate #-}
configUpdate :: ConfigOwner -> (ViewerConfig -> ViewerConfig) -> IO ()
configUpdate o f = modifyMVar_ (coState o) $ \st -> do
  let cfg' = f (osCfg st)
  bytes <- evaluate (BL.toStrict (encode cfg'))
  swReplaceBytes (coPath o) MkDir (BL.fromStrict bytes)
  own' <- evaluate (force (take ownCap (bytes : osOwn st)))
  pure st { osCfg = cfg', osOwn = own' }

-- | A tick saw a post @(stamp, bytes)@ from the config-watch thread whose stamp differs from its own. Nothing = it is
-- our own write (adopt the stamp, reload nothing); Just cfg = an external edit (reload this section from cfg, the
-- owner's config after adopting it).
{-# INLINE configObserve #-}
configObserve :: ConfigOwner -> (UTCTime, BS.ByteString) -> IO (Maybe ViewerConfig)
configObserve o (stamp, bytes) = modifyMVar (coState o) $ \st -> case osSeen st of
  Just (s, ext) | s == stamp -> pure (st, if ext then Just (osCfg st) else Nothing)
  _ | bytes `elem` osOwn st -> do
        own' <- evaluate (force (upTo (osOwn st)))
        pure (st { osOwn = own', osSeen = Just (stamp, False) }, Nothing)
    | otherwise -> case eitherDecodeStrict' bytes of
        Left _ -> pure (st, Nothing)     -- never: the watcher posts only bytes that decode
        Right cfg -> do
          _ <- evaluate (BL.length (encode cfg))
          pure (st { osCfg = cfg, osOwn = [], osSeen = Just (stamp, True) }, Just cfg)
  where
    -- the writes newer than the one that landed, and that one (newest first)
    upTo = foldr (\x acc -> if x == bytes then [x] else x : acc) []
