{-# LANGUAGE ScopedTypeVariables #-}

-- | HUD position lock state (yeuph 2026-07-11: "right-click a HUD and lock its
-- position so it stays there between saves and I can't drag it with the mouse").
--
-- The lock is keyed by ATTACH POINT (Word8) — the same stable key the position
-- offsets use (hudPosOffsetsRef). Attach point is stable across relogs where the
-- object localID / fullID churn, so a HUD locked in one session stays locked in
-- the next. Persisted to @hud_locked.txt@ (one attach-point number per line),
-- sibling to @hud_positions.json@.
--
-- Held in a module-level ref (same pattern as the HUD texture pin and the render
-- diag flags): the lock is read on the render/input thread (drag gate) and the
-- GUI thread (menu label + toggle), so a shared top-level ref avoids threading it
-- through both the ViewerState and GUIState records.
module Viewer.HudLock
  ( hudIsLocked
  , hudToggleLock
  , hudLoadLocks
  , hudSaveLocks
  ) where

import           Control.Exception (SomeException, try)
import           Data.IORef
import           Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import           Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import           System.IO.Unsafe (unsafePerformIO)
import qualified Viewer.SmallFileWriter as SFW

lockFilePath :: FilePath
lockFilePath = "hud_locked.txt"

-- | The set of attach points whose HUD position is locked.
{-# NOINLINE hudLockedSetRef #-}
hudLockedSetRef :: IORef (Set.Set Word8)
hudLockedSetRef = unsafePerformIO (newIORef Set.empty)

-- | Is the HUD at this attach point position-locked?
{-# INLINE hudIsLocked #-}
hudIsLocked :: Word8 -> IO Bool
hudIsLocked ap = Set.member ap <$> readIORef hudLockedSetRef

-- | Toggle the lock for an attach point and persist immediately. Returns the new
-- locked state (True = now locked).
{-# INLINE hudToggleLock #-}
hudToggleLock :: Word8 -> IO Bool
hudToggleLock ap = do
  s <- readIORef hudLockedSetRef
  let (s', nowLocked) = if Set.member ap s
                          then (Set.delete ap s, False)
                          else (Set.insert ap s, True)
  writeIORef hudLockedSetRef s'
  hudSaveLocks
  pure nowLocked

-- | Load the locked-attach-point set from disk (call once at startup). Missing or
-- malformed file = no locks (never throws).
{-# INLINE hudLoadLocks #-}
hudLoadLocks :: IO ()
hudLoadLocks = do
  r <- try (BS.readFile lockFilePath) :: IO (Either SomeException BS.ByteString)
  case r of
    Left _   -> pure ()
    Right bs -> do
      let parseLine ln = case reads ln :: [(Int, String)] of
            [(n, "")] | n >= 0 && n <= 255 -> Just (fromIntegral n :: Word8)
            _                              -> Nothing
      writeIORef hudLockedSetRef
        (Set.fromList (mapMaybe parseLine (lines (BS8.unpack bs))))

-- | Persist the locked set to disk. Swallows IO errors (a failed save just loses
-- the lock across the next restart — non-fatal).
{-# INLINE hudSaveLocks #-}
-- [SMALLFILE-WRITER] 2026-11-05: queued to the writer thread (a HUD lock toggle runs on hs-render). Same bytes
-- (binary, LF); the writer prints + counts a failed save instead of this function swallowing it.
hudSaveLocks :: IO ()
hudSaveLocks = do
  s <- readIORef hudLockedSetRef
  let body = unlines [ show (fromIntegral ap :: Int) | ap <- Set.toList s ]
  SFW.swReplaceBytes lockFilePath SFW.NoMkDir (LBS.fromStrict (BS8.pack body))
