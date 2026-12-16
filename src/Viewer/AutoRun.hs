-- | Auto-run (owner, Discord 2026-09-27 15:45): Shift+W runs forward hands-free at run speed, the held
-- double-tap-W without holding anything. Shift+W again, a fresh W or S press, sitting or a teleport turns it
-- off; A/D and the mouse still steer. Written on the UI thread (WndProc), read and cleared on the render
-- thread: a single IORef Bool, atomic updates.
-- W three times (owner, 2026-11-09) is a second way to turn it on: see 'wTapStep'.
module Viewer.AutoRun
  ( autoRunRef
  , toggleAutoRun
  , stopAutoRun
  , startAutoRun
  , wTapCountRef
  , wTapStep
  ) where

import Data.IORef (IORef, newIORef, atomicModifyIORef', atomicWriteIORef)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE autoRunRef #-}
autoRunRef :: IORef Bool
autoRunRef = unsafePerformIO (newIORef False)

-- | Flip auto-run; returns the new state.
{-# INLINE toggleAutoRun #-}
toggleAutoRun :: IO Bool
toggleAutoRun = atomicModifyIORef' autoRunRef (\b -> (not b, not b))

-- | Turn auto-run off; returns whether it was on.
{-# INLINE stopAutoRun #-}
stopAutoRun :: IO Bool
stopAutoRun = atomicModifyIORef' autoRunRef (\b -> (False, b))

-- | Turn auto-run on (W three times).
{-# INLINE startAutoRun #-}
startAutoRun :: IO ()
startAutoRun = atomicWriteIORef autoRunRef True

-- | W taps so far in the current chain. UI thread only (WndProc).
{-# NOINLINE wTapCountRef #-}
wTapCountRef :: IORef Int
wTapCountRef = unsafePerformIO (newIORef 0)

-- | One W tap: a W press while W is not already held, no Ctrl, no Shift. @stopped@ = this press just turned
-- auto-run off; @chained@ = it came within 500 ms of the previous W tap; @n@ = the count so far.
-- Returns the new count and whether to turn auto-run on. The press that stops auto-run starts no chain, so
-- stopping never restarts it; the third chained tap turns it on and ends the chain. "W twice, hold = run"
-- is decided apart from this (same 500 ms window) and is unchanged.
{-# INLINE wTapStep #-}
wTapStep :: Bool -> Bool -> Int -> (Int, Bool)
wTapStep stopped chained n
  | stopped   = (0, False)
  | n' >= 3   = (0, True)
  | otherwise = (n', False)
  where n' = if chained then n + 1 else 1
