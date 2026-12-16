{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Strict publish for an IORef that ANOTHER THREAD reads (selector-thunk sweep, lane-BUY 2026-12-04).
--
-- 'atomicModifyIORef'' is NOT a strict publish. It stores a SELECTOR THUNK (the first component of
-- @f old@) in the IORef, even over an all-strict record. Forcing the pair inside the call does not
-- update that selector, so the next reader forces it on its own thread. Two threads can then force
-- one thunk, which breaks PIN_SOLE_FORCER (CLAUDE.md PIN TAXONOMY;
-- memory/feedback-atomicmodifyioref-selector-thunk-2026-12-04.md).
--
-- Every function here stores a value the WRITER forced to WHNF before the store, so a reader finds
-- an evaluated constructor at the root. WHNF of a record with strict fields forces those fields; a
-- Data.Map.Strict built by strict operations is spine- and value-WHNF. Anything deeper (a String
-- key, a lazy field) the caller forces inside @f@.
--
-- CAS caveat: 'casIORefExact' compares POINTERS (casMutVar#). The loops below hand it the very
-- pointer they read, so any payload type is safe through them. Do not hand-roll a loop that rebuilds
-- @old@: an Int unboxed and reboxed between the read and the CAS never matches, so the loop livelocks.
-- strict-publish-selftest's CONCURRENT case runs the loop on an Int counter to pin this.
--
-- Promoted from the twins Viewer.AvatarAttachmentCache.casIORefExact and
-- Viewer.InventoryHandler.casIORefExactInv (RLV B2, cf0a34f4f). This module imports base and
-- ghc-prim only, so any module may import it without an import cycle.
module Viewer.StrictPublish
  ( casIORefExact
  , atomicModifyIORefForced
  , atomicModifyIORefForced_
  , atomicModifyIORefForcedCounted
  , atomicWriteIORefForced
  ) where

import Control.Exception (evaluate)
import Data.IORef (atomicWriteIORef, readIORef)
import GHC.Exts (casMutVar#, isTrue#, (==#))
import GHC.IO (IO (..))
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))

-- | A true compare-and-swap: stores exactly @new@ iff the IORef still holds the pointer @old@.
-- Returns True when it swapped.
{-# INLINE casIORefExact #-}
casIORefExact :: IORef a -> a -> a -> IO Bool
casIORefExact (IORef (STRef r#)) old new = IO (\s ->
  case casMutVar# r# old new s of
    (# s', flag, _ #) -> (# s', isTrue# (flag ==# 0#) #))   -- 0# = swapped

-- | Drop-in for 'atomicModifyIORef'' that stores the new value forced to WHNF, never a thunk.
-- Like 'atomicModifyIORef'', the result is returned forced to WHNF too. @f@ may run more than
-- once when another writer wins the race, so it must be pure.
{-# INLINE atomicModifyIORefForced #-}
atomicModifyIORefForced :: IORef a -> (a -> (a, b)) -> IO b
atomicModifyIORefForced ref f = do
  (r, _) <- atomicModifyIORefForcedCounted ref f
  pure r

-- | 'atomicModifyIORefForced' for a write with no result.
{-# INLINE atomicModifyIORefForced_ #-}
atomicModifyIORefForced_ :: IORef a -> (a -> a) -> IO ()
atomicModifyIORefForced_ ref f = atomicModifyIORefForced ref (\x -> (f x, ()))

-- | The loop itself, also returning how many CAS attempts LOST (0 = first try). The selftest
-- reads the count; callers use 'atomicModifyIORefForced'.
{-# INLINE atomicModifyIORefForcedCounted #-}
atomicModifyIORefForcedCounted :: IORef a -> (a -> (a, b)) -> IO (b, Int)
atomicModifyIORefForcedCounted ref f = loop 0
  where
    loop !lost = do
      old <- readIORef ref
      let (new0, res0) = f old
      new <- evaluate new0
      ok <- casIORefExact ref old new
      if ok
        then do
          res <- evaluate res0
          pure (res, lost)
        else loop (lost + 1)

-- | 'atomicWriteIORef' of a value forced to WHNF first, so the IORef never holds the thunk.
{-# INLINE atomicWriteIORefForced #-}
atomicWriteIORefForced :: IORef a -> a -> IO ()
atomicWriteIORefForced ref v = evaluate v >>= atomicWriteIORef ref
