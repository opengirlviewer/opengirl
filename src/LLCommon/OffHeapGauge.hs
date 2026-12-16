-- | LLCommon.OffHeapGauge — authoritative live-byte gauge for off-heap
-- C-malloc'd buffers (task #20, 2026-06-13).
--
-- WHY: the TestVenue cold-load memory peak (17-40 GB, non-deterministic) is NOT on
-- the GHC heap (gcdetails_live_bytes stays ~683 MB) and NOT in the Vulkan
-- tracker. The bulk is off-heap C-malloc'd raw J2C / decoded-RGBA / .mesh
-- ByteStrings allocated via 'mallocBytes' + 'newForeignPtr finalizerFree'.
-- Under -xn the major GC almost never fires on its own, so dead off-heap
-- buffers' finalizers lag, AND -xn never returns freed pages to the OS, so RSS
-- ratchets to high-water. Neither effect is visible to any existing gauge.
--
-- THIS MODULE: global atomic live-byte counters. 'trackOffHeap' is a drop-in
-- replacement for @newForeignPtr finalizerFree p@ that increments at allocation
-- and decrements when the buffer is freed (the finalizer both frees the C
-- memory AND decrements). Read once per perf-trace frame (PerfTrace.hs). The
-- decisive split: (private working set) - ghcMemMB - vramUsageHostMB vs
-- offHeapMB tells us whether the gap is LIVE/finalizer-pending off-heap bytes
-- (offHeapMB tracks the gap) or freed-but-not-returned CRT arena pages
-- (offHeapMB stays low while RSS is high).
--
-- ===========================================================================
-- 2026-07-26 — PAYLOAD vs CAPACITY, and per-site attribution
-- ===========================================================================
--
-- The off-heap ownership inventory (_OFFHEAP_OWNERSHIP_INVENTORY_2026-07-26.md)
-- found two gaps in this gauge. Both are addressed by ADDING counters; the
-- original 'offHeapLiveBytesRef' and 'readOffHeapBytes' are DELIBERATELY
-- UNCHANGED.
--
-- (1) PAYLOAD vs CAPACITY. 'HttpThrottle.hs' streams a response body into a
--     buffer with a 256 KB floor that doubles and is NEVER shrunk, then charged
--     the gauge the PAYLOAD length while the CAPACITY stayed resident. A 60 KB
--     body reported 60 KB against a 256 KB allocation. Increment and decrement
--     used the same value, so the counter never DRIFTED — it was systematically
--     LOW. That matters beyond reporting: OPENGIRL_GC_OFFHEAP_BUDGET_MB
--     (OpenGirl.hs, default 3072 MB, default-ON) compares against this counter,
--     so the byte backstop fires LATER than real off-heap warrants.
--
-- (2) NO PER-SITE ATTRIBUTION. One counter, three contributors, no tag — so
--     every ranking of "which buffer drives the runaway" rested on mechanism
--     and size ratios rather than measured bytes. Three tagged counters make
--     one cold load answer it.
--
-- WHY NOT JUST REDEFINE offHeapMB TO MEAN CAPACITY:
--   * offHeapMB is a column in the 123-column perf CSV. Redefining it silently
--     invalidates every cross-trace comparison against every trace ever
--     captured — the exact provenance hole the per-run CSV work just closed.
--   * This gauge is not only a readout, it is the INPUT TO A DEFAULT-ON
--     TRIGGER. Reporting more makes the byte arm of the forced-major-GC
--     disjunction (OpenGirl.hs) fire EARLIER, i.e. manufacture more of the very
--     GC-pause class the arc exists to remove — while that class is being
--     measured. Moving the trigger onto capacity is a deliberate, separate
--     decision, and it requires re-deriving the 3072 MB threshold; it is NOT a
--     side effect of making the gauge honest.
-- So: 'readOffHeapBytes' keeps payload semantics and keeps feeding the trigger.
-- 'readOffHeapCapBytes' and 'readOffHeapPerSite' are new, report-only.
module LLCommon.OffHeapGauge
  ( OffHeapSite(..)
  , trackOffHeap
  , trackOffHeapSite
  , readOffHeapBytes
  , readOffHeapCapBytes
  , readOffHeapPerSite
  ) where

import Data.IORef (IORef, newIORef, readIORef, atomicModifyIORef')
import Foreign.Ptr (Ptr)
import Foreign.ForeignPtr (ForeignPtr)
import Foreign.Marshal.Alloc (free)
import qualified Foreign.Concurrent as FC
import System.IO.Unsafe (unsafePerformIO)

-- | Which allocation site a tracked buffer came from. The inventory found the
-- finalizer-dependent off-heap population is exactly these three sites; any
-- new one must be added here rather than routed through 'SiteOther', or it
-- becomes invisible to the attribution the same way the untagged counter was.
data OffHeapSite
  = SiteRgbaDecode   -- ^ LLImage.OpenJPEG — decoded RGBA8 output buffer
  | SiteHttpBody     -- ^ Viewer.HttpThrottle — streamed HTTP response body
  | SiteDiskRead     -- ^ Viewer.HttpThrottle — whole-file disk-cache read
  | SiteOther        -- ^ legacy 'trackOffHeap' callers; should stay at zero
  deriving (Eq, Show)

-- | Global live-PAYLOAD-byte counter. UNCHANGED semantics since 2026-06-13:
-- this is what @offHeapMB@ reports and what OPENGIRL_GC_OFFHEAP_BUDGET_MB
-- compares against. Do not repoint either at the capacity counter without
-- re-deriving the threshold. Touched by the render thread + decode workers.
{-# NOINLINE offHeapLiveBytesRef #-}
offHeapLiveBytesRef :: IORef Int
offHeapLiveBytesRef = unsafePerformIO (newIORef 0)

-- | Global live-CAPACITY-byte counter (2026-07-26). The bytes actually
-- resident: for a buffer whose allocation was rounded up or grown by doubling,
-- this is the malloc'd size, not the payload written into it. Report-only.
{-# NOINLINE offHeapCapBytesRef #-}
offHeapCapBytesRef :: IORef Int
offHeapCapBytesRef = unsafePerformIO (newIORef 0)

-- | Per-site live-CAPACITY-byte counters (2026-07-26), in 'OffHeapSite' order:
-- (rgbaDecode, httpBody, diskRead, other). Report-only.
--
-- STRICT IN ALL FOUR FIELDS, AND THAT IS LOAD-BEARING — do not replace this
-- with a plain 4-tuple. 'atomicModifyIORef'' forces the new value only to
-- WHNF. WHNF of a tuple (or of any lazy-field constructor) is the constructor
-- itself, so every @a + d@ would stay an unevaluated thunk and each field
-- would accumulate an unbounded thunk chain across every allocation AND every
-- free, for the whole session. The only reader, 'readOffHeapPerSite', is
-- called from the perf-trace frame path (OPENGIRL_PERF_LOG + frame gate), so
-- on a normal run NOTHING ever forces the chain: an unbounded GHC-heap leak
-- inside the instrument built to measure an off-heap memory runaway.
--
-- The bangs make the fix structural rather than a discipline: forcing the
-- 'SiteBytes' constructor to WHNF forces all four 'Int's, so no lazy field can
-- survive here by construction. (The sibling counters are fine as-is because
-- their new value IS an 'Int' — WHNF of an 'Int' is fully evaluated.)
data SiteBytes = SiteBytes !Int !Int !Int !Int

{-# NOINLINE offHeapSiteBytesRef #-}
offHeapSiteBytesRef :: IORef SiteBytes
offHeapSiteBytesRef = unsafePerformIO (newIORef (SiteBytes 0 0 0 0))

{-# INLINE bumpSite #-}
bumpSite :: OffHeapSite -> Int -> IO ()
bumpSite site d = atomicModifyIORef' offHeapSiteBytesRef $ \(SiteBytes a b c o) ->
  (case site of
     SiteRgbaDecode -> SiteBytes (a + d) b c o
     SiteHttpBody   -> SiteBytes a (b + d) c o
     SiteDiskRead   -> SiteBytes a b (c + d) o
     SiteOther      -> SiteBytes a b c (o + d), ())

-- | Wrap an off-heap C-malloc'd buffer (from 'mallocBytes'/'reallocBytes') in a
-- ForeignPtr that frees the buffer AND keeps the gauges accurate. Drop-in
-- replacement for @newForeignPtr finalizerFree p@.
--
-- @payload@ is the number of meaningful bytes (what @offHeapMB@ has always
-- counted); @capacity@ is the number of bytes actually malloc'd and therefore
-- actually resident. They differ only where a buffer is over-allocated or grown
-- by doubling — pass the same value twice when the allocation is exact.
--
-- Semantics note: this uses a Haskell ('Foreign.Concurrent') finalizer rather
-- than the C 'finalizerFree' so the same finalizer can both 'free' and
-- decrement. It fires at the same point (FP unreachable, swept by GC) and runs
-- the same 'free'; the only difference is it runs on the finalizer thread
-- instead of inline at GC. The finalizer body touches no shared lazy Haskell
-- state (just 'free' + atomic Ints) so there is no blackholing risk.
--
-- Every increment is paired with a decrement of the SAME value captured in the
-- closure, so no counter can drift even if a caller passes a wrong size.
{-# INLINE trackOffHeapSite #-}
trackOffHeapSite :: OffHeapSite -> Int -> Int -> Ptr a -> IO (ForeignPtr a)
trackOffHeapSite site payload capacity p = do
  atomicModifyIORef' offHeapLiveBytesRef (\x -> (x + payload, ()))
  atomicModifyIORef' offHeapCapBytesRef  (\x -> (x + capacity, ()))
  bumpSite site capacity
  FC.newForeignPtr p $ do
    free p
    atomicModifyIORef' offHeapLiveBytesRef (\x -> (x - payload, ()))
    atomicModifyIORef' offHeapCapBytesRef  (\x -> (x - capacity, ()))
    bumpSite site (negate capacity)

-- | Back-compatible wrapper: payload == capacity, site unattributed. Prefer
-- 'trackOffHeapSite' — a caller that lands here is invisible to the per-site
-- attribution, which is the failure mode this whole change exists to fix.
{-# INLINE trackOffHeap #-}
trackOffHeap :: Int -> Ptr a -> IO (ForeignPtr a)
trackOffHeap n p = trackOffHeapSite SiteOther n n p

-- | Snapshot of total live off-heap PAYLOAD bytes. Unchanged semantics; this is
-- the @offHeapMB@ column and the OPENGIRL_GC_OFFHEAP_BUDGET_MB input.
readOffHeapBytes :: IO Int
readOffHeapBytes = readIORef offHeapLiveBytesRef

-- | Snapshot of total live off-heap CAPACITY bytes — the resident figure.
-- @readOffHeapCapBytes >= readOffHeapBytes@ always; the gap is over-allocation.
readOffHeapCapBytes :: IO Int
readOffHeapCapBytes = readIORef offHeapCapBytesRef

-- | Per-site live capacity: (rgbaDecode, httpBody, diskRead, other).
-- @other@ should stay 0; a non-zero value means some caller is still on the
-- untagged 'trackOffHeap' path.
-- The tuple stays the PUBLIC shape (PerfTrace.hs destructures it); 'SiteBytes'
-- is an internal representation change only, so no consumer needs touching.
readOffHeapPerSite :: IO (Int, Int, Int, Int)
readOffHeapPerSite = do
  SiteBytes a b c o <- readIORef offHeapSiteBytesRef
  pure (a, b, c, o)
