{-# LANGUAGE BangPatterns #-}

-- |
-- = SNAPSPLIT (2026-08-18) — the interior of @meshSnapMs@
--
-- Prereg: @_SNAPSPLIT_PREREG_2026-08-18.md@. @meshSnapMs@ is the __largest tail
-- multiplier on both boxes__ — ×29.2 on BoxName (0.78 ms on non-tail frames,
-- 22.54 ms on @>150 ms@ CPU-attributed frames, @_ADMITMETER_RESULT_2026-08-18.md@
-- §5), ×19.4 on main (@_DLBFIX@), 16.3 % of main's tail mass (queue R31) — and
-- it is the only one of the five arrival consumers whose interior has never
-- been split.
--
-- == The ambiguity this exists to remove
--
-- The bracket @tSnap0 -> tSnap1@ (@OpenGirl.hs:12655-12663@) is one
-- 'Viewer.MeshCache.snapshotMeshCache' call, and that function contains __two
-- completely different workloads that fire on the same frames__:
--
--   1. a __staging drain__ — decode + GPU-promote of up to @outCap = 512@ newly
--      arrived meshes (@MeshCache.hs:1131-1407@), sized by /arrival volume/;
--   2. an __inventory walk__ — @O(resident meshes) × 2 FFI crossings@ plus a
--      fresh @Map.fromList@ (@:1451-1466@), sized by the /retained set/.
--
-- They are correlated __by construction__: an arrival bumps
-- @c_mesh_inventory_gen@, which is precisely what defeats the walk's memo
-- (@:1444-1449@). So every arrival frame pays both, and no column that exists
-- today can say which one the 22.5 ms is. The two have __opposite fixes__ —
-- the drain is fixed by pacing\/chunking intake, the walk by not re-deriving an
-- unchanged answer over a club-inflated inventory (@:1417-1425@ already measured
-- that at 1.224 -> 3.238 ms, 2.64×, on a byte-identical visible set). Aiming a
-- rung at the wrong one is a wasted arc.
--
-- == Why this is a separate module
--
-- @memory\/feedback_mesheviction_simplifier_cliff_2026-08-18.md@: machinery
-- written inline in a large @do@ block drove GHC past __25 GB__ on
-- @MeshEviction.hs@ and never finished, twice; hoisting it to
-- "Viewer.Frame.FrustSplit" and leaving ~13 call sites brought it to ~5 GB \/
-- 8 min. @snapshotMeshCache@ is a ~370-line single @do@ block inside a
-- 5,074-line module. Every export here is @NOINLINE@ on purpose: __one
-- out-of-line call per probe site is what keeps the measured function's Core
-- unchanged__, which is what an instrument owes the thing it measures.
--
-- == Forcing discipline
--
-- Nothing here observes a Haskell value that the measured code does not already
-- force. Specifically:
--
--   * the per-item probe ('snItemTick') is called at the __top__ of the loop
--     lambda and closes the /previous/ item's span into whichever bucket that
--     item declared, so the five exit points of the decode branch are untouched
--     and nothing is restructured;
--   * @drainedSorted@ is deliberately __NOT__ forced. @sortOn@ at @:1160@ is
--     lazy and the @mapM@ at @:1180@ forces it. Forcing it early would buy a
--     @snSortMs@ leaf at the price of a new @O(n)@ traversal, so the sort is
--     charged to leaf 3 and recovered offline as
--     @snLoopMs - snItemsMs - snReqMs@. Same discipline as
--     @_FRUSTFFISPLIT@'s refusal to force @frustumLidsForFold@;
--   * @nStale@ \/ @nUnparse@ (@:1155@) are @length@-thunks forced today only on
--     the @mod 60@ @[Stage7]@ line. They are NOT emitted;
--     @snDrainN - snDecN - snDeferN@ gives the same quantity for free.
--
-- == Zero allocation
--
-- All state is one 32-slot @mallocBytes@ 'Ptr' 'Int64', allocated once at CAF
-- init. This matters more here than it did for ADMITMETER: the per-item path
-- runs up to 512 times __on exactly the burst frames being measured__, and
-- @modifyIORef'@ on an @IORef Int64@ boxes on every call. An instrument that
-- allocates per item would perturb the GC columns of the very frames it exists
-- to explain.
--
-- == Off-bracket callers cannot pollute
--
-- @snapshotMeshCache@ has five other call sites (@OpenGirl.hs:11190@, @:21009@,
-- @Oracle.hs:70@, @:222@, @PerfTrace.hs:2880@, @:2905@). Every probe is gated on
-- an ARMED flag that 'snapArm' sets at @tSnap0@ and 'snapClose' clears at
-- @tSnap1@. Outside that two-statement window every probe is one 'peekElemOff'
-- and a branch.
--
-- Ships __DEFAULT-ON__; @OPENGIRL_SNAPSPLIT=0@ is the opt-out and issues no QPC
-- read at all, which is the NEGCTL arm.
module Viewer.Frame.SnapSplit
  ( snapSplitOn
  , snSplitLeafName
    -- * Frame boundaries (render loop)
  , snapArm
  , snapClose
  , takeSnapSplit
    -- * Probes (called from 'Viewer.MeshCache.snapshotMeshCache')
  , snMarkGate
  , snMarkDrain
  , snMarkLoop
  , snMarkPost
  , snMarkGen
  , snMarkResolve
  , snMarkWalk
  , snNoteDrain
  , snItemTick
  , snItemsEnd
  , snClassDec
  , snClassReq
  , snNoteOk
  , snNoteKeys
  , snNoteHot
  , snNoteMemoHit
  ) where

import Data.Int (Int64)
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff, pokeElemOff)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Win32 (queryPerformanceCounter)

-- ---------------------------------------------------------------------------
-- Gate
-- ---------------------------------------------------------------------------

-- | Ships __DEFAULT-ON__; @OPENGIRL_SNAPSPLIT=0@ is the opt-out and issues no
-- QPC read at all, which is the NEGCTL arm. Under it every @sn*@ column is 0
-- and @snResidMs@ reads exactly @meshSnapMs@ — a loud self-announcing tell that
-- the leg ran off-instrument, rather than eight silent zeros.
{-# NOINLINE snapSplitOn #-}
snapSplitOn :: Bool
snapSplitOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SNAPSPLIT"
  pure $! v /= Just "0"

-- ---------------------------------------------------------------------------
-- State: ONE malloc'd Int64 scratch. No IORefs, no boxing, no per-frame or
-- per-item heap allocation. Slot map is the single source of truth.
-- ---------------------------------------------------------------------------

sARMED, sB1, sB2, sB3, sB4, sB5, sB6, sB7 :: Int
sARMED = 0   -- 1 while the render loop's tSnap0..tSnap1 window is open
sB1 = 1      -- boundary after the staging-depth probe
sB2 = 2      -- boundary after the drain + marshal + stale filter
sB3 = 3      -- boundary after the per-item decode/promote loop
sB4 = 4      -- boundary after the post-drain bookkeeping
sB5 = 5      -- boundary after the generation read + memo compare
sB6 = 6      -- boundary after rendererMeshSnapshotResolved
sB7 = 7      -- boundary after the per-key tier walk + Map.fromList

sITEMS, sREQ, sOPEN, sCLASS, sCURKB, sWORST, sWORSTKB :: Int
sITEMS   = 8   -- sum of decode-class per-item spans (ticks)
sREQ     = 9   -- sum of requeue-class per-item spans (ticks)
sOPEN    = 10  -- tick at which the current item opened (0 = none open)
sCLASS   = 11  -- 0 = undeclared, 1 = decode, 2 = requeue
sCURKB   = 12  -- staged bytes of the currently open decode-class item
sWORST   = 13  -- worst single decode-class item span (ticks)
sWORSTKB = 14  -- that item's staged bytes

sDEPTH, sDRAINN, sDECN, sDEFERN, sOKN, sBYTES, sKEYSN, sHOTN, sMEMO :: Int
sDEPTH  = 15
sDRAINN = 16
sDECN   = 17
sDEFERN = 18
sOKN    = 19
sBYTES  = 20   -- total staged bytes of decode-class items this frame
sKEYSN  = 21
sHOTN   = 22
sMEMO   = 23   -- 1 = memo hit (the walk was skipped)

-- Leaf outputs, written by 'snapClose'.
sLEAF0 :: Int
sLEAF0 = 24    -- .. 31

snSlots :: Int
snSlots = 32

-- | The scratch. 32 @Int64@ = 256 bytes, allocated once.
{-# NOINLINE snBuf #-}
snBuf :: Ptr Int64
snBuf = unsafePerformIO $ do
  p <- mallocBytes (snSlots * 8)
  mapM_ (\i -> pokeElemOff p i 0) [0 .. snSlots - 1]
  pure p

{-# INLINE rd #-}
rd :: Int -> IO Int64
rd = peekElemOff snBuf

{-# INLINE wr #-}
wr :: Int -> Int64 -> IO ()
wr = pokeElemOff snBuf

-- | Every probe funnels through this: off-gate or outside the armed window it
-- is one read and a branch, so the five non-render callers of
-- @snapshotMeshCache@ cost nothing and cannot pollute a frame's columns.
{-# INLINE whenArmed #-}
whenArmed :: IO () -> IO ()
whenArmed act
  | not snapSplitOn = pure ()
  | otherwise = do
      a <- rd sARMED
      if a /= 0 then act else pure ()

-- ---------------------------------------------------------------------------
-- Leaf table
-- ---------------------------------------------------------------------------

-- | Fixed leaf-id table (1-based, matching emission order and the @snWorstId@
-- convention of the sibling splits). Stable across commits — a corpus query
-- joins on the id, so ids are APPENDED, never renumbered.
snSplitLeafName :: Int -> String
snSplitLeafName i = case i of
  1 -> "snGate"     -- tSnap0 -> depth   entry + caller distMap read + c_mesh_staging_depth
  2 -> "snDrain"    -- depth  -> drain   staging drain + n peeks + uuid rebuild + stale filter
  3 -> "snLoop"     -- drain  -> loop    nearest-first sort (lazy) + per-item decode/promote
  4 -> "snPost"     -- loop   -> post    register/bookkeeping/touch_batch/[Stage7]
  5 -> "snGen"      -- post   -> gen     c_mesh_inventory_gen + memo compare
  6 -> "snResolve"  -- gen    -> resolve rendererMeshSnapshotResolved (one engine lock)
  7 -> "snWalk"     -- resolve-> walk    per-key lookup+tier FFI walk + Map.fromList
  8 -> "snPub"      -- walk   -> tSnap1  memo publish + stats (memo-HIT map read lands here)
  _ -> "none"

-- ---------------------------------------------------------------------------
-- Frame boundaries
-- ---------------------------------------------------------------------------

-- | Open the window at @tSnap0@: every boundary, child, counter and leaf back
-- to UNSET (0) for this frame, then ARM.
--
-- Arming here rather than inside @snapshotMeshCache@ is what makes the other
-- five callers structurally inert, and the zeroing is what makes a frame's
-- columns ITS OWN rather than the last drain frame's.
{-# NOINLINE snapArm #-}
snapArm :: IO ()
snapArm
  | not snapSplitOn = pure ()
  | otherwise = do
      mapM_ (\i -> wr i 0) [sB1 .. snSlots - 1]
      wr sARMED 1

-- | Close the window at @tSnap1@: carry-forward fold over the seven boundaries,
-- publish the eight leaf spans, DISARM.
--
-- CARRY-FORWARD is the whole trick: an UNSET boundary (0) inherits the previous
-- one, so a phase this frame's control flow never entered contributes exactly 0
-- and steals nothing from its neighbours. A no-arrival memo-hit frame therefore
-- reports leaves 1, 5 and 8 only, and leaves 2, 3, 4, 6, 7 are true zeros
-- rather than smeared mass.
{-# NOINLINE snapClose #-}
snapClose :: Int64 -> Int64 -> IO ()
snapClose t0 tEnd
  | not snapSplitOn = pure ()
  | otherwise = do
      b1 <- rd sB1; b2 <- rd sB2; b3 <- rd sB3; b4 <- rd sB4
      b5 <- rd sB5; b6 <- rd sB6; b7 <- rd sB7
      let cf prev x = if x == 0 then prev else x
          !c1 = cf t0 b1
          !c2 = cf c1 b2
          !c3 = cf c2 b3
          !c4 = cf c3 b4
          !c5 = cf c4 b5
          !c6 = cf c5 b6
          !c7 = cf c6 b7
      wr (sLEAF0 + 0) (c1 - t0)
      wr (sLEAF0 + 1) (c2 - c1)
      wr (sLEAF0 + 2) (c3 - c2)
      wr (sLEAF0 + 3) (c4 - c3)
      wr (sLEAF0 + 4) (c5 - c4)
      wr (sLEAF0 + 5) (c6 - c5)
      wr (sLEAF0 + 6) (c7 - c6)
      wr (sLEAF0 + 7) (tEnd - c7)
      wr sARMED 0

-- | Read the eight leaf spans, the two children of leaf 3, the nine counters
-- and the frame's worst decoded item. Zeroed on read so a frame on which
-- 'snapArm' never ran reports 0 rather than repeating the previous frame.
--
-- Returns @(leaves, [itemsTk, reqTk], counters, worstTk, worstBytes)@.
-- All zero under @OPENGIRL_SNAPSPLIT=0@.
takeSnapSplit :: IO ([Int64], [Int64], [Int64], Int64, Int64)
takeSnapSplit = do
  ls <- mapM rd [sLEAF0 .. sLEAF0 + 7]
  it <- rd sITEMS
  rq <- rd sREQ
  cs <- mapM rd [sDEPTH, sDRAINN, sDECN, sDEFERN, sOKN, sBYTES, sKEYSN, sHOTN, sMEMO]
  w  <- rd sWORST
  wk <- rd sWORSTKB
  mapM_ (\i -> wr i 0) ([sLEAF0 .. sLEAF0 + 7] ++ [sITEMS, sREQ, sWORST, sWORSTKB]
                        ++ [sDEPTH, sDRAINN, sDECN, sDEFERN, sOKN, sBYTES, sKEYSN, sHOTN, sMEMO])
  pure (ls, [it, rq], cs, w, wk)

-- ---------------------------------------------------------------------------
-- Boundary probes. Each is one QPC read at a point the control flow already
-- passes through; none observes a Haskell value.
-- ---------------------------------------------------------------------------

{-# INLINE markAt #-}
markAt :: Int -> IO ()
markAt slot = whenArmed $ do
  t <- queryPerformanceCounter
  wr slot t

{-# NOINLINE snMarkGate #-}
snMarkGate :: IO ()
snMarkGate = markAt sB1

{-# NOINLINE snMarkDrain #-}
snMarkDrain :: IO ()
snMarkDrain = markAt sB2

{-# NOINLINE snMarkLoop #-}
snMarkLoop :: IO ()
snMarkLoop = markAt sB3

{-# NOINLINE snMarkPost #-}
snMarkPost :: IO ()
snMarkPost = markAt sB4

{-# NOINLINE snMarkGen #-}
snMarkGen :: IO ()
snMarkGen = markAt sB5

{-# NOINLINE snMarkResolve #-}
snMarkResolve :: IO ()
snMarkResolve = markAt sB6

{-# NOINLINE snMarkWalk #-}
snMarkWalk :: IO ()
snMarkWalk = markAt sB7

-- ---------------------------------------------------------------------------
-- Counters. Every argument is a ccall's own already-forced return, a strict
-- record field, or an O(1) size — nothing here walks or forces anything the
-- measured code was not already going to.
-- ---------------------------------------------------------------------------

-- | Staging depth at entry and the raw drained count. Both are ccall returns
-- already forced by the code that follows them (@if depth == 0@ and
-- @[0 .. n-1]@ respectively).
{-# NOINLINE snNoteDrain #-}
snNoteDrain :: Int -> Int -> IO ()
snNoteDrain depth n = whenArmed $ do
  wr sDEPTH  (fromIntegral depth)
  wr sDRAINN (fromIntegral n)

-- | @length resolvedKeys@ — the walk's cardinality, hence its denominator in
-- the linearity verdict. Forces nothing: @goSnap@ builds the list with @mapM@
-- __in IO__, which materialises the full cons spine before returning, and
-- @length@ is a pure pointer walk that does not touch elements.
{-# NOINLINE snNoteKeys #-}
snNoteKeys :: Int -> IO ()
snNoteKeys n = whenArmed $ wr sKEYSN (fromIntegral n)

-- | @Map.size@ of the returned snapshot — O(1) on @Data.Map@, on a value that
-- is already forced (bang-bound on the walk path, already retained on the memo
-- path). This is the __retained-set cardinality__, and it is on the row every
-- frame because the walk's linearity question cannot be asked without it.
{-# NOINLINE snNoteHot #-}
snNoteHot :: Int -> IO ()
snNoteHot n = whenArmed $ wr sHOTN (fromIntegral n)

-- | The memo early-out fired: the @O(resident)@ walk did not run this frame.
{-# NOINLINE snNoteMemoHit #-}
snNoteMemoHit :: IO ()
snNoteMemoHit = whenArmed $ wr sMEMO 1

-- | One successful promote. Poked at the two @pure (k, AssetOk ...)@ sites, so
-- the constructor site is already reached and nothing is inspected.
-- @snDecN - snOkN@ is the frame's decode-failure count, by subtraction.
{-# NOINLINE snNoteOk #-}
snNoteOk :: IO ()
snNoteOk = whenArmed $ do
  v <- rd sOKN
  wr sOKN (v + 1)

-- ---------------------------------------------------------------------------
-- The per-item probe
-- ---------------------------------------------------------------------------

-- | Called at the __top__ of the drain loop's lambda. Closes the PREVIOUS
-- item's span into whichever bucket that item declared, then opens this one.
--
-- Closing on the next iteration rather than at the item's own exit is the
-- whole point: the decode branch has five exit points and this way none of
-- them is touched, nothing is restructured, and no result is inspected.
{-# NOINLINE snItemTick #-}
snItemTick :: IO ()
snItemTick = whenArmed $ do
  t <- queryPerformanceCounter
  closeOpen t
  wr sOPEN t
  wr sCLASS 0
  wr sCURKB 0

-- | Close the last item after the loop. Paired with 'snItemTick'.
{-# NOINLINE snItemsEnd #-}
snItemsEnd :: IO ()
snItemsEnd = whenArmed $ do
  t <- queryPerformanceCounter
  closeOpen t
  wr sOPEN 0
  wr sCLASS 0

{-# INLINE closeOpen #-}
closeOpen :: Int64 -> IO ()
closeOpen t = do
  o <- rd sOPEN
  if o == 0
    then pure ()
    else do
      c <- rd sCLASS
      let !d = t - o
      case c of
        1 -> do
          v  <- rd sITEMS; wr sITEMS (v + d)
          kb <- rd sCURKB
          bt <- rd sBYTES; wr sBYTES (bt + kb)
          nd <- rd sDECN;  wr sDECN (nd + 1)
          w  <- rd sWORST
          if d > w then do wr sWORST d; wr sWORSTKB kb else pure ()
        2 -> do
          v <- rd sREQ;    wr sREQ (v + d)
          nf <- rd sDEFERN; wr sDEFERN (nf + 1)
        _ -> pure ()   -- item opened but never declared: charged to neither child

-- | Declare the open item DECODE-class and record its staged size. One line at
-- the head of a branch the control flow has already taken; @msiLen@ is a
-- __strict__ record field (@MeshBuffersFFI.hs:630@) already forced by the
-- @peek@ that produced the item.
{-# NOINLINE snClassDec #-}
snClassDec :: Int -> IO ()
snClassDec nbytes = whenArmed $ do
  wr sCLASS 1
  wr sCURKB (fromIntegral nbytes)

-- | Declare the open item REQUEUE-class (capacity-parked, or over the drain
-- budget). @snDeferN@ is the pre-registered detector for the drain-budget
-- confound: a binding budget manufactures a "volume" linearity reading by
-- truncating the loop rather than by the work being linear.
{-# NOINLINE snClassReq #-}
snClassReq :: IO ()
snClassReq = whenArmed $ wr sCLASS 2
