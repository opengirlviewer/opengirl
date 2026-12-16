{-# LANGUAGE BangPatterns #-}
-- | ANIMESH ANIMATION (lane-PET-B, H2, 2026-11-04). PET-PLAN 7ef085af sec 2 stages 11-12;
-- PETB-STEP1 98457f43 (READ OK, Envy [dfb5ba]) + its sec 6 addendum.
--
-- The sim animates an animated-mesh linkset with ObjectAnimation: a SENDER prim (the root or
-- any part of the linkset) and the full list of animations it is playing. The pet's skeleton
-- OWNER is the linkset root ('Viewer.Animesh.animeshOwnerOf'), and the owner is animated
-- exactly like an avatar: its entry in avatarAnimStateRef, keyed by the root's full UUID, is
-- fed by the same 'updateSignaledAnims' the AvatarAnimation callback uses. Tick, promote,
-- fetch re-drive and the animated set already iterate every entry, so nothing downstream
-- changes.
--
-- THREADS. The EQG / replay thread only PUSHES POD into 'inboxRef' (a deep-forced list per
-- sender; the latest list wins). The render thread TAKES the whole inbox and clears it in ONE
-- atomic swap (an EQG write after the swap lands in the next frame's inbox, never lost),
-- resolves sender -> owner over its own nearbyAll snapshot, and writes avatarAnimStateRef
-- under the tick's spine-forced atomicModifyIORef' discipline. Resolving on the EQG thread
-- would force SceneObject thunks from a second thread (CLAUDE.md, the -xn blackhole rule).
-- 'regRef' holds POD only (UUIDs, lists, lids).
--
-- PIN: 'objAnimEnqueue' = FREE (off-frame, POD in / POD out). 'objAnimDrainApply' =
-- PIN_RENDER (forces nearbyAll SceneObject fields; ordered before the anim asset pre-fetch so
-- an owner signaled this frame promotes this frame).
--
-- DEPARTURE: an owner whose root leaves nearbyAll is dropped by the 60-frame prune (OpenGirl.hs,
-- phase 31), whose owner set holds animesh owner roots since lane-PET c2 e8c02f6f. An owner is
-- only (re-)applied while its root is in nearbyAll, so the prune and this module never fight.
-- KillObject (step 1.1) only makes the sender DORMANT here, see 'SenderRt'.
--
-- Opt-out: OPENGIRL_ANIMESH_ANIM=0 gates the APPLY and the fetch only, so the NEGCTL arm still
-- ingests and resolves: its census must read senders > 0 with applied == 0.
module Viewer.AnimeshAnim
  ( animeshAnimEnabled
  , objAnimEnqueue
  , objAnimEnqueueU
  , objAnimNoteUdpBad
  , objAnimNoteKilled
  , objAnimNoteUpdate
  , objAnimDrainApply
  , objAnimWipe
  , objAnimPetOwners
  , objAnimTakePetChange
    -- * Pure core (QuickCheck)
  , AnimList
  , SenderRt(..)
  , regCap
  , retryMin
  , retryMax
  , normaliseAnimList
  , regMerge
  , applyKills
  , applyTouches
  , backoffMiss
  , ownerUnion
  , applyUnions
  ) where

import Viewer.LaunchManifest (maskAvatarId)
import Control.DeepSeq (force)
import Control.Monad (forM_, unless, when)
import Data.Int (Int32)
import Data.IORef
import Data.List (foldl', nub, sortOn)
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import qualified Data.IntSet as IntSet
import qualified Data.Vector as V
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Linear (Quaternion(..))
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID, uuidToString, uuidFromString, isNull)
import Viewer.Animesh (animeshOwnerOf)
import Viewer.AnimationState (AvatarAnimState(..), JointPose(..), emptyAnimState,
                              updateSignaledAnims, resolveJointPoses)
import Viewer.Frame.AvatarBudget (readAvBudgetCheap)
import Viewer.StrictPublish (atomicModifyIORefForced)
import Viewer.SceneTypes (SceneObject(..))

type AnimList = [(String, Int32)]

-- | Render-thread record of one sender. Every field strict; the list is deep-forced before
-- it is stored (Envy item 2).
--
-- STEP 1.1 (build-1 data, Envy [8fda75]): the expensive part of resolving is the UUID fold over
-- nearbyAll (~3 ms on BoxName). It is now needed only for a sender never LOCATED: once found, its
-- lid is kept ('srSenderLid') and re-resolving is a lid lookup checked against the UUID. A sender
-- not located retries on a backoff (30 -> 480 frames), reset at once when a full / compressed
-- ObjectUpdate for its UUID arrives ('objAnimNoteUpdate', UDP side, POD). A KillObject of the
-- sender's or owner's lid makes it DORMANT (no retries, zero cost) instead of deleting its list:
-- the sim may not re-send ObjectAnimation when the pet returns, and a re-sent ObjectUpdate for
-- its UUID revives it. (The 08:57 velvet leg: one killed sender kept drainMsMax at ~3 ms forever.)
data SenderRt = SenderRt
  { srList      :: !AnimList
  , srOwner     :: !(Maybe (LLUUID, Word32))   -- ^ resolved owner (root full UUID, root lid)
  , srSeen      :: !Bool                       -- ^ found in nearbyAll at the last resolve attempt
  , srStamp     :: !Word64                     -- ^ arrival order, for the cap
  , srSenderLid :: !(Maybe Word32)             -- ^ last lid this sender was located at
  , srRetryAt   :: !Int                        -- ^ next frame a fold may look for it (0 = now)
  , srBackoff   :: !Int                        -- ^ next retry interval (frames)
  , srDormant   :: !Bool                       -- ^ killed: no retries until an update revives it
  } deriving (Eq, Show)

retryMin, retryMax :: Int
retryMin = 30
retryMax = 480

-- | The registry and the next arrival stamp.
data RegState = RegState !(Map LLUUID SenderRt) !Word64

-- Census counters (cumulative; render thread only). cDrain* = this census window only (Envy
-- [8512db]: the 30-frame pass folds all of nearbyAll while any sender is unresolved, and the
-- NEGCTL arm resolves too, so ON vs NEGCTL cannot see that cost; reported, not a bar).
data Counters = Counters
  { cMsgs :: !Int, cApplied :: !Int, cReapplied :: !Int, cFetch :: !Int
  , cLastSig :: !(Map LLUUID (Int, Int, Int, Bool))
  , cDrainMaxNs :: !Word64, cDrainSumNs :: !Word64 }

{-# NOINLINE animeshAnimEnabled #-}
animeshAnimEnabled :: Bool
animeshAnimEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_ANIMESH_ANIM"

{-# NOINLINE inboxRef #-}
inboxRef :: IORef (Map LLUUID AnimList)
inboxRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE regRef #-}
regRef :: IORef RegState
regRef = unsafePerformIO (newIORef (RegState Map.empty 0))

{-# NOINLINE countersRef #-}
countersRef :: IORef Counters
countersRef = unsafePerformIO (newIORef (Counters 0 0 0 0 Map.empty 0 0))

-- | STEP 2 (PETB-STEP2 08d85ae6 sec 1 item 1): the PET OWNER set = owner roots resolved, alive in
-- nearbyAll, not dormant, with a non-empty asPlaying. Recomputed on the 30-frame pass while the
-- registry is non-empty, and once more after it empties (a TP wipe), so a stale set never
-- outlives its owners. Render thread only. Readers: the [ANIMUNIT-ORACLE] per-pet compare and
-- (through 'objAnimTakePetChange', change-only) the engine's [S2G-PET] watch.
{-# NOINLINE petOwnersRef #-}
petOwnersRef :: IORef (Set.Set LLUUID)
petOwnersRef = unsafePerformIO (newIORef Set.empty)

-- | The pet set as last changed, not yet taken by the caller (Nothing = no change since).
{-# NOINLINE petChangeRef #-}
petChangeRef :: IORef (Maybe (Set.Set LLUUID))
petChangeRef = unsafePerformIO (newIORef Nothing)

-- | Render thread: the current pet owner set.
objAnimPetOwners :: IO (Set.Set LLUUID)
objAnimPetOwners = readIORef petOwnersRef
{-# INLINE objAnimPetOwners #-}

-- | Render thread: the pet set if it changed since the last take. The caller pushes it to the
-- engine witness, so the FFI fires only on a change (this module stays FFI-free).
objAnimTakePetChange :: IO (Maybe (Set.Set LLUUID))
objAnimTakePetChange = atomicModifyIORef' petChangeRef (\c -> (Nothing, c))
{-# INLINE objAnimTakePetChange #-}

-- | Most senders the registry keeps; the oldest-stamped go first.
regCap :: Int
regCap = 512
{-# INLINE regCap #-}

-- | Canonical anim keys (the same 'uuidToString' form the AvatarAnimation path stores, so the
-- asset map and the fetch agree), invalid ids dropped, the whole list forced.
normaliseAnimList :: [(String, Int)] -> AnimList
normaliseAnimList anims =
  -- 'uuidFromString' reads "" as the NULL uuid (animesh-anim-selftest, petb-8c08de62): a null
  -- anim can never be fetched or played, so it is dropped like any other malformed id.
  force [ (uuidToString u, fromIntegral sq) | (s, sq) <- anims, Just u <- [uuidFromString s], not (isNull u) ]
{-# INLINE normaliseAnimList #-}

-- | EQG thread (string form, as the EQG decoder hands it over). POD only: parse, force,
-- publish (latest list wins per sender).
objAnimEnqueue :: String -> [(String, Int)] -> IO ()
objAnimEnqueue senderStr anims = case uuidFromString senderStr of
  Nothing -> pure ()
  Just !sender -> publish sender (normaliseAnimList anims)
{-# INLINE objAnimEnqueue #-}

-- | UDP thread (High #30, the transport every capture uses; PETB-P0-RESULT d73a4def).
objAnimEnqueueU :: LLUUID -> [(LLUUID, Int32)] -> IO ()
objAnimEnqueueU sender anims = publish sender (force [ (uuidToString a, s) | (a, s) <- anims, not (isNull a) ])
{-# INLINE objAnimEnqueueU #-}

publish :: LLUUID -> AnimList -> IO ()
publish !sender !lst =
  atomicModifyIORef' inboxRef $ \m ->
    let !m' = Map.insert sender lst m in Map.size m' `seq` (m', ())
{-# INLINE publish #-}

-- | A High #30 body whose length fits neither shape (UDP thread). Census: udpBad=.
objAnimNoteUdpBad :: IO ()
objAnimNoteUdpBad = atomicModifyIORef' udpBadRef (\n -> (n + 1, ()))
{-# INLINE objAnimNoteUdpBad #-}

{-# NOINLINE udpBadRef #-}
udpBadRef :: IORef Int
udpBadRef = unsafePerformIO (newIORef 0)

-- | UDP-side watch sets, published by the render thread when they change (POD): the lids whose
-- KillObject matters (located senders + owner roots) and the UUIDs whose ObjectUpdate matters
-- (senders never located, or dormant).
{-# NOINLINE watchRef #-}
watchRef :: IORef (IntSet.IntSet, Set.Set LLUUID)
watchRef = unsafePerformIO (newIORef (IntSet.empty, Set.empty))

-- | UDP -> render POD queues (same shape as the palette-invalidation queue: the UDP thread only
-- appends, the render thread swaps them out).
{-# NOINLINE killInboxRef #-}
killInboxRef :: IORef [Word32]
killInboxRef = unsafePerformIO (newIORef [])

{-# NOINLINE touchInboxRef #-}
touchInboxRef :: IORef [(LLUUID, Word32)]
touchInboxRef = unsafePerformIO (newIORef [])

-- | UDP thread, KillObject: queue only the watched lids. Frees nothing.
objAnimNoteKilled :: [Word32] -> IO ()
objAnimNoteKilled ids = do
  (wl, _) <- readIORef watchRef
  unless (IntSet.null wl) $ do
    let hits = force [ l | l <- ids, IntSet.member (fromIntegral l) wl ]
    unless (null hits) $ atomicModifyIORef' killInboxRef (\k -> let !k' = hits ++ k in (k', ()))
{-# INLINE objAnimNoteKilled #-}

-- | UDP thread, one full / compressed ObjectUpdate: queue it when its UUID is watched.
-- The wake for a returning or lid-changed pet relies on a full / compressed update arriving,
-- which holds because we keep no object cache (UdpCircuit.hs ~:3078 answers every cached probe
-- with RequestMultipleObjects). If a VOCache ever lands, the cached-hit path must call this too.
objAnimNoteUpdate :: LLUUID -> Word32 -> IO ()
objAnimNoteUpdate !u !lid = do
  (_, wu) <- readIORef watchRef
  unless (Set.null wu) $
    when (Set.member u wu) $ atomicModifyIORef' touchInboxRef (\t -> let !t' = (u, lid) : t in (t', ()))
{-# INLINE objAnimNoteUpdate #-}

-- | TP wipe: the destination region re-signals. Empties the inboxes, the registry and the watch.
objAnimWipe :: IO ()
objAnimWipe = do
  atomicModifyIORef' inboxRef (const (Map.empty, ()))
  atomicModifyIORef' killInboxRef (const ([], ()))
  atomicModifyIORef' touchInboxRef (const ([], ()))
  atomicModifyIORef' regRef (\(RegState _ n) -> (RegState Map.empty n, ()))
  atomicModifyIORef' watchRef (const ((IntSet.empty, Set.empty), ()))
{-# INLINE objAnimWipe #-}

-- | Kills: a sender whose own or owner lid died goes DORMANT (list kept, no retries).
applyKills :: IntSet.IntSet -> Map LLUUID SenderRt -> Map LLUUID SenderRt
applyKills killed
  | IntSet.null killed = id
  | otherwise = Map.map (\e -> if hit (srSenderLid e) || hit (fmap snd (srOwner e))
                                 then e { srDormant = True, srOwner = Nothing } else e)
  where hit = maybe False (\l -> IntSet.member (fromIntegral l) killed)
{-# INLINE applyKills #-}

-- | Updates for watched UUIDs: record the lid, wake a dormant sender, make it due now.
applyTouches :: [(LLUUID, Word32)] -> Map LLUUID SenderRt -> Map LLUUID SenderRt
applyTouches ts reg = foldl' (\r (u, l) -> Map.adjust (\e -> e { srSenderLid = Just l, srDormant = False
                                                               , srRetryAt = 0, srBackoff = retryMin }) u r)
                             reg ts
{-# INLINE applyTouches #-}

-- | A failed attempt: wait 'srBackoff', then double it up to 'retryMax'.
backoffMiss :: Int -> SenderRt -> SenderRt
backoffMiss frame e = e { srRetryAt = frame + srBackoff e, srBackoff = min retryMax (2 * srBackoff e) }
{-# INLINE backoffMiss #-}

-- | Merge a drained inbox into the registry: a new list replaces the old one and keeps the
-- cached owner and lid (and wakes a dormant sender, due now); a new sender starts unresolved
-- and due now. Over 'regCap', the oldest-stamped go.
regMerge :: Word64 -> Map LLUUID AnimList -> Map LLUUID SenderRt -> (Map LLUUID SenderRt, Word64)
regMerge next0 inbox reg0 =
  let step (!r, !n) s l = (Map.alter (Just . upd) s r, n + 1)
        where upd (Just e) = e { srList = l, srStamp = n, srDormant = False, srRetryAt = 0, srBackoff = retryMin }
              upd Nothing  = SenderRt l Nothing False n Nothing 0 retryMin False
      (reg1, next1) = Map.foldlWithKey' step (reg0, next0) inbox
      excess = Map.size reg1 - regCap
      reg2 | excess <= 0 = reg1
           | otherwise = foldl' (flip Map.delete) reg1
                           (take excess (map fst (sortOn (srStamp . snd) (Map.toList reg1))))
  in (reg2, next1)
{-# INLINE regMerge #-}

-- | Per owner: the union of every resolved sender's latest list. An owner whose senders all
-- sent an empty list is PRESENT with an empty map (that is the stop-all). A duplicate anim
-- keeps the lowest sender UUID's sequence id.
ownerUnion :: Map LLUUID SenderRt -> Map LLUUID (Map String Int32)
ownerUnion = Map.foldl' add Map.empty
  where add !acc e = case srOwner e of
          Nothing      -> acc
          Just (ou, _) -> Map.insertWith (\new old -> Map.union old new) ou (Map.fromList (srList e)) acc
{-# INLINE ownerUnion #-}

-- | Apply owner unions to the anim-state map. An owner whose signaled set already equals its
-- union is untouched (repeat applies are no-ops). Returns the new map, the newly started anim
-- ids, the number applied and how many of those had no entry (re-applied after a prune).
applyUnions :: [(LLUUID, Map String Int32)] -> Map LLUUID AvatarAnimState
            -> (Map LLUUID AvatarAnimState, [String], Int, Int)
applyUnions unions m0 = foldl' step (m0, [], 0, 0) unions
  where
    step (!acc, ss, !na, !nr) (ou, u) = case Map.lookup ou acc of
      Just st | asSignaled st == u -> (acc, ss, na, nr)
      mst -> let (new, starts, _stops) = updateSignaledAnims (fromMaybe emptyAnimState mst) (Map.toList u)
             in (Map.insert ou new acc, starts ++ ss, na + 1, if isNothing mst then nr + 1 else nr)
{-# INLINE applyUnions #-}

-- | Render thread, once per frame, immediately before the anim asset pre-fetch.
objAnimDrainApply :: Int -> Map Word32 SceneObject -> IORef (Map LLUUID AvatarAnimState)
                  -> (LLUUID -> IO Bool) -> IO ()
objAnimDrainApply frame nearbyAll animStateRef requestAnim = do
  tD0 <- getMonotonicTimeNSec
  drainApply frame nearbyAll animStateRef requestAnim
  when (frame `mod` 30 == 17) $ petPass nearbyAll animStateRef
  tD1 <- getMonotonicTimeNSec
  let !dt = tD1 - tD0
  modifyIORef' countersRef $ \c -> c { cDrainMaxNs = max dt (cDrainMaxNs c), cDrainSumNs = cDrainSumNs c + dt }
  when (frame `mod` 240 == 113) $ census frame animStateRef

drainApply :: Int -> Map Word32 SceneObject -> IORef (Map LLUUID AvatarAnimState)
           -> (LLUUID -> IO Bool) -> IO ()
drainApply frame nearbyAll animStateRef requestAnim = do
  -- Take AND clear each queue in one op (Envy item 1).
  kills   <- atomicModifyIORef' killInboxRef (\k -> ([], k))
  touches <- atomicModifyIORef' touchInboxRef (\t -> ([], t))
  inbox   <- atomicModifyIORef' inboxRef (\i -> (Map.empty, i))
  RegState reg0 next0 <- readIORef regRef
  let periodic = frame `mod` 30 == 17
      quiet = Map.null inbox && null kills && null touches && (Map.null reg0 || not periodic)
  unless quiet $ do
    let regA = applyTouches touches (applyKills (IntSet.fromList (map fromIntegral kills)) reg0)
        (reg1, next1) = regMerge next0 inbox regA
        ownerAlive (ou, ol) = maybe False ((== ou) . soFullID) (Map.lookup ol nearbyAll)
        -- Located at its cached lid: a Map lookup, the UUID check guards lid reuse.
        atLid s e = case srSenderLid e of
          Just l | Just so <- Map.lookup l nearbyAll, soFullID so == s -> Just so
          _ -> Nothing
        -- Who gets an attempt: not dormant, unresolved or its owner gone from nearbyAll (Envy
        -- item 3), and due (a new list / an update made it due now, or the 30-frame pass).
        unsettled e = maybe True (not . ownerAlive) (srOwner e)
        tries = Map.filterWithKey (\s e -> not (srDormant e) && unsettled e
                                           && (srRetryAt e == 0 || Map.member s inbox || periodic)) reg1
        -- The UUID fold, only for senders never located and past their backoff.
        foldWant = Map.keysSet (Map.filter (\e -> isNothing (srSenderLid e) && srRetryAt e <= frame) tries)
        found | Set.null foldWant = Map.empty
              | otherwise = Map.foldl' (\acc so -> let u = soFullID so
                                                   in if Set.member u foldWant then Map.insert u so acc else acc)
                                       Map.empty nearbyAll
        resolve s e
          | not (Map.member s tries) = e
          | otherwise = case maybe (Map.lookup s found) Just (atLid s e) of
              Nothing
                | Set.member s foldWant -> backoffMiss frame e { srOwner = Nothing, srSeen = False }
                -- Lid known, not in nearbyAll (out of range): the next 30-frame pass looks again.
                | otherwise -> e { srOwner = Nothing, srSeen = False, srRetryAt = max 1 (srRetryAt e) }
              Just so -> let !sl = soLocalID so in case animeshOwnerOf nearbyAll so of
                Nothing -> backoffMiss frame e { srOwner = Nothing, srSeen = True, srSenderLid = Just sl }
                Just o  -> let !ou = soFullID o; !ol = soLocalID o
                           in e { srOwner = Just (ou, ol), srSeen = True, srSenderLid = Just sl
                                , srRetryAt = 0, srBackoff = retryMin }
        !reg2 = Map.mapWithKey resolve reg1
        liveOwners = Map.fromList [ (ou, ()) | e <- Map.elems reg2, Just o@(ou, _) <- [srOwner e], ownerAlive o ]
        unions = [ (ou, u) | (ou, u) <- Map.toList (ownerUnion reg2), Map.member ou liveOwners ]
        -- Watch sets for the UDP side: kill-relevant lids, update-relevant UUIDs.
        !wLids = IntSet.fromList (concat [ [ fromIntegral l | Just l <- [srSenderLid e] ]
                                           ++ [ fromIntegral ol | Just (_, ol) <- [srOwner e] ]
                                         | e <- Map.elems reg2, not (srDormant e) ])
        !wUuids = Map.keysSet (Map.filter (\e -> isNothing (srOwner e)) reg2)
    atomicModifyIORef' regRef $ \(RegState _ _) -> (RegState reg2 next1, ())
    (oldL, oldU) <- readIORef watchRef
    when (oldL /= wLids || oldU /= wUuids) $ atomicModifyIORef' watchRef (const ((wLids, wUuids), ()))
    (starts, na, nr) <-
      if not animeshAnimEnabled || null unions then pure ([], 0, 0) else
        atomicModifyIORefForced animStateRef $ \m ->
          let (m', ss, a, r) = applyUnions unions m
              spn = Map.size m'
          in spn `seq` (m', (ss, a, r))
    let startIds = nub [ u | s <- starts, Just u <- [uuidFromString s] ]
    fetched <- if animeshAnimEnabled then mapM requestAnim startIds else pure []
    modifyIORef' countersRef $ \c -> c { cMsgs = cMsgs c + Map.size inbox
                                       , cApplied = cApplied c + na, cReapplied = cReapplied c + nr
                                       , cFetch = cFetch c + length (filter id fetched) }

-- | The 30-frame pet-set pass (inside the timed drain, so its cost shows in drainMs). Zero work
-- while the registry and the last set are both empty (a scene with no pets).
petPass :: Map Word32 SceneObject -> IORef (Map LLUUID AvatarAnimState) -> IO ()
petPass nearbyAll animStateRef = do
  RegState reg _ <- readIORef regRef
  old <- readIORef petOwnersRef
  unless (Map.null reg && Set.null old) $ do
    m <- readIORef animStateRef
    let alive (ou, ol) = maybe False ((== ou) . soFullID) (Map.lookup ol nearbyAll)
        playing ou = maybe False (not . Map.null . asPlaying) (Map.lookup ou m)
        !new = Set.fromList [ ou | e <- Map.elems reg, not (srDormant e)
                                 , Just o@(ou, _) <- [srOwner e], alive o, playing ou ]
    when (new /= old) $ do
      writeIORef petOwnersRef new
      writeIORef petChangeRef (Just new)

-- | [ANIMESH-ANIM] census, 1 frame in 240; silent while the registry is empty. Per-owner lines
-- print when an owner's (senders, signaled, playing) changes.
census :: Int -> IORef (Map LLUUID AvatarAnimState) -> IO ()
census frame animStateRef = do
  RegState reg _ <- readIORef regRef
  c0 <- readIORef countersRef
  -- The drain window always restarts here, printed or not.
  writeIORef countersRef c0 { cDrainMaxNs = 0, cDrainSumNs = 0 }
  unless (Map.null reg) $ do
    m <- readIORef animStateRef
    -- Avatar-budget tier (PETB-STEP2 amend b): this frame's cheap set; an owner not in it is full.
    cheap <- readAvBudgetCheap
    pets <- readIORef petOwnersRef
    let c = c0
    udpBad <- readIORef udpBadRef
    let owners = Map.fromListWith (+) [ (ou, (1 :: Int)) | e <- Map.elems reg, Just (ou, _) <- [srOwner e] ]
        resolved = Map.size (Map.filter (\e -> not (isNothing (srOwner e))) reg)
        notAnimesh = Map.size (Map.filter (\e -> isNothing (srOwner e) && srSeen e && not (srDormant e)) reg)
        pending = Map.size (Map.filter (\e -> isNothing (srOwner e) && not (srSeen e) && not (srDormant e)) reg)
        dormant = Map.size (Map.filter srDormant reg)
        ownerEntries = Map.size (Map.restrictKeys m (Map.keysSet owners))
        isCheap ou = Set.member ou cheap
        sig ou = case Map.lookup ou m of
          Nothing -> (owners Map.! ou, -1, -1, isCheap ou)
          Just st -> (owners Map.! ou, Map.size (asSignaled st), Map.size (asPlaying st), isCheap ou)
        sigNow = Map.mapWithKey (\ou _ -> sig ou) owners
    putStrLn $ "[ANIMESH-ANIM] f=" ++ show frame ++ " senders=" ++ show (Map.size reg)
      ++ " resolved=" ++ show resolved ++ " pending=" ++ show pending ++ " dormant=" ++ show dormant
      ++ " notAnimesh=" ++ show notAnimesh ++ " owners=" ++ show (Map.size owners)
      ++ " ownerEntries=" ++ show ownerEntries ++ " avEntries=" ++ show (Map.size m - ownerEntries)
      ++ " msgs=" ++ show (cMsgs c) ++ " applied=" ++ show (cApplied c)
      ++ " reapplied=" ++ show (cReapplied c) ++ " fetchReq=" ++ show (cFetch c)
      ++ " udpBad=" ++ show udpBad ++ " pets=" ++ show (Set.size pets)
      ++ " drainMsMax=" ++ showMs (cDrainMaxNs c) ++ " drainMsSum=" ++ showMs (cDrainSumNs c)
      ++ " enabled=" ++ (if animeshAnimEnabled then "1" else "0")
    forM_ (Map.toList sigNow) $ \(ou, s@(ns, nsig, npl, chp)) ->
      when (Map.lookup ou (cLastSig c) /= Just s) $ do
        let posed = maybe 0 posedJoints (Map.lookup ou m)
        putStrLn $ "[ANIMESH-ANIM] OWNER o=" ++ maskAvatarId (uuidToString ou) ++ " senders=" ++ show ns
          ++ " signaled=" ++ show nsig ++ " playing=" ++ show npl ++ " posedJoints=" ++ show posed
          ++ " tier=" ++ (if chp then "cheap" else "full")
    modifyIORef' countersRef (\cc -> cc { cLastSig = sigNow })
    hFlush stdout

showMs :: Word64 -> String
showMs ns = showFFloat (Just 3) (fromIntegral ns / 1.0e6 :: Double) ""

-- | Joints whose resolved rotation is more than ~1 degree from identity (rest). Census only.
posedJoints :: AvatarAnimState -> Int
posedJoints st
  | Map.null (asPlaying st) = 0
  | otherwise = V.length (V.filter (\p -> let Quaternion w _ = jpRotation p in abs w < 0.99996)
                                   (resolveJointPoses st))
