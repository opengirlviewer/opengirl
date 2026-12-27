-- strict-publish-selftest (lane-BUY 2026-12-04, selector-thunk sweep step 2): Viewer.StrictPublish.
--
-- HEAP cases (GHC.Exts.Heap, nothing forced by the check): after each forced-publish writer, the IORef's
-- root is a constructor with 0 unevaluated closures reachable; the paired NEG arm writes the same value
-- with atomicModifyIORef' (or a plain atomicWriteIORef of a thunk) and MUST show the thunk at the root,
-- or the oracle is not discriminating and the run FAILS.
-- CONCURRENT cases: 4 threads x 2000 writes (forkOn, one gate): a Map (every insert applied, none lost,
-- lost CAS attempts > 0 so the race really ran) and an Int counter (the casMutVar# pointer-compare
-- livelock pin: must finish under a 60 s cap). NEG: read / yield / write without a CAS loses updates.
-- Template: app/RlvB2Selftest.hs (lane-HPSCENE, cases 4 and 6). PURE ASCII.
--
-- Sweep batch 1 (P1-P5): one HEAP case per converted ref, on the real payload type and its real producer
-- (decodeVisualParams, updateSignaledAnims, uuidToString), with the call-site lambda copied verbatim (file named
-- per case; the grep gate pins that the call site itself uses the forced helper). POS = root evaluated; the
-- reachable thunk count is PRINTED as elemThunks, which is condition (b)'s per-ref picture (the helper forces
-- WHNF, not elements). Each P case has a NEG arm through atomicModifyIORef' that must show the selector at the root.
-- R1 pins the residual batch 1 leaves on purpose: a render-side drain still written with atomicModifyIORef'.
-- Batch 1b (Q1-Q4 + NEG): hs-render's writers of the same refs, lambdas verbatim; R2 = R1 with the drain forced
-- (no selector left). P5K names P5's element thunks by forcing only the asSignaled String keys.
-- Batch 2 (C3 + C3N): the avatarAnimStateRef LOST-UPDATE race, hs-render's restrictKeys / adjust writes vs the UDP
-- writer's CAS on two threads; POS (forced CAS) loses no UDP avatar, NEG (modifyIORef') must lose some.
-- C4 + C4N: the same race on TeleportHandler's live TP wipe (one CAS vs the old readIORef / writeIORef $! pair).
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RankNTypes #-}
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkOn, getNumCapabilities, newEmptyMVar, putMVar, readMVar, setNumCapabilities,
                           takeMVar, yield)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, replicateM_)
import qualified Data.ByteString as BS
import Data.Int (Int32)
import qualified Data.IntSet as IntSet
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Data.Word (Word8, Word32)
import qualified GHC.Exts.Heap as H
import Linear (V3 (..))
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, stdout)
import System.Timeout (timeout)

import LLCommon.UUID (LLUUID (..), uuidToString)
import Viewer.AnimationState (AvatarAnimState (..), emptyAnimState, updateSignaledAnims)
import Viewer.StrictPublish
import Viewer.VisualParams (AvatarDistortions (..), decodeVisualParams)

data Rec = Rec !Int !(Map.Map Int Int)

-- | A lazy Rec the caller has NOT forced (NOINLINE so the call stays an unevaluated application).
{-# NOINLINE mkLazyRec #-}
mkLazyRec :: Int -> Rec
mkLazyRec n = Rec (sum [1 .. n]) (Map.fromList [(i, i) | i <- [1 .. n]])

-- | Unevaluated closures reachable from a value, WITHOUT forcing anything (RlvB2Selftest's walk).
thunksIn :: a -> IO (Int, String)
thunksIn x0 = go [H.asBox x0] (0 :: Int) 0 "-"
  where
    go [] _ n fk = pure (n, fk)
    go _ seen n fk | seen > 2000000 = pure (n, fk)
    go (H.Box b : rest) seen n fk = do
      c <- H.getClosureData b
      let hit k = go rest (seen + 1) (n + 1) (if fk == "-" then k ++ "@" ++ show seen else fk)
      case c of
        H.ThunkClosure{}                       -> hit "THUNK"
        H.APClosure{}                          -> hit "AP"
        H.SelectorClosure{}                    -> hit "SELECTOR"
        H.APStackClosure{}                     -> hit "AP_STACK"
        H.BlackholeClosure{ H.indirectee = i } -> go (i : rest) (seen + 1) n fk
        H.IndClosure{ H.indirectee = i }       -> go (i : rest) (seen + 1) n fk
        H.ConstrClosure{ H.ptrArgs = ps }      -> go (ps ++ rest) (seen + 1) n fk
        -- boxed arrays (a Data.Vector payload): walk the elements too (batch 1, P2)
        H.MutArrClosure{ H.mccPayload = ps }      -> go (ps ++ rest) (seen + 1) n fk
        H.SmallMutArrClosure{ H.mccPayload = ps } -> go (ps ++ rest) (seen + 1) n fk
        _                                      -> go rest (seen + 1) n fk

-- | The closure kind at the root, indirections followed.
rootKind :: a -> IO String
rootKind x0 = go (H.asBox x0) (0 :: Int)
  where
    go (H.Box b) d = do
      c <- H.getClosureData b
      case c of
        H.BlackholeClosure{ H.indirectee = i } | d < 16 -> go i (d + 1)
        H.IndClosure{ H.indirectee = i }       | d < 16 -> go i (d + 1)
        H.ConstrClosure{}   -> pure "constr"
        H.SelectorClosure{} -> pure "SELECTOR-THUNK"
        H.ThunkClosure{}    -> pure "THUNK"
        H.APClosure{}       -> pure "AP-THUNK"
        _                   -> pure "other"

-- | One HEAP line: the root kind + reachable thunks of what the IORef holds right now.
heapOf :: IORef a -> IO (String, Int, String)
heapOf ref = do
  v <- readIORef ref
  k <- rootKind v
  (n, fk) <- thunksIn v
  pure (k, n, fk)

report :: IORef (Int, Int) -> String -> Bool -> String -> IO ()
report tally name ok detail = do
  modifyIORef' tally (\(a, b) -> if ok then (a + 1, b) else (a, b + 1))
  putStrLn ("[SPSELF] " ++ name ++ " ok=" ++ show ok ++ " " ++ detail)
  hFlush stdout

posHeap :: IORef (Int, Int) -> String -> IORef a -> IO ()
posHeap tally name ref = do
  (k, n, fk) <- heapOf ref
  report tally name (k == "constr" && n == 0) ("root=" ++ k ++ " thunks=" ++ show n ++ " first=" ++ fk)

negHeap :: IORef (Int, Int) -> String -> IORef a -> IO ()
negHeap tally name ref = do
  (k, n, fk) <- heapOf ref
  report tally name (k /= "constr" && n >= 1) ("root=" ++ k ++ " thunks=" ++ show n ++ " first=" ++ fk
                                               ++ " (NEG: must show the thunk)")

-- | Batch-1 POS: the root is evaluated (what batch 1 changes). Reachable thunks are PRINTED as elemThunks, not
-- failed on: condition (b) asks for that picture per ref.
posRoot :: IORef (Int, Int) -> String -> IORef a -> IO ()
posRoot tally name ref = do
  (k, n, fk) <- heapOf ref
  report tally name (k == "constr") ("root=" ++ k ++ " elemThunks=" ++ show n ++ " first=" ++ fk)

-- | A sender / anim id built lazily, as a packet parse leaves it (NOINLINE: the call stays an application).
{-# NOINLINE mkLazyId #-}
mkLazyId :: Int -> LLUUID
mkLazyId n = LLUUID (BS.pack [fromIntegral (n + i) | i <- [0 .. 15 :: Int]])

-- | The write a call site does: atomicModifyIORefForced (POS) or atomicModifyIORef' (NEG).
type Publish = forall a. IORef a -> (a -> (a, ())) -> IO ()

-- | src/Viewer/CallbackWiring.hs ucOnAppearance, its three publishes in their order (bodies verbatim).
appearanceReplica :: Publish -> LLUUID -> [Word8] -> Maybe (V3 Float) -> IORef (Map.Map LLUUID AvatarDistortions)
                  -> IORef [LLUUID] -> IORef [LLUUID] -> IO ()
appearanceReplica publish senderId vpBytes mHover avatarDistortionsRef paletteInvalidQueueRef avatarSlotFeedQueueRef = do
  let !distortions = (decodeVisualParams vpBytes)
        { adAppearanceHover = case mHover of { Just (V3 _ _ hz) -> hz; Nothing -> 0 } }
  _ <- evaluate (V.foldl' (\a (V3 x y z) -> a + x + y + z) 0 (adScales distortions))
  _ <- evaluate (V.foldl' (\a (V3 x y z) -> a + x + y + z) 0 (adOffsets distortions))
  publish avatarDistortionsRef (\m -> (Map.insert senderId distortions m, ()))
  publish paletteInvalidQueueRef (\q -> (senderId : q, ()))
  publish avatarSlotFeedQueueRef (\q -> (senderId : q, ()))

-- | src/Viewer/CallbackWiring.hs ucOnAnimation, the avatarAnimStateRef publish (body verbatim).
animReplica :: Publish -> LLUUID -> [(LLUUID, Int32)] -> IORef (Map.Map LLUUID AvatarAnimState) -> IO ()
animReplica publish senderId anims avatarAnimStateRef = do
  let animStrs = [(uuidToString aid, sid) | (aid, sid) <- anims]
  publish avatarAnimStateRef $ \stMap ->
    let old = maybe emptyAnimState id (Map.lookup senderId stMap)
        (new, _starts, _stops) = updateSignaledAnims old animStrs
        !result = Map.insert senderId new stMap
    in (result, ())

-- | Run k threads (one per capability), each doing @act i@; all start from one gate. Nothing if the cap passes.
runThreads :: Int -> (Int -> IO a) -> IO (Maybe [a])
runThreads k act = timeout 60000000 $ do
  gate <- newEmptyMVar
  dones <- forM [0 .. k - 1] $ \i -> do
    d <- newEmptyMVar
    _ <- forkOn i (readMVar gate >> act i >>= putMVar d)
    pure d
  putMVar gate ()
  mapM takeMVar dones

-- | Distinct avatar ids for the race cases (mkLazyId wraps at 256): tag byte, then n big-endian.
mkRaceId :: Word8 -> Int -> LLUUID
mkRaceId tag n = LLUUID (BS.pack ([tag, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)] ++ replicate 13 0xA5))

type AnimMap = Map.Map LLUUID AvatarAnimState

-- | Batch 2 race (see the C3 comment in main). @renderOp ref keep self@ is one hs-render step; it returns the CAS
-- attempts it lost (atomicModifyIORefForced_ IS atomicModifyIORefForcedCounted with the count dropped; NEG = 0).
-- POS passes iff no UDP avatar is lost, junk is gone, self is kept, and lost CAS (UDP + render) > 0 (the race ran);
-- NEG passes iff at least one UDP avatar is lost.
animRaceCase :: IORef (Int, Int) -> String -> Bool -> (IORef AnimMap -> Set.Set LLUUID -> LLUUID -> IO Int) -> IO ()
animRaceCase tally name pos renderOp = do
  let nUdp = 2000
      selfId = mkRaceId 2 0
      junkId = mkRaceId 3 0
      udpIds = map (mkRaceId 1) [0 .. nUdp - 1]
      keep = Set.fromList (selfId : udpIds)
  _ <- evaluate (Set.size keep)
  ref <- newIORef (Map.fromList [(selfId, emptyAnimState), (junkId, emptyAnimState)])
  doneR <- newIORef False
  out <- runThreads 2 $ \t ->
    if t == 0
      then do
        lostR <- newIORef (0 :: Int)
        let counted :: Publish
            counted r f = do (x, l) <- atomicModifyIORefForcedCounted r f
                             modifyIORef' lostR (+ l)
                             pure x
        forM_ (zip [0 ..] udpIds) $ \(j, u) -> animReplica counted u [(mkLazyId j, 1)] ref
        atomicWriteIORef doneR True
        l <- readIORef lostR
        pure (l, 0)
      else
        let go !n !lost = do d <- readIORef doneR
                             if d then pure (lost, n)
                                  else do l <- renderOp ref keep selfId
                                          go (n + 1) (lost + l)
        in go (0 :: Int) (0 :: Int)
  case out of
    Just [(udpLost, _), (renderLost, renderIters)] -> do
      m <- readIORef ref
      kind <- rootKind m
      let missing = length (filter (`Map.notMember` m) udpIds)
          junkGone = Map.notMember junkId m
          selfKept = Map.member selfId m
          detail = "udpAdded=" ++ show nUdp ++ " missing=" ++ show missing ++ " udpLostCAS=" ++ show udpLost
                   ++ " renderLostCAS=" ++ show renderLost ++ " renderIters=" ++ show renderIters ++ " junkGone=" ++ show junkGone
                   ++ " selfKept=" ++ show selfKept ++ " root=" ++ kind
      if pos
        then report tally name (missing == 0 && junkGone && selfKept && udpLost + renderLost > 0 && renderIters > 0
                                && kind == "constr") detail
        else report tally name (missing > 0) (detail ++ " (NEG: must lose updates)")
    _ -> report tally name False "TIMEOUT 60 s"

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  setNumCapabilities 4
  caps <- getNumCapabilities
  putStrLn ("[SPSELF] start caps=" ++ show caps)
  tally <- newIORef (0, 0)
  let base = Rec 0 Map.empty
      step (Rec c m) = Rec (c + 1) (Map.insert c c m)

  -- H1: a strict record. POS = atomicModifyIORefForced_; NEG = atomicModifyIORef'.
  r1 <- newIORef base
  atomicModifyIORefForced_ r1 step
  posHeap tally "H1 record atomicModifyIORefForced_" r1
  r1n <- newIORef base
  atomicModifyIORef' r1n (\x -> (step x, ()))
  negHeap tally "H1N record atomicModifyIORef'" r1n

  -- H2: a Data.Map.Strict payload with a result. POS returns the old size, forced.
  r2 <- newIORef (Map.fromList [(i, i) | i <- [1 .. 100 :: Int]])
  oldSize <- atomicModifyIORefForced r2 (\m -> (Map.insert 0 0 m, Map.size m))
  (k2, n2, f2) <- heapOf r2
  sz2 <- Map.size <$> readIORef r2
  report tally "H2 map atomicModifyIORefForced" (k2 == "constr" && n2 == 0 && oldSize == 100 && sz2 == 101)
    ("root=" ++ k2 ++ " thunks=" ++ show n2 ++ " first=" ++ f2 ++ " result=" ++ show oldSize ++ " size=" ++ show sz2)
  r2n <- newIORef (Map.fromList [(i, i) | i <- [1 .. 100 :: Int]])
  _ <- atomicModifyIORef' r2n (\m -> (Map.insert 0 0 m, Map.size m))
  negHeap tally "H2N map atomicModifyIORef'" r2n

  -- H3: a value built lazily by the caller. POS = atomicWriteIORefForced; NEG = atomicWriteIORef.
  nIn <- evaluate (length (show caps) * 50)   -- a runtime Int, so mkLazyRec's call is not constant-folded
  r3 <- newIORef base
  atomicWriteIORefForced r3 (mkLazyRec nIn)
  posHeap tally "H3 lazy value atomicWriteIORefForced" r3
  r3n <- newIORef base
  atomicWriteIORef r3n (mkLazyRec nIn)
  negHeap tally "H3N lazy value atomicWriteIORef" r3n

  -- P1 ucTerseMovedRef (src/Viewer/UdpCircuit.hs parseTerseBlob): IntSet, udp-recv -> hs-render drain. An IntSet
  -- holds no thunk once at WHNF, so the POS here is the strict one (thunks=0).
  let localId = fromIntegral nIn :: Word32
      terseStep s = (IntSet.insert (fromIntegral localId) s, ())
  p1 <- newIORef (IntSet.fromList [1 .. 50])
  atomicModifyIORefForced p1 terseStep
  posHeap tally "P1 ucTerseMovedRef IntSet forced" p1
  p1n <- newIORef (IntSet.fromList [1 .. 50])
  atomicModifyIORef' p1n terseStep
  negHeap tally "P1N ucTerseMovedRef IntSet atomicModifyIORef'" p1n

  -- P2-P4: the AvatarAppearance callback; one lazily built sender id per arm, 253 visual-param bytes, a hover height.
  let vp = replicate 253 (fromIntegral nIn) :: [Word8]
      hov = Just (V3 0 0 (fromIntegral nIn / 1000))
  pd <- newIORef Map.empty
  pp <- newIORef []
  ps <- newIORef []
  appearanceReplica atomicModifyIORefForced (mkLazyId nIn) vp hov pd pp ps
  posRoot tally "P2 avatarDistortionsRef Map forced" pd
  posRoot tally "P3 paletteInvalidQueueRef [LLUUID] forced" pp
  posRoot tally "P4 avatarSlotFeedQueueRef [LLUUID] forced" ps
  pdn <- newIORef Map.empty
  ppn <- newIORef []
  psn <- newIORef []
  appearanceReplica atomicModifyIORef' (mkLazyId (nIn + 1)) vp hov pdn ppn psn
  negHeap tally "P2N avatarDistortionsRef atomicModifyIORef'" pdn
  negHeap tally "P3N paletteInvalidQueueRef atomicModifyIORef'" ppn
  negHeap tally "P4N avatarSlotFeedQueueRef atomicModifyIORef'" psn

  -- P5 avatarAnimStateRef: the AvatarAnimation callback, two anims signalled, ids built lazily.
  let anims k = [(mkLazyId (k + 10), 1), (mkLazyId (k + 20), 2)]
  pa <- newIORef Map.empty
  animReplica atomicModifyIORefForced (mkLazyId nIn) (anims nIn) pa
  posRoot tally "P5 avatarAnimStateRef Map forced" pa
  pan <- newIORef Map.empty
  animReplica atomicModifyIORef' (mkLazyId (nIn + 1)) (anims (nIn + 1)) pan
  negHeap tally "P5N avatarAnimStateRef atomicModifyIORef'" pan

  -- R1 (the residual batch 1 leaves on purpose): hs-render's queue drain is still atomicModifyIORef' ([], q),
  -- so the ref holds a SELECTOR after it; the next forced UDP cons keeps that selector as its tail, and
  -- hs-render's next drain forces it. Expect root=constr with the first reachable thunk a SELECTOR.
  rq <- newIORef [mkLazyId nIn]
  _ <- atomicModifyIORef' rq (\q -> ([], q))
  h <- evaluate (mkLazyId (nIn + 2))   -- an evaluated head, as at the call site (Map.insert forced it first)
  atomicModifyIORefForced rq (\q -> (h : q, ()))
  (kq, nq, fq) <- heapOf rq
  report tally "R1 residual render-drain selector in the tail" (kq == "constr" && nq >= 1 && take 8 fq == "SELECTOR")
    ("root=" ++ kq ++ " thunks=" ++ show nq ++ " first=" ++ fq ++ " (pins the residual; batch 1 leaves render writers)")

  -- P5K (naming probe, Envy 3): force ONLY the asSignaled String keys of P5's map; if the walk then finds 0,
  -- P5's elemThunks were those keys (uuidToString output), nothing else.
  m5 <- readIORef pa
  _ <- evaluate (sum [ length k + sum (map fromEnum k) | st <- Map.elems m5, k <- Map.keys (asSignaled st) ])
  (k5, n5, f5) <- heapOf pa
  report tally "P5K anim-state thunks = the asSignaled String keys" (k5 == "constr" && n5 == 0)
    ("after forcing only those keys: root=" ++ k5 ++ " thunks=" ++ show n5 ++ " first=" ++ f5)

  -- Batch 1b: hs-render's writers of the same refs, lambdas verbatim (app/OpenGirl.hs, file lines at 4a78b6d33).
  -- Q1 terse drain (:10225).
  q1 <- newIORef (IntSet.fromList [1 .. 50])
  _ <- atomicModifyIORefForced q1 (\s -> (IntSet.empty, s))
  posHeap tally "Q1 terse drain forced" q1
  q1n <- newIORef (IntSet.fromList [1 .. 50])
  _ <- atomicModifyIORef' q1n (\s -> (IntSet.empty, s))
  negHeap tally "Q1N terse drain atomicModifyIORef'" q1n
  -- Q2 palette drain (:15646).
  q2 <- newIORef [mkLazyId 7]
  _ <- atomicModifyIORefForced q2 (\xs -> ([], xs))
  posHeap tally "Q2 palette drain forced" q2
  q2n <- newIORef [mkLazyId 7]
  _ <- atomicModifyIORef' q2n (\xs -> ([], xs))
  negHeap tally "Q2N palette drain atomicModifyIORef'" q2n
  -- Q3 slot feed: the bounded drain (:19370), then the pet-position prepend (:19091; :19367 is the same shape).
  ids <- mapM (evaluate . mkLazyId) [100 .. 109]
  q3 <- newIORef ids
  b3 <- atomicModifyIORefForced q3 (\q -> let (b, r) = splitAt 4 q in (r, b))
  posRoot tally "Q3 slot-feed drain forced" q3
  q3n <- newIORef ids
  _ <- atomicModifyIORef' q3n (\q -> let (b, r) = splitAt 4 q in (r, b))
  negHeap tally "Q3N slot-feed drain atomicModifyIORef'" q3n
  let petPosChg = take 2 ids
  atomicModifyIORefForced q3 (\q -> (petPosChg ++ q, ()))
  q3len <- length <$> readIORef q3
  posRoot tally ("Q3P slot-feed prepend forced (drained " ++ show (length b3) ++ ", now " ++ show q3len ++ ")") q3
  -- Q4 anim-state departure prune (:16737), on a 2-avatar map, keeping one.
  q4 <- newIORef Map.empty
  animReplica atomicModifyIORefForced (mkLazyId 200) (anims 200) q4
  animReplica atomicModifyIORefForced (mkLazyId 300) (anims 300) q4
  keepId <- evaluate (mkLazyId 200)
  let keepAnimAv = Set.fromList [keepId]
      prune m = let m'  = Map.restrictKeys m keepAnimAv
                    spn = Map.foldl' (\n _ -> n + (1 :: Int)) 0 m'
                in (spn `seq` m', ())
  atomicModifyIORefForced q4 prune
  q4size <- Map.size <$> readIORef q4
  posRoot tally ("Q4 anim-state prune forced (size " ++ show q4size ++ ")") q4
  q4n <- newIORef Map.empty
  animReplica atomicModifyIORefForced (mkLazyId 200) (anims 200) q4n
  atomicModifyIORef' q4n prune
  negHeap tally "Q4N anim-state prune atomicModifyIORef'" q4n
  -- R2 (R1 with batch 1b): the drain is forced too, so the next cons carries no selector.
  rq2 <- newIORef [mkLazyId nIn]
  _ <- atomicModifyIORefForced rq2 (\q -> ([], q))
  atomicModifyIORefForced rq2 (\q -> (h : q, ()))
  posHeap tally "R2 forced drain then forced cons: no selector left" rq2

  -- C1: 4 threads x 2000 distinct Map inserts through the forced loop.
  let perT = 2000
  rc1 <- newIORef (Map.empty :: Map.Map Int Int)
  out1 <- runThreads 4 $ \t -> do
    lostR <- newIORef (0 :: Int)
    forM_ [0 .. perT - 1] $ \j -> do
      let key = t * perT + j
      (_, lost) <- atomicModifyIORefForcedCounted rc1 (\m -> (Map.insert key key m, ()))
      modifyIORef' lostR (+ lost)
    readIORef lostR
  case out1 of
    Nothing -> report tally "C1 map 4x2000 concurrent" False "TIMEOUT 60 s (livelock?)"
    Just losts -> do
      sz <- Map.size <$> readIORef rc1
      (k, n, fk) <- heapOf rc1
      let lostT = sum losts
      report tally "C1 map 4x2000 concurrent" (sz == 4 * perT && lostT > 0 && k == "constr" && n == 0)
        ("size=" ++ show sz ++ "/" ++ show (4 * perT) ++ " lostCAS=" ++ show lostT ++ " perThread=" ++ show losts
         ++ " root=" ++ k ++ " thunks=" ++ show n ++ " first=" ++ fk)

  -- C2: the scalar livelock pin. An Int counter through the forced loop must finish under the cap.
  rc2 <- newIORef (0 :: Int)
  out2 <- runThreads 4 $ \_ -> do
    lostR <- newIORef (0 :: Int)
    replicateM_ perT $ do
      (_, lost) <- atomicModifyIORefForcedCounted rc2 (\c -> (c + 1, ()))
      modifyIORef' lostR (+ lost)
    readIORef lostR
  case out2 of
    Nothing -> report tally "C2 Int counter 4x2000 concurrent" False "TIMEOUT 60 s = LIVELOCK"
    Just losts -> do
      v <- readIORef rc2
      report tally "C2 Int counter 4x2000 concurrent" (v == 4 * perT)
        ("final=" ++ show v ++ "/" ++ show (4 * perT) ++ " lostCAS=" ++ show (sum losts))

  -- C2N: NEG for the CONCURRENT oracle. Read / yield / write with no CAS must lose updates.
  rcn <- newIORef (0 :: Int)
  outN <- runThreads 4 $ \_ -> replicateM_ perT $ do
    c <- readIORef rcn
    yield
    writeIORef rcn $! c + 1
  case outN of
    Nothing -> report tally "C2N NEG no-CAS counter" False "TIMEOUT"
    Just _ -> do
      v <- readIORef rcn
      report tally "C2N NEG no-CAS counter" (v < 4 * perT)
        ("final=" ++ show v ++ "/" ++ show (4 * perT) ++ " (NEG: must lose updates)")

  -- Batch 2: the avatarAnimStateRef LOST-UPDATE race. Thread 0 = the UDP writer (animReplica = ucOnAnimation's
  -- body verbatim, forced CAS) adding 2000 distinct avatars; thread 1 = hs-render, repeating its write until the
  -- UDP writer is done. Render lambdas verbatim (app/OpenGirl.hs at 055d37d12: the wipe :15577 / NEGCTL arm 1
  -- :19027 = restrictKeys, arm 2 :19049 = adjust asPlaying), except keep = every UDP avatar + self: the wipe
  -- then never removes a UDP avatar on purpose, so a missing one is a LOST update. A seeded junk avatar must go.
  -- POS = atomicModifyIORefForced_ (the call sites after batch 2; run as Counted to read the losses): none lost,
  -- lost CAS > 0 (the race ran). C3N = modifyIORef' (the call sites before batch 2) MUST lose some.
  let forcedC r f = snd <$> atomicModifyIORefForcedCounted r (\x -> (f x, ()))
  forM_ [ ("C3 anim-state render wipe+adjust forced CAS vs UDP CAS", True, \r k s -> do
              l1 <- forcedC r (`Map.restrictKeys` k)
              l2 <- forcedC r (Map.adjust (\st -> st { asPlaying = Map.empty }) s)
              pure (l1 + l2))
        , ("C3N NEG anim-state render modifyIORef' vs UDP CAS", False, \r k s -> do
              modifyIORef' r (`Map.restrictKeys` k)
              modifyIORef' r (Map.adjust (\st -> st { asPlaying = Map.empty }) s)
              pure 0)
          -- C4: the LIVE TP wipe (src/Viewer/TeleportHandler.hs after batch 2, lambda verbatim, run as Counted);
          -- C4N: the same wipe as it was (readIORef, restrictKeys, writeIORef $!) MUST lose some.
        , ("C4 TP anim wipe (TeleportHandler) one forced CAS vs UDP CAS", True, \r k _ -> do
              ((preMap, keptMap), l) <- atomicModifyIORefForcedCounted r $ \pm ->
                let km = Map.restrictKeys pm k in (km, (pm, km))
              _ <- evaluate (Map.size preMap - Map.size keptMap)   -- the TP log line's arithmetic
              pure l)
        , ("C4N NEG TP anim wipe readIORef / writeIORef $! vs UDP CAS", False, \r k _ -> do
              preMap <- readIORef r
              let keptMap = Map.restrictKeys preMap k
              writeIORef r $! keptMap
              pure 0) ] $ \(name, pos, renderOp) ->
    animRaceCase tally name pos renderOp

  (okN, badN) <- readIORef tally
  putStrLn ("strict-publish-selftest ok=" ++ show okN ++ " failed=" ++ show badN ++ " "
            ++ (if badN == 0 then "PASS" else "FAIL"))
  hFlush stdout
  if badN == 0 then exitSuccess else exitFailure
