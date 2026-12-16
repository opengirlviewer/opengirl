-- | solefq-selftest — the PIN_SOLE_FORCER queue writes ('Viewer.QueueForce'; lane-HP 2026-11-06, Envy [52ff6f]
-- ruling (3), desk memory/lanes/lane-HP_LODQ_FORCERS_DESK_2026-11-06.md).
--
-- Four worker queues now write through 'appendQueue' / 'writeQueue': MeshCache 'mcLodNeededQueue' (hs-render ->
-- meshLodWorker pool), MeshCache 'mcShadowNeededQueue' (shadowDemandWaiter -> fetch pool), TextureCache
-- 'tcEnvironmentQueue' (callback threads -> texture fetch pool), TextureCache 'tcRefitQueue' (hs-render -> refitWorker
-- pool). Each case runs that queue's producer shape on the producer thread, then a consumer thread pops everything with
-- the workers' pullNext shape and forces each popped element, as a worker does.
--
-- Two views per case:
-- * HEAP: after the writes and before any pop, the queue's cells and elements are inspected with GHC.Exts.Heap WITHOUT
--   forcing anything (an evaluated thunk is a BLACKHOLE / IND whose indirectee is the value; indirections are followed).
--   Count of unevaluated cells + elements = what a reader could be left to force.
-- * TRACKED (LOD, SHADOW, ENV): each tracked cell / element records the thread that forces it. LOD = the job list's cells
--   (a lazy comprehension) and the jobs; SHADOW = the cells at the end of each append (a consumer walk that forces a
--   @q ++ [x]@ cell of the last write reaches them; the real elements are already-evaluated tuples); ENV = the request
--   list's cells under the @filter@ (the real elements come out of a Set). REFIT has no tracked view: its producer forces
--   the job list first (spine and fields), so the only thunks left are the @(++)@ cells, which the HEAP view sees.
--
-- CLAIM per queue: HEAP 0; TRACKED (where present) every tracked thunk forced exactly once, on the producer; pops FIFO.
-- NEG per queue: the pre-fix write (the old line, inlined here) leaves a thunk: HEAP > 0, or a tracked thunk forced on the
--   consumer. NEG ENV interleaving: the workers pop between the commit and the caller's print (the old code returned
--   @length added@ as a thunk, so the caller forced the same cells later).
-- PROP: random appends and pops through 'appendQueue' match a plain list model (FIFO); NEG: a prepend writer fails it.
-- Exit 0 = every claim holds, every NEG fires, the prop passes and its NEG fails.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO, myThreadId, ThreadId)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, replicateM, unless, when)
import Data.IORef
import Data.List (nub, sort)
import qualified Data.Set as Set
import qualified GHC.Exts.Heap as H
import System.Exit (exitFailure, exitSuccess)
import System.IO.Unsafe (unsafePerformIO)
import Test.QuickCheck

import Viewer.QueueForce

type Log = IORef [(String, ThreadId)]

-- | A thunk that records the forcing thread, then returns @v@.
tracked :: Log -> String -> a -> a
tracked lg tag v = unsafePerformIO $ do
  t <- myThreadId
  atomicModifyIORef' lg (\l -> ((tag, t) : l, ()))
  pure v
{-# NOINLINE tracked #-}

-- | Every cell (the final @[]@ too) is a tracked thunk.
trackedSpine :: Log -> String -> [a] -> [a]
trackedSpine lg tag = go (0 :: Int)
  where
    go i xs = tracked lg (tag ++ ".cell" ++ show i) $ case xs of
      []       -> []
      (y : ys) -> y : go (i + 1) ys

-- | Unevaluated cells + elements (WHNF) reachable in a list, counted WITHOUT forcing anything. The walk stops at the
-- first unevaluated cell (its tail cannot be reached without forcing it).
unevaluated :: [a] -> IO Int
unevaluated xs = cell (H.asBox xs)
  where
    resolve b = do
      c <- H.getBoxedClosureData b
      case c of
        H.BlackholeClosure { H.indirectee = i } -> resolve i
        H.IndClosure { H.indirectee = i }       -> resolve i
        _                                       -> pure c
    isValue c = case c of
      H.ConstrClosure{} -> True
      H.FunClosure{}    -> True
      H.PAPClosure{}    -> True
      _                 -> False
    cell b = do
      c <- resolve b
      case c of
        H.ConstrClosure { H.name = ":", H.ptrArgs = [h, t] } -> do
          e <- resolve h
          rest <- cell t
          pure (rest + (if isValue e then 0 else 1))
        H.ConstrClosure{} -> pure 0                    -- []
        _                 -> pure 1                    -- an unevaluated cell

-- | The workers' pullNext shape (MeshCache.hs meshLodWorker / meshFetchWorker, TextureCache.hs fetch + refit workers),
-- then the worker's first use of the element.
consumeAll :: TVar [a] -> Int -> IO [a]
consumeAll tv n = replicateM n $ do
  j <- atomically $ do
    q <- readTVar tv
    case q of
      []       -> retry
      (j : rest) -> writeTVar tv rest >> pure j
  _ <- evaluate j
  pure j

data Job = Job !Int !Int deriving (Eq, Show)   -- strict fields, as LodJob

-- | Run producer rounds on this thread, inspect the queue (HEAP), then the consumer on another thread.
-- Returns (tracked log, producer tid, popped, heap count).
runCase :: Int -> (Log -> TVar [a] -> IO (IO ())) -> IO ([(String, ThreadId)], ThreadId, [a], Int)
runCase n produce = do
  lg <- newIORef []
  tv <- newTVarIO []
  me <- myThreadId
  after <- produce lg tv
  heap <- readTVarIO tv >>= unevaluated
  done <- newEmptyMVar
  _ <- forkIO (consumeAll tv n >>= putMVar done)
  popped <- takeMVar done
  after                                    -- producer-side work that happens after the commit (ENV: the caller's print)
  l <- readIORef lg
  pure (l, me, popped, heap)

-- | Producers. Two rounds (or pushes) each, no pops between (the queue holds the first round when the second writes).
lodRound :: Bool -> Log -> TVar [Job] -> String -> [Int] -> IO ()
lodRound fixed lg tv tag ks = do
  let jobs = trackedSpine lg tag [ tracked lg (tag ++ ".e" ++ show k) (Job k k) | k <- ks ]
  -- MeshCache.hs runEngineLODReconcile
  if fixed
    then unless (null jobs) $ atomically $ appendQueue tv jobs
    else unless (null jobs) $ atomically $ modifyTVar' tv (\q -> q ++ jobs)       -- the pre-fix line

shadowPush :: Bool -> Log -> TVar [(Int, Int)] -> Int -> IO ()
shadowPush fixed lg tv k = atomically $ do
  -- MeshCache.hs shadowDemandWaiter
  q <- readTVar tv
  let one = trackedSpine lg ("sh" ++ show k) [(k, k)]
  if length q >= 2048
    then retry
    else if fixed
      then writeQueue tv (q ++ one)
      else writeTVar tv (q ++ one)                                                -- the pre-fix line

envRequest :: Bool -> TVar [Int] -> [Int] -> IO Int
envRequest fixed tv wanted = atomically $ do
  -- TextureCache.hs requestEnvironmentTextures
  queued <- readTVar tv
  let already = Set.fromList queued
      added = filter (`Set.notMember` already) wanted
  if fixed
    then writeQueue tv (queued ++ added) >> (pure $! length added)
    else writeTVar tv (queued ++ added) >> pure (length added)                    -- the pre-fix lines

type RefitJob = (Int, Int, Float, Int, Int)   -- (uuid, target, distSqF, allowDowngrade, gen), as tcRefitQueue

refitEnqueue :: Bool -> TVar [RefitJob] -> [RefitJob] -> IO ()
refitEnqueue fixed tv jobs = do
  -- TextureCache.hs enqueueRefitJobs: every element and field forced first, the whole spine walked
  mapM_ (\(u, t, d, ad, g) -> u `seq` t `seq` d `seq` ad `seq` g `seq` pure ()) jobs
  if fixed
    then atomically $ appendQueue tv jobs
    else atomically $ modifyTVar' tv (\q -> q ++ jobs)                            -- the pre-fix line

-- | (claim holds, NEG fired, detail)
judge :: Bool -> Int -> [Int] -> ([(String, ThreadId)], ThreadId, [Int], Int) -> (Bool, Bool, String)
judge useTracked nTags expectPop (l, me, popped, heap) =
  let tags = map fst l
      onProducer = all ((== me) . snd) l
      once = length (nub tags) == length tags
      allForced = length tags == nTags
      fifo = popped == expectPop
      offP = [ t | (t, tid) <- l, tid /= me ]
      trackedOk = not useTracked || (onProducer && once && allForced)
      detail = "heapUnevaluated=" ++ show heap
               ++ (if useTracked
                     then " forced=" ++ show (length tags) ++ "/" ++ show nTags ++ " onConsumer=" ++ show (length offP)
                          ++ " " ++ show (take 4 (sort offP)) ++ " once=" ++ show once
                     else "")
               ++ " fifo=" ++ show fifo
  in (heap == 0 && trackedOk && fifo, heap > 0 || (useTracked && not onProducer), detail)

lodCase, shadowCase, envCase, refitCase :: Bool -> IO (Bool, Bool, String)
lodCase fixed = do
  (l, me, popped, heap) <- runCase 6 $ \lg tv -> do
    lodRound fixed lg tv "lodA" [0, 1, 2]
    lodRound fixed lg tv "lodB" [3, 4, 5]
    pure (pure ())
  -- 2 rounds x (4 cells + 3 jobs) = 14 tags
  pure (judge True 14 [0 .. 5] (l, me, [ k | Job k _ <- popped ], heap))

shadowCase fixed = do
  (l, me, popped, heap) <- runCase 4 $ \lg tv -> do
    forM_ [0 .. 3] (shadowPush fixed lg tv)
    pure (pure ())
  -- 4 pushes x (1 cell + the []) = 8 tags
  pure (judge True 8 [0 .. 3] (l, me, map fst popped, heap))

envCase fixed = do
  r <- runCase 8 $ \lg tv -> do
    n1 <- envRequest fixed tv (trackedSpine lg "envA" [1 .. 5])
    n2 <- envRequest fixed tv (trackedSpine lg "envB" [3 .. 8])
    pure (evaluate n1 >> evaluate n2 >> pure ())                                 -- the caller's "[EEP-TEX] queued=" print
  -- envA 5 cells + [] = 6, envB 6 cells + [] = 7 -> 13 tags
  pure (judge True 13 [1 .. 8] r)

refitCase fixed = do
  (l, me, popped, heap) <- runCase 6 $ \_ tv -> do
    refitEnqueue fixed tv [ (k, 1, fromIntegral k, 1, 7) | k <- [0, 1, 2] ]
    refitEnqueue fixed tv [ (k, 1, fromIntegral k, 1, 7) | k <- [3, 4, 5] ]
    pure (pure ())
  pure (judge False 0 [0 .. 5] (l, me, [ u | (u, _, _, _, _) <- popped ], heap))

-- | PROP: random appends (Left) and pops (Right k) through the writer vs a plain list model.
data Op = Append [Int] | Pop Int deriving Show

instance Arbitrary Op where
  arbitrary = frequency [(3, Append <$> listOf (choose (0, 99))), (2, Pop <$> choose (0, 5))]

propFifo :: (TVar [Int] -> [Int] -> STM ()) -> [Op] -> Property
propFifo writer ops = ioProperty $ do
  tv <- newTVarIO []
  outs <- forM ops $ \op -> case op of
    Append xs -> atomically (writer tv xs) >> pure []
    Pop k -> atomically $ do
      q <- readTVar tv
      let (a, b) = splitAt k q
      writeTVar tv b
      pure a
  final <- readTVarIO tv
  let model = go [] ops
      go q [] = ([], q)
      go q (Append xs : r) = go (q ++ xs) r
      go q (Pop k : r) = let (a, b) = splitAt k q; (o, f) = go b r in (a ++ o, f)
  pure (concat outs == fst model && final == snd model)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  failures <- newIORef (0 :: Int)
  let check label ok detail = do
        putStrLn ((if ok then "PASS " else "FAIL ") ++ label ++ "  " ++ detail)
        unless ok (modifyIORef' failures (+ 1))
      -- a NEG passes when the pre-fix write DOES leave a thunk (HEAP > 0 or forced on the consumer)
      neg label fired detail = check ("NEG " ++ label) fired detail
  forM_ [("LOD (mcLodNeededQueue)", lodCase), ("SHADOW (mcShadowNeededQueue)", shadowCase)
        , ("ENV (tcEnvironmentQueue)", envCase), ("REFIT (tcRefitQueue)", refitCase)] $ \(label, c) -> do
    (ok, _, d) <- c True
    check label ok d
    (_, fired, dn) <- c False
    neg (label ++ " pre-fix write") fired dn
  r <- quickCheckWithResult stdArgs { maxSuccess = 500, chatty = False } (propFifo appendQueue)
  check "PROP appendQueue FIFO vs list model" (isSuccess r) (show (numTests r) ++ " tests")
  rn <- quickCheckWithResult stdArgs { maxSuccess = 500, chatty = False }
          (propFifo (\tv xs -> readTVar tv >>= \q -> writeQueue tv (xs ++ q)))
  neg "PROP prepend writer" (not (isSuccess rn)) (if isSuccess rn then "prop held: NEG did not fire" else "prop failed as it must")
  n <- readIORef failures
  when (n > 0) $ putStrLn ("solefq-selftest: " ++ show n ++ " FAILED") >> exitFailure
  putStrLn "solefq-selftest: ALL PASS"
  exitSuccess
