{-# LANGUAGE BangPatterns #-}
-- | RLV B1 (c): the early-boot RLV line queue.
--
-- The UDP receive loop runs before the RLV state and its action bundle exist,
-- and a collar re-sends its restrictions as soon as it rezzes at login. Every
-- RLV command line that arrives before the bundle is published is QUEUED here,
-- in arrival order, and applied exactly once, in that order, by 'rlvEarlyDrain'.
-- A line that arrives while the drain runs joins the queue and is drained too;
-- only after the queue is empty does it CLOSE, and from then on 'rlvEarlyOffer'
-- returns False and the caller applies the line itself. So no line is lost,
-- none is applied twice, and none overtakes an older one.
module Viewer.RLVEarly
  ( RLVLine(..)
  , RLVEarlyQueue
  , newRLVEarlyQueue
  , rlvEarlyOffer
  , rlvEarlyDrain
  , rlvEarlyCounts
  , rlvEarlyCap
  ) where

import Data.IORef
import Data.Text (Text)
import qualified Data.Sequence as Seq
import Data.Sequence (Seq, ViewL(..), viewl, (|>))
import System.IO (hFlush, stdout)
import Control.Exception (try, SomeException)

-- | One RLV command line as the chat callback saw it.
data RLVLine = RLVLine
  { rlMessage    :: !Text   -- ^ the '@...' text
  , rlSourceUUID :: !Text   -- ^ the object that said it
  , rlSourceName :: !Text   -- ^ its name
  } deriving (Show, Eq)

data Phase
  = Open !(Seq RLVLine)       -- ^ collecting; nothing applied yet
  | Draining !(Seq RLVLine)   -- ^ the drain is applying the head; new lines join the tail
  | Closed                    -- ^ drained; callers apply lines themselves

-- | The queue plus its counters.
data RLVEarlyQueue = RLVEarlyQueue
  { eqPhase   :: !(IORef Phase)
  , eqQueued  :: !(IORef Int)   -- ^ lines taken into the queue
  , eqApplied :: !(IORef Int)   -- ^ lines the drain applied
  , eqDropped :: !(IORef Int)   -- ^ lines refused because the queue was full
  }

-- | Bound on queued lines (a login burst is tens of lines; this only stops a
-- session that never finishes booting from growing without limit).
{-# INLINE rlvEarlyCap #-}
rlvEarlyCap :: Int
rlvEarlyCap = 4096

{-# INLINE newRLVEarlyQueue #-}
newRLVEarlyQueue :: IO RLVEarlyQueue
newRLVEarlyQueue =
  RLVEarlyQueue <$> newIORef (Open Seq.empty) <*> newIORef 0 <*> newIORef 0 <*> newIORef 0

-- | Offer a line. True = the queue took it (or, when full, counted it as
-- dropped): the caller does nothing more with it now. False = the queue is
-- closed: the caller applies the line itself.
{-# INLINE rlvEarlyOffer #-}
rlvEarlyOffer :: RLVEarlyQueue -> RLVLine -> IO Bool
rlvEarlyOffer q line = do
  r <- atomicModifyIORef' (eqPhase q) $ \ph -> case ph of
    Open s     | Seq.length s >= rlvEarlyCap -> (ph, Full)
               | otherwise                   -> (Open (s |> line), Took)
    Draining s | Seq.length s >= rlvEarlyCap -> (ph, Full)
               | otherwise                   -> (Draining (s |> line), Took)
    Closed                                   -> (Closed, Apply)
  case r of
    Took  -> atomicModifyIORef' (eqQueued q) (\n -> (n + 1, ())) >> pure True
    Full  -> atomicModifyIORef' (eqDropped q) (\n -> (n + 1, ())) >> pure True
    Apply -> pure False

data Offer = Took | Full | Apply

-- | Apply every queued line once, oldest first, with @apply@; then close the
-- queue and print @[RLV-EARLY] queued=N applied=N dropped=N@. A second call
-- finds the queue closed and does nothing (returns the same counts).
{-# INLINE rlvEarlyDrain #-}
rlvEarlyDrain :: RLVEarlyQueue -> (RLVLine -> IO ()) -> IO (Int, Int, Int)
rlvEarlyDrain q apply = do
  started <- atomicModifyIORef' (eqPhase q) $ \ph -> case ph of
    Open s -> (Draining s, True)
    _      -> (ph, False)
  if not started then rlvEarlyCounts q else do
    let loop = do
          next <- atomicModifyIORef' (eqPhase q) $ \ph -> case ph of
            Draining s -> case viewl s of
              EmptyL    -> (Closed, Nothing)
              x :< rest -> (Draining rest, Just x)
            _ -> (ph, Nothing)
          case next of
            Nothing -> pure ()
            Just x  -> do
              -- One bad line must not stall the queue in Draining (every later
              -- line would then queue forever): log it and go on.
              r <- try (apply x) :: IO (Either SomeException ())
              case r of
                Left e  -> putStrLn ("[RLV-EARLY] apply failed: " ++ show e) >> hFlush stdout
                Right _ -> pure ()
              atomicModifyIORef' (eqApplied q) (\n -> (n + 1, ()))
              loop
    loop
    c@(!qd, !ap, !dr) <- rlvEarlyCounts q
    putStrLn ("[RLV-EARLY] queued=" ++ show qd ++ " applied=" ++ show ap ++ " dropped=" ++ show dr)
    hFlush stdout
    pure c

-- | (queued, applied, dropped) so far.
{-# INLINE rlvEarlyCounts #-}
rlvEarlyCounts :: RLVEarlyQueue -> IO (Int, Int, Int)
rlvEarlyCounts q = (,,) <$> readIORef (eqQueued q) <*> readIORef (eqApplied q) <*> readIORef (eqDropped q)
