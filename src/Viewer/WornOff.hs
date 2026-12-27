{-# LANGUAGE BangPatterns #-}
-- | What comes off an avatar stops being drawn: the render thread's part (the fault, the repair and the rules stand in
-- "Viewer.WornOffRule").
--
-- PIN_RENDER: 'wornOffFrame' runs on the render thread, once a frame, behind the last step that adds parts and before
-- the frame is closed. Default ON; OPENGIRL_WORNOFF=0 is the way out (and the control arm).
module Viewer.WornOff
  ( WornOffRefs
  , newWornOffRefs
  , wornOffFrame
  ) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, forM_, unless, when)
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import Foreign.Marshal.Array (mallocArray)
import Foreign.Ptr (Ptr)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)

import Renderer.FFI (rendererSceneCommittedSkinnedCount, rendererSceneRemoveSkinnedMeshRange)
import Viewer.PrimGeom (llPcodeAvatar)
import Viewer.SceneFFI (sceneFindByUUID, sceneGetGeneration, sceneGetRemovedSinceInto)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.WornOffRule

-- | The render thread's memory. The two buffers live as long as the viewer.
data WornOffRefs = WornOffRefs
  { worOn    :: !Bool
  , worPrev  :: !(IORef (Map.Map Word32 SceneObject))   -- the map of the frame before: it still knows who wore what
  , worGen   :: !(IORef Word64)                         -- how far the journal has been read; 0 = not yet
  , worList  :: !(IORef [WornOff])
  , worAsk   :: !(IORef [(Word32, Int)])                -- named by the journal, not yet shown by any map
  , worBlind :: !(IORef Int)                            -- journal overrun: what left in that frame is not known
  , worAdd   :: !(Ptr Word32)
  , worRem   :: !(Ptr Word32)
  }

newWornOffRefs :: IO WornOffRefs
newWornOffRefs = do
  on <- (/= Just "0") <$> lookupEnv "OPENGIRL_WORNOFF"
  WornOffRefs on <$> newIORef Map.empty <*> newIORef 0 <*> newIORef [] <*> newIORef [] <*> newIORef 0
                 <*> mallocArray 32768 <*> mallocArray 32768
{-# INLINE newWornOffRefs #-}

-- | Once a frame. Nothing worn has left = one number compared and one pointer kept.
wornOffFrame :: WornOffRefs -> Int -> Map.Map Word32 SceneObject -> IO ()
wornOffFrame refs f objects = when (worOn refs) $ do
  prev <- readIORef (worPrev refs)
  writeIORef (worPrev refs) objects
  gen <- sceneGetGeneration
  seen <- readIORef (worGen refs)
  ask  <- readIORef (worAsk refs)
  lids <- if gen == seen then pure [] else do
    writeIORef (worGen refs) gen
    gone <- if seen == 0 then pure (Just []) else sceneGetRemovedSinceInto (worAdd refs) (worRem refs) seen
    case gone of
      Nothing -> modifyIORef' (worBlind refs) (+ 1) >> pure []
      Just ls -> pure ls
  unless (null lids && null ask) $ do
    let row l  = Map.lookup l objects <|> Map.lookup l prev
        look l = (\so -> (soParentID so, soPCode so == llPcodeAvatar)) <$> row l
        (new, again) = wornOffNew f look ([ (l, f) | l <- lids ] ++ ask)
        !again' = forcedPairs again
    writeIORef (worAsk refs) again'
    unless (null new) $ do
      old <- readIORef (worList refs)
      -- the same thing under another number: a copy of ours that the region's own row has replaced
      let elsewhere l = case row l of
            Nothing -> pure False
            Just so -> (\n -> n /= 0 && n /= l) <$> sceneFindByUUID (soFullID so)
      swapped <- Set.fromList <$> filterM elsewhere (Set.toList (Set.fromList (concatMap (\w -> woLid w : woKeys w) new)))
      let !ws = forced (map (wornOffSwapped (`Set.member` swapped)) new ++ old)
      writeIORef (worList refs) ws
  ws <- readIORef (worList refs)
  unless (null ws) $ do
    let (now, keep) = wornOffStep f (`Map.member` objects) ws
        !keep' = forced keep
        first = [ w | w <- now, f - woGone w == woFirst w ]
    writeIORef (worList refs) keep'
    before <- if null first then pure 0 else rendererSceneCommittedSkinnedCount
    forM_ now $ \w -> forM_ (woKeys w) $ \k -> rendererSceneRemoveSkinnedMeshRange k (woLid w * 256) 256
    unless (null first) $ do
      blind <- readIORef (worBlind refs)
      putStrLn $ "[WORNOFF] f=" ++ show f ++ " off=" ++ show (length first)
              ++ " swapped=" ++ show (length (filter ((== swapFrame) . woFirst) first)) ++ " drawnBefore=" ++ show before
              ++ " watching=" ++ show (length keep') ++ " blind=" ++ show blind
      hFlush stdout
    -- the count after it, two frames on: the frame above has been closed by then
    when (any (\w -> f - woGone w == woFirst w + 2) now) $ do
      after <- rendererSceneCommittedSkinnedCount
      putStrLn $ "[WORNOFF] f=" ++ show f ++ " drawnAfter=" ++ show after
      hFlush stdout
{-# INLINE wornOffFrame #-}
