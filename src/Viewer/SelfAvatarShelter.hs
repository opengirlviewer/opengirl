{-# LANGUAGE BangPatterns #-}

-- | Mission 44a SELF arrival shelter.
--
-- The durable cohort and its provenance live in the C++ SceneObjectManager,
-- where destination-body insertion and shelter publication share one exclusive
-- transaction.  This module only drives the render-thread refresh/arm/tick
-- lifecycle.  There is no camera query, no 'forkIO', and no palette ownership.
module Viewer.SelfAvatarShelter
  ( SelfShelter(..)
  , newSelfShelter
  , refreshShelter
  , shelterSelf
  , tryShelterMerge
  , restoreOrphans
  ) where

import Control.Monad (when)
import Data.IORef
import Data.Word (Word32)
import System.IO (hFlush, stdout)

import LLCommon.UUID (LLUUID)
import Viewer.SceneFFI
  ( scenePartShelterArm, scenePartShelterRefresh, scenePartShelterTick )
import Viewer.SceneTypes (SceneObject)

-- | Render-thread driver state.  'ssActive' remains public because the existing
-- post-login health timer writes it; it starts True now so an early TP is not an
-- unprotected special case.  The environment opt-out is enforced in the scene
-- transaction itself, which lets the NEGCTL keep measuring the same expected
-- cohort while disabling only coverage.
data SelfShelter = SelfShelter
  { ssActive        :: !(IORef Bool)
  , ssAgentID       :: !LLUUID
  , ssLastPartCount :: !(IORef Word32)
  , ssRefreshPass   :: !(IORef Word32)
  }

{-# INLINE newSelfShelter #-}
newSelfShelter :: LLUUID -> IO SelfShelter
newSelfShelter agentId = do
  active <- newIORef True
  countRef <- newIORef 0
  refreshRef <- newIORef 0
  pure SelfShelter
    { ssActive = active
    , ssAgentID = agentId
    , ssLastPartCount = countRef
    , ssRefreshPass = refreshRef
    }

-- | Refresh the monotonic, authoritative closure high-water.  Call on the
-- render thread before the frame snapshot.  The C++ closure query has no
-- camera/distance/state filter and excludes shelter provenance from its source.
{-# INLINE refreshShelter #-}
refreshShelter :: SelfShelter -> Word32 -> IO ()
refreshShelter shelter expectedLid = do
  active <- readIORef (ssActive shelter)
  when active $ do
    -- PIN_RENDER: the closure is refreshed on this thread.  Once per 60 render
    -- passes keeps the pre-TP high-water current without putting a scene-graph
    -- traversal into every replay frame; 'shelterSelf' arms that high-water in
    -- the same render-thread sequence immediately before the clear.
    !pass <- atomicModifyIORef' (ssRefreshPass shelter) $ \p ->
      let !p' = p + 1 in (p', p')
    when (pass == 1 || pass `rem` 60 == 0) $ do
      !n <- scenePartShelterRefresh (ssAgentID shelter) expectedLid
      writeIORef (ssLastPartCount shelter) n

-- | Arm the last admitted high-water immediately before the TP scene clear.
-- A failed live lookup cannot erase it; that exact fail-open direction closes
-- M29's seven-of-eight source-snapshot miss.
{-# INLINE shelterSelf #-}
shelterSelf :: SelfShelter -> IO ()
shelterSelf shelter = do
  active <- readIORef (ssActive shelter)
  when active $ do
    -- This call is immediately before teleportClearEngineState. Resolve by
    -- UUID (expected LID 0) so even a just-changed local ID cannot make the
    -- periodic high-water miss the final admitted source closure.
    !fresh <- scenePartShelterRefresh (ssAgentID shelter) 0
    !n <- scenePartShelterArm (ssAgentID shelter)
    writeIORef (ssLastPartCount shelter) n
    putStrLn $ "[PART-SHELTER] refreshed=" ++ show fresh
            ++ " armed expected=" ++ show n
    hFlush stdout

-- | Kept at the UDP insertion call sites for source compatibility.  Appearance
-- is no longer destructively consumed by a per-update IORef: authoritative and
-- sheltered rows coexist by provenance until the retained renderer admits the
-- replacement, so the incoming server object must remain byte-authoritative.
{-# INLINE tryShelterMerge #-}
tryShelterMerge :: SelfShelter -> SceneObject -> IO SceneObject
tryShelterMerge _ serverObj = pure serverObj

-- | Historical +5 s hook.  The shelter is injected in the destination body's
-- scene-store transaction, not here; this now only drives the one-line bounded
-- diagnostic.  Missing parts remain sheltered after the diagnostic.
{-# INLINE restoreOrphans #-}
restoreOrphans :: SelfShelter -> IO ()
restoreOrphans shelter = do
  active <- readIORef (ssActive shelter)
  when active scenePartShelterTick
