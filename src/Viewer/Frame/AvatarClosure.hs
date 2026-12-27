{-# LANGUAGE BangPatterns #-}
-- Asset ownership is independent of camera visibility. This helper is shared
-- by admission and the readiness population choice; it never classifies draws.
module Viewer.Frame.AvatarClosure
  ( avatarClosureEnabled, readyPipeClosureEnabled, avatarOwners, avatarMeshGroups
  , readinessPopulation, readyPreUsable ) where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)
import Data.List (foldl')
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE avatarClosureEnabled #-}
avatarClosureEnabled :: Bool
avatarClosureEnabled = unsafePerformIO $ do
  e <- lookupEnv "OPENGIRL_AVATAR_CLOSURE"
  pure (e /= Just "0")

-- | [READY-PIPE-CLOSURE] (Duet item 88, 2026-12-13; default ON, opt-out
-- OPENGIRL_READY_PIPE_CLOSURE=0). Under the avatar closure the readiness
-- population is every object in the bundle's objRaw, not the camera-visible set.
-- Before this flag the SDB worker kept grouping the visible set, so the render
-- thread vetoed its groups and re-did the whole Phase A fold (findAvatarParent per
-- mesh object of objRaw) on every due MISS frame. On: the worker groups the closure
-- population (the same bundle's objRaw the render thread reads as dlfObjectsRaw),
-- and the render thread uses those groups again. PIN: the grouping runs on the SDB
-- worker under its existing PIN_SOLE_FORCER(bundle) claim (it already forces this
-- objRaw); the render thread only reads the published, forced map.
-- =0, or OPENGIRL_AVATAR_CLOSURE=0, gives master's behaviour exactly.
{-# NOINLINE readyPipeClosureEnabled #-}
readyPipeClosureEnabled :: Bool
readyPipeClosureEnabled = avatarClosureEnabled && unsafePerformIO (do
  e <- lookupEnv "OPENGIRL_READY_PIPE_CLOSURE"
  pure (e /= Just "0"))

-- | [READY-PIPE-CLOSURE] (r2, 2026-12-20) the readiness POPULATION the SDB worker groups,
-- as one pure function so a selftest can hold it to the render side's choice.
-- @readinessPopulation closure mk objRaw visible visIdx@: under the closure, every object
-- of the bundle's @objRaw@ in ascending lid order (the render thread's 'readinessObjects'
-- is @Map.elems dlfObjectsRaw@, and dlfObjectsRaw IS this bundle's objRaw on a bundle
-- frame), as a list and as a lid index; otherwise the camera-visible rows and their index.
-- @mk@ wraps a record into the worker's row type (its extra fields are never read by the
-- grouping). Lazy in both halves: a caller forces only what it reads.
readinessPopulation :: Bool -> (so -> e) -> Map.Map Word32 so -> [e] -> IntMap.IntMap e
                    -> ([e], IntMap.IntMap e)
readinessPopulation closure mk objRaw visible visIdx
  | closure   = ( [ mk so | so <- Map.elems objRaw ]
                , IntMap.fromDistinctAscList [ (fromIntegral k, mk so) | (k, so) <- Map.toAscList objRaw ] )
  | otherwise = (visible, visIdx)

-- | [READY-PIPE-CLOSURE] (r2) may the render thread use the worker's readiness pre-groups?
-- @readyPreUsable pipeOn closureOn pipeClosureOn@. Before item 88 this was
-- @pipeOn && not closureOn@: the closure (default ON) vetoed them and the render thread
-- re-folded the whole objRaw on every due frame. With the worker grouping the closure
-- population, they are usable under the closure too.
readyPreUsable :: Bool -> Bool -> Bool -> Bool
readyPreUsable pipeOn closureOn pipeClosureOn = pipeOn && (not closureOn || pipeClosureOn)
{-# INLINE readyPreUsable #-}

-- Local-ID -> (parent-ID, is-avatar). A seated avatar remains an ownership
-- root even though it has a parent. Missing parents and cycles own nothing.
avatarOwners :: Map.Map Word32 (Word32, Bool) -> Map.Map Word32 Word32
avatarOwners nodes = Map.mapMaybeWithKey (\lid _ -> walk 64 lid) nodes
  where
    walk :: Int -> Word32 -> Maybe Word32
    walk 0 _ = Nothing
    walk n lid = case Map.lookup lid nodes of
      Just (_, True) -> Just lid
      Just (parent, False) | parent /= 0 -> walk (n-1) parent
      _ -> Nothing

-- Count assets, not repeated references to an asset within an avatar.
avatarMeshGroups :: Ord mesh => Map.Map Word32 (Word32, Bool)
                 -> [(Word32, mesh)] -> Map.Map Word32 [mesh]
avatarMeshGroups nodes = Map.map Set.toAscList . foldl' insert Map.empty
  where
    owners = avatarOwners nodes
    insert !groups (lid, mesh) = case Map.lookup lid owners of
      Nothing -> groups
      Just root -> Map.insertWith Set.union root (Set.singleton mesh) groups
