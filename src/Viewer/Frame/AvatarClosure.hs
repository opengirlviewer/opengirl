{-# LANGUAGE BangPatterns #-}
-- Asset ownership is independent of camera visibility. This helper is shared
-- by admission and the readiness population choice; it never classifies draws.
module Viewer.Frame.AvatarClosure
  ( avatarClosureEnabled, avatarOwners, avatarMeshGroups ) where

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
