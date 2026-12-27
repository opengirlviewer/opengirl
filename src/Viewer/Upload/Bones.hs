-- | The bone names a rigged mesh may use in Second Life.
module Viewer.Upload.Bones
  ( knownBones
  ) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Viewer.Skeleton (jointNameIndex)

-- | The 133 bones and 26 collision volumes of our own skeleton, and the other names under which meshes on the grid carry
-- the same bones ("Chest" for "mChest"). Taken from the table the viewer draws with, so the two cannot disagree.
knownBones :: S.Set Text
knownBones = S.fromList (map T.pack (M.keys jointNameIndex))
{-# NOINLINE knownBones #-}
