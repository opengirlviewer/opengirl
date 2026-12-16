-- | FREE: identity join for the one-shot post-TP self face-data restore.
-- A mesh asset identifies shared geometry, NOT the instance's scripted alpha.
module Viewer.SelfAppearanceRestore (selfAppearanceRestorePlan) where

import qualified Data.Map.Strict as Map

-- | Owner -> (object UUID, mesh asset, known face state). Incoming rows carry
-- (object UUID, mesh asset, needs restore). A missing object/owner or changed
-- asset cannot borrow another instance's state. Duplicate synthetic/live rows
-- collapse to one UUID update, as the scene mutation is itself UUID-addressed.
{-# INLINE selfAppearanceRestorePlan #-}
selfAppearanceRestorePlan
  :: (Ord owner, Ord object, Eq mesh)
  => owner -> Map.Map owner [(object, mesh, faces)]
  -> [(object, mesh, Bool)] -> [(object, faces)]
selfAppearanceRestorePlan owner cached incoming =
  let own = Map.fromList [(object, (mesh, faces))
                        | (object, mesh, faces) <- Map.findWithDefault [] owner cached]
  in Map.toAscList $ Map.fromList
       [(object, faces)
       | (object, mesh, needsRestore) <- incoming, needsRestore
       , Just (oldMesh, faces) <- [Map.lookup object own], mesh == oldMesh]
