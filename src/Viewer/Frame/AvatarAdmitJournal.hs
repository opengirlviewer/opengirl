{-# LANGUAGE BangPatterns #-}
-- Pure admission ownership cache. No scene reads: deltas and lookups must come
-- from the SAME published immutable snapshot. Nothing requires a full rebuild.
module Viewer.Frame.AvatarAdmitJournal
  ( AdmitNode, AdmitJournal, emptyJournal, rebuildJournal, updateJournal, journalGroups, journalChanges ) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word32)
import Data.List (foldl')
import Viewer.Frame.AvatarClosure (avatarOwners)

type AdmitNode mesh = (Word32, Bool, Maybe mesh)
data AdmitJournal mesh = AJ
  { nodes :: !(M.Map Word32 (AdmitNode mesh))
  , children :: !(M.Map Word32 (S.Set Word32))
  , contributions :: !(M.Map Word32 (Word32, mesh))
  , counts :: !(M.Map Word32 (M.Map mesh Int))
  , journalGroups :: !(M.Map Word32 [mesh])
  }

emptyJournal :: AdmitJournal mesh
emptyJournal = AJ M.empty M.empty M.empty M.empty M.empty

addEdge :: Word32 -> Word32 -> M.Map Word32 (S.Set Word32) -> M.Map Word32 (S.Set Word32)
addEdge lid parent = M.insertWith S.union parent (S.singleton lid)
removeEdge :: Word32 -> Word32 -> M.Map Word32 (S.Set Word32) -> M.Map Word32 (S.Set Word32)
removeEdge lid parent = M.update (\xs -> let ys=S.delete lid xs in if S.null ys then Nothing else Just ys) parent

bump :: Ord mesh => Int -> (Word32,mesh) -> M.Map Word32 (M.Map mesh Int) -> M.Map Word32 (M.Map mesh Int)
bump d (root,mesh) = M.alter change root
  where
    change old = let cs = M.alter (\v -> let n=maybe 0 id v+d in if n==0 then Nothing else Just n) mesh (maybe M.empty id old)
                 in if M.null cs then Nothing else Just cs

rebuildJournal :: Ord mesh => M.Map Word32 (AdmitNode mesh) -> AdmitJournal mesh
rebuildJournal ns = AJ ns edges refs cs (M.map M.keys cs)
  where
    edges = M.foldlWithKey' (\acc lid (p,_,_) -> addEdge lid p acc) M.empty ns
    owners = avatarOwners (M.map (\(p,a,_) -> (p,a)) ns)
    refs = M.mapMaybeWithKey (\lid (_,_,mesh) -> (,) <$> M.lookup lid owners <*> mesh) ns
    cs = M.foldl' (flip (bump 1)) M.empty refs

-- Reverse edges include missing parents: inserting an ancestor wakes its orphan
-- descendants. Seen-set terminates cycles. Visit both graphs on reparent/kill.
descendants :: M.Map Word32 (S.Set Word32) -> S.Set Word32 -> S.Set Word32
descendants edges start = go S.empty (S.toList start)
  where
    go !seen [] = seen
    go !seen (lid:rest)
      | S.member lid seen = go seen rest
      | otherwise = go (S.insert lid seen) (S.toList (M.findWithDefault S.empty lid edges) ++ rest)

updateJournal :: Ord mesh => (Word32 -> Maybe (AdmitNode mesh)) -> S.Set Word32
              -> AdmitJournal mesh -> (AdmitJournal mesh, Int, Int)
updateJournal lookupNow dirty old
  | S.null changed = (old,0,0)
  | otherwise = (AJ ns edges refs cs groups, S.size changed, S.size affected)
  where
    changed = S.filter (\lid -> M.lookup lid (nodes old) /= lookupNow lid) dirty
    ns = S.foldl' (\acc lid -> case lookupNow lid of
                        Nothing -> M.delete lid acc
                        Just row -> M.insert lid row acc) (nodes old) changed
    edges = S.foldl' patchEdge (children old) changed
    patchEdge acc lid =
      let removed = case M.lookup lid (nodes old) of
                      Just (p,_,_) -> removeEdge lid p acc
                      Nothing -> acc
      in case M.lookup lid ns of
           Just (p,_,_) -> addEdge lid p removed
           Nothing -> removed
    affected = S.union (descendants (children old) changed) (descendants edges changed)
    oldRefs = M.restrictKeys (contributions old) affected
    newRefs = M.fromList [ (lid,(root,mesh)) | lid <- S.toList affected
                        , Just (_,_,Just mesh) <- [M.lookup lid ns]
                        , Just root <- [owner 64 lid] ]
    owner :: Int -> Word32 -> Maybe Word32
    owner 0 _ = Nothing
    owner n lid = case M.lookup lid ns of
      Just (_,True,_) -> Just lid
      Just (p,False,_) | p /= 0 -> owner (n-1) p
      _ -> Nothing
    refs = M.union newRefs (M.withoutKeys (contributions old) affected)
    cs = M.foldl' (flip (bump 1)) (M.foldl' (flip (bump (-1))) (counts old) oldRefs) newRefs
    touchedRoots = S.fromList (map fst (M.elems oldRefs) ++ map fst (M.elems newRefs))
    groups = S.foldl' (\acc root -> case M.lookup root cs of
                        Nothing -> M.delete root acc
                        Just ms -> M.insert root (M.keys ms) acc) (journalGroups old) touchedRoots

-- History is contiguous, newest first. Only consume entries through the selected
-- worker snapshot, retaining newer events for the next due frame.
journalChanges :: Maybe Int -> Maybe Int -> [(Int, Maybe (S.Set Word32))]
               -> Maybe (S.Set Word32)
journalChanges previous target history = case (previous,target,reverse history) of
  (Just before,Just through,(oldest,_):_)
    | before<=through && before>=oldest-1 ->
        foldl' merge (Just S.empty) [d | (serial,d)<-history, serial>before, serial<=through]
  _ -> Nothing
  where
    merge (Just a) (Just b) = let !ids=S.union a b
                            in if S.size ids>65536 then Nothing else Just ids
    merge _ _ = Nothing
