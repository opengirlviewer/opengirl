{-# LANGUAGE BangPatterns #-}
-- | FREE: independent Haskell reference over the exact engine POD snapshot.
-- D3-D7 compare ordered rows; Float fields compare via castFloatToWord32.
-- PREREG: survivors and counts include only live handles (plan 2.12).
module Viewer.EvictStageOracle where

import Data.Bits
import Data.List (foldl', partition, sortBy)
import Data.Ord (comparing)
import Data.Word
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Float (castFloatToWord32)
import Viewer.MeshKey

data Config = Config !Float !Float !Int !Int !Word64 !Int !Int !Bool
data Input = Input !Word64 !Float !Float !Float !Word32 !Bool
data Obj = Obj !Word32 !Word32 !MeshKey !MeshKey !Float !Float !Float !Float !Float !Float !Word32 !Bool !Bool !Bool !Bool
data State = State !MeshKey !Int !Int !Int !Bool !Bool !(Maybe Word64) !Word64 !Word32 !Bool
data Spine = Spine !Word32 !MeshKey !Float !Float
data Survivor = Survivor !MeshKey !Float !Int !Int !Int
data Act = Act !MeshKey !Int !Int !Word64 !Bool deriving (Eq, Show)
data Snapshot = Snapshot ![Obj] ![(Word32,Word32)] ![Word32] ![Word32] ![State] ![Word32] !Int ![MeshKey] ![MeshKey]
data Result = Result
  { selfRows :: ![Word32], spineRows :: ![Spine], survivorRows :: ![Survivor]
  , actRows :: ![Act], memoRows :: ![(MeshKey,Int)], pendingRows :: ![Word32]
  , counts :: !(Int,Int,Int,Int), tieCount :: !Int, sortTieCount :: !Int
  -- D8: the POST-dedup rows, carrying lid. spineRows is PRE-dedup, so it cannot
  -- observe WHICH of a tied group survived; the tie-break polarity is the port's
  -- top risk and was untested live until this row list existed.
  , nearRows :: ![Spine]
  -- D9: the POST-admission rows. Admission was covered only indirectly, through
  -- nearest -> survivors/counts, so a re-promotion mis-order that the dedup then
  -- absorbed was unobservable.
  , admitRows :: ![Spine]
  }

{-# INLINE bandFor #-}
bandFor :: Config -> Float -> Float -> Int
bandFor (Config near _ cap _ _ _ _ _) dist radius
  | dist < near = 0
  | otherwise = min cap raw
  where
    r = if radius < 0.5 then 0.5 else radius
    raw | dist < r*8.3333333 = 0
        | dist < r*33.333333 = 1
        | dist < r*66.666667 = 2
        | otherwise = 3

{-# INLINE reference #-}
reference :: Config -> Input -> Snapshot -> Result
reference cfg@(Config _ minRadius _ budget cooldown selfEvery repBudget repEnabled)
          (Input frame camX camY camZ root jump)
          (Snapshot objects parents selfBefore pendingBefore states live pass fpMeshes attachMeshes) =
  Result (Set.toAscList self) spine survivors acts memos newPending
         (Map.size nearest,length survivors,length candidates,length acts) ties sortTies
         nears admitted
  where
    previous = Set.fromList selfBefore
    stale = not (Set.member root previous) || not (previous `Set.isSubsetOf` Set.fromList live)
    recompute = Set.null previous || jump || stale || (pass+1) `mod` selfEvery == 0
    closure s = let s' = Set.union s (Set.fromList [l | (l,p) <- parents, Set.member p s])
                in if Set.size s == Set.size s' then s else closure s'
    self | root == 0 = Set.empty
         | recompute = closure (Set.singleton root)
         | otherwise = previous
    spine =
      [ Spine lid mid effDist radius
      | Obj lid _ mid query px py pz sx sy sz state hasMesh queryHas _ _ <- objects
      , hasMesh, (queryHas && mid == query) || Set.member mid fpSet
      , let dx=px-camX; dy=py-camY; dz=pz-camZ
            dist=sqrt (dx*dx+dy*dy+dz*dz)
            radius=max minRadius (sqrt (sx*sx+sy*sy+sz*sz)/2)
            ap=((fromIntegral state :: Word8) `shiftR` 4) .|. ((fromIntegral state :: Word8) `shiftL` 4)
            headPart=ap==2 || (ap>=11 && ap<=17) || ap==39 || (ap>=47 && ap<=52)
            effDist=if Set.member mid attachSet || Set.member lid self || headPart then 0 else dist
      ]
    fpSet=Set.fromList fpMeshes
    attachSet=Set.fromList attachMeshes
    pendingSet = Set.fromList pendingBefore
    isPending (Spine l _ d _) = d>0 && Set.member l pendingSet
    (pend, established) = partition isPending spine
    pendNear = sortBy (comparing (\(Spine _ _ d _) -> d)) pend
    admissionActive = repEnabled && not (null pendingBefore)
    admitted | admissionActive = established ++ take repBudget pendNear
             | otherwise = spine
    newPending | admissionActive = Set.toAscList (Set.fromList [l | Spine l _ _ _ <- drop repBudget pendNear])
               | otherwise = pendingBefore
    -- Same original Map.fromListWith polarity: combining function sees NEW first.
    -- The lid rides along ONLY so D8 can compare which tied instance survived; the
    -- comparison is still on the distance component alone, so the polarity is the
    -- one the port claims (f new old, d1 <= d2, LATER wins) and is unchanged.
    nearest = Map.fromListWith (\a@(_,d1,_) b@(_,d2,_) -> if d1<=d2 then a else b)
                [(m,(l,d,r)) | Spine l m d r <- admitted]
    nears = [Spine l m d r | (m,(l,d,r)) <- Map.toAscList nearest]
    (_,ties) = foldl' countTie (Map.empty,0) admitted
    countTie (!m,!n) (Spine _ k d r) =
      let old=Map.lookup k m
          n'=n + case old of Just (od,_) | od==d -> 1; _ -> 0
          m'=Map.insertWith (\a@(d1,_) b@(d2,_) -> if d1<=d2 then a else b) k (d,r) m
      in (m',n')
    stateMap = Map.fromList [(u,s) | s@(State u _ _ _ _ _ _ _ _ _) <- states]
    tracked = [(m,d,r,s) | (m,(_,d,r)) <- Map.toAscList nearest
                        , Just s@(State _ level _ _ _ _ _ _ _ _) <- [Map.lookup m stateMap], level>=0]
    memos = [(m,bandFor cfg d r) | (m,d,r,_) <- tracked]
    survivors = reverse
      [ Survivor m d cur target hc
      | (m,d,r,State _ cur hc memo locked inflight stamp _ _ _) <- tracked
      , let target=bandFor cfg d r
      , not (memo==target && target==cur), not locked, not inflight, target/=cur
      , maybe True (\f -> frame-f>=cooldown) stamp
      ]
    candidates = [s | s@(Survivor m _ _ _ _) <- survivors
                    , Just (State _ _ _ _ _ _ _ _ 0 _) <- [Map.lookup m stateMap]]
    orderKey (Survivor _ d cur target _) = (target>cur,d)
    ordered = sortBy (comparing orderKey) candidates
    sortTies = length [() | (a,b) <- zip ordered (drop 1 ordered), orderKey a == orderKey b]
    acts = [Act m t h e (cached && t==1) | Survivor m _ _ t h <- take (min 96 budget) ordered
            , Just (State _ _ _ _ _ _ _ e _ cached) <- [Map.lookup m stateMap]]

{-# INLINE spineBits #-}
spineBits :: Spine -> (Word32,MeshKey,Word32,Word32)
spineBits (Spine l m d r) = (l,m,castFloatToWord32 d,castFloatToWord32 r)
{-# INLINE survivorBits #-}
survivorBits :: Survivor -> (MeshKey,Word32,Int,Int,Int)
survivorBits (Survivor m d c t h) = (m,castFloatToWord32 d,c,t,h)
{-# INLINE orderedDrift #-}
orderedDrift :: Eq a => [a] -> [a] -> Int
orderedDrift a b = abs (length a-length b) + length [() | (x,y) <- zip a b, x/=y]
{-# INLINE setDrift #-}
setDrift :: Ord a => [a] -> [a] -> Int
setDrift a b = Set.size (Set.difference x y)+Set.size (Set.difference y x)
  where x=Set.fromList a; y=Set.fromList b
