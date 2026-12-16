module Viewer.ParticleParent
 ( ParentView(..), parentViewOf, resolveParentView, resolveParticleParent ) where
import qualified Data.Map.Strict as M
import Data.Word
import Linear (V3(..),Quaternion(..))
import TransformModel (Pos(..),Rot(..),SL,childWorldTransform)
import Viewer.SceneTypes
-- | The full-path view of a scene object: what DL-1b's slim marshal ('Viewer.SceneFFI.peekParentView')
-- must reproduce byte for byte.
parentViewOf :: SceneObject -> ParentView
parentViewOf o = ParentView
 { pvLocalID=soLocalID o, pvFullID=soFullID o, pvState=soState o, pvPCode=soPCode o, pvParentID=soParentID o
 , pvPosX=soPosX o, pvPosY=soPosY o, pvPosZ=soPosZ o
 , pvRotW=soRotW o, pvRotX=soRotX o, pvRotY=soRotY o, pvRotZ=soRotZ o }
-- World-prim linksets only. Attachments/HUD/avatar joints need a separately
-- bound animated transform contract and are unavailable, never treated as roots.
-- The walk reads ONLY 'ParentView' (DL-1 R1 binding rule: the resolver's input type is closed).
resolveParentView :: M.Map Word32 ParentView -> ParentView -> Maybe (Pos SL,Rot SL)
resolveParentView = resolveVia id
-- | The same walk over full SceneObjects (IndoorVolumes, ReflectionFrame): each visited hop is viewed
-- through 'parentViewOf', so these callers' results are unchanged.
resolveParticleParent :: M.Map Word32 SceneObject -> SceneObject -> Maybe (Pos SL,Rot SL)
resolveParticleParent = resolveVia parentViewOf
{-# INLINE resolveVia #-}
resolveVia :: (a -> ParentView) -> M.Map Word32 a -> a -> Maybe (Pos SL,Rot SL)
resolveVia view objects = go (64::Int) . view
 where
  go fuel o
   | fuel<=0 || pvState o/=0 || pvPCode o/=9 = Nothing
   | not (all finite [pvPosX o,pvPosY o,pvPosZ o,pvRotW o,pvRotX o,pvRotY o,pvRotZ o]) = Nothing
   | pvParentID o==0 = Just (pos o,rot o)
   | otherwise = do
      parent <- M.lookup (pvParentID o) objects
      (pp,pr) <- go (fuel-1) (view parent)
      pure (childWorldTransform pr pp (pos o) (rot o))
  finite x=not (isNaN x || isInfinite x)
  pos o=Pos (V3 (pvPosX o) (pvPosY o) (pvPosZ o))
  rot o=Rot (Quaternion (pvRotW o) (V3 (pvRotX o) (pvRotY o) (pvRotZ o)))
