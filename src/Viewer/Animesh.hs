-- | ANIMESH (lane D, 2026-09-24, the crumpled avatar a8293cea at Velvet).
--
-- A linkset whose ROOT carries the EXTENDED_MESH ExtraParam (0x70) with the
-- animated-mesh flag (bit 0x1) deforms its OWN skeleton. Worn as an attachment
-- it must never be skinned to, or override the joints of, the avatar wearing it.
--
-- The parser records the flag as 'animeshSculptTypeBit' of 'soSculptType' on
-- NON-sculpt objects (UdpCircuit.hs 'extraParamsAnimesh'). Every sculptType
-- consumer is 'soIsSculpt'-gated, so the bit is inert except in the
-- avatar-parent walks ('findAvatarParent', 'findAvatarParentSlim' and their C++
-- twins), which treat a marked attachment root as "no avatar parent" -- the
-- same routing an unattached animesh already gets.
--
-- C++ twin: SCENE_ANIMESH_SCULPT_BIT / scene_animesh_marked
-- (engine/scene_object_manager.h). Keep the two in step.
--
-- SKELETON OWNER (lane-PET, 2026-11-04, PET-PLAN 7ef085af): an animesh linkset
-- ROOT is a skeleton owner of its own, keyed exactly like an avatar
-- (ownerUUID = soFullID root, ownerLID = soLocalID root). 'animeshOwnerOf' is
-- the one Haskell definition of "which owner does this prim's linkset belong
-- to"; the avatar walks, the prune owner set and the ObjectAnimation sender
-- mapping all use it so they cannot disagree.
--
-- CLASS HIDE (lane-PET, 11-04, Envy ruling 3(b), plan 8DB5D348): only the DRAW
-- class owns and draws its skeleton -- a WORN pet whose attachment root sits on
-- a draw-class attach point, recorded at parse time as
-- 'animeshDrawSculptTypeBit' beside the mark. Every other marked linkset
-- (worn on another point, or unattached) takes the OPENGIRL_ANIMESH_DRAW=0 path
-- per object: hidden, as on master. Ap 40 (Avatar Center) was the class AS
-- MEASURED on the B3 legs (2 of 2 drawn upright vs 0 of 2). PETS PLACEMENT
-- (lane-PET-B 11-05) adds 1 Chest + 9 Spine: their base rotation was composed
-- in world frame and never applied to the offset; the attachment resolve now
-- composes a draw-class root in the point's frame (Viewer.PrimGeom pointFrame;
-- since 11-06, ATTACH BASE ORDER, every root on a base point).
-- C++ twin: SCENE_ANIMESH_DRAW_BIT / scene_animesh_owner_draw.
module Viewer.Animesh
  ( animeshSculptTypeBit
  , animeshDrawSculptTypeBit
  , sculptTypeMarksAnimesh
  , sculptTypeDrawsOwn
  , soIsAnimeshMarked
  , soAnimeshDrawsOwn
  , animeshOwnerOf
  , isAnimeshOwnerRoot
  , animeshDrawEnabled
  , animeshOwnerLidsRef
  , currentAnimeshOwners
  , animeshWearerUUIDs
  ) where

import Data.Bits ((.&.))
import Data.IORef (IORef, newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Word (Word8, Word32)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import LLCommon.UUID (LLUUID)
import Viewer.SceneTypes (SceneObject(..))

-- | Pets drawn on their own skeleton (lane-PET H1). Default ON; opt-out
-- @OPENGIRL_ANIMESH_DRAW=0@ = the 09-24 hide, byte-identical walks (the avatar
-- walks answer 'Nothing' for a pet part, as on master ea7eade65). The C++ walks
-- read the same variable (draw_builder.cpp / scene_object_manager.cpp).
{-# NOINLINE animeshDrawEnabled #-}
animeshDrawEnabled :: Bool
animeshDrawEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ANIMESH_DRAW"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | PCODE_AVATAR, equal to 'Viewer.PrimGeom.llPcodeAvatar'. Not imported, so
-- this module stays a leaf (Frame.DrawLoop and SceneDoubleBuffer import it).
pcodeAvatar :: Word8
pcodeAvatar = 47
{-# INLINE pcodeAvatar #-}

animeshSculptTypeBit :: Word8
animeshSculptTypeBit = 0x80
{-# INLINE animeshSculptTypeBit #-}

-- | The raw (isSculpt, sculptType) test, shared by the boxed and slim records.
sculptTypeMarksAnimesh :: Bool -> Word8 -> Bool
sculptTypeMarksAnimesh isSc st = not isSc && (st .&. animeshSculptTypeBit) /= 0
{-# INLINE sculptTypeMarksAnimesh #-}

soIsAnimeshMarked :: SceneObject -> Bool
soIsAnimeshMarked so = sculptTypeMarksAnimesh (soIsSculpt so) (soSculptType so)
{-# INLINE soIsAnimeshMarked #-}

-- | CLASS HIDE: set by the parser on a MARKED object only, iff it is attached
-- (ParentID /= 0) on attach point 40. Inert elsewhere for the reason the mark is.
animeshDrawSculptTypeBit :: Word8
animeshDrawSculptTypeBit = 0x40
{-# INLINE animeshDrawSculptTypeBit #-}

-- | A marked linkset root of the DRAW class (raw test, boxed and slim records).
sculptTypeDrawsOwn :: Bool -> Word8 -> Bool
sculptTypeDrawsOwn isSc st =
  sculptTypeMarksAnimesh isSc st && (st .&. animeshDrawSculptTypeBit) /= 0
{-# INLINE sculptTypeDrawsOwn #-}

soAnimeshDrawsOwn :: SceneObject -> Bool
soAnimeshDrawsOwn so = sculptTypeDrawsOwn (soIsSculpt so) (soSculptType so)
{-# INLINE soAnimeshDrawsOwn #-}

-- | The animesh linkset root that owns this prim's skeleton, if any.
--
-- Walks @soParentID@ up from the prim (the prim itself counts):
--
--   * the hop just below an avatar (the attachment root) is marked
--     -> 'Just' that hop (a WORN pet; the wearer is never the owner);
--   * the walk ends at a root (@soParentID == 0@) that is marked
--     -> 'Just' that root (an UNATTACHED pet);
--   * anything else (a plain attachment, a plain linkset, an unknown parent,
--     a cycle past the depth cap) -> 'Nothing'.
--
-- The walk stops at the FIRST avatar, so an avatar's own attachments never
-- reach a pet the avatar sits on. An avatar itself is never owned (a seated
-- avatar's soParentID is its seat prim, which may be part of a pet).
-- Depth cap 64, as 'Viewer.Frame.DrawLoop.findAvatarParent' (C7, Wave A).
animeshOwnerOf :: Map Word32 SceneObject -> SceneObject -> Maybe SceneObject
animeshOwnerOf objMap so0
  | soPCode so0 == pcodeAvatar = Nothing
  | otherwise = go (64 :: Int) so0
  where
    go 0 _ = Nothing
    go n obj =
      let pid = soParentID obj
      in if pid == 0
           then if soIsAnimeshMarked obj then Just obj else Nothing
           else case Map.lookup pid objMap of
             Just p | soPCode p == pcodeAvatar ->
                        if soIsAnimeshMarked obj then Just obj else Nothing
             Just p -> go (n - 1) p
             Nothing -> Nothing
{-# INLINE animeshOwnerOf #-}

-- | S4 (lane-PET H1): the owner roots' lids, written by the 60-frame prune sweep
-- (OpenGirl.hs, the same whole-scene pass that keeps owner skeleton state), so
-- the per-frame skin-state feed never scans the scene. PIN_RENDER: written and
-- read on hs-render only.
{-# NOINLINE animeshOwnerLidsRef #-}
animeshOwnerLidsRef :: IORef [Word32]
animeshOwnerLidsRef = unsafePerformIO (newIORef [])

-- | The owners to feed THIS frame: the swept lids still present in @objMap@ and
-- still owner roots there (a departed or re-parented root drops out at once; a
-- NEW pet joins at the next sweep, <= 60 frames, and stays hidden until then,
-- as today). Empty under @OPENGIRL_ANIMESH_DRAW=0@; a HIDE-class owner is left
-- out per object (CLASS HIDE), as that switch leaves out every owner.
currentAnimeshOwners :: Map Word32 SceneObject -> IO [SceneObject]
currentAnimeshOwners objMap
  | not animeshDrawEnabled = pure []
  | otherwise = do
      lids <- readIORef animeshOwnerLidsRef
      pure [ so | lid <- lids, Just so <- [Map.lookup lid objMap], soAnimeshDrawsOwn so
                , isAnimeshOwnerRoot objMap so ]

-- | The avatars WEARING these owners (a worn owner's parent is its wearer, by
-- 'isAnimeshOwnerRoot'). The only joints the owners' root transforms read: the
-- S4 sites snapshot just these ('snapshotJointLookupFor'); unattached pets need
-- none, so a scene with no worn pet takes no joint snapshot at all.
animeshWearerUUIDs :: Map Word32 SceneObject -> [SceneObject] -> [LLUUID]
animeshWearerUUIDs objMap owners =
  [ soFullID w | ow <- owners, soParentID ow /= 0
               , Just w <- [Map.lookup (soParentID ow) objMap], soPCode w == pcodeAvatar ]
{-# INLINE animeshWearerUUIDs #-}

-- | True iff this object IS an animesh owner, i.e.
-- @fmap soLocalID (animeshOwnerOf objMap so) == Just (soLocalID so)@,
-- in one lookup instead of a walk (for whole-scene sweeps such as the
-- 60-frame prune owner set).
isAnimeshOwnerRoot :: Map Word32 SceneObject -> SceneObject -> Bool
isAnimeshOwnerRoot objMap so =
  soPCode so /= pcodeAvatar && soIsAnimeshMarked so &&
  (pid == 0 || maybe False ((== pcodeAvatar) . soPCode) (Map.lookup pid objMap))
  where pid = soParentID so
{-# INLINE isAnimeshOwnerRoot #-}
