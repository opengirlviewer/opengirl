-- | Primitive geometry: cube mesh, scene object transforms, draw builders.
module Viewer.PrimGeom
  ( -- * Cube geometry
    cubeVertices, cubeIndices
    -- * Legacy tree/grass billboard geometry
  , billboardVertices, billboardIndices, buildFoliageModelMatrix
    -- * Constants
  , isLikelyRealUUID, llPcodeVolume, llPcodeAvatar, walkSpeed
  , llPcodeLegacyTree, llPcodeLegacyGrass, isLegacyFoliage
    -- * SceneObject transform helpers
  , soPos, soRot, soScale
    -- * World/HUD transform resolution
  , resolveWorldTransform, resolveWorldTransformAnimated, resolveHUDTransform
  , JointLookup, noJointLookup
    -- * Avatar-rooted chains (the live attachment compose's rule)
  , attachLiveMaxParents, rootIsAvatarWithin
    -- * Draw command builders
  , buildHUDModelMatrix, buildHUDObjectDraw
  , buildObjectDraw, buildObjectDrawAnimated
  ) where

import Data.Word (Word8, Word16, Word32)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Linear (V4(..), V3(..), M44, Quaternion(..), (*^), transpose)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID, uuidBytes)
import Renderer.Types (PBRVertex(..))
import TransformModel (Pos(..), Rot(..), Scale(..), SL, buildModelMatrix, childWorldTransform, hamiltonProduct, quatToMatrix)
import Viewer.Animesh (animeshDrawEnabled, soAnimeshDrawsOwn)
import Viewer.Avatar.RootLift (rootOnSeat)
import Viewer.Camera (Vec3, slToEnginePos)
import Viewer.SceneTypes
import Viewer.Skeleton (defaultBodySize, defaultPelvisToFoot, attachmentIDFromState, isHUDAttachment, attachmentPelvisOffset, attachmentPelvisRotation, attachmentJointIndex, attachmentJointLocalOffset)

-- ================================================================
-- Cube geometry (unit cube for all prims)
-- ================================================================

{-# INLINE cubeVertices #-}
-- | Cube vertices ordered to match SL TextureEntry face numbering.
-- SL box faces (from llvolume.cpp profile sweep with offset=-0.375):
--   TE 0: PATH_BEGIN   — bottom cap (normal  0, 0,-1)
--   TE 1: OUTER_SIDE_0 — right side  (normal  0,-1, 0)
--   TE 2: OUTER_SIDE_1 — front       (normal  1, 0, 0)
--   TE 3: OUTER_SIDE_2 — left side   (normal  0, 1, 0)
--   TE 4: OUTER_SIDE_3 — back        (normal -1, 0, 0)
--   TE 5: PATH_END     — top cap     (normal  0, 0, 1)
cubeVertices :: [PBRVertex]
cubeVertices = concatMap face
  -- Per-face UVs computed from viewer orientation (Vulkan V=0 at top):
  --   For each face, determine screen BL/BR/TR/TL from the viewer's right & up,
  --   then assign UV: BL=(0,1), BR=(1,1), TR=(1,0), TL=(0,0).
  [ ((0,0,-1), (-1,0,0,1), [(s,-s,-s),(-s,-s,-s),(-s,s,-s),(s,s,-s)],   [(1,0),(0,0),(0,1),(1,1)])  -- TE 0: bottom (-Z)
  , ((0,-1,0), (1,0,0,1),  [(-s,-s,-s),(s,-s,-s),(s,-s,s),(-s,-s,s)],   [(0,0),(1,0),(1,1),(0,1)])  -- TE 1: right  (-Y)
  , ((1,0,0),  (0,0,-1,1), [(s,-s,s),(s,-s,-s),(s,s,-s),(s,s,s)],       [(0,1),(0,0),(1,0),(1,1)])  -- TE 2: front  (+X)
  , ((0,1,0),  (1,0,0,1),  [(-s,s,s),(s,s,s),(s,s,-s),(-s,s,-s)],       [(1,1),(0,1),(0,0),(1,0)])  -- TE 3: left   (+Y)
  , ((-1,0,0), (0,0,1,1),  [(-s,-s,-s),(-s,-s,s),(-s,s,s),(-s,s,-s)],  [(1,0),(1,1),(0,1),(0,0)])  -- TE 4: back   (-X)
  , ((0,0,1),  (1,0,0,1),  [(-s,-s,s),(s,-s,s),(s,s,s),(-s,s,s)],       [(0,0),(1,0),(1,1),(0,1)])  -- TE 5: top    (+Z)
  ]
  where
    s = 0.5
    face (n, t, ps, uvs) =
      [ PBRVertex p n uv t (255,255,255,255)
      | (p, uv) <- zip ps uvs
      ]

{-# INLINE cubeIndices #-}
cubeIndices :: [Word16]
cubeIndices = concatMap (\b -> [b,b+1,b+2, b,b+2,b+3]) [0,4,8,12,16,20]

-- ================================================================
-- Build DrawCommand from SceneObject
-- ================================================================

-- | Filter garbage UUIDs: reject UUIDs where first 4 bytes are all zero
-- (except nullUUID which is already filtered by isNull in requestTextures).
-- These are misaligned reads from TextureEntry blobs containing float data
-- like 0x3F800000 (1.0f) that get parsed as UUID bytes.
{-# INLINE isLikelyRealUUID #-}
isLikelyRealUUID :: LLUUID -> Bool
isLikelyRealUUID uuid =
  let bs = uuidBytes uuid
  in not (BS.index bs 0 == 0 && BS.index bs 1 == 0
       && BS.index bs 2 == 0 && BS.index bs 3 == 0)

{-# INLINE llPcodeVolume #-}
-- | llPcodeVolume = 9 (standard prim)
llPcodeVolume :: Word8
llPcodeVolume = 9

{-# INLINE llPcodeAvatar #-}
-- | llPcodeAvatar = 47
llPcodeAvatar :: Word8
llPcodeAvatar = 47

{-# INLINE attachLiveMaxParents #-}
-- | [LIGHTDEPTH] The most parents a prim may sit below its avatar and still be composed live: the engine's walk
-- and gather cap (engine/scene_resolve.cpp kAttachLiveMaxParents). One number for both sides.
attachLiveMaxParents :: Int
attachLiveMaxParents = 16

{-# INLINE rootIsAvatarWithin #-}
-- | [LIGHTDEPTH] FIX-B: True when an avatar (pcode 47) is one of the prim's first @n@ parents. The walk stops at
-- the first avatar, as the engine walk does, so a seated wearer's own parent (its seat) is never reached. A prim
-- with no parent, or an unknown parent before an avatar, is False (a world prim).
rootIsAvatarWithin :: Int -> Map.Map Word32 SceneObject -> SceneObject -> Bool
rootIsAvatarWithin n0 objs = go n0
  where
    go n so
      | n <= 0 || soParentID so == 0 = False
      | otherwise = case Map.lookup (soParentID so) objs of
          Just p  -> soPCode p == llPcodeAvatar || go (n - 1) p
          Nothing -> False

{-# INLINE llPcodeLegacyTree #-}
-- | llPcodeLegacyTree = 0xFF (classic Linden tree; species index in Data[0]).
llPcodeLegacyTree :: Word8
llPcodeLegacyTree = 0xFF

{-# INLINE llPcodeLegacyGrass #-}
-- | llPcodeLegacyGrass = 0x5F (classic Linden grass; species index in State byte).
llPcodeLegacyGrass :: Word8
llPcodeLegacyGrass = 0x5F

{-# INLINE isLegacyFoliage #-}
-- | True for legacy tree/grass pcodes — rendered as billboards, not volume prims.
-- (PCODE_TREE_NEW 0x6F is intentionally excluded: it returns NULL in modern viewers.)
isLegacyFoliage :: Word8 -> Bool
isLegacyFoliage pc = pc == llPcodeLegacyTree || pc == llPcodeLegacyGrass

{-# INLINE walkSpeed #-}
-- | Default walking speed in m/s (SL standard).
walkSpeed :: Float
walkSpeed = 3.2

{-# INLINE soPos #-}
-- | Extract SL-space position from a SceneObject.
soPos :: SceneObject -> Pos SL
soPos so = Pos (V3 (soPosX so) (soPosY so) (soPosZ so))

{-# INLINE soRot #-}
-- | Extract SL-space rotation from a SceneObject.
soRot :: SceneObject -> Rot SL
soRot so = Rot (Quaternion (soRotW so) (V3 (soRotX so) (soRotY so) (soRotZ so)))

{-# INLINE soScale #-}
-- | Extract SL-space scale from a SceneObject.
soScale :: SceneObject -> Scale SL
soScale so = Scale (V3 (soScaleX so) (soScaleY so) (soScaleZ so))

-- | Per-frame snapshot of an avatar's animated joint transforms, in
-- pelvis-relative SL space. The third component is the live per-axis scale
-- carried by the joint matrix columns. Returns @Nothing@ when no animated data is
-- available for the given (avatar, jointIndex) pair, in which case the
-- caller falls back to the rest-pose attachment offset.
--
-- Producer (OpenGirl draw loop) snapshots the per-avatar @worldMatsBuf@
-- (filled by computeAndPokeWorldMatrices / pokeWorldMats) at frame
-- start; the closure captures that pure snapshot. Consumer
-- ('resolveWorldTransformAnimated') invokes it per attachment.
type JointLookup = LLUUID -> Int -> Maybe (V3 Float, Quaternion Float, V3 Float)

-- | Identity 'JointLookup' that returns @Nothing@ for every query — the
-- equivalent of \"no animated data available.\" Causes
-- 'resolveWorldTransformAnimated' to behave bit-identically to
-- 'resolveWorldTransform' (Piece-1 rest-pose path).
{-# INLINE noJointLookup #-}
noJointLookup :: JointLookup
noJointLookup _ _ = Nothing

-- | ATTACH BASE ORDER (lane-PET-B 11-06): every attachment root on a point with a
-- base rotation composes in the point's frame (resolveWorldTransformAnimatedGo's
-- pointFrame). Default ON; opt-out @OPENGIRL_ATTACH_BASE_ORDER=0@ = the 11-05 rule
-- (DRAW-class pets only). The C++ twin reads the same variable
-- (scene_resolve.cpp attachBaseOrderEnabled).
{-# NOINLINE attachBaseOrderEnabled #-}
attachBaseOrderEnabled :: Bool
attachBaseOrderEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_ATTACH_BASE_ORDER"
  pure $! v /= Just "0"

-- | The engine resolver's switch for composing a seated avatar through its seat before its attachments
-- (scene_resolve.cpp seatAttachFixEnabled, rung D10, default ON). This twin follows it while the root lift is on.
{-# NOINLINE seatAttachFixEnabled #-}
seatAttachFixEnabled :: Bool
seatAttachFixEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SEAT_ATTACH_FIX"
  pure $! v /= Just "0"

{-# INLINE resolveWorldTransform #-}
-- | Resolve world-space transform for a SceneObject using rest-pose
-- attachment offsets. Wrapper around 'resolveWorldTransformAnimated'
-- with 'noJointLookup' — preserves the pure pre-Piece-2 behaviour for
-- all callers that don't need animated joint tracking (Oracle dumps,
-- camera focus, tour mode).
resolveWorldTransform :: Map.Map Word32 SceneObject -> SceneObject -> Maybe (Pos SL, Rot SL)
resolveWorldTransform = resolveWorldTransformAnimated noJointLookup

{-# INLINE resolveWorldTransformAnimated #-}
-- | Resolve world-space transform for a SceneObject, optionally using
-- a live animated-joint lookup for avatar attachments.
--
-- Root prims (ParentID=0) use their stored transform directly.
-- Child prims look up parent to compose transforms. Returns Nothing if
-- parent missing. HUD attachments (soState 31-38) and their children
-- return Nothing (not rendered in 3D).
--
-- Avatar attachments (soState > 0, parent is avatar) prefer the live
-- joint matrix from the supplied 'JointLookup'; on lookup miss they
-- fall back to the static rest-pose 'attachmentPelvisOffset' table.
-- The animated path uses the JOINT'S world rotation as the parent
-- rotation for the attachment composition (so attachments rotate with
-- the bone, not just the avatar root); the rest-pose path falls back
-- to the avatar root rotation, preserving Piece-1 behaviour exactly.
resolveWorldTransformAnimated
  :: JointLookup
  -> Map.Map Word32 SceneObject
  -> SceneObject
  -> Maybe (Pos SL, Rot SL)
resolveWorldTransformAnimated = resolveWorldTransformAnimatedGo (64 :: Int)

-- | C7-completion (2026-05-29 deep-review): depth-capped worker behind
-- 'resolveWorldTransformAnimated'. The parent-walk recursion was unbounded,
-- so a cyclic/self soParentID chain from untrusted UDP hung the render
-- thread. Cap the depth at 64 EXACTLY like C7's DrawLoop.findAvatarParent /
-- DrawLoopBody.objHasAngVel walkers -- valid link/attachment chains are far
-- shallower, so well-formed scenes are unchanged; an over-deep/cyclic chain
-- returns Nothing (unresolvable -> skipped, same as a missing parent).
{-# INLINE resolveWorldTransformAnimatedGo #-}
resolveWorldTransformAnimatedGo
  :: Int
  -> JointLookup
  -> Map.Map Word32 SceneObject
  -> SceneObject
  -> Maybe (Pos SL, Rot SL)
resolveWorldTransformAnimatedGo _ _ _ so | soParentID so == 0 = Just (soPos so, soRot so)
resolveWorldTransformAnimatedGo depth jointLookup objects so
  | depth <= 0 = Nothing  -- C7 cap: cyclic/over-deep parent chain (untrusted UDP)
  | isHUDAttachment (soState so) = Nothing  -- HUD attachment: skip 3D render
  | otherwise =
  case Map.lookup (soParentID so) objects of
    Nothing -> Nothing  -- parent not received yet, skip
    Just parent
      -- Child of HUD attachment: also skip
      | isHUDAttachment (soState parent) -> Nothing
      -- Attachment on avatar: position relative to attachment joint
      | soState so > 0 && soPCode parent == llPcodeAvatar ->
        case (attachmentPelvisOffset (attachmentIDFromState (soState so)), wearerWorld parent) of
          (Nothing, _) -> Nothing  -- unknown attachment point
          (_, Nothing) -> Nothing  -- the wearer's seat is not here yet
          (Just (jx, jy, jz), Just (Pos (V3 pxp pyp pzp), avatarRot)) ->
            let avatarUUID = soFullID parent
                -- [ROOTLIFT] No standing part for a wearer seated on an object (scene_resolve.cpp
                -- resolveAttachment, same rule). Each avatar's own lift comes inside the joints' z.
                renderZ | rootOnSeat (soParentID parent) = pzp
                        | otherwise = pzp - 0.5 * defaultBodySize + defaultPelvisToFoot
                renderRootPos = Pos (V3 pxp pyp renderZ) :: Pos SL
                identityRot = Rot (Quaternion 1 (V3 0 0 0)) :: Rot SL
                attachID = attachmentIDFromState (soState so)
                -- Piece-2 (animated joint tracking): combine live joint
                -- pose with the per-attachment local offset. mAnim is
                -- 'Just (animPos, animRot, localOffset)' only when BOTH
                -- the per-avatar snapshot AND the per-attachment local
                -- offset are available; otherwise we fall through to
                -- the Piece-1 rest-pose path which is preserved
                -- verbatim below.
                mAnim = do
                  jointIdx <- attachmentJointIndex attachID
                  (animPos, animRot, animScale) <- jointLookup avatarUUID jointIdx
                  (lox, loy, loz) <- attachmentJointLocalOffset attachID
                  let V3 sx sy sz = animScale
                  Just (animPos, animRot, V3 (sx * lox) (sy * loy) (sz * loz))
                -- (jointWorldPos, jointWorldRot) = attachment-point's
                -- world-frame pos+rot — i.e. the frame the attachment
                -- composes against. Animated path applies the joint's
                -- LIVE rotation to the joint-local offset before
                -- avatar-root composition; rest path uses the pre-baked
                -- 'attachmentPelvisOffset' value directly (preserves
                -- Piece-1 bit-identity).
                (jointWorldPos, jointWorldRot) = case mAnim of
                  Just (animPos, animRot, localOffsetV) ->
                    let jointPelvisPos = Pos animPos :: Pos SL
                        jointPelvisRot = Rot animRot :: Rot SL
                        localOffsetPos = Pos localOffsetV :: Pos SL
                        -- Attach-point in pelvis-local: joint pos + joint rot * local offset
                        (attachPelvisPos, _) =
                          childWorldTransform jointPelvisRot jointPelvisPos localOffsetPos identityRot
                    in childWorldTransform avatarRot renderRootPos attachPelvisPos jointPelvisRot
                  Nothing ->
                    let jointOffset = Pos (V3 jx jy jz) :: Pos SL
                    in childWorldTransform avatarRot renderRootPos jointOffset identityRot
                -- Attachment world transform: use the JOINT'S world
                -- rotation as the parent rotation so attachments
                -- rotate with the animated bone. In Piece-1 we used
                -- avatarRot here; that's identical to jointWorldRot
                -- in the rest-pose fallback (childRot=identity ⇒
                -- worldRot=avatarRot·identity=avatarRot).
                (wPos0, wRot0) =
                  childWorldTransform jointWorldRot jointWorldPos (soPos so) (soRot so)
                -- ATTACH BASE ORDER (lane-PET-B 11-06; PETS PLACEMENT 11-05
                -- did it for DRAW-class pets only): EVERY attachment root on a
                -- point with a base rotation composes in the attach point's
                -- frame, joint -> point base rotation -> local:
                --   wRot = jointWorldRot * base * localRot
                --   wPos = jointWorldPos + jointWorldRot * (base * localPos)
                -- (public LSL docs: a root's local pos/rot are relative to its
                -- attach point). A point with no base rotation takes the
                -- Piece-1 expression below, unchanged. With the opt-out
                -- OPENGIRL_ATTACH_BASE_ORDER=0 only a DRAW-class pet does (the
                -- 11-05 rule). C++ twin: scene_resolve.cpp attachBaseCompose.
                pointFrame = attachBaseOrderEnabled || (soAnimeshDrawsOwn so && animeshDrawEnabled)
                -- Per-attachment-point base rotation from avatar_lad.xml
                -- (Piece-1). Composed on TOP of the animated joint
                -- rotation so the per-attachment base rotation stays
                -- correct regardless of bone animation.
                (wPos, wRot) = case attachmentPelvisRotation attachID of
                  Just (rx, ry, rz, rw) ->
                    let baseRot = Rot (Quaternion rw (V3 rx ry rz)) :: Rot SL
                    in if pointFrame
                         then childWorldTransform (hamiltonProduct jointWorldRot baseRot)
                                jointWorldPos (soPos so) (soRot so)
                         else (wPos0, hamiltonProduct baseRot wRot0)
                  Nothing -> (wPos0, wRot0)
            in Just (wPos, wRot)
      -- Normal parent-child
      | otherwise ->
        case resolveWorldTransformAnimatedGo (depth - 1) jointLookup objects parent of
          Nothing -> Nothing  -- parent is HUD, unresolvable, or depth-capped: skip
          Just (parentPos, parentRot) ->
            Just (childWorldTransform parentRot parentPos (soPos so) (soRot so))
  where
    -- The wearer's world position and rotation. A seated wearer's own numbers are relative to its seat, so they
    -- go through the seat's chain first (scene_resolve.cpp resolveWalk, rung D10). Standing: its own numbers.
    wearerWorld av
      | rootOnSeat (soParentID av) && seatAttachFixEnabled =
          resolveWorldTransformAnimatedGo (depth - 1) jointLookup objects av
      | otherwise = Just (soPos av, soRot av)

{-# INLINE resolveHUDTransform #-}
-- | Resolve HUD-space transform for HUD attachment objects.
-- HUD root prims (soState 31-38) use their stored pos/rot directly (attachment-local space).
-- Child prims of HUD roots compose parent-child transforms in HUD space.
-- Returns Nothing for non-HUD objects.
resolveHUDTransform :: Map.Map Word32 SceneObject -> SceneObject -> Maybe (Pos SL, Rot SL)
resolveHUDTransform = resolveHUDTransformGo (64 :: Int)

-- C7-completion (2026-05-29 deep-review): same depth cap as
-- 'resolveWorldTransformAnimatedGo' -- the HUD parent-walk recursion was also
-- unbounded, so a cyclic/self soParentID chain from untrusted UDP could hang
-- the render thread. 64 is far above any valid HUD nesting depth.
{-# INLINE resolveHUDTransformGo #-}
resolveHUDTransformGo :: Int -> Map.Map Word32 SceneObject -> SceneObject -> Maybe (Pos SL, Rot SL)
-- HUD-CHILD COLLAPSE FIX (2026-07-10, yeuph live report: multi-prim HUD children
-- stack on the root). Child prims of an attachment linkset carry the SAME attach
-- State byte as the root — the world path's own attachment branch is the in-repo
-- spec for this: it requires `soState so > 0 && soPCode parent == llPcodeAvatar`
-- (resolveWorldTransformAnimatedGo :205), i.e. state alone does NOT identify the
-- root. The old guard here (`isHUDAttachment (soState so) -> use own pos/rot`)
-- therefore fired for every CHILD too, misreading its PARENT-relative offset as
-- anchor-relative — all prims of the linkset clustered at the anchor, stacked in
-- depth by the px->tz remap ("renders right behind the parent"). Root is now
-- "HUD state AND parented to the avatar"; everything else composes up the chain.
--
-- CHANGE BOTH (lane-HPFEED SDBW, 2026-11-26): the SDB worker picks its HUD rows with the engine's
-- candidate rule (sdbwBuildHudCandidates, engine/scene_resolve.cpp), which must stay a SUPERSET of
-- the rows this walk accepts. Changing this rule (the depth cap, the root test, the parent-missing
-- case) changes that proof: change the engine rule with it, then run the sdbw-hud-selftest exe.
-- The proof also needs the engine's rows and this walk's rows to agree on pcode, state and parentId,
-- and they are not the same records. The engine table holds the worker's RAW records, marshaled by
-- 'pokeResolveInputFrom' (Viewer.SceneFFI; the Storable poke of 'sceneObjectToResolveInput' on the
-- OPENGIRL_INC5_MARSHAL=0 lane). This walk reads objAng, the records after the worker's angVel patch
-- ('applyAngVelFrom' via 'patchOne' / 'applyAngVelLocal', Viewer.SceneDoubleBuffer), which today
-- rewrites soRotX..W only. A patch or marshal change that touches pcode, state or parentId can drop
-- HUD rows with no fallback and no witness, and the selftest cannot see it (it patches with its own
-- rotation-only stand-in): keep those fields out of the patch, or change the engine rule with it.
resolveHUDTransformGo depth objects so
  | depth <= 0 = Nothing  -- C7 cap: cyclic/over-deep parent chain (untrusted UDP)
  | otherwise =
    case Map.lookup (soParentID so) objects of
      Just parent
        | soPCode parent == llPcodeAvatar ->
            -- Parented to an avatar = attachment ROOT prim. HUD root iff HUD state;
            -- non-HUD attachment roots are the world path's business.
            if isHUDAttachment (soState so)
              then Just (soPos so, soRot so)  -- attach-point-local pos/rot
              else Nothing
        | otherwise ->
            -- Child/descendant prim: HUD-ness flows from the chain (the root
            -- decides); compose the local transform onto the resolved parent.
            case resolveHUDTransformGo (depth - 1) objects parent of
              Nothing -> Nothing  -- not a HUD descendant
              Just (parentPos, parentRot) ->
                Just (childWorldTransform parentRot parentPos (soPos so) (soRot so))
      Nothing
        -- Parent not streamed yet (or parentID 0). Preserve the pre-fix root
        -- behavior for HUD-state prims so a root whose avatar object hasn't
        -- arrived still renders; re-resolves correctly once the parent lands.
        | isHUDAttachment (soState so) -> Just (soPos so, soRot so)
        | otherwise -> Nothing

{-# INLINE buildHUDModelMatrix #-}
-- | Build a HUD-specific model matrix. Same as buildModelMatrix but uses
-- remap (a,b,c) -> (-b, c, a) instead of (-b, c, -a). This preserves face
-- orientation so HUD prims face the camera correctly and textures aren't mirrored.
buildHUDModelMatrix :: Pos SL -> Rot SL -> Scale SL -> V4 (V4 Float)
buildHUDModelMatrix pos rot (Scale (V3 sx sy sz)) =
  let m33T = transpose (quatToMatrix rot)
      V3 c0 c1 c2 = m33T
      -- HUD remap: (a,b,c) -> (-b, c, a)  -- differs from scene remap in last component
      remap (V3 a b c) = V3 (-b) c a
      ec0 = sx *^ remap c0
      ec1 = sy *^ remap c1
      ec2 = sz *^ remap c2
      -- Translation: also use HUD remap for position
      Pos (V3 px py pz) = pos
      tx = -py; ty = pz; tz = px
      V3 a0 a1 a2 = ec0
      V3 b0 b1 b2 = ec1
      V3 c0' c1' c2' = ec2
  in V4 (V4 a0 b0 c0' tx)
        (V4 a1 b1 c1' ty)
        (V4 a2 b2 c2' tz)
        (V4  0  0   0   1)

{-# INLINE buildHUDObjectDraw #-}
buildHUDObjectDraw :: Map.Map Word32 SceneObject -> SceneObject -> Maybe (M44 Float, Vec3, Float)
buildHUDObjectDraw objects so = case resolveHUDTransform objects so of
  Nothing -> Nothing
  Just (worldPos, worldRot) ->
    let mm    = buildHUDModelMatrix worldPos worldRot (soScale so)
        Pos (V3 wx wy wz) = worldPos
        -- HUD position remap: (-wy, wz, wx) to match buildHUDModelMatrix
        wc    = (-wy, wz, wx)
        mx    = let Scale (V3 sx sy sz) = soScale so
                in max sx (max sy sz)
        wr    = mx * 0.87
    in Just (mm, wc, wr)

{-# INLINE buildObjectDraw #-}
-- | Build model matrix, world center, and radius for a SceneObject.
-- Rest-pose-attachment wrapper around 'buildObjectDrawAnimated'.
buildObjectDraw :: Map.Map Word32 SceneObject -> SceneObject -> Maybe (M44 Float, Vec3, Float)
buildObjectDraw = buildObjectDrawAnimated noJointLookup

{-# INLINE buildObjectDrawAnimated #-}
-- | Build model matrix, world center, and radius for a SceneObject,
-- consulting the supplied 'JointLookup' for animated attachment
-- transforms. Returns Nothing if parent is missing (orphan child).
buildObjectDrawAnimated
  :: JointLookup
  -> Map.Map Word32 SceneObject
  -> SceneObject
  -> Maybe (M44 Float, Vec3, Float)
buildObjectDrawAnimated jointLookup objects so =
  case resolveWorldTransformAnimated jointLookup objects so of
    Nothing -> Nothing
    Just (worldPos, worldRot) ->
      let mm    = buildModelMatrix worldPos worldRot (soScale so)
          Pos (V3 wx wy wz) = worldPos
          wc    = slToEnginePos (wx, wy, wz)
          mx    = let Scale (V3 sx sy sz) = soScale so
                  in max sx (max sy sz)
          -- Avatar objects and attachments need generous bounding spheres:
          -- Avatar body is ~2m tall but scale is (1,1,1), and attachments
          -- extend far beyond their object scale due to bone transforms.
          isAvatar = soPCode so == 47  -- llPcodeAvatar
          isAttachment = soParentID so /= 0
          wr    = if isAvatar then 3.0
                  else if isAttachment then max (mx * 0.87) 3.0
                  else mx * 0.87
      in Just (mm, wc, wr)

-- ================================================================
-- Legacy tree/grass billboard geometry
-- ================================================================

-- | Crossed-quad billboard for legacy trees/grass: two perpendicular vertical
-- quads (a "+" seen from above) in SL-LOCAL space — up = +Z, base at Z=0,
-- extending to Z=1; each quad spans [-0.5, 0.5] in its horizontal axis. The
-- species texture maps across the full quad. Rendered double-sided with an
-- alpha-mask cutout so it reads as 3D foliage from any view angle without
-- per-frame camera-facing. Scale to real size via 'buildFoliageModelMatrix'.
billboardVertices :: [PBRVertex]
billboardVertices =
  -- Quad A: spans X, faces ±Y
  [ PBRVertex (-0.5, 0, 0) (0,1,0) (0,1) (1,0,0,1) white
  , PBRVertex ( 0.5, 0, 0) (0,1,0) (1,1) (1,0,0,1) white
  , PBRVertex ( 0.5, 0, 1) (0,1,0) (1,0) (1,0,0,1) white
  , PBRVertex (-0.5, 0, 1) (0,1,0) (0,0) (1,0,0,1) white
  -- Quad B: spans Y, faces ±X
  , PBRVertex (0, -0.5, 0) (1,0,0) (0,1) (0,1,0,1) white
  , PBRVertex (0,  0.5, 0) (1,0,0) (1,1) (0,1,0,1) white
  , PBRVertex (0,  0.5, 1) (1,0,0) (1,0) (0,1,0,1) white
  , PBRVertex (0, -0.5, 1) (1,0,0) (0,0) (0,1,0,1) white
  ]
  where white = (255,255,255,255)
{-# INLINE billboardVertices #-}

-- | Index list for the two crossed quads (8 verts, 12 indices / 4 triangles).
billboardIndices :: [Word16]
billboardIndices = [0,1,2, 0,2,3,  4,5,6, 4,6,7]
{-# INLINE billboardIndices #-}

-- | Model matrix for a legacy tree/grass billboard: positioned at the SL-space
-- object position, no rotation, scaled to (width, width, height) in SL space.
-- 'buildModelMatrix' applies the SL→engine remap, so local +Z (up) maps to engine
-- up and the crossed quads stand vertically, anchored at the base.
buildFoliageModelMatrix :: Pos SL -> Float -> Float -> M44 Float
buildFoliageModelMatrix pos width height =
  buildModelMatrix pos identityRot (Scale (V3 width width height))
  where identityRot = Rot (Quaternion 1 (V3 0 0 0))
{-# INLINE buildFoliageModelMatrix #-}
