{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}
-- | Viewer.Frame.DrawLoop
--
-- Phase 0F Wave 3 extraction (2026-05-27) — third surgical reduction of
-- the per-object draw loop body in @app\/OpenGirl.hs@. This wave pulls
-- the /pure/ helper functions that the draw loop body depends on out of
-- the inline @let@ bindings inside the @forM_ drawLoopList@ iterator
-- and lifts them to top-level definitions so future waves can extract
-- the surrounding loop body itself.
--
-- == Scope of this wave
--
-- Wave 3 extracts the pure helpers that were inline @let@-bindings in
-- the per-object iterator body:
--
--   * Visibility classifier predicates (the 70\/74\/26-joint
--     'MeshClassification' computed per rigged-mesh).
--   * Avatar-root helpers (@findAvatarParent@, @computeAvatarRootM44@,
--     @resolveBakedTexFromAvatar@) used by the rigged-mesh skinned
--     draw path.
--   * Face-visibility helpers (@staticFaceInvisible@,
--     @skinnedFaceInvisible@, @staticLayerForFace@,
--     @meshHeadLayerForFace@) used by both the static and
--     skinned emit branches.
--
-- The /imperative/ outer iterator body (the @forM_ drawLoopList@ that
-- writes 'DrawCommand' \/ 'SkinnedDrawCommand' entries via the
-- 'Viewer.Frame.DrawEmit' helpers) is NOT yet extracted — its closure
-- surface still spans ~40 'IORef' \/ 'Ptr' refs plus ~30 per-iteration
-- locals (texture caches, material caches, render-snapshot maps,
-- diagnostic counters, palette pointers, scene-graph state, etc.).
-- Lifting it cleanly is a future wave; Wave 3 unblocks that work by
-- making the classifier + avatar-root + face-visibility helpers
-- explicit + pure + testable.
--
-- The three deferred Wave-2 helpers (@emitSkinnedSingle'@,
-- @emitSkinnedPerFace'@, @unitFallback@) remain inline in
-- @app\/OpenGirl.hs@ for the same reason: they close over per-iteration
-- locals (@meshPalettePtr@, @nJointsSkin@, @texIDs@, @texFaces@,
-- @renderMats@, @objLID@, @objMeshStr@, @objHoverHash@,
-- @skinnedFaceInvisible@, @meshHeadLayerPerFace@, @getMaterialBaked@,
-- @diagOn@, @tpDiagFire@, @settleNow@, @frameCount@, @soMeshID so@,
-- @soLocalID so@, the 'Ptr SkinnedDrawCommand' bump array, the
-- 'Ptr Word32' hash array, the 'Ptr Int' index pointers, plus the
-- @pokeDrawCrash@ callback). Wave 3's classifier extraction is a
-- prerequisite for any later wave that lifts those helpers — the
-- classifier flags they close over now have an explicit, named type
-- ('MeshClassification') instead of being a five-element @let@-tuple
-- inside a single branch.
--
-- == /Critical landmines — DO NOT RE-INTRODUCE/
--
-- > **Visibility classifier semantics PRESERVED BIT-EXACT.** The
-- > 'isNonSentinelTexIDs', 'classifyMesh' definitions in this module
-- > reproduce the exact same logic as the inline @let@ bindings that
-- > previously lived at @app\/OpenGirl.hs:5974-5990@. The sclera fix
-- > in commit @c8778c8@ relied on the @70j == isMeshHeadPart@ +
-- > @74j+ == isBodyDetail@ + @nJointsSkin >= 26 && not isNonSentinel@
-- > @== isRiggedFallthrough@ partitioning; that partitioning is
-- > unchanged here. CLAUDE.md: "DO NOT touch the visibility classifier
-- > — sclera fix is in c8778c8."
--
-- > **'crashPhasePtr' poke calls are NOT in this module.** All
-- > @pokeDrawCrash@ call sites remain in @app\/OpenGirl.hs@ (FRAME,
-- > LOOP-START, OBJ, DC-S, DC-F, SDC-S, SDC-F, RIG-S, RIG-F, EYE-L,
-- > EYE-R, LASH, DONE). This module only exposes pure helpers — none
-- > of its functions are positioned to need diagnostic markers.
-- > CLAUDE.md: "DO NOT remove crashPhasePtr poke calls — they're crash
-- > diagnostics."
--
-- > **'paletteInvalidQueueRef' NOT read or written here.** Carried
-- > forward from Wave 1's PaletteEngine extraction. Palette buffers
-- > are freed on the render thread only; this module does no
-- > allocation or freeing of any kind.
--
-- > **No 'forkIO' anywhere.** All functions in this module are pure
-- > (no IO).
--
-- == GHC INLINE discipline
--
-- Every exported function carries @{-# INLINE #-}@. This is required
-- by the project-wide module extraction rule
-- (@<repo>\/CLAUDE.md@): @"Module extraction REQUIRES INLINE pragmas
-- on all exported functions — GHC binary layout sensitivity breaks TP
-- without them."@ The classifier predicates run in the hottest part of
-- the draw loop (once per rigged-mesh per frame); the face-visibility
-- helpers are called once per face per object per frame. Missing
-- INLINE here would be a catastrophic allocation regression in the
-- hot path.
--
module Viewer.Frame.DrawLoop
  ( -- * Visibility classifier
    MeshClassification(..)
  , classifyMesh
  , isNonSentinelTexIDs

    -- * Avatar-root helpers
  , findAvatarParent
  , computeAvatarRootM44
  , ownerRootM44
  , ownerSkinGated
  , m44ColMajor
  , seatCorrectAvatarRoot
  , resolveBakedTexFromAvatar

    -- * Face-visibility helpers (static path)
  , staticFaceInvisible
  , staticLayerForFace

    -- * Face-visibility helpers (skinned path)
  , skinnedFaceInvisible
  , meshHeadLayerSingle
  , meshHeadLayerForFace
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Data.Map.Strict (Map)
import Data.Word (Word32)
import Linear (V3(..), V4(..), M44, Quaternion(..))

import LLCommon.UUID
  ( LLUUID, nullUUID, isNull, isBakedSentinel, sentinelToBakedTEIndex
  , imgTransparent, imgAlphaGrad, imgAlphaGrad2D )
import LLPrimitive.TextureEntry (LLTextureEntry(..))
import Renderer.Types (RenderLayer(..))
import TransformModel (Pos(..), Rot(..), Scale(..), buildModelMatrix, SL)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.Animesh (soIsAnimeshMarked, soAnimeshDrawsOwn, animeshDrawEnabled)
import Viewer.Avatar.RootLift (avatarRootPos, rootOnSeat)
import Viewer.PrimGeom (llPcodeAvatar, soRot, resolveWorldTransform, resolveWorldTransformAnimated, JointLookup)

-- ---------------------------------------------------------------------------
-- Visibility classifier
-- ---------------------------------------------------------------------------

-- | Classification of a rigged-mesh object's visibility/handling
-- category, derived from its texture-ID list + skin-joint count.
--
-- Computed once per rigged-mesh per frame at
-- @app\/OpenGirl.hs:5974-5990@ (post-Wave-3: via 'classifyMesh').
-- Used to drive face-invisibility logic, render-layer selection,
-- material-binding force-opaque flag, alpha-mask flag, and post-TP
-- diagnostic logging.
--
-- /Hard rule (CLAUDE.md): semantics must remain bit-exact across waves./
-- The sclera fix in commit @c8778c8@ relies on this partitioning.
data MeshClassification = MeshClassification
  { mcIsNonSentinel       :: !Bool
    -- ^ True iff NO texture in 'soTextureIDs' is a baked-sentinel UUID.
    -- A sentinel UUID indicates the server has tagged the face with a
    -- baked-region marker (the actual baked texture lives at the
    -- avatar's TE[bakedIdx]). Non-sentinel = real textured face,
    -- typically a Bento mesh body / clothing / mesh head.
  , mcIsBodyDetail        :: !Bool
    -- ^ Body detail: 74+ joints, non-sentinel (Bento mesh body).
    -- @forceOpaque@ because TE alpha=0 is a pre-HUD default.
  , mcIsMeshHeadPart      :: !Bool
    -- ^ Mesh head parts: exactly 70 joints, non-sentinel.
    -- LeLutka etc. use 70j for eye\/eyelash\/eyebrow overlays.
    -- These need 'AlphaModeMask' for eyelash alpha cutout.
  , mcIsMeshClothing      :: !Bool
    -- ^ Mesh clothes: non-sentinel, 26-69 joints (not head, not body).
    -- @forceOpaque@ because HUD scripts set TE alpha; we don't run
    -- scripts so the low values persist.
  , mcIsRiggedFallthrough :: !Bool
    -- ^ Generic rigged sentinel: nJointsSkin >= 26 AND has at least
    -- one baked-sentinel texture. Catches sentinel-tagged rigged
    -- meshes that didn't match any of the above buckets.
  } deriving (Show, Eq)

-- | True iff none of the supplied texture UUIDs is a baked-sentinel.
-- Hot helper used by 'classifyMesh' and also by the post-loop
-- diagnostic logging in @app\/OpenGirl.hs@.
{-# INLINE isNonSentinelTexIDs #-}
isNonSentinelTexIDs :: [LLUUID] -> Bool
isNonSentinelTexIDs texIDs = not (any isBakedSentinel texIDs)

-- | Classify a rigged-mesh object based on its texture-ID list +
-- skin-joint count. Bit-exact port of the inline @let@ bindings that
-- previously lived at @app\/OpenGirl.hs:5974-5990@.
--
-- /CLAUDE.md hard rule: visibility classifier semantics MUST remain/
-- /bit-exact across module extractions — sclera fix in c8778c8/
-- /relies on the 70-joint == HEAD, 74+-joint == BODY, 26-69-joint/
-- /non-sentinel == CLOTHING partitioning./
{-# INLINE classifyMesh #-}
classifyMesh
  :: [LLUUID]            -- ^ 'soTextureIDs' (after face-data fallback)
  -> Int                 -- ^ @nJointsSkin@ (joint count from skin asset)
  -> MeshClassification
classifyMesh texIDs nJointsSkin =
  let !isNonSentinel    = isNonSentinelTexIDs texIDs
      -- Body detail: 74+ joints, non-sentinel (Bento mesh body).
      !isBodyDetail     = isNonSentinel && nJointsSkin >= 74
      -- Mesh head parts: exactly 70 joints, non-sentinel.
      !isMeshHeadPart   = isNonSentinel && nJointsSkin == 70
      -- Mesh clothes: non-sentinel, 26-69 joints (not head).
      !isMeshClothing   = isNonSentinel && not isBodyDetail && not isMeshHeadPart
      -- Rigged sentinel fallthrough: sentinel + 26+ joints, doesn't match above
      !isRiggedFallthrough = nJointsSkin >= 26 && not isNonSentinel
  in MeshClassification
       { mcIsNonSentinel       = isNonSentinel
       , mcIsBodyDetail        = isBodyDetail
       , mcIsMeshHeadPart      = isMeshHeadPart
       , mcIsMeshClothing      = isMeshClothing
       , mcIsRiggedFallthrough = isRiggedFallthrough
       }

-- ---------------------------------------------------------------------------
-- Avatar-root helpers
-- ---------------------------------------------------------------------------

-- | Walk up the @soParentID@ chain looking for an avatar parent.
-- Used to find the avatar that owns an attached rigged-mesh prim, so
-- the skinned draw can use the avatar root transform instead of the
-- attachment point. Stops at the first avatar found (LL only allows one
-- avatar per attachment chain) or returns 'Nothing' if the chain
-- reaches a root before finding an avatar.
--
-- Bit-exact port of the inline @let@ definition at
-- @app\/OpenGirl.hs:5854-5860@.
--
-- ANIMESH (lane D, 2026-09-24): when the hop just below the avatar -- the
-- attachment root -- is an animated-mesh linkset root ('soIsAnimeshMarked'),
-- the answer is 'Nothing': the linkset deforms its own skeleton, not the
-- wearer's. Before this, a worn animesh pet's tiny joint-position overrides
-- were merged into the WEARER's skeleton (the crumpled avatar a8293cea at
-- Velvet). 'Nothing' routes it exactly as an unattached animesh already is.
-- Twins kept in step: 'findAvatarParentSlim' (SceneDoubleBuffer.hs),
-- resolveAvatarLIDOwn/Snap/SnapMemo (draw_builder.cpp), getAvatarParents
-- (scene_object_manager.cpp).
--
-- SKELETON OWNER (lane-PET H1, PET-PLAN 7ef085af): the answer is now the
-- skeleton OWNER -- an avatar, or the marked animesh linkset ROOT, which owns
-- its own skeleton like an avatar does (the hop below the avatar for a worn
-- pet; the parentId-0 root for an unattached one; 'Viewer.Animesh.animeshOwnerOf').
-- Callers that need a real avatar test @soPCode == llPcodeAvatar@ on the answer.
-- An avatar input and @OPENGIRL_ANIMESH_DRAW=0@ take the walk below unchanged.
{-# INLINE findAvatarParent #-}
findAvatarParent :: Map Word32 SceneObject -> SceneObject -> Maybe SceneObject
findAvatarParent objMap so0
  | animeshDrawEnabled && soPCode so0 /= llPcodeAvatar = goOwn (64 :: Int) so0
  | otherwise = go (64 :: Int) so0
  where
    -- CLASS HIDE (lane-PET 11-04): only a DRAW-class root owns; a HIDE-class
    -- marked root answers exactly as 'go' does (Nothing), per object.
    goOwn 0 _ = Nothing
    goOwn n obj =
      let pid = soParentID obj
      in if pid == 0
           then if soAnimeshDrawsOwn obj then Just obj else Nothing
           else case Map.lookup pid objMap of
             Just p | soPCode p == llPcodeAvatar ->
                        if soIsAnimeshMarked obj
                          then (if soAnimeshDrawsOwn obj then Just obj else Nothing)
                          else Just p
             Just p -> goOwn (n - 1) p
             Nothing -> Nothing
    -- C7 fix (Wave A): depth cap guards against a cyclic/self soParentID chain
    -- from untrusted UDP, which previously hung the render thread in an
    -- unbounded walk. Valid attachment chains are far shallower than 64, so
    -- behavior is unchanged for well-formed scenes.
    go 0 _ = Nothing
    go n obj =
      let pid = soParentID obj
      in if pid == 0 then Nothing
         else case Map.lookup pid objMap of
           Just p | soPCode p == llPcodeAvatar ->
                      if soIsAnimeshMarked obj then Nothing else Just p
           Just p -> go (n - 1) p  -- walk up
           Nothing -> Nothing

-- | Compute the rigged-mesh skinned model matrix from the avatar root
-- (or fall back to the prim's own model matrix if no avatar found).
--
-- Bit-exact port of the @avatarRootM44@ inline @let@ at
-- @app\/OpenGirl.hs:5862-5875@.
--
-- The self-avatar (matching @myAgentID@) uses the predicted client-side
-- position + body yaw instead of the server's last-received transform,
-- so the avatar visually tracks the predicted-walk path without 0.2s of
-- network lag.
--
-- The height rule is 'Viewer.Avatar.RootLift.avatarRootPos': the default body's
-- height plus this avatar's own @dz@; seated on an object, no standing part
-- (the seat test reads @soParentID@, which 'seatCorrectAvatarRoot' keeps).
{-# INLINE computeAvatarRootM44 #-}
computeAvatarRootM44
  :: Maybe SceneObject            -- ^ @maybeAvatar@ (parent if any)
  -> M44 Float                    -- ^ fallback @mm@ if no avatar parent
  -> LLUUID                       -- ^ @myAgentID@
  -> (Float, Float, Float)        -- ^ @ownPredPos@ — client-predicted self-avatar position
  -> Rot SL                       -- ^ @ownBodyRot@ — client-predicted self-avatar body yaw
  -> Float                        -- ^ @dz@ — this avatar's root lift this frame, metres (0 = the default body)
  -> M44 Float
computeAvatarRootM44 maybeAvatar mm myAgentID ownPredPos ownBodyRot dz =
  case maybeAvatar of
    Just avatar ->
      let isSelf = soFullID avatar == myAgentID
          (ppx', ppy', ppz') = ownPredPos
          px = if isSelf then ppx' else soPosX avatar
          py = if isSelf then ppy' else soPosY avatar
          pz = if isSelf then ppz' else soPosZ avatar
          rootRot = if isSelf then ownBodyRot else soRot avatar
          rootPos = avatarRootPos (rootOnSeat (soParentID avatar)) dz rootRot (Pos (V3 px py pz))
          rootScale = Scale (V3 1 1 1) :: Scale SL
      in buildModelMatrix rootPos rootRot rootScale
    Nothing -> mm  -- fallback (already M44)

-- | SKELETON OWNER root matrix (lane-PET H1, prereg sec 3): the skin root of
-- an animesh owner (a marked linkset root, pcode /= 47), the twin of
-- 'computeAvatarRootM44' for avatars. Callers branch on @soPCode@.
--
-- P0: the root prim's WORLD pos+rot as drawn this frame
-- ('resolveWorldTransformAnimated' with the frame's JointLookup; a worn pet
-- composes through its wearer's attach joint), unit scale. (The O3 placement
-- legs pick the final rule; until then P0, the build-1 default.)
--
-- 'Nothing' = the root's world transform is unresolvable this frame (wearer or
-- parent not received, HUD, depth cap): the caller treats the owner as not
-- ready, exactly as an avatar with no root. FREE (POD in, POD out); evaluated
-- inside the PIN_RENDER skin-state feed.
{-# INLINE ownerRootM44 #-}
ownerRootM44
  :: JointLookup
  -> Map Word32 SceneObject
  -> SceneObject                  -- ^ the owner root
  -> Maybe (M44 Float)
ownerRootM44 jl objMap root =
  case resolveWorldTransformAnimated jl objMap root of
    Nothing -> Nothing
    Just (pos, rot) -> Just (buildModelMatrix pos rot (Scale (V3 1 1 1)))

-- | Column-major 16 floats of an M44: the layout the skin-state feed's local
-- @colF@ / @col@ already build for avatars (S4 owners share it).
{-# INLINE m44ColMajor #-}
m44ColMajor :: M44 Float -> [Float]
m44ColMajor (V4 (V4 a0 a1 a2 a3) (V4 b0 b1 b2 b3) (V4 c0 c1 c2 c3) (V4 d0 d1 d2 d3)) =
  [a0,b0,c0,d0, a1,b1,c1,d1, a2,b2,c2,d2, a3,b3,c3,d3]

-- | S4 (lane-PET H1): the skin-state @gated@ value of an animesh owner, the twin
-- of the avatar feed's rule. 1 = hold (the engine self-build skips it).
--
--   * no root matrix this frame ('ownerRootM44' = Nothing) -> 1;
--   * worn by SELF in mouselook -> 1 (hides with the self body);
--   * else the owner's own readiness row: @Just False@ -> 1, @Just True@ -> 0,
--     no row -> 0 when the load gate is off (empty map), else 1 (HOLD until
--     computeReadyAvatars has judged it, exactly as an avatar).
-- An owner worn by self is NOT exempt from its readiness row (no half-pets, O2b).
{-# INLINE ownerSkinGated #-}
ownerSkinGated
  :: Num a
  => LLUUID                       -- ^ myAgentID
  -> Bool                         -- ^ mouselook now
  -> Map Word32 SceneObject       -- ^ objects (for the wearer)
  -> Map Word32 Bool              -- ^ readiness map
  -> SceneObject                  -- ^ owner root
  -> Maybe (M44 Float)            -- ^ its root matrix this frame
  -> a
ownerSkinGated myAgentID mouseLook objMap readyM ow mR =
  case mR of
    Nothing -> 1
    Just _
      | mouseLook && wornBySelf -> 1
      | otherwise -> case Map.lookup (soLocalID ow) readyM of
          Just False -> 1
          Just True  -> 0
          Nothing    -> if Map.null readyM then 0 else 1
  where
    wornBySelf = case Map.lookup (soParentID ow) objMap of
      Just w -> soPCode w == llPcodeAvatar && soFullID w == myAgentID
      Nothing -> False

-- | Compose the WORLD transform of a SEATED avatar so its rigged body is
-- skinned at the seat, not at region-origin.
--
-- A seated avatar (@soParentID \/= 0@) is re-parented by the sim to the seat
-- prim, and its @ObjectUpdate@ Position\/Rotation are SEAT-RELATIVE (a tiny
-- offset, e.g. @(0,0.57,0.48)@). 'computeAvatarRootM44' reads the RAW
-- @soPos@\/@soRot@ and assumes region-absolute, so a seated avatar's body is
-- skinned at ~region-origin — ~200 m from the camera, beyond draw distance —
-- while its nametag (from 'CoarseLocationUpdate', correct world pos) shows
-- near. That is the "seated avatars render as bubbles" club bug.
--
-- This wrapper composes the seat's world transform through the parent chain
-- with 'resolveWorldTransform' (the exact @childWorldTransform@ math the engine
-- object\/cull path @scene_resolve.cpp resolveWalk@ already uses, so the body
-- path is brought into agreement with the object path) and rewrites
-- @soPos*@\/@soRot*@ to the composed WORLD values.
--
--   * @soParentID == 0@ (region-root \/ standing avatar): returns the input
--     UNCHANGED — byte-identical, so standing avatars never regress.
--   * seat unresolvable (parent not yet received, HUD chain, or over-deep\/
--     cyclic parent walk ⇒ 'resolveWorldTransform' returns 'Nothing'): returns
--     the input UNCHANGED (current behaviour). It never guesses a placement, so
--     a wrong compose can never attach a body to the wrong seat (PIN_SEQ-safe).
--
-- Generalises the 2026-06-10 self-avatar SIT FIX (the @serverPos@ resolve in
-- @app\/OpenGirl.hs@) from the self prediction\/camera path — which is why the
-- owner's own avatar always sat correctly — to the body-skin feed for ALL
-- avatars.
{-# INLINE seatCorrectAvatarRoot #-}
seatCorrectAvatarRoot :: Map Word32 SceneObject -> SceneObject -> SceneObject
seatCorrectAvatarRoot objMap av
  | soParentID av == 0 = av
  | soPCode av /= llPcodeAvatar = av  -- GATE-47 (lane-PET H1): a worn animesh owner's parent is its wearer, not a seat
  | otherwise = case resolveWorldTransform objMap av of
      Just (Pos (V3 wx wy wz), Rot (Quaternion qw (V3 qx qy qz))) ->
        av { soPosX = wx, soPosY = wy, soPosZ = wz
           , soRotX = qx, soRotY = qy, soRotZ = qz, soRotW = qw }
      Nothing -> av

-- | Resolve a sentinel UUID to the avatar's actual baked texture
-- at the corresponding baked TE index, falling back to the input
-- UUID if no avatar / no resolution available.
--
-- Bit-exact port of the @resolveBakedTex@ inline @let@ at
-- @app\/OpenGirl.hs:5876-5886@ (the @avatarTexV@ vector is computed
-- inline here from the @maybeAvatar@ argument to keep the API
-- per-call rather than per-frame; the cost is identical because the
-- @Just@ branch only fires when the input UUID @sentinelToBakedTEIndex@
-- matches and the avatar texture vector is bounded by SL's 32-TE-slot
-- maximum).
--
-- ★ BATCHHYD rung (2026-09-06) — value-identical hoist: @avatarTexV@ now lives
-- OUTSIDE the returned @\\uuid@ lambda, so a partial application
-- (@resolveBakedTexFromAvatar (Just av)@, as the readiness fold and the skinned
-- path both hold) builds the vector at most ONCE per avatar instead of once per
-- resolved id. It is still a lazy @let@: a caller whose ids are never baked
-- sentinels never forces it (the @_ -> uuid@ arm does not touch it), so the
-- non-sentinel cost is unchanged. GHC will not eta-expand across the
-- non-cheap @V.fromList@, so the sharing survives optimisation.
{-# INLINE resolveBakedTexFromAvatar #-}
resolveBakedTexFromAvatar
  :: Maybe SceneObject     -- ^ @maybeAvatar@
  -> LLUUID                -- ^ raw UUID to resolve
  -> LLUUID
resolveBakedTexFromAvatar maybeAvatar =
  let avatarTexV = case maybeAvatar of
        -- GATE-47 (lane-PET H1): an animesh owner has no bakes; never borrow its
        -- root prim's TEs for a baked sentinel.
        Just avatar | soPCode avatar == llPcodeAvatar -> V.fromList (soTextureIDs avatar)
        _           -> V.empty
  in \uuid -> case sentinelToBakedTEIndex uuid of
       Just idx | idx < V.length avatarTexV ->
         let resolved = avatarTexV V.! idx
         in if isNull resolved then uuid else resolved
       _ -> uuid

-- ---------------------------------------------------------------------------
-- Face-visibility helpers (static path)
-- ---------------------------------------------------------------------------

-- | Per-face invisibility check for the static \/ non-rigged path.
--
-- A face is invisible if:
--
--   * @teColorA < 0.01@ (alpha < 1%)
--   * Texture is 'imgTransparent', 'imgAlphaGrad', or 'imgAlphaGrad2D'
--     (well-known SL viewer-side \"don't render\" textures)
--   * Color is near-black (R,G,B all < 0.1) — \"object-level black\"
--     heuristic for invisible collision/script prims
--
-- Bit-exact port of the @faceInvisible@ inline @let@ at
-- @app\/OpenGirl.hs:5800-5816@.
{-# INLINE staticFaceInvisible #-}
staticFaceInvisible :: [LLTextureEntry] -> [LLUUID] -> Int -> Bool
staticFaceInvisible texFaces texIDs fi =
  let alphaHidden = if fi < length texFaces
        then teColorA (texFaces !! fi) < 0.01
        else False
      texHidden = if fi < length texIDs
        then let tid = texIDs !! fi
             in tid == imgTransparent
                || tid == imgAlphaGrad
                || tid == imgAlphaGrad2D
        else False
      colorBlackHidden = if fi < length texFaces
        then let t = texFaces !! fi
             in teColorR t < 0.1
                && teColorG t < 0.1
                && teColorB t < 0.1
        else False
  in alphaHidden || texHidden || colorBlackHidden

-- | Render-layer selection for the static \/ non-rigged path. Faces
-- with alpha \< 1.0 go to the forward transparent pipeline so they
-- render at their actual opacity (the deferred pipeline ignores alpha
-- entirely, which would make e.g. a 1%-alpha sky dome render solid
-- white).
--
-- Foliage soft-blend fix (2026-06-21): ALSO route to the forward
-- transparent pipeline when the face's resolved material alpha mode is
-- BLEND ('isBlendFace' True) — world foliage (flowers/clover/ivy/bushes)
-- declares glTF BLEND but ships TE alpha == 1.0, so the old teColorA-only
-- test left it in the deferred hard-cutout path. 'isBlendFace' is supplied
-- by the caller and is already gated to non-avatar WORLD objects, so avatar
-- attachments/clothing keep the original (opaque/deferred) routing.
--
-- Extends the bit-exact port of the @layerForFace@ inline @let@ at
-- @app\/OpenGirl.hs:5822-5824@.
{-# INLINE staticLayerForFace #-}
staticLayerForFace :: (Int -> Bool) -> [LLTextureEntry] -> Int -> RenderLayer
staticLayerForFace isBlendFace texFaces fi =
  if (fi < length texFaces && teColorA (texFaces !! fi) < 1.0) || isBlendFace fi
    then RenderTransparent
    else RenderOpaque

-- ---------------------------------------------------------------------------
-- Face-visibility helpers (skinned path)
-- ---------------------------------------------------------------------------

-- | Per-face invisibility check for the skinned \/ rigged-mesh path.
--
-- The skinned classifier-driven logic:
--
--   * Body detail (74j+): only hide @imgTransparent@. Alpha=0 is a
--     whole-mesh HUD optimization (body under clothing) — keep visible.
--   * Mesh head parts (70j): hide alpha\<0.25 (HUD overlay faces — ear
--     panels, tattoo layers, etc. set to low alpha by HUD), plus
--     @imgTransparent@ \/ null textures.
--   * Mesh clothing (26-69j non-sentinel): only @imgTransparent@/null.
--     Alpha=0 is HUD toggle (forceOpaque since we don't run scripts).
--   * Sentinel rigged fallthrough (26+j sentinel): only @imgTransparent@.
--   * Other (\<26j): falls back to the supplied @staticFallback@
--     predicate (the call site passes @faceInvisible@).
--
-- Bit-exact port of the @skinnedFaceInvisible@ inline @let@ at
-- @app\/OpenGirl.hs:6003-6023@.
{-# INLINE skinnedFaceInvisible #-}
skinnedFaceInvisible
  :: MeshClassification     -- ^ classifier flags (from 'classifyMesh')
  -> Int                    -- ^ @nJointsSkin@
  -> [LLTextureEntry]       -- ^ @texFaces@
  -> [LLUUID]               -- ^ @texIDs@
  -> (Int -> Bool)          -- ^ @staticFallback@ — invoked when no
                            -- classifier bucket matches (low-joint
                            -- non-rigged sentinel meshes)
  -> Int                    -- ^ face index
  -> Bool
skinnedFaceInvisible MeshClassification{..} nJointsSkin texFaces texIDs
                     staticFallback fi =
  let faceAlpha = if fi < length texFaces
        then teColorA (texFaces !! fi) else 1.0
      alphaZero = faceAlpha < 0.01
      -- Mesh head HUD overlays use alpha 0.04-0.2 for "hidden"
      meshHeadAlphaLow = mcIsMeshHeadPart && faceAlpha < 0.25
      texTransparent = if fi < length texIDs
        then texIDs !! fi == imgTransparent
        else False
      texNull = if fi < length texIDs
        then isNull (texIDs !! fi)
        else False
  in if mcIsBodyDetail
     then alphaZero || texTransparent  -- HUD alpha=0 hides body faces
     else if mcIsMeshHeadPart
     then meshHeadAlphaLow || texTransparent || texNull
     else if mcIsMeshClothing
     then alphaZero || texTransparent || texNull  -- HUD alpha=0 hides clothing faces
     else if nJointsSkin >= 26
     then alphaZero || texTransparent  -- HUD alpha=0 hides sentinel body faces
     else staticFallback fi

-- | Render layer for a single-face skinned draw (sclera). Always
-- 'RenderOpaque' — the G-buffer handles @primMat@ fallback while the
-- texture loads after a TP.
--
-- Bit-exact port of the @meshHeadLayerSingle@ inline @let@ at
-- @app\/OpenGirl.hs:6029@.
{-# INLINE meshHeadLayerSingle #-}
meshHeadLayerSingle :: RenderLayer
meshHeadLayerSingle = RenderOpaque

-- | Render layer for per-face skinned draws. Returns 'RenderTransparent'
-- for mesh head parts (eyelash\/eyebrow needs forward-pass alpha
-- cutout); 'RenderOpaque' otherwise.
--
-- Bit-exact port of the @meshHeadLayerPerFace@ inline @let@ at
-- @app\/OpenGirl.hs:6030@.
--
-- NOTE (2026-06-06): routing mesh-head faces to RenderOpaque (the gbuffer pass)
-- was tried as a missing-faces fix and made it WORSE — the head then rendered
-- NOTHING (not even the placeholder), so the skinned-opaque/gbuffer path has its
-- own issue for head meshes. Reverted to RenderTransparent. The real fix is
-- path-agnostic: force the baked head texture opaque at load (see
-- memory/project_missing_heads_diagnosis_2026-06-06.md).
{-# INLINE meshHeadLayerForFace #-}
meshHeadLayerForFace :: MeshClassification -> RenderLayer
meshHeadLayerForFace MeshClassification{..} =
  if mcIsMeshHeadPart then RenderTransparent else RenderOpaque
