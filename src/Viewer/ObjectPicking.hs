{-# LANGUAGE BangPatterns #-}
-- | Object picking: left-click ray casting, alt-click orbit, right-click context menu.
-- Extracted from OpenGirl.hs Phase 0E.
module Viewer.ObjectPicking
  ( handleLeftPick
  , handleDblClickIM
  , handleRightPick
  , handleHUDRightPick
  , handleAnnotationPick
  , ClickActions(..)
  , touchWithLastHit
  , logKeyOf
  ) where

import Viewer.LaunchManifest (maskAvatarId, maskAvatarName, objectKeyForLog, objectNameForLog)
import Data.IORef
import Data.Int (Int32)
import Data.Foldable (forM_)
import Data.List (sortOn)
import Data.Word (Word8, Word32, Word64)
import qualified Data.Text as T
import Data.Text (Text)
import System.IO (hFlush, stdout)
import Control.Exception (SomeException, try, evaluate)
import Numeric (showFFloat, showHex)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Linear (V3(..), V4(..), M44, Quaternion(..), (!*!), inv44)
import System.IO.Unsafe (unsafePerformIO)
import TransformModel (Pos(..), Rot(..))

import LLCommon.UUID (LLUUID, uuidToString, uuidToMeshHash, uuidBytes)
import Viewer.Camera (Vec3, CameraState(..), vNormalize, vSub, vCross, vAdd,
                      vScale, vDot, radians, columnMajorToM44, mat4LookAt,
                      mat4Perspective, setProjLensShift, LensShift(..), OrbitFollow(..),
                      engineToSLPos)
import Viewer.SceneTypes (SceneObject(..), VolumeParams(..))
import Renderer.Types (PBRVertex(..))
import Viewer.Volume (generatePrim, VolumeMesh(..), dequantizeParams, DequantizedParams(..))
import Viewer.PrimGeom (llPcodeAvatar, resolveWorldTransform)
import Viewer.WorldClick
  ( V3f, BoxPose(..), qRotate, ClickAct(..), clickDispatch
  , ClickRow(..), rayCandidates, invisibleOf
  , chooseClickTarget, rayTrianglesFaceST, worldRayToUnit, viewDepthFromNdc
  , payTargetIsPrim )
import Viewer.SceneFFI (sceneWithObject, peekFaceCounts, peekFaceTERaw, cToTextureEntry)
import Viewer.Frame.DrawLoop (findAvatarParent)
import Viewer.HudHit
  ( hudLayoutIO, HudCandidate(..), hudPickAt, hudFindRoot, showHudRect )
import Viewer.HudPlaces (hudPlacesNow)
import Viewer.Win32 (HWND, getClientRect)
import Renderer.FFI (rendererReadDepthAt, rendererSampleMeshHashAt, getLensShiftX, getLensShiftY)
import LLPrimitive.TextureEntry (LLTextureEntry(..))
import Viewer.GUI.PanelState (GUIState(..), ContextMenuData(..), FriendInfo(..), guiOpenContextMenu, guiCloseContextMenu, guiOpenIMSession, guiOpenIMWindow, guiLogInfo, normalizeAvatarName)
import Viewer.UdpCircuit (UdpConfig, sendRequestObjectProperties)
import qualified Viewer.AnnotationTool as Annot

showF :: Float -> String
showF x = showFFloat (Just 4) x ""

showV3 :: Vec3 -> String
showV3 (x, y, z) = "(" ++ showF x ++ "," ++ showF y ++ "," ++ showF z ++ ")"

-- | An object's key as the run log may show it: a person's (PCode 47) as av#xxxx, a thing's whole.
logKeyOf :: SceneObject -> String
logKeyOf so = objectKeyForLog (soPCode so == llPcodeAvatar) (uuidToString (soFullID so))
{-# INLINE logKeyOf #-}

-- | Pick-ray forward vector: orbit (focusPt - camPos) OR FP (yaw/pitch direction).
-- In FP mode, focusPt == actualCamEng so the orbit-style subtract degenerates to
-- (0,0,0). Use the avatar's mouse-look forward direction instead. Matches the
-- convention in Camera.hs (yaw=0,pitch=0 → +X).
{-# INLINE pickFwd #-}
pickFwd :: CameraState -> Vec3 -> Vec3 -> Vec3
pickFwd cam actualCamEng focusPt
  | camFirstPerson cam =
      let yr = radians (camYaw cam)
          pr = radians (camPitch cam)
      in (cos pr * cos yr, sin pr, cos pr * sin yr)
  | otherwise = vNormalize (focusPt `vSub` actualCamEng)

-- | The root an orbit follow tracks: walk the parent chain to its top. A worn
-- attachment ends at its avatar, a child prim at its linkset root, and a seated
-- avatar at the vehicle it sits on. Depth-capped like 'findAvatarParent'
-- (a cyclic parent chain from the wire must not hang the render thread).
{-# INLINE followRootOf #-}
followRootOf :: Map.Map Word32 SceneObject -> SceneObject -> SceneObject
followRootOf objMap = go (64 :: Int)
  where
    go 0 obj = obj
    go n obj = case soParentID obj of
      0   -> obj
      pid -> maybe obj (go (n - 1)) (Map.lookup pid objMap)

-- ================================================================
-- WORLD CLICK (lane-VIDEO 2026-12-13): left-click = the object's click action,
-- and both clicks can name an INVISIBLE prim. Pure rules: Viewer.WorldClick.
-- PIN_RENDER: everything below runs on hs-render, once per click, and forces
-- objectsRaw exactly where the old pick did. No per-frame work.
-- ================================================================

-- | What a left-click may do, supplied by the caller (OpenGirl.hs) so this module
-- needs neither the GUI's RLV guard nor the circuit.
data ClickActions = ClickActions
  { caSit   :: LLUUID -> IO ()
    -- ^ sit on this prim (RLV-guarded by the caller)
  , caTouch :: Word32 -> Int32 -> Float -> Float -> V3f -> V3f -> IO ()
    -- ^ touch: localID, TE face, s, t, region hit position, region normal
  , caPay   :: LLUUID -> IO ()
    -- ^ open our Pay window for this object (click action PAY, Duet 81)
  , caMenu  :: (Int32, Int32) -> IO ()
    -- ^ open the right-click menu at this pixel (buy / open / play / zoom)
  }

-- | A resolved world click.
data WorldHit = WorldHit
  { whObj       :: !SceneObject
  , whInvisible :: !Bool    -- ^ an invisible box won over the drawn pixel
  , whFace      :: !Int32
  , whS         :: !Float
  , whT         :: !Float
  , whPos       :: !V3f     -- ^ region coordinates
  , whNormal    :: !V3f
  }

-- | The last click's surface hit, so the right-click menu's Touch carries where
-- the cursor actually was (localID, face, s, t, position, normal).
{-# NOINLINE lastClickHitRef #-}
lastClickHitRef :: IORef (Maybe (Word32, Int32, Float, Float, V3f, V3f))
lastClickHitRef = unsafePerformIO (newIORef Nothing)

{-# INLINE touchWithLastHit #-}
-- | Touch an object with the last click's hit on it, or the old centre-of-face-0
-- values when the last click was on something else (Inspector, scripts).
touchWithLastHit :: (Word32 -> Int32 -> Float -> Float -> V3f -> V3f -> IO ()) -> Word32 -> IO ()
touchWithLastHit send lid = do
  h <- readIORef lastClickHitRef
  case h of
    Just (l, f, s, t, p, n) | l == lid -> send lid f s t p n
    _ -> send lid 0 0.5 0.5 (0, 0, 0) (0, 0, 1)

{-# INLINE boxPoseOf #-}
boxPoseOf :: Map.Map Word32 SceneObject -> SceneObject -> Maybe BoxPose
boxPoseOf objs so = case resolveWorldTransform objs so of
  Just (Pos (V3 x y z), Rot (Quaternion w (V3 qx qy qz))) ->
    Just (BoxPose (x, y, z) (qx, qy, qz, w) (soScaleX so, soScaleY so, soScaleZ so))
  Nothing -> Nothing

-- | A world prim: not an avatar and not worn (its chain does not end at an avatar).
-- Worn items keep today's behaviour (no left-click action; the menu still works).
{-# INLINE isWorldPrim #-}
isWorldPrim :: Map.Map Word32 SceneObject -> SceneObject -> Bool
isWorldPrim objs so = soPCode so /= llPcodeAvatar
                   && soPCode (followRootOf objs so) /= llPcodeAvatar

-- | The root's (click action, UpdateFlags) for a child prim; Nothing for a root.
{-# INLINE rootInfoOf #-}
rootInfoOf :: Map.Map Word32 SceneObject -> SceneObject -> Maybe (Word8, Word32)
rootInfoOf objs so =
  let root = followRootOf objs so
  in if soLocalID root == soLocalID so then Nothing
     else Just (soClickAction root, soUpdateFlags root)

{-# INLINE dispatchOf #-}
dispatchOf :: Map.Map Word32 SceneObject -> SceneObject -> ClickAct
dispatchOf objs so = clickDispatch (soClickAction so) (soUpdateFlags so) (rootInfoOf objs so)

-- | One prim's face alphas from the engine's scene store: the full row that the
-- SLIM marshal skipped. objectsRaw's non-avatar rows carry an EMPTY face list
-- ('Viewer.SceneFFI.peekSceneObjectSlim'), so the invisible test must not read
-- the row's list (the first PEAK kit did, and never found the sit box).
-- Same reader as the S5 per-face peek; Nothing = the store no longer has the lid.
{-# INLINE storeFaceAlphas #-}
storeFaceAlphas :: Word32 -> IO (Maybe [Float])
storeFaceAlphas lid = sceneWithObject lid $ \p -> do
  (fc, _) <- peekFaceCounts p 0
  let n = min (fromIntegral fc) 16 :: Int   -- the store's face cap (SceneFFI sceneMaxFaces)
  mapM (\fi -> teColorA . cToTextureEntry <$> peekFaceTERaw p 0 fi) [0 .. n - 1]

-- | Invisible, ACTIONABLE world prims the ray enters: (entry distance, prim), plus
-- (boxes the ray enters that would act, of those invisible) for the [CLICK] line.
-- Click action 9 (IGNORE) never counts; a prim that does nothing never hides the
-- visible object behind it.
--
-- PIN_RENDER, and the SOLE FORCER of these rows' face data on hs-render: runs once
-- per click, phase 1 on row scalars (SLIM-safe), then reads the scene store's face
-- alphas ONLY for the few boxes the ray enters. No forkIO, no per-frame work.
invisibleHits :: Map.Map Word32 SceneObject -> (V3f, V3f) -> IO ([(Float, SceneObject)], (Int, Int))
invisibleHits objs ray = do
  let rows = [ ClickRow { crObj = so
                        , crAlphas = map teColorA (soFaceData so)
                        , crAction = soClickAction so
                        , crFlags = soUpdateFlags so
                        , crRoot = rootInfoOf objs so
                        , crBox = boxPoseOf objs so }
             | so <- Map.elems objs
             , soPCode so /= llPcodeAvatar
             , isWorldPrim objs so ]
      cands = rayCandidates ray rows
  hits <- mapM (\(t, r) -> do
                  hyd <- if null (crAlphas r)
                           then storeFaceAlphas (soLocalID (crObj r))
                           else pure Nothing
                  pure (t, r, hyd)) cands
  let invs = invisibleOf hits
  pure (invs, (length cands, length invs))

-- | Face + surface ST + region position + normal of the ray's hit on a prim at
-- distance @dist@. Plain prims (no mesh / sculpt) are raycast on our own Volume
-- tessellation; anything else keeps face 0 / (0.5, 0.5) and the point @dist@
-- along the ray (the drawn pixel's point for a pixel hit).
surfaceHit :: Map.Map Word32 SceneObject -> SceneObject -> (V3f, V3f) -> Float
           -> IO (Int32, Float, Float, V3f, V3f)
surfaceHit objs so ray@((ox, oy, oz), (dx, dy, dz)) dist = do
  let at t = (ox + t * dx, oy + t * dy, oz + t * dz)
      fallback = (0, 0.5, 0.5, at dist, (0, 0, 1))
  case boxPoseOf objs so of
    Just bp | Nothing <- soMeshID so, not (soIsSculpt so) -> do
      let vp = soVolume so
      r <- try $ evaluate $
             let mesh = generatePrim vp
             in rayTrianglesFaceST (worldRayToUnit bp ray) (vmVertices mesh)
                  (map fromIntegral (vmIndices mesh)) (vmFaceRanges mesh)
      case (r :: Either SomeException (Maybe (Float, Int, Float, Float, V3f))) of
        Right (Just (t, f, s, tt, (nx, ny, nz))) ->
          let BoxPose _ q (sx, sy, sz) = bp
              safe v = if abs v < 1.0e-6 then 1.0e-6 else v
              (wx, wy, wz) = qRotate q (nx / safe sx, ny / safe sy, nz / safe sz)
              len = sqrt (wx * wx + wy * wy + wz * wz)
              n0 = if len < 1.0e-9 then (0, 0, 1) else (wx / len, wy / len, wz / len)
              (ax, ay, az) = n0
              -- double-sided raycast: face the normal back toward the camera
              n1 = if ax * dx + ay * dy + az * dz > 0 then (-ax, -ay, -az) else n0
          in pure (fromIntegral f, s, tt, at t, n1)
        _ -> pure fallback
    _ -> pure fallback

-- | Resolve a click at pixel (mx, my): the camera ray (the same one the sphere
-- pick builds), the drawn pixel's object and distance, then the invisible-box
-- override. Returns the hit (if any), the pixel's mesh hash, and (actionable
-- boxes the ray enters, of those invisible) for the [CLICK] line.
resolveWorldClick :: Map.Map Word32 SceneObject -> HWND -> CameraState -> Vec3
                  -> Int32 -> Int32 -> IO (Maybe WorldHit, Word32, (Int, Int))
resolveWorldClick objs hwnd cam actualCamEng mx my = do
  (_, _, cw, ch) <- getClientRect hwnd
  lensShiftX <- getLensShiftX
  lensShiftY <- getLensShiftY  -- G2: the vertical shift (Camera.setProjLensShift): ny = (1 - 2my/h) - sy
  let w = max 1 (fromIntegral cw :: Float)
      h = max 1 (fromIntegral ch :: Float)
      nx = ((2 * fromIntegral mx / w) - 1) + lensShiftX
      ny = (1 - (2 * fromIntegral my / h)) - lensShiftY
      focusPt = case camFocus cam of
        Just f  -> f
        Nothing -> camPos cam
      fwd = pickFwd cam actualCamEng focusPt
      right = vNormalize (fwd `vCross` (0, 1, 0))
      up = vNormalize (right `vCross` fwd)
      tanHalfV = tan (radians 60 / 2)
      tanHalfH = tanHalfV * (w / h)
      dirE = vNormalize (fwd `vAdd` vScale (nx * tanHalfH) right `vAdd` vScale (ny * tanHalfV) up)
      -- engine <-> SL is an axis permutation with sign flips: lengths and the
      -- ray parameter survive it, so every distance below is region metres.
      raySL = (engineToSLPos actualCamEng, engineToSLPos dirE)
      cosA = dirE `vDot` fwd
  depthRaw <- realToFrac <$> rendererReadDepthAt (fromIntegral mx) (fromIntegral my) :: IO Float
  clickHash <- rendererSampleMeshHashAt (fromIntegral mx) (fromIntegral my)
  let pixT = case viewDepthFromNdc 0.1 1000 depthRaw of   -- the alt-click unproject's near/far
        Just d | cosA > 1.0e-3 -> Just (d / cosA)
        _ -> Nothing
      pixObj
        | clickHash == 0 = Nothing
        | otherwise = case [ s | s <- Map.elems objs, uuidToMeshHash (soFullID s) == clickHash ] of
            (s : _) -> Just s
            []      -> Nothing
  (invs, boxN) <- invisibleHits objs raySL
  case chooseClickTarget pixT pixObj invs of
    Nothing -> pure (Nothing, clickHash, boxN)
    Just (inv, so) -> do
      let dist
            | inv = case [ t | (t, s) <- invs, soLocalID s == soLocalID so ] of
                (t : _) -> t
                []      -> 0
            | otherwise = maybe 0 id pixT
      (f, s, t, p, n) <- surfaceHit objs so raySL dist
      pure (Just WorldHit { whObj = so, whInvisible = inv, whFace = f, whS = s, whT = t
                          , whPos = p, whNormal = n }, clickHash, boxN)

-- | Left-click on the world: do the object's click action (lane-VIDEO 2026-12-13).
-- One [CLICK] line per click, so a live test can be read off the log.
worldClickAction :: ClickActions -> Map.Map Word32 SceneObject -> HWND -> CameraState -> Vec3
                 -> Int32 -> Int32 -> IO ()
worldClickAction acts objs hwnd cam actualCamEng mx my = do
  (mHit, clickHash, (boxRay, boxInv)) <- resolveWorldClick objs hwnd cam actualCamEng mx my
  -- boxes=R/I: R actionable prim boxes the ray enters, I of them invisible (face
  -- alphas read from the scene store). The first PEAK kit could only ever log I=0.
  let boxesS = " boxes=" ++ show boxRay ++ "/" ++ show boxInv
  case mHit of
    Nothing -> do
      writeIORef lastClickHitRef Nothing
      putStrLn $ "[CLICK] nothing under the cursor (hash=0x" ++ showHex clickHash "" ++ ")" ++ boxesS
    Just wh -> do
      let so = whObj wh
          root = followRootOf objs so
          act = if isWorldPrim objs so then dispatchOf objs so else ActNone
      writeIORef lastClickHitRef
        (Just (soLocalID so, whFace wh, whS wh, whT wh, whPos wh, whNormal wh))
      putStrLn $ "[CLICK] lid=" ++ show (soLocalID so)
              ++ " root=" ++ show (soLocalID root)
              ++ " path=" ++ (if whInvisible wh then "invisible-box" else "pixel")
              ++ " clickAction=" ++ show (soClickAction so) ++ "/" ++ show (soClickAction root)
              ++ " flags=0x" ++ showHex (soUpdateFlags so) "" ++ "/0x" ++ showHex (soUpdateFlags root) ""
              ++ " act=" ++ show act
              ++ " face=" ++ show (whFace wh)
              ++ " st=(" ++ showF (whS wh) ++ "," ++ showF (whT wh) ++ ")"
              ++ " pos=" ++ showV3 (whPos wh)
              ++ boxesS
      case act of
        ActSit   -> caSit acts (soFullID so)
        ActTouch -> caTouch acts (soLocalID so) (whFace wh) (whS wh) (whT wh) (whPos wh) (whNormal wh)
        -- Duet 81: PAY pays the prim whose own action it is, else the root it inherits it from.
        ActPay   -> caPay acts (soFullID (if payTargetIsPrim (soClickAction so) then so else root))
        ActMenu  -> caMenu acts (mx, my)
        ActNone  -> pure ()
  hFlush stdout

-- | Handle left-click object picking and alt-click orbit focus.
-- Reads from pickRef, clears it, then either:
--   (a) Alt-click: read depth buffer and set camera orbit focus, or
--   (b) Normal click: ray-cast against visible objects and print info.
{-# INLINE handleLeftPick #-}
handleLeftPick :: ClickActions              -- ^ what a plain click may do (WORLD CLICK)
               -> IORef (Maybe (Int32, Int32))  -- ^ pickRef
               -> IORef CameraState         -- ^ cameraRef (for orbit focus)
               -> IORef (Maybe OrbitFollow) -- ^ orbitFollowRef (alt-click target)
               -> Map.Map Word32 SceneObject -- ^ objectsRaw (whole scene, by localID)
               -> HWND                      -- ^ window handle
               -> CameraState               -- ^ cam (for focusPt fallback)
               -> Vec3                      -- ^ actualCamEng (engine camera pos)
               -> Vec3                      -- ^ focus (camera target, with pan)
               -> [(SceneObject, Vec3, Float)]  -- ^ visible
               -> IO ()
handleLeftPick clickActs pickRef cameraRef orbitFollowRef objectsRaw hwnd cam actualCamEng focus visible = do
  mPick <- readIORef pickRef
  case mPick of
    Just (rawMx, my) -> do
      writeIORef pickRef Nothing
      let isAltClick = rawMx < 0
          mx = if isAltClick then -(rawMx + 1) else rawMx
      (_, _, cw, ch) <- getClientRect hwnd
      lensShiftX <- getLensShiftX  -- docked-panel-aware centering: match render proj lens-shift
      lensShiftY <- getLensShiftY  -- G2: vertical shift; Camera.setProjLensShift: ny = (1 - 2my/h) - sy
      let w = max 1 (fromIntegral cw :: Float)
          h = max 1 (fromIntegral ch :: Float)
          nx = ((2 * fromIntegral mx / w) - 1) + lensShiftX  -- +lensShift: ray matches shifted render
          ny = (1 - (2 * fromIntegral my / h)) - lensShiftY
          -- Use baseFocus (no pan) for ray direction, matching original behavior
          focusPt = case camFocus cam of
            Just f  -> f
            Nothing -> camPos cam
          fwd = pickFwd cam actualCamEng focusPt
          worldUp = (0 :: Float, 1, 0)
          right = vNormalize (fwd `vCross` worldUp)
          up = vNormalize (right `vCross` fwd)
          fovY = radians 60
          aspect = w / h
          tanHalfV = tan (fovY / 2)
          tanHalfH = tanHalfV * aspect
          rayDir = vNormalize (fwd `vAdd`
                     vScale (nx * tanHalfH) right `vAdd`
                     vScale (ny * tanHalfV) up)
          rayOrig = actualCamEng
          hits = [ (t, so, wc)
                 | (so, wc, wr) <- visible
                 , let oc = rayOrig `vSub` wc
                       a = rayDir `vDot` rayDir
                       b = 2 * (oc `vDot` rayDir)
                       c = (oc `vDot` oc) - (wr + 0.5) * (wr + 0.5)
                       disc = b*b - 4*a*c
                 , disc >= 0
                 , let t = (-b - sqrt disc) / (2*a)
                 , t > 0
                 ]
          sorted = sortOn (\(t,_,_) -> t) hits
      if isAltClick
        then do
          -- Read depth at click point (D32_SFLOAT, reversed-Z: 1=near, 0=far)
          depthRaw <- realToFrac <$> rendererReadDepthAt (fromIntegral mx) (fromIntegral my) :: IO Float
          if depthRaw <= 0.0001
            then putStrLn "[ORBIT] No geometry at click point (sky/far plane)"
            else do
              -- Unproject: screen pixel + depth → world position.
              -- In FP mode actualCamEng == focus, so build a non-degenerate
              -- look-at target along the FP forward direction.
              let lookAtTarget
                    | camFirstPerson cam =
                        let (ax, ay, az) = actualCamEng
                            (fwX, fwY, fwZ) = fwd
                        in (ax + fwX, ay + fwY, az + fwZ)
                    | otherwise = focus
                  viewMat = columnMajorToM44 (mat4LookAt actualCamEng lookAtTarget (0, 1, 0))
                  projMat = columnMajorToM44 (setProjLensShift (LensShift lensShiftX lensShiftY) (mat4Perspective (radians 60) aspect 0.1 1000))
                  vpMat = projMat !*! viewMat
                  invVP = inv44 vpMat
                  -- Screen → NDC (Vulkan: top-left = (-1,-1))
                  ndcX = (2.0 * fromIntegral mx / w) - 1.0
                  ndcY = (2.0 * fromIntegral my / h) - 1.0
                  ndcZ = depthRaw
                  -- Unproject via inverse view-projection
                  V4 (V4 a b c d) (V4 e f g hh) (V4 i j k l) (V4 m0 n0 o0 p0) = invVP
                  wx = a*ndcX + b*ndcY + c*ndcZ + d
                  wy = e*ndcX + f*ndcY + g*ndcZ + hh
                  wz = i*ndcX + j*ndcY + k*ndcZ + l
                  ww = m0*ndcX + n0*ndcY + o0*ndcZ + p0
                  worldX = wx / ww
                  worldY = wy / ww
                  worldZ = wz / ww
                  clickEng = (worldX, worldY, worldZ)
              modifyIORef' cameraRef $ \cc -> cc { camFocus = Just clickEng, camPanX = 0, camPanY = 0, camPanZ = 0 }
              putStrLn $ "[ORBIT] Focus set to (" ++ showF worldX ++ ", " ++ showF worldY ++ ", " ++ showF worldZ ++ ") depth=" ++ showF depthRaw
              -- ORBIT FOLLOW (owner bug 2026-09-28 20:34): the focus used to stay at
              -- this static point while the avatar or object walked away. Pin it to
              -- what was clicked instead: the G-buffer mesh hash at the pixel names
              -- the object exactly (the right-click menu resolves the same way), and
              -- the render loop moves the focus with that object's root each frame.
              clickHash <- rendererSampleMeshHashAt (fromIntegral mx) (fromIntegral my)
              let hitObj
                    | clickHash == 0 = Nothing
                    | otherwise = case [ s | s <- Map.elems objectsRaw
                                           , uuidToMeshHash (soFullID s) == clickHash ] of
                        (s:_) -> Just s
                        []    -> Nothing
              case hitObj of
                Nothing -> do
                  writeIORef orbitFollowRef Nothing
                  putStrLn $ "[ORBIT-FOLLOW] no scene object under the click (hash="
                          ++ showHex clickHash "" ++ "): static focus"
                Just hitSo -> do
                  let root = followRootOf objectsRaw hitSo
                      isAv = soPCode root == llPcodeAvatar
                  writeIORef orbitFollowRef $ Just OrbitFollow
                    { ofRootLid    = soLocalID root
                    , ofRootId     = soFullID root
                    , ofLocalFrame = not isAv
                    , ofClickSL    = engineToSLPos clickEng
                    , ofOffset     = Nothing
                    , ofFocus      = clickEng
                    , ofSeedRootSL = Nothing
                    }
                  putStrLn $ "[ORBIT-FOLLOW] target hit=" ++ show (soLocalID hitSo)
                          ++ " root=" ++ show (soLocalID root) ++ " " ++ logKeyOf root
                          ++ (if isAv then " avatar" else " object")
          hFlush stdout
        else do
         -- WORLD CLICK: the object's click action (sit / touch / menu). Before this
         -- (lane-VIDEO 2026-12-13) a plain left-click on the world sent nothing.
         worldClickAction clickActs objectsRaw hwnd cam actualCamEng mx my
         case sorted of
          [] -> putStrLn "[PICK] No object hit"
          ((_, so, (wcx,wcy,wcz)):_) -> do
            let texIDs = soTextureIDs so
                (sx,sy,sz) = (soScaleX so, soScaleY so, soScaleZ so)
                (px,py,pz) = (soPosX so, soPosY so, soPosZ so)
            putStrLn $ "\n[PICK] === Selected Object ==="
            putStrLn $ "  LocalID:  " ++ show (soLocalID so)
            putStrLn $ "  FullID:   " ++ logKeyOf so
            putStrLn $ "  PCode:    " ++ show (soPCode so)
            putStrLn $ "  ParentID: " ++ show (soParentID so)
            putStrLn $ "  SL pos:   (" ++ showF px ++ ", " ++ showF py ++ ", " ++ showF pz ++ ")"
            putStrLn $ "  Scale:    (" ++ showF sx ++ ", " ++ showF sy ++ ", " ++ showF sz ++ ")"
            putStrLn $ "  World:    (" ++ showF wcx ++ ", " ++ showF wcy ++ ", " ++ showF wcz ++ ") [engine]"
            putStrLn $ "  MeshID:   " ++ maybe "none" uuidToString (soMeshID so)
            let teFaces = soFaceData so
            putStrLn $ "  Faces:    " ++ show (length texIDs) ++ " textures, " ++ show (length teFaces) ++ " TE"
            forM_ (zip [0::Int ..] teFaces) $ \(fi, te) ->
              putStrLn $ "    face " ++ show fi
                ++ " tex=" ++ take 8 (uuidToString (teID te))
                ++ " scale=(" ++ showF (teScaleS te) ++ "," ++ showF (teScaleT te) ++ ")"
                ++ " off=(" ++ showF (teOffsetS te) ++ "," ++ showF (teOffsetT te) ++ ")"
                ++ " rot=" ++ showF (teRotation te)
            let vp = soVolume so
                dp = dequantizeParams vp
            putStrLn $ "  Volume:   pathCurve=" ++ show (vpPathCurve vp)
                     ++ " profileCurve=" ++ show (vpProfileCurve vp)
            putStrLn $ "    path: begin=" ++ showF (dpPathBegin dp) ++ " end=" ++ showF (dpPathEnd dp)
                     ++ " twist=" ++ showF (dpPathTwist dp) ++ " twistBegin=" ++ showF (dpPathTwistBegin dp)
            putStrLn $ "    path: scaleX=" ++ showF (dpPathScaleX dp) ++ " scaleY=" ++ showF (dpPathScaleY dp)
                     ++ " shearX=" ++ showF (dpPathShearX dp) ++ " shearY=" ++ showF (dpPathShearY dp)
            putStrLn $ "    path: revs=" ++ showF (dpPathRevolutions dp)
                     ++ " taperX=" ++ showF (dpPathTaperX dp) ++ " taperY=" ++ showF (dpPathTaperY dp)
                     ++ " radiusOff=" ++ showF (dpPathRadiusOffset dp) ++ " skew=" ++ showF (dpPathSkew dp)
            putStrLn $ "    profile: begin=" ++ showF (dpProfileBegin dp) ++ " end=" ++ showF (dpProfileEnd dp)
                     ++ " hollow=" ++ showF (dpProfileHollow dp)
            -- Dump tessellation output for this object
            result2 <- try $ evaluate $ generatePrim vp
            case (result2 :: Either SomeException VolumeMesh) of
              Left ex2 -> putStrLn $ "  TESS ERROR: " ++ show ex2
              Right mesh -> do
                let vs = vmVertices mesh
                    is = vmIndices mesh
                    fr = vmFaceRanges mesh
                putStrLn $ "  TESS: " ++ show (length vs) ++ " verts, "
                         ++ show (length is) ++ " indices, "
                         ++ show (length fr) ++ " faces"
                putStrLn $ "  Face ranges: " ++ show fr
                -- Dump first 12 vertex positions
                forM_ (take 12 (zip [0::Int ..] vs)) $ \(i, v) ->
                  let (px2,py2,pz2) = pvPos v
                      (nx2,ny2,nz2) = pvNormal v
                  in putStrLn $ "    v" ++ show i ++ " pos=("
                       ++ showF px2 ++ "," ++ showF py2 ++ "," ++ showF pz2
                       ++ ") n=(" ++ showF nx2 ++ "," ++ showF ny2 ++ "," ++ showF nz2 ++ ")"
                -- Dump first 36 indices
                putStrLn $ "  idx: " ++ show (take 36 is)
            hFlush stdout
    Nothing -> pure ()

-- | Ctrl+double-click: open an IM with the avatar under the pixel. The target is
-- named by the G-buffer mesh hash at the click (the same exact-pixel source the
-- orbit-follow and right-click menu use), then walked to its root so a worn
-- attachment resolves to its wearer. No bounding-sphere guess.
{-# INLINE handleDblClickIM #-}
handleDblClickIM :: IORef (Maybe (Int32, Int32))   -- ^ dblClickPickRef
                 -> GUIState
                 -> Map.Map Word32 SceneObject     -- ^ objectsRaw
                 -> IO ()
handleDblClickIM dblRef guiState objectsRaw = do
  m <- readIORef dblRef
  writeIORef dblRef Nothing
  case m of
    Nothing -> pure ()
    Just (mx, my) -> do
      clickHash <- rendererSampleMeshHashAt (fromIntegral mx) (fromIntegral my)
      let hitObj
            | clickHash == 0 = Nothing
            | otherwise = case [ s | s <- Map.elems objectsRaw
                                   , uuidToMeshHash (soFullID s) == clickHash ] of
                (s:_) -> Just s
                []    -> Nothing
      case fmap (followRootOf objectsRaw) hitObj of
        Just root | soPCode root == llPcodeAvatar -> do
          let uid = uuidToString (soFullID root)
              avKey = uuidBytes (soFullID root)
          -- Name from the same local source the name tag uses (gsNameCache, keyed by the
          -- avatar's agent id); friends list second; the property cache is objects-only.
          nameCache <- readIORef (gsNameCache guiState)
          friends <- readIORef (gsFriends guiState)
          objNames <- readIORef (gsObjectNames guiState)
          let avName = case Map.lookup uid nameCache of
                Just n | not (null (normalizeAvatarName n)) -> T.pack (normalizeAvatarName n)
                _ -> case Map.lookup uid friends of
                  Just fi | not (T.null (fiName fi)) -> fiName fi
                  _ -> Map.findWithDefault (T.pack "(unknown)") uid objNames
              hitDesc = case hitObj of
                Just h | soPCode h /= llPcodeAvatar -> "attachment local=" ++ show (soLocalID h)
                _ -> "avatar body"
          putStrLn $ "[DBLCLICK] ctrl hit=" ++ hitDesc ++ " -> wearer agent=" ++ maskAvatarId uid
                  ++ " tagName=" ++ maybe "none" (maskAvatarName . normalizeAvatarName) (Map.lookup uid nameCache)
          guiOpenIMSession guiState avKey avName
          guiOpenIMWindow guiState avKey
          guiLogInfo guiState $ "[IM] Ctrl+double-clicked avatar: " ++ T.unpack avName
          putStrLn $ "[DBLCLICK] IM opened for " ++ maskAvatarId uid ++ " (" ++ maskAvatarName (T.unpack avName) ++ ")"
        other -> putStrLn $ "[DBLCLICK] ctrl: no avatar under click (hash=" ++ showHex clickHash ""
                         ++ ", root=" ++ maybe "none" (show . soLocalID) other ++ ")"
      hFlush stdout


#ifndef BG_DEV_TOOLS
-- [DEVTOOLS] user flavor: annotation mode can never turn on (AnnotationTool
-- stubs), so its pick is a no-op and the capture path is not compiled.
{-# INLINE handleAnnotationPick #-}
handleAnnotationPick :: Annot.AnnotationState
                     -> Word64 -> Word64 -> Text
                     -> IORef (Maybe (Int32, Int32))
                     -> HWND -> CameraState -> Vec3
                     -> [(SceneObject, Vec3, Float)]
                     -> IO ()
handleAnnotationPick _ _ _ _ _ _ _ _ _ = pure ()
#else
-- | Annotation-mode pick: same raycast as handleLeftPick, but instead of
-- printing prim info, build an AnnotationDraft and capture it. Pick is
-- consumed (pickRef cleared) — caller skips handleLeftPick when this fires.
-- See Viewer.AnnotationTool. Replay-tool-class infrastructure (yeuph
-- 2026-05-11 dispatch).
handleAnnotationPick :: Annot.AnnotationState
                     -> Word64                   -- ^ current frame count
                     -> Word64                   -- ^ region handle
                     -> Text                     -- ^ region name
                     -> IORef (Maybe (Int32, Int32))
                     -> HWND
                     -> CameraState
                     -> Vec3
                     -> [(SceneObject, Vec3, Float)]
                     -> IO ()
handleAnnotationPick as frameNum regHandle regName pickRef hwnd cam actualCamEng visible = do
  mPick <- readIORef pickRef
  case mPick of
    Nothing -> pure ()
    Just (rawMx, _my) | rawMx < 0 -> pure ()  -- alt-click: leave for orbit-focus path
    Just (mx, my) -> do
      writeIORef pickRef Nothing
      let focusPt = case camFocus cam of
            Just f  -> f
            Nothing -> camPos cam
      -- v2: prefer hover-resolved mesh (post-skinning accurate via
      -- rendererReadWorldPosition; refreshed every frame in annotation mode)
      -- over the bind-pose sphere raycast. Fall back to sphere raycast
      -- defensively if hover is unset (cursor over sky / off-screen).
      mHov <- Annot.getAnnotationHover as
      let mFromHover = case mHov of
            Nothing -> Nothing
            Just h  -> findVisibleByUuid (Annot.ahMeshUUID h) visible
      case mFromHover of
        Just so ->
          captureAnnotationFromSo as frameNum regHandle regName so actualCamEng focusPt
        Nothing ->
          sphereRaycastFallback as frameNum regHandle regName
                                  hwnd cam actualCamEng focusPt visible mx my

-- | Helper: find a visible SceneObject by its full UUID string.
findVisibleByUuid :: String
                  -> [(SceneObject, Vec3, Float)]
                  -> Maybe SceneObject
findVisibleByUuid target xs =
  case [ so | (so, _, _) <- xs, uuidToString (soFullID so) == target ] of
    (so:_) -> Just so
    _      -> Nothing

-- | Build an AnnotationDraft from a SceneObject and capture it.
captureAnnotationFromSo :: Annot.AnnotationState
                        -> Word64 -> Word64 -> Text
                        -> SceneObject
                        -> Vec3              -- camera pos
                        -> Vec3              -- focus
                        -> IO ()
captureAnnotationFromSo as frameNum regHandle regName so camP focusPt = do
  let objType
        | soPCode so == llPcodeAvatar = "Avatar"
        | Just _ <- soMeshID so      = "Mesh"
        | soIsSculpt so              = "Sculpt"
        | otherwise                  = "Prim"
      avatarUuid = case objType of
        "Avatar" -> Just (uuidToString (soFullID so))
        _        -> Nothing
      draft = Annot.AnnotationDraft
        { Annot.adFrame         = frameNum
        , Annot.adMeshUUID      = uuidToString (soFullID so)
        , Annot.adAvatarUUID    = avatarUuid
        , Annot.adObjType       = objType
        , Annot.adRegionHandle  = regHandle
        , Annot.adRegionName    = regName
        , Annot.adCamPos        = camP
        , Annot.adCamFocus      = focusPt
        , Annot.adObjectPos     = (soPosX so, soPosY so, soPosZ so)
        , Annot.adObjectLocalID = soLocalID so
        , Annot.adObjectPCode   = fromIntegral (soPCode so)
        }
  Annot.captureAnnotationPick as draft

-- | Defensive fallback when hover is unset (cursor over sky / off-screen):
-- use the original bind-pose sphere-raycast.
sphereRaycastFallback :: Annot.AnnotationState
                      -> Word64 -> Word64 -> Text
                      -> HWND
                      -> CameraState       -- cam (for FP-mode forward)
                      -> Vec3              -- camera pos
                      -> Vec3              -- focus
                      -> [(SceneObject, Vec3, Float)]
                      -> Int32 -> Int32    -- mx, my
                      -> IO ()
sphereRaycastFallback as frameNum regHandle regName hwnd cam actualCamEng focusPt visible mx my = do
  (_, _, cw, ch) <- getClientRect hwnd
  -- G2 (lane-GUI 12-13): this ray never took the lens shift (an X miss with a side dock since 06-20); with the
  -- vertical shift nonzero even when nothing is docked it would miss by ~35 px, so it takes both, like the others.
  fbSX <- getLensShiftX
  fbSY <- getLensShiftY
  let w = max 1 (fromIntegral cw :: Float)
      h = max 1 (fromIntegral ch :: Float)
      nx = ((2 * fromIntegral mx / w) - 1) + fbSX
      ny = (1 - (2 * fromIntegral my / h)) - fbSY
      fwd = pickFwd cam actualCamEng focusPt
      worldUp = (0 :: Float, 1, 0)
      right = vNormalize (fwd `vCross` worldUp)
      up = vNormalize (right `vCross` fwd)
      fovY = radians 60
      aspect = w / h
      tanHalfV = tan (fovY / 2)
      tanHalfH = tanHalfV * aspect
      rayDir = vNormalize (fwd `vAdd`
                 vScale (nx * tanHalfH) right `vAdd`
                 vScale (ny * tanHalfV) up)
      rayOrig = actualCamEng
      hits = [ (t, so)
             | (so, wc, wr) <- visible
             , let oc = rayOrig `vSub` wc
                   a = rayDir `vDot` rayDir
                   b = 2 * (oc `vDot` rayDir)
                   c = (oc `vDot` oc) - (wr + 0.5) * (wr + 0.5)
                   disc = b*b - 4*a*c
             , disc >= 0
             , let t = (-b - sqrt disc) / (2*a)
             , t > 0
             ]
      sorted = sortOn fst hits
  case sorted of
    [] -> do
      putStrLn "[Annotate] No object hit (ray missed)"
      hFlush stdout
    ((_, so):_) ->
      captureAnnotationFromSo as frameNum regHandle regName so actualCamEng focusPt
#endif

-- | Right-click over a HUD attachment: open the HUD context menu (Detach /
-- Inspect) instead of letting the click fall through to the 3D world object
-- BEHIND the HUD (the pre-2026-07-11 behavior — HUD prims are screen-space and
-- never in @visible@, so 'handleRightPick' raycast whatever the HUD occluded).
-- Runs BEFORE 'handleRightPick' and consumes 'rightPickRef' ONLY on a HUD hit;
-- a miss leaves the ref set so the world pick proceeds unchanged.
--
-- The hit test IS 'Viewer.HudHit.hudPickAt' — the same function the left-click
-- touch path and the renderer's own placement math use, so a right-click targets
-- exactly what is drawn. (Until 2026-09-13 this was a hand-maintained mirror of
-- 'Viewer.HUDInteraction.handleHUDPick', and it had drifted.) The menu targets
-- the linkset ROOT (name, fullID) — Detach and
-- ObjectProperties both want the root, and the item→object bridge is keyed by
-- the root's fullID.
handleHUDRightPick :: IORef (Maybe (Int32, Int32))  -- ^ rightPickRef
                   -> GUIState
                   -> UdpConfig
                   -> HWND
                   -> IORef (Map.Map Word8 (Float, Float))  -- ^ hudPosOffsetsRef
                   -> Map.Map Word32 SceneObject             -- ^ objectsRaw
                   -> [(SceneObject, M44 Float, Vec3, Float)]  -- ^ hudResolved
                   -> IO ()
handleHUDRightPick rightPickRef guiState udpCfg hwnd hudPosOffsetsRef objectsRaw hudResolved = do
  mRight <- readIORef rightPickRef
  case mRight of
    Just (rmx, rmy) | rmx >= 0 && not (null hudResolved) -> do
      (_, _, cw', ch') <- getClientRect hwnd
      -- SAME candidate function as the left-click touch path
      -- (Viewer.HudHit.hudPickAt): projected rectangle, smallest first. Keeping
      -- the two in sync by hand is exactly what drifted — the right-click copy
      -- still carried a hardcoded 1.5x GUI scale for the bar-snap boundaries.
      hl <- hudLayoutIO (fromIntegral cw') (fromIntegral ch')
      hudOffsets <- hudPlacesNow hl objectsRaw hudResolved hudPosOffsetsRef
      let clickPx = (fromIntegral rmx, fromIntegral rmy) :: (Float, Float)
          (cands, nearest) = hudPickAt hl hudOffsets objectsRaw hudResolved clickPx
      case cands of
        (cand:_) -> do
          writeIORef rightPickRef Nothing  -- consume: the world pick must not fire
          let hitSO = hcObject cand
              root = hudFindRoot objectsRaw hitSO
              uid = uuidToString (soFullID root)
          objNames <- readIORef (gsObjectNames guiState)
          let name = case Map.lookup uid objNames of
                Just n  -> n
                Nothing -> T.pack "(unknown)"
          putStrLn $ "[Pick] HUD touch lid=" ++ show (soLocalID hitSO)
                  ++ " rect=" ++ showHudRect (hcRect cand) ++ "px"
                  ++ " click=(" ++ show rmx ++ "," ++ show rmy ++ ")px"
                  ++ " candidates=" ++ show (length cands)
                  ++ " root=" ++ show (soLocalID root) ++ " (menu)"
          hFlush stdout
          guiOpenContextMenu guiState $ ContextMenuData
            { cmLocalID = soLocalID root
            , cmFullID  = soFullID root
            , cmName    = name
            , cmObjType = T.pack "HUD"
            , cmMouseX  = fromIntegral rmx
            , cmMouseY  = fromIntegral rmy
            , cmHoverHash = 0  -- HUDs aren't in the G-buffer meshHash; no gold outline
            , cmHoverSet = []  -- ... and so there is nothing to widen it to
            , cmHudState = soState root  -- attach point = stable lock/offset key
            , cmInWorld = False          -- a HUD is worn, not in the world
            , cmOwnedBySelf = False      -- set by the properties reply asked for below
            , cmCanCopy = False          -- [STEP-A] same reply
            , cmAttachList = False
            , cmSelfAttach = Nothing     -- [STEP-A] a HUD keeps its own "Detach HUD" row (4320)
            }
          sendRequestObjectProperties udpCfg (soFullID root)
        [] -> do
          -- not over a HUD: leave rightPickRef for handleRightPick
          case nearest of
            Just (nlid, ndist) -> do
              putStrLn $ "[Pick] HUD miss click=(" ++ show rmx ++ "," ++ show rmy ++ ")px"
                      ++ " nearest=" ++ show nlid
                      ++ " dist=" ++ showFFloat (Just 1) ndist "" ++ "px"
              hFlush stdout
            Nothing -> pure ()
    _ -> pure ()

-- | Handle right-click object picking: open the context menu on whatever is
-- under the cursor PIXEL, and light the whole avatar rather than one mesh.
--
-- 2026-09-13 (yeuph, ALL TEST gate): "the right-click IM thing ... opens an IM to
-- an avatar but so far never the one I selected." The target used to be the
-- nearest ray-vs-bounding-sphere hit over @visible@, and in a crowd that is a
-- lottery — bounding spheres overlap, every worn attachment carries its own
-- padded sphere, and a neighbour standing behind the person you aimed at wins
-- whenever their centre happens to sit closer to the ray. The G-buffer already
-- knows the answer exactly: the mesh hash at the clicked pixel IS what the user
-- saw. So we resolve THAT, and keep the sphere cast only for pixels that carry no
-- mesh at all (sky, terrain) or a hash no visible object claims.
--
-- The same resolution feeds the gold outline: once the pixel names an object we
-- walk to its root, and if the root is an avatar we hand the composite pass every
-- mesh hash the avatar and its attachments own, so the glow traces one silhouette
-- around the whole avi instead of ringing the single mesh under the cursor.
{-# INLINE handleRightPick #-}
handleRightPick :: IORef (Maybe (Int32, Int32))  -- ^ rightPickRef
                -> GUIState                  -- ^ GUI state for context menu
                -> UdpConfig                 -- ^ UDP config for object property request
                -> HWND                      -- ^ window handle
                -> CameraState               -- ^ cam (for focusPt fallback)
                -> Vec3                      -- ^ actualCamEng
                -> Map.Map Word32 SceneObject -- ^ objectsRaw (whole scene, by localID)
                -> Bool                      -- ^ annotation tool active (keep single-mesh)
                -> [(SceneObject, Vec3, Float)]  -- ^ visible
                -> IO ()
handleRightPick rightPickRef guiState udpCfg hwnd cam actualCamEng objectsRaw annotActive visible = do
  maybeRightPick <- readIORef rightPickRef
  writeIORef rightPickRef Nothing
  case maybeRightPick of
    Just (rmx, rmy) -> do
      (_, _, cw, ch) <- getClientRect hwnd
      rs <- getLensShiftX  -- docked-panel-aware centering: match render proj lens-shift
      rsy <- getLensShiftY  -- G2: vertical shift; Camera.setProjLensShift: ny = (1 - 2my/h) - sy
      let rw = max 1 (fromIntegral cw :: Float)
          rh = max 1 (fromIntegral ch :: Float)
          rnx = ((2 * fromIntegral rmx / rw) - 1) + rs  -- +lensShift: ray matches shifted render
          rny = (1 - (2 * fromIntegral rmy / rh)) - rsy
          -- Use baseFocus (no pan) for ray direction, matching original behavior
          focusPt = case camFocus cam of
            Just f  -> f
            Nothing -> camPos cam
          rfwd = pickFwd cam actualCamEng focusPt
          worldUp = (0 :: Float, 1, 0)
          rright = vNormalize (rfwd `vCross` worldUp)
          rup = vNormalize (rright `vCross` rfwd)
          fovY = radians 60
          aspect = rw / rh
          tanHalfV = tan (fovY / 2)
          tanHalfH = tanHalfV * aspect
          rrayDir = vNormalize (rfwd `vAdd`
                     vScale (rnx * tanHalfH) rright `vAdd`
                     vScale (rny * tanHalfV) rup)
          rrayOrig = actualCamEng
          rhits = [ (t, so)
                  | (so, wc, wr) <- visible
                  , let oc = rrayOrig `vSub` wc
                        a = rrayDir `vDot` rrayDir
                        b = 2 * (oc `vDot` rrayDir)
                        c = (oc `vDot` oc) - (wr + 0.5) * (wr + 0.5)
                        disc = b*b - 4*a*c
                  , disc >= 0
                  , let t = (-b - sqrt disc) / (2*a)
                  , t > 0
                  ]
      -- 2026-09-13 (yeuph, ALL TEST gate): right-clicking another resident opened
      -- an IM to HIMSELF, and the IM Camera button orbited his own avatar. The
      -- sphere cast is a lottery in third person — the self avatar (plus every
      -- worn attachment, radius +0.5) sits right in front of the camera, so its
      -- sphere swallows almost any click aimed past it. Hits whose parent chain
      -- roots at OUR agent are moved behind every other hit: someone standing
      -- "inside" our sphere wins, and we are still pickable when nothing else is
      -- under the cursor. This ordering now only decides the FALLBACK; the pixel
      -- path below does not need it, because a pixel belongs to exactly one mesh.
      ourId <- readIORef (gsOurAgentId guiState)
      -- Same ownership rule the target resolution below uses, so a worn item of
      -- OURS is deprioritised exactly as our body is — the old version asked only
      -- whether the top of the chain was us, which missed anything nested.
      -- GATE-47 (lane-PET H1): findAvatarParent now answers the skeleton OWNER,
      -- which for a pet part is the pet's root. Picking wants the AVATAR: a worn
      -- pet resolves to its wearer (as any attachment does); an unattached pet
      -- picks as an object.
      let avatarOwnerOf s
            | soPCode s == llPcodeAvatar = Just s
            | otherwise = case findAvatarParent objectsRaw s of
                Just o | soPCode o /= llPcodeAvatar ->
                  case Map.lookup (soParentID o) objectsRaw of
                    Just w | soPCode w == llPcodeAvatar -> Just w
                    _ -> Nothing
                r -> r
          isSelfHit (_, s) = not (null ourId)
                          && case avatarOwnerOf s of
                               Just av -> uuidToString (soFullID av) == ourId
                               Nothing -> False
          rsortedAll = sortOn fst rhits
          rsorted = filter (not . isSelfHit) rsortedAll ++ filter isSelfHit rsortedAll
      -- Gold outline + pick target (2026-06-10 yeuph; pixel-resolution 2026-09-13):
      -- sample the G-buffer meshHash at the click point. It is ground truth for
      -- what the user visually targeted, so it both drives the outline and NAMES
      -- the object — the hash is uuidToMeshHash of the object's own fullID, the
      -- exact value the draw loop feeds the engine per object.
      clickHash <- rendererSampleMeshHashAt (fromIntegral rmx) (fromIntegral rmy)
      -- Built over the WHOLE scene, not the visibility slice. A drawn pixel proves
      -- the object exists; it does not prove Haskell's cull kept it this frame, and
      -- resolving against `visible` alone dropped exactly the worn meshes this is
      -- meant to catch.
      let byHash = Map.fromListWith (++)
                     [ (uuidToMeshHash (soFullID s), [s]) | s <- Map.elems objectsRaw ]
          pixelCands | clickHash == 0 = []
                     | otherwise      = Map.findWithDefault [] clickHash byHash
          -- Ray parameter for a given object, for breaking a hash tie. Two
          -- DISTINCT objects share a hash only on a 32-bit collision; when that
          -- happens the nearer sphere is the better guess.
          tOfObj s = case [ t | (t, s') <- rhits, soLocalID s' == soLocalID s ] of
            (t:_) -> t
            []    -> 1 / 0
          (mPicked0, pickPath0) = case pixelCands of
            [s] -> (Just s, "pixel")
            []  -> ( case rsorted of { ((_, s):_) -> Just s; [] -> Nothing }
                   , if clickHash == 0 then "sphere(pixel-has-no-mesh)"
                                       else "sphere(hash-unknown-to-scene)" )
            ss  -> (Just (head (sortOn tOfObj ss)), "pixel-ambiguous")
      -- WORLD CLICK (lane-VIDEO 2026-12-13): an ACTIONABLE invisible prim in front of
      -- the drawn pixel is the target (PEAK's alpha-0 sit box draws no pixel, so the
      -- picture behind it used to win), and the hit is remembered so the menu's
      -- Touch reports where the cursor was instead of the centre of face 0.
      (mWorld, _, _) <- resolveWorldClick objectsRaw hwnd cam actualCamEng rmx rmy
      let (mPicked, pickPath) = case mWorld of
            Just wh | whInvisible wh -> (Just (whObj wh), "invisible-box")
            _ -> (mPicked0, pickPath0)
          invisiblePick = pickPath == "invisible-box"
      writeIORef lastClickHitRef $ case (mWorld, mPicked) of
        (Just wh, Just p) | soLocalID (whObj wh) == soLocalID p ->
          Just (soLocalID p, whFace wh, whS wh, whT wh, whPos wh, whNormal wh)
        _ -> Nothing
      case mPicked of
        Just so -> do
          -- 2026-06-10: a mesh-body avatar is never HIT at its root — the ray
          -- hits a worn attachment (pcode 9, meshID set → classified "Mesh"),
          -- so the avatar menu items (Profile/IM/Pay-avatar) never appeared
          -- (yeuph live test: right-click on a test avatar showed only object items).
          --
          -- Ownership is resolved by the SAME function the draw loop uses to decide
          -- which avatar a rigged mesh belongs to, and that is the whole of the fix
          -- for yeuph's ALL TEST 5 report ("when I click hair or clothing it doesn't
          -- highlight the whole avatar"). The hand-rolled walk this replaces climbed
          -- to the top of the parent chain and asked whether THAT was an avatar, with
          -- a depth cap of 8 — so a worn item whose chain was deeper, or whose chain
          -- had a link missing from the map, resolved to itself: the menu offered
          -- object items and the outline stayed on the one mesh. findAvatarParent
          -- instead climbs until it FINDS a pcode-47 parent, 64 deep, which covers
          -- an attachment parented straight to the avatar and one nested inside
          -- another attachment's linkset alike.
          let mOwner | soPCode so == llPcodeAvatar = Just (so, "own")
                     | otherwise = case avatarOwnerOf so of
                         Just av -> Just (av, if soParentID so == soLocalID av
                                                then "worn-direct" else "worn-nested")
                         Nothing -> Nothing
              isAvatarHit = case mOwner of { Just _ -> True; Nothing -> False }
              target = case mOwner of { Just (av, _) -> av; Nothing -> so }
              ownerCase = case mOwner of { Just (_, c) -> c; Nothing -> "none" }
              -- [STEP-A] A hit on one of OUR worn attachments keeps that attachment's ROOT
              -- (the prim parented straight to our avatar; a nested hit climbs to it), so
              -- the avatar menu can offer Detach / Drop. Nothing for a body hit ("own"),
              -- for anyone else's avatar, or when the chain has a missing link.
              selfAttach = case mOwner of
                Just (av, c) | c /= "own", not (null ourId)
                             , uuidToString (soFullID av) == ourId ->
                  let climb d x
                        | d <= (0 :: Int) = Nothing
                        | soParentID x == soLocalID av = Just (soLocalID x, soFullID x)
                        | otherwise = Map.lookup (soParentID x) objectsRaw >>= climb (d - 1)
                  in climb 64 so
                _ -> Nothing
              objType | isAvatarHit                    = "Avatar"
                      | Just _ <- soMeshID so          = "Mesh"
                      | soIsSculpt so                  = "Sculpt"
                      | otherwise                      = "Prim"
              uid = uuidToString (soFullID target)
              -- Whole-avatar outline (yeuph 2026-09-13): "anything belonging to that
              -- avatar needs to cause the whole avi to light up." EVERYTHING the
              -- avatar owns goes into ONE set — gathered over the whole scene map, to
              -- any depth, with nothing prioritised and nothing dropped — and the
              -- composite pass edge-detects membership, so seams between a worn item
              -- and the body are interior and draw nothing. Objects stay single-mesh,
              -- and so does everything while the annotation tool is picking, because
              -- that tool annotates one mesh at a time.
              childIdx = Map.fromListWith (++)
                           [ (soParentID s, [s])
                           | s <- Map.elems objectsRaw, soParentID s /= 0 ]
              kidsOf s = Map.findWithDefault [] (soLocalID s) childIdx
              -- The seen-set is not tidiness: soParentID arrives over UDP and a
              -- self- or cycle-parented prim would otherwise double the frontier at
              -- every level.
              gather d frontier seen acc
                | d <= (0 :: Int) || null frontier = acc
                | otherwise =
                    let kids = [ c | c <- concatMap kidsOf frontier
                                   , not (Set.member (soLocalID c) seen) ]
                        seen' = foldr (Set.insert . soLocalID) seen kids
                    in gather (d - 1) kids seen' (acc ++ kids)
              owned = gather (64 :: Int) [target] (Set.singleton (soLocalID target)) [target]
              -- Ascending + unique BY CONSTRUCTION: the outline pass binary-searches
              -- this, so 1024 members cost the same ~11 steps per pixel as 8 do.
              hoverSet
                | annotActive || not isAvatarHit = []
                | otherwise = take 1024 (Set.toAscList (Set.fromList
                                (map (uuidToMeshHash . soFullID) owned)))
              -- The push-constant hash must be non-zero for the outline to arm at
              -- all; on the sphere-fallback path the pixel gave us nothing, so
              -- lead with the target's own hash instead.
              -- An invisible-box pick must not outline the picture behind it.
              outlineHash = if clickHash /= 0 && not invisiblePick then clickHash
                                              else uuidToMeshHash (soFullID target)
          objNames <- readIORef (gsObjectNames guiState)
          -- 2026-09-13 (yeuph, ALL TEST gate): a right-clicked AVATAR read
          -- "(unknown)" while its name tag was resolved, and the IM button then
          -- opened a conversation titled "(unknown)". gsObjectNames is filled by
          -- ObjectProperties replies, which avatars never get; their names live in
          -- gsNameCache (UUIDNameReply, the source the tags and Nearby use), with
          -- the friends list as the second source. Objects keep the old lookup.
          nameCache <- readIORef (gsNameCache guiState)
          friends <- readIORef (gsFriends guiState)
          let avatarName
                | objType /= "Avatar" = Nothing
                | otherwise = case Map.lookup uid nameCache of
                    Just n | not (null n) -> Just (T.pack n)
                    _ -> case Map.lookup uid friends of
                      Just fi | not (T.null (fiName fi)) -> Just (fiName fi)
                      _ -> Nothing
              name = case avatarName of
                Just n -> n
                Nothing -> case Map.lookup uid objNames of
                  Just n  -> n
                  Nothing -> T.pack "(unknown)"
          -- [Pick] diagnostic (2026-06-10): right-click outcomes must be
          -- log-visible — run-30 "object select not working" was undiagnosable
          -- without knowing whether the ray hit anything (at orphan-collapsed
          -- regions most objects aren't in `visible` and picks miss). The path
          -- tag was added 2026-09-13 so "it IM'd the wrong person" can be read
          -- off the log: pixel = the cursor named them, sphere = we guessed.
          putStrLn $ "[Pick] path=" ++ pickPath
                  ++ " owner=" ++ ownerCase
                  ++ " clicked=" ++ show (soLocalID so)
                  ++ " target=" ++ show (soLocalID target)
                  ++ " type=" ++ objType
                  ++ " name=" ++ objectNameForLog isAvatarHit (T.unpack name)
                  ++ " hash=0x" ++ showHex clickHash ""
                  ++ " owned=" ++ show (length owned)
                  ++ " outlineSet=" ++ show (length hoverSet)
                  ++ " candidates=" ++ show (length rsorted)
                  -- Camera at the click (pick-ray origin + forward): two runs'
                  -- picks compare only when the view matches.
                  ++ " cam=" ++ showV3 rrayOrig
                  ++ " fwd=" ++ showV3 rfwd
          hFlush stdout
          guiOpenContextMenu guiState $ ContextMenuData
            { cmLocalID = soLocalID target
            , cmFullID  = soFullID target
            , cmName    = name
            , cmObjType = T.pack objType
            , cmMouseX  = fromIntegral rmx
            , cmMouseY  = fromIntegral rmy
            , cmHoverHash = outlineHash
            , cmHoverSet  = hoverSet
            , cmHudState = 0  -- world object, not a HUD
              -- A root object standing in the world: not an avatar or anything worn
              -- (those resolve to the avatar above), not a child prim of a linkset.
            , cmInWorld = not isAvatarHit && soParentID target == 0
            , cmOwnedBySelf = False  -- set by the properties reply asked for below
            , cmCanCopy = False      -- [STEP-A] same reply
            , cmAttachList = False
            , cmSelfAttach = selfAttach
            }
          sendRequestObjectProperties udpCfg (soFullID target)
        Nothing -> do
          putStrLn "[Pick] MISS (no mesh at the pixel and the ray hit nothing)"
          hFlush stdout
          guiCloseContextMenu guiState
    Nothing -> pure ()
