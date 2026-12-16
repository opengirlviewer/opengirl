{-# LANGUAGE OverloadedStrings, BangPatterns, CPP #-}
-- | Mesh Upload panel: file loading, wireframe preview, physics decomposition.
-- Uses MESH/'s loader modules (Viewer.Mesh.*) for parsing,
-- renders a software-projected wireframe via DrawLine UICmd.
module Viewer.GUI.MeshUpload
  ( renderMeshUpload
  , handleMeshUploadEvent
  , tickMeshUploadYaw
  ) where

import Data.IORef
import Data.Word (Word32)
import Data.Text (Text)
import qualified Data.Text as T
import Data.List (isSuffixOf, foldl')
import Control.Concurrent (forkIO)
import Control.Exception (try, SomeException, evaluate)
import qualified Data.Vector.Unboxed as VU

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.UIFFI (getInputBuf, setInputBuf)
import Viewer.GUI.PanelState
#ifdef mingw32_HOST_OS
import Viewer.Win32 (openFileDialog)
import Foreign (nullPtr)
#endif
import Linear (V3(..))
import Viewer.Mesh.Types
import Viewer.Mesh.GLTFLoader (loadGLTF, loadGLB)
import Viewer.Mesh.ColladaLoader (loadCollada)
import Viewer.Mesh.OBJLoader (loadOBJ)
import Viewer.Mesh.Decomposition (decompose, defaultSettings, DecompSettings(..), DecompResult(..))

-- | Render the Mesh Upload panel. Returns [UICmd].
renderMeshUpload :: GUIState -> IO [UICmd]
renderMeshUpload gs = do
  let mus = gsMeshUpload gs
  filePath  <- readIORef (musFilePath mus)
  modelName <- readIORef (musModelName mus)
  vertCount <- readIORef (musVertCount mus)
  triCount  <- readIORef (musTriCount mus)
  subCount  <- readIORef (musSubmeshCount mus)
  fmt       <- readIORef (musFormat mus)
  loading   <- readIORef (musLoading mus)
  err       <- readIORef (musError mus)
  yaw       <- readIORef (musPreviewYaw mus)
  pitch     <- readIORef (musPreviewPitch mus)
  zoom      <- readIORef (musPreviewZoom mus)
  physMode  <- readIORef (musPhysicsMode mus)
  quality   <- readIORef (musQuality mus)
  maxHulls  <- readIORef (musMaxHulls mus)
  hullCount <- readIORef (musHullCount mus)
  hullVT    <- readIORef (musHullVertTotal mus)
  positions <- readIORef (musPositions mus)
  indices   <- readIORef (musIndices mus)
  hullVerts <- readIORef (musHullVerts mus)

  let hasModel = vertCount > 0

      -- File section
      fileSection =
        [ ColorText "File" 0.7 0.7 0.7
        , InputTextPersist 14001 "##mesh_path" 250
        , SameLine
        , Button 14002 "Load"
        , SameLine
        , Button 14003 "Browse..."
        ]

      -- Status line
      statusLine
        | loading = [ColorText "Loading..." 1.0 0.8 0.2]
        | Just e <- err = [ColorText e 1.0 0.3 0.3]
        | hasModel =
            [ ColorText (fmt <> " | " <> T.pack (show subCount) <> " submesh"
                        <> (if subCount /= 1 then "es" else "")
                        <> " | " <> T.pack (show triCount) <> " tris | "
                        <> T.pack (show vertCount) <> " verts") 0.5 0.8 0.5 ]
        | otherwise = [ColorText "No mesh loaded" 0.5 0.5 0.5]

      -- 3D wireframe preview
      previewW = 380 :: Float
      previewH = 280 :: Float
      previewSection
        | not hasModel = []
        | otherwise =
            [ Separator
            , ColorText "Preview" 0.7 0.7 0.7
            , BeginChild "##meshpreview" previewW previewH True
            ] ++ renderWireframe previewW previewH yaw pitch zoom positions indices
              ++ renderHullWireframes previewW previewH yaw pitch zoom positions hullVerts
              ++ [ EndChild
                 -- Rotation controls
                 , Button 14030 "<"
                 , SameLine, Button 14031 ">"
                 , SameLine, Button 14032 "^"
                 , SameLine, Button 14033 "v"
                 , SameLine, Button 14034 "Reset"
                 , SameLine
                 , SliderFloat 14035 "Zoom" zoom 0.2 5.0
                 ]

      -- Physics section
      physicsSection
        | not hasModel = []
        | otherwise =
            [ Separator
            , ColorText "Physics" 0.7 0.7 0.7
            , Button 14040 (case physMode of
                0 -> "[None]"; 1 -> "[From File]"; _ -> "[Decompose]")
            , SameLine, Tooltip "Click to cycle: None > Decompose"
            ] ++ (if physMode == 2
                  then [ SliderFloat 14011 "Quality" quality 0.01 1.0
                       , SliderFloat 14012 "Max Hulls" (fromIntegral maxHulls) 1 256
                       , Button 14013 "Decompose"
                       ] ++ (if hullCount > 0
                             then [ ColorText (T.pack $ "Result: "
                                    ++ show hullCount ++ " hulls, "
                                    ++ show hullVT ++ " total verts") 0.4 0.9 0.4 ]
                             else [])
                  else [])

      -- Bottom buttons
      bottomSection =
        [ Separator
        , Button 14020 "Upload"
        , SameLine
        , Button 14021 "Cancel"
        ]

  return $ [ SetWindowPos 100 80
           , SetWindowSize 420 580
           , panelWindowCommand "MeshUpload"
           ] ++ fileSection
             ++ statusLine
             ++ previewSection
             ++ physicsSection
             ++ bottomSection
             ++ [ EndWindow ]

-- | Software wireframe rendering: projects 3D mesh triangles to 2D DrawLine commands.
renderWireframe :: Float -> Float -> Float -> Float -> Float
                -> [Float] -> [Int] -> [UICmd]
renderWireframe _ _ _ _ _ [] _ = []
renderWireframe _ _ _ _ _ _ [] = []
renderWireframe w h yaw pitch zoom positions indices =
  let -- R2-09: index unboxed vectors (O(1)) instead of the [Float]/[Int] lists,
      -- whose `!!` made the per-render centroid + triangle loop O(n^2) — a
      -- continuous stall on a 30k-100k-vert preview at ~12 redraws/sec.
      posV = VU.fromList positions :: VU.Vector Float
      idxV = VU.fromList indices :: VU.Vector Int
      nVerts = VU.length posV `div` 3
      -- Compute centroid
      (sx, sy, sz, n) = foldl' (\(!ax, !ay, !az, !cnt) i ->
        (ax + posV VU.! (i*3), ay + posV VU.! (i*3+1),
         az + posV VU.! (i*3+2), cnt + 1))
        (0, 0, 0, 0 :: Int) [0 .. nVerts - 1]
      cn = fromIntegral (max 1 n) :: Float
      cx = sx / cn; cy = sy / cn; cz = sz / cn

      -- Project a vertex index to 2D
      proj i =
        let x = posV VU.! (i*3) - cx
            y = posV VU.! (i*3+1) - cy
            z = posV VU.! (i*3+2) - cz
        in projectVertex w h yaw pitch zoom x y z

      -- Draw every Nth triangle for large meshes
      nTris = VU.length idxV `div` 3
      step = max 1 (nTris `div` 8000)  -- cap at ~8000 triangles for preview
      triIdxs = [t | t <- [0 .. nTris - 1], t `mod` step == 0]

  in concatMap (\t ->
       let i0 = idxV VU.! (t*3)
           i1 = idxV VU.! (t*3+1)
           i2 = idxV VU.! (t*3+2)
       in if i0 < nVerts && i1 < nVerts && i2 < nVerts
          then let (x0,y0) = proj i0; (x1,y1) = proj i1; (x2,y2) = proj i2
               in [ DrawLine x0 y0 x1 y1 0.6 0.6 0.6
                  , DrawLine x1 y1 x2 y2 0.6 0.6 0.6
                  , DrawLine x2 y2 x0 y0 0.6 0.6 0.6
                  ]
          else []
     ) triIdxs

-- | Render hull wireframes as green overlay.
renderHullWireframes :: Float -> Float -> Float -> Float -> Float
                     -> [Float] -> [[Float]] -> [UICmd]
renderHullWireframes _ _ _ _ _ _ [] = []
renderHullWireframes w h yaw pitch zoom meshPositions hulls =
  let -- Compute mesh centroid for consistent framing
      -- R2-09: O(1) vector index for the centroid fold (was list !!).
      posV = VU.fromList meshPositions :: VU.Vector Float
      nVerts = VU.length posV `div` 3
      (sx, sy, sz, n) = foldl' (\(!ax, !ay, !az, !cnt) i ->
        (ax + posV VU.! (i*3), ay + posV VU.! (i*3+1),
         az + posV VU.! (i*3+2), cnt + 1))
        (0, 0, 0, 0 :: Int) [0 .. nVerts - 1]
      cn = fromIntegral (max 1 n) :: Float
      cx = sx / cn; cy = sy / cn; cz = sz / cn
  in concatMap (renderOneHull w h yaw pitch zoom cx cy cz) hulls

renderOneHull :: Float -> Float -> Float -> Float -> Float
              -> Float -> Float -> Float -> [Float] -> [UICmd]
renderOneHull w h yaw pitch zoom cx cy cz hullFlat =
  let hv = VU.fromList hullFlat :: VU.Vector Float  -- R2-09: O(1) index
      nv = VU.length hv `div` 3
      proj i =
        let x = hv VU.! (i*3) - cx
            y = hv VU.! (i*3+1) - cy
            z = hv VU.! (i*3+2) - cz
        in projectVertex w h yaw pitch zoom x y z
  in if nv < 2 then []
     else [ let (x1,y1) = proj i
                (x2,y2) = proj ((i+1) `mod` nv)
            in DrawLine x1 y1 x2 y2 0.2 0.9 0.2
          | i <- [0 .. nv - 1] ]

-- | Orthographic 3D→2D projection for wireframe preview.
projectVertex :: Float -> Float   -- child region width, height
              -> Float -> Float   -- yaw, pitch (radians)
              -> Float            -- zoom
              -> Float -> Float -> Float  -- xyz (centroid-relative)
              -> (Float, Float)   -- 2D screen coords within child
projectVertex w h yaw pitch zoom x y z =
  let -- Rotate by yaw (around Y axis)
      cosY = cos yaw; sinY = sin yaw
      rx = x * cosY + z * sinY
      rz = negate x * sinY + z * cosY
      -- Rotate by pitch (around X axis)
      cosP = cos pitch; sinP = sin pitch
      ry = y * cosP - rz * sinP
      _rz' = y * sinP + rz * cosP
      -- Orthographic projection
      scale = zoom * min w h * 0.35
      sx = w / 2 + rx * scale
      sy = h / 2 - ry * scale  -- flip Y for screen coords
  in (sx, sy)

-- | Auto-rotate turntable: increment yaw each frame when panel is visible.
tickMeshUploadYaw :: GUIState -> IO ()
tickMeshUploadYaw gs = do
  let mus = gsMeshUpload gs
  vc <- readIORef (musVertCount mus)
  if vc > 0
    then modifyIORef' (musPreviewYaw mus) (+ 0.015)
    else pure ()

-- | Handle UI events for the Mesh Upload panel.
handleMeshUploadEvent :: GUIState -> UIEvent -> IO ()
-- Load button: read file path from input buffer and start loading
handleMeshUploadEvent gs (ButtonClicked 14002) = do
  buf <- getInputBuf 14001
  let path = T.pack buf
  writeIORef (musFilePath (gsMeshUpload gs)) path
  loadMeshFromInput gs
-- Browse button: open native file dialog
#ifdef mingw32_HOST_OS
handleMeshUploadEvent gs (ButtonClicked 14003) = do
  let meshFilter = "3D Models (*.glb, *.gltf, *.dae, *.obj)\0*.glb;*.gltf;*.dae;*.obj\0All Files\0*.*\0"
  result <- openFileDialog nullPtr "Select Mesh File" meshFilter
  case result of
    Just path -> do
      let tp = T.pack path
      writeIORef (musFilePath (gsMeshUpload gs)) tp
      setInputBuf 14001 path
      loadMeshFromInput gs
    Nothing -> pure ()
#else
handleMeshUploadEvent _ (ButtonClicked 14003) = pure ()  -- No file dialog on Linux yet
#endif
-- Rotation controls
handleMeshUploadEvent gs (ButtonClicked 14030) =
  modifyIORef' (musPreviewYaw (gsMeshUpload gs)) (subtract 0.2)
handleMeshUploadEvent gs (ButtonClicked 14031) =
  modifyIORef' (musPreviewYaw (gsMeshUpload gs)) (+ 0.2)
handleMeshUploadEvent gs (ButtonClicked 14032) =
  modifyIORef' (musPreviewPitch (gsMeshUpload gs)) (+ 0.15)
handleMeshUploadEvent gs (ButtonClicked 14033) =
  modifyIORef' (musPreviewPitch (gsMeshUpload gs)) (subtract 0.15)
handleMeshUploadEvent gs (ButtonClicked 14034) = do
  let mus = gsMeshUpload gs
  writeIORef (musPreviewYaw mus) 0
  writeIORef (musPreviewPitch mus) 0.3
  writeIORef (musPreviewZoom mus) 1.0
-- Zoom slider
handleMeshUploadEvent gs (SliderChanged 14035 val) =
  writeIORef (musPreviewZoom (gsMeshUpload gs)) val
-- Physics mode cycle
handleMeshUploadEvent gs (ButtonClicked 14040) =
  modifyIORef' (musPhysicsMode (gsMeshUpload gs)) (\m -> (m + 1) `mod` 3)
-- Quality slider
handleMeshUploadEvent gs (SliderChanged 14011 val) =
  writeIORef (musQuality (gsMeshUpload gs)) val
-- Max hulls slider
handleMeshUploadEvent gs (SliderChanged 14012 val) =
  writeIORef (musMaxHulls (gsMeshUpload gs)) (max 1 (round val))
-- Decompose button
handleMeshUploadEvent gs (ButtonClicked 14013) =
  runDecomposition gs
-- Cancel button: close panel and clear state
handleMeshUploadEvent gs (ButtonClicked 14021) = do
  guiTogglePanel gs "MeshUpload"
  clearMeshUploadState (gsMeshUpload gs)
-- Upload button: handled in OpenGirl.hs where caps are available
handleMeshUploadEvent _ (ButtonClicked 14020) = pure ()
handleMeshUploadEvent _ _ = pure ()

-- | Clear all mesh upload state.
clearMeshUploadState :: MeshUploadState -> IO ()
clearMeshUploadState mus = do
  writeIORef (musPreviewYaw mus) 0
  writeIORef (musPreviewPitch mus) 0.3
  writeIORef (musPreviewZoom mus) 1.0
  writeIORef (musLoading mus) False
  writeIORef (musError mus) Nothing
  writeIORef (musModelName mus) T.empty
  writeIORef (musVertCount mus) 0
  writeIORef (musTriCount mus) 0
  writeIORef (musSubmeshCount mus) 0
  writeIORef (musFormat mus) T.empty
  writeIORef (musHullCount mus) 0
  writeIORef (musHullVertTotal mus) 0
  writeIORef (musPositions mus) []
  writeIORef (musIndices mus) []
  writeIORef (musHullVerts mus) []
  writeIORef (musModel mus) Nothing
  writeIORef (musPhysicsShape mus) Nothing

-- | Auto-detect format and load a mesh file in background.
loadMeshFromInput :: GUIState -> IO ()
loadMeshFromInput gs = do
  let mus = gsMeshUpload gs
  fp <- readIORef (musFilePath mus)
  let path = T.unpack fp
  if T.null fp
    then writeIORef (musError mus) (Just "Enter a file path first")
    else do
      writeIORef (musLoading mus) True
      writeIORef (musError mus) Nothing
      _ <- forkIO $ do
        result <- try (loadMeshFile path) :: IO (Either SomeException (Either String MeshModel))
        case result of
          Left ex ->
            finishLoad mus (Left (show ex))
          Right (Left e) ->
            finishLoad mus (Left e)
          Right (Right model) ->
            finishLoad mus (Right (path, model))
      pure ()

finishLoad :: MeshUploadState -> Either String (String, MeshModel) -> IO ()
finishLoad mus (Left e) = do
  writeIORef (musLoading mus) False
  writeIORef (musError mus) (Just (T.pack e))
finishLoad mus (Right (path, model)) = do
  let subs = mmSubmeshes model
      allMeshes = map mssMesh subs
      totalVerts = sum (map meshVertexCount allMeshes)
      totalTris = sum (map meshTriangleCount allMeshes)
      -- Merge all submesh positions + indices for wireframe
      (mergedPos, mergedIdx) = mergeSubmeshes allMeshes
      fmt = detectFormat path
  writeIORef (musLoading mus) False
  writeIORef (musError mus) Nothing
  writeIORef (musModelName mus) (mmName model)
  writeIORef (musVertCount mus) totalVerts
  writeIORef (musTriCount mus) totalTris
  writeIORef (musSubmeshCount mus) (length subs)
  writeIORef (musFormat mus) fmt
  writeIORef (musPositions mus) mergedPos
  writeIORef (musIndices mus) mergedIdx
  writeIORef (musModel mus) (Just model)
  -- Clear physics state
  writeIORef (musHullCount mus) 0
  writeIORef (musHullVertTotal mus) 0
  writeIORef (musHullVerts mus) []
  writeIORef (musPhysicsShape mus) Nothing

-- | Merge submesh positions and indices into flat lists for wireframe rendering.
mergeSubmeshes :: [TriMesh] -> ([Float], [Int])
mergeSubmeshes meshes = go meshes 0 [] []
  where
    go [] _ posAcc idxAcc = (posAcc, idxAcc)
    go (tm:rest) offset posAcc idxAcc =
      let pos = VU.toList (tmPositions tm)
          idx = map (\i -> fromIntegral i + offset) (VU.toList (tmIndices tm))
          nv = meshVertexCount tm
      in go rest (offset + nv) (posAcc ++ pos) (idxAcc ++ idx)

-- | Detect file format from extension.
detectFormat :: String -> Text
detectFormat path
  | ".glb"  `isSuffixOf` path = "glTF Binary"
  | ".gltf" `isSuffixOf` path = "glTF 2.0"
  | ".dae"  `isSuffixOf` path = "COLLADA"
  | ".obj"  `isSuffixOf` path = "Wavefront OBJ"
  | otherwise = "Unknown"

-- | Load mesh file by extension.
loadMeshFile :: FilePath -> IO (Either String MeshModel)
loadMeshFile path
  | ".glb"  `isSuffixOf` path = loadGLB path
  | ".gltf" `isSuffixOf` path = loadGLTF path
  | ".dae"  `isSuffixOf` path = loadCollada path
  | ".obj"  `isSuffixOf` path = loadOBJ path
  | otherwise = return $ Left ("Unsupported format: " ++ path)

-- | Run physics decomposition in background.
runDecomposition :: GUIState -> IO ()
runDecomposition gs = do
  let mus = gsMeshUpload gs
  positions <- readIORef (musPositions mus)
  indices   <- readIORef (musIndices mus)
  quality   <- readIORef (musQuality mus)
  maxH      <- readIORef (musMaxHulls mus)
  if null positions
    then writeIORef (musError mus) (Just "Load a mesh first")
    else do
      _ <- forkIO $ do
        -- R2-07: the decompose path is partial (Components.extractComponent
        -- indexes by untrusted glTF index values); without a handler an
        -- exception silently kills this worker and the Decompose UI hangs with
        -- stale stats. Force the result inside `try` (mirrors loadMeshFromInput)
        -- and surface failures via musError.
        r <- try $ do
          let -- Reconstruct a TriMesh for decomposition
              tm = TriMesh
                { tmPositions = VU.fromList positions
                , tmNormals = VU.empty
                , tmTexCoords = VU.empty
                , tmIndices = VU.fromList (map fromIntegral indices)
                }
              settings = defaultSettings { dsQuality = quality, dsMaxHulls = maxH }
              result = decompose settings tm
              hulls = psHulls (drShape result)
              hullFlatLists = map (\hull ->
                concatMap (\(V3 x y z) -> [x, y, z]) (chVertices hull)) hulls
          _ <- evaluate (drTotalHulls result)  -- force the decomposition inside try
          writeIORef (musHullCount mus) (drTotalHulls result)
          writeIORef (musHullVertTotal mus) (sum (map hullVertexCount hulls))
          writeIORef (musHullVerts mus) hullFlatLists
          writeIORef (musPhysicsShape mus) (Just (drShape result))
        case (r :: Either SomeException ()) of
          Left e   -> writeIORef (musError mus) (Just (T.pack ("Decomposition failed: " ++ take 120 (show e))))
          Right () -> pure ()
      pure ()
