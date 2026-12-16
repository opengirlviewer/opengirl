-- | Phase 2 Proof of Concept: Render a colored cube via Vulkan engine.
-- Creates a Win32 window, initializes the engine, uploads cube geometry,
-- and runs a WASD fly-camera frame loop.
module Main where

import qualified OpenGirl.Env
import Foreign
import Foreign.C (withCWString)
import Data.Word
import Data.IORef
import Data.Bits ((.&.), (.|.))
import Control.Monad (when, unless)
import System.IO (hFlush, stdout, hSetBuffering, BufferMode(..))
import System.Exit (exitFailure)

import Renderer.Types
import Renderer.FFI
import Viewer.Win32
import LLCommon.UUID (nullUUID)
import qualified Linear as L

-- ================================================================
-- Configuration
-- ================================================================

windowWidth, windowHeight :: Int32
windowWidth  = 1280
windowHeight = 720

-- Engine DLL + shaders location
engineDir :: String
engineDir = "engine/build2"

-- ================================================================
-- Cube Geometry (24 vertices, 36 indices)
-- ================================================================

cubeVertices :: [PBRVertex]
cubeVertices = concatMap face
  [ -- +Z front
    ((0,0,1), (1,0,0,1), [(-s,-s,s),(s,-s,s),(s,s,s),(-s,s,s)])
  , -- -Z back
    ((0,0,-1), (-1,0,0,1), [(s,-s,-s),(-s,-s,-s),(-s,s,-s),(s,s,-s)])
  , -- +X right
    ((1,0,0), (0,0,-1,1), [(s,-s,s),(s,-s,-s),(s,s,-s),(s,s,s)])
  , -- -X left
    ((-1,0,0), (0,0,1,1), [(-s,-s,-s),(-s,-s,s),(-s,s,s),(-s,s,-s)])
  , -- +Y top
    ((0,1,0), (1,0,0,1), [(-s,s,s),(s,s,s),(s,s,-s),(-s,s,-s)])
  , -- -Y bottom
    ((0,-1,0), (1,0,0,1), [(-s,-s,-s),(s,-s,-s),(s,-s,s),(-s,-s,s)])
  ]
  where
    s = 0.5
    uvs = [(0,1),(1,1),(1,0),(0,0)]
    face (n, t, ps) =
      [ PBRVertex p n uv t (255,255,255,255)
      | (p, uv) <- zip ps uvs
      ]

cubeIndices :: [Word16]
cubeIndices = concatMap (\b -> [b,b+1,b+2, b,b+2,b+3]) [0,4,8,12,16,20]

-- ================================================================
-- Camera Math (matching engine's math_types.h)
-- ================================================================

type Vec3 = (Float, Float, Float)

vSub :: Vec3 -> Vec3 -> Vec3
vSub (a,b,c) (x,y,z) = (a-x, b-y, c-z)

vAdd :: Vec3 -> Vec3 -> Vec3
vAdd (a,b,c) (x,y,z) = (a+x, b+y, c+z)

vScale :: Float -> Vec3 -> Vec3
vScale k (x,y,z) = (k*x, k*y, k*z)

vDot :: Vec3 -> Vec3 -> Float
vDot (a,b,c) (x,y,z) = a*x + b*y + c*z

vCross :: Vec3 -> Vec3 -> Vec3
vCross (a,b,c) (x,y,z) = (b*z - c*y, c*x - a*z, a*y - b*x)

vNormalize :: Vec3 -> Vec3
vNormalize v@(x,y,z) =
  let l = sqrt (x*x + y*y + z*z)
  in if l < 1e-12 then (0,0,0) else (x/l, y/l, z/l)

-- | Column-major 4x4 lookAt matrix. Matches engine mat4LookAt.
mat4LookAt :: Vec3 -> Vec3 -> Vec3 -> [Float]
mat4LookAt eye center up =
  let f = vNormalize (center `vSub` eye)
      s = vNormalize (f `vCross` up)
      u = s `vCross` f
      (sx,sy,sz) = s
      (ux,uy,uz) = u
      (fx,fy,fz) = f
  in [ sx, ux, -fx, 0
     , sy, uy, -fy, 0
     , sz, uz, -fz, 0
     , -(vDot s eye), -(vDot u eye), vDot f eye, 1
     ]

-- | Column-major Vulkan perspective. Y-flip, reversed-Z [1,0].
-- Matches engine mat4Perspective.
mat4Perspective :: Float -> Float -> Float -> Float -> [Float]
mat4Perspective fovRad aspect zNear zFar =
  let f = 1.0 / tan (fovRad * 0.5)
  in [ f / aspect, 0, 0, 0
     , 0, -f, 0, 0
     , 0, 0, zNear / (zFar - zNear), -1
     , 0, 0, (zFar * zNear) / (zFar - zNear), 0
     ]

-- | Identity 4x4 (dcModelMatrix is an M44 Float; Renderer.Types pokes it column-major).
mat4Identity :: L.M44 Float
mat4Identity = L.identity

-- | Translation matrix, column-major.
mat4Translate :: Vec3 -> [Float]
mat4Translate (tx,ty,tz) = [1,0,0,0, 0,1,0,0, 0,0,1,0, tx,ty,tz,1]

radians :: Float -> Float
radians d = d * pi / 180

-- ================================================================
-- Input / Camera State
-- ================================================================

data InputState = InputState
  { isForward, isBack, isLeft, isRight :: !Bool
  , isUp, isDown :: !Bool
  , isRightMouse :: !Bool
  , isMouseDX, isMouseDY :: !Float
  , isScrollDelta :: !Float
  , isLastMouseX, isLastMouseY :: !Int32
  , isMouseTracking :: !Bool
  }

defaultInput :: InputState
defaultInput = InputState False False False False False False
                          False 0 0 0 0 0 False

data CameraState = CameraState
  { camPos   :: !Vec3
  , camYaw   :: !Float   -- degrees
  , camPitch :: !Float   -- degrees
  }

defaultCamera :: CameraState
defaultCamera = CameraState (0, 2, 5) 270 (-20)
  -- yaw=270 looks toward -Z, pitch=-20 tilts down toward origin

updateCamera :: Float -> InputState -> CameraState -> CameraState
updateCamera dt inp cam =
  let -- Mouse look
      yaw'   = camYaw cam   + isMouseDX inp * 0.15
      pitch' = clamp (-89) 89 (camPitch cam - isMouseDY inp * 0.15)
      -- Direction vectors
      yr = radians yaw'
      pr = radians pitch'
      fwd = vNormalize (cos pr * cos yr, sin pr, cos pr * sin yr)
      worldUp = (0, 1, 0)
      right = vNormalize (fwd `vCross` worldUp)
      -- Movement
      spd = 5.0 * dt
      move v d = if d then vAdd v (vScale spd fwd) else v
      moveB v d = if d then vAdd v (vScale (-spd) fwd) else v
      moveR v d = if d then vAdd v (vScale spd right) else v
      moveL v d = if d then vAdd v (vScale (-spd) right) else v
      moveU v d = if d then vAdd v (vScale spd worldUp) else v
      moveD v d = if d then vAdd v (vScale (-spd) worldUp) else v
      -- Scroll zoom
      scrollFwd v = if abs (isScrollDelta inp) > 0.001
                    then vAdd v (vScale (isScrollDelta inp * 2.0) fwd)
                    else v
      pos = scrollFwd $ moveD (moveU (moveL (moveR (moveB (move (camPos cam)
              (isForward inp)) (isBack inp)) (isRight inp)) (isLeft inp))
              (isUp inp)) (isDown inp)
  in CameraState pos yaw' pitch'
  where
    clamp lo hi x = max lo (min hi x)

computeCameraParams :: CameraState -> Word32 -> Word32 -> CameraParams
computeCameraParams cam w h =
  let aspect = fromIntegral w / fromIntegral h
      (ex,ey,ez) = camPos cam
      yr = radians (camYaw cam)
      pr = radians (camPitch cam)
      fwd = (cos pr * cos yr, sin pr, cos pr * sin yr)
      center = camPos cam `vAdd` fwd
      view = mat4LookAt (camPos cam) center (0, 1, 0)
      proj = mat4Perspective (radians 60) aspect 0.1 500
  in CameraParams view proj (ex, ey, ez)

-- ================================================================
-- Window Procedure
-- ================================================================

makeWndProc :: IORef Bool -> IORef InputState -> WNDPROC
makeWndProc runningRef inputRef hwnd msg wParam lParam = case msg of
  WM_CLOSE -> do
    writeIORef runningRef False
    postQuitMessage
    return 0

  WM_DESTROY -> do
    writeIORef runningRef False
    postQuitMessage
    return 0

  WM_SIZE -> do
    let w = loWord lParam
        h = hiWord lParam
    when (w > 0 && h > 0) $
      rendererNotifyResize w h
    return 0

  WM_KEYDOWN
    | wParam == VK_ESCAPE -> do
        writeIORef runningRef False
        postQuitMessage
        return 0
    | wParam == VK_F1 -> do
        rendererToggleImGui
        return 0
    | otherwise -> do
        modifyIORef' inputRef (setKey wParam True)
        return 0

  WM_KEYUP -> do
    modifyIORef' inputRef (setKey wParam False)
    return 0

  WM_RBUTTONDOWN -> do
    let mx = signedLoWord lParam
        my = signedHiWord lParam
    modifyIORef' inputRef $ \s -> s
      { isRightMouse = True
      , isLastMouseX = mx
      , isLastMouseY = my
      , isMouseTracking = True
      }
    setCapture hwnd
    return 0

  WM_RBUTTONUP -> do
    modifyIORef' inputRef $ \s -> s
      { isRightMouse = False
      , isMouseTracking = False
      }
    releaseCapture
    return 0

  WM_MOUSEMOVE -> do
    inp <- readIORef inputRef
    when (isMouseTracking inp) $ do
      let mx = signedLoWord lParam
          my = signedHiWord lParam
      modifyIORef' inputRef $ \s -> s
        { isMouseDX = isMouseDX s + fromIntegral (mx - isLastMouseX s)
        , isMouseDY = isMouseDY s + fromIntegral (my - isLastMouseY s)
        , isLastMouseX = mx
        , isLastMouseY = my
        }
    return 0

  WM_MOUSEWHEEL -> do
    modifyIORef' inputRef $ \s -> s
      { isScrollDelta = isScrollDelta s + getWheelDelta wParam }
    return 0

  _ -> defWindowProc hwnd msg wParam lParam

setKey :: WPARAM -> Bool -> InputState -> InputState
setKey k v s = case k of
  VK_W     -> s { isForward = v }
  VK_S     -> s { isBack    = v }
  VK_A     -> s { isLeft    = v }
  VK_D     -> s { isRight   = v }
  VK_SPACE -> s { isUp      = v }
  VK_SHIFT -> s { isDown    = v }
  _        -> s

-- ================================================================
-- GPU Resource Helpers
-- ================================================================

-- | Upload a list of PBRVertex to a GPU vertex buffer.
createVertexBuffer :: [PBRVertex] -> IO BufferHandle
createVertexBuffer verts = do
  let count = length verts
      byteSize = count * sizeOf (undefined :: PBRVertex)
  allocaBytes byteSize $ \p -> do
    mapM_ (\(i, v) -> pokeElemOff p i v) (zip [0..] verts)
    rendererCreateBuffer 0 (fromIntegral byteSize) (castPtr p)  -- 0 = Vertex

-- | Upload a list of Word16 indices to a GPU index buffer.
createIndexBuffer :: [Word16] -> IO BufferHandle
createIndexBuffer idxs = do
  let count = length idxs
      byteSize = count * sizeOf (undefined :: Word16)
  allocaBytes byteSize $ \p -> do
    mapM_ (\(i, v) -> pokeElemOff p i v) (zip [0..] idxs)
    rendererCreateBuffer 1 (fromIntegral byteSize) (castPtr p)  -- 1 = Index

-- | Create a simple PBR material (no textures).
createSimpleMaterial :: (Float,Float,Float,Float) -> Float -> Float -> IO MaterialHandle
createSimpleMaterial (r,g,b,a) metallic roughness =
  alloca $ \p -> do
    poke p defaultMaterialParams
      { mpBaseColor = (r, g, b, a)
      , mpMetallic  = metallic
      , mpRoughness = roughness
      }
    rendererCreateMaterial p

-- ================================================================
-- Main
-- ================================================================

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  putStrLn "=== opengirlH Phase 2: Cube Demo ==="

  -- Set working directory to engine build (for shaders/)
  ok <- setCurrentDirectoryW engineDir
  unless ok $ do
    putStrLn $ "ERROR: Cannot set working directory to: " ++ engineDir
    exitFailure
  putStrLn $ "Working directory: " ++ engineDir

  -- Create Win32 window
  hInst <- getModuleHandle
  cursor <- loadCursor

  runningRef <- newIORef True
  inputRef   <- newIORef defaultInput
  cameraRef  <- newIORef defaultCamera

  wndProcPtr <- mkWndProc (makeWndProc runningRef inputRef)

  withWideString "OpenGirlCubeDemo" $ \classNameW ->
    withWideString "opengirlH — Cube Demo" $ \titleW -> do

    _ <- registerClassEx (CS_HREDRAW .|. CS_VREDRAW) wndProcPtr hInst cursor classNameW
    hwnd <- createWindow classNameW titleW windowWidth windowHeight hInst

    when (hwnd == nullPtr) $ do
      putStrLn "ERROR: CreateWindowEx failed"
      exitFailure

    showWindow hwnd SW_SHOW
    updateWindow hwnd
    putStrLn "Window created."

    -- Verify struct sizes against C++ (requires DLL loaded)
    -- We'll verify after init since the DLL might be loaded lazily

    -- Initialize Vulkan renderer
    putStrLn "Initializing Vulkan renderer..."
    alloca $ \configPtr -> do
      poke configPtr $ RendererConfig
        (ptrToWordPtr hwnd)
        (fromIntegral windowWidth)
        (fromIntegral windowHeight)
        False
        0
      rendererInit configPtr
    putStrLn "Renderer initialized."

    -- Verify struct sizes
    mismatches <- verifySizes
    unless (null mismatches) $ do
      putStrLn "STRUCT SIZE MISMATCHES:"
      mapM_ (\m -> putStrLn $ "  " ++ m) mismatches
      putStrLn "Continuing anyway (may crash)..."
    when (null mismatches) $
      putStrLn "All struct sizes verified OK."

    -- Create cube resources
    putStrLn "Creating cube geometry..."
    cubeVB <- createVertexBuffer cubeVertices
    cubeIB <- createIndexBuffer cubeIndices
    putStrLn $ "  Vertices: " ++ show (length cubeVertices)
            ++ ", Indices: " ++ show (length cubeIndices)

    -- Create ground plane (simple large quad at y=-0.5)
    let groundVerts =
          [ PBRVertex (-10, -0.5, -10) (0,1,0) (0,10) (1,0,0,1) (200,200,200,255)
          , PBRVertex ( 10, -0.5, -10) (0,1,0) (10,10) (1,0,0,1) (200,200,200,255)
          , PBRVertex ( 10, -0.5,  10) (0,1,0) (10,0) (1,0,0,1) (200,200,200,255)
          , PBRVertex (-10, -0.5,  10) (0,1,0) (0,0) (1,0,0,1) (200,200,200,255)
          ]
        groundIdxs = [0,1,2, 0,2,3] :: [Word16]
    groundVB <- createVertexBuffer groundVerts
    groundIB <- createIndexBuffer groundIdxs

    -- Materials
    cubeMat   <- createSimpleMaterial (0.8, 0.2, 0.2, 1.0) 0.0 0.5   -- red plastic
    groundMat <- createSimpleMaterial (0.6, 0.6, 0.6, 1.0) 0.0 0.8   -- gray ground

    putStrLn "Resources created."
    putStrLn ""
    putStrLn "Controls:"
    putStrLn "  WASD          - Move"
    putStrLn "  Space/Shift   - Up/Down"
    putStrLn "  Right-drag    - Mouse look"
    putStrLn "  Scroll        - Zoom"
    putStrLn "  F1            - Toggle debug overlay"
    putStrLn "  Escape        - Quit"
    putStrLn ""
    hFlush stdout

    -- Timing
    freq <- queryPerformanceFrequency
    lastTimeRef <- queryPerformanceCounter >>= newIORef
    frameCountRef <- newIORef (0 :: Int)

    -- Frame loop
    let frameLoop = do
          -- Pump messages
          pumpMessages runningRef
          running <- readIORef runningRef
          when running $ do
            -- Delta time
            now <- queryPerformanceCounter
            lastTime <- readIORef lastTimeRef
            writeIORef lastTimeRef now
            let dt = fromIntegral (now - lastTime) / fromIntegral freq :: Float
                dtClamped = min dt 0.1

            -- Update camera
            inp <- readIORef inputRef
            modifyIORef' cameraRef (updateCamera dtClamped inp)
            -- Reset per-frame input
            modifyIORef' inputRef $ \s -> s
              { isMouseDX = 0, isMouseDY = 0, isScrollDelta = 0 }

            -- Get window size
            (_, _, cw, ch) <- getClientRect hwnd
            let winW = if cw > 0 then fromIntegral cw else fromIntegral windowWidth
                winH = if ch > 0 then fromIntegral ch else fromIntegral windowHeight

            cam <- readIORef cameraRef
            let camParams = computeCameraParams cam winW winH

            -- Debug: print camera on first frame
            frameCount <- readIORef frameCountRef
            modifyIORef' frameCountRef (+1)
            when (frameCount == 0) $ do
              let (ex,ey,ez) = camPos cam
              putStrLn $ "Camera pos: (" ++ show ex ++ ", " ++ show ey ++ ", " ++ show ez ++ ")"
              putStrLn $ "Camera yaw: " ++ show (camYaw cam) ++ " pitch: " ++ show (camPitch cam)
              putStrLn $ "View matrix: " ++ show (take 4 (cpViewMatrix camParams))
                      ++ " ... " ++ show (drop 12 (cpViewMatrix camParams))
              putStrLn $ "Proj matrix: " ++ show (take 4 (cpProjMatrix camParams))
              putStrLn $ "Window: " ++ show winW ++ "x" ++ show winH
              hFlush stdout

            -- Begin frame
            rendererPrepareFrame
            rendererBeginFrame
            rendererClearDraws

            -- Set camera
            alloca $ \camPtr -> do
              poke camPtr camParams
              rendererSetCamera camPtr

            -- Set environment
            alloca $ \envPtr -> do
              poke envPtr $ EnvironmentParams
                (0.5, 1.0, 0.3)    -- sun direction
                (3.0, 2.8, 2.5)    -- sun color
                0.3                 -- ambient intensity
              rendererSetEnvironment envPtr

            -- Set sky params (required for atmospheric rendering)
            alloca $ \skyPtr -> do
              poke skyPtr $ SkyParams
                (0.5, 1.0, 0.3)       -- sunDirection
                (-0.5, -0.3, 0.2)     -- moonDirection
                (3.0, 2.8, 2.5)       -- sunlightColor
                (0.15, 0.18, 0.25)    -- ambientColor
                (0.22, 0.38, 0.72)    -- blueDensity
                (0.5, 0.6, 0.78)      -- blueHorizon
                0.7                    -- hazeDensity
                0.19                   -- hazeHorizon
                (0.9, 0.9, 0.9)       -- cloudColor
                0.3                    -- cloudShadow
                0.42                   -- cloudScale
                1.0                    -- sunScale
                1.0                    -- gamma
                (5.0, 0.001, -0.48)   -- glow
                1.6                    -- maxY
                1.0                    -- densityMultiplier
                1.0                    -- distanceMultiplier
                0.5                    -- moonBrightness
                0.0                    -- starBrightness
                0.5                    -- cloudDensity
                1.0                    -- moonScale
                nullUUID               -- custom sun texture
                nullUUID               -- custom moon texture
              rendererSetSkyParams skyPtr

            -- Set lights (1 directional sun)
            alloca $ \lightPtr -> do
              poke lightPtr $ LightData
                LightDirectional
                (0.5, 1.0, 0.3)    -- direction
                (0, 0, 0)          -- position (unused for directional)
                (3.0, 2.8, 2.5)    -- color
                1.0                -- intensity
                0                  -- radius (unused for directional)
                0 0 (-2) (0, -1, 0) -- falloff, ambiance, coneCos (omni), axis: unused for directional
              rendererSetLights lightPtr 1

            -- Submit cube draw (at origin)
            alloca $ \dcPtr -> do
              poke dcPtr $ defaultDrawCommand
                { dcVertexBuffer = cubeVB
                , dcIndexBuffer  = cubeIB
                , dcIndexCount   = fromIntegral (length cubeIndices)
                , dcMaterial     = cubeMat
                , dcModelMatrix  = mat4Identity
                , dcWorldRadius  = 1.0
                , dcRenderLayer  = RenderOpaque
                }
              rendererSubmitDraws dcPtr 1

            -- Submit ground draw
            alloca $ \dcPtr -> do
              poke dcPtr $ defaultDrawCommand
                { dcVertexBuffer = groundVB
                , dcIndexBuffer  = groundIB
                , dcIndexCount   = fromIntegral (length groundIdxs)
                , dcMaterial     = groundMat
                , dcModelMatrix  = mat4Identity
                , dcWorldRadius  = 15.0
                , dcRenderLayer  = RenderOpaque
                }
              rendererSubmitDraws dcPtr 1

            -- End frame
            rendererEndFrame

            frameLoop

    frameLoop

    -- Cleanup
    putStrLn "Shutting down..."
    rendererDestroyMaterial cubeMat
    rendererDestroyMaterial groundMat
    rendererDestroyBuffer cubeVB
    rendererDestroyBuffer cubeIB
    rendererDestroyBuffer groundVB
    rendererDestroyBuffer groundIB
    rendererShutdown
    destroyWindow hwnd
    withWideString "OpenGirlCubeDemo" $ \classNameW2 ->
      unregisterClass classNameW2 hInst
    putStrLn "Done."

-- | Drain all pending messages.
pumpMessages :: IORef Bool -> IO ()
pumpMessages runningRef =
  alloca $ \msgPtr -> do
    let go = do
          got <- peekMessage msgPtr
          when got $ do
            m <- peek msgPtr
            when (msgMessage m == WM_QUIT) $
              writeIORef runningRef False
            translateMessage msgPtr
            dispatchMessage msgPtr
            go
    go

