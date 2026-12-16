-- | Quick diagnostic: dump tessellator vertex bounds for CIRCLE path prims.
module Main where

import qualified OpenGirl.Env
import Viewer.Volume (generateVolume, VolumeMesh(..), dequantizeParams)
import Viewer.SceneTypes (VolumeParams(..))
import Renderer.Types (PBRVertex(..))

testOne :: String -> VolumeParams -> IO ()
testOne name vp = do
  let mesh = generateVolume vp 1
      vs = vmVertices mesh
      is = vmIndices mesh
      fr = vmFaceRanges mesh
      positions = map pvPos vs
      xs = map (\(x,_,_)->x) positions
      ys = map (\(_,y,_)->y) positions
      zs = map (\(_,_,z)->z) positions
      maxIdx = if null is then 0 else fromIntegral (maximum is) :: Int
  putStrLn $ name ++ ":"
  putStrLn $ "  verts=" ++ show (length vs) ++ " indices=" ++ show (length is)
    ++ " faces=" ++ show (length fr) ++ " maxIdx=" ++ show maxIdx
  if null vs
    then putStrLn "  NO VERTICES"
    else do
      putStrLn $ "  X: [" ++ show (minimum xs) ++ " .. " ++ show (maximum xs) ++ "]"
      putStrLn $ "  Y: [" ++ show (minimum ys) ++ " .. " ++ show (maximum ys) ++ "]"
      putStrLn $ "  Z: [" ++ show (minimum zs) ++ " .. " ++ show (maximum zs) ++ "]"
      putStrLn $ "  faces: " ++ show fr
      putStrLn $ "  first 3 verts: " ++ show (take 3 positions)
      putStrLn $ "  last 3 verts:  " ++ show (take 3 (reverse positions))

-- Trace circle path points
traceCirclePath :: String -> VolumeParams -> IO ()
traceCirclePath name vp = do
  let dp = dequantizeParams vp
      mesh = generateVolume vp 1
      vs = vmVertices mesh
      -- Show first ring (profile points at path step 0)
      prof = take 7 (map pvPos vs)
  putStrLn $ name ++ " first ring positions:"
  mapM_ (\(i,p) -> putStrLn $ "  s=" ++ show i ++ ": " ++ show p) (zip [0::Int ..] prof)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  putStrLn "=== Volume Tessellator Diagnostic ==="

  -- Sphere: HALF_CIRCLE + CIRCLE, default SL params
  -- vpPathScaleX=100 -> dpPathScaleX=1.0, vpPathScaleY=100 -> dpPathScaleY=1.0
  let sphereVP = VolumeParams 0x20 5 0 0 100 100 0 0 0 0 0 0 0 0 0 0 0 0
  testOne "sphere (default)" sphereVP

  -- Show ALL sphere vertices for comparison with oracle
  putStrLn "sphere ALL vertices:"
  let smesh = generateVolume sphereVP 1
      svs = vmVertices smesh
  mapM_ (\(i,v) -> putStrLn $ "  v" ++ show i ++ ": " ++ show (pvPos v)) (zip [0::Int ..] svs)

  -- Torus: CIRCLE + CIRCLE, default SL torus
  -- vpPathScaleX=100 -> dpPathScaleX=1.0, vpPathScaleY=150 -> dpPathScaleY=0.5
  let torusVP = VolumeParams 0x20 0 0 0 100 150 0 0 0 0 0 0 0 0 0 0 0 0
  testOne "torus (default, scaleY=0.5)" torusVP

  -- Show ALL torus vertices
  putStrLn "torus ALL vertices:"
  let tmesh = generateVolume torusVP 1
      tvs = vmVertices tmesh
  mapM_ (\(i,v) -> putStrLn $ "  v" ++ show i ++ ": " ++ show (pvPos v)) (zip [0::Int ..] tvs)

  -- Tube: SQUARE + CIRCLE
  testOne "tube (default, scaleY=0.5)" $
    VolumeParams 0x20 1 0 0 100 150 0 0 0 0 0 0 0 0 0 0 0 0

  -- Ring: EQUILATERAL + CIRCLE
  testOne "ring (default, scaleY=0.5)" $
    VolumeParams 0x20 3 0 0 100 150 0 0 0 0 0 0 0 0 0 0 0 0

  -- Sphere with wire scaleX=0 (hole_x=2.0) — extreme but valid
  testOne "sphere (scaleX=2.0)" $
    VolumeParams 0x20 5 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0

  -- Torus scaleY=0.1 -> vpPathScaleY = 200-10 = 190
  testOne "torus (scaleY=0.1)" $
    VolumeParams 0x20 0 0 0 100 190 0 0 0 0 0 0 0 0 0 0 0 0

  putStrLn ""
  traceCirclePath "torus-trace" $
    VolumeParams 0x20 0 0 0 100 150 0 0 0 0 0 0 0 0 0 0 0 0
