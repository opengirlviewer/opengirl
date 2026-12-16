{-# LANGUAGE BangPatterns #-}
module Viewer.IndoorVolumes (prepareIndoorVolumes, publishIndoorLamps, IndoorLamp(..)) where
-- [INDOOR] GAP row e (L0 + L1+S). Authored BOX reflection probes (ExtraParam 0x90, flag 0x01) are
-- used ONLY as "indoor" volumes: no capture, no probe slot, independent of OPENGIRL_LOCAL_PROBES.
-- Inside a box the lighting/forward passes give the legacy sky hemisphere k_hemi (0) and every
-- sky-cube term k_sky (only where no local probe was picked). Outside every box nothing changes.
-- Default ON; opt-out OPENGIRL_INDOOR_VOLUMES=0 (never sends; the engine keeps n = 0).
-- k_sky: OPENGIRL_INDOOR_SKY_K in [0,1], default 0 (legs S4-HZ: stone light order PASS and the child-PBR
-- floor loses its sky-cube teal only at 0; a look value for the owner's eye).
-- PIN_RENDER: hs-render, before rendererEndFrame. CHANGE-DRIVEN: it gathers only when the reflection
-- publication (readReflectionMutation) or the scene content generation moved since its last complete
-- gather, and sends only when the packed list changes. (A box probe moved by a terse-only update is
-- picked up at the next content change; authored box probes are static prims.)
--
-- [INDOOR] E1 (lane-WATER 2026-12-06; Envy ruling ENVY_RULING_INDOOR_FILL_9f35fa.md): the inside test
-- |dot(p - c, axis)| <= half had no tolerance, so a floor coplanar with a box face split inside/outside
-- per pixel (+-2 float32 ulps) and shimmered under a moving camera. E1 adds eps to every half extent AT
-- PACK, so the deferred and forward passes test the same box. eps = 4 float32 ulps of the largest
-- coordinate the box reaches, never below the region's 256 m: 4 x 2^-15 = 1.2207e-4 m in-region, inside
-- the measured plateau [1e-5, 1e-2] m. No flag: it is a correctness fix.
--
-- [INDOOR-FILL] F2 (same ruling, ADDENDUM 2 "keep F2 small"): a uniform one-bounce fill per box from the
-- prim lamps INSIDE it, every term scene data, in the shader's own units (legacy diffuse = albedo x light):
--   fill = rho x SUM_lamps colour x intensity x g(falloff) x INT_6 faces w^2 x wrap(cos) x cone dA / A_box
-- with w, wrap, cone the shader's provisional law (local_light.glsl, lighting.frag WRAP).
-- rho = 1: the R1 bound (TE colour; textured faces carry white TE), with no reflector gather in r1, so
-- the fill is BIASED BRIGHT (an upper bound on one bounce). Emissive faces are not in r1 (biased dark).
-- Avatar-rooted lamps are not in it (they move every frame). The shaders add albedo x fill to the flat
-- ambient inside the box, after the k_hemi multiply. Each (box, lamp) integral is cached, so a change
-- recomputes only the new pairs. Default ON; opt-out OPENGIRL_INDOOR_FILL=0 (packs fill 0). Off under
-- OPENGIRL_LOCAL_LIGHT_LAW=legacy (the integral is the law's, [LAW 2026-12-07]).

import qualified Data.Map.Strict as M
import Data.Bits ((.&.))
import Data.IORef
import Data.List (foldl')
import Data.Word (Word32, Word64)
import Control.Monad (foldM, guard, when)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr)
import Numeric (showFFloat, showEFloat)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import Linear (V3(..), transpose, dot, quadrance, (^*), (^+^), (^-^))
import TransformModel (Pos(..), slToEngine, quatToMatrix, normalizeRot)
import Viewer.ReflectionPublication
import Viewer.ParticleParent (resolveParticleParent)
import Viewer.SceneTypes
import Viewer.SceneFFI (sceneGetObject, sceneGetGeneration, cToSceneObject)
import LLMessage.ReflectionProbe90

-- n boxes x 20 floats: centre.xyz,0 then 3 x (unit engine axis.xyz, half extent + E1 eps), then fill.rgb,0.
-- (engine\reflection_selection.h IndoorFloats; shaders\reflection_probe.glsl IndoorBox.)
foreign import ccall "renderer_set_indoor_boxes"
  c_renderer_set_indoor_boxes :: Word32 -> Ptr Float -> Float -> Float -> IO ()

-- One static prim lamp, engine space, as the light pack sends it (OpenGirl.hs light block).
data IndoorLamp = IndoorLamp
  { ilPos     :: !(Float, Float, Float)
  , ilColour  :: !(Float, Float, Float)
  , ilIntens  :: !Float
  , ilRadius  :: !Float
  , ilFalloff :: !Float
  , ilCone    :: !Float                   -- cos(FOV/2); -2 = omni (OpenGirl.hs projector default)
  , ilAxis    :: !(Float, Float, Float)  -- projector emission axis, engine space
  } deriving (Eq, Ord, Show)

{-# NOINLINE volumesEnabled #-}
volumesEnabled :: Bool
volumesEnabled = unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_INDOOR_VOLUMES")

{-# NOINLINE skyK #-}
skyK :: Float
skyK = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_INDOOR_SKY_K"
  pure $ case v >>= readMaybe of
    Just k | k >= 0 && k <= 1 -> k
    _ -> 0

hemiK :: Float
hemiK = 0

maxBoxes :: Int
maxBoxes = 16

{-# NOINLINE fillEnabled #-}
fillEnabled :: Bool
fillEnabled = unsafePerformIO $ do
  off <- (== Just "0") <$> lookupEnv "OPENGIRL_INDOOR_FILL"
  law <- lookupEnv "OPENGIRL_LOCAL_LIGHT_LAW"
  pure (not off && law /= Just "legacy")

{-# NOINLINE falloffGainOn #-}
falloffGainOn :: Bool
falloffGainOn = unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_LLAW_FALLOFF")

-- A COPY of our pack's falloff gain (engine\vk_engine.cpp kFalloffAt / kFalloffGain, r4 :16040-16041,
-- M7a 2026-11-11), same arithmetic order. The [INDOOR] line prints it beside the engine's [LLAW-FALLOFF]
-- line, so a drift between the two copies shows in every stdout.
kFalloffAt, kFalloffGain :: [Float]
kFalloffAt = [0.0, 0.5, 1.0, 2.0]
kFalloffGain = [2.251, 1.439, 1.0, 0.562]

falloffGain :: Float -> Float
falloffGain f0
  | not falloffGainOn = 1
  | otherwise = seg (zip (zip kFalloffAt (tail kFalloffAt)) (zip kFalloffGain (tail kFalloffGain)))
 where
  f = min (max f0 0) 2
  seg (((a, b), (ga, gb)) : rest)
    | f <= b = let t = (f - a) / (b - a) in ga + t * (gb - ga)
    | otherwise = seg rest
  seg [] = last kFalloffGain

-- [LAW 2026-12-07] COPIES of the local-light law constants (engine\shaders\local_light.glsl SL_LAW_XC /
-- SL_LAW_K / SL_LAW_S; lane-WATER law paper 071bccd0, M7e verdict ac09b838). Same literals: a reader checks.
-- F(x) = (1 - x / lawXC)^2 for x < lawXC else 0 (x = d / r); G(c) = (c + lawK) / (1 + lawK); S = lawS.
lawXC :: Float
lawXC = 1.490

lawK :: Float
lawK = 0.010

lawS :: Float
lawS = 0.7407

-- Midpoint samples per face axis, over the face clipped to the lamp's reach square: cell <= r/8.
faceSamples :: Int
faceSamples = 16

{-# NOINLINE lampsRef #-}
lampsRef :: IORef [IndoorLamp]
lampsRef = unsafePerformIO (newIORef [])

-- PIN_RENDER, the light pack's node (OpenGirl.hs light block): stores a LAZY list. Only
-- prepareIndoorVolumes forces it, on the same thread, and only when its change gate opens.
{-# INLINE publishIndoorLamps #-}
publishIndoorLamps :: [IndoorLamp] -> IO ()
publishIndoorLamps = writeIORef lampsRef

{-# NOINLINE lastSent #-}
lastSent :: IORef (Maybe [Float])
lastSent = unsafePerformIO (newIORef Nothing)

-- The (publication barrier, content generation) of the last complete (untorn) gather.
{-# NOINLINE lastGathered #-}
lastGathered :: IORef (Maybe ((Integer, Int), Word64))
lastGathered = unsafePerformIO (newIORef Nothing)

-- (raw box, lamp) -> that lamp's face integral. Rebuilt from the live pairs on every gather, so it never
-- holds more than the current pairs.
{-# NOINLINE integralCache #-}
integralCache :: IORef (M.Map ([Float], IndoorLamp) Float)
integralCache = unsafePerformIO (newIORef M.empty)

{-# INLINE prepareIndoorVolumes #-}
prepareIndoorVolumes :: IO ()
prepareIndoorVolumes = when volumesEnabled $ do
  barrier <- readReflectionMutation
  before <- sceneGetGeneration
  seen <- readIORef lastGathered
  -- Change-driven (Envy ruling FD227F5A item 1): nothing moved since the last complete gather -> return at once.
  when (seen /= Just (barrier, before)) $ do
    snapshot <- readReflectionPublication
    let boxes = [e | e <- M.elems (probeSources snapshot), probeFlags (reflectionParams e) .&. 1 /= 0]
    objects <- foldM (\m e -> gather (64 :: Int) (reflectionLocalID e) m) M.empty boxes
    after <- sceneGetGeneration
    barrierAfter <- readReflectionMutation
    -- A torn gather keeps last frame's list and retries next frame (same rule as ReflectionFrame.hs:71-74).
    when (barrier == barrierAfter && snd barrier == 0 && before == after) $ do
      writeIORef lastGathered (Just (barrier, before))
      let raws = take maxBoxes [(reflectionLocalID e, b) | e <- boxes, Just b <- [boxOf objects e]]
      lamps <- if fillEnabled then readIORef lampsRef else pure []
      cache <- readIORef integralCache
      let (packed, cache') = indoorFill cache lamps raws
          flat = concat [ b | (_, _, _, _, b) <- packed ]
      writeIORef integralCache $! cache'
      prev <- readIORef lastSent
      when (prev /= Just flat) $ do
        writeIORef lastSent (Just flat)
        putStrLn ("[INDOOR] boxes=" ++ show (length packed) ++ " of " ++ show (length boxes)
                  ++ " kSky=" ++ show skyK ++ " kHemi=" ++ show hemiK
                  ++ " fill=" ++ (if fillEnabled then "on rho=1(R1-bound) gain=" ++ gains else "off")
                  ++ " lamps=" ++ show (length lamps)
                  ++ " bad=" ++ show (length (filter (not . lampFinite) lamps)))
        -- One line per sent box (on change only): SL centre + half extents, to check the axes against the census;
        -- E1's eps, the F2 fill and its lamp count.
        mapM_ (\(i, (lid, b, nL, (fr, fg, fb), packedB)) -> putStrLn ("[INDOOR] box" ++ show (i :: Int) ++ " lid=" ++ show lid
                  ++ " sl=" ++ triple (negate (b !! 2)) (negate (b !! 0)) (b !! 1) ++ " half=" ++ triple (b !! 7) (b !! 11) (b !! 15)
                  ++ " eps=" ++ showEFloat (Just 4) (packedB !! 7 - b !! 7) ""
                  ++ " fill=" ++ tripleE fr fg fb ++ " lamps=" ++ show nL))
              (zip [0 ..] packed)
        withArray (if null flat then [0] else flat) $ \p ->
          c_renderer_set_indoor_boxes (fromIntegral (length packed)) p skyK hemiK
 where
  triple x y z = "(" ++ f2 x ++ "," ++ f2 y ++ "," ++ f2 z ++ ")"
  tripleE x y z = "(" ++ e4 x ++ "," ++ e4 y ++ "," ++ e4 z ++ ")"
  f2 v = showFFloat (Just 2) v ""
  e4 v = showEFloat (Just 4) v ""
  gains = "(" ++ concatMap (\g -> showFFloat (Just 3) g ",") (init kFalloffGain) ++ showFFloat (Just 3) (last kFalloffGain) ")"
          ++ (if falloffGainOn then "" else "x0")
  gather fuel lid objects
   | lid == 0 || fuel <= 0 || M.member lid objects = pure objects
   | otherwise = do
      found <- sceneGetObject lid
      case found of
       Nothing -> pure objects
       Just c -> let o = cToSceneObject c in gather (fuel - 1) (soParentID o) (M.insert lid o objects)

-- Box = the probe prim's own box: centre, rotation, full scale (any non-uniform scale > 0).
-- Axes are the SL rotation's columns remapped (a,b,c) -> (-b,c,-a), as buildModelMatrix
-- (TransformModel.hs) does for every prim. RAW: 16 floats, no eps (E1 is added by packBox).
boxOf :: M.Map Word32 SceneObject -> PublishedReflection -> Maybe [Float]
boxOf objects e = do
  o <- M.lookup (reflectionLocalID e) objects
  guard (soFullID o == reflectionUUID e)
  (pos, rot) <- resolveParticleParent objects o
  let scales = [soScaleX o, soScaleY o, soScaleZ o]
  guard (all (\x -> finite x && x > 0) scales)
  let Pos (V3 cx cy cz) = slToEngine pos
  guard (all finite [cx, cy, cz])
  let V3 c0 c1 c2 = transpose (quatToMatrix (normalizeRot rot))
      axis (V3 a b c) s = [-b, c, -a, s / 2]
      out = [cx, cy, cz, 0] ++ concat (zipWith axis [c0, c1, c2] scales)
  guard (all finite out)
  pure out

finite :: Float -> Bool
finite x = not (isNaN x || isInfinite x)

boxCentre :: [Float] -> V3 Float
boxCentre b = V3 (b !! 0) (b !! 1) (b !! 2)

boxAxis :: [Float] -> Int -> V3 Float
boxAxis b j = V3 (b !! (4 + 4 * j)) (b !! (5 + 4 * j)) (b !! (6 + 4 * j))

boxHalf :: [Float] -> Int -> Float
boxHalf b j = b !! (7 + 4 * j)

-- E1: 4 float32 ulps of the largest |engine coordinate| the box reaches, never below the region's 256 m.
-- ulp(x) = 2^(exponent x - 24) for a Float (x = m 2^e, m in [0.5, 1)); 256 -> 2^-15.
boxEps :: [Float] -> Float
boxEps b = 4 * 2 ^^ (exponent reach - 24)
 where
  V3 cx cy cz = boxCentre b
  ext k = sum [ abs (comp k (boxAxis b j)) * boxHalf b j | j <- [0, 1, 2] ]
  comp k (V3 x y z) = [x, y, z] !! k
  reach = maximum [256, abs cx + ext 0, abs cy + ext 1, abs cz + ext 2]

packBox :: [Float] -> Float -> (Float, Float, Float) -> [Float]
packBox b eps (fr, fg, fb) =
  take 4 b ++ concat [ [ax, ay, az, h + eps] | j <- [0, 1, 2], let V3 ax ay az = boxAxis b j, let h = boxHalf b j ]
  ++ [fr, fg, fb, 0]

-- Same test as the shader (reflection_probe.glsl indoorBoxIndex), with E1's eps.
lampInside :: [Float] -> Float -> IndoorLamp -> Bool
lampInside b eps l =
  let (x, y, z) = ilPos l
      d = V3 x y z ^-^ boxCentre b
  in lampFinite l && ilRadius l > 0
     && and [ abs (dot d (boxAxis b j)) <= boxHalf b j + eps | j <- [0, 1, 2] ]

-- [LAND READ 2026-12-09] Every lamp field the fill reads must be finite: the wire falloff is a raw F32 and the
-- axis comes from the rotation, and a NaN inside a Map key is never found again (compare NaN NaN = GT). A lamp
-- that fails is skipped; the [INDOOR] line counts it as bad=.
lampFinite :: IndoorLamp -> Bool
lampFinite l =
  let (x, y, z) = ilPos l
      (cr, cg, cb) = ilColour l
      (ax, ay, az) = ilAxis l
  in all finite [x, y, z, cr, cg, cb, ilIntens l, ilRadius l, ilFalloff l, ilCone l, ax, ay, az]

-- The F2 pass for every sent box, pure: each box carries its (lamp, integral) list straight from the cache
-- (findWithDefault, no partial lookup), and the new cache is built from those same lists.
{-# INLINE indoorFill #-}
indoorFill :: M.Map ([Float], IndoorLamp) Float -> [IndoorLamp] -> [(k, [Float])]
           -> ([(k, [Float], Int, (Float, Float, Float), [Float])], M.Map ([Float], IndoorLamp) Float)
indoorFill cache lamps raws = (packed, cache')
 where
  withInts = [ (lid, raw, eps, [ (l, M.findWithDefault (lampIntegral raw l) (raw, l) cache)
                              | l <- lamps, lampInside raw eps l ])
             | (lid, raw) <- raws, let eps = boxEps raw ]
  cache' = M.fromList [ ((raw, l), v) | (_, raw, _, ls) <- withInts, (l, v) <- ls ]
  packed = [ (lid, raw, length ls, fill, packBox raw eps fill)
           | (lid, raw, eps, ls) <- withInts, let fill = boxFill raw ls ]

-- fill = rho x SUM colour x intensity x g(falloff) x INT / A_box, rho = 1 (R1 bound).
boxFill :: [Float] -> [(IndoorLamp, Float)] -> (Float, Float, Float)
boxFill b ls = (s * fr, s * fg, s * fb)
 where
  [h0, h1, h2] = map (boxHalf b) [0, 1, 2]
  area = 8 * (h0 * h1 + h1 * h2 + h0 * h2)
  s = if area > 0 then 1 / area else 0
  (fr, fg, fb) = foldl' add (0, 0, 0) ls
  add (!r, !g, !bl) (l, integral) =
    let (cr, cg, cb) = ilColour l
        flux = ilIntens l * falloffGain (ilFalloff l) * integral
    in (r + cr * flux, g + cg * flux, bl + cb * flux)

-- INT over the box's 6 faces of F x S G(cos) x cone dA for one lamp inside it (engine space).
-- [LAW 2026-12-07] F = clamp(1 - d / (lawXC r))^2 (local_light.glsl slLawAttenuation); S G = lawS x
-- clamp((cos + lawK) / (1 + lawK)) (slLawDiffuse); cone = 1 inside the projector cone (hard edge; the
-- shader's 2 % edge band is dropped). cos is taken against the face's INWARD normal. Midpoint rule over
-- the face clipped to the lamp's reach square (half-side lawXC r), faceSamples^2 points per face.
lampIntegral :: [Float] -> IndoorLamp -> Float
lampIntegral b l = sum [ face j s | j <- [0, 1, 2], s <- [-1, 1] ]
 where
  (lx, ly, lz) = ilPos l
  p = V3 lx ly lz
  r = lawXC * ilRadius l   -- the law's reach
  (ax, ay, az) = ilAxis l
  coneAxis = V3 ax ay az
  omni = ilCone l < -1.5
  n = faceSamples
  face j s =
    let [k, m] = [ i | i <- [0, 1, 2], i /= j ]
        u = boxAxis b k
        v = boxAxis b m
        hu = boxHalf b k
        hv = boxHalf b m
        fc = boxCentre b ^+^ boxAxis b j ^* (s * boxHalf b j)
        nrm = boxAxis b j ^* negate s
        pl = p ^-^ fc
        pu = dot pl u
        pv = dot pl v
        u0 = max (-hu) (pu - r)
        u1 = min hu (pu + r)
        v0 = max (-hv) (pv - r)
        v1 = min hv (pv + r)
        du = (u1 - u0) / fromIntegral n
        dv = (v1 - v0) / fromIntegral n
    in if abs (dot pl nrm) >= r || u1 <= u0 || v1 <= v0 then 0
       else du * dv * foldl' (+) 0
              [ integrand (fc ^+^ u ^* x ^+^ v ^* y) nrm
              | iu <- [0 .. n - 1], let x = u0 + (fromIntegral iu + 0.5) * du
              , iv <- [0 .. n - 1], let y = v0 + (fromIntegral iv + 0.5) * dv ]
  integrand q nrm =
    let lv = p ^-^ q
        d2 = quadrance lv
        d = sqrt d2
        f = clamp01 (1 - d / r)   -- r is already lawXC x the authored radius
        cosT = if d > 0 then dot nrm lv / d else 1
        diffT = lawS * clamp01 ((cosT + lawK) / (1 + lawK))
        cone | omni = 1
             | d > 0 && negate (dot lv coneAxis) / d >= ilCone l = 1
             | otherwise = 0
    in f * f * diffT * cone
  clamp01 x = min 1 (max 0 x)
