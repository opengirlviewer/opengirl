-- | particle-wire-selftest — QuickCheck of the TestVenue grate-fog wire rules (lane-GRATE 2026-11-04,
-- LocalDir\grate\GRATE-PLAN.md P0(c)/(d); Envy [da7044] READ OK).
--
-- MODEL. Six static grate sources, the fog decoded from both TestVenue captures (USE_NEW_ANGLE, ANGLE_CONE, life 5 s,
-- 2 per 25/256 s). A fake engine counts wire creates/destroys; every handle stays live. A random run of prepared
-- frames, each stable or unstable (an unstable frame = a scene/publication write landed while it was prepared:
-- live only, the consumer thread). Every run starts with a stable frame.
--
-- PROPERTIES.
--   KEEP     (C4) with the production frame driver ('reconcileFrame'), any run creates each grate wire exactly once
--            and destroys none: unstable frames change nothing.
--   REASON   (C3) 'particleRowReason' says SpriteNotPublished exactly when the sprite is the ONLY fault, so the
--            sprite requester fetches nothing for sources that could not draw anyway; simulation beats sprite.
--   ADMIT    (C1/C2) supportedWire takes the grate system, keeps DROP/EXPLODE with flags 0, refuses OBJ_REL,
--            pattern 4 (2D ANGLE) and 16 (ANGLE_CONE_EMPTY).
--   POSE     enginePose is unit, maps SL (w,x,y,z) to (w,-y,z,-x) normalized, and degenerate input to identity.
--   LAYOUT   withWire writes version 2 and the pose at 164..176, zeros 180..191 (engine particle_wire.h v2).
--   ROTATE   (E) a DROP (1) / EXPLODE (2) source at a fixed position whose parent only rotates, frame after
--            frame in one publication, keeps its wire: created once, destroyed never (mkWire = production).
--   CONE     (E) mkWire keeps the pose for ANGLE_CONE (8) only, identity for 1/2; a re-aimed pattern-8 source
--            is still a moving source (destroy, Left 2), the wire v2 law, unchanged by E.
-- NEGATIVE CONTROLS. master's driver (an unstable frame reconciles its all-unavailable, i.e. EMPTY, desired set)
-- must FAIL KEEP. The raw pose for every pattern (Fix A before E) must FAIL ROTATE. Exit 0 only when every
-- property passes and both controls are caught.
module Main (main) where

import qualified OpenGirl.Env
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Control.Monad (foldM, forM, unless)
import Data.Int (Int32)
import Data.IORef
import Data.Word
import Foreign.Storable (peekByteOff)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import LLCommon.UUID (LLUUID(..), nullUUID)
import LLMessage.PartData
import Renderer.ParticleWire
import Viewer.ParticleWireLedger

uuidN :: Word8 -> LLUUID
uuidN n = LLUUID (B.pack (n : replicate 15 7))

sprite :: LLUUID
sprite = LLUUID (B.pack [0xb1,0xa7,0xc8,0xc7,0x2a,0x56,0x42,0x16,0xc0,0xac,0x5a,0x4c,0xac,0xc7,0xa8,0x37])

grateSys :: PartSysData
grateSys = defaultPartSysData
  { psFlags = 2, psPattern = 8, psInnerAngle = 6.1875, psOuterAngle = 0.0625
  , psBurstRate = 25/256, psBurstPartCount = 2, psBurstRadius = 0.25
  , psBurstSpeedMin = 0.0078125, psBurstSpeedMax = 0.02734375, psPartAccelZ = 0.078125
  , psPartImageID = sprite, psTargetUUID = nullUUID
  , psPartData = defaultPartData
      { pdFlags = 3, pdMaxAge = 5, pdStartColorR = 1, pdStartColorG = 1, pdStartColorB = 1, pdStartColorA = 0.5
      , pdEndColorR = 1, pdEndColorG = 1, pdEndColorB = 1, pdEndColorA = 0
      , pdStartScaleX = 1, pdStartScaleY = 0.25, pdEndScaleX = 0.5, pdEndScaleY = 1
      , pdBlendFuncSrc = 7, pdBlendFuncDst = 9 } }

-- The six grates (local ids, x positions from the 10-21 decode; engine-world values are irrelevant here).
grates :: M.Map Word32 WireKey
grates = M.fromList
  [ (lid, WireKey 0 (fromIntegral i) (Wire (uuidN (fromIntegral i)) 77 (x, 2002.8, 0) (enginePose (0.5,0.5,0.5,0.5)) grateSys))
  | (i, lid, x) <- zip3 [1 :: Int ..] [13016,14744,14775,14686,15307,14706] [63.3,63.3,63.3,63.3,38.8,84.2] ]

data Engine = Engine { eCreates :: !Int, eDestroys :: !Int, eNext :: !Word64 }

type Ops = (Wire -> IO (Either Int32 Word64), Word64 -> IO Int32, Word64 -> IO Int32)

fakeOps :: IORef Engine -> Ops
fakeOps ref = (create, destroy, status)
  where
    create _ = atomicModifyIORef' ref (\e -> (e { eCreates = eCreates e + 1, eNext = eNext e + 1 }, Right (eNext e)))
    destroy _ = atomicModifyIORef' ref (\e -> (e { eDestroys = eDestroys e + 1 }, 0))
    status _ = pure 0

type Driver = Ops -> Bool -> M.Map Word32 WireKey -> WireLedger -> IO WireLedger

-- What ParticleFrame calls now.
productionDriver :: Driver
productionDriver (c, d, s) stable desired prior = reconcileFrame stable c d s 0 desired prior (\_ -> pure ())

-- master ea7eade65: every frame reconciles; an unstable frame's rows are all unavailable, so desired is empty.
masterDriver :: Driver
masterDriver (c, d, s) stable desired prior =
  reconcileWires c d s 0 (if stable then desired else M.empty) prior (\_ -> pure ())

runFrames :: Driver -> [Bool] -> IO Engine
runFrames drv flags = do
  ref <- newIORef (Engine 0 0 1)
  _ <- foldM (\l st -> drv (fakeOps ref) st grates l) (emptyLedger 0) flags
  readIORef ref

prop_keep :: Driver -> [Bool] -> Property
prop_keep drv rest = ioProperty $ do
  e <- runFrames drv (True : rest)
  pure $ counterexample ("creates=" ++ show (eCreates e) ++ " destroys=" ++ show (eDestroys e))
       (eCreates e == M.size grates && eDestroys e == 0)

prop_reason :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool
prop_reason matching posed supported texNull resident =
  let tex = if texNull then nullUUID else sprite
      why = particleRowReason matching posed supported tex (if resident then 5 else 0)
  in (why == "SpriteNotPublished") == (matching && posed && supported && not texNull && not resident)
     && (why == "") == (matching && posed && supported && not texNull && resident)

prop_pose :: Float -> Float -> Float -> Float -> Property
prop_pose w x y z =
  let n = sqrt (w*w + x*x + y*y + z*z)
      (a, b, c, d) = enginePose (w, x, y, z)
      close p q = abs (p - q) < 1e-5
  in (n > 1e-3 && n < 1e6) ==> close (a*a + b*b + c*c + d*d) 1
                  && close a (w/n) && close b (negate y/n) && close c (z/n) && close d (negate x/n)

-- E: what builds a source's Wire. Production = mkWire; the control = the raw pose for every pattern.
type Build = LLUUID -> Word64 -> (Float,Float,Float) -> (Float,Float,Float,Float) -> PartSysData -> Wire

rawBuild :: Build
rawBuild = Wire

-- One source of pattern p at a fixed position, one publication (epoch 0, revision 1); each stable frame its
-- parent has the next SL rotation. Returns the fake engine's counts and the ledger's entry results.
rotateRun :: Build -> Word8 -> [(Float,Float,Float,Float)] -> IO (Engine, [Either Int32 Word64])
rotateRun build p rots = do
  ref <- newIORef (Engine 0 0 1)
  let key r = M.singleton 13016
        (WireKey 0 1 (build (uuidN 1) 77 (63.3, 2002.8, 0) (enginePose r) grateSys { psPattern = p }))
  WireLedger _ es _ <- foldM (\l r -> productionDriver (fakeOps ref) True (key r) l) (emptyLedger 0) rots
  e <- readIORef ref
  pure (e, [res | WireEntry _ res <- M.elems es])

prop_rotate :: Build -> Bool -> NonEmptyList (Float,Float,Float,Float) -> Property
prop_rotate build explode (NonEmpty rots) = ioProperty $ do
  (e, res) <- rotateRun build (if explode then 2 else 1) rots
  let kept = case res of [Right _] -> True; _ -> False
  pure $ counterexample ("creates=" ++ show (eCreates e) ++ " destroys=" ++ show (eDestroys e) ++ " entries=" ++ show res)
       (eCreates e == 1 && eDestroys e == 0 && kept)

quiet :: Testable p => p -> IO Bool
quiet p = isSuccess <$> quickCheckWithResult stdArgs { chatty = False, maxSuccess = 500 } p

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  keepOk <- quiet (prop_keep productionDriver)
  -- The control: master's driver must be CAUGHT on some run with an unstable frame between stable ones.
  masterOk <- quiet (prop_keep masterDriver)
  e3 <- runFrames masterDriver [True, False, True]
  reasonOk <- quiet prop_reason
  poseOk <- quiet prop_pose
  let flags f = supportedWire grateSys { psFlags = f }
      pat p = supportedWire grateSys { psPattern = p }
      admitOk = and [ supportedWire grateSys, flags 0, not (flags 1), not (flags 3), pat 1, pat 2
                    , not (pat 4), not (pat 16)
                    , particleRowReason True True False sprite 0 == "UnsupportedSimulation" ]
      degenOk = enginePose (0,0,0,0) == (1,0,0,0) && enginePose (0/0,0,0,0) == (1,0,0,0)
                && enginePose (0.5,0.5,0.5,0.5) == (0.5,-0.5,0.5,-0.5)
  layout <- withWire (Wire (uuidN 1) 77 (1,2,3) (0.25,0.5,0.75,1) grateSys) $ \p -> do
    ver <- peekByteOff p 0 :: IO Word32
    patW <- peekByteOff p 8 :: IO Word32
    poseW <- forM [164,168,172,176] (\o -> peekByteOff p o :: IO Float)
    tailB <- forM [180..191] (\o -> peekByteOff p o :: IO Word8)
    pure (ver == 2 && patW == 8 && poseW == [0.25,0.5,0.75,1] && all (== 0) tailB)
  rotateOk <- quiet (prop_rotate mkWire)
  -- The control: the raw pose (Fix A before E) must be CAUGHT; one 120-degree turn about (1,1,1) kills EXPLODE.
  rotateRawOk <- quiet (prop_rotate rawBuild)
  let turn = [(1,0,0,0), (0.5,0.5,0.5,0.5)]
  (eRaw, resRaw) <- rotateRun rawBuild 2 turn
  (e8, res8) <- rotateRun mkWire 8 turn
  let Wire _ _ _ pose8 _ = mkWire (uuidN 1) 77 (0,0,0) (0.5,-0.5,0.5,-0.5) grateSys
      poseNon8 = [q | p <- [1,2], let Wire _ _ _ q _ = mkWire (uuidN 1) 77 (0,0,0) (0.5,-0.5,0.5,-0.5) grateSys { psPattern = p }]
      rotNegOk = not rotateRawOk && eDestroys eRaw == 1 && resRaw == [Left 2]
      coneOk = pose8 == (0.5,-0.5,0.5,-0.5) && poseNon8 == [(1,0,0,0),(1,0,0,0)] && eDestroys e8 == 1 && res8 == [Left 2]
  let report name ok = putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  report "KEEP (C4: unstable frames destroy nothing, each grate wire created once)" keepOk
  report ("NEGCTL master driver caught (expected FAIL of KEEP; [T,F,T] gives creates="
          ++ show (eCreates e3) ++ " destroys=" ++ show (eDestroys e3) ++ ")") (not masterOk && eDestroys e3 == 6)
  report "REASON (SpriteNotPublished iff the sprite is the only fault)" reasonOk
  report "ADMIT (grate flags 2 + ANGLE_CONE in; OBJ_REL, 2D ANGLE, CONE_EMPTY out)" admitOk
  report "POSE (unit, (w,-y,z,-x), degenerate -> identity)" (poseOk && degenOk)
  report "LAYOUT (wire v2: version 2, pose 164..176, zero tail)" layout
  report "ROTATE (E: a DROP/EXPLODE source whose parent only rotates keeps its wire: created once, destroyed never)" rotateOk
  report ("NEGCTL raw pose (Fix A before E) caught (expected FAIL of ROTATE; one turn, EXPLODE gives destroys="
          ++ show (eDestroys eRaw) ++ " entries=" ++ show resRaw ++ ")") rotNegOk
  report ("CONE (pattern 8 keeps its pose, 1/2 get identity; a re-aimed cone is still moving: destroys="
          ++ show (eDestroys e8) ++ " entries=" ++ show res8 ++ ")") coneOk
  let allOk = keepOk && not masterOk && eDestroys e3 == 6 && reasonOk && admitOk && poseOk && degenOk && layout
              && rotateOk && rotNegOk && coneOk
  unless allOk exitFailure
  putStrLn "particle-wire-selftest: ALL PASS, both negative controls caught"
  exitSuccess
