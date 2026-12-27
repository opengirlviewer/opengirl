-- | root-lift-selftest (lane-AVATAR 2026-12-22): every avatar stands at its own height (Viewer.Avatar.RootLift).
-- No grid, no GPU; it needs the engine DLL (the engine's own resolver is one of the checked parts).
--
-- Shapes are typed in as slider bytes. Their sizes come from an independent decode of the same slider tables,
-- LocalDir/avatar_tools/dbug/shape_lib.py (its sizes agree with the servers' own for 90 of 95 recorded avatars):
--   python: import sys; sys.path.insert(0, "LocalDir/avatar_tools/dbug"); import shape_lib as S
--           S.body(bytes)          = (body size, pelvis to foot)     S.body(bytes, {"mKneeLeft": -0.60}) with a mesh joint
--           S.weight(bytes, 11001) = the hover slider (closer to 0 than one byte step counts as 0)
--   foot joint = hip * pelvis scale + knee * hip scale + ankle * knee scale + foot * ankle scale (heights from S.POS plus
--                the offsets of S.bones_of(bytes)); shFoot = hover - size / 2 + pelvis to foot + foot joint.
-- shFoot is where the reference rule puts the foot JOINT, not the sole. The reference subtracts the hip offset in
-- "pelvis to foot", so the joint stands 2 * 4.1 cm * pelvis scale below "position - size / 2 + hover".
--
-- 1. sizes and the hover slider     2. the foot through the real bones and the real body matrix   3. a shape that comes late
-- 4. one frame's map                5. seated on a tilted and a turned seat: body, name tag and attachments (Haskell and
--    engine resolver) against numbers worked out by hand                                            6. the engine's joint copy
-- 7. AvatarAppearance after the slider bytes, alone and in a whole packet
-- Negative controls are planted in every run: the old rule, a lift with the wrong sign, joints without the lift, a
-- plain slider decode and a reader that is one byte off must each FAIL the check the real thing passes.
--
-- --old-picture: the same program with OPENGIRL_ROOT_LIFT=0 (it starts itself again with that setting, so the engine
-- sees it too). The old numbers must come out exactly, and the new rule's checks must fail for the short and the tall
-- shape and both seats and pass for the default one. That is the expected end: exit 1 and "(old picture: expected)".
-- Anything else in this mode exits 2.
module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM, forM_)
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Vector as V
import Data.Word (Word8, Word32)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, withArrayLen)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff, peekElemOff, poke)
import GHC.Float (castFloatToWord32)
import Linear (M44, Quaternion(..), V3(..), V4(..))
import qualified Network.Socket as Socket
import System.Environment (getArgs, getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hFlush, stdout)
import System.Process (CreateProcess(..), createProcess, proc, waitForProcess)

import LLCommon.UUID (LLUUID, nullUUID, uuidFromBytes)
import TransformModel (Pos(..), Rot(..))
import Viewer.Avatar.RootLift
import Viewer.Frame.DrawLoop (computeAvatarRootM44, seatCorrectAvatarRoot)
import Viewer.PrimGeom (JointLookup, resolveWorldTransformAnimated, soPos, soRot)
import Viewer.SceneFFI
  ( ResolveInput, c_scene_joint_snapshot_acquire, c_scene_joint_snapshot_release, c_scene_resolve_set_attachment_joints
  , c_scene_resolve_transforms, jointSnapshotAbiExpected, outXformSize, resolveInputSize, sceneJointSnapshotAbi
  , sceneObjectToResolveInput )
import Viewer.SceneTypes (SceneObject(..), defaultVolumeParams)
import Viewer.Skeleton (defaultBodySize, defaultEyeOffset, defaultHeadOffset, defaultPelvisToFoot, lookupJointIndex)
import Viewer.Skinning.PaletteEngine
  ( PaletteEngineCtx(..), attachmentJointIndicesV, computeDistortedRest, computeDistortedRestDirect
  , getOrAllocWorldMatsBuf, newPaletteEngineCtx, numAttachJoints, packJointMats, publishJointSnapshot, snapshotJointLookup )
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit (AppearanceTail(..), UdpConfig(..), handlePacket, newUdpConfig, parseAppearanceTail)
import Viewer.VisualParams (AvatarDistortions(..), decodeVisualParams, emptyDistortions)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

data Tally = Tally { tPass :: IORef Int, tFail :: IORef Int }

check :: Tally -> String -> Bool -> String -> IO ()
check t name ok detail = do
  putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name ++ (if null detail then "" else "  [" ++ detail ++ "]"))
  modifyIORef' (if ok then tPass t else tFail t) (+ 1)

near :: Float -> Float -> Float -> Bool
near tol a b = abs (a - b) <= tol

nearV :: Float -> V3 Float -> V3 Float -> Bool
nearV tol (V3 a b c) (V3 x y z) = near tol a x && near tol b y && near tol c z

bits :: Float -> Word32
bits = castFloatToWord32

mm1 :: Float
mm1 = 0.001

-- ---------------------------------------------------------------------------
-- Shapes
-- ---------------------------------------------------------------------------

-- | 253 slider bytes in slider id order, every slider at its default: floor (255 * (default - min) / (max - min)).
restBytes :: [Word8]
restBytes =
  [ 33, 61, 85, 23, 58, 127, 63, 85, 63, 42, 0, 85, 63, 36, 85, 95, 153, 63, 34, 0, 63, 109, 88, 132, 63
  , 136, 81, 85, 103, 136, 127, 0, 203, 0, 0, 127, 0, 0, 127, 0, 0, 127, 0, 0, 0, 127, 114, 127, 99, 63
  , 127, 140, 127, 127, 0, 0, 0, 191, 0, 104, 0, 0, 0, 0, 0, 0, 0, 0, 0, 145, 216, 133, 0, 127, 0
  , 127, 170, 0, 0, 127, 127, 109, 85, 127, 127, 63, 85, 42, 100, 216, 214, 204, 204, 204, 51, 25, 89, 76, 204, 0
  , 127, 0, 0, 144, 85, 127, 132, 127, 85, 0, 127, 127, 127, 127, 127, 127, 59, 127, 85, 127, 127, 106, 47, 79, 127
  , 127, 204, 63, 0, 0, 0, 0, 127, 127, 0, 0, 0, 0, 127, 0, 159, 0, 0, 178, 127, 36, 85, 131, 127, 127
  , 127, 153, 95, 0, 140, 75, 27, 127, 127, 0, 214, 204, 198, 0, 0, 63, 30, 127, 226, 255, 198, 255, 255, 255, 255
  , 255, 255, 255, 255, 255, 204, 0, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 255, 0, 255, 255, 255, 255, 255, 0
  , 127, 127, 255, 25, 100, 255, 255, 255, 255, 84, 0, 0, 0, 51, 132, 255, 255, 255, 0, 0, 25, 0, 25, 23, 51
  , 0, 25, 23, 51, 0, 0, 25, 0, 25, 23, 51, 0, 0, 25, 0, 25, 23, 51, 0, 25, 23, 51, 0, 25, 23
  , 51, 0, 127 ]

-- | The rest shape with some sliders moved: (index in the message, byte).
slide :: [(Int, Word8)] -> [Word8]
slide moves = [ Map.findWithDefault b i m | (i, b) <- zip [0 ..] restBytes ]
  where m = Map.fromList moves

-- | Index in the message: Height 33, male 80, Heel Height 198, Platform Height 503, Head Size 682, Leg Length 692,
-- Neck Length 756, Hip Length 842, Hover 11001.
iHeight, iMale, iHeel, iPlatform, iHead, iLeg, iNeck, iHip, iHover :: Int
iHeight = 25; iMale = 31; iHeel = 77; iPlatform = 78; iHead = 120; iLeg = 125; iNeck = 148; iHip = 201; iHover = 252

data Shape = Shape
  { shName  :: String
  , shBytes :: [Word8]
  , shSize  :: Float   -- body size
  , shP2F   :: Float   -- pelvis to foot
  , shHover :: Float   -- hover slider
  , shFoot  :: Float   -- the left foot joint of the standing avatar, counted from the server's position
  }

defaultMoves, shortMoves, tallMoves :: [(Int, Word8)]
defaultMoves = [(iLeg, 128), (iHip, 128), (iNeck, 128), (iHead, 182)]
shortMoves   = [(iHeight, 90), (iLeg, 0), (iNeck, 40), (iHead, 30)]
tallMoves    = [(iHeight, 230), (iLeg, 230), (iMale, 255), (iNeck, 200)]

shDefault, shShort, shTall, shHips :: Shape
shDefault = Shape "default" (slide defaultMoves) 1.706673 0.979000 0 (-0.935337)
shShort   = Shape "short" (slide shortMoves) 1.348094 0.712172 0 (-0.756047)
shTall    = Shape "tall" (slide tallMoves) 2.138732 1.331364 0 (-1.151366)
-- | Hip Length at its end: the pelvis scale is 0.70, the largest "comes late" jump a shape can give.
shHips    = Shape "shortest hips" (slide [(iLeg, 128), (iHip, 0), (iNeck, 128), (iHead, 182)]) 1.693773 0.991300 0 (-0.904287)

shapes :: [Shape]
shapes =
  [ shDefault, shShort, shTall
  , Shape "short, hover slider down" (slide ((iHover, 100) : shortMoves)) 1.348094 0.712172 (-0.431373) (-1.187420)
  , Shape "tall, hover slider up" (slide ((iHover, 159) : tallMoves)) 2.138732 1.331364 0.494118 (-0.657249)
  , Shape "default, high heels" (slide ([(iHeel, 255), (iPlatform, 128)] ++ defaultMoves)) 1.821810 1.094137 0 (-0.992905)
  ]

-- ---------------------------------------------------------------------------
-- A little scene
-- ---------------------------------------------------------------------------

avLid, seatLid, attLid :: Word32
avLid = 100
seatLid = 4000
attLid = 200

uuidOf :: Word8 -> LLUUID
uuidOf n = fromMaybe nullUUID (uuidFromBytes (BS.pack (replicate 15 7 ++ [n])))

avId, nobody :: LLUUID
avId = uuidOf 1
nobody = uuidOf 99

-- | A bare object: every field the resolvers do not read is neutral.
bare :: Word32 -> LLUUID -> Word8 -> Word32 -> Word8 -> SceneObject
bare lid uid pc parent st = SceneObject
  { soLocalID = lid, soFullID = uid, soPCode = pc, soMaterial = 0, soClickAction = 0
  , soState = st, soParentID = parent, soUpdateFlags = 0
  , soScaleX = 1, soScaleY = 1, soScaleZ = 1, soPosX = 0, soPosY = 0, soPosZ = 0
  , soRotX = 0, soRotY = 0, soRotZ = 0, soRotW = 1
  , soVelX = 0, soVelY = 0, soVelZ = 0, soAngVelX = 0, soAngVelY = 0, soAngVelZ = 0
  , soVolume = defaultVolumeParams, soTextureIDs = [], soFaceData = [], soMeshID = Nothing
  , soIsSculpt = False, soSculptID = Nothing, soSculptType = 0
  , soRenderMaterials = Map.empty, soGLTFOverrides = Map.empty
  , soSoundUUID = Nothing, soSoundGain = 0, soSoundFlags = 0
  , soReflectionExtraParams = Nothing, soTextureAnimBlock = Nothing, soParticleBlock = Nothing
  , soHoverText = Nothing, soSoundRadius = 0 }

placed :: V3 Float -> Quaternion Float -> SceneObject -> SceneObject
placed (V3 x y z) (Quaternion w (V3 qx qy qz)) o =
  o { soPosX = x, soPosY = y, soPosZ = z, soRotX = qx, soRotY = qy, soRotZ = qz, soRotW = w }

noTurn, aboutX, aboutZ :: Quaternion Float
noTurn = Quaternion 1 (V3 0 0 0)
aboutX = Quaternion (sqrt 0.5) (V3 (sqrt 0.5) 0 0)   -- 90 degrees: (x, y, z) -> (x, -z, y)
aboutZ = Quaternion (sqrt 0.5) (V3 0 0 (sqrt 0.5))   -- 90 degrees: (x, y, z) -> (-y, x, z)

-- | The avatar standing at (100, 120, 25), turned 90 degrees about z.
standing :: SceneObject
standing = placed (V3 100 120 25) aboutZ (bare avLid avId 47 0 0)

-- | An object on the pelvis attachment point (point 10, 15 cm below the pelvis joint), with its own offset. The State
-- byte carries the point with its two halves swapped.
worn :: SceneObject
worn = placed (V3 0.1 0.2 0.3) noTurn (bare attLid (uuidOf 2) 9 avLid ((10 `shiftL` 4) .|. (10 `shiftR` 4)))

scene :: [SceneObject] -> Map.Map Word32 SceneObject
scene os = Map.fromList [ (soLocalID o, o) | o <- os ]

-- | The body's root as the viewer hands it to the engine, read back from the matrix (the engine's axes are
-- (x, y, z) -> (-y, z, -x)).
bodyRoot :: Map.Map Word32 SceneObject -> SceneObject -> Float -> V3 Float
bodyRoot objs av dz = V3 (-tz) (-tx) ty
  where
    V4 (V4 _ _ _ tx) (V4 _ _ _ ty) (V4 _ _ _ tz) _ =
      computeAvatarRootM44 (Just (seatCorrectAvatarRoot objs av)) unit nobody (0, 0, 0) (Rot noTurn) dz
    unit = V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1) :: M44 Float

-- | Height of the left foot joint (index 115) above the root, from the bones of a shape.
footJoint :: V.Vector (M44 Float) -> Float
footJoint ms = case ms V.!? 115 of
  Just (V4 _ _ (V4 _ _ _ z) _) -> z
  Nothing                      -> 0 / 0

-- | The same from the solver that takes mesh joint positions.
footJointWith :: AvatarDistortions -> Map.Map Int (V3 Float) -> IO Float
footJointWith dist overrides =
  allocaArray (159 * 16) $ \out -> allocaArray (159 * 3) $ \scratch -> do
    computeDistortedRestDirect out scratch dist overrides
    peekElemOff out (115 * 16 + 11)

-- | Where the drawn foot joint of the standing avatar is, counted from the server's height.
drawnFoot :: Float -> Float -> Float
drawnFoot dz foot = z - soPosZ standing + foot
  where V3 _ _ z = bodyRoot (scene [standing]) standing dz

liftOf :: AvatarDistortions -> Map.Map Int (V3 Float) -> Float
liftOf dist overrides = rootDz False 9 (Just (shapeRootLift dist overrides))

-- | The rule before this one: the default body's height for everybody.
oldFoot :: Float -> Float
oldFoot foot = (-0.5) * defaultBodySize + defaultPelvisToFoot + foot

-- ---------------------------------------------------------------------------
-- 1 .. 3
-- ---------------------------------------------------------------------------

shapeCases :: Tally -> IO ()
shapeCases t = do
  check t "names: the ten height joints and joint 115 are in the skeleton"
    (length [ () | Just _ <- map lookupJointIndex heightJoints ] == 10 && lookupJointIndex "mFootLeft" == Just 115) ""
  forM_ shapes $ \s -> do
    let dist = decodeVisualParams (shBytes s)
        (size, p2f) = bodyMeasures dist Map.empty
        foot = footJoint (computeDistortedRest dist)
    check t (shName s ++ ": body size, pelvis to foot and hover slider match the independent decode")
      (near 0.0001 size (shSize s) && near 0.0001 p2f (shP2F s) && near 0.0001 (adHoverSlider dist) (shHover s))
      (show (size, p2f, adHoverSlider dist))
    check t (shName s ++ ": the drawn foot is where the reference rule puts it, within 1 mm")
      (near mm1 (drawnFoot (liftOf dist Map.empty) foot) (shFoot s)) (show (drawnFoot (liftOf dist Map.empty) foot, shFoot s))
  -- The appearance hover comes on top, up and down.
  forM_ [0.15, -0.12] $ \h -> do
    let dist = (decodeVisualParams (shBytes shTall)) { adAppearanceHover = h }
    check t ("tall, appearance hover " ++ show h ++ ": the foot moves by exactly that")
      (near mm1 (drawnFoot (liftOf dist Map.empty) (footJoint (computeDistortedRest dist))) (shFoot shTall + h)) ""
  -- A worn mesh that moves the knee and ankle joints (longer legs): size 1.897673, pelvis to foot 1.170000.
  let legs = Map.fromList [ (113, V3 (-0.001) (-0.046) (-0.60)), (114, V3 (-0.029) 0.001 (-0.55)) ]
      distL = decodeVisualParams (shBytes shDefault)
      (sizeL, p2fL) = bodyMeasures distL legs
  footL <- footJointWith distL legs
  check t "mesh joint positions on the leg: sizes match the independent decode"
    (near 0.0001 sizeL 1.897673 && near 0.0001 p2fL 1.170000) (show (sizeL, p2fL))
  check t "mesh joint positions on the leg: the drawn foot is where the reference rule puts it, within 1 mm"
    (near mm1 (drawnFoot (liftOf distL legs) footL) (-1.030837)) (show (drawnFoot (liftOf distL legs) footL))
  -- The mesh is here before the shape: the default bones are drawn with the joints it moved.
  let hipToo = Map.insert 112 (V3 0.034 0.129 (-0.09)) (Map.insert 115 (V3 0.112 0 (-0.02)) legs)
  forM_ [("knee and ankle", legs), ("hip, knee, ankle and foot", hipToo)] $ \(what, ov) -> do
    footEarly <- footJointWith emptyDistortions ov
    footLater <- footJointWith distL ov
    let later = drawnFoot (liftOf distL ov) footLater
        early = drawnFoot (rootDz False (fst (bodyMeasures distL ov)) (Just (meshBonesLift ov))) footEarly
        blind = drawnFoot (rootDz False (fst (bodyMeasures distL ov)) Nothing) footEarly
    check t ("mesh joints moved, no shape yet (" ++ what ++ "): the foot does not move by more than 5 mm when the shape comes")
      (near 0.005 early later) (show (early - later))
    check t ("NEG the rule that does not look at the mesh (" ++ what ++ ") must miss it by more than 5 cm")
      (abs (blind - later) > 0.05) (show (blind - later))
  check t "mesh joints moved, no shape yet, seated: no lift" (bits (rootDz True 1.9 (Just (meshBonesLift legs))) == bits 0) ""
  -- Which slots are fed again.
  let (u1, u2, u3) = (uuidOf 21, uuidOf 22, uuidOf 23)
      fed = Map.fromList [(u1, legs), (u2, hipToo)]
      other = Map.map (\(V3 x y z) -> V3 x y (z - 0.01)) legs
  check t "joint positions: nothing new, nothing is fed again, also when it is an equal copy"
    (null (overridesToFeed fed fed) && null (overridesToFeed (Map.map (Map.fromList . Map.toList) fed) fed)) ""
  check t "joint positions: as many joints at other places are fed again (the count alone would miss it)"
    (overridesToFeed (Map.insert u1 other fed) fed == [u1] && Map.size other == Map.size legs) ""
  check t "joint positions: a new avatar and one with more joints are fed"
    (overridesToFeed (Map.fromList [(u1, hipToo), (u2, hipToo), (u3, legs)]) fed == [u1, u3]) ""
  -- Bones and numbers without a shape are the default body's: no lift at all, bit for bit.
  check t "no sliders, no hover: the lift is exactly 0" (bits (liftOf emptyDistortions Map.empty) == bits 0) ""
  check t "own camera: with no lift the eye height is the old constant, bit for bit"
    (bits (rootEyeZ False 0 defaultHeadOffset) == bits defaultEyeOffset) ""
  -- Late shape: the default bones are drawn first, with the size the server says.
  forM_ [shDefault, shShort, shTall] $ \s ->
    check t (shName s ++ ": the foot does not move by more than 5 mm when the shape comes")
      (near 0.005 (lateFoot s) (shFoot s)) (show (lateFoot s - shFoot s))
  check t "shortest hips: the known limit, 82 mm * (1 - pelvis scale), stays under 25 mm"
    (near 0.025 (lateFoot shHips) (shFoot shHips)) (show (lateFoot shHips - shFoot shHips))
  check t "no shape and a missing or silly size: no lift"
    (all (\s -> bits (rootDz False s Nothing) == bits 0) [0, 0.49, 4.01, -1.7, 0 / 0, 1 / 0]) ""
  -- Negative controls.
  forM_ [shShort, shTall] $ \s ->
    check t ("NEG old rule: " ++ shName s ++ " must miss its foot height")
      (not (near mm1 (oldFoot (footOf s)) (shFoot s))) (show (oldFoot (footOf s) - shFoot s))
  check t "NEG old rule: the default shape passes (so the two above fail for their height, not for the bar)"
    (near mm1 (oldFoot (footOf shDefault)) (shFoot shDefault)) ""
  forM_ [shShort, shTall] $ \s ->
    check t ("NEG lift with the wrong sign: " ++ shName s ++ " must miss its foot height")
      (not (near mm1 (drawnFoot (negate (liftOf (decodeVisualParams (shBytes s)) Map.empty)) (footOf s)) (shFoot s))) ""
  let plain = -2 + (127 / 255) * 4 :: Float
  check t "hover slider: the byte of an untouched slider (127) is 0; NEG the plain decode is 8 mm off"
    (bits (adHoverSlider (decodeVisualParams restBytes)) == bits 0 && not (near mm1 plain 0)) (show plain)
  where
    heightJoints = [ "mPelvis", "mTorso", "mChest", "mNeck", "mHead", "mSkull", "mHipLeft", "mKneeLeft", "mAnkleLeft", "mFootLeft" ]
    footOf s = footJoint (computeDistortedRest (decodeVisualParams (shBytes s)))
    lateFoot s = drawnFoot (rootDz False (shSize s + shHover s) Nothing) (footJoint (computeDistortedRest emptyDistortions))

-- ---------------------------------------------------------------------------
-- 4. One frame's map
-- ---------------------------------------------------------------------------

frameCases :: Tally -> IO ()
frameCases t = do
  let (a, b) = (uuidOf 11, uuidOf 12)
      tall = shapeRootLift (decodeVisualParams (shBytes shTall)) { adAppearanceHover = 0.1 } Map.empty
      rowA = (a, False, defaultBodySize)
      rowB = (b, False, 2.0)
      (m1, c1) = stepRootDz Map.empty Map.empty [rowA, rowB]
      (m2, c2) = stepRootDz Map.empty m1 [rowA, rowB]
      lifts = Map.fromList [(b, tall)]
      (m3, c3) = stepRootDz lifts m2 [rowA, rowB]
      (m4, c4) = stepRootDz lifts m3 [rowB]
      (m5, c5) = stepRootDz lifts m4 [(b, True, 2.0)]
      at m u = Map.findWithDefault 99 u m
  check t "frame: new avatars are all flagged" (c1 == Set.fromList [a, b] && Map.size m1 == 2) ""
  check t "frame: nothing changed, nothing flagged, same map" (Set.null c2 && m2 == m1) ""
  check t "frame: no shape yet = half the size difference" (near 0.0001 (at m1 b) (0.5 * (1.706723 - 2.0)) && near 0.0001 (at m1 a) 0) ""
  check t "frame: a shape that arrives flags its avatar only, with its hover"
    (c3 == Set.singleton b && near 0.0002 (at m3 b) (0.261997 + 0.1 - 0.125639)) (show (at m3 b))
  check t "frame: an avatar that leaves goes out of the map, nobody is flagged" (Map.keys m4 == [b] && Set.null c4) ""
  check t "frame: sitting down on an object leaves the appearance hover only" (c5 == Set.singleton b && near 0.00001 (at m5 b) 0.1) ""

-- ---------------------------------------------------------------------------
-- 5. Seats, and an attachment on a standing avatar
-- ---------------------------------------------------------------------------

-- | A seat at (100, 120, 25); the avatar sits at (0, 0.5, 0.4) on it, untwisted, with an appearance hover of 0.2 m.
-- By hand: root = seat + turn (0, 0.5, 0.4 + 0.2); the attachment = seat + turn ((0, 0.5, 0.4 + 0.2 - 0.15) + (0.1, 0.2, 0.3)).
-- scOld = the old picture's attachment (engine): no hover, 0.125639 m up along the WORLD's z.
data SeatCase = SeatCase { scName :: String, scTurn :: Quaternion Float, scRoot, scAtt, scOldAtt :: V3 Float }

seatCases :: [SeatCase]
seatCases =
  [ SeatCase "tilted seat (90 degrees about x)" aboutX (V3 100 119.4 25.5) (V3 100.1 119.25 25.7) (V3 100.1 119.45 25.825639)
  , SeatCase "turned seat (90 degrees about z)" aboutZ (V3 99.5 120 25.6) (V3 99.3 120.1 25.75) (V3 99.3 120.1 25.675639) ]

seatScene :: SeatCase -> (Map.Map Word32 SceneObject, SceneObject)
seatScene c = (scene [placed (V3 100 120 25) (scTurn c) (bare seatLid (uuidOf 3) 9 0 0), av, worn], av)
  where av = placed (V3 0 0.5 0.4) noTurn (bare avLid avId 47 seatLid 0)

seatHover :: Float
seatHover = 0.2

-- | The palette engine with one avatar in rest pose (default bones).
newEngine :: IO PaletteEngineCtx
newEngine = do
  r1 <- newIORef Map.empty
  r2 <- newIORef Map.empty
  r3 <- newIORef Map.empty
  r4 <- newIORef Map.empty
  r5 <- newIORef Set.empty
  r6 <- newIORef Map.empty
  r7 <- newIORef Map.empty
  r8 <- newIORef Map.empty
  pe <- newPaletteEngineCtx r1 r2 r3 r4 r5 r6 r7 r8
  _ <- getOrAllocWorldMatsBuf pe avId
  _ <- withArrayLen (map fromIntegral attachmentJointIndicesV) $ \n p -> c_scene_resolve_set_attachment_joints p (fromIntegral n)
  pure pe

setLift :: PaletteEngineCtx -> Float -> IO ()
setLift pe dz = writeIORef (peAvatarRootDzRef pe) (Map.singleton avId dz)

haskellPos :: JointLookup -> Map.Map Word32 SceneObject -> V3 Float
haskellPos joints objs = case resolveWorldTransformAnimated joints objs worn of
  Just (Pos p, _) -> p
  Nothing         -> V3 (0 / 0) 0 0

-- | The engine's resolver over the joints as the viewer packs them.
enginePos :: PaletteEngineCtx -> Map.Map Word32 SceneObject -> IO (V3 Float)
enginePos pe objs =
  allocaArray 4 $ \lidsP -> allocaArray (4 * numAttachJoints * 16) $ \matsP -> do
    nAv <- packJointMats pe (Map.singleton avId avLid) lidsP matsP 4
    let sos = Map.elems objs
        n   = length sos
    allocaBytes (n * resolveInputSize) $ \inP -> allocaBytes (n * outXformSize) $ \outP -> do
      forM_ (zip [0 ..] sos) $ \(i, so) ->
        poke (inP `plusPtr` (i * resolveInputSize) :: Ptr ResolveInput) (sceneObjectToResolveInput so)
      k <- c_scene_resolve_transforms inP (fromIntegral n) nullPtr 0 lidsP matsP (fromIntegral nAv) outP (fromIntegral n)
      rows <- forM [0 .. fromIntegral k - 1] $ \i -> do
        let row = outP `plusPtr` (i * outXformSize) :: Ptr Word8
        lid <- peekByteOff row 0 :: IO Word32
        ex  <- peekByteOff row (4 + 4 * 12) :: IO Float
        ey  <- peekByteOff row (4 + 4 * 13) :: IO Float
        ez  <- peekByteOff row (4 + 4 * 14) :: IO Float
        pure (lid, V3 (-ez) (-ex) ey)
      pure (fromMaybe (V3 (0 / 0) 0 0) (lookup attLid rows))

placeCases :: Tally -> PaletteEngineCtx -> IO ()
placeCases t pe = do
  forM_ seatCases $ \c -> do
    let (objs, av) = seatScene c
        dz = rootDz (rootOnSeat (soParentID av)) 9 (Just (RootLift 0.7 seatHover))
        root = bodyRoot objs av dz
        avW = seatCorrectAvatarRoot objs av
        Pos tag = avatarRootPos (rootOnSeat (soParentID avW)) dz (soRot avW) (soPos avW)
    setLift pe dz
    joints <- snapshotJointLookup pe
    e <- enginePos pe objs
    let h = haskellPos joints objs
    check t (scName c ++ ": the body's root is where the hand calculation puts it") (nearV 0.0001 root (scRoot c)) (show root)
    check t (scName c ++ ": the name tag's root is the body's") (nearV 0.00002 tag root) (show tag)
    check t (scName c ++ ": the attachment (Haskell resolver) is where the hand calculation puts it") (nearV 0.0001 h (scAtt c)) (show h)
    check t (scName c ++ ": the attachment (engine resolver) agrees with the Haskell one") (nearV 0.00002 e h) (show e)
    setLift pe 0
    e0 <- enginePos pe objs
    check t (scName c ++ ": NEG joints without the lift must miss by the hover")
      (not (nearV 0.1 e0 (scAtt c)) && nearV 0.21 e0 (scAtt c)) (show e0)
    check t (scName c ++ ": NEG the old rule (default lift on a seat) must miss the hand calculation")
      (not (nearV 0.05 (scOldAtt c) (scAtt c)) && not (nearV 0.05 e (scOldAtt c))) ""
  -- Standing, turned 90 degrees about z, the tall shape's lift: by hand
  -- root = (100, 120, 25 + 0.261997); attachment = root + (0, 0, -0.15) + (-0.2, 0.1, 0.3).
  let objs = scene [standing, worn]
      dz = liftOf (decodeVisualParams (shBytes shTall)) Map.empty
      root = bodyRoot objs standing dz
      want = V3 99.8 120.1 25.411997
  setLift pe dz
  joints <- snapshotJointLookup pe
  e <- enginePos pe objs
  let h = haskellPos joints objs
  check t "standing, tall: the body's root is where the hand calculation puts it" (nearV 0.0002 root (V3 100 120 25.261997)) (show root)
  check t "standing, tall: the attachment (Haskell resolver) is where the hand calculation puts it" (nearV 0.0002 h want) (show h)
  check t "standing, tall: the attachment (engine resolver) agrees with the Haskell one" (nearV 0.00002 e h) (show e)

-- ---------------------------------------------------------------------------
-- 6. The engine's own copy of the joints
-- ---------------------------------------------------------------------------

snapshotCases :: Tally -> PaletteEngineCtx -> IO ()
snapshotCases t pe = do
  abi <- sceneJointSnapshotAbi
  check t "engine: the joint snapshot contract is the one this program was built for" (abi == jointSnapshotAbiExpected) (show abi)
  setLift pe 0.137
  lifted <- packed
  copied <- published
  setLift pe 0
  flat <- packed
  check t "engine: its joint copy is the packed one, bit for bit, lift included"
    (length copied == nFloats && map bits copied == map bits lifted) (show (length copied))
  check t "engine: the lift is in the heights only (element 11 of each joint)"
    (and [ if i `mod` 16 == 11 then near 0.000001 (b + 0.137) a else bits a == bits b | (i, a, b) <- zip3 [0 :: Int ..] lifted flat ]) ""
  where
    nFloats = numAttachJoints * 16
    lids = Map.singleton avId avLid
    packed = allocaArray 4 $ \lidsP -> allocaArray (4 * nFloats) $ \matsP -> do
      n <- packJointMats pe lids lidsP matsP 4
      if n == 1 then peekArray nFloats matsP else pure []
    published = allocaArray 4 $ \lidsP -> allocaArray 4 $ \ptrsP -> allocaArray 4 $ \dzP -> alloca $ \reuseP -> do
      _ <- publishJointSnapshot pe lids lidsP ptrsP dzP reuseP 4
      alloca $ \nP -> alloca $ \lidsPP -> alloca $ \tokP -> do
        base <- c_scene_joint_snapshot_acquire nP lidsPP tokP
        xs   <- if base == nullPtr then pure [] else peekArray nFloats base
        tok  <- peek tokP
        c_scene_joint_snapshot_release tok
        pure xs

-- ---------------------------------------------------------------------------
-- 7. AvatarAppearance after the slider bytes
-- ---------------------------------------------------------------------------

-- | One AppearanceData block: version 1, outfit version 1234567 (0x0012D687), flags 0.
dataBlock, dataBlock2 :: [Word8]
dataBlock  = [1, 0x87, 0xD6, 0x12, 0x00, 0, 0, 0, 0]
dataBlock2 = [1, 0x05, 0x00, 0x00, 0x00, 0, 0, 0, 0]

-- | HoverHeight (0, 0, z) with the four bytes of z.
hoverOf :: [Word8] -> [Word8]
hoverOf z = replicate 8 0 ++ z

quarter, minusHalf, ten, tenAndHalf, notANumber, infinite :: [Word8]
quarter    = [0x00, 0x00, 0x80, 0x3E]   -- 0.25
minusHalf  = [0x00, 0x00, 0x00, 0xBF]   -- -0.5
ten        = [0x00, 0x00, 0x20, 0x41]
tenAndHalf = [0x00, 0x00, 0x28, 0x41]
notANumber = [0x00, 0x00, 0xC0, 0x7F]
infinite   = [0x00, 0x00, 0x80, 0x7F]

-- | One data block, one hover block, no attachments: the block count bytes stand before each.
fullTail :: [Word8]
fullTail = [1] ++ dataBlock ++ [1] ++ hoverOf quarter ++ [0]

wantFull :: AppearanceTail
wantFull = AppearanceTail (Just 1234567) (Just (V3 0 0 0.25))

tailCases :: Tally -> IO ()
tailCases t = do
  let parse = parseAppearanceTail . BS.pack
      hoverIn z = atHover (parse ([0, 1] ++ hoverOf z))
      wantCut n = AppearanceTail (if n >= 10 then Just 1234567 else Nothing) (if n >= 23 then Just (V3 0 0 0.25) else Nothing)
  check t "tail: outfit version and hover height" (parse fullTail == wantFull) (show (parse fullTail))
  check t "tail: cut at every length = the blocks that are whole, nothing else, no throw"
    (and [ parse (take n fullTail) == wantCut n | n <- [0 .. length fullTail] ]) ""
  check t "tail: of two hover blocks the first counts" (parse ([0, 2] ++ hoverOf minusHalf ++ hoverOf quarter) == AppearanceTail Nothing (Just (V3 0 0 (-0.5)))) ""
  check t "tail: of two data blocks the first counts, and the hover after them is found"
    (parse ([2] ++ dataBlock ++ dataBlock2 ++ [1] ++ hoverOf quarter) == wantFull) ""
  check t "tail: no blocks = nothing" (parse [0, 0, 0] == AppearanceTail Nothing Nothing) ""
  check t "tail: not a number, infinite and more than 10 m = no hover; 10 m is still one"
    (map hoverIn [notANumber, infinite, tenAndHalf] == [Nothing, Nothing, Nothing] && hoverIn ten == Just (V3 0 0 10)) ""
  check t "tail: a count that promises more than there is = nothing" (parse (255 : dataBlock) == AppearanceTail (Just 1234567) Nothing
    && parse ([0, 255] ++ take 11 (hoverOf quarter)) == AppearanceTail Nothing Nothing) ""
  check t "tail: NEG a reader one byte off must fail the first check" (parseAppearanceTail (BS.drop 1 (BS.pack fullTail)) /= wantFull) ""
  got <- newIORef []
  terrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \sock -> do
    cfg <- newUdpConfig sock nullUUID nullUUID 0 terrain
    writeIORef (ucOnAppearance cfg) $ \u vp tl -> modifyIORef' got ((u, vp, tl) :)
    -- Low 158 = FF FF 00 9E: Sender (id, IsTrial), TextureEntry with length 0, 253 slider bytes, the tail.
    let packet = BS.pack (concat [ [0x00, 0, 0, 0, 9, 0x00], [0xFF, 0xFF, 0x00, 0x9E], replicate 15 7 ++ [1], [0], [0, 0]
                                 , [253], shBytes shTall, fullTail ])
    r <- try (handlePacket cfg packet) :: IO (Either SomeException ())
    seen <- readIORef got
    check t "packet: a whole AvatarAppearance reaches the callback once, with its sliders and its tail"
      (either (const False) (const True) r && seen == [(avId, shBytes shTall, wantFull)]) (show (length seen))

-- ---------------------------------------------------------------------------
-- OPENGIRL_ROOT_LIFT=0
-- ---------------------------------------------------------------------------

-- | The program under the old setting. The old numbers are hard checks; the new rule's checks are counted.
oldPicture :: PaletteEngineCtx -> IO ExitCode
oldPicture pe = do
  t <- Tally <$> newIORef 0 <*> newIORef 0
  setLift pe 0   -- the viewer sends no lift with the switch off
  check t "old: the switch is off" (not rootLiftEnabled && not (rootOnSeat seatLid)) ""
  let V3 rx ry rz = bodyRoot (scene [standing]) standing 0
  check t "old: a standing body's root is the default body's, bit for bit"
    (map bits [rx, ry, rz] == map bits [100, 120, 25 - 0.5 * defaultBodySize + defaultPelvisToFoot]) (show rz)
  joints <- snapshotJointLookup pe
  forM_ seatCases $ \c -> do
    let (objs, av) = seatScene c
        V3 sx sy sz = bodyRoot objs av 0
        Pos (V3 wx wy wz) = soPos (seatCorrectAvatarRoot objs av)
    e <- enginePos pe objs
    check t ("old: " ++ scName c ++ ": body root = seat position + the default lift, bit for bit")
      (map bits [sx, sy, sz] == map bits [wx, wy, wz - 0.5 * defaultBodySize + defaultPelvisToFoot]) (show sz)
    check t ("old: " ++ scName c ++ ": the engine puts the attachment where it always did") (nearV 0.0001 e (scOldAtt c)) (show e)
    -- The Haskell resolver of old took the seat-relative numbers as they are.
    check t ("old: " ++ scName c ++ ": the Haskell resolver does what it always did")
      (nearV 0.0001 (haskellPos joints objs) (V3 0.1 0.7 0.675639)) (show (haskellPos joints objs))
  hard <- readIORef (tFail t)
  -- The same questions the new rule answers with yes.
  n <- Tally <$> newIORef 0 <*> newIORef 0
  forM_ [shDefault, shShort, shTall] $ \s ->
    check n (shName s ++ ": the drawn foot is where the reference rule puts it, within 1 mm")
      (near mm1 (drawnFoot 0 (footJoint (computeDistortedRest (decodeVisualParams (shBytes s))))) (shFoot s)) ""
  forM_ seatCases $ \c -> do
    let (objs, av) = seatScene c
    check n (scName c ++ ": the body's root is where the hand calculation puts it") (nearV 0.0001 (bodyRoot objs av 0) (scRoot c)) ""
  ok  <- readIORef (tPass n)
  bad <- readIORef (tFail n)
  if hard == 0 && ok == 1 && bad == 4
    then putStrLn "root-lift-selftest: FAIL 4 of 5 (old picture: expected)" >> pure (ExitFailure 1)
    else putStrLn ("root-lift-selftest: OLD PICTURE WRONG (old checks failed: " ++ show hard ++ ", new rule passed "
                   ++ show ok ++ ", failed " ++ show bad ++ ")") >> pure (ExitFailure 2)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  sw <- lookupEnv "OPENGIRL_ROOT_LIFT"
  code <- case args of
    ["--old-picture"]
      | sw == Just "0" -> newEngine >>= oldPicture
      | otherwise -> do
          exe  <- getExecutablePath
          envs <- getEnvironment
          let envs' = ("OPENGIRL_ROOT_LIFT", "0") : filter ((/= "OPENGIRL_ROOT_LIFT") . fst) envs
          (_, _, _, ph) <- createProcess (proc exe args) { env = Just envs' }
          waitForProcess ph
    _ -> do
      t <- Tally <$> newIORef 0 <*> newIORef 0
      pe <- newEngine
      shapeCases t
      frameCases t
      placeCases t pe
      snapshotCases t pe
      tailCases t
      ok  <- readIORef (tPass t)
      bad <- readIORef (tFail t)
      if bad == 0
        then putStrLn ("root-lift-selftest: ALL PASS (" ++ show ok ++ " checks)") >> pure ExitSuccess
        else putStrLn ("root-lift-selftest: FAIL " ++ show bad ++ " of " ++ show (ok + bad)) >> pure (ExitFailure 1)
  hFlush stdout
  exitWith code
