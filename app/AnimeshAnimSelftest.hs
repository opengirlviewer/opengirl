-- | QuickCheck contracts for Viewer.AnimeshAnim's pure core (lane-PET-B H2, PETB-STEP1 sec 2.3 QC),
-- plus the PETS PLACEMENT properties (lane-PET-B 11-05, PETS-PLACEMENT-FIX-PREREG secs 2 + 6) over
-- BOTH resolve twins: Viewer.PrimGeom's attachment branch and the C++ resolveAttachment, reached
-- through the shipped scene_resolve_transforms export (so this exe needs sl-engine-dll.dll beside it
-- or on PATH).
-- + [LIGHTDEPTH] (lane-BUG 11-26): the live attachment compose at chain depths 2 / 5 / 6 / 16 / 17 (lights and
-- draws, shipped exports) and the avatar-rooted light rule (Viewer.PrimGeom.rootIsAvatarWithin).
-- Run: cabal run animesh-anim-selftest. Exit 0 = every property passed.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM, forM_, unless)
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromJust)
import Data.Int (Int32)
import Data.Word (Word8, Word32)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, withArray, withArrayLen)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, peekElemOff, poke)
import GHC.Float (castFloatToWord32, castWord32ToFloat)
import Linear (V3(..), V4(..), Quaternion(..))
import Numeric (showHex)
import System.Exit (exitFailure)
import Test.QuickCheck

import LLCommon.UUID (LLUUID, uuidFromString)
import TransformModel (Pos(..), Rot(..), Scale(..), SL, buildModelMatrix, childWorldTransform, hamiltonProduct)
import Viewer.AnimationState (AvatarAnimState(..))
import Viewer.AnimeshAnim
import Viewer.Animesh (animeshSculptTypeBit, animeshDrawSculptTypeBit)
import Renderer.FFI (sceneAttachLiveBind, sceneAttachLiveOwnersSet, sceneAttachLiveWorldPos)
import qualified Viewer.Frame.DrawLoop as DL
import Viewer.PetAnimPos (petAnimPosAll)
import Viewer.PrimGeom (JointLookup, attachLiveMaxParents, llPcodeAvatar, noJointLookup, resolveWorldTransformAnimated,
                        rootIsAvatarWithin)
import Viewer.SceneFFI (ResolveInput, c_scene_resolve_set_attachment_joints, c_scene_resolve_transforms,
                        childSceneInsertRaw, outXformSize,
                        resolveInputSize, sceneObjectToResolveInput)
import Viewer.SceneTypes (SceneObject(..), defaultVolumeParams)
import Viewer.Skeleton (attachmentIDFromState, attachmentJointIndex, attachmentJointLocalOffset,
                        attachmentPelvisOffset, attachmentPelvisRotation, defaultBodySize, defaultPelvisToFoot)
-- lane-HPFEED [FOLLOWGATHER-RACE] (2026-11-28): the --followgather-race mode's imports.
import Control.Concurrent (forkOS, getNumCapabilities, newEmptyMVar, putMVar, rtsSupportsBoundThreads, takeMVar, yield)
import Control.Exception (SomeException, try)
import Data.Bits (xor)
import Data.IORef (atomicWriteIORef, newIORef, readIORef)
import Data.Word (Word64)
import Foreign.Marshal.Alloc (free)
import Foreign.Marshal.Array (mallocArray, pokeArray)
import GHC.Clock (getMonotonicTimeNSec)
import Viewer.SceneFFI (childSceneUpdateTerseRaw)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)

-- A small UUID pool so senders / owners / anims collide often.
uuidN :: Int -> LLUUID
uuidN i = fromJust (uuidFromString ("00000000-0000-0000-0000-" ++ pad (showHex i "")))
  where pad s = replicate (12 - length s) '0' ++ s

animKey :: Int -> String
animKey i = "00000000-0000-0000-0001-" ++ replicate (12 - length h) '0' ++ h where h = showHex i ""

genList :: Gen AnimList
genList = do
  n <- choose (0, 4)
  vectorOf n ((,) <$> (animKey <$> choose (0, 6)) <*> (fromIntegral <$> choose (0, 9 :: Int)))

genInbox :: Gen (Map.Map LLUUID AnimList)
genInbox = Map.fromList <$> listOf ((,) <$> (uuidN <$> choose (0, 12)) <*> genList)

genReg :: Gen (Map.Map LLUUID SenderRt)
genReg = Map.fromList <$> listOf entry
  where entry = do
          s <- uuidN <$> choose (0, 12)
          l <- genList
          o <- oneof [pure Nothing, (\k -> Just (uuidN (100 + k), fromIntegral k)) <$> choose (0, 3 :: Int)]
          st <- choose (0, 50)
          sl <- oneof [pure Nothing, (Just . fromIntegral) <$> choose (200, 215 :: Int)]
          ra <- choose (0, 600)
          bo <- elements [retryMin, 60, 120, 240, retryMax]
          dm <- arbitrary
          pure (s, SenderRt l o (o /= Nothing) st sl ra bo dm)

-- 1. The latest list wins per sender; a new sender starts unresolved; a known one keeps its owner.
prop_mergeLatestKeepsOwner :: Property
prop_mergeLatestKeepsOwner = forAll genReg $ \reg -> forAll genInbox $ \inbox ->
  let (reg', _) = regMerge 1000 inbox reg
  in conjoin [ case Map.lookup s reg' of
                 Nothing -> counterexample "sender lost" False
                 Just e  -> srList e === l .&&. srOwner e === maybe Nothing srOwner (Map.lookup s reg)
             | (s, l) <- Map.toList inbox ]

-- 2. Over the cap, exactly the newest regCap stamps survive.
prop_capKeepsNewest :: Property
prop_capKeepsNewest = forAll (choose (regCap + 1, regCap + 40)) $ \n ->
  let inbox = Map.fromList [ (uuidN i, []) | i <- [0 .. n - 1] ]
      (reg', next') = regMerge 0 inbox Map.empty
      kept = Map.size reg'
      minStamp = minimum (map srStamp (Map.elems reg'))
  in kept === regCap .&&. next' === fromIntegral n .&&. minStamp === fromIntegral (n - regCap)

-- 3. Union per owner: unresolved senders contribute nothing; an owner whose senders all sent []
--    is present with an empty set (stop-all); the union's keys are the union of the lists' keys.
prop_ownerUnion :: Property
prop_ownerUnion = forAll genReg $ \reg ->
  let u = ownerUnion reg
      owned = [ (ou, l) | e <- Map.elems reg, Just (ou, _) <- [srOwner e], let l = srList e ]
      expectKeys ou = Map.keysSet (Map.fromList (concat [ l | (o, l) <- owned, o == ou ]))
  in conjoin [ counterexample ("owner " ++ show ou) (fmap Map.keysSet (Map.lookup ou u) === Just (expectKeys ou))
             | (ou, _) <- owned ]
     .&&. Map.keysSet u === Map.keysSet (Map.fromList owned)

-- 4. Applying the same unions twice: the second apply changes nothing and counts nothing.
prop_applyIdempotent :: Property
prop_applyIdempotent = forAll genReg $ \reg ->
  let us = Map.toList (ownerUnion reg)
      (m1, _, _, r1) = applyUnions us Map.empty
      (m2, s2, a2, r2) = applyUnions us m1
  in a2 === 0 .&&. null s2 .&&. r2 === 0 .&&. r1 === length us
     .&&. fmap asSignaled m2 === fmap asSignaled m1
     .&&. conjoin [ fmap asSignaled (Map.lookup ou m1) === Just u | (ou, u) <- us ]

-- 5. normaliseAnimList keeps canonical ids, drops malformed ones, keeps sequence ids.
prop_normalise :: Property
prop_normalise = forAll (listOf ((,) <$> elements [animKey 1, animKey 2, "not-a-uuid", ""] <*> choose (0, 9))) $ \xs ->
  normaliseAnimList xs === [ (k, fromIntegral v) | (k, v) <- xs, k == animKey 1 || k == animKey 2 ]

-- 6. A new list wakes a dormant sender and makes it due now; owner and lid are kept.
prop_mergeWakes :: Property
prop_mergeWakes = forAll genReg $ \reg -> forAll genInbox $ \inbox ->
  let (reg', _) = regMerge 1000 inbox reg
  in conjoin [ case Map.lookup s reg' of
                 Nothing -> counterexample "sender lost" False
                 Just e  -> not (srDormant e) .&&. srRetryAt e === 0 .&&. srBackoff e === retryMin
                            .&&. srSenderLid e === maybe Nothing srSenderLid (Map.lookup s reg)
             | s <- Map.keys inbox ]

-- 7. A kill of the sender's or owner's lid makes exactly those senders dormant (list kept,
--    owner dropped); nobody else changes.
prop_killsDormant :: Property
prop_killsDormant = forAll genReg $ \reg -> forAll (listOf (choose (0, 215 :: Int))) $ \ks ->
  let killed = IntSet.fromList ks
      hit e = maybe False (\l -> IntSet.member (fromIntegral l) killed) (srSenderLid e)
           || maybe False (\(_, ol) -> IntSet.member (fromIntegral ol) killed) (srOwner e)
      reg' = applyKills killed reg
  in Map.keysSet reg' === Map.keysSet reg
     .&&. conjoin [ if hit e then srDormant e' .&&. srOwner e' === Nothing .&&. srList e' === srList e
                             else e' === e
                  | (s, e) <- Map.toList reg, let e' = reg' Map.! s ]

-- 8. An update for a watched UUID records its lid, wakes it and makes it due now.
prop_touchWakes :: Property
prop_touchWakes = forAll genReg $ \reg -> forAll (choose (0, 12)) $ \i -> forAll (choose (300, 400 :: Int)) $ \l ->
  let u = uuidN i
      reg' = applyTouches [(u, fromIntegral l)] reg
  in case Map.lookup u reg of
       Nothing -> reg' === reg
       Just _  -> let e = reg' Map.! u
                  in srSenderLid e === Just (fromIntegral l) .&&. not (srDormant e) .&&. srRetryAt e === 0
                     .&&. srBackoff e === retryMin

-- 9. Repeated misses: the wait doubles from retryMin and never exceeds retryMax.
prop_backoff :: Property
prop_backoff = forAll (choose (1, 12)) $ \n ->
  let e0 = SenderRt [] Nothing False 0 Nothing 0 retryMin False
      es = take n (iterate (backoffMiss 1000) e0)
      waits = map srBackoff es
  in conjoin [ counterexample (show waits) (w <= retryMax) | w <- waits ]
     .&&. last waits === min retryMax (retryMin * 2 ^ (n - 1))

-- 10. The selftest-found null-id case: "" (read as the NULL uuid) is dropped.
prop_nullDropped :: Property
prop_nullDropped = once (normaliseAnimList [("", 1), ("00000000-0000-0000-0000-000000000000", 2)] === [])

-- ===================================================================================================
-- PETS PLACEMENT (lane-PET-B 11-05). A worn pet root on point N with base rotation B: master composes
-- wRot = B * (J * L), wPos = jp + J * lp; the fix (a DRAW-class root only) composes in the point's frame,
-- wRot = J * B * L, wPos = jp + J * (B * lp). Everything else must stay bit for bit.
-- ===================================================================================================

ppAvLid, ppRootLid :: Word32
ppAvLid = 100
ppRootLid = 200

-- | A bare object: every field the resolve does not read is neutral.
ppBare :: Word32 -> Word8 -> Word32 -> Word8 -> SceneObject
ppBare lid pc parent st = SceneObject
  { soLocalID = lid, soFullID = uuidN (fromIntegral lid), soPCode = pc, soMaterial = 0, soClickAction = 0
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

-- | The State byte carries the attach point nibble-swapped (the swap is its own inverse).
ppState :: Word8 -> Word8
ppState p = (p `shiftL` 4) .|. (p `shiftR` 4)

type PPQ = (Float, Float, Float, Float)   -- x y z w
type PPV = (Float, Float, Float)

-- | One case: wearer pos/rot, attach point, the root's sculptType class (0 plain, 0x80 marked = hide
-- class, 0xC0 marked + draw bit), the root's local pos/rot, and one joint answer for every joint.
data PPCase = PPCase { pcAvPos :: PPV, pcAvRot :: PPQ, pcPoint :: Word8, pcClass :: Word8
                     , pcLocPos :: PPV, pcLocRot :: PPQ, pcJoint :: Maybe (PPV, PPQ, PPV) }
  deriving (Show)

ppScene :: PPCase -> (Map.Map Word32 SceneObject, SceneObject)
ppScene c =
  let (ax, ay, az) = pcAvPos c; (arx, ary, arz, arw) = pcAvRot c
      (lx, ly, lz) = pcLocPos c; (lrx, lry, lrz, lrw) = pcLocRot c
      av = (ppBare ppAvLid 47 0 0) { soPosX = ax, soPosY = ay, soPosZ = az
                                   , soRotX = arx, soRotY = ary, soRotZ = arz, soRotW = arw }
      root = (ppBare ppRootLid 9 ppAvLid (ppState (pcPoint c)))
               { soPosX = lx, soPosY = ly, soPosZ = lz
               , soRotX = lrx, soRotY = lry, soRotZ = lrz, soRotW = lrw, soSculptType = pcClass c }
  in (Map.fromList [(ppAvLid, av), (ppRootLid, root)], root)

ppJoints :: PPCase -> JointLookup
ppJoints c _ _ = case pcJoint c of
  Nothing -> Nothing
  Just ((px, py, pz), (qx, qy, qz, qw), (sx, sy, sz)) -> Just (V3 px py pz, Quaternion qw (V3 qx qy qz), V3 sx sy sz)

-- | The reference: master's attachment-branch expression, copied verbatim (frame = False), or the
-- frame rule the fix ships for a draw-class root on a base point (frame = True).
ppRef :: Bool -> JointLookup -> SceneObject -> SceneObject -> Maybe (Pos SL, Rot SL)
ppRef frame jl parent so = do
  let attachID = attachmentIDFromState (soState so)
  (jx, jy, jz) <- attachmentPelvisOffset attachID
  let avatarRot = Rot (Quaternion (soRotW parent) (V3 (soRotX parent) (soRotY parent) (soRotZ parent))) :: Rot SL
      renderZ = soPosZ parent - 0.5 * defaultBodySize + defaultPelvisToFoot
      renderRootPos = Pos (V3 (soPosX parent) (soPosY parent) renderZ) :: Pos SL
      identityRot = Rot (Quaternion 1 (V3 0 0 0)) :: Rot SL
      mAnim = do
        jointIdx <- attachmentJointIndex attachID
        (animPos, animRot, animScale) <- jl (soFullID parent) jointIdx
        (lox, loy, loz) <- attachmentJointLocalOffset attachID
        let V3 sx sy sz = animScale
        Just (animPos, animRot, V3 (sx * lox) (sy * loy) (sz * loz))
      (jointWorldPos, jointWorldRot) = case mAnim of
        Just (animPos, animRot, lo) ->
          let (attachPelvisPos, _) = childWorldTransform (Rot animRot) (Pos animPos) (Pos lo) identityRot
          in childWorldTransform avatarRot renderRootPos attachPelvisPos (Rot animRot)
        Nothing -> childWorldTransform avatarRot renderRootPos (Pos (V3 jx jy jz)) identityRot
      lp = Pos (V3 (soPosX so) (soPosY so) (soPosZ so)) :: Pos SL
      lr = Rot (Quaternion (soRotW so) (V3 (soRotX so) (soRotY so) (soRotZ so))) :: Rot SL
      (wPos0, wRot0) = childWorldTransform jointWorldRot jointWorldPos lp lr
  Just $ case attachmentPelvisRotation attachID of
    Just (rx, ry, rz, rw) ->
      let baseRot = Rot (Quaternion rw (V3 rx ry rz)) :: Rot SL
      in if frame then childWorldTransform (hamiltonProduct jointWorldRot baseRot) jointWorldPos lp lr
                  else (wPos0, hamiltonProduct baseRot wRot0)
    Nothing -> (wPos0, wRot0)

ppBits :: Maybe (Pos SL, Rot SL) -> Maybe [Word32]
ppBits = fmap (\(Pos (V3 a b c), Rot (Quaternion w (V3 x y z))) -> map castFloatToWord32 [a, b, c, x, y, z, w])

ppHasBase :: Word8 -> Bool
ppHasBase p = attachmentPelvisRotation p /= Nothing

ppDrawClass :: Word8
ppDrawClass = animeshSculptTypeBit .|. animeshDrawSculptTypeBit

genUnitQ :: Gen PPQ
genUnitQ = do
  (x, y, z, w) <- (,,,) <$> choose (-1, 1) <*> choose (-1, 1) <*> choose (-1, 1) <*> choose (-1, 1)
  let n = sqrt (x * x + y * y + z * z + w * w)
  if n < 0.1 then genUnitQ else pure (x / n, y / n, z / n, w / n)

genV :: Float -> Gen PPV
genV r = (,,) <$> choose (-r, r) <*> choose (-r, r) <*> choose (-r, r)

genCase :: Gen PPCase
genCase = PPCase <$> ((,,) <$> choose (0, 256) <*> choose (0, 256) <*> choose (0, 4000)) <*> genUnitQ
                 <*> elements ([1 .. 30] ++ [39 .. 55]) <*> elements [0, animeshSculptTypeBit, ppDrawClass]
                 <*> genV 1 <*> genUnitQ
                 <*> oneof [pure Nothing, (\a b s -> Just (a, b, s)) <$> genV 1 <*> genUnitQ
                                               <*> ((,,) <$> choose (0.5, 1.5) <*> choose (0.5, 1.5) <*> choose (0.5, 1.5))]

-- 11. (i) Haskell twin: every root on a base-less point resolves bit for bit as master; EVERY root on a
--     base point (1 / 2 / 9), of any class, resolves by the frame rule (ATTACH BASE ORDER 11-06, default
--     ON; until then only a draw-class root did).
prop_petHaskellRule :: Property
prop_petHaskellRule = forAll genCase $ \c ->
  let (objs, root) = ppScene c
      av = objs Map.! ppAvLid
      frame = ppHasBase (pcPoint c)
  in counterexample (show c) $
       ppBits (resolveWorldTransformAnimated (ppJoints c) objs root) === ppBits (ppRef frame (ppJoints c) av root)

-- | The C++ twin through the shipped export, rest pose (no joint buffer). (lid, column-major mm) rows.
ppCpp :: [SceneObject] -> IO [(Word32, [Float])]
ppCpp sos =
  let n = length sos
  in allocaBytes (n * resolveInputSize) $ \inP -> allocaBytes (n * outXformSize) $ \outP -> do
       forM_ (zip [0 ..] sos) $ \(i, so) ->
         poke (inP `plusPtr` (i * resolveInputSize) :: Ptr ResolveInput) (sceneObjectToResolveInput so)
       k <- c_scene_resolve_transforms inP (fromIntegral n) nullPtr 0 nullPtr nullPtr 0 outP (fromIntegral n)
       forM [0 .. fromIntegral k - 1] $ \i -> do
         let row = outP `plusPtr` (i * outXformSize) :: Ptr Word8
         lid <- peekByteOff row 0 :: IO Word32
         mm <- forM [0 .. 15] $ \j -> peekByteOff row (4 + 4 * j) :: IO Float
         pure (lid, mm)

-- | Haskell's resolve as the same column-major model matrix the C++ resolve writes.
ppHsMM :: Map.Map Word32 SceneObject -> SceneObject -> Maybe [Float]
ppHsMM objs root = case resolveWorldTransformAnimated noJointLookup objs root of
  Nothing -> Nothing
  Just (p, r) ->
    let V4 (V4 a0 b0 c0 tx) (V4 a1 b1 c1 ty) (V4 a2 b2 c2 tz) _ = buildModelMatrix p r (Scale (V3 1 1 1))
    in Just [a0, a1, a2, 0, b0, b1, b2, 0, c0, c1, c2, 0, tx, ty, tz, 1]

ppClose :: Float -> Float -> Bool
ppClose a b = abs (a - b) <= 5.0e-7 * max 1 (max (abs a) (abs b))

ppCppRoot :: Map.Map Word32 SceneObject -> IO (Maybe [Float])
ppCppRoot objs = lookup ppRootLid <$> ppCpp (Map.elems objs)

-- 12. Twin agreement: C++ == Haskell (rest pose) for every class and point, to a few ulps
--     (presence too: an unknown point is skipped by both).
prop_petTwinAgree :: Property
prop_petTwinAgree = forAll genCase $ \c0 -> ioProperty $ do
  let c = c0 { pcJoint = Nothing }
      (objs, root) = ppScene c
  cpp <- ppCppRoot objs
  let hs = ppHsMM objs root
  pure $ counterexample (show c ++ "\n hs=" ++ show hs ++ "\n cpp=" ++ show cpp) $
    case (hs, cpp) of
      (Nothing, Nothing) -> property True
      (Just h, Just k)   -> property (and (zipWith ppClose h k))
      _                  -> property False

-- 13. (i) C++ twin: the class changes nothing on any point, bit for bit (ATTACH BASE ORDER 11-06: every
--     root on a base point takes the frame rule, so draw, hide and plain roots resolve alike everywhere).
prop_petCppBitIdentity :: Property
prop_petCppBitIdentity = forAll genCase $ \c0 -> ioProperty $ do
  let c = c0 { pcJoint = Nothing }
      (objsD, _) = ppScene c { pcClass = ppDrawClass }
      (objsH, _) = ppScene c { pcClass = animeshSculptTypeBit }
      (objsP, _) = ppScene c { pcClass = 0 }
  d <- ppCppRoot objsD
  h <- ppCppRoot objsH
  p <- ppCppRoot objsP
  let w = fmap (map castFloatToWord32)
  pure $ counterexample (show c) $
    (w h === w p) .&&. (w d === w p)

-- | The two owner pets, from capture bytes (petb_const.py 35d97029, rest pose, last full update).
--   47ec869f (pet A of owner A, region A, point 9 spine) and e7ca7b7b (pet B of owner B, region B, point 1 chest).
ppOwnerPets :: [(String, PPCase)]
ppOwnerPets =
  [ ("47ec869f", PPCase (f3 0x428948a8 0x4340e24a 0x44fa7928) (f4 0x00000000 0x00000000 0x3f290547 0x3f40454e) 9
                        ppDrawClass (f3 0xb28ffffc 0x3de5eaab 0xbe873322)
                        (f4 0x3efffe92 0x3f0000b7 0xbf0000b7 0x3efffe92) Nothing)
  , ("e7ca7b7b", PPCase (f3 0x42337f82 0x43675f8a 0x41b6f85e) (f4 0xba1c0074 0x3a14006e 0x3f73e4a9 0x3e9b9709) 1
                        ppDrawClass (f3 0xbec84018 0x3e1c32ec 0x3e32f230)
                        (f4 0xbf26109c 0x3c860f85 0x3cde5188 0x3f42a90a) Nothing) ]
  where f3 a b c = (castWord32ToFloat a, castWord32ToFloat b, castWord32ToFloat c)
        f4 a b c d = (castWord32ToFloat a, castWord32ToFloat b, castWord32ToFloat c, castWord32ToFloat d)

-- | World up (local +Z) z component of a resolved rotation.
ppUpZ :: Maybe (Pos SL, Rot SL) -> Float
ppUpZ (Just (_, Rot (Quaternion _ (V3 x y _)))) = 1 - 2 * (x * x + y * y)
ppUpZ Nothing = -9

-- 14. (ii) The capture constants: the fix stands both owner pets upright (up z >= 0.98, both twins:
--     the C++ mm column 2's engine-Y is SL up z at unit scale); the pre-11-05 rule (ppRef False, base on
--     the LEFT) leaves them < 0.2.
prop_petOwnerUpright :: Property
prop_petOwnerUpright = once $ ioProperty $ do
  rs <- forM ppOwnerPets $ \(name, c) -> do
    let (objsD, rootD) = ppScene c
        upFix = ppUpZ (resolveWorldTransformAnimated noJointLookup objsD rootD)
        upOld = ppUpZ (ppRef False noJointLookup (objsD Map.! ppAvLid) rootD)
    cpp <- ppCppRoot objsD
    let upCpp = maybe (-9) (!! 9) cpp
    putStrLn ("[PETS-PLACEMENT] " ++ name ++ " upZ fix=" ++ show upFix ++ " cpp=" ++ show upCpp
              ++ " oldRule=" ++ show upOld)
    pure (counterexample name (upFix >= 0.98 .&&. upCpp >= 0.98 .&&. upOld < 0.2))
  pure (conjoin rs)

-- [PET-ANIMPOS] (PETS-ANIMPOS-LANDING-PAGE EDD496A7 sec 4): the pure core of the pet set-aside
-- (Viewer.PetAnimPos, driven by PaletteEngine.petAnimPosApply). Small owner / joint pools so
-- pets, stashes and merges collide.
genJointMap :: Gen (Map.Map Int (V3 Float))
genJointMap = Map.fromList <$> listOf ((,) <$> choose (0, 20) <*> (V3 <$> arbitrary <*> arbitrary <*> arbitrary))

genOvAll :: Gen (Map.Map LLUUID (Map.Map Int (V3 Float)))
genOvAll = Map.fromList <$> listOf ((,) <$> (uuidN <$> choose (0, 6)) <*> genJointMap)

genStash :: Gen (Map.Map LLUUID (Map.Map Int (V3 Float)))
genStash = Map.filter (not . Map.null) <$> genOvAll

genKeyedBy :: Gen (Map.Map LLUUID (Set.Set Int))
genKeyedBy = Map.fromList <$> listOf ((,) <$> (uuidN <$> choose (0, 6))
                                          <*> (Set.fromList <$> listOf (choose (0, 20))))

-- 15. Apply then unkey -> the map is the original and the stash is empty; after the apply no
--     pet's map holds a joint its pose keys.
prop_petPosUnkeyRestores :: Property
prop_petPosUnkeyRestores = forAll genKeyedBy $ \kb -> forAll genOvAll $ \ov ->
  let (ov1, st1) = petAnimPosAll kb ov Map.empty
      (ov2, st2) = petAnimPosAll (Set.empty <$ kb) ov1 st1
  in ov2 === ov .&&. st2 === Map.empty
     .&&. conjoin [ counterexample "keyed joint left in the map"
                      (Set.null (Set.intersection k (Map.keysSet (Map.findWithDefault Map.empty o ov1))))
                  | (o, k) <- Map.toList kb ]

-- 16. A non-pet owner (not in the keyed map) keeps its map and its stash exactly.
prop_petPosNonPetUnchanged :: Property
prop_petPosNonPetUnchanged = forAll genKeyedBy $ \kb -> forAll genOvAll $ \ov -> forAll genStash $ \st ->
  let (ov', st') = petAnimPosAll kb ov st
  in conjoin [ Map.lookup o ov' === Map.lookup o ov .&&. Map.lookup o st' === Map.lookup o st
             | o <- map uuidN [0 .. 6], not (Map.member o kb) ]

-- 17. Apply twice == apply once (what lets the driver skip a frame whose stamps are equal).
prop_petPosIdempotent :: Property
prop_petPosIdempotent = forAll genKeyedBy $ \kb -> forAll genOvAll $ \ov -> forAll genStash $ \st ->
  let r1 = petAnimPosAll kb ov st
  in uncurry (petAnimPosAll kb) r1 === r1

-- 18. A first-seen merge after an apply (Map.union new old: the new values win), then apply ==
--     apply to the merged original. A re-added keyed joint is set aside again with its new value.
prop_petPosRemerge :: Property
prop_petPosRemerge = forAll genKeyedBy $ \kb -> forAll genOvAll $ \ov ->
  forAll (uuidN <$> choose (0, 6)) $ \u -> forAll genJointMap $ \n ->
  let merge = Map.insertWith Map.union u n
      (ov1, st1) = petAnimPosAll kb ov Map.empty
  in petAnimPosAll kb (merge ov1) st1 === petAnimPosAll kb (merge ov) Map.empty

-- [PETROOT] P1 FIX (lane-PET-B 11-07): the engine's per-frame owner-root compose, reached through the shipped
-- exports with the objects in the engine store and the wearer bound as the frame loop binds it (drawn root =
-- render-Z, rest pose: no world-matrix buffer).
foreign import ccall "scene_attach_live_owner_roots"
  c_scene_attach_live_owner_roots :: Word32 -> Ptr Word32 -> Ptr Float -> Word32 -> IO Word32

-- | (lid, column-major mm) rows the engine composes for frame f after binding the wearer for frame bindF.
ppLiveRoots :: Map.Map Word32 SceneObject -> [Word32] -> Word32 -> Word32 -> IO [(Word32, [Float])]
ppLiveRoots objs owners bindF f = do
  mapM_ childSceneInsertRaw (Map.elems objs)
  let av = objs Map.! ppAvLid
      root7 = [ soPosX av, soPosY av, soPosZ av - 0.5 * defaultBodySize + defaultPelvisToFoot
              , soRotX av, soRotY av, soRotZ av, soRotW av ]
  withArray [ppAvLid] $ \lidsP -> withArray root7 $ \rootsP -> withArray [nullPtr] $ \wmsP ->
    sceneAttachLiveBind bindF lidsP rootsP wmsP 1
  withArrayLen owners $ \n p -> sceneAttachLiveOwnersSet p (fromIntegral n)
  allocaArray 8 $ \lidOut -> allocaArray (8 * 16) $ \mmOut -> do
    k <- c_scene_attach_live_owner_roots f lidOut mmOut 8
    forM [0 .. fromIntegral k - 1] $ \i -> do
      lid <- peekElemOff lidOut i
      mm <- peekArray 16 (mmOut `plusPtr` (i * 64))
      pure (lid, mm)

-- 19. The engine's live owner root == Haskell's (Viewer.Frame.DrawLoop.ownerRootM44, rest pose) for a worn
--     draw-class root on every point, to a few ulps; a hide-class or plain root, a lid not in the store and an
--     unbound frame give no row.
prop_petRootLiveAgree :: Property
prop_petRootLiveAgree = forAll genCase $ \c0 -> ioProperty $ do
  let c = c0 { pcJoint = Nothing }
      (objs, root) = ppScene c
      hs = DL.m44ColMajor <$> DL.ownerRootM44 noJointLookup objs root
  rows <- ppLiveRoots objs [ppRootLid, 999999] 7001 7001
  stale <- ppLiveRoots objs [ppRootLid] 7002 7003
  let draws = pcClass c == ppDrawClass
  pure $ counterexample (show c ++ "\n hs=" ++ show hs ++ "\n live=" ++ show rows) $
    (stale === []) .&&.
    case (draws, hs, rows) of
      (False, _, _)                       -> rows === []
      (True, Nothing, [])                 -> property True
      (True, Just h, [(lid, k)])          -> lid === ppRootLid .&&. property (and (zipWith ppClose h k))
      _                                   -> property False

-- [LIGHTDEPTH] (lane-BUG 11-26). d = parents from a prim up to its avatar (a worn root = d 1). Chain d hangs off
-- the wearer: root (point ldPoint) -> child -> ... -> tip, lids 5000 + 100 d + k (k = 0 the root), every link at
-- identity local pos / rot, so every chain's tip sits where its root sits.
ldPoint :: Word8
ldPoint = 6   -- Right Hand: a joint and a local offset, no base rotation

ldLid :: Int -> Int -> Word32
ldLid d k = fromIntegral (5000 + 100 * d + k)

ldChain :: Int -> [SceneObject]
ldChain d = [ ppBare (ldLid d k) 9 (if k == 0 then ppAvLid else ldLid d (k - 1)) (if k == 0 then ppState ldPoint else 0)
            | k <- [0 .. d - 1] ]

ldTip :: Int -> Word32
ldTip d = ldLid d (d - 1)

-- | The light rule before FIX-B, copied verbatim from app/OpenGirl.hs at a851cf5c5 (the NEG).
ldOldRule :: Map.Map Word32 SceneObject -> Int -> SceneObject -> Bool
ldOldRule objs fuel so''
  | fuel <= 0                = False
  | soParentID so'' == 0     = soPCode so'' == llPcodeAvatar
  | otherwise = case Map.lookup (soParentID so'') objs of
      Just p  -> ldOldRule objs (fuel - 1) p
      Nothing -> False

-- 20. FIX-B: a tip d parents below a standing or a SEATED wearer is avatar-rooted iff d <= 16; a world chain never.
--     NEG in the same run: the old rule says False for every seated case and for d >= 6, where the new bar wants True.
prop_lightDepthRule :: Property
prop_lightDepthRule = once $ conjoin
  [ counterexample ("d=" ++ show d ++ " seated=" ++ show seated) $
      (rootIsAvatarWithin attachLiveMaxParents objs tip === (d <= 16))
      .&&. (rootIsAvatarWithin attachLiveMaxParents objsW tipW === False)
      .&&. (ldOldRule objs 6 tip === (not seated && d <= 5))
  | d <- [1 .. 20], seated <- [False, True]
  , let seatLid = 4000
        av = ppBare ppAvLid 47 (if seated then seatLid else 0) 0
        objs = Map.fromList [ (soLocalID o, o) | o <- ppBare seatLid 9 0 0 : av : ldChain d ]
        world = [ ppBare (ldLid d k) 9 (if k == 0 then 0 else ldLid d (k - 1)) 0 | k <- [0 .. d - 1] ]
        objsW = Map.fromList [ (soLocalID o, o) | o <- world ]
        tip = objs Map.! ldTip d
        tipW = objsW Map.! ldTip d ]

foreign import ccall "scene_attach_live_batch"
  c_scene_attach_live_batch :: Word32 -> Ptr Word32 -> Word32 -> Ptr Float -> Ptr Word8 -> IO Word32

ldDepths :: [Int]
ldDepths = [2, 5, 6, 16, 17]

-- 21. FIX-A: the live compose, lights (scene_attach_live_world_pos) and draws (scene_attach_live_batch), at d 2 / 5 /
--     6 / 16 / 17 under a wearer whose attach joint is posed m >= 0.5 m (horizontal) off its rest place. PASS: d 2 is
--     composed and sits >= 0.4 m off the rest-pose resolve; d 5 / 6 / 16 are composed within 1e-5 m of d 2; d 17 is
--     not composed (the walk cap); each composed draw's translation is its light position in engine axes
--     (buildModelMatrix: SL (x, y, z) -> (-y, z, -x)). NEG: this exe on the pre-fix engine DLL (gather 4 rounds)
--     fails d 5 / 6 / 16 (not composed) with d 2 still composed.
prop_lightDepthLive :: Property
prop_lightDepthLive =
  forAll ((,,) <$> choose (10, 120) <*> choose (10, 120) <*> choose (20, 60)) $ \(ax, ay, az) ->
  forAll ((,) <$> choose (0, 2 * pi) <*> choose (0.5, 1.0)) $ \(th, m) -> ioProperty $ do
    let av = (ppBare ppAvLid 47 0 0) { soPosX = ax, soPosY = ay, soPosZ = az }
        objs = Map.fromList [ (soLocalID o, o) | o <- av : concatMap ldChain ldDepths ]
        jIdx = fromJust (attachmentJointIndex ldPoint)
        (px, py, pz) = fromJust (attachmentPelvisOffset ldPoint)
        (lx, ly, lz) = fromJust (attachmentJointLocalOffset ldPoint)
        (tx, ty, tz) = (px - lx + m * cos th, py - ly + m * sin th, pz - lz)
        wm = concat [ if j == jIdx then [1, 0, 0, tx, 0, 1, 0, ty, 0, 0, 1, tz, 0, 0, 0, 1] else replicate 16 0
                    | j <- [0 .. 159 :: Int] ]
        root7 = [ax, ay, az - 0.5 * defaultBodySize + defaultPelvisToFoot, 0, 0, 0, 1]
        frame = 7101 :: Word32
        tips = map ldTip ldDepths
        rest2 = fmap (\(Pos (V3 a b c), _) -> [a, b, c])
                     (resolveWorldTransformAnimated noJointLookup objs (objs Map.! ldTip 2))
        want = [True, True, True, True, False]
        near a b = length a == 3 && length b == 3 && and (zipWith (\x y -> abs (x - y) <= 1.0e-5) a b)
        gap a b = sqrt (sum (zipWith (\x y -> (x - y) * (x - y)) a b))
    mapM_ childSceneInsertRaw (Map.elems objs)
    _ <- withArray [fromIntegral jIdx :: Int32] $ \jp -> c_scene_resolve_set_attachment_joints jp 1
    withArray wm $ \wmP -> withArray [ppAvLid] $ \lidsP -> withArray root7 $ \rootsP -> withArray [wmP] $ \wmsP -> do
      sceneAttachLiveBind frame lidsP rootsP wmsP 1
      lights <- forM tips $ \lid -> allocaArray 3 $ \pL -> do
        ok <- sceneAttachLiveWorldPos frame lid pL
        ps <- peekArray 3 pL
        pure (ok /= 0, ps)
      (bOk, bPos) <- withArrayLen tips $ \n idsP -> allocaArray (n * 16) $ \matsP -> allocaArray n $ \okP -> do
        _ <- c_scene_attach_live_batch frame idsP (fromIntegral n) matsP okP
        oks <- peekArray n okP
        mats <- peekArray (n * 16) matsP
        pure (map (/= 0) oks, [ take 3 (drop (16 * i + 12) mats) | i <- [0 .. n - 1] ])
      let okL = map fst lights
          p2 = maybe [] snd (lookup 2 (zip ldDepths lights))
          d2Off = maybe False (\r -> length p2 == 3 && gap p2 r >= 0.4) rest2
          sameAsD2 = and [ near p p2 | (d, (_, p)) <- zip ldDepths lights, d `elem` [5, 6, 16] ]
          slToEng v = case v of { [x, y, z] -> [-y, z, -x]; _ -> [] }
          drawPos = and [ near bp (slToEng lp) | (o, bp, (_, lp)) <- zip3 bOk bPos lights, o ]
      pure $ counterexample ("lights ok=" ++ show okL ++ " draws ok=" ++ show bOk ++ " d2=" ++ show p2
                             ++ " rest=" ++ show rest2 ++ " pos=" ++ show (map snd lights)) $
        (okL === want)
        .&&. counterexample "d 2 is not >= 0.4 m off the rest-pose resolve" d2Off
        .&&. counterexample "d 5 / 6 / 16 not within 1e-5 m of d 2" sameAsD2
        .&&. (bOk === want)
        .&&. counterexample "a composed draw's translation != its light position" drawPos

-- ==== lane-HPFEED [FOLLOWGATHER-RACE] begin (2026-11-28) =========================================================
-- G1-global write-injection selftest (paper memory/lanes/lane-HPFEED_G1_RACE_SELFTEST_PAPER_2026-11-28.md E9BF5446,
-- Envy GLANCE OK). Test code only; the engine is the shipped G1 code (78d4903ce).
-- Run ONLY in its own mode, never inside the default run (the ORACLE / NEGCTL latches close at the first G1 call, and
-- NEGCTL perturbs the caller's outMats):
--   set OPENGIRL_FOLLOWGATHER_ORACLE=1 & set OPENGIRL_FOLLOWGATHER_NEGCTL=1 & animesh-anim-selftest --followgather-race +RTS -N2 -RTS
-- Exit 0 = PASS 5/5, 1 = FAIL, 2 = REFUSE (flags read back from the DLL != 1/1/1, no bound threads, or < 2 caps).
-- Threads: main = the render-thread role, the SOLE caller of scene_attach_live_bind / _batch / scene_follow_gather_stats.
-- The writer (forkOS) = the UDP-thread role, PIN_SOLE_FORCER(race-writer): it forces only its own SplitMix64 state and
-- counters, reads its lids from a C buffer main filled before the fork, and calls C++ only (scene_update_terse, the
-- store's unique lock). Shared with main: a stop IORef Bool (atomicWriteIORef, an evaluated constructor) and the done
-- MVar (counts forced with seq). No lazy value crosses threads.

foreign import ccall "scene_follow_gather_stats"
  c_scene_follow_gather_stats :: Ptr Word64 -> Word32 -> Ptr Double -> Ptr Word32 -> IO Word32

-- Counter order (scene_resolve.h): calls hits misses gensDiff idsDiff oCmp oRaced oRowMism oOutMism oNC negTicks
-- negQuiet negRowTrip negOutTrip negNoTarget oCmpHit oMismHit.
fgStatsRead :: IO ([Word64], [Word32])
fgStatsRead = allocaArray 17 $ \cP -> allocaArray 2 $ \mP -> allocaArray 3 $ \fP -> do
  _ <- c_scene_follow_gather_stats cP 17 mP fP
  cs <- peekArray 17 cP
  fl <- peekArray 3 fP
  pure (cs, fl)

fgSm :: Word64 -> (Word64, Word64)   -- SplitMix64: (output, next state)
fgSm s = let s' = s + 0x9E3779B97F4A7C15
             z1 = (s' `xor` (s' `shiftR` 30)) * 0xBF58476D1CE4E5B9
             z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
         in (z2 `xor` (z2 `shiftR` 31), s')

fgU11 :: Word64 -> Float   -- [-1, 1)
fgU11 r = 2 * (fromIntegral (r `shiftR` 40) / 16777216) - 1

fgOtherLids :: [Word32]
fgOtherLids = [ 9000 + k | k <- [0 .. 7] ]

fgRaceIds :: [Word32]
fgRaceIds = [ldTip 2, ldTip 5, ldTip 16, ldLid 16 7]

-- The writer: bursts of 1..4 terse writes (chain rows p 0.75, unrelated rows p 0.25), then a pause of 0..499 us that
-- yields on every turn (a GC-safe point; no non-allocating spin). pos fresh in [-1, 1)^3, rot a unit quaternion,
-- angVel (0.5, 0, 0) with p 1/8 (the compose refuses that row: the outOk compare), else 0. Returns (writes, chain).
fgWriter :: Ptr Word32 -> Int -> Ptr Word32 -> Int -> IO Bool -> Word64 -> IO (Int, Int)
fgWriter chainP nC otherP nO stopped = go 0 0
  where
    go w wc s = w `seq` wc `seq` do
      st <- stopped
      if st then pure (w, wc) else do
        let (rk, s1) = fgSm s
        (s2, w', wc') <- burst (1 + fromIntegral (rk `mod` 4) :: Int) s1 w wc
        let (rp, s3) = fgSm s2
        t0 <- getMonotonicTimeNSec
        pause (t0 + (rp `mod` 500) * 1000)
        go w' wc' s3
    pause dl = do
      t <- getMonotonicTimeNSec
      if t >= dl then pure () else yield >> pause dl
    burst :: Int -> Word64 -> Int -> Int -> IO (Word64, Int, Int)
    burst 0 s w wc = pure (s, w, wc)
    burst j s w wc = w `seq` wc `seq` do
      let (rPick, s1) = fgSm s
          onChain = nO == 0 || rPick `mod` 4 /= 0
          (rIdx, s2) = fgSm s1
          (rx, s3) = fgSm s2
          (ry, s4) = fgSm s3
          (rz, s5) = fgSm s4
          (q0, s6) = fgSm s5
          (q1, s7) = fgSm s6
          (q2, s8) = fgSm s7
          (q3, s9) = fgSm s8
          (ra, s10) = fgSm s9
          (a, b, c, d) = (fgU11 q0, fgU11 q1, fgU11 q2, fgU11 q3)
          nq = sqrt (a * a + b * b + c * c + d * d)
          (qx, qy, qz, qw) = if nq < 1.0e-3 then (0, 0, 0, 1) else (a / nq, b / nq, c / nq, d / nq)
          avx = if ra `mod` 8 == 0 then 0.5 else 0 :: Float
      lid <- if onChain then peekElemOff chainP (fromIntegral (rIdx `mod` fromIntegral nC))
                        else peekElemOff otherP (fromIntegral (rIdx `mod` fromIntegral nO))
      childSceneUpdateTerseRaw lid (fgU11 rx) (fgU11 ry) (fgU11 rz) 0 0 0 qx qy qz qw avx 0 0
      burst (j - 1) s10 (w + 1) (if onChain then wc + 1 else wc)

fgDiff :: [Word64] -> [Word64] -> [Integer]
fgDiff a b = zipWith (\x y -> fromIntegral y - fromIntegral x) a b

-- One case: a fresh store state, P1 = 100,000 ticks with the writer running, stop + join, P2 = 1,000 ticks.
-- (P1 was 20,000: ~80 ms of wall time, writes 780 / 820 < the 1,000 floor. Envy ruling (A) 11-28: only the tick count moves.)
-- PASS (paper sec 4) per case; every case prints one [FOLLOWGATHER-RACE] line, pass or fail.
prop_followGatherRace :: Property
prop_followGatherRace = noShrinking $ forAll (choose (1, maxBound :: Int)) $ \seedI -> ioProperty $ do
  let av = (ppBare ppAvLid 47 0 0) { soPosX = 64, soPosY = 64, soPosZ = 30 }
      chains = concatMap ldChain [2, 5, 16]
      others = [ ppBare l 9 0 0 | l <- fgOtherLids ]
      chainLids = ppAvLid : map soLocalID chains
      root7 = [64, 64, 30 - 0.5 * defaultBodySize + defaultPelvisToFoot, 0, 0, 0, 1] :: [Float]
      n = length fgRaceIds
      nC = length chainLids
      nO = length fgOtherLids
  mapM_ childSceneInsertRaw (av : chains ++ others)
  chainBuf <- mallocArray nC
  pokeArray chainBuf chainLids
  otherBuf <- mallocArray nO
  pokeArray otherBuf fgOtherLids
  stopRef <- newIORef False
  done <- newEmptyMVar
  (c0, c1, c2, wr) <- withArray fgRaceIds $ \idsP -> withArray [ppAvLid] $ \avP -> withArray root7 $ \rootsP ->
    allocaArray (n * 16) $ \matsP -> allocaArray n $ \okP -> do
      let tick f = sceneAttachLiveBind f avP rootsP nullPtr 1 >> c_scene_attach_live_batch f idsP (fromIntegral n) matsP okP
          ticks f0 k = forM_ [0 .. k - 1] $ \i -> tick (f0 + i)
      (s0, _) <- fgStatsRead
      let seed = fromIntegral seedI :: Word64
      _ <- seed `seq` nC `seq` nO `seq` forkOS (do
             r <- try (fgWriter chainBuf nC otherBuf nO (readIORef stopRef) seed) :: IO (Either SomeException (Int, Int))
             either (const (pure ())) (\(a, b) -> a `seq` b `seq` pure ()) r
             putMVar done r)
      ticks 8000000 100000
      atomicWriteIORef stopRef True
      r <- takeMVar done
      (s1, _) <- fgStatsRead
      ticks 8100000 1000
      (s2, _) <- fgStatsRead
      pure (s0, s1, s2, r)
  free chainBuf
  free otherBuf
  case wr of
    Left e -> pure (counterexample ("[FOLLOWGATHER-RACE] writer threw: " ++ show e) False)
    Right (writes, chainWrites) -> do
      let p1 = fgDiff c0 c1
          p2 = fgDiff c1 c2
          at xs i = xs !! i
          [calls1, hits1, miss1, gd1, id1, oc1, orc1, orm1, oom1, onc1, nt1, nq1, nrt1, not1, nnt1, och1, omh1] = p1
          [calls2, hits2, miss2, _, _, oc2, orc2, orm2, oom2, _, nt2, nq2, _, _, nnt2, _, omh2] = p2
          racedHits1 = hits1 - och1 - nq1
          line = "[FOLLOWGATHER-RACE] seed=" ++ show seedI
            ++ " P1 calls=" ++ show calls1 ++ " hits=" ++ show hits1 ++ " misses=" ++ show miss1
            ++ " gensDiff=" ++ show gd1 ++ " idsDiff=" ++ show id1 ++ " oCmp=" ++ show oc1 ++ " oCmpHit=" ++ show och1
            ++ " oRaced=" ++ show orc1 ++ " racedHits=" ++ show racedHits1 ++ " oRowMism=" ++ show orm1
            ++ " oOutMism=" ++ show oom1 ++ " oNC=" ++ show onc1 ++ " oMismHit=" ++ show omh1
            ++ " negTicks=" ++ show nt1 ++ " negQuiet=" ++ show nq1 ++ " negRowTrip=" ++ show nrt1
            ++ " negOutTrip=" ++ show not1 ++ " negNoTarget=" ++ show nnt1
            ++ " writes=" ++ show writes ++ " chainWrites=" ++ show chainWrites
            ++ " | P2 calls=" ++ show calls2 ++ " hits=" ++ show hits2 ++ " misses=" ++ show miss2
            ++ " oCmp=" ++ show oc2 ++ " oRaced=" ++ show orc2 ++ " oRowMism=" ++ show orm2 ++ " oOutMism=" ++ show oom2
            ++ " oMismHit=" ++ show omh2 ++ " negQuiet=" ++ show nq2
            ++ " negTicks=" ++ show nt2 ++ " negNoTarget=" ++ show nnt2   -- Envy ruling (A) 3: P2 NEG witness, printed only
          chk name ok = counterexample ("FAIL " ++ name) ok
      putStrLn line
      pure $ counterexample line $ conjoin
        [ chk "P1 oRaced >= 1" (orc1 >= 1)
        , chk "P1 oRowMism = 0" (orm1 == 0), chk "P1 oOutMism = 0" (oom1 == 0), chk "P1 oMismHit = 0" (omh1 == 0)
        , chk "P1 oCmpHit >= 100" (och1 >= 100), chk "P1 oCmp - oCmpHit >= 5" (oc1 - och1 >= 5)
        , chk "P1 writes >= 1000" (writes >= 1000), chk "P1 chainWrites >= 500" (chainWrites >= 500)
        , chk "P1 calls = oCmp + oRaced + negQuiet" (calls1 == oc1 + orc1 + nq1)
        , chk "P1 negQuiet >= 5" (nq1 >= 5), chk "P1 negRowTrip = negQuiet" (nrt1 == nq1)
        , chk "P1 negOutTrip = negQuiet" (not1 == nq1)
        , chk "P2 misses <= 1" (miss2 <= 1), chk "P2 hits >= calls - 1" (hits2 >= calls2 - 1)
        , chk "P2 oRaced = 0" (orc2 == 0)
        , chk "P2 oRowMism = oOutMism = oMismHit = 0" (orm2 == 0 && oom2 == 0 && omh2 == 0)
        , chk "P2 calls = oCmp + oRaced + negQuiet" (calls2 == oc2 + orc2 + nq2)
        , chk "counters read" (length p1 == 17 && length p2 == 17 && at p1 0 >= 0) ]

-- The mode switch: a no-op unless argv is exactly ["--followgather-race"]; then it runs the race mode and exits.
fgRaceModeOrContinue :: IO ()
fgRaceModeOrContinue = do
  args <- getArgs
  unless (args /= ["--followgather-race"]) $ do
    (_, fl) <- fgStatsRead
    caps <- getNumCapabilities
    putStrLn ("[FOLLOWGATHER-RACE] flags on/oracle/negctl=" ++ show fl ++ " caps=" ++ show caps
              ++ " boundThreads=" ++ show rtsSupportsBoundThreads)
    let refuse why = putStrLn ("[FOLLOWGATHER-RACE] REFUSE: " ++ why) >> exitWith (ExitFailure 2)
    unless (fl == [1, 1, 1]) $ refuse "flags != 1/1/1 (launch env needs OPENGIRL_FOLLOWGATHER_ORACLE=1 + _NEGCTL=1)"
    unless rtsSupportsBoundThreads $ refuse "no bound threads (link with -threaded)"
    unless (caps >= 2) $ refuse "caps < 2 (run with +RTS -N2 -RTS)"
    r <- quickCheckWithResult stdArgs { maxSuccess = 5 } prop_followGatherRace
    if isSuccess r then putStrLn "[FOLLOWGATHER-RACE] PASS 5/5" >> exitWith ExitSuccess
                   else putStrLn "[FOLLOWGATHER-RACE] FAIL" >> exitWith (ExitFailure 1)
-- ==== lane-HPFEED [FOLLOWGATHER-RACE] end ==========================================================================

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  fgRaceModeOrContinue   -- lane-HPFEED [FOLLOWGATHER-RACE]: a no-op unless argv = ["--followgather-race"]
  rs <- mapM (\(name, p) -> putStrLn ("== " ++ name) >> quickCheckWithResult stdArgs { maxSuccess = 300 } p)
          [ ("mergeLatestKeepsOwner", prop_mergeLatestKeepsOwner)
          , ("capKeepsNewest", prop_capKeepsNewest)
          , ("ownerUnion", prop_ownerUnion)
          , ("applyIdempotent", prop_applyIdempotent)
          , ("normalise", prop_normalise)
          , ("mergeWakes", prop_mergeWakes)
          , ("killsDormant", prop_killsDormant)
          , ("touchWakes", prop_touchWakes)
          , ("backoff", prop_backoff)
          , ("nullDropped", prop_nullDropped)
          , ("petHaskellRule", prop_petHaskellRule)
          , ("petTwinAgree", prop_petTwinAgree)
          , ("petCppBitIdentity", prop_petCppBitIdentity)
          , ("petOwnerUpright", prop_petOwnerUpright)
          , ("petPosUnkeyRestores", prop_petPosUnkeyRestores)
          , ("petPosNonPetUnchanged", prop_petPosNonPetUnchanged)
          , ("petPosIdempotent", prop_petPosIdempotent)
          , ("petPosRemerge", prop_petPosRemerge)
          , ("petRootLiveAgree", prop_petRootLiveAgree)
          , ("lightDepthRule", prop_lightDepthRule)
          , ("lightDepthLive", prop_lightDepthLive) ]
  unless (all isSuccess rs) exitFailure
  putStrLn "[ANIMESH-ANIM-SELFTEST] all properties passed"
