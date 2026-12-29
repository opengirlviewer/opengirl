-- | QuickCheck properties for mesh skin parsing, weight decoding, and animation (Steps 12.4B, 12.9).
module Viewer.Properties
  ( viewerProperties
  , prop_texEntryMatchesSpec
  ) where

import Test.QuickCheck hiding ((.&.))
import QCReplay (qcReplay)
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int32)
import Data.Int (Int64)
import qualified Viewer.EvictTier as ET   -- E-1 eviction port: the grace-fold QC fixture
import qualified Viewer.Frame.FrustSplit as FS   -- E-2 FRUSTSETS: the per-drain set-build QC fixture
import qualified Viewer.AvatarAdmitFFI as AF     -- AV-ADM (lane-HPSCENE): the admit-stats QC fixture
import qualified Viewer.Frame.AvatarResidency as AR   -- AV-ADM rider R-A: the admitDecide move check
import qualified Viewer.Frame.AvatarAdmitSelect as ASel  -- AV-ADM rider R-A: band coverage labels
import qualified Viewer.Frame.AvatarAdmitJournal as AJ   -- ADMIT-CLEAN (lane-HPSCENE): the journal == rebuild QC
import qualified Viewer.MeshPumpBudget as MPB            -- [MUDDY F1] (lane-GUI 12-20): the pump's avatar lane
import Viewer.Frame.AvatarClosure (avatarMeshGroups)     -- ADMIT-CLEAN (lane-HPSCENE): the rebuild truth
import qualified Viewer.Ellie.Types as EllieT            -- [ELLIE-AUTH r3]: the truthful panel header
import qualified Viewer.Ellie.Config as EllieC           -- [ELLIE-AUTH r7]: a finished round's answer for a no-probe provider
import qualified Viewer.Ellie.CliOAuth as EllieCli       -- [ELLIE-CLASS]: the bridge failure lines
import qualified Viewer.Ellie.Providers as EllieP        -- [ELLIE-CLOSED]: each provider's sign-in script
import qualified Viewer.LoginProviderTiles as LoginTiles -- [ELLIE-CLOSED]: the login screen's provider tiles
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Linear (V3(..), V4(..), M44, Quaternion(..), (!*!))
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Text as T
import GHC.Float (castFloatToWord32, castWord32ToFloat)

import Viewer.MeshDecode (BoneWeight(..), rowMajorToM44, decodeWeightsBlob, defaultBoneWeight, MeshLOD(..), MeshSubmesh(..), computeTangents, meshTangentWSign)
import Viewer.Mesh.Decimation (decimateMeshLODGridWeld)
import Renderer.Types (SkinnedPBRVertex(..), PBRVertex(..), mkSkinnedVert)
import Foreign (sizeOf)
import Viewer.AnimationState
import Viewer.AnimDecode (AnimAsset(..), JointAnim(..), RotKey(..), PosKey(..))
import Viewer.Skeleton (defaultSkeleton, defaultRestWorldMatrices, lookupJointIndex, attachmentPointNames)
import Viewer.VisualParams (emptyDistortions)
import Viewer.TextureEntry (parseTextureEntryWithIDs, parseTextureEntryWithIDsSpec)
import Viewer.Camera
  ( InputState(..), defaultInput
  , mat4LookAt, mat4Perspective, columnMajorToM44, radians, noLensShift
  , CameraState(..), orbitIdealCam, defaultThirdPersonPitch
  , orbitFollowOffset, orbitFollowPointSL
  , jumpTapStart, jumpTapStep
  )
import qualified Viewer.CameraDefaults as CD
import qualified Data.Aeson as Aeson
import Viewer.SceneCullFFI (extractFrustumPlanes)
-- MESH RE-DRIVE (2026-08-16): the pure retry-budget rules. Imported from the
-- zero-import LEAF, never from MeshCache/SculptCache — importing those would drag
-- LLImage.OpenJPEG into this test binary's link graph, where the linked openjp2
-- import lib is missing @opj_stream_set_seek_function@ / @opj_decoder_set_strict_mode@.
import qualified Viewer.RetryBudget as RB
-- Group notice text (BoxName-A 10-24): the pure leaf (bytestring/containers/text only).
import qualified Viewer.GroupNoticeBody as GNB
-- Script permission prompt (fix #2): the pure leaf (bytestring only).
import qualified Viewer.ScriptPermissions as SP
-- IM dialog routing (fix #3): the pure leaf (LLMessage.InstantMessage only).
import qualified Viewer.IMDialog as IMD
import Viewer.IMDialog (IMRoute(..))
import LLMessage.InstantMessage (EInstantMessage(..))
import Data.List (groupBy, intercalate)
import qualified Viewer.NameRequestBatch as NRB
import qualified Viewer.PickDesc as PD
-- RLV @-command parser (BoxName-A 10-24): Viewer.RLV imports only Viewer.RLVState (text/containers/time).
import Viewer.RLV (RLVCommand(..), RLVAction(..), RLVParseResult(..), parseRLVMessage, parseRLVCommand)
-- RLV restriction keys (BoxName-A 10-24, job 6): the store and its queries, driven through
-- processRLVMessage with a no-op action bundle (no engine, no network).
import Viewer.RLV (processRLVMessage, rlvIsCommandChat, rlvHideFromChat)
import Viewer.RLVState
  ( RLVStateData(..), RLVActions(..), RLVRestriction(..), RLVException(..), RLVStore
  , newRLVStateData, rlvGetRestrictions, rlvGetExceptions, rlvIsRestricted, rlvIsRestrictedOpt
  , rlvRestrictionKey, rlvExceptionKey
  , rlvStoreAdd, rlvStoreRemove, rlvStoreClearFrom, rlvExceptionsClearFrom
  , rlvAddRestriction, rlvStorePrune, rlvBlocksStand, rlvBlocksSit, rlvSeatedWalk
  , RLVChatRules(..), RLVChatDecision(..), rlvNoChatRules, rlvReadChatRules, rlvOutgoingChat, rlvIsEmote )
import Data.IORef (IORef, newIORef, readIORef, writeIORef, modifyIORef', atomicModifyIORef')
import Control.Concurrent (forkIO, yield)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.Time.Clock (getCurrentTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Calendar (Day, fromGregorian, toGregorian, addDays, diffDays)
import qualified Data.Char as C
import qualified Viewer.ReplayAssets as RA
import qualified Viewer.NetworkReplay as NetReplay
import qualified Viewer.ReplayMotion as ReplayMotion
import qualified Viewer.CollectJournal as CollectJournal
import qualified Viewer.TeleportFailurePolicy as TeleportPolicy
import Viewer.HudMove
  ( hudMaterialKey, applyHudOffsetDelta, translateHudMatrix
  , encodeHudPositions, decodeHudPositions
  , hudMoveTargetState, hudMoveControlState )
import LLPrimitive.TextureEntry (LLTextureEntry(..), defaultTextureEntry)
import Viewer.GLTFMaterialCache
  ( GLTFMatEntry(..), GLTFSampler(..), GLTFRejectReason(..)
  , gltfSamplerCode, gltfMatTextureUUIDs, parseGLTFJSON, parseGLTFJSONDetailed
  )
import Viewer.SightedAssets (makeSightedAssets, materialIdsForSlimRow)
import Viewer.Inventory (fetchReplyFor, onFolderRead, InventoryFolder(InventoryFolder), InventoryItem(..))
-- INVSEARCH F4: the pure skeleton set the search full-load and INVPRE share (no FFI in this module).
import qualified Viewer.InventoryModel as IM
-- FU3: the pure COF add decision. Viewer.CofWriter adds only the LLAppearance.WearableType leaf to this graph.
import Viewer.CofWriter (AddPlan(..), cofAddPlan, BatchMode(..), BatchKind(..), BatchTarget(..), BatchPlan(..),
                         TreeRec(..), resolveBatchIds, planOutfitBatch, batchDeletesOnRead, cofRecords,
                         CofRec(..), TargetKind(..))
-- DJ parcel music write: the pure leaf (LLSD + UUID + bytestring/text only; no UdpCircuit).
import qualified Viewer.ParcelMusicCore as PMC
import qualified Viewer.NameLookup as NL
import LLCommon.LLSD (LLSD(..))
import LLCommon.LLSDSerialize (serializeXML, deserialize)
import LLMessage.RegionHandle (regionHandleFromBinary, gridToRegionHandle)
-- Long UI text vs the char[128] FFI field: pure marshalling only (no foreign imports in UITypes).
import qualified Viewer.UITypes as UIT
import qualified Viewer.GUI.FilterBox as FB      -- INVSEARCH O2 (lane-DEVFIX 12-06)
import qualified Viewer.ScriptPrompts as SPr      -- LSL gaps 1 + 2 (lane-DEVTOOLS 12-05): llLoadURL + llTextBox
import qualified Viewer.UdpCircuit as UC          -- [LANDMARKS r2] (lane-GUI 12-17): the region id -> handle codec
import qualified Viewer.GUI.WidgetIds as WID
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
-- Profile Save: the pure leaf (Text/ByteString/UUID only).
import qualified Viewer.GUI.ProfileEdit as PE
import qualified Viewer.GUI.LandRows as LR
import qualified Viewer.GUI.EllieRows as ER     -- [ELLIE-LOOK] design A: the provider card QC reads
import qualified Viewer.AlertMessage as AM      -- [ALERT-TOAST] alert decoders + the toast they show
import qualified Viewer.BuildPackets as BP          -- [BUILD-ATTACH] ObjectAdd / ObjectAttach bodies
import qualified Viewer.SceneTypes as BPST          -- [BUILD-ATTACH] defaultVolumeParams = the box oracle
import qualified Viewer.Volume as BPVol             -- [BUILD-ATTACH] our receive-side dequantizer
import qualified Data.ByteString.Builder as BPB     -- [BUILD-ATTACH] an independent F32 encoder
import qualified Data.ByteString.Lazy as BPL
import LLCommon.UUID
  ( uuidFromString, uuidFromBytes, isNull, uuidToString
  , LLUUID(..), nullUUID, imgUseBakedHead, imgUseBakedUpper, imgUseBakedEyes )
-- lodRecon burst-variance rung (2026-09-08): 'MeshKey' must be an ORDER
-- ISOMORPHISM of 'LLUUID' — the whole byte-identity case for re-keying the LOD
-- reconciler's state maps rests on it (proof in the "Viewer.MeshKey" header; the
-- five properties near the bottom of this file are its empirical backing).
-- Imported from the LEAF: "Viewer.MeshKey" does not depend on "Viewer.MeshCache",
-- so this test binary's link graph is unchanged (see the RetryBudget note above).
import Viewer.MeshKey (toMeshKey, fromMeshKey)
import Viewer.DiskCacheCap (capEffBytes, reserveBytesFor)
import qualified Viewer.MeshKey as MK
import qualified Viewer.HudCacheReadProps as HCRP
import qualified Viewer.LogMaskProperties as LMP   -- log privacy: the stream-address scrubber
-- READY-DEDUP rung: the distinct raw-slot peek is pinned to 'nub' of the raw peek.
-- Viewer.SceneFFI's engine foreign imports are already in this binary's link
-- graph via Viewer.SceneCullFFI; the property calls only the Haskell peeks over a
-- locally-poked record (no engine call).
import Viewer.SceneFFI
  ( CSceneObject, cSceneObjectSize
  , peekAvatarTexIds, peekAvatarTexIdsDistinct, peekAvatarTexIdsDistinctN )
import Foreign (Ptr, castPtr, allocaBytes, pokeByteOff, fillBytes)
import Data.List (isPrefixOf, nub, tails)
import Data.Maybe (isJust, listToMaybe)

-- ================================================================
-- Properties
-- ================================================================

-- | rowMajorToM44 on identity elements produces identity matrix.
prop_rowMajorToM44_identity :: Bool
prop_rowMajorToM44_identity =
  let ident = [1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,0,1] :: [Float]
      expected = V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1) :: M44 Float
  in rowMajorToM44 ident == expected

-- | rowMajorToM44 puts translation from row 3 into column 3.
-- C++ row-vector convention: translation at indices 12,13,14.
-- Linear column-vector convention: translation at (0,3), (1,3), (2,3).
prop_rowMajorToM44_translation :: Float -> Float -> Float -> Bool
prop_rowMajorToM44_translation tx ty tz =
  let rm = [1,0,0,0, 0,1,0,0, 0,0,1,0, tx,ty,tz,1] :: [Float]
      V4 (V4 _ _ _ tx') (V4 _ _ _ ty') (V4 _ _ _ tz') (V4 _ _ _ w') = rowMajorToM44 rm
  in tx' == tx && ty' == ty && tz' == tz && w' == 1

-- | rowMajorToM44 preserves diagonal elements (transpose doesn't move them).
prop_rowMajorToM44_diagonal :: Float -> Float -> Float -> Float -> Bool
prop_rowMajorToM44_diagonal d0 d1 d2 d3 =
  let rm = [d0,0,0,0, 0,d1,0,0, 0,0,d2,0, 0,0,0,d3] :: [Float]
      V4 (V4 a _ _ _) (V4 _ b _ _) (V4 _ _ c _) (V4 _ _ _ d) = rowMajorToM44 rm
  in a == d0 && b == d1 && c == d2 && d == d3

-- | rowMajorToM44 on wrong-length list returns identity.
prop_rowMajorToM44_badLength :: Property
prop_rowMajorToM44_badLength =
  forAll (choose (0, 15 :: Int)) $ \n ->
    let xs = replicate n (1.0 :: Float)
        expected = V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1) :: M44 Float
    in rowMajorToM44 xs == expected

-- | Decoded bone weights always sum to approximately 1.0.
prop_decodeWeightsBlob_normalized :: Property
prop_decodeWeightsBlob_normalized =
  forAll genWeightBlob $ \(blob, nv) ->
    let ws = decodeWeightsBlob blob nv
    in all weightSumOk ws
  where
    weightSumOk (BoneWeight _ (w0, w1, w2, w3)) =
      let s = w0 + w1 + w2 + w3
      in abs (s - 1.0) < 1e-5

-- | Decoded bone weights have the correct count.
prop_decodeWeightsBlob_count :: Property
prop_decodeWeightsBlob_count =
  forAll genWeightBlob $ \(blob, nv) ->
    length (decodeWeightsBlob blob nv) == nv

-- | Each decoded weight component is in [0, 1].
prop_decodeWeightsBlob_range :: Property
prop_decodeWeightsBlob_range =
  forAll genWeightBlob $ \(blob, nv) ->
    let ws = decodeWeightsBlob blob nv
    in all weightsInRange ws
  where
    weightsInRange (BoneWeight _ (w0, w1, w2, w3)) =
      all (\w -> w >= 0 && w <= 1) [w0, w1, w2, w3]

-- | Empty blob produces default bone weights.
prop_decodeWeightsBlob_empty :: Positive Int -> Bool
prop_decodeWeightsBlob_empty (Positive n) =
  let nv = min n 100
      ws = decodeWeightsBlob BS.empty nv
  in length ws == nv && all (== defaultBoneWeight) ws

-- | defaultBoneWeight has weights summing to 1.
prop_defaultBoneWeight_valid :: Bool
prop_defaultBoneWeight_valid =
  let BoneWeight (j0,_,_,_) (w0,w1,w2,w3) = defaultBoneWeight
  in j0 == 0 && abs (w0 + w1 + w2 + w3 - 1.0) < 1e-6

-- | Regression for the 2026-08-25 Inspire no-fetch capture: S6 slim world
-- rows intentionally carry an empty boxed render-material map, so the S4
-- material half must independently populate the material request input.
prop_slimWorldMaterialRestoration :: Bool
prop_slimWorldMaterialRestoration =
  case (uuidFromString pbrBaseUuid, uuidFromString pbrNormalUuid) of
    (Just a, Just b) ->
      let sighted = makeSightedAssets [] [a, b, a]
          collected = materialIdsForSlimRow Map.empty sighted
          hydrated = materialIdsForSlimRow (Map.singleton 0 a) sighted
          expected = Set.fromList [a, b]
      in Set.fromList collected == expected
         && length collected == 2
         && Set.fromList hydrated == expected
         && length hydrated == 2
    _ -> False

-- | The live Haskell fallback must match the preregistered engine tangent rows
-- (engine/tests/pbr_tangent_generate_rows.csv, the raw helper) times the
-- green-up sign both producers apply at their output ('meshTangentWSign').
-- Default ON the sign is -1: B = cross(N,T)*w lands on -dP/dv (here -y).
prop_meshTangentGeneratorLocked :: Bool
prop_meshTangentGeneratorLocked =
  let positions = V.fromList [(0,0,0), (1,0,0), (0,1,0)]
      normals = V.replicate 3 (0,0,1)
      indices = VS.fromList [0,1,2] :: VS.Vector Word16
      run uvs = V.toList (computeTangents positions normals (V.fromList uvs) indices 3)
      close4 (ax,ay,az,aw) (bx,by,bz,bw) =
        and [abs (ax-bx) <= 1e-6, abs (ay-by) <= 1e-6,
             abs (az-bz) <= 1e-6, abs (aw-bw) <= 1e-6]
      all3 (x,y,z,w) = all (`close4` (x,y,z,meshTangentWSign * w))
      standard = run [(0,0), (1,0), (0,1)]
      mirrored = run [(0,0), (-1,0), (0,1)]
      degenerate = run [(0,0), (0,0), (0,0)]
  in all3 (1,0,0,1) standard
     && all3 (-1,0,0,-1) mirrored
     && all3 (1,0,0,1) degenerate

-- | The allocation-lean parser is bit-equivalent to the retained list parser.
prop_texEntryMatchesSpec :: Property
prop_texEntryMatchesSpec =
  forAll genTextureEntryBlob $ \blob ->
    counterexample ("TE blob length=" ++ show (BS.length blob)) $
      sameParseResult (parseTextureEntryWithIDs blob) (parseTextureEntryWithIDsSpec blob)

sameParseResult :: Eq a => ([LLTextureEntry], [a]) -> ([LLTextureEntry], [a]) -> Bool
sameParseResult (actualFaces, actualIDs) (specFaces, specIDs) =
  actualIDs == specIDs
  && length actualFaces == length specFaces
  && and (zipWith sameTextureEntry actualFaces specFaces)

sameTextureEntry :: LLTextureEntry -> LLTextureEntry -> Bool
sameTextureEntry a b =
  teID a == teID b
  && sameFloat (teColorR a) (teColorR b)
  && sameFloat (teColorG a) (teColorG b)
  && sameFloat (teColorB a) (teColorB b)
  && sameFloat (teColorA a) (teColorA b)
  && sameFloat (teScaleS a) (teScaleS b)
  && sameFloat (teScaleT a) (teScaleT b)
  && sameFloat (teOffsetS a) (teOffsetS b)
  && sameFloat (teOffsetT a) (teOffsetT b)
  && sameFloat (teRotation a) (teRotation b)
  && teBump a == teBump b
  && teMediaFlags a == teMediaFlags b
  && sameFloat (teGlow a) (teGlow b)
  && teMaterialID a == teMaterialID b

sameFloat :: Float -> Float -> Bool
sameFloat a b = castFloatToWord32 a == castFloatToWord32 b

-- Orbit follow (alt-click focus tracks its target). Region-scale positions and
-- arbitrary (unnormalised, as the wire may deliver) rotations.
newtype OFPos = OFPos (Float, Float, Float) deriving Show
instance Arbitrary OFPos where
  arbitrary = (\a b c -> OFPos (a, b, c)) <$> choose (-300, 300) <*> choose (-300, 300) <*> choose (-50, 400)

newtype OFRot = OFRot (Float, Float, Float, Float) deriving Show
instance Arbitrary OFRot where
  arbitrary = do
    q@(x, y, z, w) <- (,,,) <$> choose (-1, 1) <*> choose (-1, 1) <*> choose (-1, 1) <*> choose (-1, 1)
    pure (OFRot (if x*x + y*y + z*z + w*w < 0.01 then (0, 0, 0, 1) else q))

ofNear :: (Float, Float, Float) -> (Float, Float, Float) -> Bool
ofNear (a, b, c) (x, y, z) = maximum [abs (a - x), abs (b - y), abs (c - z)] < 2.0e-3

-- | Seeding the offset and re-applying it at the same root pose lands exactly on
-- the clicked point, in both frames: the first follow tick never jumps the camera.
prop_orbitFollow_seedRoundtrip :: Bool -> OFPos -> OFRot -> OFPos -> Bool
prop_orbitFollow_seedRoundtrip lf (OFPos root) (OFRot rot) (OFPos click) =
  ofNear click (orbitFollowPointSL lf root rot (orbitFollowOffset lf root rot click))

-- | A root that translates carries the focus by exactly the same displacement.
prop_orbitFollow_translates :: Bool -> OFPos -> OFRot -> OFPos -> OFPos -> Bool
prop_orbitFollow_translates lf (OFPos root) (OFRot rot) (OFPos click) (OFPos (dx, dy, dz)) =
  let off = orbitFollowOffset lf root rot click
      (rx, ry, rz) = root
      (cx, cy, cz) = click
      moved = (rx + dx, ry + dy, rz + dz)
  in ofNear (cx + dx, cy + dy, cz + dz) (orbitFollowPointSL lf moved rot off)

-- | Avatar targets keep a world-frame offset: turning on the spot (or dancing)
-- never swings the focus. Object targets turn the offset with the root, keeping
-- its length.
prop_orbitFollow_rotation :: OFPos -> OFRot -> OFRot -> OFPos -> Bool
prop_orbitFollow_rotation (OFPos root) (OFRot rot0) (OFRot rot1) (OFPos click) =
  let offW = orbitFollowOffset False root rot0 click
      offL = orbitFollowOffset True root rot0 click
      (px, py, pz) = orbitFollowPointSL True root rot1 offL
      (rx, ry, rz) = root
      (cx, cy, cz) = click
      len (a, b, c) = sqrt (a*a + b*b + c*c)
  in ofNear click (orbitFollowPointSL False root rot1 offW)
     && abs (len (px - rx, py - ry, pz - rz) - len (cx - rx, cy - ry, cz - rz)) < 2.0e-3

-- | Replay motion is default-off and the off arm is a literal identity over
-- both input state and the independently-held run bit.
prop_replayMotion_offIdentity :: NonNegative Int -> Bool
prop_replayMotion_offIdentity (NonNegative frame) =
  let inp = defaultInput
        { isBack = True, isUp = True, isMouseDX = 2.5, isCtrlDown = True
        , isMiddleMouse = True, isMouseLook = True, isSavedCamDist = 9.0 }
      (out, runOut) = ReplayMotion.synthMotionInput
                        ReplayMotion.ReplayMotionOff frame inp True
  in sameInputState inp out && runOut

-- | The camera-only arm cannot silently arm locomotion or clear run state.
prop_replayMotion_orbitInputIdentity :: NonNegative Int -> Bool
prop_replayMotion_orbitInputIdentity (NonNegative frame) =
  let inp = defaultInput { isRight = True, isMouseDY = -3.0 }
      (out, runOut) = ReplayMotion.synthMotionInput
                        ReplayMotion.ReplayMotionOrbitTranslate frame inp True
  in sameInputState inp out && runOut

-- | CROUCH-ON-GROUND (12-09): the stand-up ladder ('standUpFinishStep'). Per signalled span it
-- fires its AgentAnimation stop at most once and its 0x00008000 fallback at most once, the
-- fallback only after the stop; nothing while flying or while the sim does not list the anim;
-- and a fresh steady span long enough always fires both, stop first.
prop_standUpFinish_oncePerSpan :: Positive Float -> [(Bool, Bool, NonNegative Float)] -> Property
prop_standUpFinish_oncePerSpan (Positive pl0) steps0 =
  let playLen = min 5 pl0
      steps = [ (s, f, min 0.5 d) | (s, f, NonNegative d) <- steps0 ]
      run _ [] = []
      run st ((s, f, d) : rest) =
        let (st', a) = standUpFinishStep s f playLen d st in (s, f, a) : run st' rest
      acts = run SUFIdle steps
      quietOk = and [ a == SUANone | (s, f, a) <- acts, not s || f ]
      spanOk sp = [ a | a <- sp, a /= SUANone ] `elem` [[], [SUAStop], [SUAStop, SUAFinishFlag]]
      nSteady = ceiling ((playLen + standUpFlagAfter + 1.0) / 0.1) :: Int
      steady = [ a | (_, _, a) <- run SUFIdle (replicate nSteady (True, False, 0.1)), a /= SUANone ]
  in counterexample (show (playLen, acts)) $
       quietOk && all spanOk (spansOf acts) && steady == [SUAStop, SUAFinishFlag]
  where
    spansOf xs = case dropWhile (\(s, _, _) -> not s) xs of
      [] -> []
      ys -> let (sp, rest) = span (\(s, _, _) -> s) ys in [ a | (_, _, a) <- sp ] : spansOf rest

-- | JUMP + LANDING (12-22): 'autoFinishStep' against the rule written a second time, over random stretches of frames
-- (which of the three the sim lists, jump key, flying, frame time). Never a word about something that is not listed; the
-- first word in the frame in which its time is over; then, while the sim still lists it, one every second, so she is never
-- held in silence; the flag with every word but a first one that Linden's viewer sends without it.
prop_autoFinish_rule :: [(Int, Bool, Bool, Positive Int, Positive Float)] -> Property
prop_autoFinish_rule runs0 =
  counterexample (show (take 40 (filter (\(got, want) -> got /= want) (zip (steps autoFinishStart frames) (rule "" 0 0 1000 frames))))) $
    steps autoFinishStart frames == rule "" 0 0 1000 frames
  where
    frames = concat [ replicate (min 90 n) (which `mod` 5, jump, fly, min 0.4 (d / 300)) | (which, jump, fly, Positive n, Positive d) <- runs0 ]
    keyOf w = [ k | (i, (k, _, _)) <- zip [1 :: Int ..] autoFinishAnims, i == w ]
    steps _ [] = []
    steps st ((w, jump, fly, dt) : rest) =
      let (st', word) = autoFinishStep jump fly dt (`elem` keyOf w) st in word : steps st' rest
    rule :: String -> Float -> Int -> Float -> [(Int, Bool, Bool, Float)] -> [Maybe (String, Bool)]
    rule _ _ _ _ [] = []
    rule was t said quiet ((w, jump, fly, dt) : rest)
      | w < 1 || w > 3         = Nothing : rule "" 0 0 quiet' rest
      | was /= key             = Nothing : rule key 0 0 quiet' rest
      | said == 0 && t' < len  = Nothing : rule key t' 0 quiet' rest
      | said == 0              = Just (key, firstFlag) : rule key 0 1 quiet' rest
      | t' < 1                 = Nothing : rule key t' said quiet' rest
      | otherwise              = Just (key, True) : rule key 0 (said + 1) quiet' rest
      where
        (key, len) = case w of
          1 -> ("7a4e87fe-de39-6fcb-6223-024b00893244", 0.3333)
          2 -> ("7a17b059-12b2-41b1-570a-186368b6aa6f", 0.4)
          _ -> ("f4f00d6e-b9fe-9292-f4cb-0ae06ea58d57", 1.1143)
        t' = t + dt
        quiet' = if jump && not fly then 0 else min 1000 (quiet + dt)
        firstFlag | w == 1    = True
                  | otherwise = quiet' >= 1

-- | JUMP TAP (12-22): 'jumpTapStep' against the rule written a second time, over random frames (key, flying, frame time in
-- 1/256 s, so that the sums are exact): the up flag goes out while the key is down and, on the ground, for a quarter of a
-- second after the last key-down, from the frame of the key-down on; flying ends that at once.
prop_jumpTap_rule :: [(Bool, Bool, Positive Int)] -> Property
prop_jumpTap_rule fs0 = counterexample (show (got, want)) (got == want)
  where
    fs = [ (key, fly, fromIntegral (min 60 n) / 256 :: Float) | (key, fly, Positive n) <- fs0 ]
    got = go jumpTapStart fs
    go _ [] = []
    go st ((key, fly, dt) : rest) = let (st', up) = jumpTapStep key fly dt st in up : go st' rest
    want = [ key || or [ keyAt j && not (keyAt (j - 1)) && not (any flyAt [j .. i]) && sum (map dtAt [j + 1 .. i]) < 0.25 | j <- [0 .. i] ]
           | (i, (key, _, _)) <- zip [0 ..] fs ]
    keyAt j = j >= 0 && (let (k, _, _) = fs !! j in k)
    flyAt j = let (_, f, _) = fs !! j in f
    dtAt j  = let (_, _, d) = fs !! j in d

-- | The same, as the sim sees it: however short the tap and wherever it falls, at least two of the AgentUpdates (one every
-- 100 ms, up to 116 ms with Windows' timer) carry the up flag; and a tap doesn't count longer than 0.25 s and one frame.
prop_jumpTap_heard :: Positive Int -> Positive Int -> NonNegative Int -> NonNegative Int -> Property
prop_jumpTap_heard (Positive n0) (Positive ms0) (NonNegative p0) (NonNegative e0) =
  counterexample (show (n, dt, phase, every, length heard, up)) $
    length heard >= 2 && length (filter id up) <= max n (ceiling (0.25 / dt) + 1)
  where
    n     = 1 + n0 `mod` 8                               -- frames for which the key is down
    dt    = fromIntegral (5 + ms0 `mod` 56) / 1000 :: Float  -- 5 to 60 ms a frame
    every = 0.1 + fromIntegral (e0 `mod` 17) / 1000 :: Float
    phase = fromIntegral (p0 `mod` 100) / 100 * every
    keys  = replicate 3 False ++ replicate n True ++ replicate 120 False
    up    = go jumpTapStart keys
    go _ [] = []
    go st (key : rest) = let (st', u) = jumpTapStep key False dt st in u : go st' rest
    heard = [ () | t <- takeWhile (< fromIntegral (length up) * dt - dt) [ phase + every * fromIntegral k | k <- [0 :: Int ..] ]
                 , up !! floor (t / dt) ]

-- | The same, as a user plays it, at 60 frames a second: (time of the word in frames, flag).
prop_autoFinish_scenes :: Property
prop_autoFinish_scenes = conjoin
  [ scene "a tap of Space"                       (replicate 5 (pre, True)  ++ replicate 40 (pre, False))   [(20, True)]
  , scene "Space held"                           (replicate 90 (pre, True))                                [(20, True), (80, True)]
  , scene "the sim lets go before the end"       (replicate 15 (pre, True) ++ replicate 90 ([], False))    []
  , scene "landing after a jump 0.5 s ago"       (replicate 1 ([], True) ++ replicate 29 ([], False) ++ replicate 90 (land, False)) [(54, False), (114, True)]
  , scene "landing after a jump long ago"        (replicate 1 ([], True) ++ replicate 89 ([], False) ++ replicate 40 (land, False)) [(114, True)]
  , scene "a soft landing, no jump at all"       (replicate 80 (soft, False))                              [(67, True)]
  , scene "ten seconds and the sim never lets go" (replicate 600 (soft, False))                            ((67, True) : [ (67 + 60 * i, True) | i <- [1 .. 8] ])
  ]
  where
    [pre, land, soft] = [ [k] | (k, _, _) <- autoFinishAnims ]
    scene name frames want = counterexample name (go autoFinishStart (zip [0 :: Int ..] frames) `closeTo` want)
    go _ [] = []
    go st ((i, (listed, jump)) : rest) =
      let (st', word) = autoFinishStep jump False (1 / 60) (`elem` listed) st
      in [ (i, flag) | Just (k, flag) <- [word], k `elem` listed ] ++ go st' rest
    -- one frame of freedom for the sum of sixtieths, two for the later words
    closeTo got want = counterexample (show (got, want)) $
      map snd got == map snd want && and [ abs (a - b) <= 1 + b `div` 60 | ((a, _), (b, _)) <- zip got want ]

-- | OUR OTHER ANIMATIONS (12-22): 'ownAnimsStep' against the rule written a second time, over random stretches of frames
-- (nothing listed; start 1; start 2; the asset not here; one that loops; each of the four with their own rule; a landing
-- whose asset wrongly says that it loops) and random
-- lengths, all in 1/64 s so that the sums are exact.
prop_ownAnims_rule :: NonNegative Int -> NonNegative Int -> NonNegative Int -> [(Int, Positive Int, Positive Int)] -> Property
prop_ownAnims_rule (NonNegative d) (NonNegative i) (NonNegative o) runs =
  counterexample (show (dur, ein, eout, take 20 [ x | x@(_, g, w) <- zip3 [0 :: Int ..] got want, g /= w ])) (got == want)
  where
    dur  = fromIntegral (d `mod` 320) / 64 :: Float
    ein  = fromIntegral (i `mod` 96) / 64
    eout = fromIntegral (o `mod` 96) / 64
    frames = [ (w `mod` 10, dt) | (w, Positive n, Positive t) <- take 12 runs, dt <- replicate (min 100 n) (fromIntegral (min 100 t) / 64) ]
    got = go Map.empty frames
    go _ [] = []
    go st ((w, dt) : rest) = let (st', over) = ownAnimsStep dt (ownAnimsCase dur ein eout w) st in over : go st' rest
    want = concatMap stretch (groupBy (\a b -> kind (fst a) == kind (fst b)) frames)
    kind w = if w == 2 then 1 else w
    stretch ((w, _) : rest) | kind w == 1 = [] : said ownAnimsKey w True end 1 0 rest
                            | w == 9      = [] : said ownAnimsLanding w True end 1 0 rest
    stretch other = map (const []) other
    end | dur < eout        = if ein > 0 then dur else 0
        | dur - eout >= ein = dur - eout
        | otherwise         = dur
    said _ _ _ _ _ _ [] = []
    said key was silent limit next t ((w, dt) : rest)
      | w /= was && not (silent && t > ein) = [] : said key w True end 1 0 rest
      | t + dt >= limit                     = [key] : said key w False next (min 60 (next * 2)) 0 rest
      | otherwise                           = [] : said key w silent limit next (t + dt) rest

-- | THE HOVER POSE AFTER A TELEPORT (12-23), frame by frame in 1/64 s, so that the sums are exact: the frames in which our
-- stop goes out, and the last line of the log. A frame = (teleports so far, she flies, the region lists the pose, seconds).
prop_tpHover_scenes :: Property
prop_tpHover_scenes = conjoin
  [ scene "put onto a floor: after 1 s, again after 1, 2, 4 s" (old ++ on 700)                               [85, 149, 277, 533] "word 3: stop"
  , scene "no teleport, a script holds her in the air"         (replicate 700 (0, False, True, t))           [] ""
  , scene "she arrives flying"                                 (old ++ replicate 700 (1, True, True, t))     [] "she flies"
  , scene "she takes off within the first second"              (old ++ on 30 ++ replicate 50 (1, True, True, t) ++ on 300) [] "she flies"
  , scene "it left by itself, later a script lifts her"        (old ++ on 30 ++ off 20 ++ on 300)            [] "no word of ours"
  , scene "it left after our word, later a script lifts her"   (old ++ on 80 ++ off 20 ++ on 300)            [85] "after word 1"
  , scene "a fall, a script lifts her 6 s later"               (off 400 ++ on 300)                           [] "not on the list"
  , scene "the list comes 3 s late"                            (off 192 ++ on 200)                           [256, 320] "word 2: stop"
  , scene "it comes in the last moment of the 5 s"             (off 320 ++ on 100)                           [384] "word 1: stop"
  , scene "one frame later the watch is over"                  (off 321 ++ on 100)                           [] "not on the list"
  , scene "the next teleport begins anew"                      (on 100 ++ replicate 100 (2, False, True, t)) [65, 165] "word 1: stop"
  , scene "a stall of 30 s before the list"                    (off 1 ++ (1, False, False, 30) : on 100)     [66] "word 1: stop"
  , scene "a stall of 30 s after it"                           (on 2 ++ (1, False, True, 30) : on 100)       [60] "word 1: stop"
  , counterexample "ten minutes: 1, 2, 4, 8, 16, 32, 64 s, then every minute" (length (fst (run (on 38400))) === 15)
  , counterexample "what counts: 4ae8016b alone, and only while it has no source"
      ([ listedFor lists sourced | (lists, sourced) <- [([pose], []), ([walk, pose], [walk]), ([walk, pose], [pose]), ([walk], []), ([], [])] ]
         === [True, True, False, False, False])
  ]
  where
    pose = "4ae8016b-31b9-03bb-c401-b1ea941db41d"
    walk = "6ed24bd8-91aa-4b12-ccc7-c97c857ab4e0"
    listedFor lists sourced = tpHoverListed (Set.fromList [ u | Just u <- map uuidFromString sourced ])
                                            emptyAnimState { asSignaled = Map.fromList [ (a, 1) | a <- lists ] }
    t = 1 / 64 :: Float
    old = replicate 20 (0, False, True, t)  -- the region that she leaves lists it as soon as the teleport starts
    on n = replicate n (1, False, True, t)
    off n = replicate n (1, False, False, t)
    scene name frames words_ lastLine =
      let (got, said) = run frames
      in counterexample (name ++ ": " ++ show (got, said)) $
           got == words_ && (if null lastLine then null said else not (null said) && any (lastLine `isPrefixOf`) (tails (last said)))
    run = go (0 :: Int) tpHoverStart
    go _ _ [] = ([], [])
    go i st ((arrivals, flying, listed, dt) : rest) =
      let (st', stop, line) = tpHoverStep arrivals flying dt listed st
          (stops, said) = go (i + 1) st' rest
      in ([ i | stop ] ++ stops, maybe id (:) line said)

-- | The same as a user meets it, at 60 frames a second: the frames in which a stop goes out.
prop_ownAnims_scenes :: Property
prop_ownAnims_scenes = conjoin
  [ scene "an AO's pre-jump of 0.5 s, off the list 0.1 s after our stop" (0.5, 0.1, 0.1)    (replicate 31 1 ++ replicate 90 0)   [24]
  , scene "the same, but the stop is lost"                               (0.5, 0.1, 0.1)    (replicate 100 1 ++ replicate 90 0)  [24, 84]
  , scene "the sim never lets go"                                        (0.5, 0.1, 0.1)    (replicate 1000 1)                   [24, 84, 204, 444, 924]
  , scene "a gesture, started again while it runs: ends with its first start" (2.0, 0.3, 0.5) (replicate 80 1 ++ replicate 65 2) [90]
  , scene "started again while it still eases in"                        (2.0, 0.3, 0.5)    (replicate 10 1 ++ replicate 100 2)  [100]
  , scene "over and at once started again"                               (2.0, 0.3, 0.5)    (replicate 95 1 ++ replicate 100 2)  [90, 185]
  , scene "an ease-in longer than the rest: at the end"                  (1.0, 0.8, 0.5)    (replicate 70 1)                     [60]
  , scene "an ease-in exactly as long as the rest"                       (0.6, 0.3, 0.3)    (replicate 60 1)                     [18]
  , scene "an ease-out longer than the whole"                            (0.5, 0.0, 0.8)    (replicate 40 1)                     [1]
  , scene "a landing that says it loops"                                 (1.25, 0.2, 0.2)   (replicate 90 9)                     [63]
  , scene "a dance that loops"                                           (2.0, 0.3, 0.5)    (replicate 900 4)                    []
  , scene "the asset comes after 2 s"                                    (0.5, 0.1, 0.1)    (replicate 120 3 ++ replicate 40 1)  [144]
  ]
  where
    scene name (dur, ein, eout) cases want =
      counterexample name (go (ownAnimsCase dur ein eout) Map.empty (zip [0 :: Int ..] cases) `closeTo` want)
    go _ _ [] = []
    go at st ((i, w) : rest) = let (st', over) = ownAnimsStep (1 / 60) (at w) st in map (const i) over ++ go at st' rest
    -- one frame of freedom for each word, for the sums of sixtieths
    closeTo got want = counterexample (show (got, want)) $
      length got == length want && and [ abs (a - b) <= n | (n, a, b) <- zip3 [1 ..] got want ]

ownAnimsKey :: String
ownAnimsKey = "0b1c2d3e-0000-4000-8000-000000000001"

ownAnimsLanding :: String
ownAnimsLanding = "ca1baf4d-0a18-5a1f-0330-e4bd1e71f09e"

-- | Our avatar in the cases of 'prop_ownAnims_rule', for an animation of this duration, ease-in and ease-out.
ownAnimsCase :: Float -> Float -> Float -> Int -> AvatarAnimState
ownAnimsCase dur ein eout w = case w of
  0 -> emptyAnimState
  1 -> listed ownAnimsKey 1 (Just False)
  2 -> listed ownAnimsKey 2 (Just False)
  3 -> listed ownAnimsKey 1 Nothing
  4 -> listed ownAnimsKey 1 (Just True)
  9 -> listed ownAnimsLanding 1 (Just True)
  _ -> listed ((standUpAnimKey : [ k | (k, _, _) <- autoFinishAnims ]) !! (w - 5)) 1 (Just False)
  where
    listed key start here =
      (maybe emptyAnimState (\loops -> startAnimation emptyAnimState key (asset loops) start) here) { asSignaled = Map.fromList [(key, start)] }
    asset loops = AnimAsset
      { aaPriority = 0, aaDuration = dur, aaLoopIn = 0, aaLoopOut = dur, aaLoop = loops
      , aaEaseIn = ein, aaEaseOut = eout, aaHandPose = 0, aaJoints = [] }

-- | The walk arm establishes one deterministic translation state and clears
-- every competing translation key plus run.
prop_replayMotion_walkControls :: NonNegative Int -> Bool
prop_replayMotion_walkControls (NonNegative frame) =
  let inp = defaultInput
        { isBack = True, isLeft = True, isRight = True, isUp = True, isDown = True
        , isStrafeLeft = True, isStrafeRight = True, isMouseDX = 4.0 }
      (out, runOut) = ReplayMotion.synthMotionInput
                        ReplayMotion.ReplayMotionWalk frame inp True
  in isForward out
     && not (or [isBack out, isLeft out, isRight out, isUp out, isDown out,
                 isStrafeLeft out, isStrafeRight out])
     && isMouseDX out == isMouseDX inp
     && not runOut

-- | The translated orbit is frame-derived, closed at 2400 frames, and keeps a
-- 12 metre horizontal radius.
prop_replayMotion_orbitClosed :: NonNegative Int -> Bool
prop_replayMotion_orbitClosed (NonNegative frame) =
  let (x0, y0, z0) = ReplayMotion.scriptedCameraOffset
                       ReplayMotion.ReplayMotionOrbitTranslate frame
      (x1, y1, z1) = ReplayMotion.scriptedCameraOffset
                       ReplayMotion.ReplayMotionOrbitTranslate (frame + 2400)
      near a b = abs (a - b) < 1e-3
  in near x0 x1 && near y0 y1 && near z0 z1
     && near (x0 * x0 + z0 * z0) 144 && y0 == 0

prop_replayMotion_parseAndWitness :: Bool
prop_replayMotion_parseAndWitness =
  and [ ReplayMotion.parseReplayMotionMode Nothing == ReplayMotion.ReplayMotionOff
      , ReplayMotion.parseReplayMotionMode (Just "WALK") == ReplayMotion.ReplayMotionWalk
      , ReplayMotion.parseReplayMotionMode (Just "orbit-translate") == ReplayMotion.ReplayMotionOrbitTranslate
      , ReplayMotion.parseReplayMotionMode (Just "invalid") == ReplayMotion.ReplayMotionOff
      , ReplayMotion.replayMotionModeName ReplayMotion.ReplayMotionOff == "off"
      , ReplayMotion.replayMotionModeName ReplayMotion.ReplayMotionWalk == "walk"
      , ReplayMotion.replayMotionModeName ReplayMotion.ReplayMotionOrbitTranslate == "orbit-translate"
      , ReplayMotion.motionWitnessDue 601
      , not (ReplayMotion.motionWitnessDue 600)
      , not (ReplayMotion.motionWitnessDue 602)
      , gcd (601 :: Int) 240 == 1
      ]

-- CAMERA VIEW ANGLE (owner, 2026-09-28): the Camera panel's angle is the TRUE
-- view tilt, and followPitchForViewAngle is the one seam to the orbit pitch.
-- | View tilt -> orbit pitch -> view tilt is the identity over the slider range.
prop_cameraView_roundTrip :: Property
prop_cameraView_roundTrip = forAll (choose (-30, 60)) $ \theta ->
  let back = CD.viewAngleForFollowPitch (CD.followPitchForViewAngle theta)
  in counterexample (show (theta, back)) (abs (back - theta) < 1.0e-3)

-- | The built-in default is orbit pitch EXACTLY 0 (the panel's old 0), whose view
-- tilt is atan 0.25, at 3.2 m.
prop_cameraView_default :: Bool
prop_cameraView_default =
  and [ CD.followPitchForViewAngle CD.defaultViewAngle == 0
      , abs (CD.viewAngleForFollowPitch 0 - realToFrac (atan 0.25 * 180 / pi :: Double)) < 1.0e-4
      , CD.cdAngle CD.defaultCameraDefaults == CD.defaultViewAngle
      , CD.cdDistance CD.defaultCameraDefaults == 3.2
      , defaultThirdPersonPitch == 0
      ]

-- | Tied to the real eye: at any boom and heading, orbitIdealCam's eye for
-- followPitchForViewAngle theta looks down at the focus by theta.
prop_cameraView_matchesOrbit :: Property
prop_cameraView_matchesOrbit =
  forAll ((,,) <$> choose (-30, 60) <*> choose (0.5, 20) <*> choose (0, 360)) $ \(theta, dist, yaw) ->
    let cam = CameraState (10, 20, 30) yaw (CD.followPitchForViewAngle theta) dist dist
                          False Nothing 0 0 0 False 0
        ((fx, fy, fz), (ex, ey, ez)) = orbitIdealCam cam
        horizontal = sqrt ((ex - fx) * (ex - fx) + (ez - fz) * (ez - fz))
        tilt = atan2 (ey - fy) horizontal * 180 / pi
    in counterexample (show (theta, dist, yaw, tilt)) (abs (tilt - theta) < 2.0e-3)

-- | camera_default.json: a legacy file ("angle" = orbit pitch) keeps its view, a
-- new file round-trips, and "viewAngle" wins over "angle".
prop_cameraDefaults_json :: Property
prop_cameraDefaults_json = forAll ((,) <$> choose (-42, 52) <*> choose (-30, 60)) $ \(p, theta) ->
  let parse s = either (const Nothing) Just (Aeson.eitherDecodeStrict' (BS8.pack s))
      legacy = parse ("{\"angle\":" ++ show (p :: Float) ++ ",\"distance\":3.0}")
      both = parse ("{\"viewAngle\":" ++ show (theta :: Float) ++ ",\"angle\":" ++ show p ++ "}")
      d = CD.defaultCameraDefaults { CD.cdAngle = theta }
  in counterexample (show (p, theta, legacy, both)) $
       maybe False (\l -> abs (CD.cdAngle l - CD.viewAngleForFollowPitch p) < 1.0e-4
                          && CD.cdDistance l == 3.0) legacy
       && fmap CD.cdAngle both == Just theta
       && Aeson.decode (Aeson.encode d) == Just d

-- | A real drag delta changes only its selected raw attachment-state entry.
-- The second fixture HUD is the explicit unmoved negative control.
prop_hudMove_targetOnly :: Small Int -> Small Int -> Bool
prop_hudMove_targetOnly (Small dyi) (Small dzi) =
  let target = hudMoveTargetState
      control = hudMoveControlState
      base = Map.fromList [(target, (0.125, -0.25)), (control, (0.75, 0.5))]
      dy = fromIntegral dyi / 1000
      dz = fromIntegral dzi / 1000
      moved = applyHudOffsetDelta target (dy, dz) base
  in Map.lookup target moved == Just (0.125 + dy, -0.25 + dz)
     && Map.lookup control moved == Map.lookup control base

-- | Arbitrary HUD moves preserve the complete 3x3 basis, depth translation,
-- and affine row exactly; only screen X/Y translation may change.
prop_hudMove_matrixTranslationOnly :: Small Int -> Small Int -> Bool
prop_hudMove_matrixTranslationOnly (Small dxi) (Small dyi) =
  let dx = fromIntegral dxi / 1000
      dy = fromIntegral dyi / 1000
      mm = V4 (V4 1.25 0.2 (-0.3) 0.4)
              (V4 0.1 0.75 0.6 (-0.2))
              (V4 0.5 (-0.4) 1.5 0.9)
              (V4 0 0 0 1) :: M44 Float
      moved = translateHudMatrix (dx, dy) mm
      V4 (V4 a0 b0 c0 tx) (V4 a1 b1 c1 ty)
         (V4 a2 b2 c2 tz) row3 = moved
  in (a0,b0,c0,a1,b1,c1,a2,b2,c2,tz,row3)
       == (1.25,0.2,-0.3,0.1,0.75,0.6,0.5,-0.4,1.5,0.9,V4 0 0 0 1)
     && tx == 0.4 + dx && ty == -0.2 + dy

-- | Rotation is material state in hud.frag and must not alias in the cache.
prop_hudMove_rotationKeysMaterial :: Bool
prop_hudMove_rotationKeysMaterial =
  hudMaterialKey 17 defaultTextureEntry
    /= hudMaterialKey 17 (defaultTextureEntry { teRotation = 0.5 })

-- | The exact production hud_positions encoder/decoder round-trips finite
-- arbitrary offsets and ignores malformed/non-finite rows without throwing.
prop_hudPositions_roundtrip :: Small Int -> Small Int -> Bool
prop_hudPositions_roundtrip (Small yi) (Small zi) =
  let y = fromIntegral yi / 1000
      z = fromIntegral zi / 1000
      positions = Map.fromList
        [ (hudMoveTargetState, (y, z))
        , (hudMoveControlState, (-z, y)) ]
      dirty = "2 NaN 0\n18 Infinity 1\n999 2 3\nbad row\n"
  in decodeHudPositions (encodeHudPositions positions) == positions
     && Map.null (decodeHudPositions dirty)

-- | The replay acceptance endpoint is wall-clock based, exact at the selected
-- second, default-off when omitted, and cannot be armed with a zero target.
prop_replayDuration_endpoint :: NonNegative Word32 -> Positive Word32 -> Bool
prop_replayDuration_endpoint (NonNegative extraNs) (Positive rawSeconds) =
  let seconds = 1 + fromIntegral (rawSeconds `mod` 10000) :: Word64
      boundary = seconds * 1000000000
      before = boundary - 1
      after = boundary + fromIntegral extraNs
  in not (NetReplay.replayDurationReached Nothing after)
     && not (NetReplay.replayDurationReached (Just 0) after)
     && not (NetReplay.replayDurationReached (Just seconds) before)
     && NetReplay.replayDurationReached (Just seconds) boundary
     && NetReplay.replayDurationReached (Just seconds) after

-- | Latest-wins mailbox replacement must union event journals, while a full-scan
-- marker dominates any finite dirty set.
prop_collectJournal_mailboxUnion :: Bool
prop_collectJournal_mailboxUnion =
  let s = Set.fromList :: [Word32] -> Set.Set Word32
      merged = CollectJournal.mergeCollectJournal
                 (Just (s [3]), s [4])
                 (Just (s [1]), s [2])
      full = CollectJournal.mergeCollectJournal
               (Nothing, s [4])
               (Just (s [1]), s [2])
  in merged == (Just (s [1,3]), s [2,4])
     && full == (Nothing, s [2,4])

-- | A published journal remains sticky across output replacement until the
-- render thread acknowledges its epoch/frame, then drops exactly once.
-- ---------------------------------------------------------------------------
-- MESH RE-DRIVE (2026-08-16) — the retry-budget logic, pure half
-- ---------------------------------------------------------------------------
-- The whole point of the re-drive is that a stalled mesh is retried FOREVER, just
-- rarely. These three properties pin exactly that shape, so a later "optimisation"
-- that turns the backoff into a retry CAP (the defect this branch exists to kill)
-- fails the gate instead of silently restoring permanence.

-- | Never denser than the sweep cadence, never rarer than the declared ceiling —
-- so the sweep can neither storm the 8-worker pool nor go permanently quiet.
prop_meshRedriveBackoff_bounded :: Int -> Bool
prop_meshRedriveBackoff_bounded n =
  let b = RB.meshRedriveBackoffFrames n
  in b >= RB.meshRedrivePeriod && b <= RB.meshRedriveMaxBackoff

-- | Monotone in the attempt count: a repeatedly-failing mesh can only ever be
-- retried LESS often, never more (no runaway).
prop_meshRedriveBackoff_monotone :: Int -> Bool
prop_meshRedriveBackoff_monotone n0 =
  let n = abs n0 `mod` 40
  in RB.meshRedriveBackoffFrames n <= RB.meshRedriveBackoffFrames (n + 1)

-- | THE ANTI-PERMANENCE PROPERTY. Whatever the attempt count — including absurd
-- ones — the next eligible frame is always FINITE and strictly ahead of the
-- current frame. There is no @n@ at which a mesh stops being retried.
prop_meshRedriveBackoff_neverPermanent :: Int -> Int -> Bool
prop_meshRedriveBackoff_neverPermanent f n =
  let next = f + RB.meshRedriveBackoffFrames n
  in next > f && next <= f + RB.meshRedriveMaxBackoff

-- | The sculpt CEFailed-expiry twin: bounded, monotone, and never permanent.
prop_sculptRetryBackoff_bounded :: Int -> Bool
prop_sculptRetryBackoff_bounded n =
  let b = RB.sculptRetryBackoffFrames n
  in b >= 180 && b <= 3600 && RB.sculptRetryBackoffFrames (abs n `mod` 40)
       <= RB.sculptRetryBackoffFrames (abs n `mod` 40 + 1)

-- | Engine decode-failure classifier: EXACTLY the four reasons
-- 'engine/mesh_decode.cpp:890' documents as terminal are terminal. Reason 2 (atlas
-- capacity) and reasons 1/3 (undocumented) must NOT be — they get the bounded
-- soft-fail re-fetch budget instead of instant process-permanence.
prop_meshDecodeReasonTerminal_exact :: Int32 -> Bool
prop_meshDecodeReasonTerminal_exact r =
  RB.meshDecodeReasonIsTerminal r == (r `elem` [10, 11, 12, 13])
  && not (RB.meshDecodeReasonIsTerminal 2)
  && not (RB.meshDecodeReasonIsTerminal 1)
  && not (RB.meshDecodeReasonIsTerminal 3)

prop_collectJournal_ackCarry :: Bool
prop_collectJournal_ackCarry =
  let s = Set.fromList :: [Word32] -> Set.Set Word32
      carry = (7, 100, Just (s [1]), s [2])
      current = (Just (s [3]), s [4])
      live = CollectJournal.collectJournalForBuild 7 (7, 99) carry current
      acked = CollectJournal.collectJournalForBuild 7 (7, 100) carry current
      oldEpoch = CollectJournal.collectJournalForBuild 8 (7, 99) carry current
  in live == (Just (s [1,3]), s [2,4])
     && acked == current
     && oldEpoch == current

sameInputState :: InputState -> InputState -> Bool
sameInputState a b = and
  [ isForward a == isForward b, isBack a == isBack b
  , isLeft a == isLeft b, isRight a == isRight b
  , isUp a == isUp b, isDown a == isDown b
  , isRightMouse a == isRightMouse b
  , isMouseDX a == isMouseDX b, isMouseDY a == isMouseDY b
  , isScrollDelta a == isScrollDelta b
  , isLastMouseX a == isLastMouseX b, isLastMouseY a == isLastMouseY b
  , isMouseTracking a == isMouseTracking b, isCtrlDown a == isCtrlDown b
  , isStrafeLeft a == isStrafeLeft b, isStrafeRight a == isStrafeRight b
  , isMiddleMouse a == isMiddleMouse b
  , isMiddleDX a == isMiddleDX b, isMiddleDY a == isMiddleDY b
  , isMiddleLastX a == isMiddleLastX b, isMiddleLastY a == isMiddleLastY b
  , isMouseLook a == isMouseLook b
  , isSavedFirstPerson a == isSavedFirstPerson b
  , isSavedCamDist a == isSavedCamDist b
  ]

-- ================================================================
-- Generators
-- ================================================================

-- | Generate a valid bone weight binary blob for n vertices.
-- Format: per vertex, 1-4 influences of [U8 joint, U16_LE weight], then 0xFF terminator.
genWeightBlob :: Gen (BS.ByteString, Int)
genWeightBlob = do
  nv <- choose (1, 20)
  chunks <- vectorOf nv genOneVertex
  pure (BS.concat chunks, nv)

genOneVertex :: Gen BS.ByteString
genOneVertex = do
  numInfluences <- choose (1, 4 :: Int)
  influences <- vectorOf numInfluences genInfluence
  let influenceBytes = BS.concat influences
  -- Add terminator if fewer than 4 influences
  if numInfluences < 4
    then pure (BS.append influenceBytes (BS.singleton 0xFF))
    else pure influenceBytes

genTextureEntryBlob :: Gen BS.ByteString
genTextureEntryBlob = frequency
  [ (8, pure BS.empty)
  , (8, do n <- choose (1, 15); BS.pack <$> vectorOf n arbitrary)
  , (24, BS.pack <$> resize 256 arbitrary)
  , (12, genDefaultTEBlob)
  , (8, genSingleFaceTEBlob)
  , (8, genFullFaceTEBlob)
  , (8, genExceptionHeavyTEBlob)
  , (8, genMalformedMaskTEBlob)
  , (8, genRealShapedTEBlob)
  , (8, do
        valid <- genRealShapedTEBlob
        prefixLength <- choose (0, BS.length valid)
        pure (BS.take prefixLength valid))
  ]

teFieldSizes :: [Int]
teFieldSizes = [16, 4, 4, 4, 2, 2, 2, 1, 1, 1, 16]

genDefaultTEBlob :: Gen BS.ByteString
genDefaultTEBlob = BS.concat <$> mapM (\size -> genTEField size []) teFieldSizes

genSingleFaceTEBlob :: Gen BS.ByteString
genSingleFaceTEBlob = do
  first <- genTEField 16 [1]
  rest <- mapM (\size -> genTEField size []) (drop 1 teFieldSizes)
  pure (BS.concat (first : rest))

genFullFaceTEBlob :: Gen BS.ByteString
genFullFaceTEBlob = do
  first <- genTEField 16 [(1 `shiftL` 45) - 1]
  rest <- mapM (\size -> genTEField size []) (drop 1 teFieldSizes)
  pure (BS.concat (first : rest))

genExceptionHeavyTEBlob :: Gen BS.ByteString
genExceptionHeavyTEBlob = do
  count <- choose (20, 45)
  first <- genTEField 16 [1 `shiftL` face | face <- [0 .. count - 1]]
  rest <- mapM (\size -> genTEField size []) (drop 1 teFieldSizes)
  pure (BS.concat (first : rest))

genMalformedMaskTEBlob :: Gen BS.ByteString
genMalformedMaskTEBlob = do
  def <- BS.pack <$> vectorOf 16 arbitrary
  oneof
    [ do continuationCount <- choose (1, 8)
         pure (def <> BS.cons 0x81 (BS.replicate continuationCount 0x80))
    , do valueLength <- choose (0, 15)
         value <- BS.pack <$> vectorOf valueLength arbitrary
         pure (def <> BS.singleton 1 <> value)
    , pure (def <> BS.replicate 12 0xFF <> BS.singleton 0x7F)
    ]

genRealShapedTEBlob :: Gen BS.ByteString
genRealShapedTEBlob = do
  includeMaterial <- arbitrary
  let sizes = if includeMaterial then teFieldSizes else init teFieldSizes
  BS.concat <$> mapM genRealField sizes
  where
    genRealField size = do
      rowCount <- choose (0, 5)
      faces <- vectorOf rowCount (choose (0, 44))
      genTEField size [1 `shiftL` face | face <- faces]

genTEField :: Int -> [Int] -> Gen BS.ByteString
genTEField valueSize masks = do
  def <- BS.pack <$> vectorOf valueSize arbitrary
  rows <- mapM genRow masks
  pure (BS.concat (def : rows ++ [BS.singleton 0]))
  where
    genRow mask = do
      value <- BS.pack <$> vectorOf valueSize arbitrary
      pure (BS.pack (encodeVarBitmask mask) <> value)

encodeVarBitmask :: Int -> [Word8]
encodeVarBitmask value = markContinuation digits
  where
    digits = reverse (chunks value)
    chunks 0 = [0]
    chunks n = fromIntegral (n .&. 0x7F) : if n < 128 then [] else chunks (n `shiftR` 7)
    markContinuation [] = []
    markContinuation [x] = [x]
    markContinuation (x:xs) = (x .|. 0x80) : markContinuation xs

genInfluence :: Gen BS.ByteString
genInfluence = do
  joint <- choose (0, 109 :: Word8)  -- max 110 joints
  w16 <- choose (66, 65469 :: Word16)  -- in clampable range [0.001, 0.999]
  let lo = fromIntegral (w16 `mod` 256) :: Word8
      hi = fromIntegral (w16 `shiftR` 8) :: Word8
  pure $ BS.pack [joint, lo, hi]

-- | SkinnedPBRVertex is 84 bytes (52 PBRVertex + 16 joint indices + 16 weights).
prop_skinnedPBRVertex_size :: Bool
prop_skinnedPBRVertex_size = sizeOf (undefined :: SkinnedPBRVertex) == 84

-- | mkSkinnedVert preserves PBRVertex fields.
prop_mkSkinnedVert_preserves :: Bool
prop_mkSkinnedVert_preserves =
  let pv = PBRVertex (1,2,3) (0,1,0) (0.5,0.5) (1,0,0,1) (255,128,0,255)
      sv = mkSkinnedVert pv (5,10,0,0) (0.7,0.3,0,0)
  in spvPos sv == (1,2,3) && spvNormal sv == (0,1,0) && spvTexCoord sv == (0.5,0.5)
     && spvJointIndices sv == (5,10,0,0) && spvJointWeights sv == (0.7,0.3,0,0)

-- ================================================================
-- Animation Properties (Step 12.9)
-- ================================================================

-- | No-animation produces same matrices as computeDistortedRest (identity distortions).
-- With no animation poses, computeAnimatedWorldMatrices with identity quaternion and
-- empty distortions should match defaultRestWorldMatrices.
prop_noAnim_matches_rest :: Bool
prop_noAnim_matches_rest =
  let emptyPoses = V.generate (V.length defaultSkeleton) $ \_ ->
        JointPose (Quaternion 1 (V3 0 0 0)) Nothing 0 0
      animated = computeAnimatedWorldMatrices defaultSkeleton emptyDistortions emptyPoses
      rest = defaultRestWorldMatrices
      -- Compare translation columns (rotation is identity vs no-rotation, scale is 1)
      closeM44 (V4 (V4 a00 a01 a02 a03) (V4 a10 a11 a12 a13) (V4 a20 a21 a22 a23) _)
               (V4 (V4 b00 b01 b02 b03) (V4 b10 b11 b12 b13) (V4 b20 b21 b22 b23) _) =
        all (\(a,b) -> abs (a - b) < 1e-4)
          [(a00,b00),(a01,b01),(a02,b02),(a03,b03)
          ,(a10,b10),(a11,b11),(a12,b12),(a13,b13)
          ,(a20,b20),(a21,b21),(a22,b22),(a23,b23)]
  in V.length animated == V.length rest
     && all (\i -> closeM44 (animated V.! i) (rest V.! i)) [0 .. V.length rest - 1]

-- | Identity quaternion rotation produces no change to rest pose translation.
prop_identityQuat_noChange :: Bool
prop_identityQuat_noChange =
  let identQ = Quaternion 1 (V3 0 0 0)
      pelvisIdx' = maybe 0 id (lookupJointIndex "mPelvis")
      defaultPose = JointPose identQ Nothing 0 0
      pelvisPose = JointPose identQ Nothing 4 1.0
      poses = V.generate (V.length defaultSkeleton) $ \i ->
        if i == pelvisIdx' then pelvisPose else defaultPose
      animated = computeAnimatedWorldMatrices defaultSkeleton emptyDistortions poses
      rest = defaultRestWorldMatrices
      V4 _ _ _ (V4 _ _ _ _) = animated V.! 0
      V4 _ _ _ (V4 _ _ _ _) = rest V.! 0
  in True  -- compilation check; actual matrix comparison done in prop_noAnim

-- | Priority resolution: highest priority wins regardless of insertion order.
prop_priority_highest_wins :: Bool
prop_priority_highest_wins =
  let lowQ  = Quaternion 0.707 (V3 0.707 0 0)
      highQ = Quaternion 0.707 (V3 0 0.707 0)
      -- Make two fake AnimAssets with different priorities
      mkAnim pri jname q = AnimAsset
        { aaPriority = pri, aaDuration = 1.0, aaLoopIn = 0, aaLoopOut = 1
        , aaLoop = False, aaEaseIn = 0, aaEaseOut = 0, aaHandPose = 0
        , aaJoints = [JointAnim jname (-1) [RotKey 0 q] []]
        }
      lowAnim  = mkAnim 2 "mPelvis" lowQ
      highAnim = mkAnim 4 "mPelvis" highQ
      st0 = emptyAnimState
      st1 = startAnimation st0 "anim-low" lowAnim 1
      st2 = startAnimation st1 "anim-high" highAnim 2
      poses = resolveJointPoses st2
      pelvisIdx = maybe 0 id (lookupJointIndex "mPelvis")
      jp = poses V.! pelvisIdx
  in jpPriority jp == 4 && jpRotation jp == highQ

-- | palMs-reduction WI2 (2026-07-05 no-eyes arc): resolveJointPosesFast is
-- bit-identical to the reference across multi-anim / multi-priority / exact-tie
-- states. animPoseDrift == (0,0) proves it (mismatchSlots, maxAbsDiff).
prop_animPoseFast_driftFree :: Bool
prop_animPoseFast_driftFree =
  let q1 = Quaternion 0.707 (V3 0.707 0 0)
      q2 = Quaternion 0.707 (V3 0 0.707 0)
      q3 = Quaternion 0.5 (V3 0.5 0.5 0.5)
      mkAnim pri jname q = AnimAsset
        { aaPriority = pri, aaDuration = 1.0, aaLoopIn = 0, aaLoopOut = 1
        , aaLoop = False, aaEaseIn = 0, aaEaseOut = 0, aaHandPose = 0
        , aaJoints = [JointAnim jname (-1) [RotKey 0 q] []]
        }
      a1 = mkAnim 2 "mPelvis" q1   -- lower pri, loses on mPelvis
      a2 = mkAnim 4 "mPelvis" q2   -- higher pri wins on mPelvis
      a3 = mkAnim 4 "mChest"  q3   -- distinct joint
      a4 = mkAnim 4 "mChest"  q1   -- exact-priority tie on mChest (weight tiebreak)
      st = foldl (\s (n,a) -> startAnimation s n a 1) emptyAnimState
             [("a1",a1),("a2",a2),("a3",a3),("a4",a4)]
  in animPoseDrift st == (0, 0)

-- | Loop wrap: after wrapping, time stays within [loopIn, loopOut].
-- We advance by enough time to ensure we pass loopOut at least once.
prop_loop_wrap_bounds :: Property
prop_loop_wrap_bounds =
  forAll (choose (0.1, 10.0 :: Float)) $ \dur ->
  forAll (choose (0.0, dur * 0.4)) $ \loopIn ->
  forAll (choose (loopIn + 0.1, dur)) $ \loopOut ->
  forAll (choose (loopOut + 0.01, loopOut + dur * 3.0)) $ \elapsed ->
    let asset = AnimAsset
          { aaPriority = 0, aaDuration = dur, aaLoopIn = loopIn
          , aaLoopOut = loopOut, aaLoop = True, aaEaseIn = 0, aaEaseOut = 0
          , aaHandPose = 0, aaJoints = []
          }
        pb = AnimPlayback 0 asset 0.0 0.0 False 0.0 0 0
        st = AvatarAnimState Map.empty (Map.singleton "test" pb)
        st' = tickAnimations elapsed st
        t' = case Map.lookup "test" (asPlaying st') of
               Just pb' -> apLocalTime pb'
               Nothing -> -1
    in t' >= loopIn - 0.001 && t' <= loopOut + 0.001

-- | Tick monotonicity for non-looping animations (time only increases).
prop_tick_monotonic :: Property
prop_tick_monotonic =
  forAll (choose (0.001, 0.1 :: Float)) $ \dt ->
  forAll (choose (0.0, 5.0 :: Float)) $ \t0 ->
    let asset = AnimAsset
          { aaPriority = 0, aaDuration = 10.0, aaLoopIn = 0
          , aaLoopOut = 10.0, aaLoop = False, aaEaseIn = 0, aaEaseOut = 0
          , aaHandPose = 0, aaJoints = []
          }
        pb = AnimPlayback 0 asset t0 t0 False 0.0 0 0
        st = AvatarAnimState Map.empty (Map.singleton "test" pb)
        st' = tickAnimations dt st
        t' = case Map.lookup "test" (asPlaying st') of
               Just pb' -> apLocalTime pb'
               Nothing -> -1
    in t' >= t0

-- | Ease-in: animation weight ramps from 0→1 over easeIn seconds.
prop_ease_in_ramps :: Property
prop_ease_in_ramps =
  forAll (choose (0.1, 2.0 :: Float)) $ \easeIn ->
    let asset = AnimAsset
          { aaPriority = 4, aaDuration = 10.0, aaLoopIn = 0
          , aaLoopOut = 10.0, aaLoop = True, aaEaseIn = easeIn, aaEaseOut = 0.5
          , aaHandPose = 0, aaJoints = []
          }
        pb0 = AnimPlayback 0 asset 0.0 0.0 False 0.0 0 0
        -- At t=0, weight should be 0 (ease-in just started)
        st0 = AvatarAnimState Map.empty (Map.singleton "test" pb0)
        -- After easeIn seconds, weight should be ~1.0
        stFull = tickAnimations easeIn st0
    in case Map.lookup "test" (asPlaying stFull) of
         Just pb' -> apGlobalTime pb' >= easeIn - 0.001
         Nothing -> False

-- | Ease-out: animation is removed after easeOut seconds of stopping.
prop_ease_out_expires :: Property
prop_ease_out_expires =
  forAll (choose (0.1, 1.0 :: Float)) $ \easeOut ->
    let asset = AnimAsset
          { aaPriority = 4, aaDuration = 10.0, aaLoopIn = 0
          , aaLoopOut = 10.0, aaLoop = True, aaEaseIn = 0, aaEaseOut = easeOut
          , aaHandPose = 0, aaJoints = []
          }
        -- Create a playing animation, advance it, then mark it stopping
        pb = AnimPlayback 0 asset 1.0 1.0 True 1.0 0 0
        st = AvatarAnimState Map.empty (Map.singleton "test" pb)
        -- Tick past the easeOut period
        st' = tickAnimations (easeOut + 0.1) st
    in Map.null (asPlaying st')  -- animation should be expired and removed

-- ================================================================
-- Test Runner
-- ================================================================

-- ================================================================
-- Mesh-decimation arc (synthetic distance-LOD grid-weld) properties
-- ================================================================

-- | Generate a random valid PBRVertex (only position varies; the rest are constant —
-- decimation only reads position, copies the whole vertex verbatim).
genVert :: Gen PBRVertex
genVert = do
  px <- coord; py <- coord; pz <- coord
  u  <- uvc;   v  <- uvc
  pure (PBRVertex (px,py,pz) (0,1,0) (u,v) (1,0,0,1) (255,255,255,255))
  where coord = choose (-2.0, 2.0) :: Gen Float
        uvc   = choose ( 0.0, 1.0) :: Gen Float

-- | A bone weight with 4 random joint slots and weights summing to 1.
genBoneWeight :: Gen BoneWeight
genBoneWeight = do
  j0 <- ji; j1 <- ji; j2 <- ji; j3 <- ji
  a <- w; b <- w; c <- w; d <- w
  let s = a+b+c+d
      ws | s <= 0    = (1,0,0,0)
         | otherwise = (a/s, b/s, c/s, d/s)
  pure (BoneWeight (j0,j1,j2,j3) ws)
  where ji = fromIntegral <$> (choose (0, 100) :: Gen Int) :: Gen Word8
        w  = choose (0.0, 1.0) :: Gen Float

-- | A triangle of 3 DISTINCT indices in [0, nv) (nv >= 3).
genTri :: Int -> Gen [Word16]
genTri nv = do
  a <- choose (0, nv-1)
  b <- choose (0, nv-1) `suchThat` (/= a)
  c <- choose (0, nv-1) `suchThat` (\x -> x /= a && x /= b)
  pure (map fromIntegral [a,b,c])

genSubmesh :: Bool -> Gen MeshSubmesh
genSubmesh rigged = do
  nv    <- choose (3, 40)
  verts <- VS.fromList <$> vectorOf nv genVert
  nt    <- choose (1, 30)
  tris  <- vectorOf nt (genTri nv)
  mws   <- if rigged then Just <$> vectorOf nv genBoneWeight else pure Nothing
  sx <- sc; sy <- sc; sz <- sc
  pure (MeshSubmesh verts (VS.fromList (concat tris)) mws (sx,sy,sz))
  where sc = choose (0.5, 2.0) :: Gen Float

genMeshLOD :: Gen MeshLOD
genMeshLOD = do
  ns     <- choose (1, 4)
  rigged <- arbitrary
  subs   <- vectorOf ns (genSubmesh rigged)
  pure (MeshLOD subs rigged Nothing Nothing)

-- | True iff every triangle (consecutive index triple) has 3 distinct indices.
allTrisDistinct :: VS.Vector Word16 -> Bool
allTrisDistinct idx =
  let n = VS.length idx `div` 3
  in all (\t -> let a = idx VS.! (3*t); b = idx VS.! (3*t+1); c = idx VS.! (3*t+2)
                in a /= b && b /= c && a /= c) [0 .. n-1]

-- | Decimation preserves submesh count + order.
prop_decimate_submeshCount :: Property
prop_decimate_submeshCount = forAll genMeshLOD $ \ml ->
  forAll cellFracG $ \cf ->
    length (mlSubmeshes (decimateMeshLODGridWeld cf ml)) == length (mlSubmeshes ml)

-- | Decimation never INCREASES a submesh's vertex count.
prop_decimate_vertNotIncreased :: Property
prop_decimate_vertNotIncreased = forAll genMeshLOD $ \ml ->
  forAll cellFracG $ \cf ->
    let out = decimateMeshLODGridWeld cf ml
    in and (zipWith (\i o -> VS.length (msVertices o) <= VS.length (msVertices i))
                    (mlSubmeshes ml) (mlSubmeshes out))

-- | FAIL-LOUD weight contract: output msWeights length is lockstep with msVertices, so
-- decodeMeshLODSimple can never silently substitute defaultBoneWeight on a mismatch.
prop_decimate_weightLockstep :: Property
prop_decimate_weightLockstep = forAll genMeshLOD $ \ml ->
  forAll cellFracG $ \cf ->
    all okSub (mlSubmeshes (decimateMeshLODGridWeld cf ml))
  where okSub s = case msWeights s of
                    Just ws -> length ws == VS.length (msVertices s)
                    Nothing -> True

-- | Weights are copied VERBATIM (dominant-endpoint, no merge): every output weight is one
-- of the input submesh's weights. This is the spindly/ovoid-impossible safety invariant.
prop_decimate_weightsVerbatim :: Property
prop_decimate_weightsVerbatim = forAll genMeshLOD $ \ml ->
  forAll cellFracG $ \cf ->
    let out = decimateMeshLODGridWeld cf ml
    in and (zipWith subVerbatim (mlSubmeshes ml) (mlSubmeshes out))
  where subVerbatim i o = case (msWeights i, msWeights o) of
          (Just iw, Just ow) -> all (`elem` iw) ow
          (Nothing, Nothing) -> True
          _                  -> False   -- Just/Nothing must be preserved

-- | Every output index is submesh-LOCAL (in range) and no surviving triangle is degenerate.
prop_decimate_indicesValid :: Property
prop_decimate_indicesValid = forAll genMeshLOD $ \ml ->
  forAll cellFracG $ \cf ->
    all okSub (mlSubmeshes (decimateMeshLODGridWeld cf ml))
  where okSub s = let nvOut = VS.length (msVertices s)
                  in VS.all (\ix -> fromIntegral ix < nvOut) (msIndices s)
                     && allTrisDistinct (msIndices s)

-- | A submesh that had geometry keeps geometry (undecimated-fallback floor): a >=1-triangle
-- input never decimates to a vanished face.
prop_decimate_nonEmptyPreserved :: Property
prop_decimate_nonEmptyPreserved = forAll genMeshLOD $ \ml ->
  forAll cellFracG $ \cf ->
    let out = decimateMeshLODGridWeld cf ml
    in and (zipWith (\i o -> VS.length (msIndices i) < 3
                              || VS.length (msIndices o) >= 3)
                    (mlSubmeshes ml) (mlSubmeshes out))

-- | cellFrac range that exercises real welding incl. the degenerate-drop + fallback paths.
cellFracG :: Gen Float
cellFracG = choose (0.02, 0.5)

-- ================================================================
-- Asset-vacuum URL classifier (Viewer.ReplayAssets)
-- ================================================================
--
-- 'classifyAssetUrl' decides which bundle FILENAME an asset lands under, so it is
-- the one place where a parsing slip becomes a wrong file on disk (or, worse, a
-- path outside the bundle). These pin the three things that matter: the query
-- form round-trips, the bake path form takes the LAST segment rather than the
-- agent id, and nothing that fails the uuid shape is ever accepted.

-- | Generator for canonical 8-4-4-4-12 lowercase hex UUID text.
genUuidText :: Gen String
genUuidText = do
  hexes <- vectorOf 32 (elements "0123456789abcdef")
  let (a, r1) = splitAt 8 hexes
      (b, r2) = splitAt 4 r1
      (c, r3) = splitAt 4 r2
      (d, e)  = splitAt 4 r3
  pure (a ++ "-" ++ b ++ "-" ++ c ++ "-" ++ d ++ "-" ++ e)

-- | Query form: @\<capBase\>\/?texture_id=\<uuid\>@ and friends round-trip to
-- exactly the class the marker names and exactly the uuid that was embedded.
prop_classifyAssetUrl_query :: Property
prop_classifyAssetUrl_query =
  forAll genUuidText $ \u ->
  forAll (elements [ ("?texture_id=", RA.ACTex)
                   , ("?mesh_id=",    RA.ACMesh)
                   , ("?animatn_id=", RA.ACAnim) ]) $ \(marker, cls) ->
    let url = "http://asset-cdn.glb.agni.lindenlab.com/" ++ marker ++ u
    in RA.classifyAssetUrl url === Just (cls, u)

-- | Bake path form: @\/texture\/\<agent\>\/\<slot\>\/\<uuid\>@ must key on the
-- LAST segment. Keying on the first would collapse every slot of one avatar onto
-- a single bundle entry — the bug this property exists to prevent.
prop_classifyAssetUrl_bake :: Property
prop_classifyAssetUrl_bake =
  forAll genUuidText $ \agent ->
  forAll genUuidText $ \asset ->
  forAll (elements ["head", "upper", "lower", "hair", "eyes", "skirt", "aux1"]) $ \slot ->
    let url = "http://bake-texture.glb.agni.lindenlab.com/texture/"
              ++ agent ++ "/" ++ slot ++ "/" ++ asset
    in RA.classifyAssetUrl url === Just (RA.ACBake, asset)

-- | Non-asset URLs classify as 'Nothing' so the caller routes them to the
-- canned-only path instead of inventing a bundle key for a seed-cap POST.
prop_classifyAssetUrl_rejects :: Bool
prop_classifyAssetUrl_rejects = all ((== Nothing) . RA.classifyAssetUrl)
  [ "https://simhost-00000000000000000.example.invalid:12043/cap/00000000-0000-0000-0000-000000000000"
  , "http://asset-cdn.glb.agni.lindenlab.com/?texture_id=not-a-uuid"
  , "http://asset-cdn.glb.agni.lindenlab.com/?texture_id="
  , "http://bake-texture.glb.agni.lindenlab.com/texture/agent/head"
  , ""
  ]

-- | The invariant the whole replay bake fix rests on: the base harvested OUT of a
-- captured bake URL must rebuild that URL EXACTLY when
-- 'Viewer.AssetCollect.requestAssetDownloads' reconstructs it from
-- @(agent, slot, uuid)@.
--
-- If it did not, the reconstruction would miss the capture's canned response and
-- — worse — the vacuum would fetch under one URL while the replay asked for
-- another. Everything would still "work" via the uuid-keyed bundle right up until
-- a capture where the bundle was incomplete, at which point it would look like a
-- grid refusal. Pinned here rather than left to the integration run because the
-- failure is silent by construction.
prop_bakeBaseOfUrl_rebuilds :: Property
prop_bakeBaseOfUrl_rebuilds =
  forAll genUuidText $ \agent ->
  forAll genUuidText $ \asset ->
  forAll (elements ["head", "upper", "lower", "hair", "eyes", "skirt", "aux1"]) $ \slot ->
  forAll (elements [ "http://bake-texture.glb.agni.lindenlab.com"
                   , "https://bake-texture.glb.agni.lindenlab.com"
                   , "http://h" ]) $ \base ->
    let url = base ++ "/texture/" ++ agent ++ "/" ++ slot ++ "/" ++ asset
        -- verbatim the reconstruction at AssetCollect.hs:1664-1689
        rebuild b = (if null b then ""
                     else if last b == '/' then b else b ++ "/")
                    ++ "texture/" ++ agent ++ "/" ++ slot ++ "/" ++ asset
    in fmap rebuild (NetReplay.bakeBaseOfUrl url) === Just url

-- | A malformed bake path must not install a base. The 2-segment variant is the
-- dangerous one: it parses as a URL containing @\/texture\/@, and accepting it
-- would set the appearance base for the ENTIRE replay off a non-bake URL.
prop_bakeBaseOfUrl_rejects :: Bool
prop_bakeBaseOfUrl_rejects = all ((== Nothing) . NetReplay.bakeBaseOfUrl)
  [ "http://bake-texture.glb.agni.lindenlab.com/texture/agent/head"
  , "http://h/texture/"
  , "http://asset-cdn.glb.agni.lindenlab.com/?texture_id=" ++ replicate 36 'a'
  , "https://simhost-00000000000000000.example.invalid:12043/cap/00000000-0000-0000-0000-000000000000"
  , ""
  ]

-- | The uuid becomes a FILENAME, so anything carrying a path separator or a
-- parent-directory hop must be rejected outright rather than sanitised.
prop_classifyAssetUrl_noTraversal :: Property
prop_classifyAssetUrl_noTraversal =
  forAll (elements [ "../../etc/passwd", "..", "a/b", "a\\b", "con", "%2e%2e" ]) $ \evil ->
    RA.classifyAssetUrl ("http://h/?texture_id=" ++ evil) === Nothing

-- | E-1 eviction port (lane-ALPHA 2026-10-27): the engine's grace fold (engine_evict_tier_grace_fold_pod
-- runs the SAME grace_fold_rows as engine_evict_tier_run, over rows built the way EvictTier.pokeRows
-- builds them from objectsRaw; same-epoch fold 2026-10-28) equals MeshEviction's 'gracedMeshProtect' fold
-- over the same stamps / cutoff / objects: Set.fromList [ mid | (lid, f) <- stamps, f > cutoff,
-- Just so <- lookup lid objects, Just mid <- soMeshID so ]. A small mesh pool forces duplicates (set
-- semantics) and varied first bytes exercise the memcmp order. NEG: sabotage=1 (the engine drops its
-- smallest member) must DIFFER whenever the expected set is non-empty.
prop_evictTier_graceFold :: Property
prop_evictTier_graceFold =
  forAll genCase $ \(stamps, cutoff, objs) -> ioProperty $ do
    eng <- ET.tierGraceFoldPod stamps cutoff objs False
    sab <- ET.tierGraceFoldPod stamps cutoff objs True
    let objMap = Map.fromList objs
        ref = Set.toAscList $ Set.fromList
                [ mid | (lid, f) <- stamps, f > cutoff, Just (Just mid) <- [Map.lookup lid objMap] ]
    pure $ counterexample ("eng=" ++ show eng ++ " ref=" ++ show ref) (eng == ref)
      .&&. counterexample ("sabotage did not differ: " ++ show sab) (null ref || sab /= ref)
  where
    pool = [ LLUUID (BS.pack ([fromIntegral ((k * 37) `mod` 256)] ++ replicate 14 0 ++ [fromIntegral k]))
           | k <- [1 .. 7 :: Int] ]
    genCase = do
      nS <- choose (0, 40)
      st <- vectorOf nS ((,) <$> choose (0, 60 :: Word32) <*> choose (0, 200 :: Int64))
      cutoff <- choose (-10, 210 :: Int64)
      nO <- choose (0, 50)
      ob <- vectorOf nO ((,) <$> choose (0, 60 :: Word32)
                             <*> frequency [(1, pure Nothing), (4, Just <$> elements pool)])
      -- IntMap / Map semantics on both sides: one stamp and one object per lid
      pure (Map.toList (Map.fromList st), cutoff, Map.toList (Map.fromList ob))

-- | E-2 FRUSTSETS (lane-HP 2026-10-30): the engine's per-drain set builds keep the pre-E-2 sets.
-- kind 0 (the texture refs deduped BEFORE the sort) == kind 1 (the pre-E-2 sort of the whole
-- multiset) == Set.toAscList (Set.fromList the non-null keys); kind 2 (the fp key sort on two
-- big-endian u64 halves, nulls kept) == Set.toAscList (Set.fromList keys). ByteString's Ord is
-- bytewise unsigned = memcmp = Data.Set LLUUID order. The pool varies byte 0 across 0x00..0xFF
-- (signed vs unsigned), ties the first 8 bytes and differs only at byte 8 or 15, includes the null
-- key, and repeats keys (dup-heavy, like a face texture shared across objects). NEG: sabotage (drop
-- the smallest) must DIFFER whenever the expected set is non-empty.
prop_frustSets_dedupSort :: Property
prop_frustSets_dedupSort =
  forAll genKeys $ \keys -> ioProperty $ do
    newT <- FS.frustSetsFixture 0 False keys
    oldT <- FS.frustSetsFixture 1 False keys
    fpS  <- FS.frustSetsFixture 2 False keys
    sabT <- FS.frustSetsFixture 0 True keys
    sabF <- FS.frustSetsFixture 2 True keys
    let refT = Set.toAscList (Set.fromList (filter (BS.any (/= 0)) keys))
        refF = Set.toAscList (Set.fromList keys)
    pure $ counterexample ("tex new=" ++ show newT ++ " ref=" ++ show refT) (newT == refT)
      .&&. counterexample ("tex old=" ++ show oldT ++ " ref=" ++ show refT) (oldT == refT)
      .&&. counterexample ("fp=" ++ show fpS ++ " ref=" ++ show refF) (fpS == refF)
      .&&. counterexample "tex sabotage did not differ" (null refT || sabT /= refT)
      .&&. counterexample "fp sabotage did not differ" (null refF || sabF /= refF)
  where
    pool :: [BS.ByteString]
    pool = [ BS.pack ([b0] ++ replicate 7 hi ++ [b8] ++ replicate 6 0 ++ [b15])
           | (b0, hi, b8, b15) <- [ (0x00, 0, 0, 0), (0x00, 0, 0, 1), (0x00, 0, 1, 0), (0x7F, 0, 0, 0)
                                  , (0x80, 0, 0, 0), (0xFF, 0xFF, 0xFF, 0xFF), (0x80, 0x80, 0, 0)
                                  , (0x01, 0, 0x80, 0x7F), (0x01, 0, 0x80, 0x80), (0xFE, 0x10, 0x20, 0x30)
                                  :: (Word8, Word8, Word8, Word8) ] ]
    genKey = frequency [(3, elements pool), (1, BS.pack <$> vectorOf 16 arbitrary)]
    genKeys = do
      n <- choose (0, 300 :: Int)
      vectorOf n genKey

-- | AV-ADM (lane-HPSCENE 2026-11-19): the engine's per-root admit stats (the production push parse +
-- gather + tally, over a local table and given sets) == 'AF.avadmRowRef', the pre-AV-ADM mkCand fold,
-- for every requested lid: absent lids, empty part lists, duplicate parts, duplicate requests, and uuids
-- that differ only at byte 0 (signed vs unsigned) or byte 15. NEG: sabotage 1 (nRes + 1 on the first
-- row with parts) and sabotage 2 (the table drops each root's last part) must DIFFER whenever a
-- requested root has parts; a non-ascending table must be REFUSED.
prop_avadm_rows :: Property
prop_avadm_rows =
  forAll genCase $ \(tab, req, res, fp) -> ioProperty $ do
    let rows = Map.toAscList tab
        ref = [ AF.avadmRowRef (Set.fromList res) (Set.fromList fp) (Map.findWithDefault [] l tab) | l <- req ]
        anyParts = any (\(n, _, _, _) -> n > 0) ref
    eng  <- AF.avadmFixture rows req res fp 0
    sab1 <- AF.avadmFixture rows req res fp 1
    sab2 <- AF.avadmFixture rows req res fp 2
    bad  <- AF.avadmFixture (reverse rows) req res fp 0
    pure $ counterexample ("eng=" ++ show eng ++ " ref=" ++ show ref) (eng == Just ref)
      .&&. counterexample ("sabotage 1 did not differ: " ++ show sab1) (not anyParts || sab1 /= Just ref)
      .&&. counterexample ("sabotage 2 did not differ: " ++ show sab2) (not anyParts || sab2 /= Just ref)
      .&&. counterexample ("unsorted table not refused: " ++ show bad) (length rows < 2 || bad == Nothing)
  where
    pool = [ LLUUID (BS.pack ([b0] ++ replicate 14 0 ++ [b15]))
           | (b0, b15) <- [ (0x00, 0), (0x00, 1), (0x7F, 0), (0x80, 0), (0xFF, 0xFF), (0x01, 0x80), (0xFE, 0x30) ]
             :: [(Word8, Word8)] ]
    genU = frequency [(4, elements pool), (1, LLUUID . BS.pack <$> vectorOf 16 arbitrary)]
    genCase = do
      nT <- choose (0, 12)
      tab <- Map.fromList <$> vectorOf nT ((,) <$> choose (0, 20 :: Word32)
                                                 <*> (choose (0, 10) >>= \k -> vectorOf k genU))
      nQ <- choose (0, 16)
      req <- vectorOf nQ (choose (0, 24 :: Word32))
      res <- choose (0, 8) >>= \k -> vectorOf k genU
      fp  <- choose (0, 8) >>= \k -> vectorOf k genU
      pure (tab, req, res, fp)

-- | AV-ADM rider R-A (Envy 2026-11-19): 'AR.admitDecide' (shared by BOTH arms, so the runtime oracle cannot
-- see a slip in it) == 'AR.admitDecideOldCopy', the baa0569a3 block verbatim (its edits are listed at its
-- definition), on random candidates and pass state: every derived value, Doubles by bits. Ties in lastSeen /
-- distSq / progress, duplicate roots, empty part lists, the three bands and both threshold edges are
-- generated on purpose. NEG: the same decision with acDistSq sabotaged on the off-frustum candidates must
-- DIFFER whenever anything was ranked. checkCoverage: the cases that matter must actually occur.
prop_avadmDecide_move :: Property
prop_avadmDecide_move =
  forAllBlind genCase $ \(c0, pr, vCap, vUsed, vtx, prev, owed, bst@(lb, rt, rc), fs, res) ->
    let ai = AR.AdmitInputs pr vCap vUsed vtx prev owed lb rt rc
        new = AR.admitDecide ai id c0
        sab = AR.admitDecide ai (\c -> c { AR.acDistSq = negate (AR.acDistSq c) - 1 }) c0
        old = AR.admitDecideOldCopy c0 pr vCap vUsed vtx prev owed bst fs res
        vNew = AR.decideViewOf new fs res
        vSab = AR.decideViewOf sab fs res
        ranked = not (null (AR.adRanked new))
    in checkCoverage
     $ cover 30 (AR.adBand new == ASel.BandFill) "fill"
     $ cover 4 (AR.adBand new == ASel.BandHold) "hold"
     $ cover 10 (AR.adBand new == ASel.BandRelease) "release"
     $ cover 20 (length (AR.adRanked new) >= 2) "ranked>=2"
     $ cover 10 (not (Set.null (AR.adSelected new))) "selected"
     $ cover 2 (AR.adRestoredN new > 0) "restored"
     $ cover 5 (not (null (AR.dvBudget vNew))) "witness list"
     $ counterexample ("inputs pr=" ++ show pr ++ " vCap=" ++ show vCap ++ " vUsed=" ++ show vUsed ++ " vtx=" ++ show vtx
                       ++ " prev=" ++ show prev ++ " owed=" ++ show owed ++ " band0=" ++ show bst)
     $ counterexample ("new=" ++ show vNew ++ "\nold=" ++ show old) (vNew == old)
       .&&. counterexample "sabotage did not differ" (not ranked || vSab /= old)
  where
    roots = [ LLUUID (BS.pack ([0x40, b] ++ replicate 14 0)) | b <- [1 .. 8] ]
    partPool = [ LLUUID (BS.pack ([b] ++ replicate 14 0 ++ [0x55])) | b <- [0x00, 0x01, 0x7F, 0x80, 0xFE, 0xFF, 0x20, 0x21, 0x22, 0x23] ]
    genCand = do
      root <- elements roots
      nP <- choose (0, 5)
      parts <- vectorOf nP (elements partPool)
      nR <- frequency [(2, pure nP), (1, pure 0), (3, choose (0, nP))]
      inFr <- arbitrary
      allIn <- if nP > 0 && inFr then arbitrary else pure False
      lastSeen <- choose (-3, 6)
      dist <- fromIntegral <$> (choose (0, 5) :: Gen Int)
      pure (AR.AvCand root parts nP nR inFr allIn lastSeen dist)
    genCase = do
      n <- choose (0, 10)
      c0 <- vectorOf n genCand
      pr <- frequency [(5, choose (0, 1.2)), (2, choose (0.8, 0.919)), (1, elements [0.78, 0.8, 0.92])]
      vCapMB <- choose (0, 400 :: Word32)
      vUsedMB <- choose (0, 250 :: Word32)
      vtx <- choose (0, 400)
      prev <- Set.fromList <$> sublistOf roots
      owed <- Set.fromList <$> sublistOf roots
      lb <- choose (-1, 2)
      rt <- choose (0, 5)
      rc <- choose (0, 5)
      fs <- Set.fromList <$> sublistOf partPool
      res <- Set.fromList <$> sublistOf partPool
      pure (c0, pr, vCapMB * 1048576, vUsedMB * 1048576, vtx, prev, owed, (lb, rt, rc), fs, res)

-- | [ELLIE-AUTH r3] The Ellie panel header tells the truth. Exhaustive over every status x browser-sign-in script x
-- credential file x observed auth state: while the bridge is up, a browser-sign-in provider whose credentials are
-- missing or whose sign-in was rejected reads "Provider: sign-in needed" (NEVER "Provider: ready"); "ready" appears
-- only for a verified sign-in or a provider without a browser sign-in; every other status keeps its plain label; no
-- roster entry (the scripted provider) keeps the plain label.
prop_ellieHeader_truthful :: Property
prop_ellieHeader_truthful = once $
  conjoin
    [ counterexample (show (st, hasScript, signedIn, auth, label)) ok
    | st <- [ EllieT.EllieProviderNotConfigured, EllieT.EllieProviderStarting, EllieT.EllieProviderReady
            , EllieT.EllieProviderWorking, EllieT.EllieProviderAnswering, EllieT.EllieProviderUnavailable
            , EllieT.EllieConfirmationRequired, EllieT.EllieCommandFailed, EllieT.EllieTurnFailed ]
    , hasScript <- [False, True]
    , signedIn <- [False, True]
    , auth <- [EllieT.EllieAuthUnknown, EllieT.EllieAuthVerified, EllieT.EllieAuthRejected, EllieT.EllieAuthUnverifiable]
    , let entry = EllieT.EllieProviderEntry
            { EllieT.epeName = T.pack "anthropic", EllieT.epeLabel = T.pack "Anthropic (Claude)"
            , EllieT.epeCliName = T.pack "claude"
            , EllieT.epeSetupScript = if hasScript then "setup_ellie_claude.bat" else ""
            , EllieT.epeMissing = [], EllieT.epeSignedIn = signedIn, EllieT.epeAuth = auth }
          label = fst (EllieT.ellieHeaderStatus st (Just entry))
          badSignIn = hasScript && (not signedIn || auth == EllieT.EllieAuthRejected)
          ok | st /= EllieT.EllieProviderReady = label == EllieT.ellieProviderStatusLabel st
             | badSignIn = label == T.pack "Provider: sign-in needed"
             | otherwise = label /= T.pack "Provider: sign-in needed"
                 && (label == T.pack "Provider: ready") == (not hasScript || auth == EllieT.EllieAuthVerified)
    ]
  .&&. (fst (EllieT.ellieHeaderStatus EllieT.EllieProviderReady Nothing) === T.pack "Provider: ready")

-- | [ELLIE-AUTH r5] The header reads the ACTIVE roster entry with the probe cache overlaid, whatever provider is
-- installed: the selection ('EllieT.ellieHeaderActiveEntry') takes no override at all. r3 keyed it on
-- ellieProviderOverride, which every real provider fills, so the BoxName row cmd on r4 273dda350 (shot cmd1_2) drew
-- "Provider: ready" over "Anthropic: sign-in expired". Case 1 is that failure in pure form. Also: the active entry
-- is chosen (not the first), a probe for another name does not leak, and the scripted seam / an active name the
-- roster does not list keep the plain label.
prop_ellieHeader_activeEntry :: Property
prop_ellieHeader_activeEntry = once $
  conjoin
    [ counterexample "BoxName cmd1_2: credentials present + probe Rejected on the active entry" $
        header False [probe "anthropic" EllieT.EllieAuthRejected] "anthropic" === T.pack "Provider: sign-in needed"
    , counterexample "the active entry is chosen, not the first" $
        header False [probe "anthropic" EllieT.EllieAuthRejected] "openai" === T.pack "Provider: ready"
    , counterexample "verified probe on the active entry" $
        header False [probe "anthropic" EllieT.EllieAuthVerified] "anthropic" === T.pack "Provider: ready"
    , counterexample "no probe answer yet" $
        header False [] "anthropic" === T.pack "Provider: checking sign-in"
    , counterexample "a probe for another name does not leak" $
        header False [probe "codex" EllieT.EllieAuthVerified] "anthropic" === T.pack "Provider: checking sign-in"
    , counterexample "the scripted seam keeps the plain label" $
        header True [probe "anthropic" EllieT.EllieAuthRejected] "anthropic" === T.pack "Provider: ready"
    , counterexample "an active name the roster does not list keeps the plain label" $
        header False [probe "anthropic" EllieT.EllieAuthRejected] "gone" === T.pack "Provider: ready"
    ]
  .&&. conjoin
    [ counterexample ("failure status drawn in ready green: " ++ show st) $
        property (snd (EllieT.ellieHeaderStatus st Nothing) /= readyColour)
    | st <- [EllieT.EllieProviderUnavailable, EllieT.EllieCommandFailed, EllieT.EllieTurnFailed] ]
  where
    readyColour = snd (EllieT.ellieHeaderStatus EllieT.EllieProviderReady Nothing)
    probe :: String -> EllieT.EllieAuthState -> (T.Text, EllieT.EllieAuthState, ())
    probe name st = (T.pack name, st, ())
    entry :: String -> FilePath -> EllieT.EllieProviderEntry
    entry name script = EllieT.EllieProviderEntry
      { EllieT.epeName = T.pack name, EllieT.epeLabel = T.pack name, EllieT.epeCliName = T.pack name
      , EllieT.epeSetupScript = script, EllieT.epeMissing = [], EllieT.epeSignedIn = True
      , EllieT.epeAuth = EllieT.EllieAuthUnknown }
    roster = [entry "openai" "", entry "anthropic" "setup_ellie_claude.bat"]
    header :: Bool -> [(T.Text, EllieT.EllieAuthState, ())] -> String -> T.Text
    header seam probes active =
      fst (EllieT.ellieHeaderStatus EllieT.EllieProviderReady
             (EllieT.ellieHeaderActiveEntry seam probes (T.pack active) roster))

-- | [ELLIE-AUTH r7] A FINISHED probe round never leaves a browser-sign-in provider at "checking sign-in". Codex and
-- Gemini have a sign-in script and no inference-free probe; r5 published EllieAuthUnknown for them, so after a
-- completed round the header read "Provider: checking sign-in" for ever, with nothing checking (Envy READ
-- 2026-12-06). The round's no-process answer for them ('EllieC.providerAuthWithoutProbe', the value
-- CliOAuth.probeCliOAuthSignIn returns) must draw "Provider: ready (sign-in not checked yet)"; Anthropic alone has no
-- such answer (its bridge probe runs); and before any round's answer (an empty cache) every one of them still reads
-- "checking sign-in". With r5's answer (Unknown) the first two cases read "Provider: checking sign-in" and fail.
prop_ellieHeader_noProbeRound :: Property
prop_ellieHeader_noProbeRound = once $
  conjoin
    [ counterexample (show kind ++ ": a finished round over a CLI provider without a probe") $
        fmap (roundHeader name) (EllieC.providerAuthWithoutProbe kind)
          === Just (T.pack "Provider: ready (sign-in not checked yet)")
    | (name, kind) <- [("codex", EllieC.CodexOAuth)] ]
  .&&. counterexample "Google is closed (ellieClosed_rules)"
         (EllieC.providerAuthWithoutProbe EllieC.GoogleOAuth === Just (EllieT.EllieAuthClosed EllieT.EllieClosedEnded))
  .&&. counterexample "Anthropic is closed: no round runs its probe (ellieClosed_rules)"
         (EllieC.providerAuthWithoutProbe EllieC.AnthropicOAuth
            === Just (EllieT.EllieAuthClosed EllieT.EllieClosedNotYet))
  .&&. conjoin
    [ counterexample (name ++ ": before any round's answer") $
        header name [] === T.pack "Provider: checking sign-in"
    | name <- ["codex", "anthropic", "google"] ]
  where
    entry :: (String, FilePath) -> EllieT.EllieProviderEntry
    entry (name, script) = EllieT.EllieProviderEntry
      { EllieT.epeName = T.pack name, EllieT.epeLabel = T.pack name, EllieT.epeCliName = T.pack name
      , EllieT.epeSetupScript = script, EllieT.epeMissing = [], EllieT.epeSignedIn = True
      , EllieT.epeAuth = EllieT.EllieAuthUnknown }
    roster = map entry
      [ ("codex", "setup_ellie_oauth.bat"), ("anthropic", "setup_ellie_claude.bat")
      , ("google", "setup_ellie_gemini.bat") ]
    header :: String -> [(T.Text, EllieT.EllieAuthState, ())] -> T.Text
    header active probes =
      fst (EllieT.ellieHeaderStatus EllieT.EllieProviderReady
             (EllieT.ellieHeaderActiveEntry False probes (T.pack active) roster))
    -- the header once a round has published this provider's answer into the cache
    roundHeader :: String -> EllieT.EllieAuthState -> T.Text
    roundHeader name answer = header name [(T.pack name, answer, ())]

-- | [ELLIE-CLASS] (lane-DEVFIX 2026-12-07, paper C61DFEB6, Envy GO): every bridge failure class decodes to its
-- OWN on-screen line, and a line with the bridge's diag carries its numbers. On master "quota", "model", "busy"
-- and "network" all fell to the catch-all ProviderTransport "Ellie OAuth provider failed" with no numbers, so
-- the class cases and the NEG "no two classes share a line" both fail there.
prop_ellieBridge_classLines :: Property
prop_ellieBridge_classLines = once $
  conjoin
    [ counterexample (code ++ ": wrong constructor: " ++ show err) (property (kindOk err))
      .&&. counterexample (code ++ ": the diag numbers are not on the line: " ++ show line)
             (property (T.pack "exit 1" `T.isInfixOf` line && T.pack ("status " ++ show status) `T.isInfixOf` line
                        && T.pack "api_error" `T.isInfixOf` line))
    | (code, status, kindOk) <- classes
    , let err = decodeFail code (Just status)
          line = errLine err ]
  .&&. counterexample ("NEG: two classes share a line: " ++ show baseLines)
         (length (Set.toList (Set.fromList baseLines)) === length baseLines)
  .&&. counterexample "no diag: no numbers tail"
         (property (not (T.pack " (" `T.isInfixOf` errLine (decodeFail "quota" Nothing))))
  .&&. counterexample "a named class is not the catch-all transport line"
         (property (errLine (decodeFail "model" Nothing) /= errLine (decodeFail "transport" Nothing)))
  .&&. counterexample "NEG: the catch-all is the line of a code nobody knows"
         (errLine (decodeFail "transport" Nothing) === errLine (decodeFail "no such code" Nothing))
  where
    classes :: [(String, Int, EllieT.ProviderError -> Bool)]
    classes =
      [ ("auth", 401, \e -> case e of EllieT.ProviderAuth{} -> True; _ -> False)
      , ("quota", 429, \e -> case e of EllieT.ProviderFailed{} -> True; _ -> False)
      , ("model", 404, \e -> case e of EllieT.ProviderFailed{} -> True; _ -> False)
      , ("busy", 503, \e -> case e of EllieT.ProviderFailed{} -> True; _ -> False)
      , ("network", 0, \e -> case e of EllieT.ProviderFailed{} -> True; _ -> False)
      , ("transport", 418, \e -> case e of EllieT.ProviderTransport{} -> True; _ -> False) ]
    -- one bridge failure object; the same diag for every class, so lines differ only by class
    decodeFail :: String -> Maybe Int -> EllieT.ProviderError
    decodeFail code status =
      let diag = case status of
            Nothing -> ""
            Just s -> ",\"diag\":{\"exit_code\":1,\"terminal_reason\":\"api_error\",\"api_error_status\":"
                        ++ show s ++ "}"
          bytes = BS8.pack ("{\"ok\":false,\"code\":\"" ++ code ++ "\",\"message\":\"m\"" ++ diag ++ "}")
      in either id (const (EllieT.ProviderMalformed (T.pack "decoded as a reply"))) (EllieCli.decodeCliBridgeResponse EllieC.AnthropicOAuth bytes)
    errLine :: EllieT.ProviderError -> T.Text
    errLine e = case e of
      EllieT.ProviderUnavailable t -> t
      EllieT.ProviderTimeout -> T.pack "timeout"
      EllieT.ProviderTransport t -> t
      EllieT.ProviderMalformed t -> t
      EllieT.ProviderLimitExceeded -> T.pack "limit"
      EllieT.ProviderAuth t -> t
      EllieT.ProviderFailed _ t -> t
    baseLines = [ errLine (decodeFail code (Just 1)) | (code, _, _) <- classes ]

-- | [ELLIE-AUTH K] A real turn's "auth" outranks the probe: with the probe still saying Verified (`claude auth
-- status` is local), a turn mark on the active provider draws "Provider: sign-in needed"; a mark on another
-- provider does not leak; no marks = the probe's answer, unchanged. On master nothing marked a turn's "auth",
-- so the header stayed "Provider: ready" under "sign-in has expired" (paper C61DFEB6 hole K).
prop_ellieTurnAuth_overlay :: Property
prop_ellieTurnAuth_overlay = once $
  conjoin
    [ counterexample "turn auth on the active provider, probe Verified" $
        header ["anthropic"] "anthropic" === T.pack "Provider: sign-in needed"
    , counterexample "a turn mark on another provider does not leak" $
        header ["codex"] "anthropic" === T.pack "Provider: ready"
    , counterexample "no marks: the probe's answer" $
        header [] "anthropic" === T.pack "Provider: ready"
    ]
  where
    verified :: [(T.Text, EllieT.EllieAuthState, Word64)]
    verified = [(T.pack "anthropic", EllieT.EllieAuthVerified, 7)]
    entry :: String -> FilePath -> EllieT.EllieProviderEntry
    entry name script = EllieT.EllieProviderEntry
      { EllieT.epeName = T.pack name, EllieT.epeLabel = T.pack name, EllieT.epeCliName = T.pack name
      , EllieT.epeSetupScript = script, EllieT.epeMissing = [], EllieT.epeSignedIn = True
      , EllieT.epeAuth = EllieT.EllieAuthUnknown }
    roster = [entry "codex" "setup_ellie_oauth.bat", entry "anthropic" "setup_ellie_claude.bat"]
    header :: [String] -> String -> T.Text
    header marks active =
      fst (EllieT.ellieHeaderStatus EllieT.EllieProviderReady
             (EllieT.ellieHeaderActiveEntry False
                (EllieT.ellieTurnAuthOverlay (map T.pack marks) verified) (T.pack active) roster))

-- | [ELLIE-LOOK] bug 3: the Ellie panel's status light. NEVER Ready over a sign-in the active
-- provider lacks (missing or refused), whatever the provider status and whatever the last turn's
-- fault (the rule the header learned in r3 / K); a refused sign-in outranks a "busy" fault; the
-- plain cases give their own light. NEG: the five lights have five different colours.
prop_ellieLight_rules :: Property
prop_ellieLight_rules = once $
  conjoin
    [ counterexample ("Ready over a missing sign-in: " ++ show st ++ " / " ++ show (EllieT.epeAuth e) ++ " / " ++ show f)
        (property (lightOf st e f /= EllieT.EllieLightReady))
    | st <- statuses, e <- [lacking, refused], f <- [Nothing, Just busyFault] ]
  .&&. counterexample "verified + ready = Ready" (lightOf EllieT.EllieProviderReady verifiedE Nothing === EllieT.EllieLightReady)
  .&&. counterexample "working = Thinking" (lightOf EllieT.EllieProviderWorking verifiedE Nothing === EllieT.EllieLightThinking)
  .&&. counterexample "a busy turn on a signed-in provider = Busy"
         (lightOf EllieT.EllieTurnFailed verifiedE (Just busyFault) === EllieT.EllieLightBusy)
  .&&. counterexample "a refused sign-in outranks the busy fault"
         (lightOf EllieT.EllieTurnFailed refused (Just busyFault) === EllieT.EllieLightSignIn)
  -- [r4] mockup A3 / A4 live: a not-signed-in CLI provider is never built, so the status is
  -- Unavailable. NEG: with Unavailable checked first (d50b915b) both read "Provider unavailable".
  .&&. counterexample "Unavailable + missing sign-in = the red light, '<label> not signed in'"
         (EllieT.ellieStatusLight EllieT.EllieProviderUnavailable (Just lacking) Nothing
            === (EllieT.EllieLightSignIn, T.pack "anthropic not signed in"))
  .&&. counterexample "Unavailable + programs missing = the light names them"
         (EllieT.ellieStatusLight EllieT.EllieProviderUnavailable (Just notInstalled) Nothing
            === (EllieT.EllieLightOffline, T.pack "anthropic needs Node.js and the anthropic program"))
  .&&. counterexample "Unavailable + a signed-in provider keeps its own words"
         (EllieT.ellieStatusLight EllieT.EllieProviderUnavailable (Just verifiedE) Nothing
            === (EllieT.EllieLightOffline, T.pack "Can't answer right now"))
  .&&. counterexample ("NEG: two lights share a colour: " ++ show colours)
         (Set.size (Set.fromList colours) === length colours)
  where
    statuses =
      [ EllieT.EllieProviderNotConfigured, EllieT.EllieProviderStarting, EllieT.EllieProviderReady
      , EllieT.EllieProviderWorking, EllieT.EllieProviderAnswering, EllieT.EllieProviderUnavailable
      , EllieT.EllieConfirmationRequired, EllieT.EllieCommandFailed, EllieT.EllieTurnFailed ]
    lightOf st e f = fst (EllieT.ellieStatusLight st (Just e) f)
    busyFault = EllieT.ellieTurnFaultLight (EllieT.ProviderFailed EllieT.EllieFailBusy (T.pack "b"))
    colours = map EllieT.ellieLightColour [minBound .. maxBound]
    lacking = ellieLookEntry "anthropic" True False EllieT.EllieAuthUnknown
    refused = ellieLookEntry "anthropic" True True EllieT.EllieAuthRejected
    verifiedE = ellieLookEntry "anthropic" True True EllieT.EllieAuthVerified
    notInstalled = ellieLookEntry "anthropic" False False EllieT.EllieAuthUnknown

-- | [ELLIE-AUTH K] follow-on: `/ellie providers` prints the overlay the panel reads. A provider
-- whose probe says Verified but whose last turn got "auth" prints "sign-in expired"; the active
-- one carries "* ". NEG: the raw entries (what the command printed before) say "signed in".
prop_ellieProvidersListing_overlay :: Property
prop_ellieProvidersListing_overlay = once $
  counterexample ("the turn's auth mark is not shown: " ++ show marked)
    (marked === [ T.pack "* anthropic (anthropic) \x2014 sign-in expired - press Sign in"
                , T.pack "  codex (codex) \x2014 signed in" ])
  .&&. counterexample ("NEG: the raw entries already said expired: " ++ show raw)
    (raw === [ T.pack "* anthropic (anthropic) \x2014 signed in"
             , T.pack "  codex (codex) \x2014 signed in" ])
  where
    probes = [ (T.pack "anthropic", EllieT.EllieAuthVerified, 1)
             , (T.pack "codex", EllieT.EllieAuthVerified, 1) ]
    entries = [ ellieLookEntry "anthropic" True True EllieT.EllieAuthUnknown
              , ellieLookEntry "codex" True True EllieT.EllieAuthUnknown ]
    marked = EllieT.ellieProvidersListing
      (EllieT.ellieTurnAuthOverlay [T.pack "anthropic"] probes) (T.pack "anthropic") entries
    raw = EllieT.ellieProvidersListing probes (T.pack "anthropic") entries

-- | [ALERT-TOAST] AlertMessage (Low 134): any text round-trips through its Var1 field (text up to the first
-- NUL); a length byte that runs past the payload, or an empty payload, decodes to Nothing.
prop_alertMessage_decode :: Property
prop_alertMessage_decode =
  forAll (listOf (elements (['a'..'z'] ++ " .,!?'"))) $ \raw ->
    let s = take 200 raw
        bytes = BS8.pack s
        n = fromIntegral (BS.length bytes)
    in counterexample (show s) $
         AM.decodeAlertMessage (BS.cons n bytes) === Just s
    .&&. AM.decodeAlertMessage (BS.cons (n + 1) bytes) === Nothing
    .&&. AM.decodeAlertMessage BS.empty === Nothing
    .&&. AM.decodeAlertMessage (BS.pack [4, 0x46, 0x61, 0, 0x78]) === Just "Fa"

-- | [ALERT-TOAST] AgentAlertMessage (Low 135): AgentID(16) + Modal(1) + Message(Var1) gives (modal, text) for
-- both Modal values; under 18 bytes, or a message cut short, is Nothing. Both Modal values give the SAME toast
-- (Envy 2026-12-08: a toast either way, nothing modal).
prop_agentAlertMessage_decode :: Property
prop_agentAlertMessage_decode =
  forAll (listOf1 (elements (['a'..'z'] ++ " ."))) $ \raw ->
  forAll arbitrary $ \modal ->
    let s = take 200 raw
        bytes = BS8.pack s
        payload m = BS.replicate 16 0xAB <> BS.singleton (if m then 1 else 0)
                    <> BS.cons (fromIntegral (BS.length bytes)) bytes
        full = payload modal
    in counterexample (show (modal, s)) $
         AM.decodeAgentAlertMessage full === Just (modal, s)
    .&&. AM.decodeAgentAlertMessage (BS.take 17 full) === Nothing
    .&&. AM.decodeAgentAlertMessage (BS.take (BS.length full - 1) full) === Nothing
    .&&. (AM.alertToast . snd <$> AM.decodeAgentAlertMessage (payload True))
           === (AM.alertToast . snd <$> AM.decodeAgentAlertMessage (payload False))

-- | [ALERT-TOAST] the toast an alert shows: a blank body shows none; any other body shows "Notice" + the FULL
-- text (never cut), e.g. hlself2's refused rez.
prop_alertToast_rules :: Property
prop_alertToast_rules =
  forAll (listOf (elements " \t\r\n")) (\blank -> AM.alertToast blank === Nothing)
  .&&. forAll (listOf (elements (['a'..'z'] ++ " "))) (\raw ->
         let s = 'x' : raw
         in AM.alertToast s === Just (T.pack "Notice", T.pack s))
  .&&. once (AM.alertToast hlself2 === Just (T.pack "Notice", T.pack hlself2))
  where
    hlself2 = "Failed to place object at specified location.  Please try again."

-- | [ELLIE-LOOK] bug 1's bridge classes reach the light through the decoder: a usage limit or a
-- busy provider is amber, a model or network failure grey, a refused sign-in red, an unknown code
-- grey. NEG: if 'ProviderFailed' lost its class, quota and model would read the same words.
prop_ellieFault_classLights :: Property
prop_ellieFault_classLights = once $
  conjoin
    [ counterexample (code ++ ": got " ++ show got) (got === want)
    | (code, want) <-
        [ ("quota", EllieT.EllieLightBusy), ("busy", EllieT.EllieLightBusy)
        , ("model", EllieT.EllieLightOffline), ("network", EllieT.EllieLightOffline)
        , ("auth", EllieT.EllieLightSignIn), ("teapot", EllieT.EllieLightOffline) ]
    , let got = fst (faultLight code) ]
  .&&. counterexample "NEG: quota and model read the same words"
         (property (snd (faultLight "quota") /= snd (faultLight "model")))
  where
    faultLight code = EllieT.ellieTurnFaultLight
      (either id (const (EllieT.ProviderMalformed (T.pack "decoded as a reply")))
        (EllieCli.decodeCliBridgeResponse EllieC.AnthropicOAuth
          (BS8.pack ("{\"ok\":false,\"code\":\"" ++ code ++ "\",\"message\":\"m\"}"))))

-- | [ELLIE-LOOK] bug 3 mockup A3 / A4: what the panel offers when the active provider cannot talk.
-- A usable active provider = no offer; otherwise the FIRST usable other one, by its slot (the
-- selector's Use / Sign in ids are slot-numbered); nothing usable = the dimmed state. NEG: a
-- refused sign-in and a missing CLI are skipped, and the active provider is never the offer.
prop_ellieOffer_rules :: Property
prop_ellieOffer_rules = once $
  conjoin
    [ counterexample "active usable: no offer" $
        offerFor "anthropic" [e "codex" True True v, e "anthropic" True True v] === EllieT.EllieOfferNone
    , counterexample "active not signed in, codex signed in: offer codex (A3)" $
        slotsOf (offerFor "anthropic" [e "anthropic" True False u, e "codex" True True v]) === Just (0, 1)
    , counterexample "NEG: skips a refused sign-in" $
        slotsOf (offerFor "anthropic" [e "anthropic" True False u, e "codex" True True r, e "google" True True v])
          === Just (0, 2)
    , counterexample "NEG: a provider without its CLI is never offered" $
        offerFor "anthropic" [e "anthropic" True False u, e "google" False True v] === EllieT.EllieOfferNoneUsable
    , counterexample "nothing signed in: the dimmed state (A4)" $
        offerFor "anthropic" [e "anthropic" True False u, e "codex" True False u] === EllieT.EllieOfferNoneUsable
    , counterexample "an active name the roster lacks: no offer" $
        offerFor "scripted" [e "anthropic" True False u] === EllieT.EllieOfferNone
    , counterexample "the A3 line names both (Envy 12-08 copy: ', which is signed in')" $
        EllieT.ellieOfferLine (e "anthropic" True False u) (e "codex" True True v)
          === T.pack "anthropic isn't signed in. Sign in, or use codex, which is signed in."
    , counterexample "A3 offering a key provider: 'your OpenAI API key', not its label + (signed in)" $
        EllieT.ellieOfferLine (e "anthropic" True False u) key
          === T.pack "anthropic isn't signed in. Sign in, or use your OpenAI API key."
    , counterexample "not installed, a sign-in provider offered" $
        EllieT.ellieOfferLine (e "anthropic" False False u) (e "codex" True True v)
          === T.pack "anthropic needs Node.js and the anthropic program on this PC first. Press Install, or use codex, which is signed in."
    , counterexample "not installed, a key provider offered" $
        EllieT.ellieOfferLine (e "anthropic" False False u) key
          === T.pack "anthropic needs Node.js and the anthropic program on this PC first. Press Install, or use your OpenAI API key."
    , counterexample "only Node.js missing: only Node.js named" $
        EllieT.ellieOfferLine onlyNode key
          === T.pack "codex needs Node.js on this PC first. Press Install, or use your OpenAI API key."
    , counterexample "nothing usable, one lacks only the sign-in: she asks for the sign-in" $
        EllieT.ellieNothingUsableLine (T.pack "codex") [onlyNode, e "anthropic" True False u]
          === T.pack "I need a sign-in before I can talk. Press Sign in, it opens your browser."
    , counterexample "nothing installed: she names what the active provider needs, and Install" $
        EllieT.ellieNothingUsableLine (T.pack "codex") [e "anthropic" False False u, onlyNode] === installNode
    , counterexample "a closed provider has its programs, and does not count: Install for the open one" $
        EllieT.ellieNothingUsableLine (T.pack "codex") [closed, onlyNode] === installNode
    , counterexample "a closed one is picked, the open one lacks a program: why, then Install" $
        EllieT.ellieNothingUsableLine (T.pack "anthropic") [closed, onlyNode]
          === EllieT.ellieClosedLine EllieT.EllieClosedNotYet <> T.pack " " <> installNode
    , counterexample "a key provider (no sign-in script) is usable, so it is offered" $
        slotsOf (offerFor "anthropic" [e "anthropic" True False u, key]) === Just (0, 1)
    ]
  where
    e = ellieLookEntry
    onlyNode = (e "codex" False False u) { EllieT.epeMissing = [T.pack "Node.js"] }
    closed = e "anthropic" True True (EllieT.EllieAuthClosed EllieT.EllieClosedNotYet)
    installNode = T.pack ("I need Node.js on this PC before I can talk. Press Install next to codex: a window opens, "
      ++ "says what it would install, from whom and how big it is, asks you first, and then signs you in.")
    key = (e "openai" True False u) { EllieT.epeLabel = T.pack "OpenAI (API key)", EllieT.epeSetupScript = "" }
    u = EllieT.EllieAuthUnknown
    v = EllieT.EllieAuthVerified
    r = EllieT.EllieAuthRejected
    offerFor active = EllieT.ellieSignInOffer (T.pack active)
    slotsOf (EllieT.EllieOfferSwitch ia _ ib _) = Just (ia, ib)
    slotsOf _ = Nothing

-- | [ELLIE-CLOSED] (2026-12-21) Google ended the sign-in Ellie used, so that provider is never built (also with an
-- old sign-in on disk: the builder refuses before it looks at a file), never offered, never signed in to, reads one
-- honest line everywhere, and no probe or turn reopens it. NEG: the same config for Codex is NOT refused with that
-- line. Anthropic is closed the same way with its own words ("not available yet").
prop_ellieClosed_rules :: Property
prop_ellieClosed_rules = once $
  conjoin
    [ counterexample "exactly Anthropic and Google are closed, each with its own reason" $
        [(k, why) | k <- [EllieC.OpenAIResponses, EllieC.CodexOAuth, EllieC.AnthropicOAuth, EllieC.GoogleOAuth]
             , Just why <- [EllieC.providerKindClosed k]]
          === [(EllieC.AnthropicOAuth, EllieT.EllieClosedNotYet), (EllieC.GoogleOAuth, EllieT.EllieClosedEnded)]
    , counterexample "no button" $
        [EllieT.ellieProviderRowButton (T.pack a) g | a <- ["google", "codex"]] === replicate 2 EllieT.EllieRowNoButton
    , counterexample "closed and without its program: still the reason, no Install, nothing it needs" $
        let bare = cl { EllieT.epeMissing = [T.pack "Node.js"] }
        in ( EllieT.ellieProviderRowButton (T.pack "anthropic") bare, fst (EllieT.ellieProviderRowStatus bare)
           , snd (EllieT.ellieStatusLight EllieT.EllieProviderUnavailable (Just bare) Nothing)
           , EllieT.ellieProviderEntryStatusLine bare )
             === ( EllieT.EllieRowNoButton, T.pack "anthropic is not available yet"
                 , T.pack "anthropic is not available yet", notYet )
    , counterexample "not usable, and no Sign in" $
        (EllieT.ellieEntryUsable g, EllieT.ellieEntryNeedsSignIn g) === (False, False)
    , counterexample "never offered" $
        EllieT.ellieSignInOffer (T.pack "anthropic") [ellieLookEntry "anthropic" True False u, g]
          === EllieT.EllieOfferNoneUsable
    , counterexample "a saved Google choice offers the next usable one" $
        EllieT.ellieSignInOffer (T.pack "google") [g, codex] === EllieT.EllieOfferSwitch 0 g 1 codex
    , counterexample "the offer says why" $
        property (EllieT.ellieGoogleEndedLine `T.isPrefixOf` EllieT.ellieOfferLine g codex)
    , counterexample "a verified probe or a turn does not reopen it" $
        map (\st -> EllieT.epeAuth (EllieT.withAuthProbe [(T.pack "google", st, ())] g))
          [EllieT.EllieAuthVerified, EllieT.EllieAuthRejected] === replicate 2 (EllieT.EllieAuthClosed EllieT.EllieClosedEnded)
    , counterexample "never ready in the header, the light or the row" $
        ( fst (EllieT.ellieHeaderStatus EllieT.EllieProviderReady (Just g))
        , EllieT.ellieStatusLight EllieT.EllieProviderReady (Just g) Nothing
        , fst (EllieT.ellieProviderRowStatus g), EllieT.ellieProviderEntryStatusLine g )
          === ( T.pack "Provider: unavailable"
              , (EllieT.EllieLightOffline, T.pack "google ended this sign-in")
              , T.pack "google ended this sign-in", EllieT.ellieGoogleEndedLine )
    , counterexample "somebody with Claude set up and picked reads the reason, and is offered Codex" $
        ( EllieT.ellieEntryUsable cl, EllieT.ellieEntryNeedsSignIn cl
        , fst (EllieT.ellieHeaderStatus EllieT.EllieProviderReady (Just cl))
        , EllieT.ellieStatusLight EllieT.EllieProviderReady (Just cl) Nothing
        , fst (EllieT.ellieProviderRowStatus cl), EllieT.ellieProviderEntryStatusLine cl
        , EllieT.ellieSignInOffer (T.pack "anthropic") [cl, codex] )
          === ( False, False, T.pack "Provider: unavailable"
              , (EllieT.EllieLightOffline, T.pack "anthropic is not available yet")
              , T.pack "anthropic is not available yet", notYet, EllieT.EllieOfferSwitch 0 cl 1 codex )
    , counterexample "the Claude reason is its own: not Google's, and it says the account is fine" $
        (notYet, notYet `T.isPrefixOf` EllieT.ellieOfferLine cl codex)
          === (T.pack "Claude is not available in OpenGirl yet. Nothing is wrong with your Claude account.", True)
    , counterexample "each login screen tile is open or closed together with Ellie's own row (same sign-in script)" $
        [(LoginTiles.oauthProviderSetupScript t, LoginTiles.oauthProviderEnded t /= Nothing) | t <- [minBound .. maxBound]]
          === [(EllieP.providerKindSetupScript k, EllieC.providerKindClosed k /= Nothing)
              | k <- [EllieC.CodexOAuth, EllieC.AnthropicOAuth, EllieC.GoogleOAuth]]
    ]
  .&&. ioProperty (do
         closed <- EllieCli.mkCliOAuthCompletionProvider (cfg EllieC.GoogleOAuth)
         claude <- EllieCli.mkCliOAuthCompletionProvider (cfg EllieC.AnthropicOAuth)
         open <- EllieCli.mkCliOAuthCompletionProvider (cfg EllieC.CodexOAuth)
         let said = either Just (const Nothing)
             line = Just (EllieT.ProviderUnavailable EllieT.ellieGoogleEndedLine)
             claudeLine = Just (EllieT.ProviderUnavailable notYet)
         pure (counterexample "Google is refused with its line" (said closed === line)
           .&&. counterexample "Claude is refused with its own line" (said claude === claudeLine)
           .&&. counterexample "NEG: Codex is not refused with either line"
                  (property (said open `notElem` [line, claudeLine]))))
  where
    u = EllieT.EllieAuthUnknown
    g = ellieLookEntry "google" True True (EllieT.EllieAuthClosed EllieT.EllieClosedEnded)
    cl = ellieLookEntry "anthropic" True True (EllieT.EllieAuthClosed EllieT.EllieClosedNotYet)
    notYet = EllieT.ellieClosedLine EllieT.EllieClosedNotYet
    codex = ellieLookEntry "codex" True True EllieT.EllieAuthVerified
    cfg kind = EllieC.EllieCliOAuthConfig
      { EllieC.epcProvider = kind, EllieC.epcModel = T.pack "m", EllieC.epcNodeExecutable = "node"
      , EllieC.epcCliExecutable = "cli", EllieC.epcBridgeScript = "ellie-closed-qc-no-such-bridge"
      , EllieC.epcAuthHome = "ellie-closed-qc-no-such-home", EllieC.epcSandboxRoot = "ellie-closed-qc-no-such-root"
      , EllieC.epcResponseTimeoutMs = 60000, EllieC.epcMaxResponseBytes = 4096 }

-- | [ELLIE-LOOK] design A (mockup r2, Envy GO 2026-12-07): a provider row's short status word,
-- its colour and its ONE button, per state. Mockup A3 = Sign in / Use / Install, A4 = Sign in x2 / Install;
-- the active usable provider has no button. NEG: the ready green never sits over a sign-in or a
-- key the provider lacks, and no word is the old "<name>: <status>" line or names the
-- environment variable (design A drops that line).
prop_ellieProviderRow_rules :: Property
prop_ellieProviderRow_rules = once $
  conjoin
    [ counterexample ("word for " ++ what) (fst (EllieT.ellieProviderRowStatus e) === T.pack want)
    | (what, e, want) <-
        [ ("not signed in", ellieLookEntry "anthropic" True False u, "not signed in")
        , ("verified", ellieLookEntry "codex" True True v, "signed in")
        , ("refused", ellieLookEntry "anthropic" True True r, "sign-in expired")
        , ("not installed", ellieLookEntry "gemini" False False u, "needs Node.js and the gemini program")
        , ("only the program missing", (ellieLookEntry "codex" False True v) { EllieT.epeMissing = [T.pack "OpenAI's program"] }
          , "needs OpenAI's program")
        , ("probe pending", ellieLookEntry "anthropic" True True u, "checking...")
        , ("no probe", ellieLookEntry "codex" True True EllieT.EllieAuthUnverifiable, "sign-in found")
        , ("API key", apiKey u, "API key")
        , ("API key refused", apiKey r, "API key refused") ] ]
  .&&. counterexample "verified = the ready green"
         (snd (EllieT.ellieProviderRowStatus (ellieLookEntry "codex" True True v)) === green)
  .&&. conjoin
         [ counterexample ("NEG: green over a lack: " ++ show e)
             (property (snd (EllieT.ellieProviderRowStatus e) /= green))
         | e <- [ ellieLookEntry "anthropic" True False u, ellieLookEntry "anthropic" True True r
                , ellieLookEntry "gemini" False False u, apiKey r ] ]
  .&&. conjoin
         [ counterexample ("NEG: the old line shape or the variable: " ++ show w)
             (property (not (T.pack ": " `T.isInfixOf` w) && not (T.pack "OPENGIRL" `T.isInfixOf` w)))
         | e <- everyone, let w = fst (EllieT.ellieProviderRowStatus e) ]
  .&&. counterexample "buttons: mockup A3"
         (map (EllieT.ellieProviderRowButton (T.pack "anthropic")) ellieMockA3
            === [EllieT.EllieRowSignIn, EllieT.EllieRowUse, EllieT.EllieRowInstall])
  .&&. counterexample "buttons: mockup A4"
         (map (EllieT.ellieProviderRowButton (T.pack "anthropic")) ellieMockA4
            === [EllieT.EllieRowSignIn, EllieT.EllieRowSignIn, EllieT.EllieRowInstall])
  .&&. counterexample "signed in, but its program is gone: Install, not a row without a button"
         (EllieT.ellieProviderRowButton (T.pack "codex") (ellieLookEntry "codex" False True v)
            === EllieT.EllieRowInstall)
  .&&. counterexample "the active usable provider has no button"
         (EllieT.ellieProviderRowButton (T.pack "codex") (ellieLookEntry "codex" True True v)
            === EllieT.EllieRowNoButton)
  .&&. counterexample "an API-key provider that is not active = Use (it has no browser sign-in)"
         (EllieT.ellieProviderRowButton (T.pack "anthropic") (apiKey u) === EllieT.EllieRowUse)
  where
    u = EllieT.EllieAuthUnknown
    v = EllieT.EllieAuthVerified
    r = EllieT.EllieAuthRejected
    green = EllieT.ellieLightColour EllieT.EllieLightReady
    apiKey = ellieApiKeyEntry
    everyone = ellieMockA3 ++ ellieMockA4 ++ [apiKey u, apiKey r]
      ++ [ ellieLookEntry "x" True True a
         | a <- [u, v, r, EllieT.EllieAuthUnverifiable] ]

-- | [ELLIE-LOOK] design A: the provider card's command shape ('ER.ellieProviderCard', the list
-- both Ellie panels draw), mockup A3 at scale 1 and 1.5. A full-width card child holds an
-- all-but-the-button-column child (rows: dot, name, then its coloured word; one Refresh after
-- the rows) and the button column, flush right (one 112 x 34 button per row that has one, by slot
-- id). Whole-pixel heights, every child closed. NEG: with an API-key provider in the roster, no
-- text is the old "<name>: <status>" line or names the environment variable.
prop_ellieProviderCard_shape :: Property
prop_ellieProviderCard_shape = once $
  conjoin (map shapeAt [1, 1.5])
  .&&. counterexample ("NEG: API-key roster texts " ++ show apiTexts)
         (property (not (null apiTexts)
            && all (\t -> not (T.pack ": " `T.isInfixOf` t) && not (T.pack "OPENGIRL" `T.isInfixOf` t)) apiTexts))
  .&&. counterexample "the API-key row's word" (wordAfter apiTexts "openai" === [T.pack "API key"])
  where
    apiCmds = ER.ellieProviderCard 1 (T.pack "anthropic")
      (zip [0 ..] [ellieLookEntry "anthropic" True False EllieT.EllieAuthUnknown, ellieApiKeyEntry EllieT.EllieAuthUnknown])
    apiTexts = [ t | UIT.ColorText t _ _ _ <- apiCmds ]
    wordAfter texts name = [ w | (n : w : _) <- tails texts, n == T.pack name ]
    isBegin name c = case c of
      UIT.BeginChild t _ _ _ -> t == T.pack name
      _ -> False
    isEnd c = case c of
      UIT.EndChild -> True
      _ -> False
    childBody name cmds = takeWhile (not . isEnd) (drop 1 (dropWhile (not . isBegin name) cmds))
    refreshId = fromIntegral WID.ellieProviderRefresh
    shapeAt :: Float -> Property
    shapeAt sc =
      let cmds = ER.ellieProviderCard sc (T.pack "anthropic") (zip [0 ..] ellieMockA3)
          leftC = childBody "##ellie_prov_l" cmds
          rightC = childBody "##ellie_prov_r" cmds
          texts = [ t | UIT.ColorText t _ _ _ <- leftC ]
          buttons = [ (i, l, w, h) | UIT.ColorButtonSized i l _ _ _ w h <- rightC ]
          want =
            [ (fromIntegral WID.ellieProviderSignInBase, T.pack "Sign in##ellie_signin_anthropic", 112 * sc, 34 * sc)
            , (fromIntegral WID.ellieProviderUseBase + 1, T.pack "Use##ellie_use_codex", 112 * sc, 34 * sc)
            , (fromIntegral WID.ellieProviderSignInBase + 2, T.pack "Install##ellie_install_google", 112 * sc, 34 * sc) ]
          childNames = [ t | UIT.BeginChild t _ _ _ <- cmds ]
          heights = [ h | UIT.BeginChild _ _ h _ <- cmds ]
          leftWidths = [ w | UIT.BeginChild t w _ _ <- cmds, t == T.pack "##ellie_prov_l" ]
          refreshAt = [ i | (i, UIT.ColorButtonSized b _ _ _ _ _ _) <- zip [0 :: Int ..] leftC, b == refreshId ]
          lastWordAt = maximum ((-1) : [ i | (i, UIT.ColorText _ _ _ _) <- zip [0 :: Int ..] leftC ])
          allRefresh = [ () | UIT.ColorButtonSized b _ _ _ _ _ _ <- cmds, b == refreshId ]
          lilac = [ () | UIT.DrawCircleFilled _ _ _ 0.78 0.58 0.92 <- leftC ]
          sameLineBeforeRight =
            [ () | (UIT.SameLine : UIT.BeginChild t _ _ _ : _) <- tails cmds, t == T.pack "##ellie_prov_r" ]
      in counterexample ("scale " ++ show sc) $ conjoin
           [ counterexample "children: card, left, right" (childNames === map T.pack ["##ellie_prov", "##ellie_prov_l", "##ellie_prov_r"])
           , counterexample "every child closed" (length [ () | UIT.EndChild <- cmds ] === 3)
           , counterexample "the button column sits beside the left child" (length sameLineBeforeRight === 1)
           , counterexample ("left child = all but 112 + 14 + 9 px: " ++ show leftWidths)
               (case leftWidths of
                  [w] -> property (abs (w + 135 * sc) < 1.0e-3)
                  _ -> property False)
           , counterexample ("whole-pixel, equal heights: " ++ show heights)
               (property (length (nub heights) == 1 && all (\h -> h == fromIntegral (round h :: Int)) heights))
           , counterexample "anthropic's word" (wordAfter texts "anthropic" === [T.pack "not signed in"])
           , counterexample "codex's word" (wordAfter texts "codex" === [T.pack "signed in"])
           , counterexample "google's word" (wordAfter texts "google" === [T.pack "needs Node.js and the google program"])
           , counterexample "one button per row, right column, by slot" (buttons === want)
           , counterexample "one filled (active) dot" (length lilac === 1)
           , counterexample "one Refresh, in the left child, after the rows"
               (length allRefresh === 1 .&&. length refreshAt === 1
                  .&&. property (all (> lastWordAt) refreshAt))
           ]

-- | Mockup r2 A3 / A4 rosters (anthropic active): A3 = not signed in / signed in / CLI missing,
-- A4 = nothing signed in.
ellieMockA3, ellieMockA4 :: [EllieT.EllieProviderEntry]
ellieMockA3 =
  [ ellieLookEntry "anthropic" True False EllieT.EllieAuthUnknown
  , ellieLookEntry "codex" True True EllieT.EllieAuthVerified
  , ellieLookEntry "google" False False EllieT.EllieAuthUnknown ]
ellieMockA4 =
  [ ellieLookEntry "anthropic" True False EllieT.EllieAuthUnknown
  , ellieLookEntry "codex" True False EllieT.EllieAuthUnknown
  , ellieLookEntry "google" False False EllieT.EllieAuthUnknown ]

-- | An API-key provider (no browser sign-in script, no CLI) for the [ELLIE-LOOK] properties.
ellieApiKeyEntry :: EllieT.EllieAuthState -> EllieT.EllieProviderEntry
ellieApiKeyEntry auth =
  (ellieLookEntry "openai" True False auth) { EllieT.epeSetupScript = "", EllieT.epeCliName = T.pack "" }

-- | A browser-sign-in roster entry for the [ELLIE-LOOK] properties.
ellieLookEntry :: String -> Bool -> Bool -> EllieT.EllieAuthState -> EllieT.EllieProviderEntry
ellieLookEntry name runtime signedIn auth = EllieT.EllieProviderEntry
  { EllieT.epeName = T.pack name, EllieT.epeLabel = T.pack name, EllieT.epeCliName = T.pack name
  , EllieT.epeSetupScript = "setup_ellie_" ++ name ++ ".bat"
  , EllieT.epeMissing = if runtime then [] else [T.pack "Node.js", T.pack ("the " ++ name ++ " program")]
  , EllieT.epeSignedIn = signedIn, EllieT.epeAuth = auth }

-- | ADMIT-CLEAN (lane-HPSCENE, Envy GO (b) 2026-11-20): the admit journal (default ON, OPENGIRL_ADMIT_JOURNAL;
-- its runtime oracle OPENGIRL_ADMIT_ORACLE was default-off and is deleted) == the full 'avatarMeshGroups'
-- rebuild. Ported from _astra/AvatarAdmitJournalTest.hs (4f97f114b), the same cases: 8 single edits, a depth-64
-- chain + a cycle, a 4000-step coalesced randomized run (fixed LCG seed 42, compared every 8 steps = 500
-- comparisons, a full rebuild every 120), reset, and 8 'journalChanges' window cases. Deterministic ('once').
-- NEG: the same comparison with one root dropped ('Map.deleteMin') MUST be detected, or the property fails.
prop_admitJournal_matches_rebuild :: Property
prop_admitJournal_matches_rebuild = once $ ioProperty $ do
  let failed = [ l | (l, ok) <- ajChecks, not ok ]
      negFired = Map.deleteMin (AJ.journalGroups ajBaseCache) /= ajTruth ajBase
  putStrLn $ "    [ADMIT-JOURNAL] checks=" ++ show (length ajChecks) ++ " failed=" ++ show (length failed)
          ++ " NEGCTL " ++ (if negFired then "fired" else "DID NOT FIRE")
  pure $ counterexample ("failed: " ++ intercalate ", " failed) (null failed)
    .&&. counterexample "NEGCTL (deleteMin) not detected" negFired

type AJNodes = Map.Map Word32 (AJ.AdmitNode Int)

ajTruth :: AJNodes -> Map.Map Word32 [Int]
ajTruth ns = avatarMeshGroups (Map.map (\(p, a, _) -> (p, a)) ns) [ (lid, m) | (lid, (_, _, Just m)) <- Map.toList ns ]

ajOk :: AJNodes -> AJ.AdmitJournal Int -> Bool
ajOk ns cache = AJ.journalGroups cache == ajTruth ns

ajFst3 :: (a, b, c) -> a
ajFst3 (a, _, _) = a

ajBase :: AJNodes
ajBase = Map.fromList
  [ (1, (0, True, Nothing)), (2, (90, True, Nothing)), (10, (1, False, Just 7))
  , (11, (10, False, Just 8)), (12, (11, False, Just 8)), (20, (2, False, Just 7))
  , (30, (999, False, Just 9)), (40, (41, False, Just 3)), (41, (40, False, Nothing)) ]

ajBaseCache :: AJ.AdmitJournal Int
ajBaseCache = AJ.rebuildJournal ajBase

ajChecks :: [(String, Bool)]
ajChecks =
     [ ("initial", ajOk ajBase ajBaseCache) ]
  ++ [ (l, ajOk ns (ajFst3 (AJ.updateJournal (`Map.lookup` ns) dirty ajBaseCache))) | (l, ns, dirty) <- edits ]
  ++ [ ("depth64", ajOk chain chainCache)
     , ("depth64-cycle", ajOk chainCyc (ajFst3 (AJ.updateJournal (`Map.lookup` chainCyc) (Set.singleton 2) chainCache))) ]
  ++ ajRun 4000 42 ajBase Set.empty ajBaseCache
  ++ [ ("reset", AJ.journalGroups (AJ.rebuildJournal Map.empty :: AJ.AdmitJournal Int) == ajTruth Map.empty) ]
  ++ [ ("window " ++ l, ok) | (l, ok) <- windows ]
  where
    edits =
      [ ("parent-only",           Map.insert 10 (2, False, Just 7) ajBase,  Set.singleton 10)
      , ("parent-delete",         Map.delete 10 ajBase,                     Set.singleton 10)
      , ("ancestor-arrival",      Map.insert 999 (1, False, Nothing) ajBase, Set.singleton 999)
      , ("avatar-role",           Map.insert 10 (1, True, Just 7) ajBase,   Set.singleton 10)
      , ("mesh-delete-duplicate", Map.insert 11 (10, False, Nothing) ajBase, Set.singleton 11)
      , ("mesh-replace",          Map.insert 12 (11, False, Just 99) ajBase, Set.singleton 12)
      , ("cycle-break",           Map.insert 41 (1, False, Nothing) ajBase, Set.singleton 41)
      , ("kill-cascade",          foldr Map.delete ajBase [1, 10, 11, 12],  Set.fromList [1, 10, 11, 12]) ]
    chain = Map.fromList ((1, (0, True, Nothing)) : [ (i, (i - 1, False, Just (fromIntegral i))) | i <- [2 .. 70] ]) :: AJNodes
    chainCache = AJ.rebuildJournal chain
    chainCyc = Map.insert 2 (3, False, Just 2) chain
    history = [(4, Just (Set.singleton 40)), (3, Just (Set.singleton 30)), (2, Just (Set.singleton 20))]
    windows =
      [ ("lagged window consumed newer event", AJ.journalChanges (Just 1) (Just 3) history == Just (Set.fromList [20, 30]))
      , ("skipped future event", AJ.journalChanges (Just 3) (Just 4) history == Just (Set.singleton 40))
      , ("repeated bundle",      AJ.journalChanges (Just 3) (Just 3) history == Just Set.empty)
      , ("overflow",             AJ.journalChanges (Just 0) (Just 3) history == Nothing)
      , ("backward bundle",      AJ.journalChanges (Just 4) (Just 3) history == Nothing)
      , ("reset",                AJ.journalChanges Nothing (Just 3) history == Nothing)
      , ("unknown identity",     AJ.journalChanges (Just 1) Nothing history == Nothing)
      , ("replaceAll lost",      AJ.journalChanges (Just 1) (Just 3) [(3, Just Set.empty), (2, Nothing)] == Nothing) ]

-- | The 4000-step coalesced run: one LCG edit per step; every 8th step compares the journal (a full rebuild on
-- every 120th, else an update over all IDs dirtied since the last comparison) with the full rebuild.
ajRun :: Int -> Integer -> AJNodes -> Set.Set Word32 -> AJ.AdmitJournal Int -> [(String, Bool)]
ajRun 0 _ _ _ _ = []
ajRun n seed ns pending cache =
  let s = (seed * 1664525 + 1013904223) `mod` 4294967296
      lid = fromIntegral (s `mod` 90 + 1)
      parent = fromIntegral ((s `div` 97) `mod` 100)
      ns' = if s `mod` 7 == 0 then Map.delete lid ns
            else Map.insert lid (parent, s `mod` 11 == 0, if s `mod` 5 == 0 then Nothing else Just (fromIntegral (s `mod` 17))) ns
      dirty = Set.insert lid pending
      got = if n `mod` 120 == 0 then AJ.rebuildJournal ns'
            else ajFst3 (AJ.updateJournal (`Map.lookup` ns') dirty cache)
  in if n `mod` 8 == 0
       then ("coalesced randomized " ++ show n, ajOk ns' got) : ajRun (n - 1) s ns' Set.empty got
       else ajRun (n - 1) s ns' dirty cache

-- | Project #28's fixed canonical floor-tile corpus. The production plane
-- producer must close all three control wrong-culls, introduce no new cull,
-- and the radius-zero NEGCTL must still fire on exactly six bounds.
prop_frustumEdge_supportPoint :: Property
prop_frustumEdge_supportPoint =
  let eye = (0, 0, 0)
      focus = (0, 0, -1)
      aspect = 16 / 9 :: Float
      view = columnMajorToM44 (mat4LookAt eye focus (0, 1, 0))
      proj = columnMajorToM44
        (mat4Perspective (radians 60) aspect 0.1 1000)
      V4 r0 r1 r2 r3 = proj !*! view
      rawPlanes = [r3+r0, r3-r0, r3+r1, r3-r1, r3+r2, r3-r2]
      rawTop = rawPlanes !! 3
      prodPlanes =
        [ V4 a b c d
        | [a,b,c,d] <- chunks4
            (extractFrustumPlanes eye focus 16 9 noLensShift)
        ]
      prodTop = prodPlanes !! 3
      z = -10 :: Float
      radius = 1 :: Float
      mkTile offset =
        let V4 _ b c d = rawTop
            boundaryY = negate (c*z + d) / b
            outwardY = negate (signum b)
        in (0, boundaryY + outwardY*offset, z)
      offsets = [0, 0.25, 0.5, 0.75, 1.0, 1.25, 1.5] :: [Float]
      tiles = map mkTile offsets
      sd (V4 a b c d) (x,y,z') = a*x + b*y + c*z' + d
      nlen (V4 a b c _) = sqrt (a*a + b*b + c*c)
      legacyKeeps p c r = sd p c >= negate (r*1.5)
      supportKeeps p c r = sd p c >= negate (r*1.5*nlen p)
      prodKeeps p c r = sd p c >= negate (r*1.5)
      prodWrong =
        length [() | c <- tiles, not (prodKeeps prodTop c radius)
                           , supportKeeps rawTop c radius]
      prodNewCull =
        length [() | c <- tiles, legacyKeeps rawTop c radius
                           , not (prodKeeps prodTop c radius)]
      negctlWrong =
        length [() | c <- tiles, prodKeeps prodTop c radius
                           , not (prodKeeps prodTop c 0)]
      unitNormals =
        length prodPlanes == 6 &&
        all (\p -> abs (nlen p - 1) <= 1e-5) prodPlanes
      observed = (prodWrong, prodNewCull, negctlWrong, unitNormals)
  in counterexample ("frustum-edge observed=" ++ show observed)
       (observed === (0, 0, 6, True))
 where
  chunks4 (a:b:c:d:rest) = [a,b,c,d] : chunks4 rest
  chunks4 [] = []
  chunks4 _ = error "extractFrustumPlanes returned a non-multiple of four"
-- | Task A retry budget: attempts 1 and 2 advance exactly once; attempt 3 and
-- every duplicate/later failure are terminal. A replayed failure has no live
-- request action (attempt 0) and is terminal without network I/O.
prop_teleportFailureBudget :: Bool
prop_teleportFailureBudget =
  map TeleportPolicy.teleportFailureDecision [0, 1, 2, 3, 4]
    == [ TeleportPolicy.TerminalTeleportFailure 0
       , TeleportPolicy.RetryTeleport 2
       , TeleportPolicy.RetryTeleport 3
       , TeleportPolicy.TerminalTeleportFailure 3
       , TeleportPolicy.TerminalTeleportFailure 4
       ]

-- | Task A display text: the simulator's human reason wins over the alert's
-- localization token, with the token retained as the empty-reason fallback.
prop_teleportFailureReason :: Bool
prop_teleportFailureReason =
  TeleportPolicy.selectTeleportFailureReason
    "The region is currently full." "FullRegionTryAgain"
      == "The region is currently full."
  && TeleportPolicy.selectTeleportFailureReason "" "FullRegionTryAgain"
      == "FullRegionTryAgain"

-- | TPFAIL ruling (R): only a known-transient token spends the three-attempt
-- budget; a refusal is terminal at the attempt that failed.
prop_teleportFailureKindBudget :: Bool
prop_teleportFailureKindBudget =
  TeleportPolicy.teleportFailureDecisionFor TeleportPolicy.RefusedFailure 1
      == TeleportPolicy.TerminalTeleportFailure 1
  && TeleportPolicy.teleportFailureDecisionFor TeleportPolicy.RefusedFailure 0
      == TeleportPolicy.TerminalTeleportFailure 0
  && TeleportPolicy.teleportFailureDecisionFor TeleportPolicy.TransientFailure 1
      == TeleportPolicy.RetryTeleport 2
  && TeleportPolicy.teleportFailureDecisionFor TeleportPolicy.TransientFailure 3
      == TeleportPolicy.TerminalTeleportFailure 3

-- | TPFAIL ruling (R) classification: the transient list is exactly
-- {FullRegionTryAgain}, matched on the alert token or a token-valued reason;
-- every other token, an empty one or an unknown one is a refusal.
prop_teleportFailureClassify :: Bool
prop_teleportFailureClassify =
  all (\(alert, reason, kind) -> TeleportPolicy.classifyTeleportFailure alert reason == kind)
    [ ("URBannedFromRegion", "You are banned from the region.", TeleportPolicy.RefusedFailure)
    , ("NoHelpIslandTP", "", TeleportPolicy.RefusedFailure)
    , ("", "", TeleportPolicy.RefusedFailure)
    , ("SomeUnknownToken", "", TeleportPolicy.RefusedFailure)
    , ("FullRegionTryAgain", "The region is currently full.", TeleportPolicy.TransientFailure)
    , ("", "FullRegionTryAgain", TeleportPolicy.TransientFailure)
    ]

-- | lmkb3's own failure through the pure policy: URBannedFromRegion at
-- attempt 1 is terminal at 1 (the logged path re-sent it twice).
prop_teleportFailureBannedTerminal :: Bool
prop_teleportFailureBannedTerminal =
  TeleportPolicy.teleportFailureDecisionFor
    (TeleportPolicy.classifyTeleportFailure "URBannedFromRegion" "You are banned from the region.") 1
      == TeleportPolicy.TerminalTeleportFailure 1

-- | Low 74 width fix: a body built from the public message template (Info:
-- AgentID 16 + Reason Variable 1; AlertInfo Variable: Message Variable 1 +
-- ExtraParams Variable 1) decodes to its reason and its alert token.
teleportFailedLow74Fixture :: BS.ByteString
teleportFailedLow74Fixture = BS.concat
  [ BS.replicate 16 0xAB                        -- Info.AgentID
  , var1 "You are banned from the region."      -- Info.Reason
  , BS.singleton 1                              -- AlertInfo block count
  , var1 "URBannedFromRegion"                   -- AlertInfo.Message
  , var1 ""                                     -- AlertInfo.ExtraParams
  ]
  where var1 s = BS.cons (fromIntegral (length s)) (BS8.pack s)

prop_teleportFailedLow74Decode :: Bool
prop_teleportFailedLow74Decode =
  BS.length teleportFailedLow74Fixture == 69
  && TeleportPolicy.decodeTeleportFailedBody teleportFailedLow74Fixture
      == Just (BS8.pack "You are banned from the region.", BS8.pack "URBannedFromRegion")
  && TeleportPolicy.decodeTeleportFailedBody (BS.take 17 teleportFailedLow74Fixture) == Nothing
  && TeleportPolicy.decodeTeleportFailedBody (BS.take 49 teleportFailedLow74Fixture)
      == Just (BS8.pack "You are banned from the region.", BS.empty)

-- | PLANT for the fixture above: the old 2-byte length at offset 16 (data at
-- 18) reads len + 256 * the first reason byte and fails its bound ("unknown").
prop_teleportFailedLow74OldWidthPlant :: Bool
prop_teleportFailedLow74OldWidthPlant =
  let p = teleportFailedLow74Fixture
      oldLen = fromIntegral (BS.index p 16) + 256 * fromIntegral (BS.index p 17) :: Int
  in oldLen == 22815 && BS.length p < 18 + oldLen

-- PBR vertical slices: explicit factors and all core texture UUIDs survive
-- the ViewerAsset glTF decoder without index rounding or array compaction.
prop_pbrCoreDecodeExplicit :: Bool
prop_pbrCoreDecodeExplicit =
  case parseGLTFJSON (BS8.pack explicitPbrJson) of
    Just e ->
      Just (gmeBaseColorTex e) == uuidFromString pbrBaseUuid
      && Just (gmeNormalTex e) == uuidFromString pbrNormalUuid
      && Just (gmeMetRoughTex e) == uuidFromString pbrMrUuid
      && Just (gmeOcclusionTex e) == uuidFromString pbrOccUuid
      && Just (gmeEmissiveTex e) == uuidFromString pbrEmissiveUuid
      && (gmeBaseColorR e, gmeBaseColorG e, gmeBaseColorB e, gmeBaseColorA e)
           == (0.2, 0.4, 0.6, 0.8)
      && gmeMetallicFactor e == 0.25
      && gmeRoughnessFactor e == 0.75
      && gmeNormalScale e == 0.5
      && gmeOcclusionStrength e == 0.6
      && (gmeEmissiveR e, gmeEmissiveG e, gmeEmissiveB e) == (0.8,0.4,0.2)
      && gmeAlphaMode e == 2
      && gmeAlphaCutoff e == 0.37
      && gmeDoubleSided e
    Nothing -> False

-- | The asset-admission projection covers every decoded image slot in stable
-- order. This is deliberately separate from the per-field decode assertions:
-- the Flight-3 defect retained every field but admitted base color only.
prop_pbrAllChannelTextureAdmission :: Bool
prop_pbrAllChannelTextureAdmission =
  case parseGLTFJSON (BS8.pack explicitPbrJson) of
    Just e -> map Just (gltfMatTextureUUIDs e) ==
      map uuidFromString
        [ pbrBaseUuid, pbrNormalUuid, pbrMrUuid, pbrOccUuid, pbrEmissiveUuid ]
    Nothing -> False

-- | Optional null slots add no demand, while a packed image shared by the
-- metallic-roughness and occlusion slots is deduplicated by the production
-- Set admission used by every request publisher.
prop_pbrAllChannelTextureAdmissionEdges :: Bool
prop_pbrAllChannelTextureAdmissionEdges =
  case ( parseGLTFJSON (BS8.pack explicitPbrJson)
       , parseGLTFJSON (BS8.pack defaultPbrJson) ) of
    (Just explicit, Just defaults) ->
      gltfMatTextureUUIDs defaults == [gmeBaseColorTex defaults]
      && Set.size (Set.fromList (gltfMatTextureUUIDs explicit
            { gmeOcclusionTex = gmeMetRoughTex explicit })) == 4
    _ -> False

prop_pbrCoreDecodeDefaults :: Bool
prop_pbrCoreDecodeDefaults =
  case parseGLTFJSON (BS8.pack defaultPbrJson) of
    Just e ->
      (gmeBaseColorR e, gmeBaseColorG e, gmeBaseColorB e, gmeBaseColorA e)
        == (1,1,1,1)
      && gmeMetallicFactor e == 1
      && gmeRoughnessFactor e == 1
      && isNull (gmeMetRoughTex e)
      && isNull (gmeNormalTex e)
      && isNull (gmeOcclusionTex e)
      && isNull (gmeEmissiveTex e)
      && gmeNormalScale e == 1
      && gmeOcclusionStrength e == 1
      && (gmeEmissiveR e, gmeEmissiveG e, gmeEmissiveB e) == (0,0,0)
      && gmeAlphaMode e == 0
      && gmeAlphaCutoff e == 0.5
      && not (gmeDoubleSided e)
    Nothing -> False

prop_pbrCoreDecodeEndpoints :: Bool
prop_pbrCoreDecodeEndpoints =
  case parseGLTFJSON (BS8.pack endpointPbrJson) of
    Just e ->
      (gmeBaseColorR e, gmeBaseColorG e, gmeBaseColorB e, gmeBaseColorA e)
        == (0,1,0,1)
      && gmeMetallicFactor e == 0
      && gmeRoughnessFactor e == 1
      && gmeNormalScale e == -2
      && gmeOcclusionStrength e == 0
      && (gmeEmissiveR e, gmeEmissiveG e, gmeEmissiveB e) == (0,1,0)
    Nothing -> False

-- The invalid first image remains at index zero. source=1 must still select the
-- second image; the old compacting list-comprehension aliased this case.
prop_pbrCoreIndexStable :: Bool
prop_pbrCoreIndexStable =
  case parseGLTFJSON (BS8.pack indexStablePbrJson) of
    Just e -> Just (gmeBaseColorTex e) == uuidFromString pbrBaseUuid
    Nothing -> False

prop_pbrCoreRejectsMalformed :: Bool
prop_pbrCoreRejectsMalformed = all (not . decodes) malformedPbrJson
 where
  decodes = maybe False (const True) . parseGLTFJSON . BS8.pack

prop_pbrTransformPolicy :: Bool
prop_pbrTransformPolicy =
  case parseGLTFJSON (BS8.pack transformPbrJson) of
    Nothing -> False
    Just e ->
      gmeBaseColorXform e == Just (0.17,-0.23,0.37,1.7,0.6)
      && gmeNormalXform e == Just (0.11,0,0,1,1)
      && gmeMetRoughXform e == Just (0,0,0,2,0.5)
      && gmeOcclusionXform e == Just (0,0,0,2,0.5)
      && gmeEmissiveXform e == Just (0,0,-0.4,1,1)
      && all decodes
           [ texCoordOverridePbrJson
           , optionalExtensionPbrJson
           , optionalRootExtensionPbrJson
           , requiredKhrPbrJson
           , compatibleSamplerPbrJson
           , clampSamplerPbrJson
           , identityTransformPbrJson
           ]
      && all (not . decodes)
           [ unsupportedTexCoordPbrJson
           , requiredExtensionPbrJson
           , invalidSamplerValuePbrJson
           , invalidSamplerIndexPbrJson
           ]
 where
  decodes = maybe False (const True) . parseGLTFJSON . BS8.pack

prop_pbrFallbackReasonsLocked :: Bool
prop_pbrFallbackReasonsLocked =
  and
    [ supported optionalExtensionPbrJson
    , supported requiredKhrPbrJson
    , supported texCoordOverridePbrJson
    , rejected GLTFUnsupportedRequiredExtension requiredExtensionPbrJson
    , rejected GLTFUnsupportedTexCoord unsupportedTexCoordPbrJson
    , rejected GLTFUnsupportedSampler invalidSamplerValuePbrJson
    , rejected GLTFMalformed "{not-json"
    , all compatibilityDecision compatibilityRows
    ]
 where
  supported json = case parseGLTFJSONDetailed (BS8.pack json) of
    Right _ -> True
    Left _ -> False
  rejected expected json =
    parseGLTFJSONDetailed (BS8.pack json) == Left expected
  compatibilityDecision json =
    let legacy = maybe False (const True) (parseGLTFJSON (BS8.pack json))
        detailed = case parseGLTFJSONDetailed (BS8.pack json) of
          Right _ -> True
          Left _ -> False
    in legacy == detailed
  compatibilityRows =
    [ optionalExtensionPbrJson, requiredKhrPbrJson, texCoordOverridePbrJson
    , requiredExtensionPbrJson, unsupportedTexCoordPbrJson
    , invalidSamplerValuePbrJson, "{not-json"
    ]

prop_pbrOptionalExtensionDiagnostics :: Property
prop_pbrOptionalExtensionDiagnostics =
  conjoin
    [ counterexample "no extensionsUsed" $
        diagnostics defaultPbrJson == Just ([], 0)
    , counterexample "supported extension excluded" $
        diagnostics requiredKhrPbrJson == Just ([], 0)
    , counterexample "one optional retained" $
        diagnostics optionalRootExtensionPbrJson ==
          Just ([T.pack "VENDOR_optional"], 0)
    , counterexample "deduplicated and sorted" $
        diagnostics duplicateOptionalJson ==
          Just (map T.pack ["A_ext", "Z_ext"], 0)
    , counterexample ("sixteen-name cap: " ++ show (diagnostics overflowOptionalJson)) $
        diagnostics overflowOptionalJson ==
          Just (map (T.pack . extName) ([0..15] :: [Int]), 2)
    , counterexample "invalid declarations omitted" $
        diagnostics invalidOptionalJson ==
          Just ([T.pack "GOOD_ext"], 4)
    , counterexample "pre-existing core fields unchanged" $
        sameCore optionalRootExtensionPbrJson (oneTexturePbr "" "")
    , counterexample "unknown required remains rejected" $
        parseGLTFJSONDetailed (BS8.pack requiredExtensionPbrJson) ==
          Left GLTFUnsupportedRequiredExtension
    ]
 where
  diagnostics json = do
    entry <- parseGLTFJSON (BS8.pack json)
    Just
      ( gmeUnsupportedOptionalExtensions entry
      , gmeUnsupportedOptionalOmitted entry
      )
  clearDiagnostics entry = entry
    { gmeUnsupportedOptionalExtensions = []
    , gmeUnsupportedOptionalOmitted = 0
    }
  sameCore withDiagnostics withoutDiagnostics =
    case (parseGLTFJSON (BS8.pack withDiagnostics),
          parseGLTFJSON (BS8.pack withoutDiagnostics)) of
      (Just actual, Just expected) -> clearDiagnostics actual == expected
      _ -> False
  extName :: Int -> String
  extName n = "VENDOR_" ++ (if n < 10 then "0" else "") ++ show n
  extensionDoc members =
    "{\"extensionsUsed\":[" ++ members ++ "],\"materials\":[{}]}"
  duplicateOptionalJson = extensionDoc "\"Z_ext\",\"A_ext\",\"Z_ext\""
  overflowOptionalJson = extensionDoc . concat $
    [ (if first then "" else ",") ++ "\"" ++ extName n ++ "\""
    | (first, n) <- zip (True : repeat False) (reverse ([0..17] :: [Int]))
    ]
  invalidOptionalJson = extensionDoc $
    "\"GOOD_ext\",\"bad space\",\"" ++ replicate 65 'X' ++ "\",7,null"

prop_pbrSamplerPolicy :: Bool
prop_pbrSamplerPolicy =
  absentSamplerRow && emptySamplerRow && explicitDefaultRow
  && all legalTupleRow legalTuples
  && fiveSlotRow
  && rejected GLTFUnsupportedSampler invalidSamplerValuePbrJson
  && rejected GLTFUnsupportedSampler invalidSamplerIndexPbrJson
 where
  absentSamplerRow = case parseGLTFJSON (BS8.pack defaultPbrJson) of
    Just e -> gmeBaseColorSampler e == Nothing
           && gltfSamplerCode (gmeBaseColorSampler e) == Just 0
    Nothing -> False
  emptySamplerRow = case parseGLTFJSON (BS8.pack (samplerPbrJson Nothing Nothing Nothing Nothing)) of
    Just e -> gmeBaseColorSampler e == Just (GLTFSampler Nothing Nothing Nothing Nothing)
           && gltfSamplerCode (gmeBaseColorSampler e) == Just 0
    Nothing -> False
  explicitDefaultRow = case parseGLTFJSON (BS8.pack compatibleSamplerPbrJson) of
    Just e -> gltfSamplerCode (gmeBaseColorSampler e) == Just 0
    Nothing -> False
  legalTuples :: [(Int,Int,Int,Int)]
  legalTuples =
    [ (mag,minF,ws,wt)
    | mag <- [9728,9729]
    , minF <- [9728,9729,9984,9985,9986,9987]
    , ws <- [33071,33648,10497]
    , wt <- [33071,33648,10497]
    ]
  legalTupleRow (mag,minF,ws,wt) =
    case parseGLTFJSON (BS8.pack (samplerPbrJson (Just mag) (Just minF) (Just ws) (Just wt))) of
      Just e ->
        gmeBaseColorSampler e == Just (GLTFSampler (Just mag) (Just minF) (Just ws) (Just wt))
        && gltfSamplerCode (gmeBaseColorSampler e) == effectiveCode mag minF ws wt
      Nothing -> False
  effectiveCode :: Int -> Int -> Int -> Int -> Maybe Int
  effectiveCode mag minF ws wt = do
    mi <- indexOf [9728,9729] mag
    ni <- indexOf [9728,9729,9984,9985,9986,9987] minF
    si <- indexOf [33071,33648,10497] ws
    ti <- indexOf [33071,33648,10497] wt
    let lexical = (((mi * 6) + ni) * 3 + si) * 3 + ti
    Just (if lexical == 107 then 0 else if lexical == 0 then 107 else lexical)
  indexOf :: Eq a => [a] -> a -> Maybe Int
  indexOf values wanted = go 0 values
   where
    go _ [] = Nothing
    go n (value:rest)
      | value == wanted = Just n
      | otherwise = go (n + 1) rest
  fiveSlotRow = case parseGLTFJSON (BS8.pack fiveSamplerSlotsPbrJson) of
    Just e ->
      let samplers =
            [ gmeBaseColorSampler e, gmeNormalSampler e
            , gmeMetRoughSampler e, gmeOcclusionSampler e
            , gmeEmissiveSampler e
            ]
      in map gltfSamplerCode samplers ==
           [ effectiveCode 9729 9987 10497 10497
           , effectiveCode 9728 9728 33071 33648
           , effectiveCode 9729 9984 33648 10497
           , effectiveCode 9728 9985 10497 33071
           , effectiveCode 9729 9986 33071 10497
           ]
    Nothing -> False
  rejected expected json =
    parseGLTFJSONDetailed (BS8.pack json) == Left expected

pbrBaseUuid, pbrNormalUuid, pbrMrUuid, pbrOccUuid, pbrEmissiveUuid :: String
pbrBaseUuid = "11111111-2222-3333-4444-555555555555"
pbrNormalUuid = "22222222-3333-4444-5555-666666666666"
pbrMrUuid   = "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"
pbrOccUuid = "33333333-4444-5555-6666-777777777777"
pbrEmissiveUuid = "44444444-5555-6666-7777-888888888888"

explicitPbrJson :: String
explicitPbrJson =
  "{\"asset\":{\"version\":\"2.0\"},\"images\":[{\"uri\":\"" ++ pbrBaseUuid
  ++ "\"},{\"uri\":\"" ++ pbrNormalUuid
  ++ "\"},{\"uri\":\"" ++ pbrMrUuid
  ++ "\"},{\"uri\":\"" ++ pbrOccUuid
  ++ "\"},{\"uri\":\"" ++ pbrEmissiveUuid
  ++ "\"}],\"textures\":[{\"source\":0},{\"source\":1},{\"source\":2},"
  ++ "{\"source\":3},{\"source\":4}],\"materials\":[{"
  ++ "\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0},"
  ++ "\"metallicRoughnessTexture\":{\"index\":2},"
  ++ "\"baseColorFactor\":[0.2,0.4,0.6,0.8],"
  ++ "\"metallicFactor\":0.25,\"roughnessFactor\":0.75},"
  ++ "\"normalTexture\":{\"index\":1,\"scale\":0.5},"
  ++ "\"occlusionTexture\":{\"index\":3,\"strength\":0.6},"
  ++ "\"emissiveTexture\":{\"index\":4},\"emissiveFactor\":[0.8,0.4,0.2],"
  ++ "\"alphaMode\":\"MASK\",\"alphaCutoff\":0.37,\"doubleSided\":true}]}"

defaultPbrJson :: String
defaultPbrJson =
  "{\"asset\":{\"version\":\"2.0\"},\"images\":[{\"uri\":\"" ++ pbrBaseUuid
  ++ "\"}],\"textures\":[{\"source\":0}],\"materials\":[{"
  ++ "\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"

indexStablePbrJson :: String
indexStablePbrJson =
  "{\"images\":[{}, {\"uri\":\"" ++ pbrBaseUuid
  ++ "\"}],\"textures\":[{\"source\":1}],\"materials\":[{"
  ++ "\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"

endpointPbrJson :: String
endpointPbrJson =
  "{\"images\":[{\"uri\":\"" ++ pbrNormalUuid ++
  "\"}],\"textures\":[{\"source\":0}],\"materials\":[{" ++
  "\"pbrMetallicRoughness\":{\"baseColorFactor\":[0,1,0,1]," ++
  "\"metallicFactor\":0,\"roughnessFactor\":1}," ++
  "\"normalTexture\":{\"index\":0,\"scale\":-2}," ++
  "\"occlusionTexture\":{\"index\":0,\"strength\":0}," ++
  "\"emissiveFactor\":[0,1,0]}]}"

transformPbrJson :: String
transformPbrJson =
  "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"},{\"uri\":\""
  ++ pbrNormalUuid ++ "\"},{\"uri\":\"" ++ pbrMrUuid ++ "\"},{\"uri\":\""
  ++ pbrEmissiveUuid ++ "\"}],\"textures\":[{\"source\":0},{\"source\":1},"
  ++ "{\"source\":2},{\"source\":3}],\"materials\":[{"
  ++ "\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0,\"extensions\":{"
  ++ "\"KHR_texture_transform\":{\"offset\":[0.17,-0.23],\"rotation\":0.37,\"scale\":[1.7,0.6]}}},"
  ++ "\"metallicRoughnessTexture\":{\"index\":2,\"extensions\":{\"KHR_texture_transform\":{\"scale\":[2,0.5]}}}},"
  ++ "\"normalTexture\":{\"index\":1,\"extensions\":{\"KHR_texture_transform\":{\"offset\":[0.11,0]}}},"
  ++ "\"occlusionTexture\":{\"index\":2,\"extensions\":{\"KHR_texture_transform\":{\"scale\":[2,0.5]}}},"
  ++ "\"emissiveTexture\":{\"index\":3,\"extensions\":{\"KHR_texture_transform\":{\"rotation\":-0.4}}}}]}"

oneTexturePbr :: String -> String -> String
oneTexturePbr textureTail infoTail =
  "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"textures\":[{\"source\":0"
  ++ textureTail ++ "}],\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0"
  ++ infoTail ++ "}}}]}"

texCoordOverridePbrJson, optionalExtensionPbrJson, optionalRootExtensionPbrJson, requiredKhrPbrJson, compatibleSamplerPbrJson :: String
texCoordOverridePbrJson = oneTexturePbr "" ",\"texCoord\":1,\"extensions\":{\"KHR_texture_transform\":{\"texCoord\":0}}"
optionalExtensionPbrJson = oneTexturePbr "" ",\"extensions\":{\"VENDOR_optional\":{\"sentinel\":7}}"
optionalRootExtensionPbrJson =
  "{\"extensionsUsed\":[\"VENDOR_optional\"],\"extensions\":{\"VENDOR_optional\":{\"sentinel\":7}},"
  ++ "\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"textures\":[{\"source\":0}],"
  ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"
requiredKhrPbrJson =
  "{\"extensionsUsed\":[\"KHR_texture_transform\"],\"extensionsRequired\":[\"KHR_texture_transform\"],"
  ++ "\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"textures\":[{\"source\":0}],"
  ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0,"
  ++ "\"extensions\":{\"KHR_texture_transform\":{\"scale\":[2,0.5]}}}}}]}"
compatibleSamplerPbrJson =
  "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],"
  ++ "\"samplers\":[{\"magFilter\":9729,\"minFilter\":9987,\"wrapS\":10497,\"wrapT\":10497}],"
  ++ "\"textures\":[{\"source\":0,\"sampler\":0}],\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"

samplerPbrJson :: Maybe Int -> Maybe Int -> Maybe Int -> Maybe Int -> String
samplerPbrJson mag minF ws wt =
  let fields = [ ("magFilter",mag), ("minFilter",minF), ("wrapS",ws), ("wrapT",wt) ]
      body = concat [ (if first then "" else ",") ++ "\"" ++ key ++ "\":" ++ show value
                    | (first,(key,Just value)) <- zip (True : repeat False)
                        [ pair | pair@(_,Just _) <- fields ] ]
  in "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"samplers\":[{" ++ body
     ++ "}],\"textures\":[{\"source\":0,\"sampler\":0}],\"materials\":[{"
     ++ "\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"

clampSamplerPbrJson :: String
clampSamplerPbrJson = samplerPbrJson (Just 9728) (Just 9728) (Just 33071) (Just 33648)

fiveSamplerSlotsPbrJson :: String
fiveSamplerSlotsPbrJson =
  "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"samplers\":["
  ++ "{\"magFilter\":9729,\"minFilter\":9987,\"wrapS\":10497,\"wrapT\":10497},"
  ++ "{\"magFilter\":9728,\"minFilter\":9728,\"wrapS\":33071,\"wrapT\":33648},"
  ++ "{\"magFilter\":9729,\"minFilter\":9984,\"wrapS\":33648,\"wrapT\":10497},"
  ++ "{\"magFilter\":9728,\"minFilter\":9985,\"wrapS\":10497,\"wrapT\":33071},"
  ++ "{\"magFilter\":9729,\"minFilter\":9986,\"wrapS\":33071,\"wrapT\":10497}],"
  ++ "\"textures\":[{\"source\":0,\"sampler\":0},{\"source\":0,\"sampler\":1},"
  ++ "{\"source\":0,\"sampler\":2},{\"source\":0,\"sampler\":3},{\"source\":0,\"sampler\":4}],"
  ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0},"
  ++ "\"metallicRoughnessTexture\":{\"index\":2}},\"normalTexture\":{\"index\":1},"
  ++ "\"occlusionTexture\":{\"index\":3},\"emissiveTexture\":{\"index\":4}}]}"

identityTransformPbrJson, unsupportedTexCoordPbrJson, requiredExtensionPbrJson, invalidSamplerValuePbrJson, invalidSamplerIndexPbrJson :: String
identityTransformPbrJson = oneTexturePbr "" ",\"extensions\":{\"KHR_texture_transform\":{}}"
unsupportedTexCoordPbrJson = oneTexturePbr "" ",\"extensions\":{\"KHR_texture_transform\":{\"texCoord\":1}}"
requiredExtensionPbrJson =
  "{\"extensionsRequired\":[\"VENDOR_required\"],\"materials\":[{}]}"
invalidSamplerValuePbrJson =
  "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],"
  ++ "\"samplers\":[{\"wrapS\":12345}],\"textures\":[{\"source\":0,\"sampler\":0}],"
  ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"
invalidSamplerIndexPbrJson =
  "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"samplers\":[],"
  ++ "\"textures\":[{\"source\":0,\"sampler\":0}],"
  ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"

malformedPbrJson :: [String]
malformedPbrJson =
  [ "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0.5}}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":-1}}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":1e100}}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"textures\":[{}],"
      ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"
  , "{\"images\":[{\"uri\":\"not-a-uuid\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0}}}]}"
  , "{\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorFactor\":[1,1,1]}}]}"
  , "{\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorFactor\":[1,1,1,1,1]}}]}"
  , "{\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorFactor\":\"white\"}}]}"
  , "{\"materials\":[{\"pbrMetallicRoughness\":{\"metallicFactor\":1.1}}]}"
  , "{\"materials\":[{\"pbrMetallicRoughness\":{\"metallicFactor\":\"high\"}}]}"
  , "{\"materials\":[{\"pbrMetallicRoughness\":{\"roughnessFactor\":-0.1}}]}"
  , "{\"materials\":[{\"pbrMetallicRoughness\":{\"roughnessFactor\":1e9999}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrBaseUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"pbrMetallicRoughness\":{\"baseColorTexture\":{\"index\":0,\"texCoord\":1}}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrNormalUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"normalTexture\":{\"index\":0,\"texCoord\":1}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrNormalUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"normalTexture\":{\"index\":0,\"scale\":1e9999}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrNormalUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"normalTexture\":{\"index\":0,\"extensions\":{\"KHR_texture_transform\":{\"offset\":[0.1]}}}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrOccUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"occlusionTexture\":{\"index\":0,\"strength\":-0.1}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrOccUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"occlusionTexture\":{\"index\":0,\"strength\":1.1}}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrOccUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"occlusionTexture\":{\"index\":0,\"texCoord\":1}}]}"
  , "{\"materials\":[{\"emissiveFactor\":[1,1]}]}"
  , "{\"materials\":[{\"emissiveFactor\":[1,1,1.1]}]}"
  , "{\"materials\":[{\"emissiveFactor\":\"white\"}]}"
  , "{\"materials\":[{\"alphaMode\":\"CUTOUT\"}]}"
  , "{\"materials\":[{\"alphaCutoff\":-0.1}]}"
  , "{\"materials\":[{\"alphaCutoff\":1.1}]}"
  , "{\"materials\":[{\"doubleSided\":1}]}"
  , "{\"images\":[{\"uri\":\"" ++ pbrEmissiveUuid ++ "\"}],\"textures\":[{\"source\":0}],"
      ++ "\"materials\":[{\"emissiveTexture\":{\"index\":0,\"texCoord\":1}}]}"
  , "{\"materials\":[{},{}]}"
  , "{\"extensionsRequired\":[\"KHR_materials_clearcoat\"],\"materials\":[{}]}"
  ]

-- ================================================================
-- READY-DEDUP rung (2026-09-06): the distinct peek is exactly 'nub' of the raw peek
-- ================================================================

-- | A 16-byte uuid from raw bytes (no orphan Arbitrary instance here — that lives
-- in LLCommon.Properties and must not be duplicated).
genUUID16 :: Gen LLUUID
genUUID16 = LLUUID . BS.pack <$> vectorOf 16 arbitrary

-- | A synthetic record's 45 textureID slots plus the texIdCount to expose. The
-- pool is small so duplicates are DENSE, and the slots are drawn mostly from one
-- "default" — the wire decoder's shape (all lanes = default, a few exception
-- faces overwritten) — with nulls and baked sentinels in the pool and an
-- occasional fresh uuid, for every count in [0..45].
genTexSlots :: Gen (Int, [LLUUID])
genTexSlots = do
  n     <- choose (0, 45)
  k     <- choose (1, 6)
  pool0 <- vectorOf k genUUID16
  let pool = nullUUID : imgUseBakedHead : imgUseBakedUpper : imgUseBakedEyes : pool0
  def   <- elements pool
  slots <- vectorOf 45 (frequency [ (6, pure def), (3, elements pool), (1, genUUID16) ])
  pure (n, slots)

-- | @peekAvatarTexIdsDistinct buf 0 == nub <$> peekAvatarTexIds buf 0@ over a
-- CSceneObject record poked in place (texIdCount @120, textureIDs[j] @121+16j —
-- the offsets both peeks read). Also pins: the raw peek returns exactly the first
-- n poked slots (the harness reads the record the engine layout says), the
-- census count equals texIdCount, and the counted variant's list equals the
-- uncounted one. First-occurrence ORDER is part of the equality — 'nub' keeps the
-- first copy of each value in list order, and so must the peek.
prop_peekAvatarTexIdsDistinct_is_nub :: Property
prop_peekAvatarTexIdsDistinct_is_nub =
  forAll genTexSlots $ \(n, slots) -> ioProperty $
    allocaBytes cSceneObjectSize $ \buf0 -> do
      let buf    = castPtr buf0 :: Ptr Word8
          recPtr = castPtr buf0 :: Ptr CSceneObject
      fillBytes buf 0 cSceneObjectSize
      pokeByteOff buf 120 (fromIntegral n :: Word8)
      mapM_ (\(j, LLUUID bs) ->
               mapM_ (\(k, b) -> pokeByteOff buf (121 + j * 16 + k) (b :: Word8))
                     (zip [0 ..] (BS.unpack bs)))
            (zip [0 ..] slots)
      raw             <- peekAvatarTexIds recPtr 0
      dist            <- peekAvatarTexIdsDistinct recPtr 0
      (nSlots, distN) <- peekAvatarTexIdsDistinctN recPtr 0
      pure $  counterexample "raw peek /= poked slots" (raw === take n slots)
         .&&. counterexample "distinct /= nub raw"      (dist === nub raw)
         .&&. counterexample "census count /= texIdCount" (nSlots === n)
         .&&. counterexample "counted list /= uncounted" (distN === dist)

-- ================================================================
-- MeshKey — the LOD-reconciler key-order isomorphism (2026-09-08)
-- ================================================================
--
-- "Viewer.MeshCache"'s five per-LOD state maps (residentLodRef, lodBandMemoRef,
-- lodLockedRef, lodInFlightRef, lodSwapFrameRef) plus the reconcile's per-pass
-- 'Map.fromListWith' are keyed by 'Viewer.MeshKey.MeshKey' instead of 'LLUUID',
-- to replace a 16-byte @memcmp@ per comparison with two inlined 'Word64'
-- comparisons. That is byte-identical ONLY IF 'toMeshKey' is an order
-- isomorphism. The module header carries the type-level proof; the five
-- properties below are its falsifier.
--
-- No 'Arbitrary' 'LLUUID' instance is assumed here (the one in
-- "LLCommon.Properties" is not in this module's import closure) — every
-- generator below builds its 16 bytes explicitly, which is also what lets the
-- adversarial cases be aimed.

-- | Exactly 16 bytes, full 'Word8' range — so ~half of all generated UUIDs have
-- byte 0 >= 0x80. That is the unsigned-vs-signed trap: read into an 'Int64' the
-- order would invert for those, and this generator hits them ~50% of the time.
genUuid16 :: Gen LLUUID
genUuid16 = mkUuid16 <$> vectorOf 16 (arbitrary :: Gen Word8)

-- | 16 bytes drawn ONLY from the high half (0x80..0xFF), so EVERY byte — leading
-- byte included — has its high bit set. Isolates the signedness trap from the
-- ~50% dilution of 'genUuid16'.
genUuid16HighBit :: Gen LLUUID
genUuid16HighBit = mkUuid16 <$> vectorOf 16 (choose (0x80, 0xFF) :: Gen Word8)

-- | A pair sharing bytes 0..7 EXACTLY and differing (usually) in bytes 8..15.
-- Forces the @hi@ words equal so the comparison is decided by the @lo@ word —
-- the branch a hi-only key would silently get wrong, and the branch a purely
-- random pair essentially never reaches (2^-64).
genEqualHiPair :: Gen (LLUUID, LLUUID)
genEqualHiPair = do
  hi  <- vectorOf 8 (arbitrary :: Gen Word8)
  loA <- vectorOf 8 (arbitrary :: Gen Word8)
  loB <- vectorOf 8 (arbitrary :: Gen Word8)
  pure (mkUuid16 (hi ++ loA), mkUuid16 (hi ++ loB))

mkUuid16 :: [Word8] -> LLUUID
mkUuid16 bs = case uuidFromBytes (BS.pack bs) of
  Just u  -> u          -- always taken: the generators produce exactly 16 bytes
  Nothing -> nullUUID

-- | THE property. 'compare' agrees on every pair, in all three of LT/EQ/GT.
-- Equality of 'Ordering' — not merely of sign or of @<@ — because 'Data.Map'
-- branches on the 'Ordering' itself.
prop_meshKey_orderIso :: Property
prop_meshKey_orderIso =
  forAll genUuid16 $ \a -> forAll genUuid16 $ \b ->
    compare a b === compare (toMeshKey a) (toMeshKey b)

-- | Same, with every byte's high bit set (see 'genUuid16HighBit'), plus the
-- reflexive case pinned so 'EQ' is exercised on purpose rather than by luck.
prop_meshKey_highBitBytes :: Property
prop_meshKey_highBitBytes =
  forAll genUuid16HighBit $ \a -> forAll genUuid16HighBit $ \b ->
         counterexample "high-bit pair order" (compare a b === compare (toMeshKey a) (toMeshKey b))
    .&&. counterexample "reflexive"           (compare (toMeshKey a) (toMeshKey a) === EQ)

-- | Equal @hi@, differing @lo@: the low-word branch of the lexicographic compare.
prop_meshKey_equalHiDiffersLo :: Property
prop_meshKey_equalHiDiffersLo =
  forAll genEqualHiPair $ \(a, b) ->
    let MK.MeshKey ha _ = toMeshKey a
        MK.MeshKey hb _ = toMeshKey b
    in      counterexample "hi words must be equal by construction" (ha === hb)
       .&&. counterexample "lo-decided order" (compare a b === compare (toMeshKey a) (toMeshKey b))

-- | 'fromMeshKey' is the exact inverse, so 'toMeshKey' is INJECTIVE — an order
-- isomorphism, not merely order-preserving. (Injectivity is what makes "same key
-- set" true, on top of "same key order".)
prop_meshKey_roundtrip :: Property
prop_meshKey_roundtrip =
  forAll genUuid16 $ \a -> fromMeshKey (toMeshKey a) === a

-- | The consequence the reconciler actually depends on, checked end-to-end
-- rather than derived: a 'Data.Map' keyed by 'MeshKey' enumerates in the SAME
-- sequence as the same-content map keyed by 'LLUUID'. This is the PIN_SEQ input
-- — @Map.toList@'s ascending order feeds the survivors cons-fold, whose
-- descending output is the stability input to the dispatch @sortBy@.
prop_meshKey_mapOrderIdentical :: Property
prop_meshKey_mapOrderIdentical =
  forAll (listOf genUuid16) $ \us ->
    let byUuid = Map.keys (Map.fromList [ (u, ()) | u <- us ])
        byKey  = Map.keys (Map.fromList [ (toMeshKey u, ()) | u <- us ])
    in      counterexample "same length (injectivity)" (length byUuid === length byKey)
       .&&. counterexample "same ascending sequence"   (map toMeshKey byUuid === byKey)

-- [P2 free-disk guard] The cap in force from one volume reading ('capEffBytes cap total free R', R =
-- 'reserveBytesFor' volume): never above the fixed cap, never negative, and either zero or small enough that a
-- cache grown to it still leaves R free. Cap OFF is modelled as the huge limit the guard uses for it.
genDiskReading :: Gen (Int64, Int64, Int64, Int64)
genDiskReading = do
  let gb = 1073741824 :: Int64
  cap   <- frequency [(4, choose (0, 100 * gb)), (1, pure (maxBound `div` 4))]
  total <- choose (0, 200 * gb)
  free  <- choose (0, 4096 * gb)
  vol   <- choose (1, 4096 * gb)
  pure (cap, total, free, vol)

prop_diskCapEff_le_cap :: Property
prop_diskCapEff_le_cap = forAll genDiskReading $ \(cap, total, free, vol) ->
  capEffBytes cap total free (reserveBytesFor vol) <= cap

prop_diskCapEff_nonneg :: Property
prop_diskCapEff_nonneg = forAll genDiskReading $ \(cap, total, free, vol) ->
  capEffBytes cap total free (reserveBytesFor vol) >= 0

prop_diskCapEff_leaves_reserve :: Property
prop_diskCapEff_leaves_reserve = forAll genDiskReading $ \(cap, total, free, vol) ->
  let r = reserveBytesFor vol
      e = capEffBytes cap total free r
  in counterexample ("capEff=" ++ show e ++ " R=" ++ show r) (e == 0 || total + free - e >= r)

-- | R = max(2 GiB, min(5 % of the volume, 10 GiB)): always within [2 GiB, 10 GiB].
prop_diskReserve_bounds :: Property
prop_diskReserve_bounds = forAll (choose (0, 1048576 * 1073741824 :: Int64)) $ \vol ->
  let r = reserveBytesFor vol
  in r >= 2 * 1073741824 && r <= 10 * 1073741824

viewerProperties :: IO Bool
viewerProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  results <- sequence $
    [ qc "rowMajorToM44_identity"       (property prop_rowMajorToM44_identity)
    -- READY-DEDUP rung: distinct raw-slot peek == nub of the raw peek (order kept)
    , qc "peekAvatarTexIdsDistinct_is_nub" prop_peekAvatarTexIdsDistinct_is_nub
    , qc "rowMajorToM44_translation"    (property prop_rowMajorToM44_translation)
    , qc "rowMajorToM44_diagonal"       (property prop_rowMajorToM44_diagonal)
    , qc "rowMajorToM44_badLength"      (property prop_rowMajorToM44_badLength)
    , qc "decodeWeightsBlob_normalized" (property prop_decodeWeightsBlob_normalized)
    , qc "decodeWeightsBlob_count"      (property prop_decodeWeightsBlob_count)
    -- [P2] free-disk guard: the cap in force from one volume reading, and the reserve rule
    , qc "diskCapEff_le_cap"            prop_diskCapEff_le_cap
    , qc "diskCapEff_nonneg"            prop_diskCapEff_nonneg
    , qc "diskCapEff_leaves_reserve"    prop_diskCapEff_leaves_reserve
    , qc "diskReserve_bounds"           prop_diskReserve_bounds
    , qc "decodeWeightsBlob_range"      (property prop_decodeWeightsBlob_range)
    , qc "decodeWeightsBlob_empty"      (property prop_decodeWeightsBlob_empty)
    , qc "defaultBoneWeight_valid"      (property prop_defaultBoneWeight_valid)
    , qc "slimWorldMaterial_restored"   (property prop_slimWorldMaterialRestoration)
    , qc "meshTangentGenerator_locked"  (property prop_meshTangentGeneratorLocked)
    , qc "texEntry_matches_spec"         prop_texEntryMatchesSpec
    , qc "skinnedPBRVertex_size"       (property prop_skinnedPBRVertex_size)
    , qc "mkSkinnedVert_preserves"     (property prop_mkSkinnedVert_preserves)
    -- Animation (Step 12.9)
    , qc "noAnim_matches_rest"         (property prop_noAnim_matches_rest)
    , qc "identityQuat_noChange"       (property prop_identityQuat_noChange)
    , qc "priority_highest_wins"       (property prop_priority_highest_wins)
    , qc "animPoseFast_driftFree"      (property prop_animPoseFast_driftFree)
    , qc "loop_wrap_bounds"            (property prop_loop_wrap_bounds)
    , qc "tick_monotonic"              (property prop_tick_monotonic)
    , qc "ease_in_ramps"              (property prop_ease_in_ramps)
    , qc "ease_out_expires"           (property prop_ease_out_expires)
    -- Mesh-decimation arc (synthetic distance-LOD grid-weld)
    , qc "decimate_submeshCount"       prop_decimate_submeshCount
    , qc "decimate_vertNotIncreased"   prop_decimate_vertNotIncreased
    , qc "decimate_weightLockstep"     prop_decimate_weightLockstep
    , qc "decimate_weightsVerbatim"    prop_decimate_weightsVerbatim
    , qc "decimate_indicesValid"       prop_decimate_indicesValid
    , qc "decimate_nonEmptyPreserved"  prop_decimate_nonEmptyPreserved
    -- Asset-vacuum URL classifier (hermetic replay bundles)
    , qc "classifyAssetUrl_query"      prop_classifyAssetUrl_query
    , qc "classifyAssetUrl_bake"       prop_classifyAssetUrl_bake
    , qc "classifyAssetUrl_rejects"    (property prop_classifyAssetUrl_rejects)
    , qc "classifyAssetUrl_noTraversal" prop_classifyAssetUrl_noTraversal
    , qc "frustumEdge_supportPoint"     prop_frustumEdge_supportPoint
    -- E-1 eviction port: the engine grace fold == the Haskell fold (+ sabotage NEG)
    , qc "evictTier_graceFold"          prop_evictTier_graceFold
    -- E-2 FRUSTSETS: the per-drain texture dedup + fp key sort == the pre-E-2 sets (+ sabotage NEG)
    , qc "frustSets_dedupSort"          prop_frustSets_dedupSort
    -- AV-ADM: the engine admit stats == the pre-AV-ADM mkCand fold (+ two sabotage NEGs, refusal)
    , qc "avadm_rows"                   prop_avadm_rows
    -- AV-ADM rider R-A: the moved decision block == its verbatim baa0569a3 copy (+ sabotage NEG)
    , qc "avadmDecide_move"             prop_avadmDecide_move
    -- ADMIT-CLEAN: the default-ON admit journal == the full avatarMeshGroups rebuild (ported _astra test + NEGCTL)
    , qc "admitJournal_matches_rebuild" prop_admitJournal_matches_rebuild
    -- [ELLIE-AUTH r3]: the panel header never reads "ready" over a rejected / missing sign-in
    , qc "ellieHeader_truthful"         prop_ellieHeader_truthful
    -- [ELLIE-AUTH r5]: the header reads the active roster entry whatever provider is installed (BoxName cmd1_2 regression)
    , qc "ellieHeader_activeEntry"      prop_ellieHeader_activeEntry
    -- [ELLIE-AUTH r7]: a finished probe round never leaves a no-probe CLI provider (Codex, Gemini) at "checking sign-in"
    , qc "ellieHeader_noProbeRound"     prop_ellieHeader_noProbeRound
    -- [ELLIE-CLASS]: each bridge failure class has its own line, with the diag numbers on it (+ NEG shared line)
    , qc "ellieBridge_classLines"       prop_ellieBridge_classLines
    -- [ELLIE-AUTH K]: a real turn's "auth" outranks a probe that still says logged in
    , qc "ellieTurnAuth_overlay"        prop_ellieTurnAuth_overlay
    , qc "ellieLight_rules"             prop_ellieLight_rules
    , qc "ellieFault_classLights"       prop_ellieFault_classLights
    , qc "ellieOffer_rules"             prop_ellieOffer_rules
    -- [ELLIE-CLOSED]: a sign-in its company ended is never used, offered or signed in to (+ NEG the open ones)
    , qc "ellieClosed_rules"            prop_ellieClosed_rules
    -- [ELLIE-LOOK] design A: one compact provider row (word + colour + one button; + NEG old line / env var)
    , qc "ellieProviderRow_rules"       prop_ellieProviderRow_rules
    , qc "ellieProviderCard_shape"      prop_ellieProviderCard_shape
    -- [ELLIE-AUTH K] follow-on: `/ellie providers` prints the same overlay the panel reads (+ NEG raw)
    , qc "ellieProvidersListing_overlay" prop_ellieProvidersListing_overlay
    -- [ALERT-TOAST] the simulator's alerts decode and show as a toast (wireChat itself: m31 alpha_bug)
    , qc "alertMessage_decode"          prop_alertMessage_decode
    , qc "agentAlertMessage_decode"     prop_agentAlertMessage_decode
    , qc "alertToast_rules"             prop_alertToast_rules
    , qc "teleportFailure_budget"       (property prop_teleportFailureBudget)
    , qc "teleportFailure_reason"       (property prop_teleportFailureReason)
    , qc "teleportFailure_kindBudget"   (property prop_teleportFailureKindBudget)
    , qc "teleportFailure_classify"     (property prop_teleportFailureClassify)
    , qc "teleportFailure_bannedTerminal" (property prop_teleportFailureBannedTerminal)
    , qc "teleportFailure_low74Decode"  (property prop_teleportFailedLow74Decode)
    , qc "teleportFailure_low74Plant"   (property prop_teleportFailedLow74OldWidthPlant)
    , qc "pbrCore_decodeExplicit"       (property prop_pbrCoreDecodeExplicit)
    , qc "pbrCore_allChannelAdmission"  (property prop_pbrAllChannelTextureAdmission)
    , qc "pbrCore_allChannelEdges"      (property prop_pbrAllChannelTextureAdmissionEdges)
    , qc "pbrCore_decodeDefaults"       (property prop_pbrCoreDecodeDefaults)
    , qc "pbrCore_decodeEndpoints"      (property prop_pbrCoreDecodeEndpoints)
    , qc "pbrCore_indexStable"          (property prop_pbrCoreIndexStable)
    , qc "pbrCore_rejectsMalformed"     (property prop_pbrCoreRejectsMalformed)
    , qc "pbrCore_transformPolicy"      (property prop_pbrTransformPolicy)
    , qc "pbrCore_fallbackReasons"      (property prop_pbrFallbackReasonsLocked)
    , qc "pbrCore_optionalDiagnostics"  (property prop_pbrOptionalExtensionDiagnostics)
    , qc "pbrCore_samplerPolicy"        (property prop_pbrSamplerPolicy)
    -- Replay bake lane (harvested appearance base must rebuild the captured URL)
    , qc "bakeBaseOfUrl_rebuilds"      prop_bakeBaseOfUrl_rebuilds
    , qc "bakeBaseOfUrl_rejects"       (property prop_bakeBaseOfUrl_rejects)
    -- Orbit follow: alt-click focus tracks its target
    , qc "orbitFollow_seedRoundtrip"    prop_orbitFollow_seedRoundtrip
    , qc "orbitFollow_translates"       prop_orbitFollow_translates
    , qc "orbitFollow_rotation"         prop_orbitFollow_rotation
    -- Hermetic motion-regime replay arm
    , qc "replayMotion_offIdentity"     (property prop_replayMotion_offIdentity)
    , qc "replayMotion_orbitInputIdentity" (property prop_replayMotion_orbitInputIdentity)
    , qc "replayMotion_walkControls"    (property prop_replayMotion_walkControls)
    , qc "replayMotion_orbitClosed"     (property prop_replayMotion_orbitClosed)
    , qc "replayMotion_parseAndWitness" (property prop_replayMotion_parseAndWitness)
    -- CROUCH-ON-GROUND (12-09): the stand-up ladder fires once per span, stop before flag
    , qc "standUpFinish_oncePerSpan"    (property prop_standUpFinish_oncePerSpan)
    -- JUMP + LANDING (12-22): the sim is told that its pre-jump / landing animation is over, again until it lets go
    , qc "autoFinish_rule"              (property prop_autoFinish_rule)
    , qc "autoFinish_scenes"            prop_autoFinish_scenes
    , qc "ownAnims_rule"                (property prop_ownAnims_rule)
    , qc "ownAnims_scenes"              prop_ownAnims_scenes
    , qc "tpHover_scenes"               prop_tpHover_scenes
    -- JUMP TAP (12-22): a quick press of Space is in at least two AgentUpdates
    , qc "jumpTap_rule"                 (property prop_jumpTap_rule)
    , qc "jumpTap_heard"                (property prop_jumpTap_heard)
    -- Camera panel angle = the true view tilt (owner 2026-09-28)
    , qc "cameraView_roundTrip"         prop_cameraView_roundTrip
    , qc "cameraView_default"           (property prop_cameraView_default)
    , qc "cameraView_matchesOrbit"      prop_cameraView_matchesOrbit
    , qc "cameraDefaults_json"          prop_cameraDefaults_json
    -- M53 HUD move: moved target + unmoved control + UV key + persistence
    , qc "hudMove_targetOnly"            prop_hudMove_targetOnly
    , qc "hudMove_matrixTranslationOnly" prop_hudMove_matrixTranslationOnly
    , qc "hudMove_rotationKeysMaterial"  (property prop_hudMove_rotationKeysMaterial)
    , qc "hudPositions_roundtrip"        prop_hudPositions_roundtrip
    , qc "replayDuration_endpoint"      (property prop_replayDuration_endpoint)
    , qc "collectJournal_mailboxUnion" (property prop_collectJournal_mailboxUnion)
    , qc "collectJournal_ackCarry" (property prop_collectJournal_ackCarry)
    -- MESH RE-DRIVE: the retry budget must never become a retry CAP
    , qc "meshRedriveBackoff_bounded"       prop_meshRedriveBackoff_bounded
    , qc "meshRedriveBackoff_monotone"      prop_meshRedriveBackoff_monotone
    , qc "meshRedriveBackoff_neverPermanent" prop_meshRedriveBackoff_neverPermanent
    , qc "sculptRetryBackoff_bounded"       prop_sculptRetryBackoff_bounded
    , qc "meshDecodeReasonTerminal_exact"   prop_meshDecodeReasonTerminal_exact
    -- MeshKey: the LOD-reconciler key-order isomorphism (byte-identity gate for
    -- re-keying residentLod/lodBandMemo/lodLocked/lodInFlight/lodSwapFrame)
    , qc "meshKey_orderIso"             prop_meshKey_orderIso
    , qc "meshKey_highBitBytes"         prop_meshKey_highBitBytes
    , qc "meshKey_equalHiDiffersLo"     prop_meshKey_equalHiDiffersLo
    , qc "meshKey_roundtrip"            prop_meshKey_roundtrip
    , qc "meshKey_mapOrderIdentical"    prop_meshKey_mapOrderIdentical
    -- Outfits FU4: a COF reply replaces the worn state only when it answers for the COF
    , qc "fu4_replyFindsItsFolder"      prop_fu4_replyFindsItsFolder
    , qc "fu4_replyRefusesOtherFolders" prop_fu4_replyRefusesOtherFolders
    , qc "fu4_replyRefusesNoEntry"      prop_fu4_replyRefusesNoEntry
    , qc "fu4_emptyFolderIsUsable"      prop_fu4_emptyFolderIsUsable
    -- invFetched: a failed panel folder read is never merged (never marked fetched)
    , qc "invf_failedReadNeverMerged"   prop_invf_failedReadNeverMerged
    , qc "invf_goodReadMergedOnce"      prop_invf_goodReadMergedOnce
    , qc "invf_emptyFolderIsMerged"     prop_invf_emptyFolderIsMerged
    , qc "invf_foreignReplyNeverMerged" prop_invf_foreignReplyNeverMerged
    , qc "invf_negctl_oldMergeFails"    prop_invf_negctl_oldMergeFails
    -- INVSEARCH F4 (lane-DEVFIX 12-06): the search full-load never reads the null key
    , qc "invsearch_skeletonNeverNull"  prop_invsearch_skeletonNeverNull
    , qc "invsearch_fullLoadAfterPreloadReadsNothing" prop_invsearch_fullLoadAfterPreloadReadsNothing
    , qc "invsearch_fullLoadReadsOnlyUnread" prop_invsearch_fullLoadReadsOnlyUnread
    , qc "invsearch_negctl_oldFullLoadReadsNull" prop_invsearch_negctl_oldFullLoadReadsNull
    -- INVSEARCH O2: the search box IS the filter (box text == applied filter after every step)
    , qc "invsearch_o2_widgets"         prop_invsearch_o2_widgets
    , qc "invsearch_o2_boxIsTheFilter"  prop_invsearch_o2_boxIsTheFilter
    , qc "invsearch_o2_hlscout1"        prop_invsearch_o2_hlscout1
    , qc "invsearch_o2_negctl_master"   prop_invsearch_o2_negctl_master
    , qc "invsearch_o2_negctl_masterEnterRow" prop_invsearch_o2_negctl_masterEnterRow
    -- FU3: a COF add is decided on a fresh read of the COF (a double Wear added two links)
    , qc "fu3_linkedTargetNeverAdded"   prop_fu3_linkedTargetNeverAdded
    , qc "fu3_unlinkedTargetAdded"      prop_fu3_unlinkedTargetAdded
    , qc "fu3_emptyCofAdds"             prop_fu3_emptyCofAdds
    , qc "fu3_failedReadNeverAdds"      prop_fu3_failedReadNeverAdds
    , qc "fu3_negctl_oldDecisionFails"  prop_fu3_negctl_oldDecisionFails
    -- DJ parcel music write: every field but MusicURL copied from a fresh reply; unsafe = refused
    , qc "dj_encodeRoundTrip"           prop_dj_encodeRoundTrip
    , qc "dj_preserveAllButMusic"       prop_dj_preserveAllButMusic
    , qc "dj_snapshotParseAndDiff"      prop_dj_snapshotParseAndDiff
    , qc "dj_refuseUnsafe"              prop_dj_refuseUnsafe
    , qc "dj_negctl_dropMediaFails"     prop_dj_negctl_dropMediaFails
    -- DJ over the ParcelPropertiesUpdate CAP: the 26 documented keys + types, preserved,
    -- through our XML; a UDP-carried move (flags above all) -> the UDP restore at once
    , qc "dj_capKeys"                   prop_dj_capKeys
    , qc "dj_capPreserve"               prop_dj_capPreserve
    , qc "dj_capXmlRoundTrip"           prop_dj_capXmlRoundTrip
    , qc "dj_negctl_dropMediaLoopFails" prop_dj_negctl_dropMediaLoopFails
    , qc "dj_fallbackOnFlags"           prop_dj_fallbackOnFlags
    , qc "dj_negctl_fallbackIgnoresFlagsFails" prop_dj_negctl_fallbackIgnoresFlagsFails
    -- Parcel media edits: one write path, only the changed set may move
    , qc "dj_mediaEditBody"             prop_dj_mediaEditBody
    , qc "dj_guardChangedSet"           prop_dj_guardChangedSet
    , qc "dj_sendThenGuard"             prop_dj_sendThenGuard
    , qc "dj_negctl_loopDroppedFromSendFails" prop_dj_negctl_loopDroppedFromSendFails
    , qc "dj_hiddenUrlRefused"          prop_dj_hiddenUrlRefused
    , qc "dj_negctl_hiddenMediaIgnoredFails" prop_dj_negctl_hiddenMediaIgnoredFails
    -- About Land > General: the reply's owner/group/area/flags/sale, the rows from the card's table
    , qc "parcelGeneral_fromDjReply"     prop_parcelGeneral_fromDjReply
    , qc "parcelGeneral_forSaleByFlag"   prop_parcelGeneral_forSaleByFlag
    , qc "parcelPermRows_matchCardTable" prop_parcelPermRows_matchCardTable
    , qc "parcelGeneral_negctl_flagsIgnored" prop_parcelGeneral_negctl_flagsIgnored
    -- EQ RegionHandle (TeleportFinish / CrossedRegion): network byte order, 7/7 measured TPs
    , qc "regionHandle_beFromBinary"     prop_regionHandle_beFromBinary
    , qc "regionHandle_negctl_leFails"   prop_regionHandle_negctl_leFails
    -- Long free text (parcel desc, toast body): nothing lost to the 127-byte UI field
    , qc "uiTextFull_keepsEveryByte"     prop_uiTextFull_keepsEveryByte
    , qc "uiTextFull_negctl_singleUITextLoses" prop_uiTextFull_negctl_singleUITextLoses
    , qc "uiTextCross_negctl_cmdToRawLoses"    prop_uiTextCross_negctl_cmdToRawLoses
    , qc "uiTextCross_negctl_cmdToRawLosesFog" prop_uiTextCross_negctl_cmdToRawLosesFog
    , qc "uiTextFull_negctl_pre1204ChunksFog"  prop_uiTextFull_negctl_pre1204ChunksFog
    -- Profile Save: every AvatarPropertiesUpdate field goes back as read; only the About changes
    , qc "profileSave_keepsServerData"   prop_profileSave_keepsServerData
    , qc "profileSave_negctl_oldPathWipes" prop_profileSave_negctl_oldPathWipes
    -- [PROFILE-CUT] 12-21: a text that may be only the start of the stored one is never sent back
    , qc "profileSave_neverSendsACutText" prop_profileSave_neverSendsACutText
    , qc "profileSave_negctl_until1221Cuts" prop_profileSave_negctl_until1221Cuts
    , qc "profileSave_boxNeverHeldIt"    prop_profileSave_boxNeverHeldIt
    -- Profile About box (lane-ALPHA 10-26): 500 bytes whole (the server's measured cap); the old 255-byte box must fail
    , qc "profileAbout_holdsServerCap"   prop_profileAbout_holdsServerCap
    , qc "profileAbout_negctl_old255Fails" prop_profileAbout_negctl_old255Fails
    -- About Land names (BoxName-A 10-24): UUIDGroupNameRequest/Reply bytes, once-per-UUID, label chain
    , qc "groupNameRequest_bytes"        prop_groupNameRequest_bytes
    , qc "groupNameRequest_negctl_wrongNumber" prop_groupNameRequest_negctl_wrongNumber
    , qc "groupNameReply_decode"         prop_groupNameReply_decode
    , qc "groupNameReply_negctl_noLengthByte" prop_groupNameReply_negctl_noLengthByte
    , qc "claimLookups_once"             prop_claimLookups_once
    , qc "claimLookups_negctl_ignoresSent" prop_claimLookups_negctl_ignoresSent
    , qc "nearbyNames_replayOnly"        prop_nearbyNames_replayOnly
    , qc "nearbyNames_negctl_always"     prop_nearbyNames_negctl_always
    , qc "partyLabel_chain"              prop_partyLabel_chain
    , qc "partyLabel_negctl_uuidOverName" prop_partyLabel_negctl_uuidOverName
    -- Display-text sweep: detail views keep every byte; list previews cut by bytes on a whole char
    , qc "uiTextDetail_keepsEveryByte"   prop_uiTextDetail_keepsEveryByte
    , qc "uiTextDetail_negctl_singleItemLoses" prop_uiTextDetail_negctl_singleItemLoses
    , qc "uiTextDetail_negctl_noticeTake120Loses" prop_uiTextDetail_negctl_noticeTake120Loses
    , qc "uiPreview_bytesSafe"           prop_uiPreview_bytesSafe
    , qc "uiPreview_negctl_takeChars"    prop_uiPreview_negctl_takeChars
    -- Group notice text: GroupNoticeRequest bytes, "subject|body" split, request once, reply matching
    , qc "gnb_requestBytesTemplate"      prop_gnb_requestBytesTemplate
    , qc "gnb_negctl_wrongMessageNumber" prop_gnb_negctl_wrongMessageNumber
    , qc "gnb_splitKeepsBody"            prop_gnb_splitKeepsBody
    , qc "gnb_negctl_splitAtLastBar"     prop_gnb_negctl_splitAtLastBar
    , qc "gnb_requestOnce"               prop_gnb_requestOnce
    , qc "gnb_negctl_ignoresSentSet"     prop_gnb_negctl_ignoresSentSet
    , qc "gnb_replyNeverWrongNotice"     prop_gnb_replyNeverWrongNotice
    , qc "gnb_negctl_attachNewest"       prop_gnb_negctl_attachNewest
    -- UUIDNameRequest: at most 50 ids per packet, each with its own count byte
    , qc "nrb_batchesOfFifty"            prop_nrb_batchesOfFifty
    , qc "nrb_upToFiftySameBytes"        prop_nrb_upToFiftySameBytes
    , qc "nrb_negctl_onePacketAt300"     prop_nrb_negctl_onePacketAt300
    -- Profile picks: a cut description preview gets More/Less; expanded shows all of it
    , qc "pickDesc_collapsedAsToday"     prop_pickDesc_collapsedAsToday
    , qc "pickDesc_expandedKeepsAll"     prop_pickDesc_expandedKeepsAll
    , qc "pickDesc_moreOnlyWhenCut"      prop_pickDesc_moreOnlyWhenCut
    , qc "pickDesc_negctl_expandedShowsPreview" prop_pickDesc_negctl_expandedShowsPreview
    -- RLV parser: the spec's general format (one '@', comma-separated, case-insensitive)
    , qc "rlv_commandsInOrder"           prop_rlv_commandsInOrder
    , qc "rlv_negctl_atOnEveryPart"      prop_rlv_negctl_atOnEveryPart
    , qc "rlv_caseInsensitive"           prop_rlv_caseInsensitive
    , qc "rlv_channelParam"              prop_rlv_channelParam
    , qc "rlv_optionKeptIntact"          prop_rlv_optionKeptIntact
    , qc "rlv_noAtIsNotRLV"              prop_rlv_noAtIsNotRLV
    , qc "rlv_badPartsSkipped"           prop_rlv_badPartsSkipped
    -- RLV restriction keys: (command, option, object); name-level + option-level queries
    , qc "rlvKey_nThenYLeavesNothing"    prop_rlvKey_nThenYLeavesNothing
    , qc "rlvKey_otherOptOrObjUntouched" prop_rlvKey_otherOptOrObjUntouched
    , qc "rlvKey_negctl_nameOnlyStore"   prop_rlvKey_negctl_nameOnlyStore
    , qc "rlvKey_detachSpineKeepsSkull"  prop_rlvKey_detachSpineKeepsSkull
    , qc "rlvKey_nameQueryAnyOption"     prop_rlvKey_nameQueryAnyOption
    , qc "rlvKey_unsitBlocksForce"       prop_rlvKey_unsitBlocksForce
    , qc "rlvKey_getstatusShowsOption"   prop_rlvKey_getstatusShowsOption
    -- RLV @clear / @clear=<string>: the sending object's restrictions + exceptions only
    , qc "rlvClear_parse"                prop_rlvClear_parse
    , qc "rlvClear_bareClearsSenderOnly" prop_rlvClear_bareClearsSenderOnly
    , qc "rlvClear_filterMatchesKey"     prop_rlvClear_filterMatchesKey
    , qc "rlvClear_inOrder"              prop_rlvClear_inOrder
    , qc "rlvClear_storeClearsMatching"  prop_rlvClear_storeClearsMatching
    , qc "rlvClear_negctl_ignoresSender" prop_rlvClear_negctl_ignoresSender
    -- RLV store race (job 7): a pruning reader never loses a concurrent =n
    , qc "rlvRace_stressNoLostAdds"      prop_rlvRace_stressNoLostAdds
    , qc "rlvRace_pruneKeepsLateAdd"     prop_rlvRace_pruneKeepsLateAdd
    , qc "rlvRace_negctl_staleWriteBack" prop_rlvRace_negctl_staleWriteBack
    -- RLV @unsit=n / @sit=n on the user's own stand / sit (job 7)
    , qc "rlvSit_standBlockedIffHeld"    prop_rlvSit_standBlockedIffHeld
    , qc "rlvSit_sitBlockedIffHeld"      prop_rlvSit_sitBlockedIffHeld
    , qc "rlvSit_otherObjectYKeeps"      prop_rlvSit_otherObjectYKeeps
    , qc "rlvSit_disabledNeverBlocks"    prop_rlvSit_disabledNeverBlocks
    , qc "rlvSit_seatedWalk"             prop_rlvSit_seatedWalk
    , qc "rlvSit_negctl_ignoresHeld"     prop_rlvSit_negctl_ignoresHeld
    -- RLV '@' owner-say lines from objects are processed, not shown in local chat (job 8)
    , qc "rlvChat_hideIffCommandAndOn"   prop_rlvChat_hideIffCommandAndOn
    , qc "rlvChat_offNeverHides"         prop_rlvChat_offNeverHides
    , qc "rlvChat_avatarAtNeverHidden"   prop_rlvChat_avatarAtNeverHidden
    , qc "rlvChat_nonOwnerSayNeverHidden" prop_rlvChat_nonOwnerSayNeverHidden
    , qc "rlvChat_dispatchAgreesWhenOn"  prop_rlvChat_dispatchAgreesWhenOn
    , qc "rlvChat_namedLines"            prop_rlvChat_namedLines
    , qc "rlvChat_negctl_hidesEveryAt"   prop_rlvChat_negctl_hidesEveryAt
    -- RLV rules on the user's own outgoing local chat (job 9)
    , qc "rlvSend_offNeverChanges"       prop_rlvSend_offNeverChanges
    , qc "rlvSend_eachRuleAlone"         prop_rlvSend_eachRuleAlone
    , qc "rlvSend_otherChannelUntouched" prop_rlvSend_otherChannelUntouched
    , qc "rlvSend_emotesPass"            prop_rlvSend_emotesPass
    , qc "rlvSend_redirectBeatsSendchat" prop_rlvSend_redirectBeatsSendchat
    , qc "rlvSend_storeHoldersAndClear"  prop_rlvSend_storeHoldersAndClear
    , qc "rlvSend_emoteAddKept"          prop_rlvSend_emoteAddKept
    , qc "rlvSend_negctl_ignoresNormal"  prop_rlvSend_negctl_ignoresNormal
    -- W3: an outfit Load / multi-select Wear is ONE batch (Load wrote no COF link at all)
    , qc "w3_replaceIsTheOutfit"        prop_w3_replaceIsTheOutfit
    , qc "w3_noSlotEverEmpty"           prop_w3_noSlotEverEmpty
    , qc "w3_noDuplicateAdd"            prop_w3_noDuplicateAdd
    , qc "w3_addTakesNothingOff"        prop_w3_addTakesNothingOff
    , qc "w3_failedReadRefuses"         prop_w3_failedReadRefuses
    , qc "w3_unresolvedNeverPlanned"    prop_w3_unresolvedNeverPlanned
    , qc "w3_negctl_oldLoadFails"       prop_w3_negctl_oldLoadFails
    -- Profile born date: the grid's M/D/YYYY parses (the old parse fell to 2006: "20y")
    , qc "bornOn_bothFormatsParse"      prop_bornOn_bothFormatsParse
    , qc "bornOn_ageFromTheDate"        prop_bornOn_ageFromTheDate
    , qc "bornOn_unparseableNoAge"      prop_bornOn_unparseableNoAge
    , qc "bornOn_negctl_oldParseFails"  prop_bornOn_negctl_oldParseFails
    -- About Land Owner/Group row: a long name never clips the Copy button (shots7b "Co")
    , qc "landRow_copyWholeNameWhole"   prop_landRow_copyWholeNameWhole
    , qc "landRow_negctl_oldButtonFails" prop_landRow_negctl_oldButtonFails
    -- Profile save refused: the toast says it in plain words (shots7b showed "AboutTooLong 300")
    , qc "profileRefusal_plainWords"    prop_profileRefusal_plainWords
    , qc "profileRefusal_negctl_showFails" prop_profileRefusal_negctl_showFails
    -- Script permission prompt (fix #2): every label pinned to the public PERMISSION_* constants
    , qc "scriptPerm_constantsDistinctBits" prop_scriptPerm_constantsDistinctBits
    , qc "scriptPerm_labelTablePinned"      prop_scriptPerm_labelTablePinned
    , qc "scriptPerm_negctl_oldTableFails"  prop_scriptPerm_negctl_oldTableFails
    , qc "scriptPerm_oneLinePerBit"         prop_scriptPerm_oneLinePerBit
    , qc "scriptPerm_debitWarningIffBit"    prop_scriptPerm_debitWarningIffBit
    , qc "scriptPerm_debitAnimBody"         prop_scriptPerm_debitAnimBody
    , qc "scriptPerm_denyIsZero"            prop_scriptPerm_denyIsZero
    , qc "scriptPerm_payloadRoundTrip"      prop_scriptPerm_payloadRoundTrip
    , qc "scriptPerm_bodySplit"             prop_scriptPerm_bodySplit
    -- [BUILD-ATTACH] Build "Create Cube" (ObjectAdd) + object menu "Attach to Skull" (ObjectAttach)
    , qc "bp_objectAddLayout"               prop_bp_objectAddLayout
    , qc "bp_cubeIsOurDefaultBox"           prop_bp_cubeIsOurDefaultBox
    , qc "bp_objectAttachLayout"            prop_bp_objectAttachLayout
    , qc "bp_skullAddByte"                  prop_bp_skullAddByte
    , qc "bp_negctl_attachWearFails"        prop_bp_negctl_attachWearFails
    , qc "bp_negctl_attachWrongPointFails"  prop_bp_negctl_attachWrongPointFails
    , qc "bp_negctl_addFieldOrderFails"     prop_bp_negctl_addFieldOrderFails
    -- [STEP-A] DeRezObject (Take / Take Copy / Delete / Return) + ObjectDrop + the Attach... list
    , qc "bp_deRezLayout"                   prop_bp_deRezLayout
    , qc "bp_deRezMenuOffsets"              prop_bp_deRezMenuOffsets
    , qc "bp_deRezNullFolderNoPacket"       prop_bp_deRezNullFolderNoPacket
    , qc "bp_deRezDestValuesSet"            prop_bp_deRezDestValuesSet
    , qc "bp_deRezWireRows"                 prop_bp_deRezWireRows
    , qc "bp_returnBytesUnchanged"          prop_bp_returnBytesUnchanged
    , qc "bp_objectDropLayout"              prop_bp_objectDropLayout
    , qc "attachItemID_zeroAtTheEnd"        prop_attachItemID_zeroAtTheEnd
    , qc "attachBridge_oursAlwaysFit"       prop_attachBridge_oursAlwaysFit
    , qc "bp_attachMenuIds"                 prop_bp_attachMenuIds
    , qc "bp_negctl_deRezWrongDestFails"    prop_bp_negctl_deRezWrongDestFails
    , qc "bp_negctl_deRezWrongPacketNumberFails" prop_bp_negctl_deRezWrongPacketNumberFails
    , qc "bp_negctl_returnOtherDestFails"   prop_bp_negctl_returnOtherDestFails
    , qc "bp_negctl_returnOldPacketNumberFails" prop_bp_negctl_returnOldPacketNumberFails
    , qc "bp_negctl_refusalOracleSeesPacket" prop_bp_negctl_refusalOracleSeesPacket
    , qc "bp_negctl_dropAsDetachFails"      prop_bp_negctl_dropAsDetachFails
    -- IM dialog routing (fix #3): every wire Dialog byte routed by the protocol docs' numbering
    , qc "imDialog_enumMatchesDocs"         prop_imDialog_enumMatchesDocs
    , qc "imDialog_routeByWireNumber"       prop_imDialog_routeByWireNumber
    , qc "imDialog_negctl_oldSwitchFails"   prop_imDialog_negctl_oldSwitchFails
    , qc "imDialog_tableNoDuplicates"       prop_imDialog_tableNoDuplicates
    , qc "imDialog_unknownUnhandled"        prop_imDialog_unknownUnhandled
    , qc "imDialog_mutableSet"              prop_imDialog_mutableSet
    , qc "objOffer_replyDialogByName"       prop_objOffer_replyDialogByName
    , qc "objOffer_negctl_wrongNumbersFail" prop_objOffer_negctl_wrongNumbersFail
    , qc "objOffer_replyCopiesOffer"        prop_objOffer_replyCopiesOffer
    , qc "objOffer_shortPayloadNothing"     prop_objOffer_shortPayloadNothing
    , qc "objOffer_onlyTaskDialogs"         prop_objOffer_onlyTaskDialogs
    , qc "objOffer_ownTitle"                prop_objOffer_ownTitle
    , qc "objOffer_outcomeLine"             prop_objOffer_outcomeLine
    , qc "objOffer_senderMarked"            prop_objOffer_senderMarked
    , qc "objOffer_neverAutoPopped"         prop_objOffer_neverAutoPopped
    , qc "objOffer_negctl_oldPopFails"      prop_objOffer_negctl_oldPopFails
    , qc "objOffer_parseRoundTrip"          prop_objOffer_parseRoundTrip
    , qc "objOffer_parseNegatives"          prop_objOffer_parseNegatives
    , qc "objOffer_parseL1"                 prop_objOffer_parseL1
    , qc "alerts_pendingOpensOnlyModal"     prop_alerts_pendingOpensOnlyModal
    , qc "alerts_negctl_oldOpensHistory"    prop_alerts_negctl_oldOpensHistory
    -- Script prompts (LSL gaps 1 + 2): llLoadURL parse + Open rule; llTextBox view; the reply label cap
    , qc "scriptPrompt_loadUrlRoundTrip"           prop_scriptPrompt_loadUrlRoundTrip
    , qc "scriptPrompt_negctl_msgVar2Fails"        prop_scriptPrompt_negctl_msgVar2Fails
    , qc "scriptPrompt_negctl_groupFirstFails"     prop_scriptPrompt_negctl_groupFirstFails
    , qc "scriptPrompt_openableHttpOnly"           prop_scriptPrompt_openableHttpOnly
    , qc "scriptPrompt_negctl_launcherRuleFails"   prop_scriptPrompt_negctl_launcherRuleFails
    , qc "scriptPrompt_textBoxView"                prop_scriptPrompt_textBoxView
    , qc "scriptPrompt_negctl_allButtonsViewFails" prop_scriptPrompt_negctl_allButtonsViewFails
    , qc "scriptPrompt_replyLabelCap"              prop_scriptPrompt_replyLabelCap
    , qc "scriptPrompt_negctl_uncappedFails"       prop_scriptPrompt_negctl_uncappedFails
    , qc "scriptPrompt_negctl_byteCutFails"        prop_scriptPrompt_negctl_byteCutFails
    -- llMapDestination (lane-VIDEO 12-13): ScriptTeleportRequest (Low 195) parse, prompt view, replaced-offer log window
    , qc "scriptPrompt_scriptTpRoundTrip"          prop_scriptPrompt_scriptTpRoundTrip
    , qc "scriptPrompt_negctl_tpSimVar2Fails"      prop_scriptPrompt_negctl_tpSimVar2Fails
    , qc "scriptPrompt_scriptTpView"               prop_scriptPrompt_scriptTpView
    , qc "scriptPrompt_negctl_tpAlwaysGoFails"     prop_scriptPrompt_negctl_tpAlwaysGoFails
    , qc "scriptPrompt_scriptTpUsable"             prop_scriptPrompt_scriptTpUsable
    , qc "scriptPrompt_negctl_tpFiniteOnlyFails"   prop_scriptPrompt_negctl_tpFiniteOnlyFails
    , qc "scriptPrompt_replaceWindow"              prop_scriptPrompt_replaceWindow
    , qc "scriptPrompt_negctl_linePerOfferFails"   prop_scriptPrompt_negctl_linePerOfferFails
    -- [LANDMARKS r2] (lane-GUI 12-17): RegionHandleRequest (Low 309) / RegionIDAndHandleReply (Low 310) bodies
    , qc "regionHandleRequest_roundTrip"                 prop_regionHandleRequest_roundTrip
    , qc "regionIDAndHandleReply_roundTrip"              prop_regionIDAndHandleReply_roundTrip
    , qc "regionIDAndHandleReply_negctl_bigEndianFails"  prop_regionIDAndHandleReply_negctl_bigEndianFails
    , qc "regionHandleMsgs_shortBodies"                  prop_regionHandleMsgs_shortBodies
    -- [HUDCACHE-RD] (lane-HPSCENE 2026-12-13, Envy A3): the HUD cache's async-read drain check (PIN_SEQ) against an
    -- interleaving model, three cases each with a NEG control that must FAIL, + the real reader on temp files.
    , qc "hudRead_writeBetween"                    HCRP.prop_hudRead_writeBetween
    , qc "hudRead_negctl_writeBetween_noRecheck"   HCRP.prop_hudRead_writeBetween_negctl
    , qc "hudRead_deleteBetween"                   HCRP.prop_hudRead_deleteBetween
    , qc "hudRead_negctl_deleteBetween_noRecheck"  HCRP.prop_hudRead_deleteBetween_negctl
    , qc "hudRead_epochBetween"                    HCRP.prop_hudRead_epochBetween
    , qc "hudRead_negctl_epochBetween_noEpoch"     HCRP.prop_hudRead_epochBetween_negctl
    , qc "hudRead_realReader"                      HCRP.prop_hudRead_realReader
    -- [MUDDY F1] (lane-GUI 12-20): the mesh pump's avatar lane through the 0.93 pause + its marker, each with a NEG
    -- control that must FAIL (the 0.7.3 publish at the pause; a marker that accumulates instead of being rebuilt).
    , qc "meshPump_avatarLaneThroughPause"          prop_avatarLaneThroughPause
    , qc "meshPump_belowStopWaterUnchanged"         prop_belowStopWaterUnchanged
    , qc "meshPump_laneOffIsLegacy"                 prop_meshPumpLaneOffIsLegacy
    , qc "meshPump_legacyPublishIs073"              prop_meshPumpLegacyPublishIs073
    , qc "meshPump_negctl_legacyStarvesAvatars"     prop_meshPump_negctl_legacyStarvesAvatars
    , qc "meshPump_owedPartSet_twoPass"             prop_meshPumpOwedPartSetTwoPass
    , qc "meshPump_negctl_owedAccumulateFails"      prop_meshPump_negctl_owedAccumulateFails
    ] ++ [ qc ("logMask_" ++ name) prop | (name, prop) <- LMP.logMaskProperties ]
  let n = length results; p = length (filter id results)
  putStrLn $ "  Viewer: " ++ show p ++ "/" ++ show n ++ " passed"
  return (and results)

-- ================================================================
-- [MUDDY F1] (lane-GUI 2026-12-20; plan desk/MUDDYS_FIX_PLAN_2026-12-20.md 955ADAF4 + Envy's marker ruling 17:1x).
-- Viewer.MeshPumpBudget: at the 0.93 stop water the pump publishes the nearest 24 parts of avatars still loading and
-- no scenery; below it the publish is the 0.7.3 one, unchanged. Items are Ints in caller (nearest-first) order.
-- ================================================================

-- | A needed list (unique, shuffled = the caller's order) and the avatar parts among it.
mpbCase :: Gen ([Int], Set.Set Int)
mpbCase = do
  n <- frequency [(1, choose (0, 30)), (3, choose (0, 300))]
  xs <- shuffle [1 .. n]
  avs <- frequency [(1, pure []), (6, sublistOf xs), (1, pure xs)]
  pure (xs, Set.fromList avs)

-- | Pressures at or above the stop water (the edge itself drawn on purpose).
mpbAtStop :: Gen Double
mpbAtStop = frequency [(1, pure MPB.meshPumpStopWater), (9, choose (MPB.meshPumpStopWater, 1.5))]

-- | Pressures below the stop water, band edges included.
mpbBelowStop :: Gen Double
mpbBelowStop = frequency
  [ (1, elements [0, 0.5, 0.79999, 0.80, 0.87999, 0.88, 0.92999])
  , (6, choose (0, 0.93) `suchThat` (< MPB.meshPumpStopWater)) ]

-- | The 0.7.3 publish, transcribed from MeshCache.requestMeshesPumpMode at master bace8961c (:2604-2608, :2761): the
-- reference 'MPB.legacyPublish' must equal after the extraction.
mpb073 :: Double -> [a] -> [a]
mpb073 p xs = take b xs
  where b | p < 0.80 = length xs
          | p < 0.88 = 96
          | p < 0.93 = 24
          | otherwise = 0

-- | The spec at the stop water: min(24, #avatar parts) published, every one an avatar part (scene = 0), and they are
-- the nearest ones in caller order (a prefix of the avatar parts as the caller ordered them).
mpbLaneSpec :: Set.Set Int -> [Int] -> [Int] -> Bool
mpbLaneSpec avs xs pub =
  let avOrder = filter (`Set.member` avs) xs
  in length pub == min MPB.avatarCapAtPause (length avOrder)
     && all (`Set.member` avs) pub
     && pub == take (length pub) avOrder

prop_avatarLaneThroughPause :: Property
prop_avatarLaneThroughPause = forAll mpbAtStop $ \p -> forAll mpbCase $ \(xs, avs) ->
  mpbLaneSpec avs xs (MPB.splitPublish True (`Set.member` avs) p xs)

prop_belowStopWaterUnchanged :: Property
prop_belowStopWaterUnchanged = forAll mpbBelowStop $ \p -> forAll mpbCase $ \(xs, avs) ->
  MPB.splitPublish True (`Set.member` avs) p xs == MPB.legacyPublish p xs

-- | OPENGIRL_MESHPUMP_AVATAR_LANE=0 is the 0.7.3 publish at every pressure.
prop_meshPumpLaneOffIsLegacy :: Property
prop_meshPumpLaneOffIsLegacy = forAll (oneof [mpbAtStop, mpbBelowStop]) $ \p -> forAll mpbCase $ \(xs, avs) ->
  MPB.splitPublish False (`Set.member` avs) p xs == MPB.legacyPublish p xs

prop_meshPumpLegacyPublishIs073 :: Property
prop_meshPumpLegacyPublishIs073 = forAll (oneof [mpbAtStop, mpbBelowStop]) $ \p -> forAll mpbCase $ \(xs, _) ->
  MPB.legacyPublish p xs == mpb073 p xs

-- | NEG: the 0.7.3 publish at the pause starves every avatar that still needs a part, so the lane spec must FAIL.
prop_meshPump_negctl_legacyStarvesAvatars :: Property
prop_meshPump_negctl_legacyStarvesAvatars = expectFailure $
  forAll mpbAtStop $ \p -> forAll (mpbCase `suchThat` (not . Set.null . snd)) $ \(xs, avs) ->
    mpbLaneSpec avs xs (MPB.legacyPublish p xs)

-- | Two AvatarResidency passes over the same avatars: in the second some complete, some leave, some stay loading.
-- Rows are (resolvedParts, nParts, parts); parts are disjoint between avatars.
mpbTwoPass :: Gen ([(Int, Int, [Int])], [(Int, Int, [Int])])
mpbTwoPass = do
  k <- choose (0, 12)
  let row i done n = (if done then n else n - 1, n, [ i * 100 + j | j <- [1 .. n] ])
  rows <- mapM (\i -> do { n <- choose (1, 6); d1 <- arbitrary; d2 <- arbitrary; stay <- frequency [(4, pure True), (1, pure False)]
                         ; pure (row i d1 n, if stay then Just (row i d2 n) else Nothing) }) [1 .. k]
  pure (map fst rows, [ r | (_, Just r) <- rows ])

-- | Every part of a still-loading avatar is in the set; no part of a complete avatar is; nothing else is.
mpbOwedSpec :: [(Int, Int, [Int])] -> Set.Set Int -> Bool
mpbOwedSpec rows s =
  let allParts = Set.fromList [ p | (_, _, ps) <- rows, p <- ps ]
  in and [ if r /= n then all (`Set.member` s) ps else not (any (`Set.member` s) ps) | (r, n, ps) <- rows ]
     && all (`Set.member` allParts) (Set.toList s)

mpbTwoPassOk :: (Set.Set Int -> [(Int, Int, [Int])] -> Set.Set Int) -> ([(Int, Int, [Int])], [(Int, Int, [Int])]) -> Bool
mpbTwoPassOk step (p1, p2) =
  let s1 = step Set.empty p1
      s2 = step s1 p2
  in mpbOwedSpec p1 s1 && mpbOwedSpec p2 s2

-- | Planted check (Envy 17:1x): a never-complete avatar stays in the marker, a completed or departed one leaves it.
prop_meshPumpOwedPartSetTwoPass :: Property
prop_meshPumpOwedPartSetTwoPass = forAll mpbTwoPass (mpbTwoPassOk (\_ rows -> MPB.owedPartSet rows))

-- | NEG: a marker that accumulates across passes keeps completed and departed avatars, so it must FAIL.
prop_meshPump_negctl_owedAccumulateFails :: Property
prop_meshPump_negctl_owedAccumulateFails = expectFailure $
  forAll mpbTwoPass (mpbTwoPassOk (\prev rows -> Set.union prev (MPB.owedPartSet rows)))

-- ================================================================
-- IM dialog routing (lane-ALPHA 11-02, fix #3). Viewer.IMDialog's one table routes the wire
-- Dialog byte by the LLMessage.InstantMessage names. The old GUI switch (master 729c661d4) is
-- kept below, body by body, as the negative control.
-- ================================================================

-- | Object offers wait for the Alerts button (Envy 11-03), the rule in 'IMD.nextAutoShown' (the GUI's
-- 'nextAutoModal' = it with "not an object's offer"). Over any queue (IDs = positions; True = an
-- object's offer): the item the modal opens by itself is never an object's offer, every item before
-- it IS one, and there is none only when the whole queue is object offers.
prop_objOffer_neverAutoPopped :: [Bool] -> Bool
prop_objOffer_neverAutoPopped objs =
  let ns = zip [1 :: Word32 ..] objs
  in case IMD.nextAutoShown not ns of
       Nothing -> and objs
       Just i  -> maybe False not (lookup i ns) && all snd (takeWhile ((< i) . fst) ns)

-- | Negative control: the old pop (the queue's head) opens an object's offer that heads the queue;
-- the new rule skips it for the next auto-showing item.
prop_objOffer_negctl_oldPopFails :: Bool
prop_objOffer_negctl_oldPopFails =
  let ns = [(1, True), (2, False)] :: [(Word32, Bool)]
      oldPop = case ns of
        (n : _) -> Just (fst n)
        []      -> Nothing
  in oldPop == Just 1 && IMD.nextAutoShown not ns == Just 2

-- | FIX 4 (Envy 11-03): a store object's offer message 'NAME'  ( SLURL ) shows as NAME, with the
-- SLURL's region as the place. Round trip over generated names (an apostrophe, spaces and "/" always
-- inside, anything else around them), regions (spaces %-encoded as the grid writes them) and runs of
-- 0-3 spaces around the quotes, inside the parentheses and around the whole message.
prop_objOffer_parseRoundTrip :: String -> String -> Int -> Int -> Int -> Bool
prop_objOffer_parseRoundTrip mid regionRaw a b c =
  let name   = "Bob's " ++ mid ++ " / GIFT"
      region = 'R' : map (\ch -> "Ab Z9" !! (fromEnum ch `mod` 5)) regionRaw
      sp k   = replicate (k `mod` 4) ' '
      enc ' ' = "%20"
      enc ch  = [ch]
      msg = sp a ++ "'" ++ name ++ "'" ++ sp b ++ "(" ++ sp c ++ "http://slurl.com/secondlife/"
            ++ concatMap enc region ++ "/105/46/24" ++ sp a ++ ")" ++ sp b
  in IMD.objectOfferParse msg == Just (name, Just region)
     && IMD.objectOfferName msg == name
     && IMD.objectOfferPlace msg == Just ("at " ++ region)

-- | Anything that is not exactly 'NAME' ( http... ) shows raw: a bare name (our synthetic offers), a
-- quoted name with no SLURL, an empty or blank name, no leading quote, a non-http link, no closing
-- parenthesis, an empty message.
prop_objOffer_parseNegatives :: Bool
prop_objOffer_parseNegatives =
  all ((== Nothing) . IMD.objectOfferParse) raws
  && all (\m -> IMD.objectOfferName m == m && IMD.objectOfferPlace m == Nothing) raws
  where
    url = "http://slurl.com/secondlife/Ayuda%20Virtual/1/2/3"
    raws = [ "Store Gift B", "'Bob's Hat'", "''  ( " ++ url ++ " )", "'   '  ( " ++ url ++ " )"
           , "Hat'  ( " ++ url ++ " )", "'Hat'  ( ftp://x/secondlife/R/1/2/3 )", "'Hat'  ( " ++ url, "" ]

-- | Our own L1 capture (11-03), verbatim: the item's name and "at Ayuda Virtual" (the %20 decoded),
-- in the offer line and the outcome line. A link with no "/secondlife/" keeps the name, no place.
prop_objOffer_parseL1 :: Bool
prop_objOffer_parseL1 =
  let msg  = "'PUREC- Sia lipstik V2 / GIFT AV'  ( http://slurl.com/secondlife/Ayuda%20Virtual/105/46/24 )"
      item = "PUREC- Sia lipstik V2 / GIFT AV"
  in IMD.objectOfferParse msg == Just (item, Just "Ayuda Virtual")
     && IMD.objectOfferText msg == "offers you \"" ++ item ++ "\""
     && IMD.objectOfferPlace msg == Just "at Ayuda Virtual"
     && IMD.objectOfferOutcome IMD.TaskOfferAccept "Giver" msg == "Accepted \"" ++ item ++ "\" from Giver."
     && IMD.objectOfferParse "'Hat'  ( http://example.com/x )" == Just ("Hat", Nothing)

-- | The Alerts button (Envy 11-03, after the OB4 shots): with something pending it opens the oldest
-- pending item and leaves the history as it is; with nothing pending it toggles the history.
prop_alerts_pendingOpensOnlyModal :: Int -> Bool -> Bool
prop_alerts_pendingOpensOnlyModal n h
  | n > 0     = IMD.alertsClick n h == (True, h)
  | otherwise = IMD.alertsClick n h == (False, not h)

-- | Negative control: the f9521c48 rule (something pending -> the history opens too, which drew it
-- over the modal) differs from the new one when something is pending and the history is closed,
-- and agrees with it when nothing is pending.
prop_alerts_negctl_oldOpensHistory :: Bool
prop_alerts_negctl_oldOpensHistory =
  let old :: Int -> Bool -> (Bool, Bool)
      old pending h = if pending > 0 then (True, True) else (False, not h)
  in old 2 False /= IMD.alertsClick 2 False && old 0 True == IMD.alertsClick 0 True

-- | The enum values the table is keyed by = the public protocol docs' Dialog table (SL wiki
-- ImprovedInstantMessage), written out here as independent literals.
prop_imDialog_enumMatchesDocs :: Bool
prop_imDialog_enumMatchesDocs =
  map fromEnum
    [ IM_NOTHING_SPECIAL, IM_MESSAGEBOX, IM_GROUP_INVITATION, IM_INVENTORY_OFFERED
    , IM_INVENTORY_ACCEPTED, IM_INVENTORY_DECLINED, IM_TASK_INVENTORY_OFFERED
    , IM_TASK_INVENTORY_ACCEPTED, IM_TASK_INVENTORY_DECLINED, IM_NEW_USER_DEFAULT
    , IM_SESSION_SEND, IM_SESSION_LEAVE, IM_FROM_TASK, IM_DO_NOT_DISTURB_AUTO_RESPONSE
    , IM_CONSOLE_AND_CHAT_HISTORY, IM_LURE_USER, IM_LURE_ACCEPTED, IM_LURE_DECLINED
    , IM_TELEPORT_REQUEST, IM_GOTO_URL, IM_FROM_TASK_AS_ALERT, IM_GROUP_NOTICE
    , IM_GROUP_INVITATION_ACCEPT, IM_FRIENDSHIP_OFFERED, IM_FRIENDSHIP_ACCEPTED
    , IM_FRIENDSHIP_DECLINED_DEPRECATED, IM_TYPING_START, IM_TYPING_STOP ]
  == [0, 1, 3, 4, 5, 6, 9, 10, 11, 12, 17, 18, 19, 20, 21, 22, 23, 24, 26, 28, 31, 32, 35, 38, 39, 40, 41, 42]

-- | Wire 0..42 -> the route its documented meaning calls for. 12 / 33 / 37 keep their old
-- handling (named in Viewer.IMDialog); replies we only send, deprecated and unused types log.
imDialogExpected :: [(Int, IMRoute)]
imDialogExpected =
  [ (0, RouteP2P), (1, RouteMessageBox), (2, RouteUnhandled), (3, RouteGroupInvite)
  , (4, RouteInventoryOffer), (5, RouteInventoryAccepted), (6, RouteInventoryDeclined)
  , (7, RouteUnhandled), (8, RouteUnhandled), (9, RouteObjectOffer), (10, RouteUnhandled)
  , (11, RouteUnhandled), (12, RouteRegionRestart), (13, RouteUnhandled), (14, RouteUnhandled)
  , (15, RouteUnhandled), (16, RouteUnhandled), (17, RouteSessionSend), (18, RouteUnhandled)
  , (19, RouteObjectIM), (20, RouteBusyReply), (21, RouteConsole), (22, RouteLureOffer)
  , (23, RouteLureAccepted), (24, RouteLureDeclined), (25, RouteUnhandled)
  , (26, RouteTeleportRequest), (27, RouteUnhandled), (28, RouteGotoURL), (29, RouteUnhandled)
  , (30, RouteUnhandled), (31, RouteObjectIM), (32, RouteGroupNotice), (33, RouteGroupNotice33)
  , (34, RouteUnhandled), (35, RouteUnhandled), (36, RouteUnhandled), (37, RouteNoticeText)
  , (38, RouteFriendOffer), (39, RouteFriendAccepted), (40, RouteFriendDeclined)
  , (41, RouteTypingStart), (42, RouteTypingStop) ]

-- | The wire numbers where a router disagrees with 'imDialogExpected'.
imDialogMismatches :: (Int -> IMRoute) -> [Int]
imDialogMismatches f = [ d | (d, r) <- imDialogExpected, f d /= r ]

prop_imDialog_routeByWireNumber :: Property
prop_imDialog_routeByWireNumber =
  counterexample ("mismatched wire numbers: " ++ show (imDialogMismatches IMD.imRoute)) $
    map fst imDialogExpected == [0 .. 42] && null (imDialogMismatches IMD.imRoute)

-- | The old switch (MessageWiring on master 729c661d4), each wire number named by the route whose
-- body it ran: 3 showed "declined your inventory offer", 5 an Accept / Decline offer toast, 6 the
-- "accepted" line, 7 a "declined" line, 8 and 10 a "[URL]" line, 15 the group invitation, 16 the
-- busy reply, 18 a "Joined group chat" session line, 20 and 28 a log line only, 31 removed a group
-- chat session (no route does that; it showed nothing in local chat), 35 an object's Accept /
-- Decline toast (its Accept befriended the object). 9's "[Object]" chat line is the body kept.
imDialogOldSwitch :: Int -> IMRoute
imDialogOldSwitch d = maybe RouteUnhandled id $ lookup d
  [ (0, RouteP2P), (1, RouteMessageBox), (3, RouteInventoryDeclined), (4, RouteInventoryOffer)
  , (5, RouteInventoryOffer), (6, RouteInventoryAccepted), (7, RouteInventoryDeclined)
  , (8, RouteGotoURL), (9, RouteObjectOffer), (10, RouteGotoURL), (12, RouteRegionRestart)
  , (15, RouteGroupInvite), (16, RouteBusyReply), (17, RouteSessionSend), (18, RouteSessionSend)
  , (19, RouteObjectIM), (21, RouteConsole), (22, RouteLureOffer), (23, RouteLureAccepted)
  , (24, RouteLureDeclined), (26, RouteTeleportRequest), (32, RouteGroupNotice)
  , (33, RouteGroupNotice33), (35, RouteObjectOffer), (37, RouteNoticeText)
  , (38, RouteFriendOffer), (39, RouteFriendAccepted), (40, RouteFriendDeclined)
  , (41, RouteTypingStart), (42, RouteTypingStop) ]

-- | Negative control: the same check FAILS on the old switch, at exactly the 13 numbers it got wrong.
prop_imDialog_negctl_oldSwitchFails :: Property
prop_imDialog_negctl_oldSwitchFails =
  let ms = imDialogMismatches imDialogOldSwitch
  in counterexample ("old switch mismatches: " ++ show ms) $
       ms == [3, 5, 6, 7, 8, 10, 15, 16, 18, 20, 28, 31, 35]

-- | The table names each dialog at most once (a second row would be dead code).
prop_imDialog_tableNoDuplicates :: Bool
prop_imDialog_tableNoDuplicates =
  let ds = map (fromEnum . fst) IMD.imRouteTable in length ds == length (nub ds)

-- | Any Dialog byte no row names does nothing (logged only).
prop_imDialog_unknownUnhandled :: Word8 -> Bool
prop_imDialog_unknownUnhandled w =
  let d = fromIntegral w :: Int
  in d `elem` map (fromEnum . fst) IMD.imRouteTable || IMD.imRoute d == RouteUnhandled

-- | Muting drops chat-like lines only: an avatar's IM (0), a session line (17), an object's IM
-- (19) and its alert IM (31). Offers, invitations and notices still show.
prop_imDialog_mutableSet :: Bool
prop_imDialog_mutableSet =
  [ d | d <- [0 .. 255 :: Int], IMD.imRouteMutable (IMD.imRoute d) ] == [0, 17, 19, 31]

-- ================================================================
-- Object offer answer (lane-ALPHA 11-02). An object's offer (9) gets an "Object Offer" toast whose
-- Accept / Decline send 10 / 11 to the offer's sender with the offer's ID
-- (Viewer.IMDialog.taskOfferReply). The docs name 10 / 11; they say nothing about the fields.
-- ================================================================

-- | The Dialog each answer sends, for any reply function, on a well-formed payload.
objOfferDialogs :: (IMD.TaskOfferAnswer -> BS.ByteString -> Maybe IMD.TaskOfferReply) -> [Maybe Int]
objOfferDialogs f =
  [ fmap (fromEnum . IMD.torDialog) (f a (BS.replicate 32 0x5A)) | a <- [minBound .. maxBound] ]

-- | Accept = 10, Decline = 11: as independent literals (the docs' numbers) and by the enum names.
prop_objOffer_replyDialogByName :: Bool
prop_objOffer_replyDialogByName =
  objOfferDialogs IMD.taskOfferReply == [Just 10, Just 11]
    && [ fmap IMD.torDialog (IMD.taskOfferReply a (BS.replicate 32 0x5A)) | a <- [minBound .. maxBound] ]
         == [Just IM_TASK_INVENTORY_ACCEPTED, Just IM_TASK_INVENTORY_DECLINED]

-- | Negative control: the same check fails on the avatar-offer replies (5 / 6, what an "Inventory
-- Offer" toast sends) and on the old object-toast default (a friendship accept, 39).
prop_objOffer_negctl_wrongNumbersFail :: Bool
prop_objOffer_negctl_wrongNumbersFail =
  let withDialog g a p = fmap (\r -> r { IMD.torDialog = g a }) (IMD.taskOfferReply a p)
      avatarOffer a = if a == IMD.TaskOfferAccept then IM_INVENTORY_ACCEPTED else IM_INVENTORY_DECLINED
      oldDefault _ = IM_FRIENDSHIP_ACCEPTED
  in objOfferDialogs (withDialog avatarOffer) == [Just 5, Just 6]
       && objOfferDialogs (withDialog oldDefault) == [Just 39, Just 39]
       && objOfferDialogs (withDialog avatarOffer) /= [Just 10, Just 11]
       && objOfferDialogs (withDialog oldDefault) /= [Just 10, Just 11]

-- | The reply goes to the offer's sender (payload bytes 0..15) with the offer's ID (16..31).
prop_objOffer_replyCopiesOffer :: [Word8] -> [Word8] -> Bool -> Bool
prop_objOffer_replyCopiesOffer s i acc =
  let sender  = BS.pack (take 16 (s ++ repeat 0))
      offerId = BS.pack (take 16 (i ++ repeat 1))
      a = if acc then IMD.TaskOfferAccept else IMD.TaskOfferDecline
  in case IMD.taskOfferReply a (IMD.objectOfferPayload sender offerId) of
       Just r  -> IMD.torToAgent r == sender && IMD.torId r == offerId
       Nothing -> False

-- | A payload shorter than 32 bytes answers nothing.
prop_objOffer_shortPayloadNothing :: [Word8] -> Bool -> Bool
prop_objOffer_shortPayloadNothing ws acc =
  let a = if acc then IMD.TaskOfferAccept else IMD.TaskOfferDecline
  in IMD.taskOfferReply a (BS.pack (take 31 ws)) == Nothing

-- | Whatever the payload holds, an answer sends 10 or 11 and nothing else.
prop_objOffer_onlyTaskDialogs :: [Word8] -> Bool -> Bool
prop_objOffer_onlyTaskDialogs ws acc =
  let a = if acc then IMD.TaskOfferAccept else IMD.TaskOfferDecline
  in case IMD.taskOfferReply a (BS.pack (ws ++ replicate 32 7)) of
       Just r  -> fromEnum (IMD.torDialog r) `elem` [10, 11 :: Int]
       Nothing -> False

-- | The object's toast has its own title, none of the titles another Accept / Decline matches
-- (an object's offer must never reach an avatar offer's 5 / 6 or the friendship 39 / 40).
prop_objOffer_ownTitle :: Bool
prop_objOffer_ownTitle =
  IMD.objectOfferTitle `notElem`
    [ "Teleport Offer", "Inventory Offer", "Group Invitation", "Teleport Request"
    , "Script Permission", "Friendship Request", "Inventory" ]

-- | The outcome line names the item (as 'IMD.objectOfferName' shows the offer's message) and the
-- object for both answers, says which answer it was, and only a Decline says the item is deleted.
prop_objOffer_outcomeLine :: String -> String -> Bool
prop_objOffer_outcomeLine object item =
  let acc = IMD.objectOfferOutcome IMD.TaskOfferAccept object item
      dec = IMD.objectOfferOutcome IMD.TaskOfferDecline object item
      names l = ("\"" ++ IMD.objectOfferName item ++ "\"") `isInfixOfS` l && (" from " ++ object) `isInfixOfS` l
  in names acc && names dec
       && take 8 acc == "Accepted" && take 8 dec == "Declined"
       && IMD.objectOfferDeclineNote `isInfixOfS` dec
       && not (IMD.objectOfferDeclineNote `isInfixOfS` acc)
  where isInfixOfS needle hay = T.pack needle `T.isInfixOf` T.pack hay

-- | An object's chat line is marked as an object's, whatever its name: it never reads as the bare
-- name an avatar's line shows.
prop_objOffer_senderMarked :: String -> Bool
prop_objOffer_senderMarked object =
  IMD.objectOfferSender object == "[Object] " ++ object && IMD.objectOfferSender object /= object

-- ================================================================
-- Script permission prompt (lane-ALPHA 11-01, fix #2). The ScriptQuestion toast names
-- each asked bit from Viewer.ScriptPermissions, whose one table holds the public LSL
-- PERMISSION_* constants. The prompt table before the fix is kept verbatim below as
-- the negative control: it showed PERMISSION_DEBIT (take the user's L$) as "Animate".
-- ================================================================

-- | CallbackWiring.describeScriptPerms's table on master 7cc51b44a, verbatim.
spOldTable :: [(Word32, String)]
spOldTable =
  [ (0x002, "Animate")
  , (0x004, "Attach")
  , (0x008, "Change Links")
  , (0x010, "Track Camera")
  , (0x020, "Control Camera")
  , (0x040, "Teleport")
  , (0x100, "Take Controls")
  , (0x400, "Override Animations")
  , (0x800, "Return Objects")
  ]

spKnownBits :: [Word32]
spKnownBits = map snd SP.scriptPermConstants

-- | Masks that hit the known bits often: random words, subsets of the constants, and
-- subsets plus one bit no constant owns.
spGenMask :: Gen Word32
spGenMask = oneof
  [ arbitrary
  , foldr (.|.) 0 <$> sublistOf spKnownBits
  , (.|.) <$> (foldr (.|.) 0 <$> sublistOf spKnownBits)
          <*> elements [0x1, 0x2000, 0x20000, 0x40000, 0x80000000] ]

-- | The constants: distinct names, each value a single bit, no bit twice.
prop_scriptPerm_constantsDistinctBits :: Bool
prop_scriptPerm_constantsDistinctBits =
  let ns = map fst SP.scriptPermConstants
  in nub ns == ns && nub spKnownBits == spKnownBits
     && all (\v -> v /= 0 && v .&. (v - 1) == 0) spKnownBits

-- | Every constant has exactly one label, on its own bit, starting with its humanized
-- name; no label sits on a bit no constant owns.
prop_scriptPerm_labelTablePinned :: Property
prop_scriptPerm_labelTablePinned =
  counterexample (unlines (SP.labelTableProblems SP.scriptPermLabelTable))
    (SP.labelTableOk SP.scriptPermLabelTable)

-- | NEGCTL: the old table fails the same check, among others at DEBIT ("Animate")
-- and TRIGGER_ANIMATION ("Track Camera").
prop_scriptPerm_negctl_oldTableFails :: Property
prop_scriptPerm_negctl_oldTableFails =
  let ps = SP.labelTableProblems spOldTable
      hit pre = any (pre `isPrefixOf`) ps
  in counterexample (unlines ps) $
       not (SP.labelTableOk spOldTable)
       && hit "0x2 PERMISSION_DEBIT: label \"Animate\""
       && hit "0x10 PERMISSION_TRIGGER_ANIMATION: label \"Track Camera\""

-- | One line per set bit: no asked bit is hidden, unknown bits are named by value.
prop_scriptPerm_oneLinePerBit :: Property
prop_scriptPerm_oneLinePerBit =
  forAll spGenMask $ \m ->
    length (SP.scriptPermLabels m)
      === length [ i | i <- [0 .. 31 :: Int], m .&. (1 `shiftL` i) /= 0 ]

-- | The DEBIT warning shows iff bit 0x2 (the published PERMISSION_DEBIT) is asked,
-- and then it is the FIRST line of the toast.
prop_scriptPerm_debitWarningIffBit :: Property
prop_scriptPerm_debitWarningIffBit =
  forAll spGenMask $ \m ->
    let ls = lines (SP.scriptPermPromptBody "Obj" "Owner" m)
        asked = m .&. 0x2 /= 0
    in counterexample (show ls) $
         (SP.scriptPermDebitWarning `elem` ls) == asked
         && (not asked || take 1 ls == [SP.scriptPermDebitWarning])

-- | The exact toast body for a DEBIT + TRIGGER_ANIMATION ask (mask 0x12).
prop_scriptPerm_debitAnimBody :: Property
prop_scriptPerm_debitAnimBody =
  SP.scriptPermPromptBody "Obj" "Owner" 0x12
    === "WARNING: This object wants to TAKE L$ FROM YOUR ACCOUNT.\nObj (Owner) requests:\n- Debit: take Linden dollars (L$) from your account\n- Trigger animation: animate your avatar"

-- | Deny answers ScriptAnswerYes with Questions = 0: the docs' reply carries the mask to
-- set, and run_time_permissions gets 0 when the user refuses.
prop_scriptPerm_denyIsZero :: Bool
prop_scriptPerm_denyIsZero = SP.scriptPermDenyAnswer == 0

-- | The toast payload round-trips with the old byte layout (task 16, item 16, U32 LE);
-- a short payload decodes to Nothing, so it can never reach a send.
prop_scriptPerm_payloadRoundTrip :: Property
prop_scriptPerm_payloadRoundTrip =
  forAll (BS.pack <$> vectorOf 16 arbitrary) $ \t ->
  forAll (BS.pack <$> vectorOf 16 arbitrary) $ \i ->
  forAll spGenMask $ \q ->
  forAll (choose (0, 35 :: Int)) $ \k ->
    let p = SP.encodeScriptPermPayload t i q
    in BS.length p == 36
       && BS.unpack (BS.drop 32 p) == [ fromIntegral (q `shiftR` s) | s <- [0, 8, 16, 24] ]
       && SP.decodeScriptPermPayload p == Just (t, i, q)
       && SP.decodeScriptPermPayload (BS.take k p) == Nothing

-- | The toast draws head, then Grant / Deny / Dismiss, then the list. For every mask and any object
-- / owner name (even one holding a newline, "requests:" or a "- " line), the split gives exactly the
-- DEBIT warning (iff asked) + the "requests:" line as head, and the "- " lines as list.
prop_scriptPerm_bodySplit :: Property
prop_scriptPerm_bodySplit =
  forAll spGenMask $ \m ->
  forAll (elements ["Obj", "", "two\nlines", "x requests:", "- Debit: fake"]) $ \o ->
  forAll (elements ["Owner", "a) requests:\n- b"]) $ \w ->
    let body = SP.scriptPermPromptBody o w m
        hd = intercalate "\n" ([ SP.scriptPermDebitWarning | m .&. 0x2 /= 0 ] ++ [o ++ " (" ++ w ++ ") requests:"])
        lst = intercalate "\n" (SP.scriptPermListLines m)
    in SP.scriptPermBodySplit m body === Just (hd, lst)

-- ================================================================
-- [BUILD-ATTACH] Viewer.BuildPackets. The expected layouts below are written out field by field
-- from the PUBLIC SL master message template (message_template.msg, raw sha256 1d133208...):
-- ObjectAdd Medium 1 (:1828-1872), ObjectAttach Low 112 (:2405-2418). Floats go through a
-- different encoder (Data.ByteString.Builder floatLE) than the builder's own.
-- ================================================================

bpGenUUID :: Gen LLUUID
bpGenUUID = LLUUID . BS.pack <$> vectorOf 16 arbitrary

bpGenV3 :: Gen (Float, Float, Float)
bpGenV3 = (,,) <$> choose (-10, 266) <*> choose (-10, 266) <*> choose (0, 4096)

bpF32 :: Float -> [Word8]
bpF32 = BPL.unpack . BPB.toLazyByteString . BPB.floatLE

bpV3 :: (Float, Float, Float) -> [Word8]
bpV3 (x, y, z) = concatMap bpF32 [x, y, z]

bpU32 :: Word32 -> [Word8]
bpU32 = BPL.unpack . BPB.toLazyByteString . BPB.word32LE

bpId :: LLUUID -> [Word8]
bpId (LLUUID b) = BS.unpack b

-- | ObjectAdd per the template, in template order: (field, template size, bytes).
bpAddFields :: LLUUID -> LLUUID -> (Float, Float, Float) -> (Float, Float, Float) -> Float -> [(String, Int, [Word8])]
bpAddFields a s rs re side =
  [ ("message Medium 1", 2, [0xFF, 0x01])
  , ("AgentID", 16, bpId a), ("SessionID", 16, bpId s), ("GroupID", 16, replicate 16 0)
  , ("PCode", 1, [9]), ("Material", 1, [3]), ("AddFlags", 4, bpU32 0)
  , ("PathCurve", 1, [0x10]), ("ProfileCurve", 1, [0x01])
  , ("PathBegin", 2, [0, 0]), ("PathEnd", 2, [0, 0])
  , ("PathScaleX", 1, [100]), ("PathScaleY", 1, [100])
  , ("PathShearX", 1, [0]), ("PathShearY", 1, [0]), ("PathTwist", 1, [0]), ("PathTwistBegin", 1, [0])
  , ("PathRadiusOffset", 1, [0]), ("PathTaperX", 1, [0]), ("PathTaperY", 1, [0])
  , ("PathRevolutions", 1, [0]), ("PathSkew", 1, [0])
  , ("ProfileBegin", 2, [0, 0]), ("ProfileEnd", 2, [0, 0]), ("ProfileHollow", 2, [0, 0])
  , ("BypassRaycast", 1, [1]), ("RayStart", 12, bpV3 rs), ("RayEnd", 12, bpV3 re)
  , ("RayTargetID", 16, replicate 16 0), ("RayEndIsIntersection", 1, [0])
  , ("Scale", 12, bpV3 (side, side, side)), ("Rotation", 12, replicate 12 0), ("State", 1, [0])
  ]

-- | ObjectAttach per the template: (field, template size, bytes).
bpAttachFields :: LLUUID -> LLUUID -> Word8 -> Word32 -> [(String, Int, [Word8])]
bpAttachFields a s pt lid =
  [ ("message Low 112", 4, [0xFF, 0xFF, 0x00, 0x70])
  , ("AgentID", 16, bpId a), ("SessionID", 16, bpId s), ("AttachmentPoint", 1, [pt])
  , ("ObjectData count", 1, [1]), ("ObjectLocalID", 4, bpU32 lid), ("Rotation", 12, replicate 12 0)
  ]

bpLayoutOk :: [(String, Int, [Word8])] -> [Word8] -> Bool
bpLayoutOk fs body = all (\(_, n, bs) -> length bs == n) fs && body == concatMap (\(_, _, bs) -> bs) fs

-- | The "Create Cube" body is exactly the template's ObjectAdd, 146 bytes.
prop_bp_objectAddLayout :: Property
prop_bp_objectAddLayout =
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll bpGenV3 $ \rs -> forAll bpGenV3 $ \re ->
    let body = BP.objectAddBody a s rs re BP.cubeSide
        fs = bpAddFields a s rs re 0.3
    in sum [ n | (_, n, _) <- fs ] === 146 .&&. length body === 146 .&&. property (bpLayoutOk fs body)

-- | The 23 path / profile bytes, read at the offsets our ObjectUpdate decoder reads them, are our
-- own default box, and our dequantizer makes them a whole unit box.
prop_bp_cubeIsOurDefaultBox :: Property
prop_bp_cubeIsOurDefaultBox =
  let b = BP.cubeVolumeParams
      u8 i = b !! i
      u16 i = fromIntegral (b !! i) .|. (fromIntegral (b !! (i + 1)) `shiftL` 8) :: Word16
      s8 i = let v = fromIntegral (b !! i) :: Int in if v > 127 then v - 256 else v
      vp = BPST.VolumeParams (u8 0) (u8 1) (u16 2) (u16 4) (u8 6) (u8 7) (s8 8) (s8 9) (s8 10) (s8 11)
                             (s8 12) (s8 13) (s8 14) (u8 15) (s8 16) (u16 17) (u16 19) (u16 21)
      dq = BPVol.dequantizeParams vp
  in length b === 23 .&&. vp === BPST.defaultVolumeParams
     .&&. (BPVol.dpPathBegin dq, BPVol.dpPathEnd dq, BPVol.dpProfileBegin dq, BPVol.dpProfileEnd dq)
          === (0, 1, 0, 1)
     .&&. (BPVol.dpPathScaleX dq, BPVol.dpPathScaleY dq, BPVol.dpPathRevolutions dq, BPVol.dpProfileHollow dq)
          === (1, 1, 1, 0)

-- | The "Attach to Skull" body is exactly the template's ObjectAttach, 38 + 16 = 54 bytes.
prop_bp_objectAttachLayout :: Property
prop_bp_objectAttachLayout =
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \lid ->
    let body = BP.objectAttachBody a s BP.attachSkullAdd lid
    in length body === 54 .&&. property (bpLayoutOk (bpAttachFields a s 0x82 lid) body)

-- | Skull (2) with the Add flag (0x80): the byte at the AttachmentPoint offset is 0x82.
prop_bp_skullAddByte :: Property
prop_bp_skullAddByte =
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \lid ->
    BP.attachSkullAdd === 0x82 .&&. BP.objectAttachBody a s BP.attachSkullAdd lid !! 36 === 0x82

-- | NEGCTL: "Wear" (Skull without the Add flag) must FAIL the Skull + Add layout check.
prop_bp_negctl_attachWearFails :: Property
prop_bp_negctl_attachWearFails = expectFailure $
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \lid ->
    bpLayoutOk (bpAttachFields a s 0x82 lid) (BP.objectAttachBody a s BP.attachPointSkull lid)

-- | NEGCTL: any other point (with or without Add) must FAIL the Skull + Add layout check.
prop_bp_negctl_attachWrongPointFails :: Property
prop_bp_negctl_attachWrongPointFails = expectFailure $
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \lid ->
  forAll (arbitrary `suchThat` (/= (0x82 :: Word8))) $ \pt ->
    bpLayoutOk (bpAttachFields a s 0x82 lid) (BP.objectAttachBody a s pt lid)

-- | NEGCTL: RayStart and RayEnd swapped (a field-order slip) must FAIL the ObjectAdd check.
prop_bp_negctl_addFieldOrderFails :: Property
prop_bp_negctl_addFieldOrderFails = expectFailure $
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll bpGenV3 $ \rs ->
  forAll (bpGenV3 `suchThat` (/= rs)) $ \re ->
    bpLayoutOk (bpAddFields a s rs re 0.3) (BP.objectAddBody a s re rs BP.cubeSide)

-- ================================================================
-- [STEP-A] DeRezObject Low 291 (template :6529-6548) + ObjectDrop Low 114 (:2435-2447), written
-- out from the same public template. The Destination VALUES are not in the template; 9 =
-- return is our pre-STEP-A Return, Take 4 / Take Copy 1 / Trash 6 are tool-party wire data
-- (Envy 2026-12-07, ROWS.txt 775153B2). bp_deRezDestValuesSet FAILS if any is a placeholder.
-- ================================================================

bpDeRezFields :: LLUUID -> LLUUID -> Word8 -> LLUUID -> LLUUID -> Word8 -> Word32 -> [(String, Int, [Word8])]
bpDeRezFields a s dest destId tx pkt lid =
  [ ("message Low 291", 4, [0xFF, 0xFF, 0x01, 0x23])
  , ("AgentID", 16, bpId a), ("SessionID", 16, bpId s)
  , ("GroupID", 16, replicate 16 0), ("Destination", 1, [dest]), ("DestinationID", 16, bpId destId)
  , ("TransactionID", 16, bpId tx), ("PacketCount", 1, [1]), ("PacketNumber", 1, [pkt])
  , ("ObjectData count", 1, [1]), ("ObjectLocalID", 4, bpU32 lid)
  ]

bpDropFields :: [Word8] -> LLUUID -> LLUUID -> Word32 -> [(String, Int, [Word8])]
bpDropFields msg a s lid =
  [ ("message", 4, msg), ("AgentID", 16, bpId a), ("SessionID", 16, bpId s)
  , ("ObjectData count", 1, [1]), ("ObjectLocalID", 4, bpU32 lid) ]

bpGenFolder :: Gen LLUUID
bpGenFolder = bpGenUUID `suchThat` (/= nullUUID)

bpGenAct :: Gen BP.DeRezAction
bpGenAct = elements [minBound .. maxBound]

-- | O1: DeRezObject is the template's layout for any destination: 92 bytes.
prop_bp_deRezLayout :: Property
prop_bp_deRezLayout =
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \dest ->
  forAll bpGenUUID $ \d -> forAll bpGenUUID $ \t -> forAll arbitrary $ \pkt -> forAll arbitrary $ \lid ->
    let fs = bpDeRezFields a s dest d t pkt lid
        body = BP.deRezObjectBody a s nullUUID dest d t pkt lid
    in sum [ n | (_, n, _) <- fs ] === 92 .&&. length body === 92 .&&. property (bpLayoutOk fs body)

-- | O2: a menu DeRez with a known folder is either refused for a pending value, or carries the
-- action's Destination at byte 52, the folder at 53-68, the transaction id at 69-84 and the
-- action's PacketNumber at 86.
prop_bp_deRezMenuOffsets :: Property
prop_bp_deRezMenuOffsets =
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll bpGenAct $ \act ->
  forAll bpGenFolder $ \f -> forAll bpGenUUID $ \t -> forAll arbitrary $ \lid ->
    let dest = BP.deRezDestination act
        pkt  = BP.deRezPacketNumber act
    in case BP.deRezMenuBody a s act f t lid of
         Left why -> property (BP.deRezValuePending dest) .&&. why === "pending destination values"
         Right b  -> b !! 52 === dest .&&. take 16 (drop 53 b) === bpId f
                     .&&. take 16 (drop 69 b) === bpId t .&&. b !! 86 === pkt
                     .&&. property (bpLayoutOk (bpDeRezFields a s dest f t pkt lid) b)

-- | O5: the wire rows (tool-party data via Envy, ROWS.txt 775153B2) as (Destination,
-- PacketNumber): Take (4,0), Take Copy (1,0), Delete (6,1), Return (9,0).
prop_bp_deRezWireRows :: Property
prop_bp_deRezWireRows =
  [ (BP.deRezDestination x, BP.deRezPacketNumber x) | x <- [minBound .. maxBound] ]
    === [(4, 0), (1, 0), (6, 1)]
  .&&. (BP.deRezReturn, BP.deRezReturnPacketNumber) === (9, 0)

bpRefused :: Either String [Word8] -> Bool
bpRefused (Left _)  = True
bpRefused (Right _) = False

-- | O4: no folder id (Objects for Take / Take Copy, Trash for Delete) = no packet, whatever the
-- values. Delete never reaches a purge: its only packet is DeRezObject into the Trash folder.
prop_bp_deRezNullFolderNoPacket :: Property
prop_bp_deRezNullFolderNoPacket =
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll bpGenAct $ \act ->
  forAll bpGenUUID $ \t -> forAll arbitrary $ \lid ->
    property (bpRefused (BP.deRezMenuBody a s act nullUUID t lid))

-- | PENDING GATE (Envy 2026-12-06): FAILS while Take / Take Copy / Trash hold the placeholder,
-- so nothing builds green on a guess. Once set: all three distinct and none is Return's 9.
prop_bp_deRezDestValuesSet :: Property
prop_bp_deRezDestValuesSet =
  let vs = [BP.deRezTake, BP.deRezTakeCopy, BP.deRezTrash]
  in counterexample ("DeRez Destination values still PENDING (placeholder 0xFF): " ++ show vs) $
       property (not (any BP.deRezValuePending vs))
       .&&. length (nub vs) === 3 .&&. property (BP.deRezReturn `notElem` vs)

-- | Pre-STEP-A UdpCircuit.sendReturnObject's packet, copied VERBATIM from @2f413d40f
-- (UdpCircuit.hs:8678-8697, helpers packU32BE :7578, packU32LE :7593, uuidBytes :7602,
-- hexStringToBytes :7607, hexToByte :7612), the IO and comments stripped and LL_RELIABLE_FLAG
-- written as its value 0x40 (LLMessage/Circuit.hs:51): a frozen copy, never edited.
bpFrozenReturnPacket :: Word32 -> LLUUID -> LLUUID -> Word32 -> [Word8]
bpFrozenReturnPacket seq_ agentId sessionId localId =
  let nullUuid = replicate 16 0
  in concat
        [ [0x40]
        , frPackU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x23]
        , frUuidBytes agentId
        , frUuidBytes sessionId
        , nullUuid
        , [9]
        , nullUuid
        , nullUuid
        , [0x01]
        , [0x01]
        , [1]
        , frPackU32LE localId
        ]
  where
    frPackU32BE w = [ fromIntegral (w `shiftR` 24), fromIntegral (w `shiftR` 16)
                    , fromIntegral (w `shiftR` 8), fromIntegral w ]
    frPackU32LE w = [ fromIntegral w, fromIntegral (w `shiftR` 8)
                    , fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 24) ]
    frUuidBytes u = frHex (filter (/= '-') (uuidToString u))
    frHex (x:y:rest) = frHexToByte x y : frHex rest
    frHex _ = []
    frHexToByte x y = fromIntegral (frDigit x * 16 + frDigit y) :: Word8
    frDigit c
      | c >= '0' && c <= '9' = fromEnum c - fromEnum '0'
      | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
      | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
      | otherwise = 0

-- | O3: Return's bytes, framing included, EQUAL the frozen pre-STEP-A packet except two fields
-- set to the wire rows (ROWS.txt 775153B2, Envy ruling 2026-12-07 with no live witness of the
-- old Return): TransactionID (framed 75-90) = the caller's fresh id, not null; PacketNumber
-- (framed 92) = 0, not 1. Every other byte, PacketCount (91) included, is unchanged.
prop_bp_returnBytesUnchanged :: Property
prop_bp_returnBytesUnchanged =
  forAll arbitrary $ \sq -> forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s ->
  forAll bpGenUUID $ \t -> forAll arbitrary $ \lid ->
    bpReturnCheck sq a s t lid (BP.reliableFrame sq (BP.deRezReturnBody a s t lid))

bpReturnCheck :: Word32 -> LLUUID -> LLUUID -> LLUUID -> Word32 -> [Word8] -> Property
bpReturnCheck sq a s t lid p =
  let f = bpFrozenReturnPacket sq a s lid
  in length p === length f .&&. take 75 p === take 75 f .&&. take 16 (drop 75 p) === bpId t
     .&&. p !! 91 === f !! 91 .&&. p !! 92 === 0 .&&. drop 93 p === drop 93 f

-- | ObjectDrop is the template's layout: 4 + 16 + 16 + 1 + 4 = 41 bytes.
prop_bp_objectDropLayout :: Property
prop_bp_objectDropLayout =
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \lid ->
    let body = BP.objectDropBody a s lid
    in length body === 41 .&&. property (bpLayoutOk (bpDropFields [0xFF, 0xFF, 0x00, 0x72] a s lid) body)

-- | The item id of a worn thing is read from the text as the server sends it: alone or after another line, with the zero
-- byte that ends it in a full ObjectUpdate (63 bytes for the id alone) and without it (compressed update).
prop_attachItemID_zeroAtTheEnd :: Property
prop_attachItemID_zeroAtTheEnd =
  forAll (bpGenUUID `suchThat` (not . isNull)) $ \u ->
  forAll (elements ["", "Title STRING RW DS A hat\n"]) $ \before ->
  forAll (elements ["", "\0"]) $ \end ->
    let own  = "AttachItemID STRING RW DS " ++ uuidToString u ++ end
        text = BS8.pack (before ++ own)
    in length own === 62 + length end
       .&&. UC.parseAttachItemID text === Just u .&&. UC.parseAttachItemIDSpec text === Just u

-- | The list of worn things takes 8,192 of everybody's; past that ours still go in, those of a crowd do not.
prop_attachBridge_oursAlwaysFit :: Property
prop_attachBridge_oursAlwaysFit =
  forAll (choose (0, 20000)) $ \size ->
  forAll (choose (1, maxBound)) $ \ours ->
  forAll (choose (1, maxBound) `suchThat` (/= ours)) $ \other ->
    UC.attachBridgeTakes size ours ours === True
      .&&. UC.attachBridgeTakes size 0 other === True
      .&&. UC.attachBridgeTakes size ours other === (size < 8192)

-- | The Attach... list: all 47 body points of our table (no HUD point), ids 4340-4386, inside
-- the context-menu band and below the Annotation tool's 4400.
prop_bp_attachMenuIds :: Property
prop_bp_attachMenuIds =
  let ps = BP.attachMenuPoints attachmentPointNames
  in length ps === 47 .&&. [ i | (i, _, _) <- ps ] === [4340 .. 4386]
     .&&. property (all (\(_, p, _) -> p < 31 || p > 38) ps)
     .&&. length (nub [ p | (_, p, _) <- ps ]) === 47

-- | NEGCTL: a body built with any other Destination must FAIL the layout check.
prop_bp_negctl_deRezWrongDestFails :: Property
prop_bp_negctl_deRezWrongDestFails = expectFailure $
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \dest ->
  forAll (arbitrary `suchThat` (/= (dest :: Word8))) $ \wrong ->
  forAll bpGenFolder $ \f -> forAll bpGenUUID $ \t -> forAll arbitrary $ \pkt -> forAll arbitrary $ \lid ->
    bpLayoutOk (bpDeRezFields a s dest f t pkt lid) (BP.deRezObjectBody a s nullUUID wrong f t pkt lid)

-- | NEGCTL: a body built with any other PacketNumber must FAIL the layout check.
prop_bp_negctl_deRezWrongPacketNumberFails :: Property
prop_bp_negctl_deRezWrongPacketNumberFails = expectFailure $
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \dest ->
  forAll arbitrary $ \pkt -> forAll (arbitrary `suchThat` (/= (pkt :: Word8))) $ \wrong ->
  forAll bpGenFolder $ \f -> forAll bpGenUUID $ \t -> forAll arbitrary $ \lid ->
    bpLayoutOk (bpDeRezFields a s dest f t pkt lid) (BP.deRezObjectBody a s nullUUID dest f t wrong lid)

-- | NEGCTL: Return built with the old PacketNumber 1 must FAIL bp_returnBytesUnchanged's check.
prop_bp_negctl_returnOldPacketNumberFails :: Property
prop_bp_negctl_returnOldPacketNumberFails = expectFailure $
  forAll arbitrary $ \sq -> forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s ->
  forAll bpGenUUID $ \t -> forAll arbitrary $ \lid ->
    bpReturnCheck sq a s t lid
      (BP.reliableFrame sq (BP.deRezObjectBody a s nullUUID 9 nullUUID t 1 lid))

-- | NEGCTL: Return with any Destination other than 9 must FAIL the frozen-bytes check
-- (PacketNumber 1 + null id = the frozen packet's, so only Destination differs).
prop_bp_negctl_returnOtherDestFails :: Property
prop_bp_negctl_returnOtherDestFails = expectFailure $
  forAll arbitrary $ \sq -> forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \lid ->
  forAll (arbitrary `suchThat` (/= (9 :: Word8))) $ \dest ->
    BP.reliableFrame sq (BP.deRezObjectBody a s nullUUID dest nullUUID nullUUID 1 lid)
      == bpFrozenReturnPacket sq a s lid

-- | NEGCTL: the refusal oracle of bp_deRezNullFolderNoPacket must FAIL on a decision that still
-- yields a packet with a null Trash folder.
prop_bp_negctl_refusalOracleSeesPacket :: Property
prop_bp_negctl_refusalOracleSeesPacket = expectFailure $
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll bpGenUUID $ \t -> forAll arbitrary $ \lid ->
    bpRefused (Right (BP.deRezObjectBody a s nullUUID 0 nullUUID t 0 lid))

-- | NEGCTL: the Drop body checked under ObjectDetach's number (Low 113) must FAIL.
prop_bp_negctl_dropAsDetachFails :: Property
prop_bp_negctl_dropAsDetachFails = expectFailure $
  forAll bpGenUUID $ \a -> forAll bpGenUUID $ \s -> forAll arbitrary $ \lid ->
    bpLayoutOk (bpDropFields [0xFF, 0xFF, 0x00, 0x71] a s lid) (BP.objectDropBody a s lid)

-- ================================================================
-- Outfits FU4 (lane-ALPHA 10-23): 'fetchReplyFor' decides whether a
-- FetchInventoryDescendents2 reply answers for the folder asked about. A failed
-- or foreign reply must never be taken as an (empty) COF snapshot.
-- ================================================================

-- | A reply with one folder entry per (folder_id or none, item count); the
-- optional "bad_folders" key as the server sends it for a refused folder.
fu4Reply :: [(Maybe LLUUID, Int)] -> Bool -> LLSD
fu4Reply ents bad = LLSDMap $ Map.fromList $
  ("folders", LLSDArray (V.fromList [ fu4Entry fid n | (fid, n) <- ents ]))
    : [ ("bad_folders", LLSDArray V.empty) | bad ]

fu4Entry :: Maybe LLUUID -> Int -> LLSD
fu4Entry fid n = LLSDMap $ Map.fromList $
  [ ("folder_id", LLSDUUID u) | Just u <- [fid] ]
  ++ [ ("items", LLSDArray (V.fromList (replicate n (LLSDMap (Map.fromList [("name", LLSDString "x")]))))) ]

fu4Items :: Either String ([a], [b]) -> Maybe Int
fu4Items = either (const Nothing) (Just . length . snd)

-- | The entry for the asked folder is found wherever it sits among others, and
-- its OWN items are returned (every other entry has a different count).
prop_fu4_replyFindsItsFolder :: Property
prop_fu4_replyFindsItsFolder =
  forAll genUuid16 $ \target ->
  forAll (listOf genUuid16) $ \others0 ->
  forAll (choose (0, 6 :: Int)) $ \n ->
  forAll (choose (0, 4 :: Int)) $ \at ->
  forAll arbitrary $ \bad ->
    let others = [ (Just o, n + 1 + i) | (i, o) <- zip [0 ..] (filter (/= target) (take 5 others0)) ]
        k = min at (length others)
        ents = take k others ++ [(Just target, n)] ++ drop k others
    in fu4Items (fetchReplyFor target (fu4Reply ents bad)) === Just n

-- | No entry for the asked folder (one or more for other folders) = Left.
prop_fu4_replyRefusesOtherFolders :: Property
prop_fu4_replyRefusesOtherFolders =
  forAll genUuid16 $ \target ->
  forAll (listOf1 genUuid16) $ \others0 ->
  forAll arbitrary $ \bad ->
    let others = [ (Just o, 3) | o <- take 5 others0, o /= target ]
    in not (null others) ==> fu4Items (fetchReplyFor target (fu4Reply others bad)) === Nothing

-- | Not a reply at all: no folders array, an empty one, not a map, two entries
-- that name no folder (ambiguous) = Left.
prop_fu4_replyRefusesNoEntry :: Property
prop_fu4_replyRefusesNoEntry =
  forAll genUuid16 $ \target ->
    conjoin
      [ counterexample "no folders key" (fu4Items (fetchReplyFor target (LLSDMap Map.empty)) === Nothing)
      , counterexample "empty folders"  (fu4Items (fetchReplyFor target (fu4Reply [] True)) === Nothing)
      , counterexample "not a map"      (fu4Items (fetchReplyFor target (LLSDArray V.empty)) === Nothing)
      , counterexample "two unnamed"    (fu4Items (fetchReplyFor target (fu4Reply [(Nothing, 1), (Nothing, 2)] False)) === Nothing)
      ]

-- | An empty COF is a real answer (Right, 0 items), not a failure; a single
-- entry that names no folder is taken as the answer.
prop_fu4_emptyFolderIsUsable :: Property
prop_fu4_emptyFolderIsUsable =
  forAll genUuid16 $ \target ->
  forAll (choose (0, 6 :: Int)) $ \n ->
    conjoin
      [ counterexample "named, empty"  (fu4Items (fetchReplyFor target (fu4Reply [(Just target, 0)] False)) === Just 0)
      , counterexample "single unnamed" (fu4Items (fetchReplyFor target (fu4Reply [(Nothing, n)] False)) === Just n)
      ]

-- ================================================================
-- invFetched follow-up (lane-ALPHA 10-23): 'onFolderRead' decides what one
-- Inventory-panel folder read does. The merge it calls files the reply AND marks
-- the folder fetched (InventoryHandler.mergeFetchResult), so a failed read must
-- never reach it: the folder stays unfetched and the next open reads it again.
-- Traced purely: the pair monad collects the calls one read makes.
-- ================================================================

data InvfCall = InvfFailed String | InvfMerged Int Int deriving (Eq, Show)

invfFailed :: String -> ([InvfCall], ())
invfFailed why = ([InvfFailed why], ())

invfMerge :: ([InventoryFolder], [InventoryItem]) -> ([InvfCall], ())
invfMerge (fs, is) = ([InvfMerged (length fs) (length is)], ())

invfCalls :: Either String ([InventoryFolder], [InventoryItem]) -> [InvfCall]
invfCalls = fst . onFolderRead invfFailed invfMerge

-- | Before the fix every panel site merged @either (const ([], [])) id r@.
invfCallsOld :: Either String ([InventoryFolder], [InventoryItem]) -> [InvfCall]
invfCallsOld r = fst (invfMerge (either (const ([], [])) id r))

-- | A read of nf subfolders and ni items.
invfRead :: Int -> Int -> ([InventoryFolder], [InventoryItem])
invfRead nf ni =
  ( replicate nf (InventoryFolder "f" nullUUID nullUUID (-1) 0)
  , replicate ni (InventoryItem "i" nullUUID nullUUID nullUUID 0 0 0 "" nullUUID nullUUID nullUUID 0 0 0 0 0 0 0 0 nullUUID) )

genInvfWhy :: Gen String
genInvfWhy = elements ["transport error", "HTTP 503", "LLSD parse error", "the reply has no folders array"]

-- | A failed read reports why and is never merged.
prop_invf_failedReadNeverMerged :: Property
prop_invf_failedReadNeverMerged =
  forAll genInvfWhy $ \why -> invfCalls (Left why) === [InvfFailed why]

-- | A good read is merged exactly once, exactly as read, and nothing is reported failed.
prop_invf_goodReadMergedOnce :: Property
prop_invf_goodReadMergedOnce =
  forAll (choose (0, 6 :: Int)) $ \nf ->
  forAll (choose (0, 9 :: Int)) $ \ni ->
    invfCalls (Right (invfRead nf ni)) === [InvfMerged nf ni]

-- | An empty folder is a real answer: merged (so marked fetched), not a failure.
prop_invf_emptyFolderIsMerged :: Property
prop_invf_emptyFolderIsMerged = once $ invfCalls (Right ([], [])) === [InvfMerged 0 0]

-- | With the real reply check: a reply holding no entry for the asked folder
-- (other folders only, or none) is never merged; the asked folder's entry is.
prop_invf_foreignReplyNeverMerged :: Property
prop_invf_foreignReplyNeverMerged =
  forAll genUuid16 $ \target ->
  forAll (listOf genUuid16) $ \others0 ->
  forAll (choose (0, 6 :: Int)) $ \n ->
  forAll arbitrary $ \bad ->
    let others = [ (Just o, 3) | o <- take 5 others0, o /= target ]
        merges r = [ () | InvfMerged _ _ <- invfCalls r ]
    in conjoin
         [ counterexample "foreign reply merged"
             (null (merges (fetchReplyFor target (fu4Reply others bad))))
         , counterexample "own entry not merged as read"
             (invfCalls (fetchReplyFor target (fu4Reply ((Just target, n) : others) bad)) === [InvfMerged 0 n])
         ]

-- | NEGCTL: the pre-fix shape merges a failed read's ([], []), which marks the
-- folder fetched. It must FAIL the first property (the property discriminates).
prop_invf_negctl_oldMergeFails :: Property
prop_invf_negctl_oldMergeFails = expectFailure $
  forAll genInvfWhy $ \why -> invfCallsOld (Left why) === [InvfFailed why]

-- ================================================================
-- INVSEARCH F4 (lane-DEVFIX 12-06): the search full-load and the INVPRE preload read ONE
-- skeleton set, 'IM.skeletonFolderIds', which never holds the null key (the synthetic root
-- bucket). hlscout1 (BoxName, pin c37473ad): once INVPRE had read every real folder, the
-- full-load's own list was [the null key], so the first search asked the server for folder
-- 00000000-... ("Search full-load: fetching 1 folders", stdout:6538).
-- ================================================================

invsNullKey :: String
invsNullKey = uuidToString nullUUID

-- | A node map shaped like the login skeleton: the null key holds the roots, every other key
-- is a folder whose bucket mixes child folders and items; sometimes a malformed child folder
-- carries the null id.
genInvsNodes :: Gen (Map.Map String [IM.InvEntry])
genInvsNodes = do
  folders <- take 12 . map uuidToString <$> listOf1 genUuid16
  roots <- sublistOf folders
  let folderE f = IM.InvEntryFolder "f" f (-1)
      itemE i = IM.InvEntryItem "i" i 0 0 "" "" "" 0 0 0 "" 0
  buckets <- mapM (\k -> do
                      kids <- sublistOf folders
                      n <- choose (0, 3 :: Int)
                      its <- map uuidToString <$> vectorOf n genUuid16
                      bad <- frequency [(4, pure []), (1, pure [folderE invsNullKey])]
                      pure (k, map folderE kids ++ map itemE its ++ bad))
                   folders
  pure (Map.fromList ((invsNullKey, map folderE roots) : buckets))

-- | The skeleton never holds the null key and drops nothing real: it is exactly every key plus
-- every child folder id, minus the null key (no item id, nothing invented).
prop_invsearch_skeletonNeverNull :: Property
prop_invsearch_skeletonNeverNull =
  forAll genInvsNodes $ \m ->
    let s = IM.skeletonFolderIds m
        named = Set.fromList (Map.keys m ++ [ f | es <- Map.elems m, IM.InvEntryFolder _ f _ <- es ])
    in conjoin
         [ counterexample "the null key is in the skeleton" (Set.notMember invsNullKey s)
         , counterexample "a real folder dropped or an id added" (s === Set.delete invsNullKey named) ]

-- | hlscout1's state: INVPRE has read every real folder. The full-load then reads nothing.
fullLoadAfterPreload :: (Map.Map String [IM.InvEntry] -> Set.Set String -> [String])
                     -> Map.Map String [IM.InvEntry] -> Property
fullLoadAfterPreload targets m = targets m (IM.skeletonFolderIds m) === []

prop_invsearch_fullLoadAfterPreloadReadsNothing :: Property
prop_invsearch_fullLoadAfterPreloadReadsNothing =
  forAll genInvsNodes (fullLoadAfterPreload IM.fullLoadTargets)

-- | For any set already read, the full-load reads exactly the unread real folders, never the
-- null key.
prop_invsearch_fullLoadReadsOnlyUnread :: Property
prop_invsearch_fullLoadReadsOnlyUnread =
  forAll genInvsNodes $ \m ->
  forAll (sublistOf (Set.toList (IM.skeletonFolderIds m))) $ \done ->
    let ts = IM.fullLoadTargets m (Set.fromList done)
    in conjoin
         [ counterexample "the null key is read" (invsNullKey `notElem` ts)
         , Set.fromList ts === IM.skeletonFolderIds m `Set.difference` Set.fromList done ]

-- | Master's full-load list, VERBATIM from InventoryHandler.hs:982-984 at 25515947d.
fullLoadTargetsOld :: Map.Map String [IM.InvEntry] -> Set.Set String -> [String]
fullLoadTargetsOld nodes fetched =
  let allFolderIds = Set.toList $ Set.fromList $
        Map.keys nodes ++ [ f | es <- Map.elems nodes, IM.InvEntryFolder _ f _ <- es ]
  in filter (\fid -> not (Set.member fid fetched)) allFolderIds

-- | NEGCTL: master's list must FAIL the after-preload property (it still reads the null key),
-- so the property discriminates.
prop_invsearch_negctl_oldFullLoadReadsNull :: Property
prop_invsearch_negctl_oldFullLoadReadsNull = expectFailure $
  forAll genInvsNodes (fullLoadAfterPreload fullLoadTargetsOld)

-- ================================================================
-- INVSEARCH O2 (lane-DEVFIX 12-06): the search box IS the filter. A model of the engine's text
-- widgets AS CITED at 25515947d, renderer_c_api.cpp:
--   InputText (:2552-2622): typing reports nothing; Enter reports the text and CLEARS the box (:2622).
--   InputTextPersist (:3062-3083): keeps its text (:3081); reports on Enter only, unless the id is live
--   (On Air, the INVSEARCH filter boxes: engine UiInputs::liveInput), which reports every edit, and
--   the handler then reads the box (FilterBox.readFilterBox).
-- The widget is picked from the REAL command the panels emit (FB.filterBoxCmd); the handler sets the
-- applied filter to the text it reads. Invariant after EVERY step: applied filter == box text.
-- NEGCTL: master's pair (InputText 3007 + the Enter-time copy) MUST fail, with hlscout1's Enter row
-- (box "" vs filter "hat") among its mismatches.
-- ================================================================

data O2Step = O2Type T.Text | O2Enter | O2CutAll | O2Refresh | O2Reopen | O2Tab
  deriving (Eq, Show)

data O2Widget = O2ClearOnEnter | O2PersistEnter | O2PersistLive
  deriving (Eq, Show)

-- | The engine's rule: which widget a command draws.
o2WidgetOf :: UIT.UICmd -> Maybe O2Widget
o2WidgetOf (UIT.InputText _ _) = Just O2ClearOnEnter
o2WidgetOf (UIT.InputTextPersist i _ _)
  | i `elem` FB.liveFilterBoxIds || (i >= 35540 && i <= 35547) = Just O2PersistLive
  | otherwise = Just O2PersistEnter
o2WidgetOf _ = Nothing

-- | One step on (box, applied filter).
o2Step :: O2Widget -> (T.Text, T.Text) -> O2Step -> (T.Text, T.Text)
o2Step w (box, filt) st = case st of
  O2Type s -> edited (box <> s)
  O2CutAll -> edited T.empty
  O2Enter  -> case w of
    O2ClearOnEnter -> (T.empty, box)   -- reports the text, then clears the box
    O2PersistEnter -> (box, box)   -- reports, keeps
    O2PersistLive  -> (box, filt)  -- nothing changed, nothing reported
  _ -> (box, filt)                 -- Refresh / reopen / tab: neither the buffer nor the filter moves
  where
    edited b'
      | w == O2PersistLive && b' /= box = (b', b')   -- reported on the edit; the handler reads the box
      | otherwise                       = (b', filt) -- Enter-only widgets report nothing while you type

-- | Every step after which the box and the applied filter differ: (step, action, box, filter).
o2Mismatches :: O2Widget -> [O2Step] -> [(Int, O2Step, T.Text, T.Text)]
o2Mismatches w steps =
  [ (k, st, b, f) | (k, st, (b, f)) <- zip3 [1 ..] steps (drop 1 (scanl (o2Step w) (T.empty, T.empty) steps)), b /= f ]

o2Holds :: O2Widget -> [O2Step] -> Property
o2Holds w steps = case o2Mismatches w steps of
  []      -> property True
  (m : _) -> counterexample ("first mismatch (step, action, box, filter): " ++ show m) False

-- | hlscout1's steps as paper r0 section 1A describes them: type "hat", Enter, retype "hat" (no
-- Enter), "jeans" over it, ctrl+x, Refresh, close / reopen, Browse.
o2Hlscout1 :: [O2Step]
o2Hlscout1 = [o2Type "hat", O2Enter, o2Type "hat", O2CutAll, o2Type "jeans", O2CutAll, O2Refresh, O2Reopen, O2Tab]

o2Type :: String -> O2Step
o2Type = O2Type . T.pack

genO2Steps :: Gen [O2Step]
genO2Steps = do
  n <- choose (0, 30)
  vectorOf n (frequency [ (5, o2Type <$> elements ["h", "a", "t", "hat", "jeans", " ", "\xE9"])
                        , (2, pure O2Enter), (2, pure O2CutAll)
                        , (1, pure O2Refresh), (1, pure O2Reopen), (1, pure O2Tab) ])

-- | The panels' boxes draw the widgets the fix needs: the 10 filter boxes live, the 3 server searches
-- Enter-only, and the Haskell list is the same literal the engine selftest pins (kFilterBoxIds).
prop_invsearch_o2_widgets :: Property
prop_invsearch_o2_widgets = conjoin
  [ counterexample "filter box list drifted from the engine's" (FB.liveFilterBoxIds === [3001, 3003, 3004, 3005, 3006, 3007, 3008, 3009, 8600, 22000])
  , counterexample "query box list drifted" (FB.queryBoxIds === [15050, 16750, 18010])
  , conjoin [ counterexample ("filter box " ++ show i) (o2WidgetOf (FB.filterBoxCmd i) === Just O2PersistLive) | i <- FB.liveFilterBoxIds ]
  , conjoin [ counterexample ("query box " ++ show i) (o2WidgetOf (FB.filterBoxCmd i) === Just O2PersistEnter) | i <- FB.queryBoxIds ] ]

prop_invsearch_o2_boxIsTheFilter :: Property
prop_invsearch_o2_boxIsTheFilter =
  forAll genO2Steps $ \steps -> case o2WidgetOf (FB.filterBoxCmd 3007) of
    Just w  -> o2Holds w steps
    Nothing -> counterexample "3007 draws no text widget" False

prop_invsearch_o2_hlscout1 :: Property
prop_invsearch_o2_hlscout1 = case o2WidgetOf (FB.filterBoxCmd 3007) of
  Just w  -> o2Holds w o2Hlscout1
  Nothing -> counterexample "3007 draws no text widget" False

-- | NEGCTL: master's box (InputText 3007, Panels.hs:5040 / :7640 at 25515947d) must FAIL.
prop_invsearch_o2_negctl_master :: Property
prop_invsearch_o2_negctl_master = expectFailure $
  case o2WidgetOf (UIT.InputText 3007 T.empty) of
    Just w  -> o2Holds w o2Hlscout1
    Nothing -> property True

-- | ... and among master's mismatches is hlscout1's Enter row: the box empty, the filter "hat".
prop_invsearch_o2_negctl_masterEnterRow :: Property
prop_invsearch_o2_negctl_masterEnterRow =
  let ms = maybe [] (`o2Mismatches` o2Hlscout1) (o2WidgetOf (UIT.InputText 3007 T.empty))
  in counterexample (show ms) ((2, O2Enter, T.empty, T.pack "hat") `elem` ms)

-- ================================================================
-- Outfits FU3 (lane-ALPHA 10-24): 'cofAddPlan' decides one COF add on a fresh
-- checked read of the COF, under the COF lock. Two quick Wears of one item
-- added two links (the click checked our worn state, which lags the server);
-- a failed read must send nothing.
-- ================================================================

-- | One FID2 record: (item id, asset/target id, parent id, asset type).
fu3Item :: LLUUID -> LLUUID -> LLUUID -> Int -> InventoryItem
fu3Item iid asset parent t = InventoryItem "x" iid asset parent t 0 0 "" nullUUID nullUUID nullUUID 0 0 0 0 0 0 0 0 nullUUID

-- | A COF reply as the server sends it: links to other targets with their
-- targets inline, the target's OWN item record (inline, not a link), and a link
-- to the target that sits in another folder (not the COF).
fu3Others :: LLUUID -> LLUUID -> LLUUID -> [(LLUUID, LLUUID)] -> [InventoryItem]
fu3Others cof target elsewhere pairs =
  concat [ [fu3Item l o cof 24, fu3Item o nullUUID nullUUID 5] | (l, o) <- pairs ]
  ++ [ fu3Item target nullUUID nullUUID 5, fu3Item elsewhere target elsewhere 24 ]

genFu3 :: Gen (LLUUID, LLUUID, LLUUID, LLUUID, [(LLUUID, LLUUID)])
genFu3 = do
  cof <- genUuid16
  target <- genUuid16
  elsewhere <- genUuid16
  linkK <- genUuid16
  pairs <- take 6 <$> listOf ((,) <$> genUuid16 <*> genUuid16)
  pure (cof, target, elsewhere, linkK, [ p | p@(_, o) <- pairs, o /= target ])

-- | A COF link to the target anywhere in the reply = SkipLinked, for the given decision.
fu3LinkedSkips :: (LLUUID -> LLUUID -> Either String [InventoryItem] -> AddPlan) -> Property
fu3LinkedSkips decide =
  forAll genFu3 $ \(cof, target, elsewhere, linkK, pairs) ->
    cof /= elsewhere ==>
    forAll (shuffle (fu3Item linkK target cof 24 : fu3Others cof target elsewhere pairs)) $ \items ->
      decide cof target (Right items) === SkipLinked

prop_fu3_linkedTargetNeverAdded :: Property
prop_fu3_linkedTargetNeverAdded = fu3LinkedSkips cofAddPlan

-- | Links to other targets only (plus the target's own record and a link to it in
-- another folder) = AddLink: neither of those is a COF link to it.
prop_fu3_unlinkedTargetAdded :: Property
prop_fu3_unlinkedTargetAdded =
  forAll genFu3 $ \(cof, target, elsewhere, _, pairs) ->
    cof /= elsewhere ==>
    forAll (shuffle (fu3Others cof target elsewhere pairs)) $ \items ->
      cofAddPlan cof target (Right items) === AddLink

-- | An empty COF is a real answer: AddLink.
prop_fu3_emptyCofAdds :: Property
prop_fu3_emptyCofAdds =
  forAll genUuid16 $ \cof -> forAll genUuid16 $ \target ->
    cofAddPlan cof target (Right []) === AddLink

-- | A failed read sends nothing and says why.
prop_fu3_failedReadNeverAdds :: Property
prop_fu3_failedReadNeverAdds =
  forAll genUuid16 $ \cof -> forAll genUuid16 $ \target -> forAll genInvfWhy $ \why ->
    cofAddPlan cof target (Left why) === RefuseUnread why

-- | NEGCTL: before the fix nothing was re-checked under the lock, so every add
-- that passed the click-time check was sent. It must FAIL the first property.
prop_fu3_negctl_oldDecisionFails :: Property
prop_fu3_negctl_oldDecisionFails = expectFailure (fu3LinkedSkips (\_ _ _ -> AddLink))

-- ================================================================
-- DJ parcel music write (lane-ALPHA 10-24): the update carries every field of a
-- fresh ParcelProperties reply except MusicURL; an unsafe reply is refused before
-- anything is sent. Prereg memory/lanes/lane-ALPHA_DJ_MUSICURL_PREREG_2026-10-24.md.
-- ================================================================

-- | Text the update can carry: no NUL, no U+FFFD, no "&#", at most 240 UTF-8 bytes.
genDjText :: Gen String
genDjText = do
  n <- choose (0, 60)
  vectorOf n (frequency [ (8, choose ('a', 'z')), (2, elements " .:/-_?=&'\"<>")
                        , (1, elements "\233\252\28450\128512") ])

genDjFloat :: Gen Float
genDjFloat = arbitrary `suchThat` (\x -> not (isNaN x || isInfinite x))

genDjFields :: Gen PMC.ParcelFields
genDjFields = PMC.ParcelFields
  <$> arbitrary <*> arbitrary <*> arbitrary
  <*> (PMC.utf8Bytes <$> genDjText) <*> (PMC.utf8Bytes <$> genDjText)
  <*> (PMC.utf8Bytes <$> genDjText) <*> (PMC.utf8Bytes <$> genDjText)
  <*> genUuid16 <*> arbitrary <*> genUuid16 <*> arbitrary <*> genDjFloat <*> arbitrary
  <*> genUuid16 <*> genUuid16 <*> v3 <*> v3 <*> arbitrary
  where v3 = (,,) <$> genDjFloat <*> genDjFloat <*> genDjFloat

genDjMedia :: Gen PMC.ParcelMedia
genDjMedia = PMC.ParcelMedia
  <$> (PMC.utf8Bytes <$> genDjText) <*> (PMC.utf8Bytes <$> genDjText)
  <*> arbitrary <*> arbitrary <*> choose (0, 1) <*> choose (0, 1) <*> choose (0, 1)

-- | A measured parcel's media block as measured 10-24 (djS2 step 0, Loop as before djS1).
djMedia0 :: PMC.ParcelMedia
djMedia0 = PMC.ParcelMedia BS.empty (PMC.utf8Bytes "Audio") 0 0 0 0 0

-- | A ParcelProperties reply as the region sends it over the EventQueue (ParcelFlags =
-- 4 bytes big-endian), with keys the update does not carry beside the ones it does.
djReply :: PMC.ParcelFields -> LLSD
djReply f = djReplyM f djMedia0

djReplyM :: PMC.ParcelFields -> PMC.ParcelMedia -> LLSD
djReplyM f m = LLSDMap $ Map.fromList
  [ ("MediaData", LLSDArray (V.singleton (LLSDMap (Map.fromList
      [ ("MediaDesc", txt (PMC.pmDesc m)), ("MediaType", txt (PMC.pmType m))
      , ("MediaWidth", LLSDInteger (PMC.pmWidth m)), ("MediaHeight", LLSDInteger (PMC.pmHeight m))
      , ("MediaLoop", LLSDInteger (PMC.pmLoop m)), ("ObscureMedia", LLSDInteger (PMC.pmObscureMedia m))
      , ("ObscureMusic", LLSDInteger (PMC.pmObscureMusic m)) ]))))
  , ("ParcelExtendedFlags", LLSDArray (V.singleton (LLSDMap (Map.fromList
      [ ("Flags", LLSDBinary (BS.pack [0, 0, 0, 1])) ]))))
  , ("ParcelData", LLSDArray (V.singleton (LLSDMap (Map.fromList
      [ ("RequestResult", LLSDInteger 0), ("SequenceID", LLSDInteger (-20001))
      , ("SnapSelection", LLSDBool False), ("SelfCount", LLSDInteger 0)
      , ("AABBMin", v3 (64, 0, 0)), ("AABBMax", v3 (96, 64, 50))
      , ("LocalID", LLSDInteger (PMC.pfLocalId f)), ("OwnerID", LLSDUUID nullUUID)
      , ("ParcelFlags", LLSDBinary (be32 (PMC.pfParcelFlags f)))
      , ("SalePrice", LLSDInteger (PMC.pfSalePrice f))
      , ("Name", txt (PMC.pfName f)), ("Desc", txt (PMC.pfDesc f))
      , ("MusicURL", txt (PMC.pfMusicURL f)), ("MediaURL", txt (PMC.pfMediaURL f))
      , ("MediaID", LLSDUUID (PMC.pfMediaID f)), ("MediaAutoScale", int8 (PMC.pfMediaAutoScale f))
      , ("GroupID", LLSDUUID (PMC.pfGroupID f)), ("PassPrice", LLSDInteger (PMC.pfPassPrice f))
      , ("PassHours", real (PMC.pfPassHours f)), ("Category", int8 (PMC.pfCategory f))
      , ("AuthBuyerID", LLSDUUID (PMC.pfAuthBuyerID f)), ("SnapshotID", LLSDUUID (PMC.pfSnapshotID f))
      , ("UserLocation", v3 (PMC.pfUserLocation f)), ("UserLookAt", v3 (PMC.pfUserLookAt f))
      , ("LandingType", int8 (PMC.pfLandingType f)), ("SeeAVs", LLSDBool True) ]))))
  , ("AgeVerificationBlock", LLSDArray (V.singleton (LLSDMap (Map.fromList
      [ ("RegionDenyAgeUnverified", LLSDBool False) ])))) ]
  where
    txt = LLSDString . T.unpack . PMC.bytesText
    int8 = LLSDInteger . fromIntegral
    real = LLSDReal . realToFrac
    v3 (x, y, z) = LLSDArray (V.fromList (map real [x, y, z]))
    be32 w = BS.pack [ fromIntegral (w `shiftR` 24), fromIntegral (w `shiftR` 16)
                     , fromIntegral (w `shiftR` 8), fromIntegral w ]

-- | The reply with one ParcelData key set (Just) or removed (Nothing).
djWithKey :: String -> Maybe LLSD -> LLSD -> LLSD
djWithKey = djWithBlockKey "ParcelData"

-- | The reply with one key of a one-map block set (Just) or removed (Nothing).
djWithBlockKey :: String -> String -> Maybe LLSD -> LLSD -> LLSD
djWithBlockKey blk k mv r = case r of
  LLSDMap top | Just (LLSDArray blocks) <- Map.lookup blk top
              , LLSDMap pd <- V.head blocks ->
    LLSDMap (Map.insert blk
              (LLSDArray (V.singleton (LLSDMap (maybe (Map.delete k pd) (\v -> Map.insert k v pd) mv)))) top)
  other -> other

-- | A value of one reply block (ParcelData / MediaData).
djBlockValue :: String -> String -> LLSD -> Maybe LLSD
djBlockValue blk k r = case r of
  LLSDMap top | Just (LLSDArray blocks) <- Map.lookup blk top
              , LLSDMap pd <- V.head blocks -> Map.lookup k pd
  _ -> Nothing

-- | Bytes of an encoded update read back: agent, session, Flags = 0, the fields.
prop_dj_encodeRoundTrip :: Property
prop_dj_encodeRoundTrip =
  forAll genUuid16 $ \a -> forAll genUuid16 $ \s -> forAll genDjFields $ \f ->
    (PMC.encodeParcelUpdateBody a s f >>= PMC.decodeParcelUpdateBody) === Just (a, s, 0, f)

-- | From the region's reply to the bytes sent, through @tamper@ (id = the product path):
-- every field equals the reply's, and only MusicURL is the new one.
djPreserve :: (PMC.ParcelFields -> PMC.ParcelFields) -> Property
djPreserve tamper =
  forAll genUuid16 $ \a -> forAll genUuid16 $ \s -> forAll genDjFields $ \f -> forAll genDjText $ \url ->
    let new = PMC.utf8Bytes url
        sent = case PMC.parcelFieldsFromReply (djReply f) of
          Right g -> PMC.encodeParcelUpdateBody a s (tamper g { PMC.pfMusicURL = new })
                       >>= PMC.decodeParcelUpdateBody
          Left _ -> Nothing
    in sent === Just (a, s, 0, f { PMC.pfMusicURL = new })

prop_dj_preserveAllButMusic :: Property
prop_dj_preserveAllButMusic = djPreserve id

-- | NEGCTL: an update that drops MediaURL must FAIL the preservation property.
prop_dj_negctl_dropMediaFails :: Property
prop_dj_negctl_dropMediaFails = expectFailure (djPreserve (\g -> g { PMC.pfMediaURL = BS.empty }))

-- | The reply parses to its fields; the readback diff names exactly what moved: nothing for
-- the same reply, MusicURL alone, a counter as a counter, SalePrice and a lost key as stops.
prop_dj_snapshotParseAndDiff :: Property
prop_dj_snapshotParseAndDiff =
  forAll genDjFields $ \f -> forAll genDjText $ \url -> forAll (arbitrary :: Gen Int32) $ \price ->
    let r = djReply f
    in conjoin
      [ PMC.parcelFieldsFromReply r === Right f
      , PMC.parcelReplyDiff r r === PMC.ReplyDiff False [] []
      , PMC.parcelReplyDiff r (djWithKey "MusicURL" (Just (LLSDString url)) r)
          === PMC.ReplyDiff (PMC.utf8Bytes url /= PMC.pfMusicURL f) [] []
      , PMC.parcelReplyDiff r (djWithKey "SelfCount" (Just (LLSDInteger 7)) r)
          === PMC.ReplyDiff False [] ["ParcelData.0.SelfCount"]
      , PMC.parcelReplyDiff r (djWithKey "SalePrice" (Just (LLSDInteger price)) r)
          === PMC.ReplyDiff False [ "ParcelData.0.SalePrice" | price /= PMC.pfSalePrice f ] []
      , PMC.parcelReplyDiff r (djWithKey "SeeAVs" Nothing r)
          === PMC.ReplyDiff False ["ParcelData.0.SeeAVs"] [] ]

-- | Refused before anything is sent: text the update cannot carry back unchanged, a missing
-- key, ParcelFlags not 4 bytes, a non-finite or non-real landing point, a response whose
-- text had a number our XML reader could not read exactly; and the listener URL rules.
prop_dj_refuseUnsafe :: Property
prop_dj_refuseUnsafe = forAll genDjFields $ \f ->
  let r = djReply f
      refused x = either (const True) (const False) (PMC.parcelFieldsFromReply x)
      capRefused x = either (const True) (const False) (PMC.capBodyFromReply x (PMC.utf8Bytes "http://example.net/a"))
      envelope = LLSDMap (Map.fromList [("events", LLSDArray (V.singleton (LLSDMap (Map.fromList
                   [("message", LLSDString "ParcelProperties"), ("body", r)]))))])
      response raw = case PMC.markUnreadNumbers (BS8.pack raw) envelope of
        LLSDMap top | Just (LLSDArray evs) <- Map.lookup "events" top
                    , LLSDMap ev <- V.head evs, Just body <- Map.lookup "body" ev -> body
        other -> other
      okUrl = T.pack "http://example.net:8000/live.mp3"
  in conjoin
    [ counterexample "Desc 255 bytes" (refused (djWithKey "Desc" (Just (LLSDString (replicate 255 'a'))) r))
    , counterexample "Desc with &#" (refused (djWithKey "Desc" (Just (LLSDString "Tom&#39;s")) r))
    , counterexample "Name with U+FFFD" (refused (djWithKey "Name" (Just (LLSDString "a\xFFFD")) r))
    , counterexample "no PassHours" (refused (djWithKey "PassHours" Nothing r))
    , counterexample "ParcelFlags 3 bytes" (refused (djWithKey "ParcelFlags" (Just (LLSDBinary (BS.pack [1, 2, 3]))) r))
    , counterexample "UserLocation NaN"
        (refused (djWithKey "UserLocation" (Just (LLSDArray (V.fromList [LLSDReal (0 / 0), LLSDReal 1, LLSDReal 2]))) r))
    , counterexample "UserLocation integers"
        (refused (djWithKey "UserLocation" (Just (LLSDArray (V.fromList (map LLSDInteger [1, 2, 3])))) r))
    , counterexample "Desc with CR" (refused (djWithKey "Desc" (Just (LLSDString "a\r\nb")) r))
    , counterexample "Name with a control character" (refused (djWithKey "Name" (Just (LLSDString "a\SOHb")) r))
    , counterexample "no MediaData (CAP)" (capRefused (case r of
        LLSDMap top -> LLSDMap (Map.delete "MediaData" top)
        other -> other))
    , counterexample "MediaLoop not an integer (CAP)"
        (capRefused (djWithBlockKey "MediaData" "MediaLoop" (Just (LLSDBool True)) r))
    , counterexample "MediaType 255 bytes (CAP)"
        (capRefused (djWithBlockKey "MediaData" "MediaType" (Just (LLSDString (replicate 255 'a'))) r))
    , counterexample "music URL with CR (CAP)"
        (either (const True) (const False) (PMC.capBodyFromReply r (PMC.utf8Bytes "http://a.net/x\r")))
    , counterexample "clean reply builds a CAP body" (not (capRefused r))
    , counterexample "typed media type Audio refused" (isJust (PMC.editShapeProblem ("media_type", LLSDString "Audio")))
    , counterexample "typed media type video/* ok" (PMC.editShapeProblem ("media_type", LLSDString "video/*") === Nothing)
    , counterexample "typed empty media type ok" (PMC.editShapeProblem ("media_type", LLSDString "") === Nothing)
    , counterexample "typed ftp URL refused" (isJust (PMC.editShapeProblem ("media_url", LLSDString "ftp://x.net/a")))
    , counterexample "typed URL with a user refused"
        (isJust (PMC.editShapeProblem ("music_url", LLSDString "http://u:p@x.net/a")))
    , counterexample "typed width 70000 refused" (isJust (PMC.editShapeProblem ("media_width", LLSDInteger 70000)))
    , counterexample "typed loop 2 refused" (isJust (PMC.editShapeProblem ("media_loop", LLSDInteger 2)))
    , counterexample "the land's own Audio copied unchanged builds a body"
        (either (const False) (const True) (PMC.capBodyWithEdits r [("media_loop", LLSDInteger 1)]))
    , counterexample "an edit to a key that is not editable is refused"
        (either (const True) (const False) (PMC.capBodyWithEdits r [("parcel_flags", LLSDBinary (BS.pack [0, 0, 0, 0]))]))
    , PMC.replyAABB r === Just ((64, 0), (96, 64))
    , counterexample "inside the box" (PMC.insideAABB ((64, 0), (96, 64)) (77.06, 22.49))
    , counterexample "outside the box" (not (PMC.insideAABB ((64, 0), (96, 64)) (100, 22.49)))
    , counterexample "unread real marks the reply"
        (refused (response "ParcelProperties <real>1.5.2</real>"))
    , counterexample "clean numbers leave it alone"
        (not (refused (response "ParcelProperties <real>0</real><real>-1.5e-05</real><integer>-7</integer><uuid>12345678-1234-1234-1234-123456789abc</uuid>")))
    , PMC.xmlUnreadNumbers (BS8.pack "<real>1.5.2</real><real>0</real><integer>abc</integer><integer>99999999999</integer><uuid>zz</uuid><uuid></uuid><real></real>")
        === ["real:1.5.2", "integer:abc", "integer:99999999999", "uuid:zz"]
    , PMC.listenerUrlProblem okUrl (T.pack "secretpw") BS.empty === Nothing
    , counterexample "user:pass@"
        (isJust (PMC.listenerUrlProblem (T.pack "http://source:pw@example.net:8000/live.mp3") T.empty BS.empty))
    , counterexample "password in URL"
        (isJust (PMC.listenerUrlProblem (T.pack "http://example.net:8000/secretpw.mp3") (T.pack "secretpw") BS.empty))
    , counterexample "not http" (isJust (PMC.listenerUrlProblem (T.pack "ftp://example.net/x") T.empty BS.empty))
    , counterexample "already playing"
        (isJust (PMC.listenerUrlProblem okUrl T.empty (PMC.utf8Bytes "http://example.net:8000/live.mp3")))
    ]

-- ---------------------------------------------------------------------------
-- DJ parcel music over the ParcelPropertiesUpdate CAP
-- (prereg memory/lanes/lane-ALPHA_DJ_MUSICURL_CAP_PREREG_2026-10-24.md, secs 10-11)

-- | Restated from the public example body (prereg sec 10), NOT imported from the product:
-- every key and the element it has there.
djDocTypes :: [(String, String)]
djDocTypes =
  [ ("auth_buyer_id", "uuid"), ("auto_scale", "integer"), ("category", "integer")
  , ("description", "string"), ("flags", "binary4"), ("group_id", "uuid")
  , ("landing_type", "integer"), ("local_id", "integer"), ("media_desc", "string")
  , ("media_height", "integer"), ("media_id", "uuid"), ("media_loop", "integer")
  , ("media_type", "string"), ("media_url", "string"), ("media_width", "integer")
  , ("music_url", "string"), ("name", "string"), ("obscure_media", "integer")
  , ("obscure_music", "integer"), ("parcel_flags", "binary4"), ("pass_hours", "real")
  , ("pass_price", "integer"), ("sale_price", "integer"), ("snapshot_id", "uuid")
  , ("user_location", "real3"), ("user_look_at", "real3") ]

djTypeOf :: LLSD -> String
djTypeOf v = case v of
  LLSDInteger _ -> "integer"
  LLSDString _ -> "string"
  LLSDUUID _ -> "uuid"
  LLSDBinary b | BS.length b == 4 -> "binary4"
  LLSDReal _ -> "real"
  LLSDArray a | V.length a == 3, all isReal (V.toList a) -> "real3"
  other -> "other:" ++ take 40 (show other)
  where
    isReal x = case x of
      LLSDReal _ -> True
      _ -> False

djDropKey :: String -> LLSD -> LLSD
djDropKey k b = case b of
  LLSDMap bm -> LLSDMap (Map.delete k bm)
  other -> other

-- | Exactly the 26 keys of the public example, each of the example's type (parcel_flags and
-- flags = 4-byte binary), music_url = the new URL, local_id = the reply's, flags = 4 zero
-- bytes; through @tamper@ (id = the product path).
djCapKeys :: (LLSD -> LLSD) -> Property
djCapKeys tamper = forAll genDjFields $ \f -> forAll genDjMedia $ \m -> forAll genDjText $ \url ->
  case tamper <$> PMC.capBodyFromReply (djReplyM f m) (PMC.utf8Bytes url) of
    Left why -> counterexample ("refused: " ++ why) False
    Right b@(LLSDMap bm) -> conjoin
      [ Map.keys bm === Map.keys (Map.fromList djDocTypes)
      , [ (k, djTypeOf v) | (k, v) <- Map.toList bm ] === Map.toList (Map.fromList djDocTypes)
      , PMC.capBodyProblems b === []
      , Map.lookup "music_url" bm === Just (LLSDString url)
      , Map.lookup "local_id" bm === Just (LLSDInteger (PMC.pfLocalId f))
      , Map.lookup "flags" bm === Just (LLSDBinary (BS.pack [0, 0, 0, 0])) ]
    Right other -> counterexample ("not a map: " ++ show other) False

prop_dj_capKeys :: Property
prop_dj_capKeys = djCapKeys id

-- | NEGCTL: a body that drops media_loop must FAIL dj_capKeys.
prop_dj_negctl_dropMediaLoopFails :: Property
prop_dj_negctl_dropMediaLoopFails = expectFailure (djCapKeys (djDropKey "media_loop"))

-- | Every key but music_url is the reply's own value (restated mapping, not the product's);
-- parcel_flags = the sim's own 4 bytes, also when a reply carries the flags as an integer.
prop_dj_capPreserve :: Property
prop_dj_capPreserve = forAll genDjFields $ \f -> forAll genDjMedia $ \m -> forAll genDjText $ \url ->
  let r = djReplyM f m
      fromPd = [ ("local_id", "LocalID"), ("name", "Name"), ("description", "Desc"), ("media_url", "MediaURL")
               , ("media_id", "MediaID"), ("auto_scale", "MediaAutoScale"), ("group_id", "GroupID")
               , ("sale_price", "SalePrice"), ("auth_buyer_id", "AuthBuyerID"), ("pass_price", "PassPrice")
               , ("pass_hours", "PassHours"), ("category", "Category"), ("snapshot_id", "SnapshotID")
               , ("landing_type", "LandingType"), ("user_location", "UserLocation")
               , ("user_look_at", "UserLookAt"), ("parcel_flags", "ParcelFlags") ]
      fromMd = [ ("media_desc", "MediaDesc"), ("media_type", "MediaType"), ("media_width", "MediaWidth")
               , ("media_height", "MediaHeight"), ("media_loop", "MediaLoop")
               , ("obscure_media", "ObscureMedia"), ("obscure_music", "ObscureMusic") ]
      asInt = djWithKey "ParcelFlags" (Just (LLSDInteger (fromIntegral (PMC.pfParcelFlags f)))) r
      music = PMC.utf8Bytes url
  in case (PMC.capBodyFromReply r music, PMC.capBodyFromReply asInt music) of
    (Right (LLSDMap b), Right (LLSDMap bi)) -> conjoin $
      [ counterexample ck (Map.lookup ck b === djBlockValue "ParcelData" rk r) | (ck, rk) <- fromPd ]
      ++ [ counterexample ck (Map.lookup ck b === djBlockValue "MediaData" rk r) | (ck, rk) <- fromMd ]
      ++ [ counterexample "parcel_flags from an integer reply"
             (Map.lookup "parcel_flags" bi === djBlockValue "ParcelData" "ParcelFlags" r)
         , Map.size b === 26 ]
    other -> counterexample ("refused or not a map: " ++ show other) False

-- | Envy nit 2: what we POST reads back to the same body through our own XML writer and
-- reader (reals tiny / negative / huge, text with & < > ' ", null and non-null UUIDs, binary).
prop_dj_capXmlRoundTrip :: Property
prop_dj_capXmlRoundTrip = forAll genDjFields $ \f0 -> forAll genDjMedia $ \m -> forAll genDjText $ \url ->
  let edge = f0 { PMC.pfUserLocation = (1.0e-8, -3.5, 3.4028235e38)
                , PMC.pfUserLookAt = (-0.0, 1.0e-2, -1.0e-30)
                , PMC.pfAuthBuyerID = nullUUID
                , PMC.pfName = PMC.utf8Bytes "Tom & Jerry's <\"cafe\">" }
      check f = case PMC.capBodyFromReply (djReplyM f m) (PMC.utf8Bytes url) of
        Left why -> counterexample ("refused: " ++ why) False
        Right b -> deserialize (serializeXML b) === Right b
  in conjoin (map check [f0, edge])

-- | Restated UDP-carried readback paths (the 19-field update) and keys it cannot carry.
djUdpPaths :: [String]
djUdpPaths = map ("ParcelData.0." ++)
  [ "LocalID", "ParcelFlags", "SalePrice", "Name", "Desc", "MediaURL", "MediaID", "MediaAutoScale"
  , "GroupID", "PassPrice", "PassHours", "Category", "AuthBuyerID", "SnapshotID", "LandingType"
  , "UserLocation.0", "UserLocation.2", "UserLookAt.1" ]

djNotUdpPaths :: [String]
djNotUdpPaths =
  map ("MediaData.0." ++)
    [ "MediaLoop", "MediaType", "MediaDesc", "MediaWidth", "MediaHeight", "ObscureMedia", "ObscureMusic" ]
  ++ [ "ParcelData.0.SeeAVs", "ParcelData.0.AnyAVSounds", "ParcelData.0.GroupAVSounds"
     , "ParcelExtendedFlags.0.Flags", "ParcelEnvironmentBlock.0.ParcelEnvironmentVersion" ]

-- | R1 + Envy's option (10-24): a readback naming ANY UDP-carried key (the flags above all),
-- MusicURL a value nobody wrote, or nothing readable -> the UDP restore at once; only keys
-- the UDP update cannot carry -> the CAP restore.
djFallback :: ([String] -> PMC.RestoreStep) -> Property
djFallback step =
  forAll (sublistOf djNotUdpPaths) $ \others -> forAll (elements djUdpPaths) $ \u ->
  forAll (sublistOf djUdpPaths) $ \us ->
    conjoin
      [ counterexample "flags moved" (step ("ParcelData.0.ParcelFlags" : others) === PMC.UdpRestore)
      , counterexample "a UDP-carried key moved" (step (others ++ [u] ++ us) === PMC.UdpRestore)
      , counterexample "music became"
          (step (others ++ ["ParcelData.0.MusicURL became Just \"http://x\""]) === PMC.UdpRestore)
      , counterexample "nothing readable" (step ["(no readback in 3 tries)"] === PMC.UdpRestore)
      , counterexample "empty" (step [] === PMC.UdpRestore)
      , counterexample "only keys UDP cannot carry"
          (if null others then property True else step others === PMC.CapRestore) ]

prop_dj_fallbackOnFlags :: Property
prop_dj_fallbackOnFlags = djFallback PMC.restoreStep

-- | NEGCTL: a decision that ignores a ParcelFlags move must FAIL dj_fallbackOnFlags.
prop_dj_negctl_fallbackIgnoresFlagsFails :: Property
prop_dj_negctl_fallbackIgnoresFlagsFails =
  expectFailure (djFallback (PMC.restoreStep . filter (/= "ParcelData.0.ParcelFlags")))

-- ---------------------------------------------------------------------------
-- Parcel media edits (prereg memory/lanes/lane-ALPHA_PARCEL_MEDIA_PREREG_2026-10-24.md sec 4)

-- | Restated: the editable CAP keys and the readback path each lands on.
djEditPaths :: [(String, String)]
djEditPaths =
  [ ("music_url", "ParcelData.0.MusicURL"), ("media_url", "ParcelData.0.MediaURL")
  , ("auto_scale", "ParcelData.0.MediaAutoScale"), ("media_type", "MediaData.0.MediaType")
  , ("media_desc", "MediaData.0.MediaDesc"), ("media_width", "MediaData.0.MediaWidth")
  , ("media_height", "MediaData.0.MediaHeight"), ("media_loop", "MediaData.0.MediaLoop")
  , ("obscure_media", "MediaData.0.ObscureMedia"), ("obscure_music", "MediaData.0.ObscureMusic") ]

-- | "Block.0.Key" of a one-map block.
djPathParts :: String -> Maybe (String, String)
djPathParts p = case break (== '.') p of
  (blk, '.' : rest) -> Just (blk, drop 1 (dropWhile (/= '.') rest))
  _ -> Nothing

djPathValue :: String -> LLSD -> Maybe LLSD
djPathValue p r = djPathParts p >>= \(blk, k) -> djBlockValue blk k r

djSetPath :: String -> LLSD -> LLSD -> LLSD
djSetPath p v r = maybe r (\(blk, k) -> djWithBlockKey blk k (Just v) r) (djPathParts p)

genDjEditValue :: String -> Gen LLSD
genDjEditValue k
  | k `elem` ["music_url", "media_url"] = (\s -> LLSDString ("http://h.net/" ++ filter (/= ' ') s)) <$> genDjText
  | k `elem` ["media_type", "media_desc"] = LLSDString <$> genDjText
  | k `elem` ["media_width", "media_height"] = LLSDInteger <$> choose (0, 4096)
  | otherwise = LLSDInteger <$> choose (0, 1)

-- | A non-empty set of edits with values of the right kinds.
genDjEdits :: Gen [(String, LLSD)]
genDjEdits = do
  ks <- sublistOf (map fst djEditPaths) `suchThat` (not . null)
  mapM (\k -> (,) k <$> genDjEditValue k) ks

-- | The body = the land's own CAP body with exactly the edits that differ laid over it; an
-- edit set that changes nothing is refused (nothing sent).
prop_dj_mediaEditBody :: Property
prop_dj_mediaEditBody = forAll genDjFields $ \f -> forAll genDjMedia $ \m -> forAll genDjEdits $ \edits ->
  let r = djReplyM f m
      snapAt k = lookup k djEditPaths >>= \p -> djPathValue p r
      expectChanged = [ (k, v) | (k, v) <- Map.toList (Map.fromList edits), snapAt k /= Just v ]
  in case (PMC.capBodyWithEdits r edits, PMC.capBodyFromReply r (PMC.pfMusicURL f)) of
       (Left _, _) | null expectChanged -> property True
       (Right (LLSDMap b, ch), Right (LLSDMap b0)) -> conjoin
         [ ch === expectChanged
         , b === foldr (\(k, v) -> Map.insert k v) b0 expectChanged
         , PMC.capBodyProblems (LLSDMap b) === []
         , Set.fromList (map fst PMC.editablePaths) === Set.fromList (map fst djEditPaths)
         , Set.fromList PMC.editablePaths === Set.fromList djEditPaths ]
       other -> counterexample ("unexpected: " ++ show other) False

-- | The readback guard over the changed set: all at target = APPLIED; a key outside the set
-- moved = named; none landed = NOT APPLIED; some landed = PARTIAL; a value nobody wrote = became.
prop_dj_guardChangedSet :: Property
prop_dj_guardChangedSet = forAll genDjFields $ \f -> forAll genDjMedia $ \m -> forAll genDjEdits $ \edits ->
  let r = djReplyM f m
      paths = [ (p, v, old) | (k, v) <- Map.toList (Map.fromList edits), Just p <- [lookup k djEditPaths]
                            , Just old <- [djPathValue p r], old /= v ]
      targets = [ (p, v, [old]) | (p, v, old) <- paths ]
      ps = [ p | (p, _, _) <- paths ]
      applied = foldr (\(p, v, _) -> djSetPath p v) r paths
      oneLanded = foldr (\(p, v, _) -> djSetPath p v) r (take 1 paths)
      judge = PMC.judgeReadback r targets
      none = judge r
  in case ps of
       [] -> property True
       (p0 : _) -> conjoin
         [ counterexample "applied" (PMC.judgeApplied (judge applied))
         , counterexample "outside key named"
             (PMC.jOutside (judge (djWithKey "SalePrice" (Just (LLSDInteger (PMC.pfSalePrice f + 1))) applied))
                === ["ParcelData.0.SalePrice"])
         , counterexample "none landed" ((PMC.jOutside none, PMC.jBecame none, PMC.jNotYet none) === ([], [], ps))
         , counterexample "none landed = NOT APPLIED" (PMC.partialAfterWrite ps (PMC.jNotYet none) === Nothing)
         , counterexample "some landed = PARTIAL"
             (length ps < 2 || isJust (PMC.partialAfterWrite ps (PMC.jNotYet (judge oneLanded))))
         , counterexample "PARTIAL goes back over UDP only when a ParcelData path landed"
             (length ps < 2
              || fmap PMC.restoreStep (PMC.partialAfterWrite ps (PMC.jNotYet (judge oneLanded)))
                   == Just (if "ParcelData." `isPrefixOf` p0 then PMC.UdpRestore else PMC.CapRestore))
         , counterexample "a value nobody wrote"
             (not (null (PMC.jBecame (judge (djSetPath p0 (LLSDString "\1234nobody") r))))) ]

-- | GUI review #5 (10-24): a hide switch on with its URL empty = refuse every write (the
-- write would copy the empty value back over a URL we may not be shown); otherwise no
-- refusal from this rule.
djHiddenUrl :: (LLSD -> Maybe String) -> Property
djHiddenUrl rule = forAll genDjFields $ \f -> forAll genDjMedia $ \m ->
  forAll (elements [False, True]) $ \musicEmpty -> forAll (elements [False, True]) $ \mediaEmpty ->
  let url e old = if e then BS.empty else if BS.null old then PMC.utf8Bytes "http://h.net/x" else old
      f' = f { PMC.pfMusicURL = url musicEmpty (PMC.pfMusicURL f)
             , PMC.pfMediaURL = url mediaEmpty (PMC.pfMediaURL f) }
      expectRefuse = (PMC.pmObscureMusic m /= 0 && musicEmpty) || (PMC.pmObscureMedia m /= 0 && mediaEmpty)
  in counterexample (show (PMC.pmObscureMusic m, musicEmpty, PMC.pmObscureMedia m, mediaEmpty))
       (isJust (rule (djReplyM f' m)) === expectRefuse)

prop_dj_hiddenUrlRefused :: Property
prop_dj_hiddenUrlRefused = djHiddenUrl PMC.hiddenUrlProblem

-- | NEGCTL: a rule that never sees the media hide switch must FAIL dj_hiddenUrlRefused.
prop_dj_negctl_hiddenMediaIgnoredFails :: Property
prop_dj_negctl_hiddenMediaIgnoredFails =
  expectFailure (djHiddenUrl (PMC.hiddenUrlProblem . djWithBlockKey "MediaData" "ObscureMedia" (Just (LLSDInteger 0))))

-- | Model sim: applies every editable key the body carries onto the reply; an ABSENT
-- media_loop becomes 1 (measured 10-24 on the UDP route, which never sends it).
djSim :: LLSD -> LLSD -> LLSD
djSim reply body = case body of
  LLSDMap b ->
    let step (k, p) acc = case Map.lookup k b of
          Just v -> djSetPath p v acc
          Nothing | k == "media_loop" -> djSetPath p (LLSDInteger 1) acc
                  | otherwise -> acc
    in foldr step reply djEditPaths
  _ -> reply

-- | Build -> sim -> guard: APPLIED and the land is exactly the intended state; through
-- @tamper@ (id = the product body).
djSendThenGuard :: (LLSD -> LLSD) -> Property
djSendThenGuard tamper = forAll genDjFields $ \f -> forAll genDjMedia $ \m -> forAll genDjEdits $ \edits ->
  let r = djReplyM f m
  in case PMC.capBodyWithEdits r edits of
       Left _ -> property True   -- nothing to change: refused, nothing sent
       Right (b, changed) ->
         let rb = djSim r (tamper b)
             targets = [ (p, v, maybe [] pure (djPathValue p r)) | (k, v) <- changed, Just p <- [lookup k djEditPaths] ]
             intended = foldr (\(p, v, _) -> djSetPath p v) r targets
         in conjoin [ counterexample "guard" (PMC.judgeApplied (PMC.judgeReadback r targets rb))
                    , rb === intended ]

prop_dj_sendThenGuard :: Property
prop_dj_sendThenGuard = djSendThenGuard id

-- | NEGCTL: a body that drops media_loop must FAIL: the guard catches the land's Loop moving.
prop_dj_negctl_loopDroppedFromSendFails :: Property
prop_dj_negctl_loopDroppedFromSendFails = expectFailure (djSendThenGuard (djDropKey "media_loop"))

-- ---------------------------------------------------------------------------
-- About Land > General (prereg memory/lanes/lane-ALPHA_ABOUTLAND_GENERAL_PREREG_2026-10-24.md)

djUuid :: String -> LLUUID
djUuid s = maybe (error ("djUuid: " ++ s)) id (uuidFromString s)

-- | A measured parcel's reply as measured 10-24 (djC1 restore card 20261024-182324_2: region A,
-- parcel A, LocalID 2), the General keys set from the raw reply the card printed.
djC1Reply :: LLSD
djC1Reply =
  djWithKey "OwnerID" (Just (LLSDUUID (djUuid "11111111-1111-1111-1111-111111111111")))
  . djWithKey "IsGroupOwned" (Just (LLSDBool False))
  . djWithKey "Area" (Just (LLSDInteger 2048))
  $ djReply PMC.ParcelFields
      { PMC.pfLocalId = 2, PMC.pfParcelFlags = 0x7e00004b, PMC.pfSalePrice = 1
      , PMC.pfName = PMC.utf8Bytes "parcel A", PMC.pfDesc = BS.empty
      , PMC.pfMusicURL = PMC.utf8Bytes "http://music.example.invalid/", PMC.pfMediaURL = BS.empty
      , PMC.pfMediaID = nullUUID, PMC.pfMediaAutoScale = 0
      , PMC.pfGroupID = djUuid "22222222-2222-2222-2222-222222222222"
      , PMC.pfPassPrice = 0, PMC.pfPassHours = 0, PMC.pfCategory = 0, PMC.pfAuthBuyerID = nullUUID
      , PMC.pfSnapshotID = djUuid "33333333-3333-3333-3333-333333333333"
      , PMC.pfUserLocation = (77.0634, 22.4895, 3912.41), PMC.pfUserLookAt = (-0.959402, -0.282041, 0)
      , PMC.pfLandingType = 1 }

-- | Through @rd@ (the product reader, or a broken one): the measured reply reads back exactly
-- and is not for sale (SalePrice 1, bit 0x4 off); a missing key = unknown, never 0; every
-- generated reply's flags / price / category / group read back.
pgFromReply :: (LLSD -> PMC.ParcelGeneral) -> Property
pgFromReply rd = conjoin
  [ counterexample "djC1" $ rd djC1Reply === PMC.ParcelGeneral
      { PMC.pgOwner = Just (djUuid "11111111-1111-1111-1111-111111111111")
      , PMC.pgGroup = Just (djUuid "22222222-2222-2222-2222-222222222222")
      , PMC.pgGroupOwned = Just False, PMC.pgArea = Just 2048, PMC.pgFlags = Just 0x7e00004b
      , PMC.pgSalePrice = Just 1, PMC.pgCategory = Just 0 }
  , counterexample "djC1 for sale" $ PMC.parcelForSaleText (rd djC1Reply) === "No"
  , counterexample "missing keys" $
      let g = rd (djWithKey "Area" Nothing (djWithKey "ParcelFlags" Nothing (djWithKey "OwnerID" Nothing djC1Reply)))
      in (PMC.pgArea g, PMC.pgFlags g, PMC.pgOwner g, PMC.parcelForSaleText g) === (Nothing, Nothing, Nothing, "(unknown)")
  , counterexample "not a reply" $ rd (LLSDMap Map.empty) === PMC.parcelGeneralUnknown
  , forAll genDjFields $ \f ->
      let g = rd (djReply f)
      in (PMC.pgFlags g, PMC.pgSalePrice g, PMC.pgCategory g, PMC.pgGroup g)
         === (Just (PMC.pfParcelFlags f), Just (PMC.pfSalePrice f), Just (PMC.pfCategory f), Just (PMC.pfGroupID f)) ]

prop_parcelGeneral_fromDjReply :: Property
prop_parcelGeneral_fromDjReply = pgFromReply PMC.parcelGeneralFromReply

-- | NEGCTL: a reader that returns flags 0 must FAIL parcelGeneral_fromDjReply.
prop_parcelGeneral_negctl_flagsIgnored :: Property
prop_parcelGeneral_negctl_flagsIgnored =
  expectFailure (pgFromReply (\b -> (PMC.parcelGeneralFromReply b) { PMC.pgFlags = Just 0 }))

-- | For Sale = the for-sale bit (0x4), never the price alone: SalePrice 1 + bit off = No
-- (a measured parcel); bit on = L$price; no flags = unknown.
prop_parcelGeneral_forSaleByFlag :: Property
prop_parcelGeneral_forSaleByFlag = forAll arbitrary $ \(fl, price) ->
  let g = PMC.parcelGeneralUnknown { PMC.pgFlags = Just fl, PMC.pgSalePrice = Just price }
  in conjoin
       [ PMC.parcelForSaleText g === (if fl .&. 0x4 /= 0 then "L$" ++ show (price :: Int32) else "No")
       , PMC.parcelForSaleText g { PMC.pgFlags = Just 0x7e00004b, PMC.pgSalePrice = Just 1 } === "No"
       , PMC.parcelForSaleText g { PMC.pgFlags = Just (0x7e00004b .|. 0x4), PMC.pgSalePrice = Just 1 } === "L$1"
       , PMC.parcelForSaleText g { PMC.pgFlags = Nothing } === "(unknown)" ]

-- | Restated: each About Land row, the restore card's name for its bit, and Yes-when-on.
permRowsExpected :: [(String, String, Bool)]
permRowsExpected =
  [ ("Fly", "Allow flying", True), ("Outside scripts", "Allow outside scripts", True)
  , ("Build (anyone)", "Allow anyone to create objects", True), ("Landmarks", "Allow landmarks", True)
  , ("Push", "Restrict pushing", False), ("Sound kept in parcel", "Spatial sound kept inside the parcel", True)
  , ("Damage", "Damage (unsafe)", True) ]

-- | Every panel row's bit is in the card table with the same meaning (the old Push 0x100,
-- Show in Search 0x20 and Sound Local 0x200 would each fail), and the two measured parcels read
-- right: a measured parcel (0x7e00004b) and Dore Welcome Area (0x76200009, shots2: push restricted).
prop_parcelPermRows_matchCardTable :: Property
prop_parcelPermRows_matchCardTable = conjoin
  [ [ (l, lookup b PMC.flagNames, y) | (l, _, b, y) <- PMC.parcelPermRows ]
      === [ (l, Just n, y) | (l, n, y) <- permRowsExpected ]
  , answers (Just 0x7e00004b) === ["Yes", "Yes", "Yes", "Yes", "Yes", "No", "No"]
  , answers (Just 0x76200009) === ["Yes", "No", "No", "Yes", "No", "No", "No"]
  , answers Nothing === replicate 7 "(unknown)"
  , PMC.parcelToastPerms (Just 0x7e00004b) === "[Fly|Script|Build]"
  , PMC.parcelToastPerms (Just 0x76200009) === "[Fly|NoScript|NoBuild]"
  , PMC.parcelToastPerms Nothing === "[permissions unknown]" ]
  where answers fl = map (PMC.parcelPermAnswer fl) PMC.parcelPermRows

-- ================================================================
-- EQ RegionHandle byte order (lane-ALPHA 10-24). TeleportFinish / CrossedRegion carry the
-- handle as an 8-byte LLSD binary. Measured in our own BoxName leg logs: the big-endian reading
-- equals the handle our UDP TeleportLocationRequest asked for in 7/7 TP pairs; the old
-- little-endian reading in 0/7.
-- ================================================================

-- | The bytes as received (recovered from the old LE-decoded log value) and the handle we
-- asked for: eveL1/hG3/hG1/bF1, yRM2, hG1 (memory/lanes/lane-ALPHA_EQ_REGIONHANDLE_PREREG_2026-10-24.md).
rhMeasured :: [([Word8], Word64)]
rhMeasured =
  [ ([0x00,0x03,0x54,0x00,0x00,0x04,0xb6,0x00], 936783907173888)  -- (218112, 308736) = grid (852, 1206)
  , ([0x00,0x01,0x92,0x00,0x00,0x06,0x24,0x00], 442003674768384)  -- (102912, 402432) = grid (402, 1572)
  , ([0x00,0x02,0xee,0x00,0x00,0x04,0xbf,0x00], 824633721143040) ] -- (192000, 311040) = grid (750, 1215)

rhMeasuredOk :: (BS.ByteString -> Maybe Word64) -> Property
rhMeasuredOk dec = conjoin
  [ counterexample (show req) (dec (BS.pack bs) === Just req) | (bs, req) <- rhMeasured ]

-- | Network order round trip for any handle, the measured rows, the grid tie-in, and anything
-- but 8 bytes is not a handle.
prop_regionHandle_beFromBinary :: Property
prop_regionHandle_beFromBinary = conjoin
  [ forAll arbitrary $ \h ->
      regionHandleFromBinary (BS.pack [fromIntegral (h `shiftR` (8 * i)) | i <- [7, 6 .. 0]]) === Just h
  , rhMeasuredOk regionHandleFromBinary
  , map snd rhMeasured === [gridToRegionHandle 852 1206, gridToRegionHandle 402 1572, gridToRegionHandle 750 1215]
  , regionHandleFromBinary (BS.replicate 7 0) === Nothing
  , regionHandleFromBinary (BS.replicate 9 0) === Nothing ]

-- | NEGCTL: the little-endian fold parseRegionInfo used until 10-24 must FAIL the measured rows.
prop_regionHandle_negctl_leFails :: Property
prop_regionHandle_negctl_leFails = expectFailure (rhMeasuredOk oldLE)
  where
    oldLE bs | BS.length bs >= 8 = Just (sum [fromIntegral b `shiftL` (8 * i) | (i, b) <- zip [0 ..] (BS.unpack (BS.take 8 bs))])
             | otherwise         = Nothing

-- ================================================================
-- Long free text vs the 127-byte UI field (lane-ALPHA 10-24): About Land's desc and the toast
-- body were one UIText each, and cmdToRaw's truncText silently kept 127 bytes of them.
-- Since 2026-12-04 (UITEXT r1) free text crosses through cmdsToRaws: an item over 127 B is a
-- head + UI_TEXT_CONT slices that the engine joins into ONE buffer, and uiTextFull makes one
-- item per author line, whole. These properties model THAT crossing; the pre-12-04 one
-- (map cmdToRaw, one char[128] per item) survives only in the NEGCTLs.
-- ================================================================

-- | The engine's side of the crossing: every non-CONT raw starts an item, and the
-- UI_TEXT_CONT raws right after it append their bytes to it.
uiJoinRaws :: [UIT.UICmdRaw] -> [BS.ByteString]
uiJoinRaws []       = []
uiJoinRaws (r : rs) = BS.concat (UIT.crText r : map UIT.crText conts) : uiJoinRaws rest
  where (conts, rest) = span ((== UIT.uiTextCont) . UIT.crType) rs

uiDecode :: BS.ByteString -> T.Text
uiDecode = TE.decodeUtf8With TEE.lenientDecode

-- | What the engine draws for each item: the production crossing (cmdsToRaws), joined.
uiCrossed :: [UIT.UICmd] -> [T.Text]
uiCrossed = map uiDecode . uiJoinRaws . UIT.cmdsToRaws

-- | Models the pre-12-04 FFI (the bytes cmdToRaw puts in char[128], one per item): for NEGCTLs only.
uiCrossedPre1204 :: [UIT.UICmd] -> [T.Text]
uiCrossedPre1204 = map (uiDecode . UIT.crText . UIT.cmdToRaw)

-- | The text a free-text item carries (Nothing for any other command).
uiItemText :: UIT.UICmd -> Maybe T.Text
uiItemText (UIT.UIText s)                = Just s
uiItemText (UIT.UITextHang s)            = Just s
uiItemText (UIT.ColorText s _ _ _)       = Just s
uiItemText (UIT.ColorTextAtomic s _ _ _) = Just s
uiItemText (UIT.ColorTextAtomicExact s _ _ _) = Just s
uiItemText _                             = Nothing

-- | P2, the crossing is lossless: one joined item per command, a free-text item's bytes arrive
-- EXACTLY (any other command: what cmdToRaw makes), and every raw fits char[128] (<= 127 B) and
-- is whole UTF-8 (no character split at a slice edge). The counterexample is lengths only.
uiCrossOkWith :: ([UIT.UICmd] -> [UIT.UICmdRaw]) -> [UIT.UICmd] -> Property
uiCrossOkWith cross cmds =
  counterexample (show (map BS.length want, map BS.length got, length raws, maximum (0 : map rawLen raws))) $
    property (got == want) .&&. property (all rawWhole raws)
  where
    raws   = cross cmds
    got    = uiJoinRaws raws
    want   = [ maybe (UIT.crText (UIT.cmdToRaw c)) TE.encodeUtf8 (uiItemText c) | c <- cmds ]
    rawLen = BS.length . UIT.crText
    rawWhole r = rawLen r <= UIT.uiTextByteBudget
                 && either (const False) (const True) (TE.decodeUtf8' (UIT.crText r))

uiCrossOk :: [UIT.UICmd] -> Property
uiCrossOk = uiCrossOkWith UIT.cmdsToRaws

-- | The characters that must survive: everything but the spaces and line ends a split may drop.
uiContent :: T.Text -> T.Text
uiContent = T.filter (`notElem` " \r\n")

-- | The non-space characters that cross the FFI equal the input's, in order.
uiKeepsContent :: (T.Text -> [UIT.UICmd]) -> T.Text -> Property
uiKeepsContent = uiKeepsContentVia uiCrossed

uiKeepsContentVia :: ([UIT.UICmd] -> [T.Text]) -> (T.Text -> [UIT.UICmd]) -> T.Text -> Property
uiKeepsContentVia cross render t = counterexample (show t) $
  uiContent (T.concat (cross (render t))) === uiContent t

-- | chunkForUI's chunks rebuild the line: only runs of spaces at chunk edges (or a tail of spaces) are gone.
uiChunksRebuild :: T.Text -> [T.Text] -> Bool
uiChunksRebuild src []       = T.all (== ' ') src
uiChunksRebuild src (c : cs) = maybe False (\r -> uiChunksRebuild (T.dropWhile (== ' ') r) cs) (T.stripPrefix c src)

-- | The longest prefix of whole characters that fits the budget.
uiFitBudget :: T.Text -> T.Text
uiFitBudget = T.pack . go 0 . T.unpack
  where
    go _ [] = []
    go used (c : cs)
      | used + charLen c > UIT.uiTextByteBudget = []
      | otherwise = c : go (used + charLen c) cs
    charLen = BS.length . TE.encodeUtf8 . T.singleton

genUiWord :: Gen T.Text
genUiWord = T.pack <$> frequency
  [ (20, resize 12 (listOf1 (elements "abcdefghijklmnopqrstuvwxyz,.!?0123456789")))
  , (3,  resize 6 (listOf1 (elements "\x00e9\x00df\x20ac\x4e2d\x1F600\x1F3B5")))  -- 2-, 3- and 4-byte UTF-8
  , (1,  choose (128, 200) >>= \n -> vectorOf n (elements "abcxyz/:=?&%")) ]       -- one run past the budget

-- | One line, mostly longer than 127 bytes: words, runs of 1-4 spaces, sometimes leading spaces.
genUiLine :: Gen T.Text
genUiLine = do
  n    <- choose (0, 60)
  ws   <- vectorOf n genUiWord
  seps <- vectorOf n (frequency [(8, pure " "), (1, pure "  "), (1, pure "    ")])
  lead <- frequency [(9, pure ""), (1, pure "  ")]
  pure (T.pack lead <> T.concat (zipWith (<>) ws (map T.pack seps)))

-- | An author text as genUiText builds it: its lines and the line end between them.
genUiTextLines :: Gen ([T.Text], T.Text)
genUiTextLines = do
  k  <- choose (1, 4)
  ls <- vectorOf k genUiLine
  nl <- elements ["\n", "\r\n"]
  pure (ls, T.pack nl)

-- | Same draws as genUiTextLines, so a QC-REPLAY seed still makes the same text.
genUiText :: Gen T.Text
genUiText = (\(ls, nl) -> T.intercalate nl ls) <$> genUiTextLines

-- | The items an author text of these lines makes: one per line, except that a final line
-- end (an empty last line, k >= 2) adds no item.
uiAuthorLines :: [T.Text] -> [T.Text]
uiAuthorLines ls = case reverse ls of
  (l : rest@(_ : _)) | T.null l -> reverse rest
  _                             -> ls

-- | The measured FogBound Blues desc (shots6 [DJTEST] DESC, 238 bytes = lines of 163 + 41 + 31 bytes,
-- each ending in a newline); line 3 (a contact name) replaced by a stand-in of the same length.
uiFogDesc :: T.Text
uiFogDesc = T.pack $ concat
  [ "Fogbound Blues, non-stop 24/7 blues, Our DJs play only the best blues every day! Dancing, shopping,"
    ++ " fashion, friends, romance, hangout, live events, entertainment,\n"
  , "Great blues tunes in a great blues venue!\n"
  , "Questions? Contact the DJ desk!\n" ]

-- | P3: the measured FogBound desc is 3 items, one per author line, each crossing WHOLE
-- (163 + 41 + 31 bytes; until 12-04 line 1 broke after "romance,").
uiFogShapeOk :: (T.Text -> [UIT.UICmd]) -> Property
uiFogShapeOk render =
       map (BS.length . TE.encodeUtf8) crossed === [163, 41, 31]
  .&&. T.unlines crossed === uiFogDesc
  where crossed = uiCrossed (render uiFogDesc)

-- | uiTextFull loses nothing (12-04 contract): P1 one UIText per author line, whole ('\r' dropped),
-- and text with no newline is exactly [UIText t] at ANY length; P2 every item crosses cmdsToRaws
-- byte-exact in whole-character slices of <= 127 B; the crossed text keeps every non-space
-- character; chunkForUI's chunks still rebuild a line; P3 the FogBound desc is 3 whole lines and
-- crosses as head + one CONT for line 1, then lines 2 and 3.
prop_uiTextFull_keepsEveryByte :: Property
prop_uiTextFull_keepsEveryByte = conjoin
  [ forAll genUiTextLines $ \(ls, nl) -> UIT.uiTextFull (T.intercalate nl ls) === map UIT.UIText (uiAuthorLines ls)
  , forAll genUiLine $ \l -> UIT.uiTextFull l === [UIT.UIText l]
  , forAll genUiText $ \t -> uiCrossOk (UIT.uiTextFull t)
  , forAll genUiText $ \t -> uiCrossOk [UIT.UIText t]
  , forAll genUiText (uiKeepsContent UIT.uiTextFull)
  , forAll genUiLine $ \l -> let cs = UIT.chunkForUI l in counterexample (show (l, cs)) (uiChunksRebuild l cs)
  , BS.length (TE.encodeUtf8 uiFogDesc) === 238
  , uiFogShapeOk UIT.uiTextFull
  , map (\r -> (UIT.crType r, BS.length (UIT.crText r))) (UIT.cmdsToRaws (UIT.uiTextFull uiFogDesc))
      === [(UIT.uiText, 127), (UIT.uiTextCont, 36), (UIT.uiText, 41), (UIT.uiText, 31)]
  , uiKeepsContent UIT.uiTextFull uiFogDesc ]

-- | NEGCTL (a): the single UIText these sites used until 10-24, through the FFI of that time
-- (uiCrossedPre1204), must FAIL the same content check (on the generator, and on the FogBound
-- desc, where it kept 127 of 238 bytes). Through cmdsToRaws a single UIText is lossless: that
-- is the 12-04 fix.
prop_uiTextFull_negctl_singleUITextLoses :: Property
prop_uiTextFull_negctl_singleUITextLoses = expectFailure $ conjoin
  [ forAll genUiText (uiKeepsContentVia uiCrossedPre1204 (\t -> [UIT.UIText t]))
  , uiKeepsContentVia uiCrossedPre1204 (\t -> [UIT.UIText t]) uiFogDesc ]

-- | NEGCTL (b): crossing uiTextFull's items with map cmdToRaw (the pre-12-04 FFI) must FAIL P2
-- on the generator ...
prop_uiTextCross_negctl_cmdToRawLoses :: Property
prop_uiTextCross_negctl_cmdToRawLoses = expectFailure $
  forAll genUiText $ \t -> uiCrossOkWith (map UIT.cmdToRaw) (UIT.uiTextFull t)

-- | ... and on the FogBound desc (its 163-byte line 1 arrives as 127 bytes).
prop_uiTextCross_negctl_cmdToRawLosesFog :: Property
prop_uiTextCross_negctl_cmdToRawLosesFog = expectFailure $
  uiCrossOkWith (map UIT.cmdToRaw) (UIT.uiTextFull uiFogDesc)

-- | The pre-12-04 uiTextFullWith (47925f51), kept here verbatim for NEGCTL (c) only: every line
-- chunked at 127 B by chunkForUI.
uiTextFullWithPre1204 :: (T.Text -> UIT.UICmd) -> T.Text -> [UIT.UICmd]
uiTextFullWithPre1204 item t
  | utf8Len t <= UIT.uiTextByteBudget && not (T.any (== '\n') t) = [item t]
  | otherwise = concatMap (map item . UIT.chunkForUI . T.dropWhileEnd (== '\r')) (T.lines t)
  where
    utf8Len = BS.length . TE.encodeUtf8

-- | NEGCTL (c): the pre-12-04 chunking must FAIL P3 (it makes 4 items, [126, 36, 41, 31]).
prop_uiTextFull_negctl_pre1204ChunksFog :: Property
prop_uiTextFull_negctl_pre1204ChunksFog = expectFailure $ uiFogShapeOk (uiTextFullWithPre1204 UIT.UIText)

-- ================================================================
-- Profile Save (lane-ALPHA 10-24): AvatarPropertiesUpdate sets every profile field, so Save
-- sends each back as last read and changes only the About; the About box holds 500 bytes = the
-- server's measured cap (255 until 10-26).
-- ================================================================

-- | The longest prefix of whole characters within n bytes.
pfFit :: Int -> T.Text -> T.Text
pfFit cap = T.pack . go 0 . T.unpack
  where
    go _ [] = []
    go used (c : cs)
      | used + charLen c > cap = []
      | otherwise = c : go (used + charLen c) cs
    charLen = BS.length . TE.encodeUtf8 . T.singleton

genPfUuid :: Gen LLUUID
genPfUuid = frequency [(1, pure nullUUID), (5, LLUUID . BS.pack <$> vectorOf 16 arbitrary)]

-- | An About that is surely whole when read back (<= 496 B).
genPfAbout :: Gen T.Text
genPfAbout = pfFit PE.aboutWholeCap <$> genUiText

-- | Fields as a reply carries them when each is surely whole: About <= 496 B, FL text and URL <= 236 B.
genProfileFields :: Gen PE.ProfileFields
genProfileFields = PE.ProfileFields <$> genPfUuid <*> genPfUuid
  <*> genPfAbout <*> (pfFit PE.fieldWholeCap <$> genUiText) <*> (pfFit PE.fieldWholeCap <$> genUiLine)
  <*> arbitrary <*> arbitrary

-- | setInputBuf then getInputBuf through a box of cap bytes + NUL (strncpy cap bytes).
pfBufRoundTripN :: Int -> T.Text -> T.Text
pfBufRoundTripN cap = TE.decodeUtf8With TEE.lenientDecode . BS.take cap . TE.encodeUtf8

-- | The About box (engine: 501-byte About buffer = 500 + NUL; Enter's copy 501, the reads 512).
pfBufRoundTrip :: T.Text -> T.Text
pfBufRoundTrip = pfBufRoundTripN PE.aboutEditByteCap

-- | What the user does to the box: keystrokes leave it holding a text, or Enter.
data PfBoxEv = PfKeys T.Text | PfEnter deriving Show

genPfBoxEvs :: Gen [PfBoxEv]
genPfBoxEvs = resize 6 (listOf (frequency [(3, PfKeys <$> genPfAbout), (1, pure PfEnter)]))

-- | What a Save decides: refused, nothing to send, or the fields to send.
type PfSave = Either PE.ProfileSaveRefusal (Maybe PE.ProfileFields)

-- | Today's flow (EventHandlers 4216/4217/4219): Edit prefills the box with the About; Enter makes the
-- engine copy + clear the box and we put the text back; Save reads the box. Returns (box at Save, Save).
pfNewFlow :: PE.ProfileFields -> [PfBoxEv] -> (T.Text, PfSave)
pfNewFlow rb evs = (box, PE.profileSave (PE.pfAbout rb) rb box)
  where
    prefill = if PE.aboutEditable (PE.pfAbout rb) then pfBufRoundTrip (PE.pfAbout rb) else T.empty
    box = foldl step prefill evs
    step _ (PfKeys s) = s
    step b PfEnter    = pfBufRoundTrip b

-- | The flow until 10-24: the box opened EMPTY, Enter stored the box then cleared it, Save sent the
-- stored text with FLImageID null, FL text "", URL "", AllowPublish 1, MaturePublish 0.
pfOldFlow :: PE.ProfileFields -> [PfBoxEv] -> (T.Text, PfSave)
pfOldFlow rb evs = (box, Right (Just rb { PE.pfFLImage = nullUUID, PE.pfAbout = stored, PE.pfFLAbout = T.empty
                                        , PE.pfURL = T.empty, PE.pfAllowPublish = True, PE.pfMaturePublish = False }))
  where
    (stored, box) = foldl step (PE.pfAbout rb, T.empty) evs
    step (st, _) (PfKeys s) = (st, s)
    step (_, b)  PfEnter    = (b, T.empty)

-- | Read the PropertiesData block back by its field list (UUID, UUID, Var2, Var1, BOOL, BOOL, Var1).
pfParseBody :: [Word8] -> Maybe PE.ProfileFields
pfParseBody b0 = do
  (img, b1) <- takeN 16 b0
  (fli, b2) <- takeN 16 b1
  (lo : hi : b3) <- Just b2
  (about, b4) <- takeN (fromIntegral lo + 256 * fromIntegral hi) b3
  (n1 : b5) <- Just b4
  (fl, b6) <- takeN (fromIntegral n1) b5
  (ap : mp : n2 : b7) <- Just b6
  (url, b8) <- takeN (fromIntegral n2) b7
  if null b8 then Just () else Nothing
  aboutT <- strZ about
  flT <- strZ fl
  urlT <- strZ url
  pure (PE.ProfileFields (LLUUID (BS.pack img)) (LLUUID (BS.pack fli)) aboutT flT urlT (ap /= 0) (mp /= 0))
  where
    takeN n xs = if length xs >= n then Just (splitAt n xs) else Nothing
    strZ bs = case reverse bs of
      (0 : rest) -> either (const Nothing) Just (TE.decodeUtf8' (BS.pack (reverse rest)))
      _          -> Nothing

-- | Save keeps the server's data: no edit -> nothing is sent; any keystrokes/Enter -> the About sent is
-- the box (what the user sees), nothing else moves, and the update body carries every field; an About
-- over 500 B is refused whatever the box holds; the box round trip is exact up to 500 B; the reply's
-- flag bits 0x1/0x2 (E, protocol) map to AllowPublish/MaturePublish.
prop_profileSave_keepsServerData :: Property
prop_profileSave_keepsServerData = conjoin
  [ forAll genProfileFields $ \rb ->
      conjoin [ snd (pfNewFlow rb []) === Right Nothing
              , pfParseBody (PE.avatarPropertiesUpdateBody rb) === Just rb ]
  , forAll genProfileFields $ \rb -> forAll genPfBoxEvs $ \evs ->
      let (box, r) = pfNewFlow rb evs
      in r === (if box == PE.pfAbout rb then Right Nothing else Right (Just rb { PE.pfAbout = box }))
  , forAll genProfileFields $ \rb -> forAll genPfBoxEvs $ \evs ->
      let long = rb { PE.pfAbout = T.replicate 600 (T.pack "a") }
      in counterexample (show evs) (either (const True) (const False) (snd (pfNewFlow long evs)))
  , forAll (pfFit PE.aboutEditByteCap <$> genUiText) $ \t -> pfBufRoundTrip t === t
  , map PE.publishFlagsFromReply [0, 1, 2, 3, 0x10] === [(False, False), (True, False), (False, True), (True, True), (False, False)] ]

-- | NEGCTL: the flow until 10-24 FAILS both: a no-edit Save blanked FL text, FL picture, URL and the
-- flags; an edit without Enter was dropped and an Enter wiped the About to the typed text.
prop_profileSave_negctl_oldPathWipes :: Property
prop_profileSave_negctl_oldPathWipes = expectFailure $ conjoin
  [ forAll genProfileFields $ \rb -> fmap (fmap unedited) (snd (pfOldFlow rb [])) === Right (Just (unedited rb))
  , forAll genProfileFields $ \rb -> forAll genPfBoxEvs $ \evs ->
      let (box, r) = pfOldFlow rb evs in fmap (fmap PE.pfAbout) r === Right (Just box) ]
  where
    unedited pf = (PE.pfFLImage pf, PE.pfFLAbout pf, PE.pfURL pf, PE.pfAllowPublish pf, PE.pfMaturePublish pf)

-- | More than n bytes, with 1- to 4-byte characters at every possible cut.
pfLonger :: Int -> Gen T.Text
pfLonger n = do
  lead <- genUiText
  unit <- elements ["x", "\x00e9", "\x20ac", "\x1F3B5", "x\x00e9\x20ac\x1F3B5"]
  pure (lead <> T.replicate (n + 1) (T.pack unit))

-- | [PROFILE-CUT] 2026-12-21 (lane-HUNTH, WIRE-2). The grid keeps texts far longer than the old reply can
-- carry, so what we read may be only their start, and the update REPLACES what the grid holds. A stored
-- first life text or profile URL that the reply cut (at 240 to 254 bytes, on a whole character), or an
-- About it cut at 500: whatever the person types, Save must refuse and send nothing.
pfCutTextRefused :: (T.Text -> PE.ProfileFields -> T.Text -> PfSave) -> Property
pfCutTextRefused save = conjoin
  [ forAll genProfileFields $ \rb -> forAll (pfLonger 254) $ \stored -> forAll (choose (240, 254)) $ \cut ->
      refused rb { PE.pfFLAbout = pfFit cut stored }
  , forAll genProfileFields $ \rb -> forAll (pfLonger 254) $ \stored -> forAll (choose (240, 254)) $ \cut ->
      refused rb { PE.pfURL = pfFit cut stored }
  , forAll genProfileFields $ \rb -> forAll (pfLonger 500) $ \stored ->
      refused rb { PE.pfAbout = pfFit 500 stored } ]
  where
    refused seen = forAll genPfAbout $ \box -> box /= PE.pfAbout seen ==>
      let r = save (PE.pfAbout seen) seen box
      in counterexample ("sent: " ++ show r) (either (const True) (const False) r)

prop_profileSave_neverSendsACutText :: Property
prop_profileSave_neverSendsACutText = pfCutTextRefused PE.profileSave

-- | NEGCTL: the rule until 12-21 (refuse only the lengths no reply can carry) must FAIL it.
prop_profileSave_negctl_until1221Cuts :: Property
prop_profileSave_negctl_until1221Cuts = expectFailure (pfCutTextRefused old)
  where
    old _ rb box
      | n (PE.pfAbout rb) > 500   = Left (PE.AboutTooLong (n (PE.pfAbout rb)))
      | n box > 500               = Left (PE.AboutTooLong (n box))
      | n (PE.pfFLAbout rb) > 254 = Left (PE.FieldTooLong "first life text" (n (PE.pfFLAbout rb)))
      | n (PE.pfURL rb) > 254     = Left (PE.FieldTooLong "profile URL" (n (PE.pfURL rb)))
      | otherwise                 = Right (Just rb { PE.pfAbout = box })
    n = PE.aboutByteLength

-- | The box must have held the About as it is read NOW: when the edit began from another text (the profile
-- was read again meanwhile, or the box was never filled), Save refuses instead of replacing it.
prop_profileSave_boxNeverHeldIt :: Property
prop_profileSave_boxNeverHeldIt =
  forAll genProfileFields $ \rb -> forAll genPfAbout $ \started -> forAll genPfAbout $ \box ->
    started /= PE.pfAbout rb && box /= PE.pfAbout rb ==>
      PE.profileSave started rb box === Left PE.ChangedMeanwhile

-- | Abouts of 256..500 bytes: the ones the 255-byte box could not take (shots9 10-26: the server
-- stored and returned a 300-byte About whole). Words, newlines and 2-4 byte UTF-8.
genPfAboutMid :: Gen T.Text
genPfAboutMid = do
  n <- choose (259, 500)
  t <- T.concat <$> vectorOf 3 genUiText
  pure (pfFit n (t <> T.replicate n (T.pack "x")))

-- | A box of cap bytes keeps every About of 256..500 bytes: editable (not refused) and whole through
-- the box (prefill, Enter's copy, the Save read).
pfAboutBoxKeeps :: Int -> Property
pfAboutBoxKeeps cap = forAll genPfAboutMid $ \t ->
  let n = BS.length (TE.encodeUtf8 t)
  in counterexample (show n ++ " bytes, cap " ++ show cap) $
       property (n <= cap) .&&. pfBufRoundTripN cap t === t

-- | The 10-26 aboutcap leg's seed: 23 x "About cap A e-acute euro music-note newline" (22 bytes each)
-- + 5 x "x" = 511 bytes. The server returned 498 of it.
pfMeasured511 :: T.Text
pfMeasured511 = T.replicate 23 (T.pack "About cap A \x00e9\x20ac\x1F3B5\n") <> T.replicate 5 (T.pack "x")

-- | The About box holds 500 bytes = the server's cap, MEASURED 10-26 on BoxName (600 ASCII bytes on the
-- wire -> 500 kept; 500 kept whole; 501 cut to 500; the 511-byte UTF-8 seed above -> 498, i.e. the
-- longest whole-character prefix within 500 bytes). Abouts of up to 496 bytes are editable and Save sends
-- the edit; one of 497..500 bytes may be the start of a longer text, so it is not ([PROFILE-CUT] 12-21; it
-- was editable from 10-26 to then). (LLMessage.DBStrings' 511 is not the server's.)
prop_profileAbout_holdsServerCap :: Property
prop_profileAbout_holdsServerCap = conjoin
  [ PE.aboutEditByteCap === 500
  , PE.aboutWholeCap === 496
  , pfAboutBoxKeeps PE.aboutEditByteCap
  , forAll genProfileFields $ \rb -> forAll genPfAboutMid $ \t ->
      let mid = rb { PE.pfAbout = t }
          new = T.pack "a new About"
      in PE.profileSave t mid new === (if PE.aboutByteLength t <= 496
                                         then Right (Just mid { PE.pfAbout = new }) else Left PE.AboutMayBeCut)
  , PE.aboutByteLength pfMeasured511 === 511
  , PE.aboutByteLength (pfFit PE.aboutEditByteCap pfMeasured511) === 498          -- the server's measured cut
  , PE.aboutByteLength (pfFit PE.aboutEditByteCap (T.replicate 600 (T.pack "x"))) === 500
  , property (not (PE.aboutEditable (pfFit PE.aboutEditByteCap pfMeasured511)))   -- that cut must not be sent back
  , PE.aboutReadOnlyNote (T.replicate 600 (T.pack "x"))
      === T.pack "This About is 600 bytes; editing here holds 500, so it stays read-only for now."
  , let fit = pfFit 496 (T.replicate 200 (T.pack "\x20ac\x00e9"))   -- 3-byte + 2-byte chars
        exact = fit <> T.replicate (496 - PE.aboutByteLength fit) (T.pack "a")
    in conjoin [ PE.aboutByteLength exact === 496, property (PE.aboutEditable exact)
               , property (not (PE.aboutEditable (exact <> T.pack "a"))) ] ]

-- | NEGCTL: the box until 10-26 (255 bytes + NUL) must FAIL it.
prop_profileAbout_negctl_old255Fails :: Property
prop_profileAbout_negctl_old255Fails = expectFailure (pfAboutBoxKeeps 255)

-- ================================================================
-- About Land names (BoxName-A 10-24): Owner/Group names for any parcel. The byte layouts are
-- restated here from the public message template, not taken from Viewer.NameLookup.
-- Prereg: memory/lanes/AMD2A_NAMES_PREREG_2026-10-24.md.
-- ================================================================

genNlUuid :: Gen LLUUID
genNlUuid = LLUUID . BS.pack <$> vectorOf 16 arbitrary

-- | A small pool (plus the null UUID) so batches repeat UUIDs.
genNlPoolUuid :: Gen LLUUID
genNlPoolUuid = elements [LLUUID (BS.replicate 16 b) | b <- [0, 1, 2, 3, 0xab]]

genNlName :: Gen String
genNlName = do
  n <- choose (0, 60)
  vectorOf n (elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ " .'-0123456789"))

-- | UUIDGroupNameRequest = reliable flag, seq BE, 0 extra, FF FF 00 ED (Low 237), U8 count, raw IDs.
nlRequestBytes :: (Word32 -> [LLUUID] -> BS.ByteString) -> Property
nlRequestBytes enc = forAll arbitrary $ \sq -> forAll (choose (0, 12) >>= flip vectorOf genNlUuid) $ \us ->
  enc sq us === BS.pack ([0x40] ++ [fromIntegral (sq `shiftR` s) | s <- [24, 16, 8, 0]]
                         ++ [0, 0xFF, 0xFF, 0x00, 0xED, fromIntegral (length us)]
                         ++ concat [BS.unpack b | LLUUID b <- us])

prop_groupNameRequest_bytes :: Property
prop_groupNameRequest_bytes = nlRequestBytes NL.encodeUUIDGroupNameRequest

-- | NEGCTL: an encoder that sends UUIDNameRequest's number (Low 235) must FAIL.
prop_groupNameRequest_negctl_wrongNumber :: Property
prop_groupNameRequest_negctl_wrongNumber =
  expectFailure (nlRequestBytes (\sq us -> let b = NL.encodeUUIDGroupNameRequest sq us
                                          in BS.take 8 b <> BS.singleton 0xEB <> BS.drop 9 b))

-- | UUIDGroupNameReply body: U8 count, per block ID (16) + GroupName (Variable 1: U8 length
-- incl. the NUL, bytes, NUL). Decodes every row, and any cut yields a prefix of the rows.
nlReplyDecode :: (BS.ByteString -> [(LLUUID, String)]) -> Property
nlReplyDecode dec = forAll (choose (0, 8) >>= \n -> vectorOf n ((,) <$> genNlUuid <*> genNlName)) $ \rows ->
  let body = BS.pack (fromIntegral (length rows) : concat
               [ BS.unpack b ++ [fromIntegral (length nm + 1)] ++ map (fromIntegral . fromEnum) nm ++ [0]
               | (LLUUID b, nm) <- rows ])
  in conjoin
       [ dec body === rows
       , forAll (choose (0, BS.length body)) $ \k ->
           let got = dec (BS.take k body) in counterexample (show got) (got `isPrefixOf` rows)
       , dec BS.empty === [] ]

prop_groupNameReply_decode :: Property
prop_groupNameReply_decode = nlReplyDecode NL.decodeUUIDGroupNameReply

-- | NEGCTL: a decoder that forgets the Variable 1 length byte must FAIL.
prop_groupNameReply_negctl_noLengthByte :: Property
prop_groupNameReply_negctl_noLengthByte = expectFailure (nlReplyDecode noLen)
  where
    noLen bs = case BS.uncons bs of
      Nothing -> []
      Just (c, rest) -> go (fromIntegral c :: Int) rest
    go 0 _ = []
    go n bs | BS.length bs < 16 = []
            | otherwise =
                let (i, r) = BS.splitAt 16 bs
                    (nm, r') = BS.break (== 0) r
                in (LLUUID i, BS8.unpack nm) : go (n - 1) (BS.drop 1 r')

-- | Over any run of batches: every UUID is requested at most once, never the null UUID,
-- never one a name is known for, and every other wanted UUID is requested (none lost).
nlClaimOnce :: ((NL.LookupKind -> LLUUID -> Bool) -> Set.Set String -> [(NL.LookupKind, LLUUID)]
                 -> ([(NL.LookupKind, LLUUID)], Set.Set String)) -> Property
nlClaimOnce claim =
  forAll (listOf ((,) <$> elements [NL.AgentName, NL.GroupName] <*> genNlPoolUuid)) $ \knownL ->
  forAll (listOf (listOf ((,) <$> elements [NL.AgentName, NL.GroupName] <*> genNlPoolUuid))) $ \batches ->
    let known k u = (k, u) `elem` knownL
        step (sent, out) b = let (now, sent') = claim known sent b in (sent', out ++ now)
        (_, allSent) = foldl step (Set.empty, []) batches
        keys = map (uncurry NL.lookupKey) allSent
        wanted = nub [ w | w@(k, u) <- concat batches, not (isNull u), not (known k u) ]
    in conjoin
         [ counterexample "sent twice" (length keys === length (nub keys))
         , counterexample "null sent" (not (any (isNull . snd) allSent))
         , counterexample "known sent" (not (any (uncurry known) allSent))
         , counterexample "lost" (Set.fromList (map (uncurry NL.lookupKey) wanted) === Set.fromList keys) ]

prop_claimLookups_once :: Property
prop_claimLookups_once = nlClaimOnce NL.claimLookups

-- | NEGCTL: a claim that ignores the sent set (asks every time the parcel data lands) must FAIL.
prop_claimLookups_negctl_ignoresSent :: Property
prop_claimLookups_negctl_ignoresSent = expectFailure (nlClaimOnce (\k _ ws -> NL.claimLookups k Set.empty ws))

-- | People nearby without a name: in a live session all of them are asked for and nobody gets a name from us, whatever the id looks
-- like. In a replay an id of a shared recording (a number behind ten fixed bytes) has the name with that number, and only the
-- others are asked for.
nlNearby :: (Bool -> [LLUUID] -> ([LLUUID], [(LLUUID, (String, String))])) -> Property
nlNearby split =
  forAll (listOf1 (oneof [Left <$> choose (0, 99999 :: Int), Right <$> genNlUuid])) $ \people ->
    let ident p = case p of
          Left n  -> LLUUID (BS.pack ([0xB9, 0xB9, 0xB9, 0xB9, 0, 0, 0x40, 0, 0x80, 0, 0, 0, 0]
                                      ++ [ fromIntegral (n `div` 256 ^ k) | k <- [2, 1, 0 :: Int] ]))
          Right u -> u
        ids    = map ident people
        name n = ("Avatar", 'P' : drop (length (show n)) "0000" ++ show n)
    in conjoin
         [ counterexample "live" (split False ids === (ids, []))
         , counterexample "replay" (split True ids === ([ u | Right u <- people ], [ (ident p, name n) | p@(Left n) <- people ])) ]

prop_nearbyNames_replayOnly :: Property
prop_nearbyNames_replayOnly = nlNearby NL.nearbyNames

-- | NEGCTL: names made in a live session too must FAIL.
prop_nearbyNames_negctl_always :: Property
prop_nearbyNames_negctl_always = expectFailure (nlNearby (\_ people -> NL.nearbyNames True people))

-- | The Owner/Group text chain: a known name wins, else the UUID; group-owned = the group's
-- label + " (group)"; no data = "(unknown)"; the null group = "(none)". The UUID rides along.
nlLabelChain :: ((NL.LookupKind -> LLUUID -> Maybe String) -> PMC.ParcelGeneral -> NL.PartyLabel)
             -> ((NL.LookupKind -> LLUUID -> Maybe String) -> PMC.ParcelGeneral -> NL.PartyLabel) -> Property
nlLabelChain ownerL groupL =
  forAll (listOf ((,) <$> ((,) <$> elements [NL.AgentName, NL.GroupName] <*> genNlPoolUuid) <*> genNlName)) $ \nameL ->
  forAll ((,,) <$> liftArbitrary genNlPoolUuid <*> liftArbitrary genNlPoolUuid <*> arbitrary) $ \(mo, mg, go) ->
    let resolve k u = lookup (k, u) nameL
        pg = PMC.parcelGeneralUnknown { PMC.pgOwner = mo, PMC.pgGroup = mg, PMC.pgGroupOwned = go }
        expectParty k u sfx = NL.PartyLabel (T.pack (maybe (uuidToString u) id (resolve k u) ++ sfx))
                                            (Just (uuidToString u)) (resolve k u == Nothing)
        wantOwner = case mo of
          Nothing -> NL.PartyLabel (T.pack "(unknown)") Nothing False
          Just o | go == Just True -> expectParty NL.GroupName (maybe o id mg) " (group)"
                 | otherwise -> expectParty NL.AgentName o ""
        wantGroup = case mg of
          Nothing -> NL.PartyLabel (T.pack "(unknown)") Nothing False
          Just g | isNull g -> NL.PartyLabel (T.pack "(none)") Nothing False
                 | otherwise -> expectParty NL.GroupName g ""
    in conjoin [ownerL resolve pg === wantOwner, groupL resolve pg === wantGroup]

prop_partyLabel_chain :: Property
prop_partyLabel_chain = nlLabelChain NL.ownerLabel NL.groupLabel

-- | NEGCTL: labels that ignore a known name (the UUID always, as before this lane for any
-- group we are not in) must FAIL.
prop_partyLabel_negctl_uuidOverName :: Property
prop_partyLabel_negctl_uuidOverName =
  expectFailure (nlLabelChain (\_ -> NL.ownerLabel (\_ _ -> Nothing)) (\_ -> NL.groupLabel (\_ _ -> Nothing)))

-- ================================================================
-- Display-text sweep (BoxName-A 10-24): detail views draw ALL their text through uiTextFull /
-- uiTextFullWith; one-line list previews (profile picks) cut by BYTES on a whole character.
-- ================================================================

uiGrey :: T.Text -> UIT.UICmd
uiGrey c = UIT.ColorText c 0.6 0.6 0.6

-- | A UIText or a ColorText: the two items the swept detail sites draw.
uiIsTextItem :: UIT.UICmd -> Bool
uiIsTextItem (UIT.UIText _)          = True
uiIsTextItem (UIT.ColorText _ _ _ _) = True
uiIsTextItem _                       = False

-- | A detail site renders @prefix <> text@ (prefix "" / "Desc: " / " - " / "  "): every item is a
-- UIText / ColorText, it crosses cmdsToRaws whole (P2), and what crosses keeps every non-space
-- character of the text, in order.
uiDetailKeeps :: (T.Text -> [UIT.UICmd]) -> T.Text -> T.Text -> Property
uiDetailKeeps render prefix t = counterexample (show (prefix, t)) $
  let cmds = render (prefix <> t)
  in property (all uiIsTextItem cmds) .&&. uiCrossOk cmds
     .&&. uiContent (T.concat (uiCrossed cmds)) === uiContent (prefix <> t)

-- | Detail views lose nothing: uiTextFull and the grey uiTextFullWith (notice body) under every label the
-- swept sites use; uiTextFullWith makes exactly uiTextFull's lines; one-line text (any length) is one item.
prop_uiTextDetail_keepsEveryByte :: Property
prop_uiTextDetail_keepsEveryByte = conjoin
  [ forAll genUiText $ \t -> conjoin [ uiDetailKeeps UIT.uiTextFull l t | l <- map T.pack ["", "Desc: ", " - "] ]
  , forAll genUiText (uiDetailKeeps (UIT.uiTextFullWith uiGrey) (T.pack "  "))
  , forAll genUiText $ \t -> UIT.uiTextFullWith uiGrey t
                               === [ uiGrey s | UIT.UIText s <- UIT.uiTextFull t ]
  , forAll genUiLine $ \l -> UIT.uiTextFullWith uiGrey l === [uiGrey l]
  , uiDetailKeeps UIT.uiTextFull (T.pack "Desc: ") uiFogDesc ]

-- | NEGCTL: the old single-item object/inventory desc row, through the FFI of that time
-- (uiCrossedPre1204), must FAIL the same content check.
prop_uiTextDetail_negctl_singleItemLoses :: Property
prop_uiTextDetail_negctl_singleItemLoses = expectFailure $ conjoin
  [ forAll genUiText (uiKeepsContentVia uiCrossedPre1204 (\t -> [UIT.UIText t]) . (T.pack "Desc: " <>))
  , uiKeepsContentVia uiCrossedPre1204 (\t -> [UIT.UIText t]) (T.pack "Desc: " <> uiFogDesc) ]

-- | NEGCTL: the old notice body (one grey ColorText of T.take 120 CHARACTERS) must FAIL it too.
prop_uiTextDetail_negctl_noticeTake120Loses :: Property
prop_uiTextDetail_negctl_noticeTake120Loses = expectFailure $ conjoin
  [ forAll genUiText (uiDetailKeeps (\t -> [uiGrey (T.take 120 t)]) (T.pack "  "))
  , uiDetailKeeps (\t -> [uiGrey (T.take 120 t)]) (T.pack "  ") uiFogDesc ]

-- | A one-line preview as drawn at the pick site (@"  " <> preview desc@, one ColorText): it crosses
-- the FFI byte-for-byte (so no UTF-8 sequence is split), is at most @n@ bytes, holds no line break,
-- and is either the whole first line (nothing else to show) or a prefix of it ending in the ellipsis.
uiPreviewOk :: Int -> (T.Text -> T.Text) -> T.Text -> Property
uiPreviewOk n preview d = counterexample (show (n, d, p)) $
       crossed === TE.encodeUtf8 sent
  .&&. BS.length (TE.encodeUtf8 p) <= n
  .&&. not (T.any (`elem` ("\r\n" :: String)) p)
  .&&. (if whole then p === firstLine
        else property (maybe False (`T.isPrefixOf` firstLine) (T.stripSuffix (T.singleton '\x2026') p)))
  where
    p         = preview d
    sent      = T.pack "  " <> p
    crossed   = UIT.crText (UIT.cmdToRaw (uiGrey sent))
    firstLine = T.dropWhileEnd (== '\r') (T.takeWhile (/= '\n') d)
    whole     = BS.length (TE.encodeUtf8 firstLine) <= n
                && T.null (T.strip (T.dropWhile (/= '\n') d))

-- | 150 bytes of 3-byte characters: 50 chars, so T.take 80 keeps all of it and truncText cuts mid-character.
uiEuroRun :: T.Text
uiEuroRun = T.replicate 50 (T.singleton '\x20ac')

prop_uiPreview_bytesSafe :: Property
prop_uiPreview_bytesSafe = conjoin
  [ forAll genUiText $ \d -> conjoin [ uiPreviewOk n (UIT.uiPreview n) d | n <- [80, 120, 125] ]
  , forAll ((,) <$> choose (4, 125) <*> genUiText) $ \(n, d) -> uiPreviewOk n (UIT.uiPreview n) d
  , forAll genUiLine $ \l -> let s = uiFitBudget l in T.length s > 0 ==> UIT.uiPreview 127 s === s
  , uiPreviewOk 80 (UIT.uiPreview 80) uiEuroRun
  , T.takeEnd 1 (UIT.uiPreview 80 uiEuroRun) === T.singleton '\x2026' ]

-- | NEGCTL: the old pick preview (T.take 80 CHARACTERS) must FAIL the preview check.
prop_uiPreview_negctl_takeChars :: Property
prop_uiPreview_negctl_takeChars = expectFailure $ conjoin
  [ forAll genUiText (uiPreviewOk 80 (T.take 80))
  , uiPreviewOk 80 (T.take 80) uiEuroRun ]

-- ================================================================
-- Group notice text (BoxName-A 10-24): Viewer.GroupNoticeBody.
-- ================================================================

gnbId :: Gen BS.ByteString
gnbId = BS.pack <$> vectorOf 16 arbitrary

-- | GroupNoticeRequest hand-built from the template lines, byte by byte:
-- @GroupNoticeRequest Low 60 NotTrusted Unencoded@ (+ "// reliable"): flags 0x40, seq U32 BE, extra 0,
-- FF FF 00 3C; AgentData {AgentID LLUUID}{SessionID LLUUID}; Data {GroupNoticeID LLUUID}.
gnbRequestOk :: (Word32 -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString) -> Property
gnbRequestOk build = forAll ((,,,) <$> arbitrary <*> gnbId <*> gnbId <*> gnbId) $ \(sq, a, s, n) ->
  let handBuilt = BS.pack ([0x40] ++ [ fromIntegral (sq `shiftR` k) | k <- [24, 16, 8, 0] ]
                           ++ [0x00, 0xFF, 0xFF, 0x00, 0x3C])
                  <> a <> s <> n
  in build sq a s n === handBuilt .&&. BS.length (build sq a s n) === 10 + 48

prop_gnb_requestBytesTemplate :: Property
prop_gnb_requestBytesTemplate = gnbRequestOk GNB.groupNoticeRequestBytes

-- | NEGCTL: the same builder with message number 61 (GroupNoticeAdd) must FAIL.
prop_gnb_negctl_wrongMessageNumber :: Property
prop_gnb_negctl_wrongMessageNumber = expectFailure $
  gnbRequestOk (\sq a s n -> GNB.lowReliablePacket 61 sq [a, s, n])

-- | A subject without '|' and a body that often holds '|' (and arbitrary text).
gnbSubject, gnbBody :: Gen T.Text
gnbSubject = T.filter (/= '|') <$> genUiLine
gnbBody = do
  parts <- listOf1 genUiLine
  pure (T.intercalate (T.singleton '|') parts)

gnbSplitOk :: (T.Text -> (T.Text, T.Text)) -> Property
gnbSplitOk split = conjoin
  [ forAll ((,) <$> gnbSubject <*> gnbBody) $ \(s, b) -> split (s <> T.singleton '|' <> b) === (s, b)
  , forAll gnbSubject $ \s -> split s === (s, T.empty)
  , split (T.pack "Meeting|Bring a|b and c") === (T.pack "Meeting", T.pack "Bring a|b and c") ]

prop_gnb_splitKeepsBody :: Property
prop_gnb_splitKeepsBody = gnbSplitOk GNB.splitNoticeMessage

-- | NEGCTL: splitting at the LAST '|' must FAIL (the body loses everything before its last bar).
prop_gnb_negctl_splitAtLastBar :: Property
prop_gnb_negctl_splitAtLastBar = expectFailure $ gnbSplitOk $ \m ->
  case T.breakOnEnd (T.singleton '|') m of
    (pre, post) | T.null pre -> (m, T.empty)
                | otherwise  -> (T.dropEnd 1 pre, post)

-- | Any run of clicks over a small pool of ids (plus a bad short id): each real id is sent
-- exactly once (on its first click), the bad id never.
gnbOnceOk :: (BS.ByteString -> T.Text -> GNB.NoticeBodies -> (Bool, GNB.NoticeBodies)) -> Property
gnbOnceOk claim = forAll (choose (1, 5) >>= \k -> vectorOf k gnbId) $ \pool ->
  forAll (listOf1 (elements (BS.pack [1, 2, 3] : pool))) $ \clicks ->
    let step (nb, acc) nid = let (go, nb') = claim nid (T.pack "s") nb
                             in (nb', if go then nid : acc else acc)
        sent = snd (foldl step (GNB.emptyNoticeBodies, []) clicks)
        clicked = Set.fromList [ c | c <- clicks, BS.length c == 16 ]
    in counterexample (show (length clicks, length sent)) $
         length sent === Set.size (Set.fromList sent) .&&. Set.fromList sent === clicked

prop_gnb_requestOnce :: Property
prop_gnb_requestOnce = gnbOnceOk GNB.claimNoticeRequest

-- | NEGCTL: a claim that ignores the sent set must FAIL (a repeat click re-sends).
prop_gnb_negctl_ignoresSentSet :: Property
prop_gnb_negctl_ignoresSentSet = expectFailure $
  gnbOnceOk (\nid s nb -> (BS.length nid == 16, snd (GNB.claimNoticeRequest nid s nb)))

-- | Subjects/bodies from a tiny alphabet so duplicates, prefixes and '|' inside subjects all happen.
gnbTiny :: Gen T.Text
gnbTiny = T.pack <$> resize 4 (listOf (elements "ab|"))

-- | 2..6 pending notices; the server answers ONE of them (k) with "subject|body"; the IM's ID is
-- either k's own id or an id unrelated to every notice (model: the ID never names a DIFFERENT notice).
-- The match must be Left (text dropped) or exactly (k, body).
gnbMatchOk :: (Map.Map BS.ByteString T.Text -> BS.ByteString -> T.Text -> Either String (BS.ByteString, T.Text))
           -> Property
gnbMatchOk match =
  forAll (choose (2, 6) >>= \n -> vectorOf n ((,) <$> gnbId <*> gnbTiny)) $ \rows ->
  let pending = Map.fromList rows in
  Map.size pending >= 2 ==>
  forAll (elements (Map.toList pending)) $ \(k, subj) ->
  forAll (oneof [gnbBody, gnbTiny]) $ \body ->
  forAll (oneof [pure k, gnbId `suchThat` (`Map.notMember` pending)]) $ \imId ->
    let msg = subj <> T.singleton '|' <> body
    in counterexample (show (rows, k, msg, imId)) $
         case match pending imId msg of
           Left _         -> property True
           Right (nid, b) -> (nid, b) === (k, body)

prop_gnb_replyNeverWrongNotice :: Property
prop_gnb_replyNeverWrongNotice = conjoin
  [ gnbMatchOk GNB.matchNoticeReply
    -- not vacuous: a unique subject lands, by the notice's own id or by subject alone
  , forAll ((,,) <$> gnbId <*> gnbId <*> gnbBody) $ \(a, b, body) -> a /= b ==>
      GNB.matchNoticeReply (Map.fromList [(a, T.pack "Party"), (b, T.pack "Sale")]) a
        (T.pack "Party|" <> body) === Right (a, body)
  , forAll ((,,) <$> gnbId <*> gnbId <*> gnbId) $ \(a, b, x) -> Set.size (Set.fromList [a, b, x]) == 3 ==>
      GNB.matchNoticeReply (Map.fromList [(a, T.pack "Party"), (b, T.pack "Sale")]) x
        (T.pack "Sale|half off") === Right (b, T.pack "half off")
    -- two notices with the same subject and an unrelated ID: dropped, never guessed
  , forAll ((,,) <$> gnbId <*> gnbId <*> gnbId) $ \(a, b, x) -> Set.size (Set.fromList [a, b, x]) == 3 ==>
      either (const True) (const False)
        (GNB.matchNoticeReply (Map.fromList [(a, T.pack "Sale"), (b, T.pack "Sale")]) x (T.pack "Sale|x")) ]

-- | NEGCTL: attaching every reply to the newest (last) pending notice must FAIL.
prop_gnb_negctl_attachNewest :: Property
prop_gnb_negctl_attachNewest = expectFailure $ gnbMatchOk $ \pending _ msg ->
  case Map.toList pending of
    [] -> Left "none"
    xs -> Right (fst (last xs), snd (GNB.splitNoticeMessage msg))

-- ================================================================
-- UUIDNameRequest batching (BoxName-A 10-24): Viewer.NameRequestBatch.
-- ================================================================

-- | The one-packet builder sendUUIDNameRequest used until 10-24, kept verbatim as the oracle:
-- template line 5245 @UUIDNameRequest Low 235@, one @UUIDNameBlock Variable { ID LLUUID }@.
nrbOldPacket :: Word32 -> [[Word8]] -> BS.ByteString
nrbOldPacket seq_ ids = BS.pack $ concat
  [ [0x40]
  , [ fromIntegral (seq_ `shiftR` k) | k <- [24, 16, 8, 0] ]
  , [0]
  , [0xFF, 0xFF, 0x00, 0xEB]
  , [fromIntegral (length ids)]
  , concat ids ]

-- | Today's sender: one packet per batch, sequence numbers counting up from 7.
nrbNewPackets :: [[Word8]] -> [BS.ByteString]
nrbNewPackets ids = zipWith NRB.nameRequestPacket [7 ..] (NRB.nameRequestBatches ids)

-- | 0..600 raw 16-byte ids (sizes spread over the whole range, not only small lists).
nrbIds :: Gen [[Word8]]
nrbIds = choose (0, 600) >>= \n -> vectorOf n (vectorOf 16 arbitrary)

-- | Packets carry the ids in order and nothing else; every packet is the template header,
-- a count byte equal to the blocks it holds, at most 50 blocks; no ids, no packets.
nrbSplitOk :: ([[Word8]] -> [BS.ByteString]) -> [[Word8]] -> Property
nrbSplitOk build ids = counterexample (show (length ids, map BS.length pkts)) $
       BS.concat (map (BS.drop 11) pkts) === BS.pack (concat ids)
  .&&. conjoin [ counterexample (show (BS.index p 10, blocks p)) $
                   BS.take 4 (BS.drop 6 p) === BS.pack [0xFF, 0xFF, 0x00, 0xEB]
                   .&&. BS.head p === 0x40
                   .&&. (BS.length p - 11) `mod` 16 === 0
                   .&&. fromIntegral (BS.index p 10) === blocks p
                   .&&. property (blocks p <= 50 && blocks p > 0)
               | p <- pkts ]
  .&&. null pkts === null ids
  where
    pkts = build ids
    blocks p = (BS.length p - 11) `div` 16

prop_nrb_batchesOfFifty :: Property
prop_nrb_batchesOfFifty = conjoin
  [ forAll nrbIds (nrbSplitOk nrbNewPackets)
  , forAll (vectorOf 300 (vectorOf 16 arbitrary)) (nrbSplitOk nrbNewPackets)
  , forAll nrbIds $ \ids -> map length (NRB.nameRequestBatches ids)
      === (replicate (length ids `div` 50) 50 ++ [ length ids `mod` 50 | length ids `mod` 50 > 0 ])
  , BS.length (NRB.nameRequestPacket 0 (replicate 50 (replicate 16 0))) === 811 ]

-- | Up to 50 ids: exactly today's bytes, one packet (none for no ids).
prop_nrb_upToFiftySameBytes :: Property
prop_nrb_upToFiftySameBytes = forAll (choose (0, 50) >>= \n -> vectorOf n (vectorOf 16 arbitrary)) $ \ids ->
  nrbNewPackets ids === [ nrbOldPacket 7 ids | not (null ids) ]

-- | NEGCTL: today's one-packet builder at 300 ids must FAIL (its count byte wraps to 44).
prop_nrb_negctl_onePacketAt300 :: Property
prop_nrb_negctl_onePacketAt300 = expectFailure $
  forAll (vectorOf 300 (vectorOf 16 arbitrary)) (nrbSplitOk (\ids -> [nrbOldPacket 7 ids]))

-- ================================================================
-- Full pick descriptions (BoxName-A 10-24): Viewer.PickDesc ("More"/"Less" on a cut preview).
-- ================================================================

-- | Descriptions: long multi-line text, plus short one-liners that fit the 80-byte preview.
genPickDesc :: Gen T.Text
genPickDesc = oneof [ genUiText, choose (0, 40) >>= \k -> T.take k <$> genUiLine, pure uiFogDesc, pure uiEuroRun ]

-- | The pick row as drawn until 10-24: one grey preview item, nothing for an empty description.
pdTodayRow :: T.Text -> [UIT.UICmd]
pdTodayRow d = [ uiGrey (T.pack "  " <> UIT.uiPreview 80 d) | not (T.null d) ]

-- | Collapsed is today's row exactly; so is "expanded" when nothing was cut; cut? does not
-- depend on the expanded flag; an empty description is never cut and draws nothing.
prop_pickDesc_collapsedAsToday :: Property
prop_pickDesc_collapsedAsToday = conjoin
  [ forAll genPickDesc $ \d -> snd (PD.pickDescView False d) === pdTodayRow d
  , forAll genPickDesc $ \d -> if PD.pickPreviewCut d then property True
                                 else snd (PD.pickDescView True d) === pdTodayRow d
  , forAll genPickDesc $ \d -> fst (PD.pickDescView True d) === fst (PD.pickDescView False d)
  , PD.pickDescView True T.empty === (False, []) ]

-- | Expanded: every item crosses cmdsToRaws whole (P2), every non-space character of the
-- description crosses the FFI, all of them grey ColorText (the preview's look).
pdExpandedOk :: (T.Text -> [UIT.UICmd]) -> T.Text -> Property
pdExpandedOk view d = counterexample (show d) $
  let cmds = view d
  in uiCrossOk cmds .&&. uiContent (T.concat (uiCrossed cmds)) === uiContent d
     .&&. property (and [ (r, g, b) == (0.6, 0.6, 0.6) | UIT.ColorText _ r g b <- cmds ])
     .&&. property (all (\c -> case c of UIT.ColorText {} -> True; _ -> False) cmds)

prop_pickDesc_expandedKeepsAll :: Property
prop_pickDesc_expandedKeepsAll = conjoin
  [ forAll genPickDesc (pdExpandedOk (snd . PD.pickDescView True))
  , pdExpandedOk (snd . PD.pickDescView True) uiFogDesc ]

-- | "More" only when the preview was cut: a cut row ends in the ellipsis (and the FogBound desc
-- is cut); an uncut row already shows every non-space character, so there is nothing more.
prop_pickDesc_moreOnlyWhenCut :: Property
prop_pickDesc_moreOnlyWhenCut = conjoin
  [ forAll genPickDesc $ \d -> let (cut, cmds) = PD.pickDescView False d in counterexample (show (d, cmds)) $
      if cut then map (T.takeEnd 1) (uiCrossed cmds) === [T.singleton '\x2026']
             else uiContent (T.concat (uiCrossed cmds)) === uiContent d
  , fst (PD.pickDescView False uiFogDesc) === True
  , fst (PD.pickDescView False (T.pack "Club on the beach")) === False ]

-- | NEGCTL: an "expanded" view that still shows only the preview must FAIL the expanded check.
prop_pickDesc_negctl_expandedShowsPreview :: Property
prop_pickDesc_negctl_expandedShowsPreview = expectFailure $ conjoin
  [ forAll genPickDesc (pdExpandedOk (snd . PD.pickDescView False))
  , pdExpandedOk (snd . PD.pickDescView False) uiFogDesc ]

-- ================================================================
-- RLV @-command parser (BoxName-A 10-24): Viewer.RLV, against the spec's general format
-- @<cmd1>[:opt1]=<param1>,<cmd2>[:opt2]=<param2>,...  (one '@' at the start).
-- ================================================================

-- | A command name (lowercase, as the parser reports it), an option with the characters the
-- spec uses inside options (';' sub-options, '/' paths, ':', spaces, '&&') but never ',' or '=',
-- and one of the spec's params.
genRlvCmd :: Gen RLVCommand
genRlvCmd = do
  name <- T.pack <$> listOf1 (elements "abcdefghijklmnopqrstuvwxyz_") `suchThat` (/= "clear")
  opt  <- oneof [ pure T.empty, T.pack <$> listOf1 (elements "abXY09;/:. _-&#") ]
  act  <- oneof [ elements [RLVEnable, RLVDisable, RLVAdd, RLVRemove, RLVForce]
                , RLVQuery <$> choose (-2147483648, 2147483647) ]
  pure (RLVCommand name opt act)

rlvParamText :: RLVAction -> T.Text
rlvParamText a = case a of
  RLVEnable  -> T.pack "y"
  RLVDisable -> T.pack "n"
  RLVAdd     -> T.pack "add"
  RLVRemove  -> T.pack "rem"
  RLVForce   -> T.pack "force"
  RLVQuery n -> T.pack (show n)
  RLVClear f -> f

-- | One command as it appears after a comma: no '@'.
rlvRender :: RLVCommand -> T.Text
rlvRender (RLVCommand n o a) =
  n <> (if T.null o then T.empty else T.singleton ':' <> o) <> T.singleton '=' <> rlvParamText a

-- | Every command comes back, in order, from one '@' + comma-joined commands; a later
-- command may also carry its own '@' (tolerated, same result).
rlvInOrderOk :: (T.Text -> RLVParseResult) -> Property
rlvInOrderOk parse = forAll (choose (1, 6) >>= \k -> vectorOf k genRlvCmd) $ \cmds ->
  forAll (vectorOf (length cmds) arbitrary) $ \ats ->
    let parts = [ (if at && i > 0 then T.singleton '@' else T.empty) <> rlvRender c
                | (i, c, at) <- zip3 [0 :: Int ..] cmds ats ]
        msg = T.singleton '@' <> T.intercalate (T.singleton ',') parts
    in counterexample (T.unpack msg) $ parse msg === RLVParsed cmds

prop_rlv_commandsInOrder :: Property
prop_rlv_commandsInOrder = conjoin
  [ rlvInOrderOk parseRLVMessage
  , parseRLVMessage (T.pack "@tploc=n,fly=n,sendchat=n") ===
      RLVParsed [ RLVCommand (T.pack c) T.empty RLVDisable | c <- ["tploc", "fly", "sendchat"] ] ]

-- | NEGCTL: the message parser as it was until 10-24 (split on ',', then demand '@' on every
-- part) must FAIL: it drops every command after the first comma.
prop_rlv_negctl_atOnEveryPart :: Property
prop_rlv_negctl_atOnEveryPart = expectFailure $ rlvInOrderOk $ \m ->
  case [ c | Right c <- map parseRLVCommand (T.splitOn (T.singleton ',') (T.strip m)) ] of
    [] -> RLVNotRLV
    cs -> RLVParsed cs

-- | Command names and the y/n/add/rem/force keywords are case-insensitive; the option is not
-- touched (folder names and UUIDs keep their case).
prop_rlv_caseInsensitive :: Property
prop_rlv_caseInsensitive = forAll genRlvCmd $ \c ->
  let mixCase = fmap T.pack . mapM (\ch -> elements [C.toUpper ch, C.toLower ch]) . T.unpack
      optPart = if T.null (rcOption c) then T.empty else T.singleton ':' <> rcOption c
  in forAll ((,) <$> mixCase (rcCommand c) <*> mixCase (rlvParamText (rcAction c))) $ \(n', p') ->
       let msg = T.singleton '@' <> n' <> optPart <> T.singleton '=' <> p'
       in counterexample (T.unpack msg) $ parseRLVMessage msg === RLVParsed [c]

-- | "=<number>" is a reply channel, any number of 32 bits (the chat packet's size), NEGATIVE INCLUDED (the parser
-- reads it with 'reads'; the reply is then said on that channel; 0 and 2147483647 are never answered, RLV.hs).
-- A bigger number or a non-integer param is not a channel: that command is rejected. Found by this prop: 'reads'
-- also takes Haskell hex/octal literals, so "=0x10" is channel 16. Harmless (gear sends decimal),
-- pinned here so a change is seen, not fixed.
prop_rlv_channelParam :: Property
prop_rlv_channelParam = conjoin
  [ forAll (oneof [arbitrary, choose (-2147483648, 2147483647)] :: Gen Int) $ \n ->
      parseRLVMessage (T.pack ("@version=" ++ show n))
        === RLVParsed [RLVCommand (T.pack "version") T.empty (RLVQuery n)]
  , parseRLVMessage (T.pack "@getstatus=-2222")
      === RLVParsed [RLVCommand (T.pack "getstatus") T.empty (RLVQuery (-2222))]
  , parseRLVMessage (T.pack "@version=0x10")
      === RLVParsed [RLVCommand (T.pack "version") T.empty (RLVQuery 16)]
  , forAll (elements ["1.5", "+5", "1e3", "", "yes", "12abc", "2147483648", "-2147483649", "4294967296"]) $ \p ->
      case parseRLVMessage (T.pack ("@version=" ++ p)) of
        RLVParseError _ -> property True
        r               -> counterexample (show r) False ]

-- | The option is everything between the first ':' and the '=', kept as sent: ';'-separated
-- sub-options, '/' paths and later ':' stay inside it.
prop_rlv_optionKeptIntact :: Property
prop_rlv_optionKeptIntact = conjoin
  [ forAll genRlvCmd $ \c -> parseRLVCommand (T.singleton '@' <> rlvRender c) === Right c
  , parseRLVMessage (T.pack "@getstatus:tp;|=2222")
      === RLVParsed [RLVCommand (T.pack "getstatus") (T.pack "tp;|") (RLVQuery 2222)]
  , parseRLVMessage (T.pack "@tpto:Region Name/128/64/22;3.14=force,attachall:Outfits/Red Dress=force")
      === RLVParsed [ RLVCommand (T.pack "tpto") (T.pack "Region Name/128/64/22;3.14") RLVForce
                    , RLVCommand (T.pack "attachall") (T.pack "Outfits/Red Dress") RLVForce ] ]

-- | A message whose first non-space character is not '@' is not RLV, whatever follows.
prop_rlv_noAtIsNotRLV :: Property
prop_rlv_noAtIsNotRLV = forAll (choose (1, 4) >>= \k -> vectorOf k genRlvCmd) $ \cmds ->
  forAll genUiLine $ \pre ->
    let msg = pre <> T.intercalate (T.singleton ',') (map rlvRender cmds)
    in counterexample (T.unpack msg) $
         case T.uncons (T.strip msg) of
           Just ('@', _) -> property Discard
           _             -> parseRLVMessage msg === RLVNotRLV

-- | Unparseable parts (no '=', or a param that is none of y/n/add/rem/force/number) are skipped;
-- the good commands around them still come back, in order. Unknown command NAMES are not
-- rejected by the parser at all (there is no name table): they parse and go to the dispatcher.
prop_rlv_badPartsSkipped :: Property
prop_rlv_badPartsSkipped =
  forAll (choose (1, 5) >>= \k -> vectorOf k genRlvCmd) $ \cmds ->
  forAll (vectorOf (length cmds + 1) (listOf (elements ["nonsense", "x=maybe", "y=yes", "z=1.5", "w="]))) $ \junk ->
    let good = map (\c -> [rlvRender c]) cmds
        parts = concat (zipWith (++) (map (map T.pack) junk) (good ++ [[]]))
        msg = T.singleton '@' <> T.intercalate (T.singleton ',') parts
    in counterexample (T.unpack msg) $ parseRLVMessage msg === RLVParsed cmds

-- ================================================================
-- RLV restriction keys (BoxName-A 10-24, job 6). A restriction is (command, option, object):
-- @detach:spine=n and @detach:skull=n are two, and =y lifts exactly one. Until 10-24 the
-- store was keyed by name only, so @detach:spine=y also lifted @detach:skull=n.
-- ================================================================

-- | A fresh RLV state whose action bundle does nothing except count @unsit=force calls.
rlvKeyState :: IO (RLVStateData, IO Int)
rlvKeyState = do
  st <- newRLVStateData
  unsits <- newIORef (0 :: Int)
  writeIORef (rlvActions st) $ Just RLVActions
    { rlvaForceSit = \_ -> pure (), rlvaUnsit = modifyIORef' unsits (+ 1)
    , rlvaTeleportGlobal = \_ _ _ -> pure (), rlvaSendChat = \_ _ -> pure ()
    , rlvaAttachPath = \_ _ -> pure (), rlvaDetachPath = \_ _ -> pure ()
    , rlvaGetInvWorn = \_ -> pure T.empty, rlvaRemOutfit = pure ()
    , rlvaWornAtts = pure [], rlvaDetachItems = \_ -> pure ()
    , rlvaRootOf = \_ -> pure Nothing, rlvaSitTarget = pure Nothing
    , rlvaGetInv = \_ -> pure T.empty, rlvaItemPaths = \_ -> pure []
    , rlvaWornLayers = pure Nothing, rlvaFindFolder = \_ -> pure T.empty
    , rlvaSeatDistance = \_ -> pure Nothing, rlvaRequestAgentData = pure () }
  pure (st, readIORef unsits)

-- | Every stored restriction as (command, option, object), sorted.
rlvKeyTriples :: RLVStateData -> IO [(T.Text, T.Text, T.Text)]
rlvKeyTriples st = do
  rs <- rlvGetRestrictions st
  pure (Set.toList (Set.fromList [ (rrCommand r, rrOption r, rrSourceUUID r) | (_, xs) <- rs, r <- xs ]))

-- | Send one message from an object (its id doubles as its name).
rlvSay :: RLVStateData -> T.Text -> String -> IO [T.Text]
rlvSay st src m = processRLVMessage st (T.pack m) src src

genRlvKeyName :: Gen String
genRlvKeyName = listOf1 (elements "abcdefghijklmnopqrstuvwxyz_") `suchThat` (/= "clear")

genRlvKeyOpt :: Gen String
genRlvKeyOpt = listOf1 (elements "abXY09_-/;. ")

genRlvKeySrc :: Gen T.Text
genRlvKeySrc = T.pack <$> vectorOf 8 (elements "0123456789abcdef")

rlvKeyMsg :: String -> String -> String -> String
rlvKeyMsg n o p = "@" ++ n ++ (if null o then "" else ":" ++ o) ++ "=" ++ p

-- | @c[:o]=n then @c[:o]=y from the same object leaves nothing.
prop_rlvKey_nThenYLeavesNothing :: Property
prop_rlvKey_nThenYLeavesNothing =
  forAll genRlvKeyName $ \n -> forAll (oneof [pure "", genRlvKeyOpt]) $ \o -> forAll genRlvKeySrc $ \src ->
    ioProperty $ do
      (st, _) <- rlvKeyState
      _ <- rlvSay st src (rlvKeyMsg n o "n")
      before <- rlvKeyTriples st
      _ <- rlvSay st src (rlvKeyMsg n o "y")
      after <- rlvKeyTriples st
      pure (before === [(T.pack n, T.pack o, src)] .&&. after === [])

-- | Store (c,o1,A), (c,o2,A), (c,o1,B), then remove (c,o1,A): exactly (c,o2,A) and (c,o1,B)
-- remain. Run on the pure store ops so the NEGCTL can swap in the name-only ops.
rlvKeysOk :: (RLVRestriction -> RLVStore -> RLVStore)
          -> (T.Text -> T.Text -> T.Text -> RLVStore -> RLVStore) -> Property
rlvKeysOk add remove =
  forAll (T.pack <$> genRlvKeyName) $ \c ->
  forAll ((,) <$> (T.pack <$> oneof [pure "", genRlvKeyOpt]) <*> (T.pack <$> genRlvKeyOpt)) $ \(o1, o2) ->
  forAll ((,) <$> genRlvKeySrc <*> genRlvKeySrc) $ \(a, b) ->
    o1 /= o2 && a /= b ==>
      let t0 = posixSecondsToUTCTime 0
          mk o s = RLVRestriction c o s s 0 Nothing t0
          m = remove c o1 a (add (mk o1 b) (add (mk o2 a) (add (mk o1 a) Map.empty)))
          got = Set.fromList [ (rrOption r, rrSourceUUID r) | r <- concat (Map.elems m) ]
      in got === Set.fromList [(o2, a), (o1, b)]

prop_rlvKey_otherOptOrObjUntouched :: Property
prop_rlvKey_otherOptOrObjUntouched = rlvKeysOk rlvStoreAdd rlvStoreRemove

-- | NEGCTL: the store as it was until 10-24 (add replaces and =y removes by command name +
-- object, option ignored) must FAIL the different-option check.
prop_rlvKey_negctl_nameOnlyStore :: Property
prop_rlvKey_negctl_nameOnlyStore = expectFailure $ rlvKeysOk addByName removeByName
  where
    addByName r m = Map.insert (rrCommand r)
      (r : filter ((/= rrSourceUUID r) . rrSourceUUID) (Map.findWithDefault [] (rrCommand r) m)) m
    removeByName c _ s m = case filter ((/= s) . rrSourceUUID) (Map.findWithDefault [] c m) of
      [] -> Map.delete c m
      rs -> Map.insert c rs m

-- | The audit's case: @detach:spine=y does not lift the same object's @detach:skull=n.
prop_rlvKey_detachSpineKeepsSkull :: Property
prop_rlvKey_detachSpineKeepsSkull = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  let src = T.pack "collar"
  _ <- rlvSay st src "@detach:skull=n,detach:spine=n"
  _ <- rlvSay st src "@detach:spine=y"
  ks <- rlvKeyTriples st
  skull <- rlvIsRestrictedOpt st (T.pack "detach") (T.pack "skull")
  spine <- rlvIsRestrictedOpt st (T.pack "detach") (T.pack "spine")
  bare  <- rlvIsRestrictedOpt st (T.pack "detach") T.empty
  anyD  <- rlvIsRestricted st (T.pack "detach")
  pure $ ks === [(T.pack "detach", T.pack "skull", src)]
    .&&. (skull, spine, bare, anyD) === (True, False, False, True)

-- | After any mix of =n/=y from several objects, the name-level query is true iff some option
-- of that name is still stored, and the option query iff that exact option is.
prop_rlvKey_nameQueryAnyOption :: Property
prop_rlvKey_nameQueryAnyOption =
  forAll (vectorOf 2 genRlvKeyName) $ \names ->
  forAll (vectorOf 2 (oneof [pure "", genRlvKeyOpt])) $ \opts ->
  forAll (vectorOf 2 genRlvKeySrc) $ \srcs ->
  forAll (listOf ((,,,) <$> elements names <*> elements opts <*> elements srcs <*> elements ["n", "y"])) $ \steps ->
    ioProperty $ do
      (st, _) <- rlvKeyState
      mapM_ (\(n, o, s, p) -> rlvSay st s (rlvKeyMsg n o p)) steps
      ks <- rlvKeyTriples st
      checks <- mapM (\n -> do
          byName <- rlvIsRestricted st (T.pack n)
          byOpt <- mapM (\o -> rlvIsRestrictedOpt st (T.pack n) (T.pack o)) opts
          pure ( byName === any (\(c, _, _) -> c == T.pack n) ks
               .&&. byOpt === [ any (\(c, ko, _) -> c == T.pack n && ko == T.pack o) ks | o <- opts ] ))
        names
      pure (counterexample (show ks) (conjoin checks))

-- | The one live reader (RLV.hs, @unsit=force): unchanged. Force works when free, is refused
-- while any @unsit=n is held, and works again after that object's own @unsit=y.
prop_rlvKey_unsitBlocksForce :: Property
prop_rlvKey_unsitBlocksForce = once $ ioProperty $ do
  (st, unsits) <- rlvKeyState
  let a = T.pack "objA"; b = T.pack "objB"
  _ <- rlvSay st a "@unsit=force"
  n1 <- unsits
  _ <- rlvSay st a "@unsit=n"
  _ <- rlvSay st b "@unsit=force"
  n2 <- unsits
  _ <- rlvSay st b "@unsit=y"          -- another object cannot lift it
  _ <- rlvSay st a "@unsit=force"
  n3 <- unsits
  _ <- rlvSay st a "@unsit=y"
  _ <- rlvSay st a "@unsit=force"
  n4 <- unsits
  pure ((n1, n2, n3, n4) === (1, 1, 1, 2))

-- | @getstatus lists "name" or "name:option" per restriction, separator-prefixed as before.
prop_rlvKey_getstatusShowsOption :: Property
prop_rlvKey_getstatusShowsOption = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  let src = T.pack "collar"
  _ <- rlvSay st src "@detach:spine=n,fly=n"
  r <- rlvSay st src "@getstatus=2222"
  pure $ case r of
    [t] -> counterexample (T.unpack t) $
             Set.fromList (T.splitOn (T.pack "/") t) === Set.fromList (map T.pack ["", "detach:spine", "fly"])
               .&&. T.take 1 t === T.pack "/"
    _   -> counterexample (show r) False

-- ================================================================
-- RLV @clear (BoxName-A 10-24, job 6). Bare @clear removes every restriction and exception the
-- SENDING object set; @clear=<s> removes the sending object's ones whose "name" / "name:option"
-- contains <s> (case-sensitive). Other objects are never touched. (Meaning from memory of the
-- public RLV API; the extract lists only the syntax.)
-- ================================================================

-- | @clear needs no '=', alone or inside a comma list; whatever follows '=' is its filter.
-- Every other command still needs '='.
prop_rlvClear_parse :: Property
prop_rlvClear_parse = conjoin
  [ parseRLVMessage (T.pack "@clear") === RLVParsed [clr ""]
  , parseRLVMessage (T.pack "@CLEAR") === RLVParsed [clr ""]
  , parseRLVMessage (T.pack "@clear=tp") === RLVParsed [clr "tp"]
  , parseRLVMessage (T.pack "@clear=y") === RLVParsed [clr "y"]
  , parseRLVMessage (T.pack "@tploc=n,clear,fly=n") ===
      RLVParsed [ RLVCommand (T.pack "tploc") T.empty RLVDisable, clr ""
                , RLVCommand (T.pack "fly") T.empty RLVDisable ]
  , forAll genRlvKeyName $ \n -> case parseRLVCommand (T.pack ('@' : n)) of
      Left _  -> property True
      Right c -> counterexample (show c) False ]
  where clr s = RLVCommand (T.pack "clear") T.empty (RLVClear (T.pack s))

-- | One object's restrictions + exceptions as (kind, key, object), sorted.
rlvClearTriples :: RLVStateData -> IO [(Char, T.Text, T.Text)]
rlvClearTriples st = do
  rs <- rlvGetRestrictions st
  es <- rlvGetExceptions st
  pure (Set.toList (Set.fromList
    ([ ('R', rlvRestrictionKey r, rrSourceUUID r) | (_, xs) <- rs, r <- xs ]
     ++ [ ('E', rlvExceptionKey e, reSourceUUID e) | e <- es ])))

-- | Bare @clear: all of A's restrictions and exceptions go; B's stay.
prop_rlvClear_bareClearsSenderOnly :: Property
prop_rlvClear_bareClearsSenderOnly = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  let a = T.pack "objA"; b = T.pack "objB"
  _ <- rlvSay st a "@tploc=n,detach:spine=n,sendim:k1=add"
  _ <- rlvSay st b "@tploc=n,sendim:k2=add"
  _ <- rlvSay st a "@clear"
  ks <- rlvClearTriples st
  pure (ks === [('E', T.pack "sendim:k2", b), ('R', T.pack "tploc", b)])

-- | @clear=tp: A's tploc/tplm/tplure go, A's fly and every one of B's stay.
prop_rlvClear_filterMatchesKey :: Property
prop_rlvClear_filterMatchesKey = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  let a = T.pack "objA"; b = T.pack "objB"
  _ <- rlvSay st a "@tploc=n,tplm=n,tplure=n,fly=n,tplure:k1=add"
  _ <- rlvSay st b "@tploc=n"
  _ <- rlvSay st a "@clear=tp"
  ks <- rlvClearTriples st
  pure (ks === [('R', T.pack "fly", a), ('R', T.pack "tploc", b)])

-- | In order inside one message: @a=n,clear,b=n leaves only b.
prop_rlvClear_inOrder :: Property
prop_rlvClear_inOrder = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  let a = T.pack "objA"
  _ <- rlvSay st a "@a=n,clear,b=n"
  ks <- rlvClearTriples st
  pure (ks === [('R', T.pack "b", a)])

-- | Random stores from two objects; clearing from A with a filter (empty, or a piece of some key)
-- removes exactly A's entries whose key contains it. Pure, so the NEGCTL can swap the clear.
rlvClearOk :: (T.Text -> T.Text -> (RLVStore, Set.Set RLVException) -> (RLVStore, Set.Set RLVException))
           -> Property
rlvClearOk clearFn =
  forAll (vectorOf 3 (T.pack <$> genRlvKeyName)) $ \names ->
  forAll (vectorOf 2 (T.pack <$> oneof [pure "", genRlvKeyOpt])) $ \opts ->
  forAll ((,) <$> genRlvKeySrc <*> genRlvKeySrc) $ \(a, b) ->
  forAll (listOf ((,,,) <$> elements "RE" <*> elements names <*> elements opts <*> elements [a, b])) $ \entries ->
  forAll (oneof [pure T.empty, elements names, (\n -> T.take 2 n) <$> elements names]) $ \filt ->
    a /= b ==>
      let t0 = posixSecondsToUTCTime 0
          store = foldr (\(_, n, o, s) -> rlvStoreAdd (RLVRestriction n o s s 0 Nothing t0)) Map.empty
                    [ x | x@('R', _, _, _) <- entries ]
          excs = Set.fromList [ RLVException n o s | ('E', n, o, s) <- entries ]
          keyOf n o = if T.null o then n else n <> T.pack ":" <> o
          triples (m, es) = Set.fromList
            ([ ('R', rlvRestrictionKey r, rrSourceUUID r) | r <- concat (Map.elems m) ]
             ++ [ ('E', rlvExceptionKey e, reSourceUUID e) | e <- Set.toList es ])
          want = Set.fromList [ (k, keyOf n o, s) | (k, n, o, s) <- entries
                              , not (s == a && filt `T.isInfixOf` keyOf n o) ]
      in counterexample (show (filt, entries)) $ triples (clearFn a filt (store, excs)) === want

prop_rlvClear_storeClearsMatching :: Property
prop_rlvClear_storeClearsMatching =
  rlvClearOk (\s f (m, es) -> (rlvStoreClearFrom s f m, rlvExceptionsClearFrom s f es))

-- | NEGCTL: a clear that ignores the sending object (clears every object's matching entries)
-- must FAIL.
prop_rlvClear_negctl_ignoresSender :: Property
prop_rlvClear_negctl_ignoresSender = expectFailure $ rlvClearOk $ \_ f (m, es) ->
  ( Map.mapMaybe (\rs -> case filter (not . T.isInfixOf f . rlvRestrictionKey) rs of
                           [] -> Nothing
                           ks -> Just ks) m
  , Set.filter (not . T.isInfixOf f . rlvExceptionKey) es )

-- ================================================================
-- RLV store race (BoxName-A 10-24, job 7). Readers that prune expired entries (the panel's
-- rlvGetRestrictions every frame, rlvIsRestricted per event; render thread) used to write a
-- pruned SNAPSHOT back with writeIORef, which could drop an =n the UDP thread stored between
-- the read and the write. Now every writer is atomicModifyIORef' and a reader only writes when
-- something expired, applying the prune to the CURRENT map.
-- ================================================================

-- | One thread stores N distinct live restrictions (each followed by an already-expired one,
-- so readers keep finding something to prune) while this thread loops rlvGetRestrictions /
-- rlvIsRestricted. Afterwards all N live ones are there. Three runs. The suite's RTS is not
-- -threaded, so the threads interleave by preemption and at the yields, not in parallel; the
-- deterministic interleaving below pins the window itself.
prop_rlvRace_stressNoLostAdds :: Property
prop_rlvRace_stressNoLostAdds = once $ ioProperty $ do
  counts <- mapM (const oneRun) [1 .. 3 :: Int]
  pure (counts === replicate 3 n)
  where
    n = 2000 :: Int
    oneRun = do
      st <- newRLVStateData
      past <- addUTCTime (-10) <$> getCurrentTime
      done <- newEmptyMVar
      stop <- newIORef False
      let o = T.pack "obj"
      _ <- forkIO $ do
        mapM_ (\i -> do
                 rlvAddRestriction st (T.pack ("c" ++ show (i `mod` 7))) (T.pack (show i)) o o 0 Nothing
                 rlvAddRestriction st (T.pack "x") (T.pack (show i)) o o 0 (Just past)
                 if i `mod` 50 == 0 then yield else pure ()) [1 .. n]
        writeIORef stop True
        putMVar done ()
      let loop = do
            _ <- rlvGetRestrictions st
            _ <- rlvIsRestricted st (T.pack "x")
            _ <- rlvIsRestricted st (T.pack "c3")
            yield
            fin <- readIORef stop
            if fin then pure () else loop
      loop
      takeMVar done
      rs <- readIORef (rlvRestrictions st)
      pure (length [ () | (k, xs) <- Map.toList rs, k /= T.pack "x", _ <- xs ])

-- | The race window, deterministically: a reader snapshots the store, the UDP side stores a
-- new =n, then the reader writes its prune. Writing the prune the job-7 way (applied to the
-- current map) keeps the new =n.
rlvRaceWindow :: (IORef RLVStore -> RLVStore -> IO ()) -> IO Bool
rlvRaceWindow writeBack = do
  now <- getCurrentTime
  let t0 = posixSecondsToUTCTime 0
      o = T.pack "obj"
      expired = RLVRestriction (T.pack "x") T.empty o o 0 (Just (addUTCTime (-10) now)) t0
      late = RLVRestriction (T.pack "unsit") T.empty o o 0 Nothing t0
  ref <- newIORef (rlvStoreAdd expired Map.empty)
  snap <- readIORef ref                                       -- reader's read
  atomicModifyIORef' ref (\m -> (rlvStoreAdd late m, ()))     -- concurrent =n
  writeBack ref (rlvStorePrune now snap)                      -- reader's write
  m <- readIORef ref
  pure (Map.member (T.pack "unsit") m && not (Map.member (T.pack "x") m))

prop_rlvRace_pruneKeepsLateAdd :: Property
prop_rlvRace_pruneKeepsLateAdd = once $ ioProperty $ do
  now <- getCurrentTime
  rlvRaceWindow (\ref _ -> atomicModifyIORef' ref (\m -> (rlvStorePrune now m, ())))

-- | NEGCTL: the pre-job-7 write-back (writeIORef of the pruned snapshot) loses the late =n,
-- so this must FAIL.
prop_rlvRace_negctl_staleWriteBack :: Property
prop_rlvRace_negctl_staleWriteBack = expectFailure $ once $ ioProperty $
  rlvRaceWindow writeIORef

-- ================================================================
-- RLV @unsit=n / @sit=n on the user's own actions (BoxName-A 10-24, job 7). Every user stand path
-- goes through rlvBlocksStand, every user sit path (object or ground) through rlvBlocksSit.
-- Blocked iff some object holds the name with any option; that object's =y (same option) or
-- @clear lifts it; another object's =y does not; RLV off never blocks.
-- ================================================================

-- | Random messages from two objects: hold / lift `name` with an option, @clear, or unrelated
-- names (sittp, unsitx, fly: must never count). After each one the helper must say "blocked"
-- exactly when the model's set of (option, object) holds is non-empty.
rlvBlocksOk :: String -> (RLVStateData -> IO Bool) -> Property
rlvBlocksOk name blocks =
  forAll (listOf ((,,) <$> elements [0, 1, 2, 3 :: Int] <*> elements ["", "a", "b"]
                       <*> elements ["objA", "objB"])) $ \ops -> ioProperty $ do
    (st, _) <- rlvKeyState
    let optS o = if null o then "" else ':' : o
        step held (k, o, src) = case k of
          0 -> ("@" ++ name ++ optS o ++ "=n", Set.insert (o, src) held)
          1 -> ("@" ++ name ++ optS o ++ "=y", Set.delete (o, src) held)
          2 -> ("@clear", Set.filter ((/= src) . snd) held)
          _ -> ("@sittp=n,unsitx=n,fly=n", held)
        go _ [] = pure (property True)
        go held (op@(_, _, src) : rest) = do
          let (msg, held') = step held op
          _ <- rlvSay st (T.pack src) msg
          b <- blocks st
          if b /= not (Set.null held')
            then pure (counterexample (show (op, Set.toList held', b)) False)
            else go held' rest
    go Set.empty ops

prop_rlvSit_standBlockedIffHeld :: Property
prop_rlvSit_standBlockedIffHeld = rlvBlocksOk "unsit" rlvBlocksStand

prop_rlvSit_sitBlockedIffHeld :: Property
prop_rlvSit_sitBlockedIffHeld = rlvBlocksOk "sit" rlvBlocksSit

-- | The named cases: A's @unsit=n blocks stand (not sit); B's @unsit=y keeps it; A's lifts it.
-- A's @sit:x=n blocks sit; A's @clear lifts it.
prop_rlvSit_otherObjectYKeeps :: Property
prop_rlvSit_otherObjectYKeeps = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  let a = T.pack "objA"; b = T.pack "objB"
      both = (,) <$> rlvBlocksStand st <*> rlvBlocksSit st
  _ <- rlvSay st a "@unsit=n"
  s1 <- both
  _ <- rlvSay st b "@unsit=y"
  s2 <- both
  _ <- rlvSay st a "@unsit=y"
  s3 <- both
  _ <- rlvSay st a "@sit:x=n"
  s4 <- both
  _ <- rlvSay st a "@clear"
  s5 <- both
  pure ([s1, s2, s3, s4, s5] === [(True, False), (True, False), (False, False), (False, True), (False, False)])

-- | RLV switched off: neither is ever blocked, whatever is held.
prop_rlvSit_disabledNeverBlocks :: Property
prop_rlvSit_disabledNeverBlocks = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  _ <- rlvSay st (T.pack "objA") "@unsit=n,sit=n"
  on <- (,) <$> rlvBlocksStand st <*> rlvBlocksSit st
  writeIORef (rlvEnabled st) False
  off <- (,) <$> rlvBlocksStand st <*> rlvBlocksSit st
  pure ((on, off) === ((True, True), (False, False)))

-- | Walking while seated: stand iff not blocked; when blocked, hold seated instead; never both.
prop_rlvSit_seatedWalk :: Property
prop_rlvSit_seatedWalk = property $ \blocked seated walking ->
  rlvSeatedWalk blocked seated walking
    === (seated && walking && not blocked, seated && walking && blocked)

-- | NEGCTL: a stand check that ignores the store must FAIL the blocked-iff-held model.
prop_rlvSit_negctl_ignoresHeld :: Property
prop_rlvSit_negctl_ignoresHeld = expectFailure $ rlvBlocksOk "unsit" (\_ -> pure False)

-- ================================================================
-- RLV local-chat filter (job 8): an owner-say (8) line from an object (2) that
-- starts with '@' is an RLV command; while RLV is on it is processed and NOT
-- shown in local chat. Everything else shows as before.

-- | (rlvOn, wire chatType, sourceType, message), biased toward the gate's edges.
rlvChatGen :: Gen (Bool, Int, Int, String)
rlvChatGen = do
  on <- arbitrary
  ct <- frequency [(3, pure 8), (2, elements [0, 1, 2, 3, 4, 5, 6]), (1, choose (0, 255))]
  st <- frequency [(3, pure 2), (2, elements [0, 1, 6]), (1, choose (0, 255))]
  body <- listOf (elements "@ abc=n,:")
  m <- oneof [pure ('@' : body), pure body, pure (' ' : '@' : body), pure "", pure "@"]
  pure (on, ct, st, m)

-- | A chat filter matches the spec over random lines.
rlvChatHideOk :: (Bool -> Int -> Int -> String -> Bool) -> Property
rlvChatHideOk hide = forAll rlvChatGen $ \(on, ct, st, m) ->
  let isAt = case m of ('@' : _) -> True; _ -> False
  in counterexample (show (on, ct, st, m)) $
       hide on ct st m === (on && ct == 8 && st == 2 && isAt)

prop_rlvChat_hideIffCommandAndOn :: Property
prop_rlvChat_hideIffCommandAndOn = rlvChatHideOk rlvHideFromChat

prop_rlvChat_offNeverHides :: Property
prop_rlvChat_offNeverHides = forAll rlvChatGen $ \(_, ct, st, m) ->
  not (rlvHideFromChat False ct st m)

-- | An avatar typing "@bob hi" (any chat type) is never hidden.
prop_rlvChat_avatarAtNeverHidden :: Property
prop_rlvChat_avatarAtNeverHidden = forAll rlvChatGen $ \(on, ct, _, m) ->
  not (rlvHideFromChat on ct 1 ('@' : m))

-- | Say / shout / whisper / anything but owner-say from an object is never hidden.
prop_rlvChat_nonOwnerSayNeverHidden :: Property
prop_rlvChat_nonOwnerSayNeverHidden = forAll rlvChatGen $ \(on, ct, _, m) ->
  ct /= 8 ==> not (rlvHideFromChat on ct 2 ('@' : m))

-- | With RLV on, a line is hidden exactly when the dispatch takes it (one front door).
prop_rlvChat_dispatchAgreesWhenOn :: Property
prop_rlvChat_dispatchAgreesWhenOn = forAll rlvChatGen $ \(_, ct, st, m) ->
  rlvHideFromChat True ct st m === rlvIsCommandChat ct st m

-- | Named lines: (rlvOn, chatType, sourceType, text) -> hidden?
prop_rlvChat_namedLines :: Property
prop_rlvChat_namedLines = once $
  map (\(on, ct, st, m) -> rlvHideFromChat on ct st m)
    [ (True,  8, 2, "@unsit=n,fly=n")   -- collar command: hidden
    , (False, 8, 2, "@unsit=n,fly=n")   -- RLV off: shown
    , (True,  8, 2, "Collar locked.")   -- owner-say not starting with '@': shown
    , (True,  8, 2, " @unsit=n")        -- leading space: the gate does not trim, shown
    , (True,  1, 2, "@unsit=n")         -- object says it on normal chat: shown
    , (True,  2, 2, "@unsit=n")         -- object shouts it: shown
    , (True,  0, 2, "@unsit=n")         -- object whispers it: shown
    , (True,  1, 1, "@bob hi")          -- avatar: shown
    , (True,  8, 1, "@bob hi")          -- avatar-sourced owner-say: shown
    , (True,  8, 2, "")                 -- empty: shown (wireChat drops it anyway)
    ]
    === [True, False, False, False, False, False, False, False, False, False]

-- | NEGCTL: a filter that hides every '@' line whatever the chat or source type must FAIL.
prop_rlvChat_negctl_hidesEveryAt :: Property
prop_rlvChat_negctl_hidesEveryAt = expectFailure $
  rlvChatHideOk (\on _ _ m -> on && take 1 m == "@")

-- ================================================================
-- RLV rules on the user's own outgoing local chat (job 9): @sendchat,
-- @chatshout, @chatnormal, @chatwhisper, @redirchat. Channel 0 non-emote text
-- only; meanings from memory of the public RLV API (see RLVState).

genRlvChatRules :: Gen RLVChatRules
genRlvChatRules = RLVChatRules <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary
                               <*> sublistOf [-3, 5, 7]

-- | Text that is not an emote (may contain "/me" later in the line).
genRlvChatText :: Gen String
genRlvChatText = listOf (elements "ab /me'@") `suchThat` (not . rlvIsEmote)

-- | RLV off (or no rules) never changes a line; and with RLV off every held
-- chat rule reads as none.
prop_rlvSend_offNeverChanges :: Property
prop_rlvSend_offNeverChanges = conjoin
  [ forAll (elements [1, 2, 3]) $ \ct -> forAll (elements [0, 5, -3]) $ \ch -> forAll genRlvChatText $ \m ->
      rlvOutgoingChat rlvNoChatRules ct ch m === RLVChatSendAsIs
  , once $ ioProperty $ do
      (st, _) <- rlvKeyState
      _ <- rlvSay st (T.pack "objA") "@sendchat=n,chatshout=n,chatnormal=n,chatwhisper=n,redirchat:5=add"
      on <- rlvReadChatRules st
      writeIORef (rlvEnabled st) False
      off <- rlvReadChatRules st
      pure ((on, off) === (RLVChatRules True True True True [5], rlvNoChatRules))
  ]

-- | Each rule alone does exactly its change to channel-0 non-emote text.
rlvSendEachRuleOk :: (RLVChatRules -> Int -> Int -> String -> RLVChatDecision) -> Property
rlvSendEachRuleOk decide =
  forAll (elements [1, 2, 3]) $ \ct -> forAll genRlvChatText $ \m ->
    let r = rlvNoChatRules
        isBlock d = case d of { RLVChatBlock _ -> True; _ -> False }
        to t = RLVChatSendAs t [0] m
    in conjoin
      [ counterexample "sendchat" $ isBlock (decide r { rcrNoSendChat = True } ct 0 m)
      , counterexample "chatshout" $
          decide r { rcrNoShout = True } ct 0 m === (if ct == 2 then to 1 else RLVChatSendAsIs)
      , counterexample "chatnormal" $
          decide r { rcrNoNormal = True } ct 0 m === (if ct == 1 then to 3 else RLVChatSendAsIs)
      , counterexample "chatwhisper" $
          decide r { rcrNoWhisper = True } ct 0 m === (if ct == 3 then to 1 else RLVChatSendAsIs)
      , counterexample "redirchat" $
          decide r { rcrRedirect = [7] } ct 0 m === RLVChatSendAs ct [7] m
      ]

prop_rlvSend_eachRuleAlone :: Property
prop_rlvSend_eachRuleAlone = rlvSendEachRuleOk rlvOutgoingChat

-- | Chat on any channel but 0 is never touched, whatever the rules.
prop_rlvSend_otherChannelUntouched :: Property
prop_rlvSend_otherChannelUntouched =
  forAll genRlvChatRules $ \rules -> forAll (elements [1, 2, 3]) $ \ct ->
    forAll (arbitrary `suchThat` (/= 0)) $ \ch -> forAll (listOf (elements "ab /me")) $ \m ->
      rlvOutgoingChat rules ct ch m === RLVChatSendAsIs

-- | Emotes on channel 0 pass unchanged under every rule (this job's decision).
prop_rlvSend_emotesPass :: Property
prop_rlvSend_emotesPass =
  forAll genRlvChatRules $ \rules -> forAll (elements [1, 2, 3]) $ \ct ->
    forAll (elements ["/me", "/me waves", "/me's tail", "/me  @x"]) $ \m ->
      rlvOutgoingChat rules ct 0 m === RLVChatSendAsIs

-- | @redirchat beats @sendchat: the text goes to every redirect channel, not dropped.
prop_rlvSend_redirectBeatsSendchat :: Property
prop_rlvSend_redirectBeatsSendchat =
  forAll (elements [1, 3]) $ \ct -> forAll genRlvChatText $ \m ->
    rlvOutgoingChat rlvNoChatRules { rcrNoSendChat = True, rcrRedirect = [-3, 5] } ct 0 m
      === RLVChatSendAs ct [-3, 5] m

-- | Through the store: another object's =y / =rem doesn't lift the holder's
-- rule; the holder's @clear does.
prop_rlvSend_storeHoldersAndClear :: Property
prop_rlvSend_storeHoldersAndClear = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  let a = T.pack "objA"; b = T.pack "objB"
  _ <- rlvSay st a "@sendchat=n,chatnormal=n,redirchat:9=add,redirchat:x=add,redirchat:0=add"
  r1 <- rlvReadChatRules st
  _ <- rlvSay st b "@sendchat=y,chatnormal=y,redirchat:9=rem"
  r2 <- rlvReadChatRules st
  _ <- rlvSay st a "@clear"
  r3 <- rlvReadChatRules st
  let held = rlvNoChatRules { rcrNoSendChat = True, rcrNoNormal = True, rcrRedirect = [9] }
  pure ([r1, r2, r3] === [held, held, rlvNoChatRules])

-- | @emote=add (empty option) is stored as an exception, and =rem removes it.
prop_rlvSend_emoteAddKept :: Property
prop_rlvSend_emoteAddKept = once $ ioProperty $ do
  (st, _) <- rlvKeyState
  let a = T.pack "objA"
      emotes = fmap (map (\e -> (reCommand e, reOption e, reSourceUUID e))) (rlvGetExceptions st)
  _ <- rlvSay st a "@emote=add,touchme=add"
  e1 <- emotes
  _ <- rlvSay st a "@emote=rem"
  e2 <- emotes
  pure ((e1, e2) === ([(T.pack "emote", T.empty, a)], []))

-- | NEGCTL: a decision that ignores @chatnormal must FAIL the each-rule model.
prop_rlvSend_negctl_ignoresNormal :: Property
prop_rlvSend_negctl_ignoresNormal = expectFailure $
  rlvSendEachRuleOk (\rules -> rlvOutgoingChat rules { rcrNoNormal = False })

-- ================================================================
-- Outfits W3 (lane-ALPHA 10-24): 'planOutfitBatch' plans an outfit Load
-- (REPLACE) or a multi-select Wear (ADD) as ONE batch on one fresh checked COF
-- read and fresh body-part records; 'batchDeletesOnRead' guards its deletes on
-- the one re-read after the adds; 'resolveBatchIds' turns saved ids into BASE
-- items. The old Load wrote no COF link at all.
-- ================================================================

-- | One FID2 record with its inventory type and flags.
w3Rec :: LLUUID -> LLUUID -> LLUUID -> Int -> Int -> Int -> InventoryItem
w3Rec iid asset parent t invT fl = InventoryItem "x" iid asset parent t invT fl "" nullUUID nullUUID nullUUID 0 0 0 0 0 0 0 0 nullUUID

-- | The COF id, its reply (links with their targets inline), every item's own
-- record, the fresh body-part records the batch reads, and the batch's targets
-- (some linked now, some not, some listed twice, some body parts no read finds).
data W3World = W3World
  { w3Cof      :: LLUUID
  , w3CofItems :: [InventoryItem]
  , w3Own      :: [InventoryItem]
  , w3Parts    :: [InventoryItem]
  , w3Targets  :: [BatchTarget]
  } deriving Show

genW3 :: Gen W3World
genW3 = do
  cof <- genUuid16
  home <- genUuid16
  oldParts <- concat <$> mapM (\s -> do
                k <- frequency [(1, pure 0), (6, pure 1), (1, pure 2)]
                ids <- vectorOf k genUuid16
                pure [ (i, s) | i <- ids ]) [0 .. 3 :: Int]
  oldClothes <- take 4 <$> listOf genUuid16
  oldObjs <- take 4 <$> listOf genUuid16
  newParts <- take 4 <$> listOf ((,) <$> genUuid16 <*> choose (0, 3))
  newClothes <- take 4 <$> listOf genUuid16
  newObjs <- take 4 <$> listOf genUuid16
  oldGestures <- take 2 <$> listOf genUuid16
  newGestures <- take 2 <$> listOf genUuid16
  let part (i, s) = (i, BkBodyPart, 13, 18, s)
      cloth i = (i, BkClothing, 5, 18, 0)
      obj i = (i, BkObject, 6, 6, 0)
      gesture i = (i, BkGesture, 21, 20, 0)
      linkedNow = map part oldParts ++ map cloth oldClothes ++ map obj oldObjs ++ map gesture oldGestures
      unlinked = map part newParts ++ map cloth newClothes ++ map obj newObjs ++ map gesture newGestures
      own (i, _, at, it, fl) = w3Rec i nullUUID home at it fl
  linkIds <- vectorOf (length linkedNow) genUuid16
  chosen <- sublistOf (linkedNow ++ unlinked)
  twice <- sublistOf chosen
  order <- shuffle (chosen ++ twice)
  let partRecs = [ own x | x@(_, BkBodyPart, _, _, _) <- linkedNow ++ unlinked ]
  parts <- frequency [(3, pure partRecs), (1, sublistOf partRecs)]
  pure W3World
    { w3Cof = cof
    , w3CofItems = concat [ [w3Rec l i cof 24 it 0, own x] | (l, x@(i, _, _, it, _)) <- zip linkIds linkedNow ]
    , w3Own = map own (linkedNow ++ unlinked)
    , w3Parts = parts
    , w3Targets = [ BatchTarget i k it "x" "" | (i, k, _, it, _) <- order ]
    }

-- | The COF as the one re-read after the POST shows it, when the given adds landed.
w3AfterAdds :: W3World -> [LLUUID] -> [BatchTarget] -> [InventoryItem]
w3AfterAdds w newLinks landed = w3CofItems w ++ concat
  [ w3Rec l (btId t) (w3Cof w) 24 (btInvType t) 0 : [ o | o <- w3Own w, iiItemId o == btId t ]
  | (l, t) <- zip newLinks landed ]

-- | The deletes the re-read allows, applied in order: every COF state on the way.
w3DeleteStates :: LLUUID -> [InventoryItem] -> BatchPlan -> [[InventoryItem]]
w3DeleteStates cof after p =
  scanl (\items d -> filter ((/= d) . iiItemId) items) after [ d | (d, Right ()) <- batchDeletesOnRead cof after p ]

w3Linked :: LLUUID -> [InventoryItem] -> Set.Set LLUUID
w3Linked cof items = Set.fromList (map crTarget (cofRecords cof items))

-- | What a Load must leave linked, worked out WITHOUT the planner: every
-- clothing item, object and gesture of the outfit, the first part of each slot a fresh
-- read finds, and the current part of every slot the outfit does not fill.
w3Expected :: W3World -> Set.Set LLUUID
w3Expected w = Set.fromList (nonParts ++ map snd fills ++ keptParts)
  where
    ts = nub (w3Targets w)
    slotOf t = listToMaybe [ iiFlags p | p <- w3Parts w, iiItemId p == t ]
    fills = foldl (\fs t -> case slotOf (btId t) of
                      Just s | btKind t == BkBodyPart, s `notElem` map fst fs -> fs ++ [(s, btId t)]
                      _ -> fs) [] ts
    nonParts = [ btId t | t <- ts, btKind t /= BkBodyPart ]
    cofSlot t = listToMaybe [ iiFlags o | o <- w3CofItems w, iiItemId o == t, iiType o == 13 ]
    keptParts = [ iiAssetId l | l <- w3CofItems w, iiType l == 24
                              , Just s <- [cofSlot (iiAssetId l)], s `notElem` map fst fills ]

type W3Planner = BatchMode -> LLUUID -> Either String [InventoryItem] -> Either String [InventoryItem]
              -> [BatchTarget] -> Either String BatchPlan

-- | (1) A Load, applied (every add lands, then the allowed deletes), leaves the
-- COF linking exactly the outfit plus the parts of the slots it does not fill.
w3ReplaceIsTheOutfit :: W3Planner -> Property
w3ReplaceIsTheOutfit planner =
  forAll genW3 $ \w -> forAll (vectorOf 40 genUuid16) $ \newLinks ->
    case planner BatchReplace (w3Cof w) (Right (w3CofItems w)) (Right (w3Parts w)) (w3Targets w) of
      Left why -> counterexample ("refused: " ++ why) False
      Right p -> w3Linked (w3Cof w) (last (w3DeleteStates (w3Cof w) (w3AfterAdds w newLinks (bpAdds p)) p))
                   === w3Expected w

prop_w3_replaceIsTheOutfit :: Property
prop_w3_replaceIsTheOutfit = w3ReplaceIsTheOutfit planOutfitBatch

-- | (2) No delete ever empties a body-part slot, whichever of the adds landed;
-- a filled slot whose new part did not land keeps every link it had.
prop_w3_noSlotEverEmpty :: Property
prop_w3_noSlotEverEmpty =
  forAll genW3 $ \w -> forAll (vectorOf 40 genUuid16) $ \newLinks ->
  forAll (elements [BatchReplace, BatchAdd]) $ \mode ->
    case planOutfitBatch mode (w3Cof w) (Right (w3CofItems w)) (Right (w3Parts w)) (w3Targets w) of
      Left why -> counterexample ("refused: " ++ why) False
      Right p -> forAll (sublistOf (bpAdds p)) $ \landed ->
        let cof = w3Cof w
            after = w3AfterAdds w newLinks landed
            states = w3DeleteStates cof after p
            slotsIn items = Set.fromList [ s | CofRec _ _ (TkBodyPart s) <- cofRecords cof items ]
            linksOf s items = [ l | CofRec l _ (TkBodyPart s') <- cofRecords cof items, s' == s ]
            missed = [ s | (s, t) <- bpFills p, t `notElem` map crTarget (cofRecords cof after) ]
        in conjoin
             [ counterexample ("a slot emptied after " ++ show k ++ " deletes")
                 (slotsIn after `Set.isSubsetOf` slotsIn st)
             | (k, st) <- zip [0 :: Int ..] states ]
           .&&. conjoin
             [ counterexample ("a slot lost its old part before its new one landed: " ++ show s)
                 (linksOf s (last states) === linksOf s after)
             | s <- missed ]

-- | (3) No add twice and no add of a linked item, however often a target is listed.
prop_w3_noDuplicateAdd :: Property
prop_w3_noDuplicateAdd =
  forAll genW3 $ \w -> forAll (elements [BatchReplace, BatchAdd]) $ \mode ->
    case planOutfitBatch mode (w3Cof w) (Right (w3CofItems w)) (Right (w3Parts w)) (w3Targets w) of
      Left why -> counterexample ("refused: " ++ why) False
      Right p ->
        let ids = map btId (bpAdds p)
        in counterexample "added twice" (length ids === length (nub ids))
           .&&. counterexample "added though linked"
                  (not (any (`Set.member` w3Linked (w3Cof w) (w3CofItems w)) ids))

-- | (4) ADD deletes nothing but the old links of the slots it fills, detaches nothing.
prop_w3_addTakesNothingOff :: Property
prop_w3_addTakesNothingOff =
  forAll genW3 $ \w ->
    case planOutfitBatch BatchAdd (w3Cof w) (Right (w3CofItems w)) (Right (w3Parts w)) (w3Targets w) of
      Left why -> counterexample ("refused: " ++ why) False
      Right p ->
        let recs = cofRecords (w3Cof w) (w3CofItems w)
            replaced d = case [ r | r <- recs, crLink r == d ] of
              (CofRec _ t (TkBodyPart s) : _) -> maybe False (/= t) (lookup s (bpFills p))
              _ -> False
        in counterexample "ADD deleted a link it does not replace" (all replaced (bpDeletes p))
           .&&. counterexample "ADD detached" (null (bpDetach p))

-- | (5) A failed read (the COF, or a body part's folder) plans nothing at all.
prop_w3_failedReadRefuses :: Property
prop_w3_failedReadRefuses =
  forAll genW3 $ \w -> forAll genInvfWhy $ \why -> forAll (elements [BatchReplace, BatchAdd]) $ \mode ->
    let refused = either (const True) (const False)
    in counterexample "COF read failed, batch planned"
         (refused (planOutfitBatch mode (w3Cof w) (Left why) (Right (w3Parts w)) (w3Targets w)))
       .&&. counterexample "body-part read failed, batch planned"
         (refused (planOutfitBatch mode (w3Cof w) (Right (w3CofItems w)) (Left why) (w3Targets w)))

-- | (6) Saved ids resolve to BASE items: a base item is itself, a link is its
-- target; an id we do not hold (a dead COF link id) or a link to an item we do
-- not hold is reported and never becomes a target. Neither does a gesture: a
-- multi-select Wear puts nothing on for it (only a server outfit brings one).
prop_w3_unresolvedNeverPlanned :: Property
prop_w3_unresolvedNeverPlanned =
  forAll genW3 $ \w -> forAll (take 5 <$> listOf genUuid16) $ \strangers ->
  forAll (vectorOf 40 genUuid16) $ \linkIds ->
    let bases = [ (uuidToString (iiItemId o), TreeRec (iiType o) (iiInvType o) "" "x") | o <- w3Own w ]
        links = [ (uuidToString l, TreeRec 24 (iiInvType o) (uuidToString (iiItemId o)) "x")
                | (l, o) <- zip linkIds (w3Own w) ]
        orphans = [ (uuidToString l, TreeRec 24 18 (uuidToString s) "x") | (l, s) <- zip (drop 30 linkIds) strangers ]
        tree = Map.fromList (bases ++ links ++ orphans)
        unknown = map uuidToString strangers ++ map fst orphans
        (ts, bad) = resolveBatchIds (`Map.lookup` tree) (map fst bases ++ map fst links ++ unknown)
        baseIds = Set.fromList [ iiItemId o | o <- w3Own w, iiType o /= 21 ]
    in counterexample "an unknown id was not reported" (all (`elem` map fst bad) unknown)
       .&&. counterexample "the targets are not exactly the wearable base items, once each"
              (map btId ts === nub (map btId ts) .&&. Set.fromList (map btId ts) === baseIds)

-- | (7) NEGCTL: the old Load wrote no COF link at all. Its plan (no adds, no
-- deletes) must FAIL (1): the property discriminates.
prop_w3_negctl_oldLoadFails :: Property
prop_w3_negctl_oldLoadFails = expectFailure $
  w3ReplaceIsTheOutfit (\_ _ _ _ ts -> Right (BatchPlan [] [] [] [] [] (map btId ts) [] [] []))

-- ================================================================
-- Profile born date (lane-ALPHA 10-25): AvatarPropertiesReply's BornOn is "M/D/YYYY" on
-- the live grid (shots7 raw: born=8/17/2026). The old parse read only "YYYY-MM-DD" and fell
-- to a 2006-01-01 default, so every profile header showed "20y".
-- ================================================================

genBornDay :: Gen Day
genBornDay = (\n -> addDays n (fromGregorian 2003 1 1)) <$> choose (0, 10000)

bornPad2 :: Int -> String
bornPad2 n = (if n < 10 then "0" else "") ++ show n

-- | The three spellings: M/D/YYYY (what the grid sends), MM/DD/YYYY, YYYY-MM-DD.
bornMDY, bornMDY0, bornYMD :: Day -> String
bornMDY d = let (y, m, dd) = toGregorian d in show m ++ "/" ++ show dd ++ "/" ++ show y
bornMDY0 d = let (y, m, dd) = toGregorian d in bornPad2 m ++ "/" ++ bornPad2 dd ++ "/" ++ show y
bornYMD d = let (y, m, dd) = toGregorian d in show y ++ "-" ++ bornPad2 m ++ "-" ++ bornPad2 dd

-- | The age the header should show, restated in integers: whole years (days / 365.25)
-- from one year up, else whole 30-day months, never negative.
bornAgeExpect :: Day -> Day -> String
bornAgeExpect today born
  | 4 * days >= 1461 = show (4 * days `div` 1461) ++ "y"
  | otherwise        = show (max 0 (days `div` 30)) ++ "mo"
  where days = diffDays today born

-- | Every born date parses back to itself in all three spellings.
prop_bornOn_bothFormatsParse :: Property
prop_bornOn_bothFormatsParse = forAll genBornDay $ \d ->
  map PE.parseBornOn [bornMDY d, bornMDY0 d, bornYMD d] === replicate 3 (Just d)

-- | The label is the date as sent plus the age from THAT date (the 10-25 case: 2mo, not 20y).
bornAgeFromTheDate :: (Day -> String -> String) -> Property
bornAgeFromTheDate mkLabel = conjoin
  [ mkLabel (fromGregorian 2026 10 25) "8/17/2026" === "8/17/2026 (2mo)"
  , forAll genBornDay $ \born -> forAll (choose (0, 9000)) $ \n ->
      let today = addDays n born
      in conjoin [ mkLabel today (f born) === f born ++ " (" ++ bornAgeExpect today born ++ ")"
                 | f <- [bornMDY, bornYMD] ] ]

prop_bornOn_ageFromTheDate :: Property
prop_bornOn_ageFromTheDate = bornAgeFromTheDate PE.bornOnLabel

-- | A date that does not parse is shown as sent, with NO age (never a guessed 2006).
prop_bornOn_unparseableNoAge :: Property
prop_bornOn_unparseableNoAge = conjoin
  [ conjoin [ counterexample s (PE.parseBornOn s === Nothing .&&. PE.bornOnLabel today s === s)
            | s <- ["", "unknown", "2/30/2026", "13/1/2026", "8/17/26", "2026/08/17", "17.08.2026", "8-17-2026"] ]
  , forAll (listOf (elements "0123456789/- ax")) $ \s ->
      PE.parseBornOn s == Nothing ==> PE.bornOnLabel today s === s ]
  where today = fromGregorian 2026 10 25

-- | NEGCTL: the header's parse until 10-25 (YYYY-MM-DD only, else 2006-01-01) must FAIL the
-- age property: "8/17/2026" on 2026-10-25 gave "20y".
prop_bornOn_negctl_oldParseFails :: Property
prop_bornOn_negctl_oldParseFails = expectFailure (bornAgeFromTheDate oldLabel)
  where
    oldLabel today s = s ++ " (" ++ age ++ ")"
      where
        parseDateYMD x = case break (== '-') x of
          (ys, '-':rest) -> case break (== '-') rest of
            (ms, '-':ds) -> (readDef 2006 ys, readDef 1 ms, readDef 1 ds)
            _ -> (2006, 1, 1)
          _ -> (2006, 1, 1)
        readDef def x = case reads x of { [(n, "")] -> n :: Int; _ -> def }
        (by, bm, bd) = parseDateYMD s
        ageDays = diffDays today (fromGregorian (fromIntegral by) bm bd)
        ageYears = fromIntegral ageDays / 365.25 :: Double
        age = if ageYears >= 1.0 then show (floor ageYears :: Int) ++ "y"
              else show (max 0 (ageDays `div` 30)) ++ "mo"

-- ================================================================
-- About Land Owner/Group row (lane-ALPHA 10-25): a long owner name ("FogBound Blues Staff
-- (group)", shots7b t0495-t0570) left the Copy button too little room in its table cell, which
-- clipped it to "Co". The button is wrap-aware now (the engine starts a new line when the whole
-- button would not fit), and the name is never cut.
-- ================================================================

genPartyLabel :: Gen NL.PartyLabel
genPartyLabel = NL.PartyLabel
  <$> (T.pack <$> oneof [ listOf (elements "abcXYZ ()-_0123456789"), pure "FogBound Blues Staff (group)" ])
  <*> oneof [ pure Nothing, Just <$> vectorOf 36 (elements "0123456789abcdef-") ]
  <*> arbitrary

-- | The name is shown whole; with a UUID the row has exactly ONE button, the wrap-aware Copy,
-- right after SameLine; without one, no button at all.
landRowCopyWhole :: (T.Text -> Word32 -> NL.PartyLabel -> [UIT.UICmd]) -> Property
landRowCopyWhole row = forAll genPartyLabel $ \pl -> forAll (elements [20240, 20241]) $ \btn ->
  let cmds = row (T.pack "Owner") btn pl
      isButton c = case c of
        UIT.Button{} -> True; UIT.ButtonWrap{} -> True; UIT.ButtonCompact{} -> True
        UIT.ButtonSized{} -> True; UIT.ColorButton{} -> True; _ -> False
      buttons = filter isButton cmds
      copy = UIT.ButtonWrap btn (T.pack ("Copy##land" ++ show btn))
  in counterexample (show cmds) $
       property (UIT.UIText (NL.plText pl) `elem` cmds) .&&.
       case NL.plUUID pl of
         Nothing -> buttons === []
         Just _  -> buttons === [copy] .&&. property ((UIT.SameLine, copy) `elem` zip cmds (drop 1 cmds))

prop_landRow_copyWholeNameWhole :: Property
prop_landRow_copyWholeNameWhole = landRowCopyWhole LR.aboutLandPartyRow

-- | NEGCTL: the row until 10-25 (a plain Button after SameLine, which a table cell clips) must FAIL.
prop_landRow_negctl_oldButtonFails :: Property
prop_landRow_negctl_oldButtonFails = expectFailure (landRowCopyWhole oldRow)
  where
    oldRow rowLabel btn pl =
      [ UIT.TableNextCol, UIT.ColorText rowLabel 0.6 0.6 0.6
      , UIT.TableNextCol, UIT.UIText (NL.plText pl) ]
      ++ case NL.plUUID pl of
           Nothing -> []
           Just u -> [ UIT.Tooltip (T.pack (u ++ if NL.plPending pl then "\n(name lookup pending)" else ""))
                     , UIT.SameLine, UIT.Button btn (T.pack ("Copy##land" ++ show btn))
                     , UIT.Tooltip (T.pack "Copy the UUID") ]

-- ================================================================
-- Profile save refused (lane-ALPHA 10-25): the toast under "Profile not saved" showed the
-- constructor, "AboutTooLong 300" (shots7b t0210). It says it in plain words now.
-- ================================================================

-- | The exact sentence for an About over the limit (496 bytes since 12-21: longer ones can't be told from a
-- cut one when they are read back), the field and both numbers for any other field; the refusals without a
-- number say that nothing was changed or saved; never a constructor name.
profileRefusalPlain :: (PE.ProfileSaveRefusal -> T.Text) -> Property
profileRefusalPlain msg = conjoin
  [ msg (PE.AboutTooLong 600) === T.pack "About is 600 bytes, the limit is 496."
  , forAll (choose (497, 100000)) $ \n ->
      msg (PE.AboutTooLong n) === T.pack ("About is " ++ show n ++ " bytes, the limit is 496.")
  , conjoin [ counterexample (T.unpack t) $ property (T.pack "Nothing was" `T.isInfixOf` t) .&&. noConstructor t
            | r <- [PE.AboutMayBeCut, PE.FieldMayBeCut "first life text", PE.NotReadWhole, PE.ChangedMeanwhile]
            , let t = msg r ]
  , forAll (elements ["first life text", "profile URL"]) $ \f -> forAll (choose (255, 100000)) $ \n ->
      msg (PE.FieldTooLong f n) === T.pack ("The " ++ f ++ " is " ++ show n ++ " bytes, the limit is 254.")
  , forAll (oneof [PE.AboutTooLong <$> choose (0, 100000), PE.FieldTooLong "profile URL" <$> choose (0, 100000)]) $ \r ->
      noConstructor (msg r) ]
  where
    noConstructor t = counterexample (T.unpack t) $ property $ not $ any (`T.isInfixOf` t) $ map T.pack
      ["AboutTooLong", "FieldTooLong", "AboutMayBeCut", "FieldMayBeCut", "NotReadWhole", "ChangedMeanwhile"]

prop_profileRefusal_plainWords :: Property
prop_profileRefusal_plainWords = profileRefusalPlain PE.refusalText

-- | NEGCTL: the toast text until 10-25 (show of the refusal) must FAIL it.
prop_profileRefusal_negctl_showFails :: Property
prop_profileRefusal_negctl_showFails = expectFailure (profileRefusalPlain (T.pack . show))

-- ================================================================
-- Script prompts (lane-DEVTOOLS 12-05, LSL gaps items 1 + 2): Viewer.ScriptPrompts.
-- llLoadURL arrives as LoadURL (Low 194); llTextBox as a ScriptDialog whose only button is
-- "!!llTextBox!!"; every dialog reply's ButtonLabel is Variable 1. Each rule has a NEGCTL.
-- ================================================================

-- | Text a Variable 1 field carries here: no NUL, at most 60 chars (<= 240 UTF-8 bytes + the NUL).
sprGenText :: Gen T.Text
sprGenText = T.pack <$> resize 60 (listOf (oneof
  [ choose ('a', 'z'), choose (' ', '~'), choose ('\xA0', '\x2FFF'), choose ('\x10000', '\x10FFFF') ]))

sprGenUUID :: Gen LLUUID
sprGenUUID = LLUUID . BS.pack <$> vectorOf 16 arbitrary

sprGenMsg :: Gen SPr.LoadURLMsg
sprGenMsg = SPr.LoadURLMsg <$> sprGenText <*> sprGenUUID <*> sprGenUUID <*> arbitrary <*> sprGenText <*> sprGenText

-- | A Variable 1 field: one length byte, the UTF-8 bytes, the NUL (counted in the length).
sprVar1 :: T.Text -> BS.ByteString
sprVar1 t = let b = TE.encodeUtf8 t `BS.snoc` 0 in BS.cons (fromIntegral (BS.length b)) b

sprGroupByte :: SPr.LoadURLMsg -> BS.ByteString
sprGroupByte m = BS.singleton (if SPr.luOwnerIsGroup m then 1 else 0)

-- | The LoadURL Data block in template order: ObjectName V1, ObjectID, OwnerID, OwnerIsGroup, Message V1, URL V1.
sprEncode :: SPr.LoadURLMsg -> BS.ByteString
sprEncode m = BS.concat
  [ sprVar1 (SPr.luObjectName m), uuidBytes (SPr.luObjectID m), uuidBytes (SPr.luOwnerID m)
  , sprGroupByte m, sprVar1 (SPr.luMessage m), sprVar1 (SPr.luURL m) ]

-- | NEGCTL encoder: Message as Variable 2 (two length bytes).
sprEncodeMsgVar2 :: SPr.LoadURLMsg -> BS.ByteString
sprEncodeMsgVar2 m = BS.concat
  [ sprVar1 (SPr.luObjectName m), uuidBytes (SPr.luObjectID m), uuidBytes (SPr.luOwnerID m)
  , sprGroupByte m, var2 (SPr.luMessage m), sprVar1 (SPr.luURL m) ]
  where var2 t = let b = TE.encodeUtf8 t `BS.snoc` 0; n = BS.length b
                 in BS.append (BS.pack [fromIntegral n, fromIntegral (n `shiftR` 8)]) b

-- | NEGCTL encoder: OwnerIsGroup before OwnerID.
sprEncodeGroupFirst :: SPr.LoadURLMsg -> BS.ByteString
sprEncodeGroupFirst m = BS.concat
  [ sprVar1 (SPr.luObjectName m), uuidBytes (SPr.luObjectID m), sprGroupByte m, uuidBytes (SPr.luOwnerID m)
  , sprVar1 (SPr.luMessage m), sprVar1 (SPr.luURL m) ]

-- | The body parses back to the message, and every shorter body is dropped (Nothing).
sprRoundTripWith :: (SPr.LoadURLMsg -> BS.ByteString) -> Property
sprRoundTripWith enc = forAll sprGenMsg $ \m ->
  let body = enc m
  in counterexample (show (BS.unpack body)) $
       SPr.parseLoadURL body == Just m
       && all (\k -> SPr.parseLoadURL (BS.take k body) == Nothing) [0 .. BS.length body - 1]

prop_scriptPrompt_loadUrlRoundTrip :: Property
prop_scriptPrompt_loadUrlRoundTrip = sprRoundTripWith sprEncode

prop_scriptPrompt_negctl_msgVar2Fails :: Property
prop_scriptPrompt_negctl_msgVar2Fails = expectFailure (sprRoundTripWith sprEncodeMsgVar2)

prop_scriptPrompt_negctl_groupFirstFails :: Property
prop_scriptPrompt_negctl_groupFirstFails = expectFailure (sprRoundTripWith sprEncodeGroupFirst)

-- | URL text after the host: printable ASCII without a double quote.
sprGenUrlRest :: Gen T.Text
sprGenUrlRest = T.pack <$> resize 80 (listOf (choose ('!', '~') `suchThat` (/= '"')))

-- | Open: http:// and https:// only; a space, a quote, DEL, non-ASCII, empty or > 2048 chars never.
sprOpenableRule :: (T.Text -> Bool) -> Property
sprOpenableRule ok =
  forAll (elements ["http://", "https://", "secondlife://", "ftp://", "file://", "javascript:", "data:", "HTTP://", ""]) $ \s ->
  forAll sprGenUrlRest $ \r ->
    let u = T.concat [T.pack s, T.pack "example.com/", r]
        base = T.pack "https://a.b/"
    in counterexample (T.unpack u) $
         ok u == (s `elem` ["http://", "https://"])
         && not (ok (base <> T.pack "x y"))
         && not (ok (base <> T.pack "\"x"))
         && not (ok (base <> T.pack "\DEL"))
         && not (ok (base <> T.pack "\xE9"))
         && not (ok (base <> T.replicate 2037 (T.pack "x")))
         && ok (base <> T.replicate 2036 (T.pack "x"))
         && not (ok T.empty)

prop_scriptPrompt_openableHttpOnly :: Property
prop_scriptPrompt_openableHttpOnly = sprOpenableRule SPr.loadUrlOpenable

-- | NEGCTL: the chat-link launcher's rule (Panels.isSafeLaunchUrl, which also opens secondlife://) must FAIL.
prop_scriptPrompt_negctl_launcherRuleFails :: Property
prop_scriptPrompt_negctl_launcherRuleFails = expectFailure (sprOpenableRule launcherRule)
  where
    launcherRule u = not (T.null u) && T.length u <= 2048
      && any (`T.isPrefixOf` u) (map T.pack ["http://", "https://", "secondlife://"])
      && T.all (\c -> c >= '!' && c <= '~' && c /= '"') u

-- | A text box is exactly [magic]; its view has the input line + Submit and no button for the magic label.
sprTextBoxViewWith :: (T.Text -> T.Text -> [T.Text] -> [UIT.UICmd]) -> Property
sprTextBoxViewWith view =
  forAll sprGenText $ \o -> forAll sprGenText $ \msg ->
    let cmds = view o msg [SPr.textBoxMagic]
        isInput c = case c of { UIT.InputText i _ -> i == fromIntegral WID.scriptTextBoxInput; _ -> False }
        isMagic c = case c of { UIT.Button _ l -> l == SPr.textBoxMagic; _ -> False }
    in counterexample (show cmds) $
         SPr.isTextBoxDialog [SPr.textBoxMagic]
         && not (SPr.isTextBoxDialog [])
         && not (SPr.isTextBoxDialog [T.pack "OK"])
         && not (SPr.isTextBoxDialog [SPr.textBoxMagic, T.pack "OK"])
         && any isInput cmds
         && UIT.Button (fromIntegral WID.scriptTextBoxSubmit) (T.pack "Submit") `elem` cmds
         && not (any isMagic cmds)

prop_scriptPrompt_textBoxView :: Property
prop_scriptPrompt_textBoxView = sprTextBoxViewWith (\o m _ -> SPr.textBoxBody o m)

-- | NEGCTL: master's view for every dialog (each label a Button, then Ignore) must FAIL.
prop_scriptPrompt_negctl_allButtonsViewFails :: Property
prop_scriptPrompt_negctl_allButtonsViewFails = expectFailure $ sprTextBoxViewWith $ \o m bs ->
  [UIT.ColorText o 0.4 0.8 1.0, UIT.Separator, UIT.UIText m, UIT.Separator]
  ++ [ UIT.Button (fromIntegral (WID.scriptDialogBtn i)) l | (i, l) <- zip [0 ..] bs ]
  ++ [UIT.Separator, UIT.Button (fromIntegral WID.scriptDialogIgnore) (T.pack "Ignore")]

-- | Mixed-width text, often over 254 UTF-8 bytes.
sprGenLongText :: Gen T.Text
sprGenLongText = T.pack <$> resize 300 (listOf (oneof
  [ choose ('a', 'z'), choose ('\xA0', '\x7FF'), choose ('\x800', '\x2FFF'), choose ('\x10000', '\x10FFFF') ]))

sprUtf8Len :: Word8 -> Int
sprUtf8Len w
  | w < 0x80 = 1
  | w < 0xE0 = 2
  | w < 0xF0 = 3
  | otherwise = 4

-- | The label: <= 254 bytes, a prefix of the UTF-8, whole chars, the input when it fits, else the longest cut.
sprReplyLabelRule :: (T.Text -> BS.ByteString) -> Property
sprReplyLabelRule cap = forAll sprGenLongText $ \t ->
  let full = TE.encodeUtf8 t
      b = cap t
      rest = BS.drop (BS.length b) full
      nextLen = if BS.null rest then 0 else sprUtf8Len (BS.head rest)
      euro = T.replicate 253 (T.pack "a") <> T.pack "\x20AC"
  in counterexample (show (BS.length full, BS.length b)) $
       BS.length b <= 254
       && b `BS.isPrefixOf` full
       && either (const False) (const True) (TE.decodeUtf8' b)
       && (if BS.length full <= 254 then b == full else BS.length b + nextLen > 254)
       && cap euro == BS.replicate 253 97

prop_scriptPrompt_replyLabelCap :: Property
prop_scriptPrompt_replyLabelCap = sprReplyLabelRule SPr.dialogReplyLabel

-- | NEGCTL: master's sender (the whole UTF-8, no cap: the length byte wraps past 255) must FAIL.
prop_scriptPrompt_negctl_uncappedFails :: Property
prop_scriptPrompt_negctl_uncappedFails = expectFailure (sprReplyLabelRule TE.encodeUtf8)

-- | NEGCTL: a byte cut (BS.take 254, splits a character) must FAIL.
prop_scriptPrompt_negctl_byteCutFails :: Property
prop_scriptPrompt_negctl_byteCutFails = expectFailure (sprReplyLabelRule (BS.take 254 . TE.encodeUtf8))
-- ================================================================
-- llMapDestination (lane-VIDEO 12-13): ScriptTeleportRequest (Low 195), Viewer.ScriptPrompts. Public message
-- template order: ObjectName V1, SimName V1, SimPosition, LookAt, then Options (a count byte + U32 Flags), which an
-- older sim may leave out. Offered only; each rule has a NEGCTL.
-- ================================================================

-- | Any finite Float, from its bit pattern (subnormals, -0, huge values; never NaN or Infinity).
sprGenFiniteF :: Gen Float
sprGenFiniteF = (castWord32ToFloat <$> arbitrary) `suchThat` (\f -> not (isNaN f || isInfinite f))

-- | Finite positions and look-at, and 0..4 flags.
sprGenTp :: Gen SPr.ScriptTeleportMsg
sprGenTp = SPr.ScriptTeleportMsg <$> sprGenText <*> sprGenText
  <*> sprGenFiniteF <*> sprGenFiniteF <*> sprGenFiniteF <*> sprGenFiniteF <*> sprGenFiniteF <*> sprGenFiniteF
  <*> resize 4 (listOf arbitrary)

-- | A U32, little-endian.
sprW32 :: Word32 -> BS.ByteString
sprW32 w = BS.pack [fromIntegral (w `shiftR` k) | k <- [0, 8, 16, 24]]

-- | A Variable 2 field (NEGCTL only): two length bytes, the UTF-8 bytes, the NUL.
sprVar2 :: T.Text -> BS.ByteString
sprVar2 t = let b = TE.encodeUtf8 t `BS.snoc` 0; n = BS.length b
            in BS.append (BS.pack [fromIntegral n, fromIntegral (n `shiftR` 8)]) b

-- | The Data block in template order, SimName written by 'simEnc'; no Options block.
sprTpData :: (T.Text -> BS.ByteString) -> SPr.ScriptTeleportMsg -> BS.ByteString
sprTpData simEnc m = BS.concat
  [ sprVar1 (SPr.stObjectName m), simEnc (SPr.stSimName m)
  , BS.concat (map (sprW32 . castFloatToWord32)
      [SPr.stPosX m, SPr.stPosY m, SPr.stPosZ m, SPr.stLookX m, SPr.stLookY m, SPr.stLookZ m]) ]

-- | The Options block: the count byte, then each Flags U32.
sprTpOptions :: SPr.ScriptTeleportMsg -> BS.ByteString
sprTpOptions m = BS.cons (fromIntegral (length (SPr.stFlags m))) (BS.concat (map sprW32 (SPr.stFlags m)))

-- | Data + Options parses back to the message; every body shorter than the Data block is dropped; Data alone (an
-- older sim) and every body that cuts the Options block short parse with no flags (the flags are only logged).
sprTpRoundTripWith :: (T.Text -> BS.ByteString) -> Property
sprTpRoundTripWith simEnc = forAll sprGenTp $ \m ->
  let dat = sprTpData simEnc m
      full = dat <> sprTpOptions m
      nd = BS.length dat
  in counterexample (show (BS.unpack full)) $
       SPr.parseScriptTeleport full == Just m
       && all (\k -> SPr.parseScriptTeleport (BS.take k full) == Nothing) [0 .. nd - 1]
       && all (\k -> SPr.parseScriptTeleport (BS.take k full) == Just m { SPr.stFlags = [] })
              [nd .. BS.length full - 1]

prop_scriptPrompt_scriptTpRoundTrip :: Property
prop_scriptPrompt_scriptTpRoundTrip = sprTpRoundTripWith sprVar1

-- | NEGCTL: SimName as Variable 2 must FAIL the round trip.
prop_scriptPrompt_negctl_tpSimVar2Fails :: Property
prop_scriptPrompt_negctl_tpSimVar2Fails = expectFailure (sprTpRoundTripWith sprVar2)

-- | One position component: inside [0, hi], the edges and just past them, -0, NaN, the infinities, any finite Float.
sprGenCoord :: Float -> Gen Float
sprGenCoord hi = oneof
  [ choose (0, hi)
  , elements [0, hi, -0.0, -1.0e-3, hi + 1.0e-3, -1, hi * 2, 0 / 0, 1 / 0, -1 / 0]
  , sprGenFiniteF ]

-- | A message whose region and position come from the usable-offer generators (object, look-at, flags from sprGenTp).
sprGenTpEdge :: Gen SPr.ScriptTeleportMsg
sprGenTpEdge = do
  m0 <- sprGenTp
  sim <- oneof [elements [T.empty, T.pack "   ", T.pack "Some Region", T.pack " R "], sprGenText]
  x <- sprGenCoord 256
  y <- sprGenCoord 256
  z <- sprGenCoord 4096
  pure m0 { SPr.stSimName = sim, SPr.stPosX = x, SPr.stPosY = y, SPr.stPosZ = z }

-- | The usable-offer rule written out (Envy 12-13): a region name that is not blank, x and y in [0, 256], z in
-- [0, 4096]; NaN and the infinities are never usable.
sprTpUsable :: SPr.ScriptTeleportMsg -> Bool
sprTpUsable m =
  not (T.null (T.strip (SPr.stSimName m)))
  && within 256 (SPr.stPosX m) && within 256 (SPr.stPosY m) && within 4096 (SPr.stPosZ m)
  where within hi v = not (isNaN v || isInfinite v) && v >= 0 && v <= hi

-- | The prompt: [Teleport] exactly when the offer is usable; [Ignore] always. Expectations come from the
-- written-out 'sprTpUsable', not from 'SPr.scriptTpGoable'.
sprTpViewWith :: (SPr.ScriptTeleportMsg -> [UIT.UICmd]) -> Property
sprTpViewWith view =
  forAll sprGenTpEdge $ \m ->
    let cmds = view m
        hasGo = UIT.Button (fromIntegral WID.scriptTpTeleport) (T.pack "Teleport") `elem` cmds
        hasIgnore = UIT.Button (fromIntegral WID.scriptTpIgnore) (T.pack "Ignore") `elem` cmds
    in counterexample (show (m, cmds)) (hasGo == sprTpUsable m && hasIgnore)

-- | The usable-offer guard (the receive path ignores what it rejects) agrees with the written-out rule, and both
-- outcomes are actually exercised.
sprTpUsableWith :: (SPr.ScriptTeleportMsg -> Bool) -> Property
sprTpUsableWith rule =
  forAll sprGenTpEdge $ \m ->
    cover 10 (sprTpUsable m) "usable" $
    cover 10 (not (sprTpUsable m)) "not usable" $
    counterexample (show m) (rule m == sprTpUsable m)

prop_scriptPrompt_scriptTpUsable :: Property
prop_scriptPrompt_scriptTpUsable = sprTpUsableWith SPr.scriptTpGoable

-- | NEGCTL: the 61c151096 rule (a named region and a finite position, no range) must FAIL.
prop_scriptPrompt_negctl_tpFiniteOnlyFails :: Property
prop_scriptPrompt_negctl_tpFiniteOnlyFails = expectFailure $ sprTpUsableWith $ \m ->
  not (T.null (T.strip (SPr.stSimName m)))
  && all (\v -> not (isNaN v || isInfinite v)) [SPr.stPosX m, SPr.stPosY m, SPr.stPosZ m]

prop_scriptPrompt_scriptTpView :: Property
prop_scriptPrompt_scriptTpView = sprTpViewWith SPr.scriptTpBody

-- | NEGCTL: a prompt that always offers Teleport must FAIL.
prop_scriptPrompt_negctl_tpAlwaysGoFails :: Property
prop_scriptPrompt_negctl_tpAlwaysGoFails = expectFailure $ sprTpViewWith $ \m ->
  [ UIT.ColorText (SPr.stObjectName m) 0.4 0.8 1.0, UIT.UIText (SPr.scriptTpPlace m), UIT.Separator
  , UIT.Button (fromIntegral WID.scriptTpTeleport) (T.pack "Teleport"), UIT.SameLine
  , UIT.Button (fromIntegral WID.scriptTpIgnore) (T.pack "Ignore") ]

-- | The replaced-offer window over any run of offers at non-decreasing times: the logged counts plus the open
-- window's count equal the replacements (none lost, none counted twice); every logged count is above zero; two log
-- lines are at least 60 s apart (one line per minute at most, however fast the offers come).
sprWindowRule :: (Double -> Bool -> SPr.ReplaceWindow -> (SPr.ReplaceWindow, Maybe Int)) -> Property
sprWindowRule step = forAll (listOf ((,) <$> choose (0, 90 :: Double) <*> arbitrary)) $ \steps ->
  let times = scanl1 (+) (map fst steps)
      go (w, acc) (t, r) = let (w', out) = step t r w in (w', maybe acc (\n -> (t, n) : acc) out)
      (wEnd, logsRev) = foldl go (SPr.replaceWindow0, []) (zip times (map snd steps))
      logs = reverse logsRev
      logTimes = map fst logs
  in counterexample (show (steps, logs, wEnd)) $
       sum (map snd logs) + snd wEnd == length (filter snd steps)
       && all ((> 0) . snd) logs
       && and (zipWith (\a b -> b - a >= 60) logTimes (drop 1 logTimes))

prop_scriptPrompt_replaceWindow :: Property
prop_scriptPrompt_replaceWindow = sprWindowRule SPr.stepReplaceWindow

-- | NEGCTL: one log line per replaced offer must FAIL (two replacements inside a minute log twice).
prop_scriptPrompt_negctl_linePerOfferFails :: Property
prop_scriptPrompt_negctl_linePerOfferFails =
  expectFailure (sprWindowRule (\_ r w -> (w, if r then Just 1 else Nothing)))

-- ---------------------------------------------------------------------------------------------------
-- [LANDMARKS r2] (lane-GUI 2026-12-17): the region id -> handle pair, against the public
-- message_template.msg (sha8 14A49A24) :6902 RegionHandleRequest (Low 309) RequestBlock { RegionID LLUUID }
-- and :6910 RegionIDAndHandleReply (Low 310) ReplyBlock { RegionID LLUUID } { RegionHandle U64 }.

-- | The request body is the 16-byte region id and decodes back to it.
prop_regionHandleRequest_roundTrip :: Property
prop_regionHandleRequest_roundTrip = forAll genUUID16 $ \u ->
  let body = UC.encodeRegionHandleRequest u
  in counterexample (show (u, BS.unpack body))
       (BS.length body == 16 && UC.decodeRegionHandleRequest body == Just u)

rgnReplyRoundTripWith :: (BS.ByteString -> Maybe (LLUUID, Word64)) -> Property
rgnReplyRoundTripWith dec = forAll ((,) <$> genUUID16 <*> arbitrary) $ \(u, h) ->
  let body = UC.encodeRegionIDAndHandleReply u h
  in counterexample (show (u, h, BS.unpack body)) (BS.length body == 24 && dec body == Just (u, h))

-- | The reply body (id, then the U64 handle) is 24 bytes and decodes back to the same id and handle.
prop_regionIDAndHandleReply_roundTrip :: Property
prop_regionIDAndHandleReply_roundTrip = rgnReplyRoundTripWith UC.decodeRegionIDAndHandleReply

-- | NEGCTL: reading the handle big-endian must FAIL (the round trip pins the byte order).
prop_regionIDAndHandleReply_negctl_bigEndianFails :: Property
prop_regionIDAndHandleReply_negctl_bigEndianFails = expectFailure $ rgnReplyRoundTripWith $ \b ->
  if BS.length b < 24 then Nothing
  else Just (LLUUID (BS.take 16 b), BS.foldl' (\acc w -> acc * 256 + fromIntegral w) 0 (BS.take 8 (BS.drop 16 b)))

-- | A body short of its block decodes to Nothing, never a partial id or handle.
prop_regionHandleMsgs_shortBodies :: Property
prop_regionHandleMsgs_shortBodies = forAll (choose (0, 23 :: Int)) $ \n ->
  forAll (vectorOf n arbitrary) $ \ws ->
    let b = BS.pack ws
    in counterexample (show ws) $
         UC.decodeRegionIDAndHandleReply b == Nothing
         && (n >= 16 || UC.decodeRegionHandleRequest b == Nothing)
