{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Bounded temporal, non-photometric oracle for the R9 saturation hypothesis.
--
-- The primary oracle stream emits events only: cloud retirement,
-- committed-command membership after retirement, and the preregistered
-- 60/300-sample absence checkpoints. An independently opt-in, separately-framed
-- launch census can emit ten bounded checkpoints without changing the accepted
-- event-only stream. Neither samples image, colour, light, shader output, or
-- framebuffer values.
module Viewer.VisualCorpusR9
  ( R9Oracle
  , initR9Oracle
  , emitR9Frame
  ) where

import Control.Monad (forM_, unless, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Bits ((.&.), (.|.))
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeBaseName)
import System.IO (Handle, IOMode(WriteMode), hFlush, hSetBuffering,
                  BufferMode(LineBuffering), openFile, stdout)
import Text.Read (readMaybe)

import LLCommon.UUID (uuidToString)
import Renderer.FFI (R9EngineAvatarDiag(..))
import Viewer.SceneTypes (SceneObject(..))

data EngineAccum = EngineAccum
  { eaBuildMaskOr      :: !Word32
  , eaInputRecordsMax  :: !Word32
  , eaRetainedRecordsMax :: !Word32
  , eaStateFlagsOr     :: !Word32
  , eaLast             :: !R9EngineAvatarDiag
  }

data Pending = Pending
  { pAvatarLid       :: !Word32
  , pAvatarUuid      :: !String
  , pRetirePcapFrame :: !Word32
  , pRetireRenderFrame :: !Int
  , pDistance        :: !Float
  , pBlockerMask     :: !Word8
  , pReasonSig       :: !Word64
  , pFollowingSeen   :: !Int
  , pEngineAtRetirement :: !R9EngineAvatarDiag
  , pEngineAccum     :: !EngineAccum
  }

type PendingKey = (Word32, Word32)

data R9Oracle = R9Oracle
  { r9Handle       :: !Handle
  , r9Capture      :: !FilePath
  , r9CaptureSha   :: !String
  , r9DrawDistance :: !Float
  , r9Quality      :: !Int
  , r9LastPcapRef  :: !(IORef (Maybe Word32))
  , r9HeldRef      :: !(IORef (Set.Set Word32))
  , r9PendingRef   :: !(IORef (Map.Map PendingKey Pending))
  , r9LaunchCensusHandle :: !(Maybe Handle)
  }

-- | Enable only when OPENGIRL_VISUAL_R9_DIR is set. The remaining capture and
-- matched-setting inputs are mandatory: an incomplete oracle fails closed.
initR9Oracle :: IO (Maybe R9Oracle)
initR9Oracle = do
  mDir <- lookupEnv "OPENGIRL_VISUAL_R9_DIR"
  case mDir of
    Nothing -> pure Nothing
    Just outDir -> do
      capture <- required "OPENGIRL_VISUAL_CAPTURE"
      captureSha <- required "OPENGIRL_VISUAL_CAPTURE_SHA256"
      ddText <- required "OPENGIRL_VISUAL_DRAW_DISTANCE"
      qText <- required "OPENGIRL_VISUAL_QUALITY"
      dd <- maybe (fail "OPENGIRL_VISUAL_DRAW_DISTANCE is not a Float") pure
                  (readMaybe ddText)
      quality <- maybe (fail "OPENGIRL_VISUAL_QUALITY is not an Int") pure
                       (readMaybe qText)
      unless (length captureSha == 64) $
        fail "OPENGIRL_VISUAL_CAPTURE_SHA256 must contain 64 hex characters"
      createDirectoryIfMissing True outDir
      let path = outDir </> (takeBaseName capture ++ "_opengirl_r9.jsonl")
      h <- openFile path WriteMode
      hSetBuffering h LineBuffering
      LBS8.hPutStrLn h $ Aeson.encode $ Aeson.object
        [ "schema" .= ("opengirl-cloud-draw-counter-v0.4" :: String)
        , "record_type" .= ("header" :: String)
        , "oracle_class" .= ("structural_temporal" :: String)
        , "photometric_sampled" .= False
        , "capture" .= capture
        , "capture_sha256" .= captureSha
        , "draw_distance" .= dd
        , "quality" .= quality
        , "draw_truth" .= ("post_rendererEndFrame_distinct_minimum_ready_committed_skinned_avatar" :: String)
        , "identity" .= ("avatar_uuid_and_full_width_local_id" :: String)
        , "output_contract" .= ("event_only_windows_60_300" :: String)
        , "blocker_mask" .= Aeson.object
            [ "mesh_residency" .= (1 :: Int)
            , "baked_texture" .= (2 :: Int)
            , "rigged_flag_reserved" .= (4 :: Int)
            ]
        , "engine_build_mask" .= Aeson.object
            [ "head_pass" .= (1 :: Int)
            , "no_avatar_state_or_gated" .= (2 :: Int)
            , "mesh_not_ready" .= (4 :: Int)
            , "stale_mesh_registry" .= (8 :: Int)
            , "no_inverse_bind" .= (16 :: Int)
            , "slot_not_resident" .= (32 :: Int)
            , "slot_invalid" .= (64 :: Int)
            ]
        , "zero_engine_build_mask" .=
            ("no_in_frustum_registered_rigged_candidate_reached_skBuildHead" :: String)
        ]
      hFlush h
      putStrLn $ "[VISUAL-R9] initialized bounded event oracle path=" ++ path
      launchCensusOn <- (== Just "1") <$> lookupEnv "OPENGIRL_VISUAL_R9_LAUNCH_CENSUS"
      mLaunchCensusHandle <- if not launchCensusOn
        then pure Nothing
        else do
          let censusPath = outDir </>
                (takeBaseName capture ++ "_opengirl_r9_launch_census.jsonl")
          censusHandle <- openFile censusPath WriteMode
          hSetBuffering censusHandle LineBuffering
          LBS8.hPutStrLn censusHandle $ Aeson.encode $ Aeson.object
            [ "schema" .= ("opengirl-r9-launch-census-v0.4" :: String)
            , "record_type" .= ("header" :: String)
            , "oracle_class" .= ("structural_temporal" :: String)
            , "photometric_sampled" .= False
            , "capture" .= capture
            , "capture_sha256" .= captureSha
            , "draw_distance" .= dd
            , "quality" .= quality
            , "checkpoint_pcap_frames" .= ([60,120..600] :: [Int])
            , "population_truth" .=
                ("all_pcode_47_avatars_in_authoritative_scene_snapshot" :: String)
            , "root_visibility_truth" .=
                ("post_cull_avatar_root_membership_not_body_geometry" :: String)
            , "cloud_truth" .=
                ("carried_ready_gate_held_set" :: String)
            , "draw_truth" .=
                ("post_rendererEndFrame_distinct_minimum_ready_committed_skinned_avatar" :: String)
            , "blank_definition" .=
                ("cloud_absent_and_committed_draw_absent" :: String)
            , "renderer_attribution_gate" .=
                ("blank_requires_confirmed_resident_rigged_body_input" :: String)
            ]
          hFlush censusHandle
          putStrLn $ "[VISUAL-R9-CENSUS] initialized bounded launch census path="
                  ++ censusPath
          pure (Just censusHandle)
      hFlush stdout
      lastRef <- newIORef Nothing
      heldRef <- newIORef Set.empty
      pendingRef <- newIORef Map.empty
      pure $ Just R9Oracle
        { r9Handle = h, r9Capture = capture, r9CaptureSha = captureSha
        , r9DrawDistance = dd, r9Quality = quality
        , r9LastPcapRef = lastRef, r9HeldRef = heldRef
        , r9PendingRef = pendingRef
        , r9LaunchCensusHandle = mLaunchCensusHandle }
  where
    required name = do
      value <- lookupEnv name
      case value of
        Just x | not (null x) -> pure x
        _ -> fail (name ++ " is required when OPENGIRL_VISUAL_R9_DIR is set")

emitEvent
  :: R9Oracle -> Pending -> String -> Int -> Maybe Word32 -> IO ()
emitEvent oracle p status windowSamples firstDrawFrame =
  LBS8.hPutStrLn (r9Handle oracle) $ Aeson.encode $ Aeson.object
    [ "schema" .= ("opengirl-cloud-draw-counter-v0.4" :: String)
    , "record_type" .= ("cloud_retirement_event" :: String)
    , "oracle_class" .= ("structural_temporal" :: String)
    , "photometric_sampled" .= False
    , "capture" .= r9Capture oracle
    , "capture_sha256" .= r9CaptureSha oracle
    , "pcap_frame_num" .= pRetirePcapFrame p
    , "render_frame_num" .= pRetireRenderFrame p
    , "avatar_uuid" .= pAvatarUuid p
    , "avatar_lid" .= pAvatarLid p
    , "distance_m" .= pDistance p
    , "readiness_at_retirement" .= ("READY" :: String)
    , "blocker_mask_at_retirement" .= pBlockerMask p
    , "blocker_reason_sig_at_retirement" .= pReasonSig p
    , "mesh_state_at_retirement" .= blockerState 1
    , "bake_state_at_retirement" .= blockerState 2
    , "status" .= status
    , "following_samples_observed" .= windowSamples
    , "first_draw_pcap_frame_num" .= firstDrawFrame
    , "draw_lag_pcap_frames" .= fmap (subtract (pRetirePcapFrame p)) firstDrawFrame
    , "draw_distance" .= r9DrawDistance oracle
    , "quality" .= r9Quality oracle
    , "checkpoint_complete" .= True
    , "engine_at_retirement" .= engineDiagValue (pEngineAtRetirement p)
    , "engine_window" .= engineAccumValue (pEngineAccum p)
    ]
  where
    blockerState bit
      | pBlockerMask p .&. bit /= 0 = "BLOCKED" :: String
      | otherwise = "READY"

engineDiagValue :: R9EngineAvatarDiag -> Aeson.Value
engineDiagValue d = Aeson.object
  [ "avatar_lid" .= r9dAvatarLid d
  , "build_mask" .= r9dBuildMask d
  , "input_records" .= r9dInputRecords d
  , "retained_records" .= r9dRetainedRecords d
  , "state_flags" .= r9dStateFlags d
  , "palette_id" .= r9dPaletteId d
  , "build_seq" .= r9dBuildSeq d
  ]

engineAccumValue :: EngineAccum -> Aeson.Value
engineAccumValue a = Aeson.object
  [ "build_mask_or" .= eaBuildMaskOr a
  , "input_records_max" .= eaInputRecordsMax a
  , "retained_records_max" .= eaRetainedRecordsMax a
  , "state_flags_or" .= eaStateFlagsOr a
  , "last" .= engineDiagValue (eaLast a)
  ]

startEngineAccum :: R9EngineAvatarDiag -> EngineAccum
startEngineAccum d = EngineAccum
  { eaBuildMaskOr = r9dBuildMask d
  , eaInputRecordsMax = r9dInputRecords d
  , eaRetainedRecordsMax = r9dRetainedRecords d
  , eaStateFlagsOr = r9dStateFlags d
  , eaLast = d
  }

mergeEngineDiag :: Pending -> R9EngineAvatarDiag -> Pending
mergeEngineDiag p d =
  let a = pEngineAccum p
  in p { pEngineAccum = EngineAccum
            { eaBuildMaskOr = eaBuildMaskOr a .|. r9dBuildMask d
            , eaInputRecordsMax = max (eaInputRecordsMax a) (r9dInputRecords d)
            , eaRetainedRecordsMax = max (eaRetainedRecordsMax a) (r9dRetainedRecords d)
            , eaStateFlagsOr = eaStateFlagsOr a .|. r9dStateFlags d
            , eaLast = d
            }
       }

emptyEngineDiag :: Word32 -> R9EngineAvatarDiag
emptyEngineDiag lid = R9EngineAvatarDiag lid 0 0 0 0 0 0

emitLaunchCensus
  :: R9Oracle
  -> Int
  -> Word32
  -> (Float, Float, Float)
  -> [SceneObject]
  -> Set.Set Word32
  -> Map.Map Word32 Bool
  -> Map.Map Word32 Bool
  -> Set.Set Word32
  -> Set.Set Word32
  -> Map.Map Word32 R9EngineAvatarDiag
  -> IO ()
emitLaunchCensus oracle renderFrame pcapFrame (camX, camY, camZ)
                   avatars visibleRootLids readyMap bodyPresentMap heldNow drawnNow engineDiags =
  case r9LaunchCensusHandle oracle of
    Nothing -> pure ()
    Just censusHandle
      | pcapFrame < 60 || pcapFrame > 600 || pcapFrame `mod` 60 /= 0 -> pure ()
      | otherwise -> do
          let sortedAvatars = sortOn soLocalID avatars
              classified =
                [ (av, Set.member lid heldNow, Set.member lid drawnNow,
                   readyState lid, bodyState lid,
                   Set.member lid visibleRootLids, distance av)
                | av <- sortedAvatars
                , let lid = soLocalID av
                ]
              heldDrawn = length [() | (_, True, True, _, _, _, _) <- classified]
              heldNotDrawn = length [() | (_, True, False, _, _, _, _) <- classified]
              absentDrawn = length [() | (_, False, True, _, _, _, _) <- classified]
              absentNotDrawn = length [() | (_, False, False, _, _, _, _) <- classified]
              population = length classified
              partitionTotal = heldDrawn + heldNotDrawn
                             + absentDrawn + absentNotDrawn
              avatarRows =
                [ Aeson.object
                    [ "avatar_uuid" .= uuidToString (soFullID av)
                    , "avatar_lid" .= lid
                    , "distance_m" .= dist
                    , "cloud_present" .= cloud
                    , "committed_draw_present" .= drawn
                    , "ready_map_state" .= state
                    , "body_input_state" .= body
                    , "post_cull_root_visible" .= rootVisible
                    , "renderer_attribution_state" .= attributionState body
                    , "engine" .= engineDiagValue
                        (Map.findWithDefault (emptyEngineDiag lid) lid engineDiags)
                    ]
                | (av, cloud, drawn, state, body, rootVisible, dist) <- classified
                , let lid = soLocalID av
                ]
              blankRows =
                [ Aeson.object
                    [ "avatar_uuid" .= uuidToString (soFullID av)
                    , "avatar_lid" .= lid
                    , "distance_m" .= dist
                    , "ready_map_state" .= state
                    , "body_input_state" .= body
                    , "post_cull_root_visible" .= rootVisible
                    , "renderer_attribution_state" .= attributionState body
                    , "engine" .= engineDiagValue
                        (Map.findWithDefault (emptyEngineDiag lid) lid engineDiags)
                    ]
                | (av, False, False, state, body, rootVisible, dist) <- classified
                , let lid = soLocalID av
                ]
              stateCount wanted =
                length [() | (_, _, _, state, _, _, _) <- classified, state == wanted]
              bodyCount wanted =
                length [() | (_, _, _, _, body, _, _) <- classified, body == wanted]
              withinDrawDistance dist =
                dist <= r9DrawDistance oracle + 1.0e-4
              sceneWithinDrawDistance =
                length [() | (_, _, _, _, _, _, dist) <- classified
                           , withinDrawDistance dist]
              visibleRoots =
                length [() | (_, _, _, _, _, True, _) <- classified]
              visibleRootsWithinDrawDistance =
                length [() | (_, _, _, _, _, True, dist) <- classified
                           , withinDrawDistance dist]
              blankVisibleWithinDrawDistance =
                length [() | (_, False, False, _, _, True, dist) <- classified
                           , withinDrawDistance dist]
              blankUnobservedVisibleWithinDrawDistance =
                length [() | (_, False, False, "UNOBSERVED", _, True, dist) <- classified
                           , withinDrawDistance dist]
              blankNoBodyWithinDrawDistance =
                length [() | (_, False, False, _, body, True, dist) <- classified
                           , body /= "CONFIRMED_RIGGED_BODY"
                           , withinDrawDistance dist]
              blankRendererAttributableWithinDrawDistance =
                length [() | (_, False, False, _, "CONFIRMED_RIGGED_BODY", True, dist) <- classified
                           , withinDrawDistance dist]
          unless (partitionTotal == population) $
            fail ("R9 launch-census partition mismatch: population="
                  ++ show population ++ " partition=" ++ show partitionTotal)
          LBS8.hPutStrLn censusHandle $ Aeson.encode $ Aeson.object
            [ "schema" .= ("opengirl-r9-launch-census-v0.4" :: String)
            , "record_type" .= ("launch_population_checkpoint" :: String)
            , "oracle_class" .= ("structural_temporal" :: String)
            , "photometric_sampled" .= False
            , "capture" .= r9Capture oracle
            , "capture_sha256" .= r9CaptureSha oracle
            , "pcap_frame_num" .= pcapFrame
            , "render_frame_num" .= renderFrame
            , "draw_distance" .= r9DrawDistance oracle
            , "quality" .= r9Quality oracle
            , "population_total" .= population
            , "partition" .= Aeson.object
                [ "cloud_present_drawn" .= heldDrawn
                , "cloud_present_not_drawn" .= heldNotDrawn
                , "cloud_absent_drawn" .= absentDrawn
                , "cloud_absent_not_drawn" .= absentNotDrawn
                ]
            , "ready_map_state_counts" .= Aeson.object
                [ "ready" .= stateCount "READY"
                , "held_explicit" .= stateCount "HELD_EXPLICIT"
                , "held_carried" .= stateCount "HELD_CARRIED"
                , "unobserved" .= stateCount "UNOBSERVED"
                ]
            , "body_input_state_counts" .= Aeson.object
                [ "confirmed_rigged_body" .= bodyCount "CONFIRMED_RIGGED_BODY"
                , "no_confirmed_rigged_body" .= bodyCount "NO_CONFIRMED_RIGGED_BODY"
                , "unobserved" .= bodyCount "UNOBSERVED"
                ]
            , "visibility" .= Aeson.object
                [ "scene_within_draw_distance" .= sceneWithinDrawDistance
                , "post_cull_visible_roots" .= visibleRoots
                , "post_cull_visible_roots_within_draw_distance" .=
                    visibleRootsWithinDrawDistance
                , "blank_post_cull_visible_roots_within_draw_distance" .=
                    blankVisibleWithinDrawDistance
                , "blank_unobserved_post_cull_visible_roots_within_draw_distance" .=
                    blankUnobservedVisibleWithinDrawDistance
                , "blank_without_confirmed_rigged_body_input_within_draw_distance" .=
                    blankNoBodyWithinDrawDistance
                , "blank_renderer_attributable_with_visible_mesh_input_within_draw_distance" .=
                    blankRendererAttributableWithinDrawDistance
                , "blank_renderer_attributable_with_confirmed_rigged_body_input_within_draw_distance" .=
                    blankRendererAttributableWithinDrawDistance
                ]
            , "blank_avatars" .= blankRows
            , "avatars" .= avatarRows
            , "partition_complete" .= True
            ]
          hFlush censusHandle
  where
    readyState lid = case Map.lookup lid readyMap of
      Just True -> "READY" :: String
      Just False -> "HELD_EXPLICIT"
      Nothing | Set.member lid heldNow -> "HELD_CARRIED"
      Nothing -> "UNOBSERVED"
    bodyState lid = case Map.lookup lid bodyPresentMap of
      Just True -> "CONFIRMED_RIGGED_BODY" :: String
      Just False -> "NO_CONFIRMED_RIGGED_BODY"
      Nothing -> "UNOBSERVED"
    attributionState :: String -> String
    attributionState body
      | body == "CONFIRMED_RIGGED_BODY" = "ELIGIBLE_CONFIRMED_RIGGED_BODY_INPUT"
      | otherwise = "EXCLUDED_NO_CONFIRMED_RIGGED_BODY_INPUT"
    distance av =
      let dx = soPosX av - camX
          dy = soPosY av - camY
          dz = soPosZ av - camZ
      in sqrt (dx*dx + dy*dy + dz*dz)

-- | Sample once per distinct capture frame after rendererEndFrame. `readyReason`
-- is the cloud/load gate; `committedAvatarLids` is post-palette minimum-ready
-- command membership. Absence is hard no-draw; presence is not framebuffer proof.
-- The observer joins those independent signals but does not influence either.
emitR9Frame
  :: Maybe R9Oracle
  -> Int
  -> Word32
  -> Float
  -> (Float, Float, Float)
  -> [SceneObject]
  -> [Word32]
  -> Map.Map Word32 Bool
  -> Map.Map Word32 Bool
  -> Map.Map Word32 (Word8, Word64)
  -> Map.Map Word32 R9EngineAvatarDiag
  -> [Word32]
  -> Word32
  -> IO ()
emitR9Frame Nothing _ _ _ _ _ _ _ _ _ _ _ _ = pure ()
emitR9Frame (Just oracle) renderFrame pcapFrame actualDrawDist
            (camX, camY, camZ) avatars visibleAvatarLids readyMap bodyPresentMap
            readyReason engineDiags
            committedAvatarLids trueCount = do
  lastPcap <- readIORef (r9LastPcapRef oracle)
  when (lastPcap /= Just pcapFrame) $ do
    unless (abs (actualDrawDist - r9DrawDistance oracle) <= 1.0e-4) $
      fail ("R9 matched-settings violation: actual draw distance "
            ++ show actualDrawDist ++ " /= declared " ++ show (r9DrawDistance oracle))
    unless (trueCount == fromIntegral (length committedAvatarLids)) $
      fail ("R9 committed-avatar snapshot cap hit: true=" ++ show trueCount
            ++ " copied=" ++ show (length committedAvatarLids))

    previousHeld <- readIORef (r9HeldRef oracle)
    pending0 <- readIORef (r9PendingRef oracle)
    let !drawnNow = Set.fromList committedAvatarLids

    -- Advance already-open windows before observing new retirement edges. A
    -- sample is therefore strictly AFTER its event's retirement frame.
    pending1 <- Map.foldlWithKey'
                  (advancePending drawnNow engineDiags) (pure Map.empty) pending0

    let !heldNow = Set.fromList
          [ lid
          | av <- avatars
          , let lid = soLocalID av
          , case Map.lookup lid readyMap of
              Just False -> True
              Just True  -> False
              Nothing    -> Set.member lid previousHeld
          ]

    emitLaunchCensus oracle renderFrame pcapFrame (camX, camY, camZ)
                     avatars (Set.fromList visibleAvatarLids)
                     readyMap bodyPresentMap heldNow drawnNow engineDiags

    pending2 <- foldlM (observeRetirement previousHeld drawnNow) pending1 avatars
    writeIORef (r9PendingRef oracle) pending2
    writeIORef (r9HeldRef oracle) heldNow
    writeIORef (r9LastPcapRef oracle) (Just pcapFrame)
  where
    advancePending drawnNow engineDiags ioAcc key p0 = do
      acc <- ioAcc
      let currentDiag = Map.findWithDefault (emptyEngineDiag (pAvatarLid p0))
                                            (pAvatarLid p0) engineDiags
          p = mergeEngineDiag p0 currentDiag
      if Set.member (pAvatarLid p) drawnNow
        then do
          emitEvent oracle p "DRAWN_AFTER_RETIREMENT"
                    (pFollowingSeen p + 1) (Just pcapFrame)
          pure acc
        else do
          let seen = pFollowingSeen p + 1
              p' = p { pFollowingSeen = seen }
          when (seen == 60) $
            emitEvent oracle p' "NOT_DRAWN_IN_WINDOW" 60 Nothing
          when (seen == 300) $
            emitEvent oracle p' "NOT_DRAWN_IN_WINDOW" 300 Nothing
          pure $ if seen >= 300 then acc else Map.insert key p' acc

    observeRetirement previousHeld drawnNow pending av = do
      let lid = soLocalID av
          retired = Set.member lid previousHeld && Map.lookup lid readyMap == Just True
      if not retired
        then pure pending
        else do
          let (mask, reasonSig) = Map.findWithDefault (0, 0) lid readyReason
              engineDiag = Map.findWithDefault (emptyEngineDiag lid) lid engineDiags
              dx = soPosX av - camX
              dy = soPosY av - camY
              dz = soPosZ av - camZ
              distance = sqrt (dx*dx + dy*dy + dz*dz)
              p = Pending
                    { pAvatarLid = lid
                    , pAvatarUuid = uuidToString (soFullID av)
                    , pRetirePcapFrame = pcapFrame
                    , pRetireRenderFrame = renderFrame
                    , pDistance = distance
                    , pBlockerMask = mask
                    , pReasonSig = reasonSig
                    , pFollowingSeen = 0
                    , pEngineAtRetirement = engineDiag
                    , pEngineAccum = startEngineAccum engineDiag
                    }
          if Set.member lid drawnNow
            then emitEvent oracle p "DRAWN_SAME_FRAME" 0 (Just pcapFrame)
                 >> pure pending
            else pure $ Map.insert (lid, pcapFrame) p pending

foldlM :: Monad m => (a -> b -> m a) -> a -> [b] -> m a
foldlM _ z [] = pure z
foldlM f z (x:xs) = f z x >>= \z' -> foldlM f z' xs
