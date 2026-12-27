-- | QuickCheck properties for LLMessage modules.
module LLMessage.Properties
  ( llmessageProperties
  , prop_decodeMatchesSpec
  , prop_decodeRoundtrip
  , prop_encodeMatchesSpec
  , prop_zero_longRun
  , prop_zero_encodeWellCoded
  , prop_zero_checkRunsMatchesDecode
  ) where

import Test.QuickCheck hiding ((.&.))
import QCReplay (qcReplayWith)
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int8, Int16, Int32)
import Data.Bits ((.&.))
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict

import LLMessage.Host
import LLMessage.RegionHandle
import LLMessage.XORCipher
import LLMessage.DataPacker
import LLMessage.Flags
import LLMessage.Dispatcher
import LLMessage.AvatarName
import LLMessage.Throttle
import LLMessage.MeanCollision
import LLMessage.NameValue
import LLMessage.PartData
import LLMessage.Circuit
import LLMessage.MessageTemplate
import LLMessage.PacketRing
import LLMessage.TransferManager
import LLMessage.XferManager
import LLMessage.ZeroCoding
import LLMessage.MessageSystem
import LLMessage.AssetStorage
import LLMessage.AvatarNameCache
import LLMessage.CacheName
import LLMessage.CoprocedureManager
import LLMessage.ExperienceCache
import LLCommon.UUID (nullUUID)
import LLCommon.AssetType (pattern AT_TEXTURE)
import qualified LLCommon.LLSD
import LLMessage.Cipher
import LLMessage.VehicleParams
import LLMessage.PacketAck
import qualified LLMessage.NetConstants as NC
import LLMessage.Proxy
import LLMessage.PatchCode
import LLMessage.MessageThrottle
import LLMessage.IOPipe
import LLMessage.TaskName
import LLMessage.StoredMessage
import LLMessage.GenericStreamingMessage
import LLMessage.MessageConfig
import qualified LLMessage.QueryFlags as QF
import qualified LLMessage.ClassifiedFlags as CF
import qualified LLMessage.EventFlags as EF
import qualified LLMessage.LoginFlags as LF
import LLMessage.ExtendedStatus
import qualified LLMessage.InstantMessage as IM
import qualified LLMessage.DBStrings as DB
import LLMessage.MessageReader
import qualified LLMessage.Invite as INV
import LLMessage.MessageTemplateParser
import qualified LLMessage.Xfer as XF
import LLMessage.Mail
import LLMessage.PartSysPacket
import LLMessage.UserOperation
import LLMessage.TrustedMessageService
import LLMessage.TransferSourceAsset
import LLMessage.TransferSourceFile
import LLMessage.TransferTarget
import qualified LLMessage.RegionFlags as RF
import qualified LLMessage.TeleportFlags as TF
import qualified LLMessage.FollowCamParams as FC
import qualified LLMessage.MsgVariableType as MV
import qualified LLMessage.PatchDCT as DCT
import qualified Data.Vector.Unboxed as V
import LLMessage.Machine
import LLMessage.Net
import qualified LLMessage.PacketBuffer as PB
import LLMessage.BlowfishCipher
import LLMessage.Buffer
import LLMessage.IOUtil
import LLMessage.Service
import LLMessage.ServiceBuilder
import LLMessage.LLSDMessageBuilder
import LLMessage.LLSDMessageReader
import LLMessage.TemplateMessageBuilder
import LLMessage.TemplateMessageReader
import LLMessage.TemplateMessageDispatcher
import LLMessage.XferFile
import LLMessage.XferMem
import LLMessage.XferVFile
import LLMessage.HttpNode
import LLMessage.SDAppServices
import LLMessage.MessagePrehash
import LLMessage.IOBuffer
import LLMessage.IOSocket
import LLMessage.BufferStream
import LLMessage.IOHttpServer
import LLMessage.PumpIO

llmessageProperties :: IO Bool
llmessageProperties = do
  let props =
        -- Host tests
        [ ("host_roundtrip_string", property prop_host_roundtrip_string)
        , ("host_fromParts", property prop_host_fromParts)
        , ("host_null", property prop_host_null)
        , ("host_isOk", property prop_host_isOk)
        -- RegionHandle tests
        , ("regionHandle_roundtrip", property prop_regionHandle_roundtrip)
        , ("regionHandle_grid", property prop_regionHandle_grid)
        , ("regionHandle_width", property prop_regionWidth)
        -- XORCipher tests
        , ("xor_roundtrip", property prop_xor_roundtrip)
        , ("xor_empty_key", property prop_xor_empty_key)
        , ("xor_self_inverse", property prop_xor_self_inverse)
        -- DataPacker tests
        , ("packer_u8_roundtrip", property prop_packer_u8)
        , ("packer_u16_roundtrip", property prop_packer_u16)
        , ("packer_u32_roundtrip", property prop_packer_u32)
        , ("packer_u64_roundtrip", property prop_packer_u64)
        , ("packer_s8_roundtrip", property prop_packer_s8)
        , ("packer_s16_roundtrip", property prop_packer_s16)
        , ("packer_s32_roundtrip", property prop_packer_s32)
        , ("packer_f32_roundtrip", property prop_packer_f32)
        , ("packer_f64_roundtrip", property prop_packer_f64)
        , ("packer_bool_roundtrip", property prop_packer_bool)
        , ("packer_string_roundtrip", property prop_packer_string)
        , ("packer_binary_roundtrip", property prop_packer_binary)
        , ("packer_uuid_roundtrip", property prop_packer_uuid)
        , ("packer_reset", property prop_packer_reset)
        -- Flags tests
        , ("flags_region_default", property prop_region_flags_default)
        , ("flags_prelude", property prop_prelude_roundtrip)
        , ("flags_teleport_mask", property prop_teleport_mask)
        , ("flags_im_enum", property prop_im_enum)
        , ("flags_followcam_enum", property prop_followcam_enum)
        -- Dispatcher tests
        , ("dispatcher_add_dispatch", property prop_dispatcher_add_dispatch)
        , ("dispatcher_not_present", property prop_dispatcher_not_present)
        -- AvatarName tests
        , ("avatar_legacy_name", property prop_avatar_legacy_name)
        , ("avatar_complete_name", property prop_avatar_complete_name)
        -- Throttle tests
        , ("throttle_rate", property prop_throttle_rate)
        -- MeanCollision tests
        , ("meancollision_enum", property prop_meancollision_enum)
        -- NameValue tests
        , ("namevalue_parse_string", property prop_nv_parse_string)
        , ("namevalue_type_strings", property prop_nv_type_strings)
        -- PartData tests
        , ("partdata_default_flags", property prop_partdata_default)
        , ("partdata_pack_roundtrip", property prop_partdata_roundtrip)
        , ("partsys_pack_roundtrip", property prop_partsys_roundtrip)
        , ("partdata_script_enum", property prop_partdata_script_enum)
        -- Circuit tests
        , ("circuit_sequence", property prop_circuit_sequence)
        , ("circuit_acks", property prop_circuit_acks)
        , ("circuit_add_lookup", property prop_circuit_add_lookup)
        , ("circuit_remove", property prop_circuit_remove)
        , ("circuit_flags", property prop_circuit_flags)
        -- MessageTemplate tests
        , ("template_build", property prop_template_build)
        , ("template_frequency_bytes", property prop_template_freq_bytes)
        , ("template_variable_types", property prop_template_var_types)
        -- PacketRing tests
        , ("packetring_add_get", property prop_ring_add_get)
        , ("packetring_stats", property prop_ring_stats)
        -- TransferManager tests
        , ("transfer_add_lookup", property prop_transfer_add_lookup)
        , ("transfer_status_codes", property prop_transfer_status)
        , ("transfer_bits", property prop_transfer_bits)
        -- XferManager tests
        , ("xfer_next_id", property prop_xfer_next_id)
        , ("xfer_limits", property prop_xfer_limits)
        , ("xfer_status_enum", property prop_xfer_status_enum)
        -- ZeroCoding tests
        , ("zero_roundtrip", property prop_zero_roundtrip)
        , ("zero_decode_matches_spec", property prop_decodeMatchesSpec)
        , ("zero_decode_roundtrip", property prop_decodeRoundtrip)
        , ("zero_encode_matches_spec", property prop_encodeMatchesSpec)
        , ("zero_long_run_256_plus_n", property prop_zero_longRun)
        , ("zero_encode_never_00_00", property prop_zero_encodeWellCoded)
        , ("zero_check_runs_matches_decode", property prop_zero_checkRunsMatchesDecode)
        , ("zero_no_zeros", property prop_zero_no_zeros)
        , ("zero_all_zeros", property prop_zero_all_zeros)
        , ("zero_flag", property prop_zero_flag)
        -- MessageSystem tests
        , ("msgsys_new_message", property prop_msgsys_new_message)
        , ("msgsys_build_read", property prop_msgsys_build_read)
        , ("msgsys_template_reg", property prop_msgsys_template_reg)
        , ("msgsys_circuit", property prop_msgsys_circuit)
        -- AssetStorage tests
        , ("asset_request_add_find", property prop_asset_add_find)
        , ("asset_toxic", property prop_asset_toxic)
        , ("asset_error_codes", property prop_asset_error_codes)
        -- AvatarNameCache tests
        , ("anc_insert_get", property prop_anc_insert_get)
        , ("anc_async_cached", property prop_anc_async_cached)
        -- CacheName tests
        , ("cachename_insert_get", property prop_cn_insert_get)
        , ("cachename_format", property prop_cn_format)
        -- CoprocedureManager tests
        , ("coprocedure_enqueue", property prop_cpm_enqueue)
        -- ExperienceCache tests
        , ("experience_insert_get", property prop_exc_insert_get)
        , ("experience_flags", property prop_exc_flags)
        -- Cipher tests
        , ("cipher_null_passthrough", property prop_cipher_null)
        , ("cipher_simple_roundtrip", property prop_cipher_simple_roundtrip)
        , ("cipher_simple_empty_key", property prop_cipher_simple_empty_key)
        -- VehicleParams tests
        , ("vehicle_types", property prop_vehicle_types)
        , ("vehicle_flags_distinct", property prop_vehicle_flags_distinct)
        , ("vehicle_params_range", property prop_vehicle_params_range)
        -- PacketAck tests
        , ("packetack_constants", property prop_packetack_constants)
        , ("packetack_reliable_create", property prop_packetack_reliable_create)
        , ("packetack_ping_bounds", property prop_packetack_ping_bounds)
        -- NetConstants tests
        , ("net_buffer_sizes", property prop_net_buffer_sizes)
        , ("net_timing_constants", property prop_net_timing_constants)
        -- Proxy tests
        , ("proxy_default_none", property prop_proxy_default)
        , ("proxy_type_enum", property prop_proxy_type_enum)
        , ("proxy_status_enum", property prop_proxy_status_enum)
        -- PatchCode tests
        , ("patch_sizes", property prop_patch_sizes)
        , ("patch_default_headers", property prop_patch_default_headers)
        -- MessageThrottle tests
        , ("throttle_allows_first", property prop_throttle_allows_first)
        , ("throttle_blocks_fast", property prop_throttle_blocks_fast)
        , ("throttle_clear", property prop_throttle_clear)
        -- IOPipe tests
        , ("iopipe_buffer_roundtrip", property prop_iopipe_buffer)
        , ("iopipe_pump_chains", property prop_iopipe_pump_chains)
        , ("iopipe_status", property prop_iopipe_status)
        -- TaskName tests
        , ("taskname_enum", property prop_taskname_enum)
        -- StoredMessage tests
        , ("storedmsg_create", property prop_storedmsg_create)
        -- GenericStreamingMessage tests
        , ("gsm_methods", property prop_gsm_methods)
        -- MessageConfig tests
        , ("msgconfig_flavor", property prop_msgconfig_flavor)
        , ("msgconfig_trust", property prop_msgconfig_trust)
        -- MessageReader tests
        , ("msgreader_error_constants", property prop_msgreader_errors)
        -- QueryFlags tests
        , ("queryflags_dfq", property prop_queryflags_dfq)
        , ("queryflags_selltype", property prop_queryflags_selltype)
        -- ClassifiedFlags tests
        , ("classified_pack", property prop_classified_pack)
        , ("classified_query", property prop_classified_query)
        -- EventFlags tests
        , ("eventflags_values", property prop_eventflags)
        -- LoginFlags tests
        , ("loginflags_values", property prop_loginflags)
        , ("loginkick_values", property prop_loginkick)
        -- ExtendedStatus tests
        , ("extstatus_providers", property prop_extstatus_providers)
        , ("extstatus_cache", property prop_extstatus_cache)
        -- InstantMessage tests
        , ("im_enum_values", property prop_im_enum_vals)
        , ("im_constants", property prop_im_constants)
        -- DBStrings tests
        , ("dbstrings_buf_sizes", property prop_dbstrings_buf)
        , ("dbstrings_name_lens", property prop_dbstrings_names)
        -- Invite tests
        , ("invite_constants", property prop_invite_constants)
        -- MessageTemplateParser tests
        , ("template_parse_basic", property prop_template_parse_basic)
        , ("template_tokenizer", property prop_template_tokenizer)
        -- Xfer tests
        , ("xfer_status_enum", property prop_xfer_status)
        , ("xfer_error_codes", property prop_xfer_errors)
        , ("xfer_data_create", property prop_xfer_data_create)
        -- Mail tests
        , ("mail_config", property prop_mail_config)
        -- PartSysPacket tests
        , ("partsys_constants", property prop_partsys_constants)
        , ("partsys_default", property prop_partsys_default_init)
        -- UserOperation tests
        , ("userop_add_find", property prop_userop_add_find)
        , ("userop_expire", property prop_userop_expire)
        -- TrustedMessageService tests
        , ("trusted_validate", property prop_trusted_validate)
        -- TransferSource tests
        , ("tsrc_asset_default", property prop_tsrc_asset_default)
        , ("tsrc_file_default", property prop_tsrc_file_default)
        -- TransferTarget tests
        , ("ttgt_defaults", property prop_ttgt_defaults)
        -- RegionFlags tests
        , ("regionflags_prelude", property prop_regionflags_prelude)
        , ("regionflags_estate", property prop_regionflags_estate)
        -- TeleportFlags tests
        , ("teleportflags_mask", property prop_teleportflags_mask)
        , ("teleportflags_lure", property prop_teleportflags_lure)
        -- FollowCamParams tests
        , ("followcam_params_enum", property prop_followcam_params_enum)
        -- MsgVariableType tests
        , ("msgvartype_enum", property prop_msgvartype_enum)
        -- PatchDCT tests
        , ("patchdct_codes", property prop_patchdct_codes)
        , ("patchdct_headers", property prop_patchdct_headers)
        , ("patchdct_dequantize_corners", property prop_patchdct_dequantize_corners)
        , ("patchdct_icosines_dc_row", property prop_patchdct_icosines_dc_row)
        , ("patchdct_decopy_origin", property prop_patchdct_decopy_origin)
        , ("patchdct_idct_zero", property prop_patchdct_idct_zero)
        , ("patchdct_idct_dc", property prop_patchdct_idct_dc)
        -- Size-32 AURORA_LAND_LAYER path (Stage C.3)
        , ("patchdct_dequantize_corners_32", property prop_patchdct_dequantize_corners_32)
        , ("patchdct_icosines_dc_row_32", property prop_patchdct_icosines_dc_row_32)
        , ("patchdct_decopy_origin_32", property prop_patchdct_decopy_origin_32)
        , ("patchdct_idct_zero_32", property prop_patchdct_idct_zero_32)
        , ("patchdct_idct_dc_32", property prop_patchdct_idct_dc_32)
        -- Machine tests
        , ("machine_default", property prop_machine_default)
        , ("machine_enum", property prop_machine_enum)
        -- Net tests
        , ("net_constants", property prop_net_consts)
        -- PacketBuffer tests
        , ("packetbuffer_create", property prop_packetbuffer_create)
        -- BlowfishCipher tests
        , ("blowfish_encspace", property prop_blowfish_encspace)
        -- Buffer tests
        , ("buffer_channels", property prop_buffer_channels)
        , ("buffer_segment", property prop_buffer_segment)
        -- IOUtil tests
        , ("ioutil_types", property prop_ioutil_types)
        -- Service tests
        , ("service_register", property prop_service_register)
        -- ServiceBuilder tests
        , ("russ_format", property prop_russ_format)
        -- LLSDMessageBuilder tests
        , ("sdmb_new_clear", property prop_sdmb_new_clear)
        -- LLSDMessageReader tests
        , ("sdmr_set_get", property prop_sdmr_set_get)
        -- TemplateMessageBuilder tests
        , ("tmb_new_clear", property prop_tmb_new_clear)
        -- TemplateMessageReader tests
        , ("tmr_clear", property prop_tmr_clear)
        -- TemplateMessageDispatcher tests
        , ("tmd_dispatch", property prop_tmd_dispatch)
        -- XferFile tests
        , ("xferfile_create", property prop_xferfile_create)
        -- XferMem tests
        , ("xfermem_create", property prop_xfermem_create)
        -- XferVFile tests
        , ("xfervfile_create", property prop_xfervfile_create)
        -- HttpNode tests
        , ("httpnode_contexts", property prop_httpnode_contexts)
        -- SDAppServices tests
        , ("sdappservices_paths", property prop_sdapp_paths)
        -- MessagePrehash tests
        , ("msgprehash_version", property prop_msgprehash_version)
        -- IOBuffer tests
        , ("iobuffer_create", property prop_iobuffer_create)
        -- IOSocket tests
        , ("iosocket_types", property prop_iosocket_types)
        -- BufferStream tests
        , ("bufferstream_create", property prop_bufferstream_create)
        -- IOHttpServer tests
        , ("iohttpserver_timeout", property prop_iohttpserver_timeout)
        -- PumpIO tests
        , ("pumpio_constants", property prop_pumpio_constants)
        ]
  results <- mapM runProp props
  let allOk = and results
  putStrLn $ if allOk
    then "All LLMessage properties passed."
    else "Some LLMessage properties FAILED."
  pure allOk
  where
    runProp (name, prop) = do
      putStrLn $ "  Testing: " ++ name
      qcReplayWith stdArgs { maxSuccess = 200 } name prop

-- ============================================================
-- Host properties
-- ============================================================

prop_host_fromParts :: Word8 -> Word8 -> Word8 -> Word8 -> Word16 -> Bool
prop_host_fromParts a b c d port =
  let h = hostFromParts a b c d port
  in hostPort h == port && hostIsOk h || (a == 0 && b == 0 && c == 0 && d == 0 && port == 0)

prop_host_roundtrip_string :: Property
prop_host_roundtrip_string =
  forAll (choose (1, 255)) $ \a ->
  forAll (choose (0, 255)) $ \b ->
  forAll (choose (0, 255)) $ \c ->
  forAll (choose (0, 255)) $ \d ->
  forAll (choose (1, 65535)) $ \p ->
    let h = hostFromParts a b c d p
        s = hostToString h
        h2 = hostFromString s
    in hostIP h2 == hostIP h && hostPort h2 == hostPort h

prop_host_null :: Bool
prop_host_null = hostIsNull nullHost && not (hostIsOk nullHost)

prop_host_isOk :: Property
prop_host_isOk =
  forAll (choose (1, maxBound)) $ \ip ->
  forAll (choose (1, maxBound)) $ \port ->
    hostIsOk (LLHost ip port)

-- ============================================================
-- RegionHandle properties
-- ============================================================

prop_regionHandle_roundtrip :: Word32 -> Word32 -> Bool
prop_regionHandle_roundtrip gx gy =
  let h = toRegionHandle gx gy
      (gx', gy') = fromRegionHandle h
  in gx' == gx && gy' == gy

prop_regionHandle_grid :: Property
prop_regionHandle_grid =
  forAll (choose (0, 10000)) $ \gridX ->
  forAll (choose (0, 10000)) $ \gridY ->
    let h = gridToRegionHandle gridX gridY
        (gx, gy) = gridFromRegionHandle h
    in gx == gridX && gy == gridY

prop_regionWidth :: Bool
prop_regionWidth = regionWidthUnits == 256 && regionWidthMeters == 256.0

-- ============================================================
-- XORCipher properties
-- ============================================================

prop_xor_roundtrip :: Property
prop_xor_roundtrip =
  forAll (fmap BS.pack $ listOf1 arbitrary) $ \key ->
  forAll (fmap BS.pack $ listOf arbitrary) $ \dat ->
    xorDecrypt key (xorEncrypt key dat) == dat

prop_xor_empty_key :: Property
prop_xor_empty_key =
  forAll (fmap BS.pack $ listOf arbitrary) $ \dat ->
    xorEncrypt BS.empty dat == dat

prop_xor_self_inverse :: Property
prop_xor_self_inverse =
  forAll (fmap BS.pack $ listOf1 arbitrary) $ \key ->
  forAll (fmap BS.pack $ listOf arbitrary) $ \dat ->
    xorEncrypt key (xorEncrypt key dat) == dat

-- ============================================================
-- DataPacker properties
-- ============================================================

prop_packer_u8 :: Word8 -> Property
prop_packer_u8 v = ioProperty $ do
  dp <- newDataPacker
  packU8 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackU8 dp2
  pure (v' == v)

prop_packer_u16 :: Word16 -> Property
prop_packer_u16 v = ioProperty $ do
  dp <- newDataPacker
  packU16 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackU16 dp2
  pure (v' == v)

prop_packer_u32 :: Word32 -> Property
prop_packer_u32 v = ioProperty $ do
  dp <- newDataPacker
  packU32 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackU32 dp2
  pure (v' == v)

prop_packer_u64 :: Word64 -> Property
prop_packer_u64 v = ioProperty $ do
  dp <- newDataPacker
  packU64 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackU64 dp2
  pure (v' == v)

prop_packer_s8 :: Int8 -> Property
prop_packer_s8 v = ioProperty $ do
  dp <- newDataPacker
  packS8 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackS8 dp2
  pure (v' == v)

prop_packer_s16 :: Int16 -> Property
prop_packer_s16 v = ioProperty $ do
  dp <- newDataPacker
  packS16 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackS16 dp2
  pure (v' == v)

prop_packer_s32 :: Int32 -> Property
prop_packer_s32 v = ioProperty $ do
  dp <- newDataPacker
  packS32 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackS32 dp2
  pure (v' == v)

prop_packer_f32 :: Float -> Property
prop_packer_f32 v = ioProperty $ do
  dp <- newDataPacker
  packF32 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackF32 dp2
  -- NaN /= NaN, so check bit-exact via isNaN
  pure (v' == v || (isNaN v && isNaN v'))

prop_packer_f64 :: Double -> Property
prop_packer_f64 v = ioProperty $ do
  dp <- newDataPacker
  packF64 dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackF64 dp2
  pure (v' == v || (isNaN v && isNaN v'))

prop_packer_bool :: Bool -> Property
prop_packer_bool v = ioProperty $ do
  dp <- newDataPacker
  packBool dp v
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  v' <- unpackBool dp2
  pure (v' == v)

-- Only test ASCII strings (no null bytes in the middle)
prop_packer_string :: Property
prop_packer_string =
  forAll (listOf $ choose ('a', 'z')) $ \s ->
    ioProperty $ do
      dp <- newDataPacker
      packString dp s
      bs <- packerToByteString dp
      dp2 <- packerFromByteString bs
      s' <- unpackString dp2
      pure (s' == s)

prop_packer_binary :: Property
prop_packer_binary =
  forAll (fmap BS.pack $ listOf arbitrary) $ \dat ->
    ioProperty $ do
      dp <- newDataPacker
      packBinaryData dp dat
      bs <- packerToByteString dp
      dp2 <- packerFromByteString bs
      dat' <- unpackBinaryData dp2
      pure (dat' == dat)

prop_packer_uuid :: Property
prop_packer_uuid = ioProperty $ do
  dp <- newDataPacker
  packUUID dp nullUUID
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  u <- unpackUUID dp2
  pure (u == nullUUID)

prop_packer_reset :: Property
prop_packer_reset = ioProperty $ do
  dp <- newDataPacker
  packU32 dp 42
  packerReset dp
  sz <- packerSize dp
  pure (sz == 0)

-- ============================================================
-- Flags properties
-- ============================================================

prop_region_flags_default :: Bool
prop_region_flags_default =
  isFlagSet REGION_FLAGS_DEFAULT REGION_FLAGS_ALLOW_LANDMARK &&
  isFlagSet REGION_FLAGS_DEFAULT REGION_FLAGS_ALLOW_SET_HOME &&
  isFlagSet REGION_FLAGS_DEFAULT REGION_FLAGS_ALLOW_PARCEL_CHANGES &&
  isFlagSet REGION_FLAGS_DEFAULT REGION_FLAGS_ALLOW_VOICE &&
  not (isFlagSet REGION_FLAGS_DEFAULT REGION_FLAGS_ALLOW_DAMAGE)

prop_prelude_roundtrip :: Word64 -> Bool
prop_prelude_roundtrip flags =
  let flags' = setPreludeFlags flags
  in isPrelude flags' &&
     not (isPrelude (unsetPreludeFlags flags'))

prop_teleport_mask :: Bool
prop_teleport_mask =
  let f flags flag = (flags .&. flag) /= (0 :: Word32)
  in f TELEPORT_FLAGS_MASK_VIA TELEPORT_FLAGS_VIA_LURE &&
     f TELEPORT_FLAGS_MASK_VIA TELEPORT_FLAGS_VIA_LANDMARK &&
     f TELEPORT_FLAGS_MASK_VIA TELEPORT_FLAGS_VIA_HOME &&
     f TELEPORT_FLAGS_MASK_VIA TELEPORT_FLAGS_VIA_LOGIN

prop_im_enum :: Bool
prop_im_enum =
  IM_NOTHING_SPECIAL /= IM_MESSAGEBOX &&
  IM_TYPING_STOP /= IM_TYPING_START

prop_followcam_enum :: Bool
prop_followcam_enum =
  fromEnum FOLLOWCAM_PITCH == 0 &&
  fromEnum FOLLOWCAM_FOCUS_LOCKED == 22

-- ============================================================
-- Dispatcher properties
-- ============================================================

prop_dispatcher_add_dispatch :: Property
prop_dispatcher_add_dispatch = ioProperty $ do
  d <- newDispatcher
  _ <- addHandler d "test" (\_ _ _ -> pure True)
  present <- isHandlerPresent d "test"
  result <- dispatch d "test" nullUUID []
  pure (present && result)

prop_dispatcher_not_present :: Property
prop_dispatcher_not_present = ioProperty $ do
  d <- newDispatcher
  present <- isHandlerPresent d "nonexistent"
  result <- dispatch d "nonexistent" nullUUID []
  pure (not present && not result)

-- ============================================================
-- AvatarName properties
-- ============================================================

prop_avatar_legacy_name :: Bool
prop_avatar_legacy_name =
  let an = avatarNameFromLegacy "John Smith"
  in getLegacyName an == "John Smith" &&
     anLegacyFirstName an == "John" &&
     anLegacyLastName an == "Smith" &&
     anUsername an == "john.smith"

prop_avatar_complete_name :: Bool
prop_avatar_complete_name =
  let an = emptyAvatarName { anLegacyFirstName = "Bob"
                           , anLegacyLastName = "Resident"
                           , anIsDisplayNameDefault = True }
  in getLegacyName an == "Bob"

-- ============================================================
-- Throttle properties
-- ============================================================

prop_throttle_rate :: Positive Float -> Property
prop_throttle_rate (Positive rate) = ioProperty $ do
  t <- newThrottle rate
  r <- throttleGetRate t
  pure (r == rate)

-- ============================================================
-- MeanCollision properties
-- ============================================================

prop_meancollision_enum :: Bool
prop_meancollision_enum =
  fromEnum MeanInvalid == 0 &&
  fromEnum MeanPhysicalObjectCollide == 5

-- ============================================================
-- NameValue properties
-- ============================================================

prop_nv_parse_string :: Bool
prop_nv_parse_string =
  case parseNameValue "FirstName STRING RW SV = John" of
    Just nv -> nvName nv == "FirstName" &&
               nvType nv == NVT_STRING &&
               nvClass nv == NVC_READ_WRITE &&
               nvSendto nv == NVS_SIM_VIEWER &&
               nvData nv == NVDString "John"
    Nothing -> False

prop_nv_type_strings :: Bool
prop_nv_type_strings =
  nvTypeFromString "STRING" == NVT_STRING &&
  nvTypeFromString "F32" == NVT_F32 &&
  nvTypeFromString "VEC3" == NVT_VEC3 &&
  nvTypeFromString "bogus" == NVT_NULL

-- ============================================================
-- PartData properties
-- ============================================================

prop_partdata_default :: Bool
prop_partdata_default =
  pdFlags defaultPartData == 0 &&
  pdBlendFuncSrc defaultPartData == LL_PART_BF_SOURCE_ALPHA &&
  pdBlendFuncDst defaultPartData == LL_PART_BF_ONE_MINUS_SOURCE_ALPHA

prop_partdata_roundtrip :: Property
prop_partdata_roundtrip = ioProperty $ do
  -- Pack default part data and unpack, should match
  dp <- newDataPacker
  packPartData dp defaultPartData
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  pd' <- unpackPartData dp2
  pure (pd' == defaultPartData)

prop_partsys_roundtrip :: Property
prop_partsys_roundtrip = ioProperty $ do
  dp <- newDataPacker
  packPartSysData dp defaultPartSysData
  bs <- packerToByteString dp
  dp2 <- packerFromByteString bs
  ps' <- unpackPartSysData dp2
  pure (ps' == defaultPartSysData)

prop_partdata_script_enum :: Bool
prop_partdata_script_enum =
  fromEnum LLPS_PART_FLAGS == 0 &&
  fromEnum LLPS_PART_END_GLOW == 27

-- ============================================================
-- Circuit properties
-- ============================================================

prop_circuit_sequence :: Property
prop_circuit_sequence = ioProperty $ do
  let host = hostFromParts 10 0 0 1 9000
  cd <- newCircuitData host 12345
  s0 <- circuitNextSequence cd
  s1 <- circuitNextSequence cd
  s2 <- circuitNextSequence cd
  pure (s0 == 0 && s1 == 1 && s2 == 2)

prop_circuit_acks :: Property
prop_circuit_acks = ioProperty $ do
  let host = hostFromParts 10 0 0 1 9000
  cd <- newCircuitData host 12345
  circuitAddPendingAck cd 100
  circuitAddPendingAck cd 200
  circuitAddPendingAck cd 300
  acks <- circuitGetPendingAcks cd
  -- After get, pending should be empty
  acks2 <- circuitGetPendingAcks cd
  pure (length acks == 3 && null acks2)

prop_circuit_add_lookup :: Property
prop_circuit_add_lookup = ioProperty $ do
  circ <- newCircuit
  let host = hostFromParts 192 168 1 100 12345
  _ <- circuitAdd circ host 42
  result <- circuitLookup circ host
  all_ <- circuitGetAll circ
  pure (case result of
    Just cd -> cdCircuitCode cd == 42 && length all_ == 1
    Nothing -> False)

prop_circuit_remove :: Property
prop_circuit_remove = ioProperty $ do
  circ <- newCircuit
  let host = hostFromParts 192 168 1 100 12345
  _ <- circuitAdd circ host 42
  circuitRemove circ host
  result <- circuitLookup circ host
  pure (case result of { Nothing -> True; Just _ -> False })

prop_circuit_flags :: Bool
prop_circuit_flags =
  LL_ACK_FLAG == 0x10 &&
  LL_RELIABLE_FLAG == 0x40 &&
  LL_RESENT_FLAG == 0x20 &&
  LL_ZERO_CODE_FLAG == 0x80 &&
  LL_PACKET_ID_SIZE == 6

-- ============================================================
-- MessageTemplate properties
-- ============================================================

prop_template_build :: Bool
prop_template_build =
  let var1 = newMessageVariable "AgentID" MVT_LLUUID 16
      var2 = newMessageVariable "SessionID" MVT_LLUUID 16
      blk  = addVariableToBlock (newMessageBlock "AgentData" MBT_SINGLE 1) var1
      blk' = addVariableToBlock blk var2
      tpl  = addBlockToTemplate (newMessageTemplate "AgentUpdate" 4 MFT_HIGH) blk'
  in mtName tpl == "AgentUpdate" &&
     mtMessageNumber tpl == 4 &&
     mtFrequency tpl == MFT_HIGH &&
     case templateGetBlock tpl "AgentData" of
       Just b  -> mbTotalSize b == 32 &&
                  case blockGetVariable b "AgentID" of
                    Just v  -> mvType v == MVT_LLUUID && mvSize v == 16
                    Nothing -> False
       Nothing -> False

prop_template_freq_bytes :: Bool
prop_template_freq_bytes =
  msgFrequencyBytes MFT_NULL == 0 &&
  msgFrequencyBytes MFT_HIGH == 1 &&
  msgFrequencyBytes MFT_MEDIUM == 2 &&
  msgFrequencyBytes MFT_LOW == 4

prop_template_var_types :: Bool
prop_template_var_types =
  fromEnum MVT_NULL == 0 &&
  fromEnum MVT_U8 == 3 &&
  fromEnum MVT_LLUUID == 17 &&
  fromEnum MVT_EOL == 24

-- ============================================================
-- PacketRing properties
-- ============================================================

prop_ring_add_get :: Property
prop_ring_add_get = ioProperty $ do
  ring <- newPacketRing
  let host = hostFromParts 10 0 0 1 9000
      pkt  = newPacketBuffer (BS.pack [1,2,3,4]) host
  ringAddInbound ring pkt
  n <- ringGetNumBuffered ring
  nb <- ringGetNumBufferedBytes ring
  result <- ringGetNextInbound ring
  n2 <- ringGetNumBuffered ring
  pure (n == 1 && nb == 4 && n2 == 0 &&
        case result of
          Just p  -> pbData p == BS.pack [1,2,3,4] && pbHost p == host
          Nothing -> False)

prop_ring_stats :: Property
prop_ring_stats = ioProperty $ do
  ring <- newPacketRing
  ringAddActualIn ring 1000
  ringAddActualOut ring 500
  inB <- ringGetActualInBytes ring
  outB <- ringGetActualOutBytes ring
  inB' <- ringResetActualIn ring
  inB2 <- ringGetActualInBytes ring
  pure (inB == 1000 && outB == 500 && inB' == 1000 && inB2 == 0)

-- ============================================================
-- TransferManager properties
-- ============================================================

prop_transfer_add_lookup :: Property
prop_transfer_add_lookup = ioProperty $ do
  tm <- newTransferManager
  let host = hostFromParts 10 0 0 1 9000
      ti = TransferInfo
        { tiTransferID = nullUUID
        , tiSourceType = LLTST_ASSET
        , tiTargetType = LLTTT_VFILE
        , tiChannelType = LLTCT_ASSET
        , tiHost = host
        , tiState = TS_Pending
        , tiSize = 0
        , tiLastPacketID = -1
        , tiPriority = 1.0
        }
  tmAddTransfer tm ti
  result <- tmLookupTransfer tm nullUUID
  tmRemoveTransfer tm nullUUID
  result2 <- tmLookupTransfer tm nullUUID
  pure (case result of
    Just t  -> tiSourceType t == LLTST_ASSET
    Nothing -> False
   && result2 == Nothing)

prop_transfer_status :: Bool
prop_transfer_status =
  isTransferSuccess LLTS_OK &&
  isTransferSuccess LLTS_DONE &&
  isTransferSuccess LLTS_SKIP &&
  not (isTransferSuccess LLTS_ERROR) &&
  not (isTransferSuccess LLTS_ABORT) &&
  not (isTransferSuccess LLTS_UNKNOWN_SOURCE) &&
  not (isTransferSuccess LLTS_INSUFFICIENT_PERMISSIONS)

prop_transfer_bits :: Property
prop_transfer_bits = ioProperty $ do
  tm <- newTransferManager
  tmAddBitsIn tm LLTCT_ASSET 1024
  tmAddBitsOut tm LLTCT_ASSET 512
  bIn <- tmGetBitsIn tm LLTCT_ASSET
  bOut <- tmGetBitsOut tm LLTCT_ASSET
  tmResetBits tm
  bIn2 <- tmGetBitsIn tm LLTCT_ASSET
  pure (bIn == 1024 && bOut == 512 && bIn2 == 0)

-- ============================================================
-- XferManager properties
-- ============================================================

prop_xfer_next_id :: Property
prop_xfer_next_id = ioProperty $ do
  xm <- newXferManager
  id1 <- xmGetNextID xm
  id2 <- xmGetNextID xm
  id3 <- xmGetNextID xm
  pure (id1 == 1 && id2 == 2 && id3 == 3)

prop_xfer_limits :: Property
prop_xfer_limits = ioProperty $ do
  xm <- newXferManager
  defOut <- xmGetMaxOutgoing xm
  defIn <- xmGetMaxIncoming xm
  xmSetMaxOutgoing xm 50
  xmSetMaxIncoming xm 100
  newOut <- xmGetMaxOutgoing xm
  newIn <- xmGetMaxIncoming xm
  pure (defOut == 10 && defIn == 64 && newOut == 50 && newIn == 100)

prop_xfer_status_enum :: Bool
prop_xfer_status_enum =
  fromEnum XS_Uninitialized == 0 &&
  fromEnum XS_Complete == 4 &&
  fromEnum XS_None == 6

-- ============================================================
-- ZeroCoding properties
-- ============================================================

prop_zero_roundtrip :: Property
prop_zero_roundtrip =
  forAll (fmap BS.pack $ vectorOf 10 arbitrary) $ \body ->
    let -- Build a fake packet with 6-byte header + body
        header = BS.pack [0, 0, 0, 0, 0, 0]
        pkt = header <> body
        encoded = zeroCodeEncode pkt
        decoded = zeroCodeDecode encoded
    in decoded == pkt

prop_decodeMatchesSpec :: Property
prop_decodeMatchesSpec =
  forAll genEncodedPacket $ \pkt ->
    zeroCodeDecode pkt === zeroCodeDecodeSpec pkt

prop_decodeRoundtrip :: Property
prop_decodeRoundtrip =
  forAll genRawPacket $ \pkt ->
    zeroCodeDecode (zeroCodeEncode pkt) === pkt

prop_encodeMatchesSpec :: Property
prop_encodeMatchesSpec =
  forAll genRawPacket $ \pkt ->
    zeroCodeEncode pkt === zeroCodeEncodeSpec pkt

genEncodedPacket :: Gen BS.ByteString
genEncodedPacket = frequency
  [ (10, genShortPacket)
  , (50, BS.pack <$> resize 512 arbitrary)
  , (20, packetWithBody <$> genZeroHeavyBody 2048)
  , (4, pure (packetWithBody (BS.concat (replicate 258 (BS.pack [0, 255])))))
  , (2, pure (packetWithBody (BS.concat (replicate 128 (BS.pack [0, 0])))))
  , (2, packetWithBody . BS.pack <$> resize 256 (listOf (elements [0, 0, 1, 127, 255])))
  , (4, do
        prefix <- BS.pack <$> resize 512 (listOf (choose (1, 255)))
        pure (packetWithBody (prefix <> BS.singleton 0)))
  , (4, pure (packetWithBody (capEncodedBody 0)))
  , (4, pure (packetWithBody (capEncodedBody 1)))
    -- long runs: 0x00, k further 0x00 (256 zeros each), then a count
  , (10, packetWithBody . BS.concat <$> resize 64 (listOf genLongRunToken))
  , (2, pure (packetWithBody (BS.replicate 300 0)))
  , (2, pure (packetWithBody (BS.replicate 256 0 <> BS.pack [255, 7])))
  , (2, pure (packetWithBody (BS.replicate 257 0 <> BS.pack [1])))
  ]

-- | A token mix that exercises the 256-per-extra-0x00 rule: literals, plain
-- runs, long runs (k extra 0x00), and a run cut off at the end.
genLongRunToken :: Gen BS.ByteString
genLongRunToken = frequency
  [ (4, BS.singleton <$> choose (1, 255))
  , (3, (\c -> BS.pack [0, c]) <$> choose (1, 255))
  , (3, do
        k <- choose (1, 4)
        c <- choose (1, 255)
        pure (BS.replicate (1 + k) 0 <> BS.singleton c))
  , (1, (\k -> BS.replicate k 0) <$> choose (1, 3))
  ]

-- | @00@, k further @00@, then N decodes to 256*k + N zeros.
prop_zero_longRun :: Property
prop_zero_longRun =
  forAll (choose (0, 4)) $ \k ->
  forAll (choose (1, 255 :: Int)) $ \n ->
    let hdr = BS.pack [0x80, 0, 0, 0, 1, 0]
        coded = hdr <> BS.pack [0x41] <> BS.replicate (1 + k) 0
                    <> BS.pack [fromIntegral n, 0x42]
    in zeroCodeDecode coded
         === hdr <> BS.pack [0x41] <> BS.replicate (256 * k + n) 0 <> BS.pack [0x42]

-- | What we SEND: every 0x00 in an encoded body is followed by a count of
-- 1-255, so no receiver ever sees a long-run token from us.
prop_zero_encodeWellCoded :: Property
prop_zero_encodeWellCoded =
  forAll genRawPacket $ \pkt ->
    let body = BS.drop 6 (zeroCodeEncode pkt)
        ok [] = True
        ok (0 : c : rest) = c /= 0 && ok rest
        ok (0 : []) = False
        ok (_ : rest) = ok rest
    in BS.length pkt <= 6 || ok (BS.unpack body)

-- | The strict framing walk reports the size the decoder produces, and
-- refuses exactly the packets whose input ends inside a run.
prop_zero_checkRunsMatchesDecode :: Property
prop_zero_checkRunsMatchesDecode =
  forAll genEncodedPacket $ \pkt ->
    -- every 0x00 opens or extends a run and counts are never 0x00, so the
    -- input ends inside a run exactly when its last body byte is 0x00
    let cutOff = BS.length pkt > 6 && BS.last pkt == 0
    in case zeroCodeCheckRuns (6 + 65536) pkt of
         Right n -> not cutOff .&&. n === BS.length (zeroCodeDecode pkt)
         Left ZeroRunCutOff -> property cutOff
         Left ZeroRunPastLimit ->
           property (BS.length (zeroCodeDecode pkt) == 6 + 65536)

genRawPacket :: Gen BS.ByteString
genRawPacket = frequency
  [ (10, genShortPacket)
  , (50, packetWithBody . BS.pack <$> resize 2048 arbitrary)
  , (25, packetWithBody <$> genZeroHeavyBody 4096)
  , (10, do
        count <- choose (256, 1024)
        pure (packetWithBody (BS.replicate count 0)))
  , (3, pure (packetWithBody (BS.replicate 65535 0)))
  , (2, pure (packetWithBody (BS.replicate 65536 0)))
  ]

genShortPacket :: Gen BS.ByteString
genShortPacket = do
  count <- choose (0, 6)
  BS.pack <$> vectorOf count arbitrary

genZeroHeavyBody :: Int -> Gen BS.ByteString
genZeroHeavyBody maxLength = do
  count <- choose (0, maxLength)
  BS.pack <$> vectorOf count (frequency [(7, pure 0), (3, choose (1, 255))])

packetWithBody :: BS.ByteString -> BS.ByteString
packetWithBody body = BS.pack [0, 1, 2, 3, 4, 5] <> body

capEncodedBody :: Word8 -> BS.ByteString
capEncodedBody extra =
  BS.concat (replicate 257 (BS.pack [0, 255])) <> BS.pack [0, 1 + extra]

prop_zero_no_zeros :: Property
prop_zero_no_zeros =
  forAll (fmap BS.pack $ listOf1 (choose (1, 255))) $ \body ->
    let header = BS.pack [0, 0, 0, 0, 0, 0]
        pkt = header <> body
        encoded = zeroCodeEncode pkt
    in encoded == pkt  -- No zeros means no compression

prop_zero_all_zeros :: Property
prop_zero_all_zeros = ioProperty $ do
  let header = BS.pack [0, 0, 0, 0, 0, 0]
      body = BS.replicate 100 0
      pkt = header <> body
      encoded = zeroCodeEncode pkt
      decoded = zeroCodeDecode encoded
  -- Encoded should be smaller (100 zeros compressed)
  pure (decoded == pkt && BS.length encoded < BS.length pkt)

prop_zero_flag :: Bool
prop_zero_flag =
  let pkt = BS.pack [0, 1, 2, 3, 4, 5]
      flagged = setZeroCodingFlag pkt
      cleared = clearZeroCodingFlag flagged
  in hasZeroCodingFlag flagged &&
     not (hasZeroCodingFlag pkt) &&
     not (hasZeroCodingFlag cleared)

-- ============================================================
-- MessageSystem properties
-- ============================================================

prop_msgsys_new_message :: Property
prop_msgsys_new_message = ioProperty $ do
  circ <- newCircuit
  ms <- newMessageSystem circ
  -- Register a template
  let tpl = newMessageTemplate "TestMsg" 1 MFT_HIGH
  msRegisterTemplate ms tpl
  -- Build a message
  ok <- msNewMessage ms "TestMsg"
  name <- msGetCurrentMsgName ms
  built <- msIsMessageBuilt ms
  -- Try nonexistent message
  bad <- msNewMessage ms "NonExistent"
  pure (ok && name == Just "TestMsg" && built && not bad)

prop_msgsys_build_read :: Property
prop_msgsys_build_read = ioProperty $ do
  circ <- newCircuit
  ms <- newMessageSystem circ
  let tpl = newMessageTemplate "AgentUpdate" 4 MFT_HIGH
  msRegisterTemplate ms tpl
  -- Build
  _ <- msNewMessage ms "AgentUpdate"
  _ <- msNextBlock ms "AgentData"
  _ <- msAddU32 ms "Flags" 42
  _ <- msAddBool ms "Active" True
  sz <- msGetMessageSize ms
  pure (sz > 0)

prop_msgsys_template_reg :: Property
prop_msgsys_template_reg = ioProperty $ do
  circ <- newCircuit
  ms <- newMessageSystem circ
  let tpl1 = newMessageTemplate "Msg1" 1 MFT_HIGH
      tpl2 = newMessageTemplate "Msg2" 0xFF01 MFT_MEDIUM
      tpl3 = newMessageTemplate "Msg3" 0xFFFF0001 MFT_LOW
  msRegisterTemplate ms tpl1
  msRegisterTemplate ms tpl2
  msRegisterTemplate ms tpl3
  r1 <- msLookupTemplate ms "Msg1"
  r2 <- msLookupTemplateByNumber ms 0xFF01
  r3 <- msLookupTemplate ms "Missing"
  pure (case (r1, r2, r3) of
    (Just t1, Just t2, Nothing) -> mtFrequency t1 == MFT_HIGH && mtFrequency t2 == MFT_MEDIUM
    _ -> False)

prop_msgsys_circuit :: Property
prop_msgsys_circuit = ioProperty $ do
  circ <- newCircuit
  ms <- newMessageSystem circ
  let host = hostFromParts 10 0 0 1 9000
  msEnableCircuit ms host 12345
  cd <- circuitLookup circ host
  msDisableCircuit ms host
  cd2 <- circuitLookup circ host
  pure (case (cd, cd2) of
    (Just _, Nothing) -> True
    _ -> False)

-- ============================================================
-- AssetStorage properties
-- ============================================================

prop_asset_add_find :: Property
prop_asset_add_find = ioProperty $ do
  as <- newAssetStorage
  let req = AssetRequest
        { arUUID = nullUUID
        , arType = AT_TEXTURE
        , arReqType = RT_DOWNLOAD
        , arHost = hostFromParts 10 0 0 1 9000
        , arIsPriority = False
        , arIsTemp = False
        , arTime = 0.0
        }
  asAddRequest as req
  found <- asFindRequest as nullUUID AT_TEXTURE RT_DOWNLOAD
  count <- asGetPendingDownloads as
  asRemoveRequest as nullUUID AT_TEXTURE RT_DOWNLOAD
  count2 <- asGetPendingDownloads as
  pure (case found of { Just _ -> True; Nothing -> False }
        && count == 1 && count2 == 0)

prop_asset_toxic :: Property
prop_asset_toxic = ioProperty $ do
  as <- newAssetStorage
  asMarkToxic as nullUUID 12345
  t1 <- asIsToxic as nullUUID
  asFlushToxic as
  t2 <- asIsToxic as nullUUID
  pure (t1 && not t2)

prop_asset_error_codes :: Bool
prop_asset_error_codes =
  LL_ERR_ASSET_REQUEST_FAILED == (-1) &&
  LL_ERR_ASSET_REQUEST_NOT_IN_DATABASE == (-4) &&
  LL_ERR_PRICE_MISMATCH == (-23018)

-- ============================================================
-- AvatarNameCache properties
-- ============================================================

prop_anc_insert_get :: Property
prop_anc_insert_get = ioProperty $ do
  anc <- newAvatarNameCache
  let name = avatarNameFromLegacy "Test User"
  ancInsert anc nullUUID name
  result <- ancGet anc nullUUID
  count <- ancGetCachedCount anc
  ancErase anc nullUUID
  count2 <- ancGetCachedCount anc
  pure (case result of
    Just n  -> getLegacyName n == "Test User"
    Nothing -> False
   && count == 1 && count2 == 0)

prop_anc_async_cached :: Property
prop_anc_async_cached = ioProperty $ do
  anc <- newAvatarNameCache
  let name = avatarNameFromLegacy "Cached Name"
  ancInsert anc nullUUID name
  -- Async should fire callback immediately since it's cached
  ref <- newIORef False
  ancGetAsync anc nullUUID (\_ _ -> writeIORef ref True)
  fired <- readIORef ref
  pure fired

-- ============================================================
-- CacheName properties
-- ============================================================

prop_cn_insert_get :: Property
prop_cn_insert_get = ioProperty $ do
  cn <- newCacheName
  cnInsertName cn nullUUID "John" "Smith"
  name <- cnGetFullName cn nullUUID
  uuid <- cnGetUUID cn "John" "Smith"
  sz <- cnGetSize cn
  cnClear cn
  sz2 <- cnGetSize cn
  pure (name == Just "John Smith" && uuid == Just nullUUID && sz == 1 && sz2 == 0)

prop_cn_format :: Bool
prop_cn_format =
  buildFullName "John" "Smith" == "John Smith" &&
  buildFullName "John" "Resident" == "John" &&
  buildFullName "John" "" == "John" &&
  buildUsername "John Smith" == "john.smith" &&
  buildUsername "John Resident" == "john" &&
  cleanFullName "  John   Smith  " == "John Smith"

-- ============================================================
-- CoprocedureManager properties
-- ============================================================

prop_cpm_enqueue :: Property
prop_cpm_enqueue = ioProperty $ do
  cpm <- newCoprocedureManager
  cpmInitializePool cpm "test" 10
  _ <- cpmEnqueue cpm "test" "proc1" (\_ -> pure ())
  _ <- cpmEnqueue cpm "test" "proc2" (\_ -> pure ())
  pending <- cpmCountPending cpm
  total_ <- cpmCount cpm
  cpmClosePool cpm "test"
  pending2 <- cpmCountPending cpm
  pure (pending == 2 && total_ == 2 && pending2 == 0)

-- ============================================================
-- ExperienceCache properties
-- ============================================================

prop_exc_insert_get :: Property
prop_exc_insert_get = ioProperty $ do
  exc <- newExperienceCache
  let ed = emptyExperienceData { edExperienceID = nullUUID, edName = "Test Experience" }
  excInsert exc ed
  result <- excGet exc nullUUID
  count <- excGetCachedCount exc
  excErase exc nullUUID
  count2 <- excGetCachedCount exc
  pure (case result of
    Just e  -> edName e == "Test Experience"
    Nothing -> False
   && count == 1 && count2 == 0)

prop_exc_flags :: Bool
prop_exc_flags =
  EXPERIENCE_INVALID == 1 &&
  EXPERIENCE_PRIVILEGED == 8 &&
  EXPERIENCE_GRID == 16 &&
  EXPERIENCE_PRIVATE == 32 &&
  EXPERIENCE_DISABLED == 64 &&
  EXPERIENCE_SUSPENDED == 128

-- ============================================================
-- Cipher properties
-- ============================================================

prop_cipher_null :: Property
prop_cipher_null =
  forAll (fmap BS.pack $ listOf arbitrary) $ \dat ->
    cipherEncrypt NullCipher dat == dat &&
    cipherDecrypt NullCipher dat == dat &&
    cipherRequiredEncryptionSpace NullCipher (BS.length dat) == BS.length dat

prop_cipher_simple_roundtrip :: Property
prop_cipher_simple_roundtrip =
  forAll (fmap BS.pack $ listOf1 arbitrary) $ \key ->
  forAll (fmap BS.pack $ listOf arbitrary) $ \dat ->
    let sc = newSimpleCipher key
    in cipherDecrypt sc (cipherEncrypt sc dat) == dat

prop_cipher_simple_empty_key :: Property
prop_cipher_simple_empty_key =
  forAll (fmap BS.pack $ listOf arbitrary) $ \dat ->
    let sc = newSimpleCipher BS.empty
    in cipherEncrypt sc dat == dat

-- ============================================================
-- VehicleParams properties
-- ============================================================

prop_vehicle_types :: Bool
prop_vehicle_types =
  VEHICLE_TYPE_NONE == 0 &&
  VEHICLE_TYPE_SLED == 1 &&
  VEHICLE_TYPE_CAR == 2 &&
  VEHICLE_TYPE_BOAT == 3 &&
  VEHICLE_TYPE_AIRPLANE == 4 &&
  VEHICLE_TYPE_BALLOON == 5

prop_vehicle_flags_distinct :: Bool
prop_vehicle_flags_distinct =
  let flags = [ VEHICLE_FLAG_NO_DEFLECTION_UP, VEHICLE_FLAG_LIMIT_ROLL_ONLY
              , VEHICLE_FLAG_HOVER_WATER_ONLY, VEHICLE_FLAG_HOVER_TERRAIN_ONLY
              , VEHICLE_FLAG_HOVER_GLOBAL_HEIGHT, VEHICLE_FLAG_HOVER_UP_ONLY
              , VEHICLE_FLAG_LIMIT_MOTOR_UP, VEHICLE_FLAG_MOUSELOOK_STEER
              , VEHICLE_FLAG_MOUSELOOK_BANK, VEHICLE_FLAG_CAMERA_DECOUPLED
              ] :: [Int32]
  in and [x /= y | (i, x) <- zip [(0::Int)..] flags, (j, y) <- zip [(0::Int)..] flags, i < j]

prop_vehicle_params_range :: Bool
prop_vehicle_params_range =
  VEHICLE_LINEAR_FRICTION_TIMESCALE == 16 &&
  VEHICLE_BANKING_TIMESCALE == 40

-- ============================================================
-- PacketAck properties
-- ============================================================

prop_packetack_constants :: Bool
prop_packetack_constants =
  LL_MAX_OUT_PACKET_ID == 0x01000000 &&
  LL_MAX_RESENT_PACKETS_PER_FRAME == 100 &&
  LL_MAX_ACKED_PACKETS_PER_FRAME == 200 &&
  LL_COLLECT_ACK_TIME_MAX == 2.0 &&
  LL_ERR_CIRCUIT_GONE == (-23017) &&
  LL_ERR_TCP_TIMEOUT == (-23016)

prop_packetack_reliable_create :: Bool
prop_packetack_reliable_create =
  let params = defaultReliableParams
      pkt = newReliablePacket (BS.pack [1,2,3]) params 42 10.0
  in rpPacketID pkt == 42 &&
     rpExpirationTime pkt == 10.0 &&
     rpBuffer pkt == BS.pack [1,2,3] &&
     rpHost pkt == rppHost params &&
     rpRetries pkt == rppRetries params

prop_packetack_ping_bounds :: Bool
prop_packetack_ping_bounds =
  LL_AVERAGED_PING_MIN < LL_AVERAGED_PING_MAX &&
  LL_AVERAGED_PING_ALPHA > 0.0 &&
  LL_AVERAGED_PING_ALPHA < 1.0 &&
  INITIAL_PING_VALUE_MSEC == 1000

-- ============================================================
-- NetConstants properties
-- ============================================================

prop_net_buffer_sizes :: Bool
prop_net_buffer_sizes =
  NC.NET_BUFFER_SIZE == 8192 &&
  NC.NET_CODED_BUF_SIZE == 16384 &&
  NC.MTUBYTES == 1200 &&
  NC.ETHERNET_MTU_BYTES == 1500 &&
  NC.NET_CODED_BUF_SIZE == NC.NET_BUFFER_SIZE * 2

prop_net_timing_constants :: Bool
prop_net_timing_constants =
  NC.SEC_PER_DAY == 86400 &&
  NC.SEC_PER_HOUR == 3600 &&
  NC.SEC_PER_MIN == 60 &&
  NC.USEC_PER_SEC == 1000000 &&
  NC.SEC_PER_DAY == NC.SEC_PER_HOUR * 24 &&
  NC.SEC_PER_HOUR == NC.SEC_PER_MIN * 60 &&
  NC.SEC_TO_MICROSEC == 1000000.0 &&
  NC.MICROSEC_TO_SEC == 0.000001

-- ============================================================
-- Proxy properties
-- ============================================================

prop_proxy_default :: Bool
prop_proxy_default =
  pcProxyType defaultProxyConfig == LLPROXY_NONE &&
  pcAuthType defaultProxyConfig == SOCKS_AUTH_NONE &&
  pcUsername defaultProxyConfig == "" &&
  pcPassword defaultProxyConfig == "" &&
  pcHttpProxyPort defaultProxyConfig == 0

prop_proxy_type_enum :: Bool
prop_proxy_type_enum =
  fromEnum LLPROXY_NONE == 0 &&
  fromEnum LLPROXY_SOCKS == 1 &&
  fromEnum LLPROXY_HTTP == 2

prop_proxy_status_enum :: Bool
prop_proxy_status_enum =
  fromEnum SOCKS_OK == 0 &&
  fromEnum SOCKS_INVALID_HOST == 7 &&
  SOCKS_AUTH_FAIL /= SOCKS_OK

-- ============================================================
-- PatchCode properties
-- ============================================================

prop_patch_sizes :: Bool
prop_patch_sizes =
  PATCH_SIZE == 16 &&
  LARGE_PATCH_SIZE == 32 &&
  NORMAL_PATCH_SIZE == 16 &&
  TERRAIN_PATCH_STRIDE == 264

prop_patch_default_headers :: Bool
prop_patch_default_headers =
  let pgh = defaultPatchGroupHeader
      ph  = defaultPatchHeader
  in pghStride pgh == fromIntegral TERRAIN_PATCH_STRIDE &&
     pghPatchSize pgh == fromIntegral PATCH_SIZE &&
     pghLayerType pgh == 0 &&
     phQuantWBits ph == 136 &&
     phDCOffset ph == 0.0 &&
     phRange ph == 0 &&
     phPatchIDs ph == 0

-- ============================================================
-- MessageThrottle properties
-- ============================================================

prop_throttle_allows_first :: Property
prop_throttle_allows_first = ioProperty $ do
  mt <- newMessageThrottle 1.0
  allowed <- mtThrottleMessage mt "TestMsg" 0.0
  pure allowed

prop_throttle_blocks_fast :: Property
prop_throttle_blocks_fast = ioProperty $ do
  mt <- newMessageThrottle 1.0
  _ <- mtThrottleMessage mt "TestMsg" 0.0
  blocked <- mtThrottleMessage mt "TestMsg" 0.5  -- only 0.5s later, period is 1.0
  pure (not blocked)

prop_throttle_clear :: Property
prop_throttle_clear = ioProperty $ do
  mt <- newMessageThrottle 1.0
  _ <- mtThrottleMessage mt "TestMsg" 0.0
  mtClearThrottle mt "TestMsg"
  allowed <- mtThrottleMessage mt "TestMsg" 0.5  -- should be allowed after clear
  pure allowed

-- ============================================================
-- IOPipe properties
-- ============================================================

prop_iopipe_buffer :: Property
prop_iopipe_buffer = ioProperty $ do
  buf <- newIOBuffer
  bufferAppend buf (BS.pack [1,2,3])
  bufferAppend buf (BS.pack [4,5,6])
  dat <- bufferRead buf
  sz <- bufferSize buf
  bufferClear buf
  sz2 <- bufferSize buf
  pure (dat == BS.pack [1,2,3,4,5,6] && sz == 6 && sz2 == 0)

prop_iopipe_pump_chains :: Property
prop_iopipe_pump_chains = ioProperty $ do
  pump <- newIOPump
  let pipe1 = IOPipe "test1" (\bs -> pure (STATUS_OK, bs))
      pipe2 = IOPipe "test2" (\bs -> pure (STATUS_DONE, bs))
  pumpAddChain pump [pipe1]
  pumpAddChain pump [pipe1, pipe2]
  count <- pumpGetChainCount pump
  active <- pumpPump pump
  pure (count == 2 && active == 2)

prop_iopipe_status :: Bool
prop_iopipe_status =
  isPipeOk STATUS_OK &&
  not (isPipeOk STATUS_ERROR) &&
  isPipeDone STATUS_DONE &&
  not (isPipeDone STATUS_OK) &&
  isPipeError STATUS_ERROR &&
  not (isPipeError STATUS_OK)

-- ============================================================
-- TaskName properties
-- ============================================================

prop_taskname_enum :: Bool
prop_taskname_enum =
  fromEnum LLTASK_NULL == 0 &&
  fromEnum LLTASK_AGENT == 1 &&
  fromEnum LLTASK_CHILD_AGENT == 2 &&
  fromEnum LLTASK_TREE == 5 &&
  fromEnum LLTASK_GRASS == 11 &&
  fromEnum LLTASK_PRIMITIVE == 16 &&
  fromEnum LLTASK_TREE_NEW == 18

-- ============================================================
-- StoredMessage properties
-- ============================================================

prop_storedmsg_create :: Bool
prop_storedmsg_create =
  let sm = newStoredMessage "TestMsg" LLCommon.LLSD.LLSDUndefined
  in smName sm == "TestMsg"

-- ============================================================
-- GenericStreamingMessage properties
-- ============================================================

prop_gsm_methods :: Bool
prop_gsm_methods =
  unStreamingMethod METHOD_GLTF_MATERIAL_OVERRIDE == 0x4175 &&
  unStreamingMethod METHOD_UNKNOWN == 0xFFFF &&
  gsmMethod newGenericStreamingMessage == METHOD_UNKNOWN &&
  gsmData newGenericStreamingMessage == ""

-- ============================================================
-- MessageConfig properties
-- ============================================================

prop_msgconfig_flavor :: Property
prop_msgconfig_flavor = ioProperty $ do
  mc <- newMessageConfig
  -- Default should be TEMPLATE_FLAVOR
  f1 <- mcGetMessageFlavor mc "Unknown"
  -- Set specific flavor
  mcSetMessageConfig mc "TestMsg" LLSD_FLAVOR TRUSTED
  f2 <- mcGetMessageFlavor mc "TestMsg"
  pure (f1 == TEMPLATE_FLAVOR && f2 == LLSD_FLAVOR)

prop_msgconfig_trust :: Property
prop_msgconfig_trust = ioProperty $ do
  mc <- newMessageConfig
  t1 <- mcGetSenderTrust mc "Unknown"
  mcSetMessageConfig mc "Trusted" TEMPLATE_FLAVOR TRUSTED
  t2 <- mcGetSenderTrust mc "Trusted"
  v <- mcIsValidMessage mc "Trusted"
  v2 <- mcIsValidMessage mc "Missing"
  pure (t1 == TRUST_NOT_SET && t2 == TRUSTED && v && not v2)

-- ============================================================
-- MessageReader properties
-- ============================================================

prop_msgreader_errors :: Bool
prop_msgreader_errors =
  LL_BLOCK_NOT_IN_MESSAGE == (-1) &&
  LL_VARIABLE_NOT_IN_BLOCK == (-2) &&
  LL_MESSAGE_ERROR == (-3)

-- ============================================================
-- QueryFlags properties
-- ============================================================

prop_queryflags_dfq :: Bool
prop_queryflags_dfq =
  QF.DFQ_PEOPLE == 0x1 &&
  QF.DFQ_ONLINE == 0x2 &&
  QF.DFQ_EVENTS == 0x8 &&
  QF.DFQ_GROUPS == 0x10 &&
  QF.DFQ_INC_NEW_VIEWER == (QF.DFQ_INC_PG + QF.DFQ_INC_MATURE + QF.DFQ_INC_ADULT) &&
  QF.DFQ_ADULT_SIMS_ONLY == 0x08000000

prop_queryflags_selltype :: Bool
prop_queryflags_selltype =
  QF.ST_AUCTION == 2 &&
  QF.ST_ALL == 0xFFFFFFFF &&
  QF.STATUS_SEARCH_PLACES_NONE == 0 &&
  QF.STATUS_SEARCH_EVENTS_NOQUERY == 0x40

-- ============================================================
-- ClassifiedFlags properties
-- ============================================================

prop_classified_pack :: Bool
prop_classified_pack =
  let flags = CF.packClassifiedFlags True False True False
  in CF.isCfAutoRenew flags &&
     CF.isCfMature flags &&
     not (CF.isCfUpdateTime flags)

prop_classified_query :: Bool
prop_classified_query =
  CF.CLASSIFIED_QUERY_INC_NEW_VIEWER ==
    (CF.CLASSIFIED_QUERY_INC_PG + CF.CLASSIFIED_QUERY_INC_MATURE + CF.CLASSIFIED_QUERY_INC_ADULT) &&
  CF.MAX_CLASSIFIEDS == 100

-- ============================================================
-- EventFlags properties
-- ============================================================

prop_eventflags :: Bool
prop_eventflags =
  EF.EVENT_FLAG_NONE == 0 &&
  EF.EVENT_FLAG_MATURE == 1 &&
  EF.EVENT_FLAG_ADULT == 2

-- ============================================================
-- LoginFlags properties
-- ============================================================

prop_loginflags :: Bool
prop_loginflags =
  LF.LOGIN_FLAG_FIRST_LOGIN == 1 &&
  LF.LOGIN_FLAG_TRIAL == 2 &&
  LF.LOGIN_FLAG_ENABLED == 8 &&
  LF.LOGIN_FLAG_GENDERED == 32

prop_loginkick :: Bool
prop_loginkick =
  LF.LOGIN_KICK_OK == 0 &&
  LF.LOGIN_KICK_NO_AGENT == 1 &&
  LF.LOGIN_KICK_SESSION_MISMATCH == 2 &&
  LF.LOGIN_KICK_NO_SIMULATOR == 4

-- ============================================================
-- ExtendedStatus properties
-- ============================================================

prop_extstatus_providers :: Bool
prop_extstatus_providers =
  LLEXT_CURL_RESULT == 0x40000000 &&
  LLEXT_RES_RESULT == 0x80000000 &&
  LLEXT_CACHE_RESULT == 0xC0000000 &&
  LLEXT_NONE == 0

prop_extstatus_cache :: Bool
prop_extstatus_cache =
  LLEXT_CACHE_CACHED == 0xC0000001 &&
  LLEXT_CACHE_CORRUPT == 0xC0000002 &&
  LLEXT_NULL_UUID == 0x10001 &&
  LLEXT_BLOCKED_FILE == 0x10005

-- ============================================================
-- InstantMessage properties
-- ============================================================

prop_im_enum_vals :: Bool
prop_im_enum_vals =
  fromEnum IM.IM_NOTHING_SPECIAL == 0 &&
  fromEnum IM.IM_MESSAGEBOX == 1 &&
  fromEnum IM.IM_GROUP_INVITATION == 3 &&
  fromEnum IM.IM_FROM_TASK_AS_ALERT == 31 &&
  fromEnum IM.IM_TYPING_START == 41 &&
  fromEnum IM.IM_TYPING_STOP == 42

prop_im_constants :: Bool
prop_im_constants =
  IM.IM_ONLINE == 0 &&
  IM.IM_OFFLINE == 1 &&
  IM.NO_TIMESTAMP == 0 &&
  IM.IM_TTL == 5 &&
  IM.EMPTY_BINARY_BUCKET_SIZE == 1

-- ============================================================
-- DBStrings properties
-- ============================================================

prop_dbstrings_buf :: Bool
prop_dbstrings_buf =
  DB.DB_INV_ITEM_NAME_BUF_SIZE == DB.DB_INV_ITEM_NAME_STR_LEN + 1 &&
  DB.DB_INV_ITEM_DESC_BUF_SIZE == DB.DB_INV_ITEM_DESC_STR_LEN + 1 &&
  DB.DB_GROUP_NAME_BUF_SIZE == DB.DB_GROUP_NAME_STR_LEN + 1 &&
  DB.DB_FULL_NAME_BUF_SIZE == DB.DB_FULL_NAME_STR_LEN + 1 &&
  DB.DB_PARCEL_NAME_SIZE == DB.DB_PARCEL_NAME_LEN + 1

prop_dbstrings_names :: Bool
prop_dbstrings_names =
  DB.DB_FIRST_NAME_STR_LEN == 31 &&
  DB.DB_LAST_NAME_STR_LEN == 31 &&
  DB.MAX_MSG_STR_LEN == 1023 &&
  DB.MAX_MSG_BUF_SIZE == 1024 &&
  DB.DB_SIM_NAME_STR_LEN == 35

-- ============================================================
-- Invite properties
-- ============================================================

prop_invite_constants :: Bool
prop_invite_constants =
  INV.INVITE_LIST_STR_LEN == 324 &&
  INV.INVITE_LIST_BUF_SIZE == 325

-- ============================================================
-- MessageTemplateParser properties
-- ============================================================

prop_template_parse_basic :: Property
prop_template_parse_basic = ioProperty $ do
  let input = unlines
        [ "version 2.0"
        , "{"
        , "  TestMessage High 1 NotTrusted Zerocoded"
        , "  {"
        , "    AgentData Single"
        , "    { AgentID LLUUID }"
        , "    { Flags U32 }"
        , "  }"
        , "}"
        ]
  (ver, templates) <- parseTemplateString input
  pure (ver == 2.0 && length templates == 1 &&
        case templates of
          [t] -> mtName t == "TestMessage" &&
                 mtFrequency t == MFT_HIGH &&
                 mtMessageNumber t == 1
          _ -> False)

prop_template_tokenizer :: Property
prop_template_tokenizer = ioProperty $ do
  tt <- newTemplateTokenizer "hello world // comment\nfoo"
  t1 <- tokNext tt
  t2 <- tokNext tt
  t3 <- tokNext tt
  eof <- tokAtEOF tt
  pure (t1 == Just "hello" && t2 == Just "world" && t3 == Just "foo" && eof)

-- ============================================================
-- Xfer properties
-- ============================================================

prop_xfer_status :: Bool
prop_xfer_status =
  fromEnum XF.XFER_Uninitialized == 0 &&
  fromEnum XF.XFER_None == 6

prop_xfer_errors :: Bool
prop_xfer_errors =
  XF.LL_ERR_FILE_EMPTY == (-44) &&
  XF.LL_ERR_FILE_NOT_FOUND == (-43) &&
  XF.LL_ERR_CANNOT_OPEN_FILE == (-42) &&
  XF.LL_ERR_EOF == (-39) &&
  XF.LL_XFER_LARGE_PAYLOAD == 7680

prop_xfer_data_create :: Bool
prop_xfer_data_create =
  let xd = XF.newXferData 42
  in XF.xdID xd == 42 &&
     XF.xdStatus xd == XF.XFER_Uninitialized &&
     XF.xdFilePath xd == "" &&
     XF.xdXferSize xd == 0

-- ============================================================
-- Mail properties
-- ============================================================

prop_mail_config :: Property
prop_mail_config = ioProperty $ do
  mc <- newMailConfig
  mailInit mc "smtp.example.com"
  mailEnable mc True
  -- Send still returns False (stub)
  result <- mailSend mc "from" "f@e.com" "to" "t@e.com" "subj" "body"
  pure (not result && llMaxKnownGoodMailSize == 4096)

-- ============================================================
-- PartSysPacket properties
-- ============================================================

prop_partsys_constants :: Bool
prop_partsys_constants =
  PART_SYS_MAX_TIME_IN_USEC == 1000000 &&
  MAX_PART_SYS_PACKET_SIZE == 256 &&
  PART_SYS_SPAWN == 0x01 &&
  PART_SYS_AFFECTED_BY_GRAVITY == 0x08 &&
  PART_SYS_KILL_PLANE == 0x01 &&
  PART_SYS_GLOBAL_DIE == 0x02

prop_partsys_default_init :: Bool
prop_partsys_default_init =
  pidMaxParticles defaultPartInitData == 25 &&
  pidIndividualLifetime defaultPartInitData == 5.0 &&
  pidDistanceDeath defaultPartInitData == 100.0 &&
  pidSpawnVelocity defaultPartInitData == 1.0

-- ============================================================
-- UserOperation properties
-- ============================================================

prop_userop_add_find :: Property
prop_userop_add_find = ioProperty $ do
  mgr <- newUserOperationMgr
  let op = newUserOperation nullUUID nullUUID 0.0
  uomAddOperation mgr op
  found <- uomFindOperation mgr nullUUID
  deleted <- uomDeleteOperation mgr nullUUID
  found2 <- uomFindOperation mgr nullUUID
  pure (case found of { Just _ -> True; Nothing -> False }
        && deleted
        && case found2 of { Nothing -> True; Just _ -> False })

prop_userop_expire :: Property
prop_userop_expire = ioProperty $ do
  mgr <- newUserOperationMgr
  let op1 = newUserOperation nullUUID nullUUID 0.0
  -- Only add op1 (created at time 0, timeout 300s)
  uomAddOperation mgr op1
  -- At time 500, op1 should be expired
  expired <- uomDeleteExpired mgr 500.0
  remaining <- uomFindOperation mgr nullUUID
  pure (expired == 1 && case remaining of { Nothing -> True; Just _ -> False })

-- ============================================================
-- TrustedMessageService properties
-- ============================================================

prop_trusted_validate :: Bool
prop_trusted_validate =
  let h1 = hostFromParts 10 0 0 1 9000
      h2 = hostFromParts 10 0 0 2 9000
      trusted = [h1]
  in validateTrustedSender h1 trusted &&
     not (validateTrustedSender h2 trusted) &&
     not (validateTrustedSender nullHost trusted) &&
     contextRemoteHost == "remote-host"

-- ============================================================
-- TransferSource properties
-- ============================================================

prop_tsrc_asset_default :: Bool
prop_tsrc_asset_default =
  tspaAssetID defaultTransferSourceParamsAsset == nullUUID

prop_tsrc_file_default :: Bool
prop_tsrc_file_default =
  tspfFilename defaultTransferSourceParamsFile == "" &&
  not (tspfDeleteOnCompletion defaultTransferSourceParamsFile)

-- ============================================================
-- TransferTarget properties
-- ============================================================

prop_ttgt_defaults :: Bool
prop_ttgt_defaults =
  ttfFilename defaultTransferTargetParamsFile == "" &&
  ttvfAssetID defaultTransferTargetParamsVFile == nullUUID

-- ============================================================
-- RegionFlags properties
-- ============================================================

prop_regionflags_prelude :: Bool
prop_regionflags_prelude =
  let flags = RF.setPreludeFlags 0
  in RF.isPrelude flags &&
     not (RF.isPrelude 0) &&
     not (RF.isPrelude (RF.unsetPreludeFlags flags))

prop_regionflags_estate :: Bool
prop_regionflags_estate =
  RF.ESTATE_ALL == 0 &&
  RF.ESTATE_LAST_LINDEN == 5 &&
  RF.ESTATE_ACCESS_ALL == 0x0F &&
  RF.ESTATE_MAX_MANAGERS == 20 &&
  RF.EXPERIENCE_KEY_TYPE_FIRST == 1 &&
  RF.EXPERIENCE_KEY_TYPE_LAST == 3

-- ============================================================
-- TeleportFlags properties
-- ============================================================

prop_teleportflags_mask :: Bool
prop_teleportflags_mask =
  TF.TELEPORT_FLAGS_DEFAULT == 0 &&
  TF.TELEPORT_FLAGS_MASK_VIA /= 0 &&
  TF.TELEPORT_FLAGS_WITHIN_REGION == 0x20000

prop_teleportflags_lure :: Bool
prop_teleportflags_lure =
  TF.LURE_FLAG_NORMAL_LURE == 1 &&
  TF.LURE_FLAG_GODLIKE_LURE == 2 &&
  TF.LURE_FLAG_GODLIKE_PURSUIT == 4

-- ============================================================
-- FollowCamParams properties
-- ============================================================

prop_followcam_params_enum :: Bool
prop_followcam_params_enum =
  fromEnum FC.FOLLOWCAM_PITCH == 0 &&
  fromEnum FC.FOLLOWCAM_FOCUS_LOCKED == 22 &&
  FC.NUM_FOLLOWCAM_ATTRIBUTES == 23

-- ============================================================
-- MsgVariableType properties
-- ============================================================

prop_msgvartype_enum :: Bool
prop_msgvartype_enum =
  fromEnum MV.MVT_NULL == 0 &&
  fromEnum MV.MVT_EOL == 24 &&
  fromEnum MV.MVT_LLUUID == 17

-- ============================================================
-- PatchDCT properties
-- ============================================================

prop_patchdct_codes :: Bool
prop_patchdct_codes =
  DCT.ZERO_CODE == 0x0 &&
  DCT.ZERO_EOB == 0x2 &&
  DCT.POSITIVE_VALUE == 0x6 &&
  DCT.NEGATIVE_VALUE == 0x7 &&
  DCT.END_OF_PATCHES == 97

prop_patchdct_headers :: Bool
prop_patchdct_headers =
  DCT.ghStride DCT.defaultGroupHeader == 0 &&
  DCT.phDcOffset DCT.defaultPatchHeader == 0.0 &&
  DCT.DCT_NORMAL_PATCH_SIZE == 16 &&
  DCT.DCT_LARGE_PATCH_SIZE == 32

-- | Stage B2: reference-source-matched corners of the quantize table.
-- FS patch_idct.cpp build_patch_dequantize_table: dequantize[j*size+i] = 1 + 2*(i+j).
-- At size=16: position (0,0) = 1, (15,15) = 61, (0,15) = (15,0) = 31.
prop_patchdct_dequantize_corners :: Bool
prop_patchdct_dequantize_corners =
  abs (V.unsafeIndex DCT.dequantizeTable16   0 -  1.0) < 1e-6 &&
  abs (V.unsafeIndex DCT.dequantizeTable16 255 - 61.0) < 1e-6 &&
  abs (V.unsafeIndex DCT.dequantizeTable16  15 - 31.0) < 1e-6 &&
  abs (V.unsafeIndex DCT.dequantizeTable16 240 - 31.0) < 1e-6

-- | u=0 row of icosines is all cos(0) = 1.0. This is the DC-term table
-- property that Firestorm's setup_patch_icosines relies on via the
-- OO_SQRT2-only-on-u0 factoring.
prop_patchdct_icosines_dc_row :: Bool
prop_patchdct_icosines_dc_row =
  all (\n -> abs (V.unsafeIndex DCT.icosines16 n - 1.0) < 1e-5) [0..15]

-- | decopyMatrix first entry = 0: the zigzag walk visits (0,0) at count 0.
prop_patchdct_decopy_origin :: Bool
prop_patchdct_decopy_origin =
  V.unsafeIndex DCT.decopyMatrix16 0 == 0

-- | Zero-input IDCT produces zero output.
prop_patchdct_idct_zero :: Bool
prop_patchdct_idct_zero =
  V.all (\v -> abs v < 1e-5)
        (DCT.idctPatch16 (V.replicate 256 0.0))

-- | DC-only input (first coefficient = 16) produces a constant block.
-- The C formula yields output = c/16 uniformly (see idct_column +
-- idct_line derivation), so c=16 → uniform output = 1.0.
prop_patchdct_idct_dc :: Bool
prop_patchdct_idct_dc =
  let inp = V.generate 256 (\i -> if i == 0 then 16.0 else 0.0)
      out = DCT.idctPatch16 inp
  in  V.all (\v -> abs (v - 1.0) < 1e-4) out

-- Size-32 AURORA_LAND_LAYER DCT path (Stage C.3).
--
-- | dequantize[j*32 + i] = 1 + 2*(i+j). Corners: (0,0)=1, (31,31)=125,
-- (0,31)=(31,0)=63.
prop_patchdct_dequantize_corners_32 :: Bool
prop_patchdct_dequantize_corners_32 =
  abs (V.unsafeIndex DCT.dequantizeTable32    0 -   1.0) < 1e-6 &&
  abs (V.unsafeIndex DCT.dequantizeTable32 1023 - 125.0) < 1e-6 &&
  abs (V.unsafeIndex DCT.dequantizeTable32   31 -  63.0) < 1e-6 &&
  abs (V.unsafeIndex DCT.dequantizeTable32  992 -  63.0) < 1e-6

-- | u=0 row of icosines32 is all cos(0) = 1.0 (DC-term factoring).
prop_patchdct_icosines_dc_row_32 :: Bool
prop_patchdct_icosines_dc_row_32 =
  all (\n -> abs (V.unsafeIndex DCT.icosines32 n - 1.0) < 1e-5) [0..31]

-- | Zigzag walk visits (0,0) at count 0 for size-32 as well.
prop_patchdct_decopy_origin_32 :: Bool
prop_patchdct_decopy_origin_32 =
  V.unsafeIndex DCT.decopyMatrix32 0 == 0

-- | Zero-input IDCT produces zero output.
prop_patchdct_idct_zero_32 :: Bool
prop_patchdct_idct_zero_32 =
  V.all (\v -> abs v < 1e-5)
        (DCT.idctPatch32 (V.replicate 1024 0.0))

-- | DC-only input (first coefficient = 32) produces a constant block
-- value of 1.0 uniformly. Derivation (same as size-16 but with n=32):
-- column pass makes temp[j*32]=c/sqrt 2 for every row, zeros elsewhere;
-- row pass makes output = (c/sqrt 2)/sqrt 2 * (2/32) = c/32 everywhere.
-- c=32 → 1.0.
prop_patchdct_idct_dc_32 :: Bool
prop_patchdct_idct_dc_32 =
  let inp = V.generate 1024 (\i -> if i == 0 then 32.0 else 0.0)
      out = DCT.idctPatch32 inp
  in  V.all (\v -> abs (v - 1.0) < 1e-4) out

-- ============================================================
-- Machine properties
-- ============================================================

prop_machine_default :: Bool
prop_machine_default =
  machineType defaultMachine == MT_NULL &&
  controlPort defaultMachine == 0

prop_machine_enum :: Bool
prop_machine_enum =
  fromEnum MT_NULL == 0 &&
  fromEnum MT_SIMULATOR == 1 &&
  fromEnum MT_VIEWER == 2 &&
  fromEnum MT_EOF == 6 &&
  ADDRESS_STRING_SIZE == 12

-- ============================================================
-- Net properties
-- ============================================================

prop_net_consts :: Bool
prop_net_consts =
  NET_USE_OS_ASSIGNED_PORT == 0 &&
  ETHERNET_MTU_BYTES == 1500 &&
  PORT_DISCOVERY_RANGE_MIN == 13000 &&
  PORT_DISCOVERY_RANGE_MAX == 13050 &&
  loopbackAddressString == "127.0.0.1" &&
  broadcastAddressString == "255.255.255.255"

-- ============================================================
-- PacketBuffer properties
-- ============================================================

prop_packetbuffer_create :: Bool
prop_packetbuffer_create =
  let pb = PB.newPacketBuffer nullHost (BS.pack [1,2,3])
  in BS.length (PB.pbData pb) == 3 &&
     PB.pbHost pb == nullHost

-- ============================================================
-- BlowfishCipher properties
-- ============================================================

prop_blowfish_encspace :: Bool
prop_blowfish_encspace =
  bfRequiredEncryptionSpace 0 == 0 &&
  bfRequiredEncryptionSpace 1 == 8 &&
  bfRequiredEncryptionSpace 8 == 8 &&
  bfRequiredEncryptionSpace 9 == 16 &&
  bfRequiredEncryptionSpace 36 == 40

-- ============================================================
-- Buffer properties
-- ============================================================

prop_buffer_channels :: Bool
prop_buffer_channels =
  channelIn defaultChannelDescriptors == 0 &&
  channelOut defaultChannelDescriptors == 1 &&
  E_CHANNEL_COUNT == 3

prop_buffer_segment :: Bool
prop_buffer_segment =
  segmentIsOnChannel defaultSegment 0 &&
  not (segmentIsOnChannel defaultSegment 1) &&
  BS.null (segData defaultSegment) &&
  BUFFER_ARRAY_NPOS == 0xFFFFFFFF

-- ============================================================
-- IOUtil properties
-- ============================================================

prop_ioutil_types :: Bool
prop_ioutil_types =
  ioSleepSeconds (IOSleep 5.0) == 5.0 &&
  ccIs (ChangeChannel 0 1) == 0 &&
  ccBecomes (ChangeChannel 0 1) == 1

-- ============================================================
-- Service properties
-- ============================================================

prop_service_register :: Property
prop_service_register = ioProperty $ do
  reg <- newServiceRegistry
  r1 <- registerService reg "test"
  r2 <- registerService reg "test"
  r3 <- activateService reg "test"
  r4 <- discardService reg "test"
  r5 <- activateService reg "test"
  pure (r1 && not r2 && r3 && r4 && not r5)

-- ============================================================
-- ServiceBuilder properties
-- ============================================================

prop_russ_format :: Bool
prop_russ_format =
  let ctx = Data.Map.Strict.fromList [("name", "world"), ("x", "1")]
  in russFormat "hello {name}!" ctx == "hello world!" &&
     russFormat "{x},{x}" ctx == "1,1" &&
     russFormat "{missing}" ctx == "{missing}" &&
     russFormat "" ctx == ""

-- ============================================================
-- LLSDMessageBuilder properties
-- ============================================================

prop_sdmb_new_clear :: Property
prop_sdmb_new_clear = ioProperty $ do
  b <- newLLSDMessageBuilder
  c1 <- sdmbIsClear b
  sdmbNewMessage b "TestMsg"
  n <- sdmbGetMessageName b
  c2 <- sdmbIsClear b
  sdmbClearMessage b
  c3 <- sdmbIsClear b
  pure (c1 && n == "TestMsg" && not c2 && c3)

-- ============================================================
-- LLSDMessageReader properties
-- ============================================================

prop_sdmr_set_get :: Property
prop_sdmr_set_get = ioProperty $ do
  r <- newLLSDMessageReader
  n1 <- sdmrGetMessageName r
  sdmrSetMessage r "MyMsg" LLCommon.LLSD.LLSDUndefined
  n2 <- sdmrGetMessageName r
  sdmrClearMessage r
  n3 <- sdmrGetMessageName r
  pure (n1 == "" && n2 == "MyMsg" && n3 == "")

-- ============================================================
-- TemplateMessageBuilder properties
-- ============================================================

prop_tmb_new_clear :: Property
prop_tmb_new_clear = ioProperty $ do
  b <- newTemplateMessageBuilder
  c1 <- tmbIsClear b
  tmbNewMessage b "TplMsg"
  n <- tmbGetMessageName b
  c2 <- tmbIsClear b
  tmbClearMessage b
  c3 <- tmbIsClear b
  pure (c1 && n == "TplMsg" && not c2 && c3)

-- ============================================================
-- TemplateMessageReader properties
-- ============================================================

prop_tmr_clear :: Property
prop_tmr_clear = ioProperty $ do
  r <- newTemplateMessageReader
  n1 <- tmrGetMessageName r
  s1 <- tmrGetMessageSize r
  t1 <- tmrIsTrusted r
  pure (n1 == "" && s1 == 0 && not t1)

-- ============================================================
-- TemplateMessageDispatcher properties
-- ============================================================

prop_tmd_dispatch :: Property
prop_tmd_dispatch = ioProperty $ do
  let d = newTemplateMessageDispatcher
  r1 <- tmdDispatch d "SomeMsg" LLCommon.LLSD.LLSDUndefined
  r2 <- tmdDispatch d "" LLCommon.LLSD.LLSDUndefined
  pure (r1 && not r2)

-- ============================================================
-- XferFile properties
-- ============================================================

prop_xferfile_create :: Bool
prop_xferfile_create =
  let xf = newXferFile "/tmp/test.dat" True
  in xfLocalFilename xf == "/tmp/test.dat" &&
     xfDeleteLocal xf &&
     not (xfDeleteRemote xf) &&
     XFER_FILE_TYPE_TAG == 1

-- ============================================================
-- XferMem properties
-- ============================================================

prop_xfermem_create :: Bool
prop_xfermem_create =
  xmRemoteFilename newXferMem == "" &&
  BS.null (xmData newXferMem) &&
  XFER_MEM_TYPE_TAG == 2

-- ============================================================
-- XferVFile properties
-- ============================================================

prop_xfervfile_create :: Bool
prop_xfervfile_create =
  let xv = newXferVFile nullUUID AT_TEXTURE
  in xvLocalID xv == nullUUID &&
     xvName xv == "" &&
     XFER_VFILE_TYPE_TAG == 3

-- ============================================================
-- HttpNode properties
-- ============================================================

prop_httpnode_contexts :: Bool
prop_httpnode_contexts =
  contextHeaders == "headers" &&
  contextPath == "path" &&
  contextRequest == "request" &&
  contextResponse == "response" &&
  contextVerb == "verb" &&
  contextWildcard == "wildcard"

-- ============================================================
-- SDAppServices properties
-- ============================================================

prop_sdapp_paths :: Bool
prop_sdapp_paths =
  length appServicePaths == 7 &&
  head appServicePaths == "/app/config"

-- ============================================================
-- MessagePrehash properties
-- ============================================================

prop_msgprehash_version :: Bool
prop_msgprehash_version =
  PREHASH_VERSION_NUMBER == 2.0 &&
  prehashX == "X" &&
  prehashChatFromViewer == "ChatFromViewer"

-- ============================================================
-- IOBuffer properties
-- ============================================================

prop_iobuffer_create :: Property
prop_iobuffer_create = ioProperty $ do
  b <- newIOBufferPipe
  bl <- iobBytesLeft b
  iobClear b
  bl2 <- iobBytesLeft b
  pure (bl == 0 && bl2 == 0)

-- ============================================================
-- IOSocket properties
-- ============================================================

prop_iosocket_types :: Bool
prop_iosocket_types =
  fromEnum STREAM_TCP == 0 &&
  fromEnum DATAGRAM_UDP == 1 &&
  contextRemoteHostStr == "remote-host" &&
  contextRemotePortStr == "remote-port"

-- ============================================================
-- BufferStream properties
-- ============================================================

prop_bufferstream_create :: Bool
prop_bufferstream_create =
  bsChannels newBufferStream == defaultChannelDescriptors

-- ============================================================
-- IOHttpServer properties
-- ============================================================

prop_iohttpserver_timeout :: Bool
prop_iohttpserver_timeout =
  DEFAULT_HTTP_TIMEOUT == 30.0

-- ============================================================
-- PumpIO properties
-- ============================================================

prop_pumpio_constants :: Bool
prop_pumpio_constants =
  fromEnum PUMP_IO_RUNNING == 0 &&
  fromEnum PUMP_IO_DONE == 1 &&
  PUMP_IO_DEFAULT_POLL_TIME > 0 &&
  PUMP_IO_DEFAULT_EXPIRE_TIME == 30.0
