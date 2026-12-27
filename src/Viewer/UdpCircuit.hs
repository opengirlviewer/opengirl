{-# LANGUAGE BangPatterns #-}
-- | UDP receive loop for Second Life simulator messages.
-- Parses packets directly (no heavyweight MessageSystem), handles acks,
-- dispatches RegionHandshake, ObjectUpdate, and other post-login traffic.
-- Populates a SceneGraph (STM TVar Map) from ObjectUpdate and TerseObjectUpdate.
module Viewer.UdpCircuit
  ( UdpConfig(..)
  , newUdpConfig
  , runReceiveLoop
  , runReceiveLoopFor
    -- * Receive-thread guard (a handler throw must not end the receive thread silently)
  , guardPacket
  , receiveLoopLastResort
  , udpExcIsFatal
  , udpThrowLine
  , udpThrowCountRef
  , udpExtraHeaderCounts  -- [UDP-XHDR] (read with an extra header, dropped for one past the end)
  , recentKillsRef     -- ghost-leak forensics: kill tombstones (120s TTL)
  , objRequestTimesRef  -- requested-but-not-yet-arrived (lid → time, attempts)
    -- * Friend presence snapshot (OnlineNotification/OfflineNotification)
  , friendOnlineSnapshot
  , teleportRequestStalledSecs  -- [TP-WEDGE] witness (2026-08-02 zombie-session fingerprint)
  , teleportRequestClear
  , noteHandOff, arriveByTeleport  -- how we came into a region: by a teleport or over a border (2026-12-23)
  , tpArrivalsRef, countTpArrival, selfAnimSourcedRef, noteOwnAnimSources
  , teleportRequestPendingSince, tpNoReplySecs, tpNoReplyNotice, tpNoReplyDue  -- [TP-NOREPLY] net (2026-12-13)
  , sendAgentUpdate
    -- * [SELFNET] receive-side self-terse witness (DOOR 1 discriminator)
  , selfNetSetLid
  , selfNetSnapshot
  , SelfNetSnap(..)
    -- * [RESTART] region-entry epoch (login + every cross-region TP)
  , regionEntryMark
  , regionEntryGen
  , regionEntryAge
  , animCarryMark
  , animCarryTake
  , sendLogoutRequest
  , resendCompleteAgentMovement
  , sendUUIDNameRequest
  , sendUUIDGroupNameRequest
  , sendChatFromViewer
  , sendInstantMessage
  , sendInstantMessageBucket
  , buildInstantMessagePacket
  , messageNumber
  , sendTeleportOffer
  , sendTeleportLureRequest
  , buildStartLurePacket
  , buildTeleportLureRequestPacket
  , sendRezMultipleAttachments
  , sendTeleportHome
  , sendTeleportLandmark
  , sendMoneyBalanceRequest
  , startBlockList
  , blockListTick
  , storedRawAtLogout
  , sendBlockPerson
  , sendUnblockPerson
  , sendTeleportToRegion
  , sendTeleportLocal
  , sendRequestObjectProperties
  , ouShortTailFinal
  , sendRequestMultipleObjects  -- orphan-parent fallback (2026-06-10)
  , sendScriptDialogReply
  , sendObjectTouch
  , sendObjectTouchAt
  , sendObjectTouchAtHit
  , sendObjectTouchPackets
  , sendObjectTouchPacketsHit
  , sendSitRequest
  , sendAgentSit
  , sendSetAlwaysRun
  , sendStand
  , sendPayObject
  , sendPayAvatar
  , sendRequestPayPrice
  , sendAvatarPropertiesRequest
  , sendAvatarPropertiesUpdate
  , sendParcelPropertiesRequest
  , sendParcelPropertiesRequestByID  -- DJ parcel music write: snapshot + readback
  , sendParcelPropertiesUpdate       -- DJ parcel music write
  , sendUpdateInventoryFolder  -- inventory folder rename (UDP, no working cap)
  , sendRemoveInventoryItem    -- delete inventory item(s) (UDP, no working cap)
  , sendMoveInventoryItem      -- move inventory item(s) to a folder (UDP; W4 delete-to-Trash, cut/paste)
  , sendCreateInventoryItem    -- create an inventory item, e.g. a landmark HERE (UDP Low 305)
  , createInventoryItemPacket  -- the same packet, pure (the m31 gate's byte fixture)
  , sendCopyInventoryItem      -- [LIB] copy one Library item into our inventory (UDP Low 269)
  , assetUploadLink            -- [ASSETUP] this circuit, as Viewer.Avatar.AssetUpload.runUpload needs it
  , landmarkCreateBegin, landmarkCreateReplied, landmarkCreateExpired  -- landmark creates by CallbackID
  , parseUpdateCreateInventoryItem  -- the Low 267 blocks, pure (the m31 gate's parse fixture)
  , sendAgentAnimation
  , sendGroupMembersRequest
  , sendGroupProfileRequest
  , sendDirFindGroups
  , sendJoinGroupRequest
  , sendInviteGroupRequest
  , sendScriptAnswerYes
  , sendGroupRoleDataRequest
  , sendGroupTitlesRequest
  , sendGroupTitleUpdate
  , sendEjectUser
  , sendFreezeUser
  , sendTerminateFriendship
  , sendFriendshipOffer
  , sendFriendshipAnswer
  , sendGrantUserRights
  , sendActivateGroup
  , sendAgentDataUpdateRequest  -- RLV B2 (Low 386)
  , parseAgentDataUpdate        -- RLV B2 (Low 387), pure: the rlv-b2 selftest feeds it
  , sendLeaveGroupRequest
  , sendDirFindEvents
  , sendDirFindPeople
  , sendDirFindPlaces
  , sendMapBlockRequest
  , sendMapNameRequest
  -- * World-map ITEM queries (Low #410/#411) — the live per-region agent
  --   counts the SL world map actually displays. MapBlockReply's Agents byte
  --   is legacy/unpopulated on Agni (LL's own viewer reads it and discards
  --   it); MAP_ITEM_AGENT_LOCATIONS is the real source. Wired 2026-08-01.
  , sendMapItemRequest
  , mapItemAgentLocations
  , mapItemTelehub
  , regionHandleFromGrid
  -- * Region id -> region handle (Low #309/#310, Landmarks r2)
  , sendRegionHandleRequest
  , regionHandleRequestPacket
  , encodeRegionHandleRequest
  , decodeRegionHandleRequest
  , encodeRegionIDAndHandleReply
  , decodeRegionIDAndHandleReply
  , sendEventInfoRequest
  , sendParcelInfoRequest
  , sendSetStartLocation
  , sendRealFreezeUser
  , sendReturnObject
  , sendGroupNoticesListRequest
  , sendGroupNoticeRequest
  , sendObjectSelect
  , sendObjectDeselect
  , sendMultipleObjectUpdate
  , sendCreateCube
  , sendObjectAttach
  , sendDeRezMenu
  , sendObjectDrop
  , isCircuitAlive
  , udpNetworkStats
  -- * Atomic sequence-number helper (exported for cross-module senders, e.g.
  --   InventoryHandler's silentWear/silentDetach — B2 H1)
  , nextSeq
  -- * Exception-safe UDP send (throttled context log + one retry). Exported
  --   for cross-module senders (InventoryHandler silentWear/silentDetach).
  , udpSendSafe
  -- * Proactive detach-expiry: remove the post-TP synthetic snapshot of a
  --   just-detached attachment (item→object bridge). Called from InventoryHandler.
  , expireDetachedAttachment
  -- * Reverse item→object bridge lookup (object root fullID → inventory item id).
  --   HUD context-menu "Detach" (InventoryHandler.detachByObjectFullId).
  , lookupAttachItemByObject
  , lookupAttachObjectByItem  -- RLV B1: item id -> worn object root (the forward bridge)
  , wornObjectHere            -- the same, and the object is really in the scene (Wear)
  , recordAttachItem          -- for outfit-wear-selftest
  , attachBridgeTakes         -- for the property tests
  -- * HC#3.3 synchronous-replay-processing — main-thread dispatcher
  , handlePacket
  , parseAttachItemID
  , parseOneObjectBlock
  , parseCompressedBlob
  , parseAttachItemIDSpec
  , parseExtraParams
  , parseExtraParamsCounted
  , parseExtraParamsSpec
  , AppearanceTail(..)       -- AvatarAppearance (Low 158) after the slider bytes
  , parseAppearanceTail      -- pure: root-lift-selftest feeds it
  , animSizeAtLeastOne
  , omegaGate
  , buildAckPacket
  , buildAckPacketSpec
  -- * Teleport support
  , resetForTeleport
  , resetSceneStateForTeleport
  , applyGLTFOverrideFactors
  -- * CENSUS-V2 (2026-07-27): element counts of the circuit's lid-keyed maps
  , udpCircuitCensus
  -- * AgentUpdate control flags
  , agentControlAtPos, agentControlAtNeg
  , agentControlLeftPos, agentControlLeftNeg
  , agentControlUpPos, agentControlUpNeg
  , agentControlYawPos, agentControlYawNeg
  , agentControlFly, agentControlFastAt, agentControlFastLeft, agentControlMouselook
  , agentControlFinishAnim
  -- * Sitting on the ground
  , GroundSit(..), groundSitAfter
  , agentControlSitOnGround, groundSitVar, groundSitStart, groundSitForget, isGroundSitting, groundSitStep, standFromGround
  ) where
import Viewer.LaunchManifest (maskAvatarId, maskAvatarName, maskFreeText, maskGroupId, maskGroupName)
import qualified Viewer.PeopleProtocol as PeopleProtocol
import Numeric (showHex)   -- [CTLFLAGS] leg-only ControlFlags witness
import qualified Viewer.GUI.ProfileEdit as ProfileEdit
import qualified Viewer.GroupNoticeBody as GNB
import qualified Viewer.NameRequestBatch as NRB
import qualified Data.Text as PeopleText
import Control.Monad (forM_, when, unless, void)
import Data.List (foldl', sortOn, partition)
import Control.Concurrent (threadDelay, forkIO)
import Control.Concurrent.MVar (MVar, putMVar)
import Control.Concurrent.STM (STM, TVar, atomically, readTVar, writeTVar, newTVarIO)
import Control.Exception (SomeException, IOException, try, evaluate,
                          SomeAsyncException, BlockedIndefinitelyOnMVar,
                          BlockedIndefinitelyOnSTM, fromException, throwIO)
import System.Exit (ExitCode)
import Data.Bits ((.&.), (.|.), shiftL, shiftR, testBit, complement, xor)
import Data.Char (chr, isSpace)
import Data.IORef
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import qualified Data.IntSet as IntSet
import qualified Data.Set as Set
import Control.Concurrent (threadDelay)
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (poke, peek, pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout, stderr, hPutStrLn)
import qualified System.IO
import System.IO.Unsafe (unsafePerformIO)
import GHC.Clock (getMonotonicTime)
import Linear (V3(..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.ByteString (ByteString)
import qualified Viewer.ReplaySocket as NS
import qualified Viewer.ReplaySocketByteString as NSB
import Viewer.RLVState (rlvSetActiveGroup)

import LLCommon.UUID (LLUUID(LLUUID), uuidToString, uuidFromBytes, nullUUID, generateUUID, uuidFromString, isNull, selfBakedFromTextureIDs, isBakedSentinel, bakedTEIndices)
import LLCommon.LLSD (LLSD(..), asInteger, asString, asUUID)
import LLCommon.LLSDSerialize (deserializeNotation)
import LLMessage.Circuit (pattern LL_RELIABLE_FLAG,
                          pattern LL_RESENT_FLAG,
                          pattern LL_PACKET_ID_SIZE)
import LLMessage.ZeroCoding (zeroCodeEncode, setZeroCodingFlag)
import LLMessage.PacketHeader (RecvReject(..), stripAppendedAcks, decodeAfterAcks, extraHeaderLen)
import Viewer.InventoryBulk (BulkUpdate(..), parseBulkUpdateInventory, bulkStaleFolders)
import Viewer.InventoryDirty (notifyInventoryDirty)
import Viewer.Library (copyInventoryItemPacket)
import qualified Viewer.Avatar.AssetUpload as AU
import LLMessage.InstantMessage (EInstantMessage(IM_GROUP_INVITATION, IM_TASK_INVENTORY_OFFERED, IM_INVENTORY_OFFERED, IM_INVENTORY_ACCEPTED, IM_INVENTORY_DECLINED))
import Viewer.ParcelMusicTap (noteAlertText, noteParcelRequestPos)
import Viewer.AlertMessage (decodeAlertMessage, decodeAgentAlertMessage)
import Viewer.TeleportFailurePolicy (decodeTeleportFailedBody, selectTeleportFailureReason)
import LLMessage.TeleportFlags (pattern LURE_FLAG_NORMAL_LURE,
                                pattern TELEPORT_FLAGS_VIA_LURE)
import qualified Data.Vector as V
import Viewer.SceneTypes
import Viewer.SetHome (HomeSpot, homeStartMessage)
import Viewer.LidCollide (lidCollideSetRegion, lidCollideNoteKill, lidCollideSceneClear)
import Viewer.Animesh (animeshSculptTypeBit, animeshDrawSculptTypeBit)
import Viewer.AnimeshAnim (objAnimNoteUdpBad, objAnimNoteUpdate)
import Viewer.SceneFFI (sceneInsert, sceneRemoveBatch, sceneUpdateTerse,
                        sceneUpdateSound, sceneUpdateSoundGain,
                        sceneUpdateGLTFOverride, sceneUpdateGLTFOverrideFactors, sceneClear, sceneGetCount,
                        sceneUpdateTextureIds, sceneUpdateTEByLid, scenePartShelterIsSynthetic,
                        -- BUG-A5-010: pre-kill fullID lookup for synth-cache expiry
                        sceneGetObject, sceneFindByUUID, CSceneObject(..),
                        -- Build: our own position for "Create Cube"
                        cToSceneObject)
import qualified Viewer.BuildPackets as BP
import qualified Viewer.NetworkCapture as NetCap
import qualified Viewer.NetworkReplay as NetReplay
import Audio.AttachedSoundQueue (pushAttachedOneShot)
import Audio.LoopSoundIndex (publishLoopSoundSet)
import qualified Viewer.CircuitHealth as CH
import qualified Viewer.NameLookup as NL
import qualified Viewer.SessionDeath as SD
import qualified Viewer.StandingAvatarInstruments as SAI
-- DESCRIPTOR-RADIUS PROBE (2026-08-17). Diagnostic scaffolding, DEFAULT OFF
-- (OPENGIRL_RADIUS_PROBE=1). Every entry point below returns the shipped value
-- unchanged when disarmed; see Viewer/RadiusProbe.hs for why this is the one legal
-- exception to CLAUDE.md's default-on rule, and delete it once the question is answered.
import qualified Viewer.RadiusProbe as RP
-- [HUDKILL] witness (2026-08-06): classify kills that land on HUD attachments.
import Viewer.Skeleton (isHUDAttachment, attachmentIDFromState)
import Viewer.HudKill (hudKillEnqueue)
import Viewer.ParticlePublication (resetParticlePublication, particleEnqueueEpoch)
import Viewer.Frame.TerseSettle (writeThenNoteMoved)
import Viewer.SceneBuffer (SceneBuffer, enqueueInsert, enqueueTerse, enqueueFaceTE, enqueueKill, flushSceneBuffer, applySceneInsert, applySceneKill)
import Viewer.TextureEntry (parseTextureIDs, parseTextureEntryWithIDs)
import LLPrimitive.TextureEntry (LLTextureEntry(..))
import Viewer.TextureCache (setSelfBakedTextures)
import Viewer.AvatarAttachmentCache (AttachmentCache, expireByFullID)
import Viewer.HudTouchDefer (hudTouchDefer, hudTouchClearFor)
import Viewer.SelfAvatarShelter (SelfShelter, newSelfShelter, tryShelterMerge)
import Viewer.Terrain (TerrainState, applyPatchAt, maybeUploadReal,
                       clearRegionTerrain, terrainPatchCount,
                       applyHandshakeSplatParams, resetTerrainForNewRegion,
                       setPendingTerrainDetails, noteTerrainRegion)
import qualified Viewer.MarkerSchedule as MS
import qualified Viewer.PayPrice as PayPrice
import qualified Viewer.AccountBlockList as ABL
import qualified Viewer.OfflineMessages as OM
import qualified Viewer.SmallFileWriter as SFW
import qualified Viewer.ScriptPrompts as ScriptPrompts
import qualified LLMessage.PatchCode as PC
import qualified LLMessage.PatchDCT as PDCT
import qualified Data.Vector.Unboxed as VU

-- | Camera state in SL coordinates: (posX, posY, posZ, fwdX, fwdY, fwdZ)
type CameraSL = TVar (Float, Float, Float, Float, Float, Float)

-- | Configuration for the UDP receive loop.
data UdpConfig = UdpConfig
  { ucSocketRef   :: !(IORef NS.Socket)
  , ucAgentId     :: !LLUUID
  , ucSessionId   :: !LLUUID
  , ucCircuitCode :: !Word32
  , ucSeqRef      :: !(IORef Word32)      -- ^ Next outgoing sequence number
  , ucPendingAcks :: !(IORef [Word32])    -- ^ Reliable seqs we need to ack
  -- B4 (scene-graph → C++ migration, 2026-06-17): ucSceneGraph/ucSceneGen RETIRED.
  -- The C++ SceneObjectManager is the authoritative scene store; the render cache
  -- invalidates on the C++ generation (sceneGetGeneration), never these counters.
  , ucCameraSL    :: !CameraSL            -- ^ Camera state in SL coords (shared with main thread)
  , ucControlFlags :: !(TVar Word32)      -- ^ Movement control flags (AGENT_CONTROL_*)
  , ucBodyYaw      :: !(TVar Float)       -- ^ Body heading in radians (SL Z-axis rotation)
  , ucHandshakeDone :: !(IORef Bool)      -- ^ True after first RegionHandshakeReply sent
  , ucRequestedIDs  :: !(IORef (Set.Set Word32))  -- ^ LocalIDs already requested (dedup cache misses)
  , ucAcksSent      :: !(IORef Int)       -- ^ Debug counter: total ACKs sent
  , ucLastPacketTime :: !(IORef UTCTime)  -- ^ Last successful packet receive time
  , ucCircuitAlive   :: !(TVar Bool)      -- ^ False when no packets for SD.circuitSilenceSec or persistent errors
  , ucRegionName     :: !(IORef String)   -- ^ Region name from RegionHandshake
  , ucWaterHeight    :: !(IORef Float)    -- ^ Water height from RegionHandshake
  , ucRegionFlags    :: !(IORef Word32)   -- ^ Region flags from RegionHandshake
  , ucSimAccess      :: !(IORef Word8)    -- ^ Sim access level from RegionHandshake
  , ucOnChat         :: !(IORef (String -> String -> Int -> Int -> LLUUID -> IO ()))
    -- ^ Chat callback: fromName, message, chatType, sourceType, sourceUUID
  , ucOnOnline       :: !(IORef ([LLUUID] -> Bool -> IO ()))
    -- ^ Online/offline notification callback: the WHOLE AgentBlock batch of one
    -- message, plus isOnline. Batched on purpose — the sim's login-time presence
    -- snapshot is one (or a few) multi-block messages, and the GUI needs the
    -- count to log it and to tell a snapshot from a single live toggle.
  , ucOnNearby       :: !(IORef ([(Word8,Word8,Word8)] -> [LLUUID] -> Int -> IO ()))
    -- ^ Nearby callback: positions, agentIDs, youIndex
  , ucOnNameReply    :: !(IORef (LLUUID -> String -> String -> IO ()))
    -- ^ Name reply callback: agentID, firstName, lastName
  , ucOnIM           :: !(IORef (LLUUID -> String -> String -> Int -> LLUUID -> IO ()))
    -- ^ IM callback: fromAgentID, fromAgentName, message, dialog, sessionID
  , ucPacketsRecv   :: !(IORef Int)   -- ^ Total packets received
  , ucPacketsSent   :: !(IORef Int)   -- ^ Total packets sent
  , ucBytesRecv     :: !(IORef Int)   -- ^ Total bytes received
  , ucBytesSent     :: !(IORef Int)   -- ^ Total bytes sent
  , ucOnObjectProps :: !(IORef (Word32 -> String -> LLUUID -> String -> LLUUID -> Word32 -> Word32 -> Word8 -> Int -> IO ()))
    -- ^ Object properties callback: localID, name, ownerID, description, groupID, ownerMask, nextOwnerMask, saleType, salePrice
  , ucOnMoneyBalance :: !(IORef (Int -> Int -> String -> IO ()))
    -- ^ Money balance callback: balance, creditOrDebit, description
  , ucOnScriptDialog :: !(IORef (LLUUID -> String -> String -> Int -> [String] -> IO ()))
    -- ^ Script dialog callback: objectID, objectName, message, channel, buttons
  , ucRegionHandle  :: !(IORef Word64)     -- ^ Current region handle from ObjectUpdate
  , ucOnSimStats    :: !(IORef (Float -> Float -> Float -> Int -> Int -> IO ()))
    -- ^ SimStats callback: simFPS, physicsFPS, timeDilation, activeScripts, activeObjects
  , ucOnAvatarProps :: !(IORef (LLUUID -> LLUUID -> LLUUID -> LLUUID -> String -> String -> String -> String -> Word32 -> Bool -> IO ()))
    -- ^ Avatar properties callback: avatarID, imageID, flImageID, partnerID, aboutText, flAboutText, bornOn, profileURL, flags
  , ucOnParcelProps :: !(IORef (Int -> String -> String -> String -> String -> String -> Int -> Word32 -> Int -> Int -> IO ()))
    -- ^ Parcel properties callback: localID, parcelName, parcelDesc, musicURL, ownerIdStr, groupIdStr, area, parcelFlags, salePrice, category
  , ucOnAppearance   :: !(IORef (LLUUID -> [Word8] -> AppearanceTail -> IO ()))
    -- ^ AvatarAppearance callback: senderID, visualParam U8 bytes, what follows them (outfit version, hover)
  , ucBakedTexCacheRef :: !(IORef [LLUUID])
    -- ^ Cached self-avatar baked texture IDs from AvatarAppearance (reapplied post-TP)
  , ucOnSoundTrigger :: !(IORef (LLUUID -> Float -> Float -> Float -> Float -> IO ()))
    -- ^ Sound trigger callback: soundUUID, posX, posY, posZ, gain
  , ucOnAnimation   :: !(IORef (LLUUID -> [(LLUUID, Int32)] -> IO ()))
    -- ^ AvatarAnimation callback: senderID, list of (animID, seqID)
  , ucOnObjectAnimation :: !(IORef (LLUUID -> [(LLUUID, Int32)] -> IO ()))
    -- ^ ObjectAnimation (High 30) callback: sender prim (an animesh linkset part), its FULL
    --   current list of (animID, seqID); an empty list = stop-all (lane-PET-B, P0 d73a4def)
  , ucOnDirEventsReply :: !(IORef ([(Word32, String, String, Word32, Word32)] -> IO ()))
    -- ^ Dir events reply callback: list of (eventID, name, date, unixTime, eventFlags)
  , ucOnEventInfoReply :: !(IORef (Word32 -> String -> String -> String -> String -> String
                                   -> Word32 -> Word32 -> Word32 -> Word32 -> String
                                   -> Double -> Double -> Double -> Word32 -> IO ()))
    -- ^ Event info reply callback: eventID, creator, name, category, desc, date,
    --   dateUTC, duration, cover, amount, simName, globalX, globalY, globalZ, eventFlags
  , ucOnDirPeopleReply :: !(IORef (LLUUID -> [PeopleProtocol.PeopleSearchResult] -> IO ()))
    -- ^ Dir people reply callback: list of (agentID, firstName, lastName, online)
  , ucOnDirPlacesReply :: !(IORef ([(String, String, Bool, Bool, Float)] -> IO ()))
    -- ^ Dir places reply callback: list of (parcelID, name, forSale, auction, dwell)
  , ucOnMapBlockReply :: !(IORef ([(Word16, Word16, String, Word8, Word32, Word8)] -> IO ()))
    -- ^ Map block reply callback: list of (gridX, gridY, name, access, regionFlags, agents)
  , ucOnMapItemReply :: !(IORef (Word32 -> [(Word32, Word32, LLUUID, Int32, Int32, String)] -> IO ()))
    -- ^ MapItemReply (Low #411) callback: itemType, then one tuple per Data
    -- block = (globalX, globalY, id, extra, extra2, name). For
    -- 'mapItemAgentLocations' the global X/Y locate an agent CLUSTER and
    -- 'extra' is the number of agents in it — summing extra over all blocks
    -- of one reply gives the region's live avatar count.
  , ucOnInventoryUpdate :: !(IORef (LLUUID -> LLUUID -> String -> Int -> LLUUID -> String -> Int -> Int -> IO ()))
    -- ^ UpdateCreateInventoryItem callback: itemId, folderId, name, assetType, assetId, desc, createdAt
  , ucOnGroupMembersReply :: !(IORef (LLUUID -> Int -> [(LLUUID, String, Bool, Bool)] -> IO ()))
    -- ^ GroupMembersReply callback: groupId, totalCount, [(agentId, title, isOnline, isOwner)]
  , ucOnGroupProfileReply :: !(IORef (LLUUID -> String -> String -> Bool -> LLUUID -> Int -> Bool -> Int -> Int -> Int -> IO ()))
    -- ^ GroupProfileReply callback: groupId, name, charter, showInList, founderId, membershipFee, openEnrollment, money, memberCount, roleCount
  , ucOnAgentGroupDataUpdate :: !(IORef ([(String, String)] -> IO ()))
    -- ^ AgentGroupDataUpdate callback: the agent's WHOLE group list as
    -- [(groupId string, groupName)]. Replaces the list, never merges.
  , ucOnDirGroupsReply :: !(IORef ([(String, String, Int, Float)] -> IO ()))
    -- ^ DirGroupsReply callback: [(groupId, name, memberCount, searchOrder)]
  , ucOnScriptQuestion :: !(IORef (LLUUID -> LLUUID -> String -> String -> Int32 -> IO ()))
    -- ^ ScriptQuestion callback: taskId, itemId, objectName, ownerName, questions (bitmask)
  , ucOnGroupRoleDataReply :: !(IORef (LLUUID -> [(String, String, String, String, Int)] -> IO ()))
    -- ^ GroupRoleDataReply callback: groupId, [(roleId, name, title, description, memberCount)]
  , ucOnGroupTitlesReply :: !(IORef (LLUUID -> [(String, String, Bool)] -> IO ()))
    -- ^ GroupTitlesReply callback: groupId, [(roleId, title, selected)]
  , ucOnGroupNoticesListReply :: !(IORef (LLUUID -> [(LLUUID, Word32, String, String, Bool, Word8)] -> IO ()))
    -- ^ GroupNoticesListReply callback: groupId, [(noticeId, timestamp, fromName, subject, hasAttachment, assetType)]
  , ucOnGrantRights :: !(IORef (LLUUID -> LLUUID -> Int -> IO ()))
    -- ^ ChangeUserRights: who gives the rights, who gets them, all rights they have now
  , ucOnTeleportFinish :: !(IORef (String -> Word16 -> Word64 -> String -> Word8 -> Word32 -> IO ()))
    -- ^ TeleportFinish callback: simIP, simPort, regionHandle, seedCap, simAccess, teleportFlags
  , ucOnTeleportFailed :: !(IORef (String -> String -> IO ()))
    -- ^ TeleportFailed callback: display reason, alert token
  , ucOnTeleportLocal :: !(IORef (Float -> Float -> Float -> Float -> Float -> Float -> Word32 -> IO ()))
    -- ^ TeleportLocal callback: posX, posY, posZ, lookX, lookY, lookZ, teleportFlags
  , ucOnKillObject :: !(IORef ([Word32] -> IO ()))
    -- ^ KillObject callback: list of killed localIDs
  , ucOnTimeMessage :: !(IORef ((Float, Float, Float) -> Float -> Double -> Float -> IO ()))
    -- ^ SimulatorViewerTimeMessage callback: sunDirection (x,y,z), sunPhase,
    --   regionTimeSec (UsecSinceStart/1e6 — the region day clock), secPerDay.
    --   The region clock + day length drive the EEP day/night-cycle interpolation.
  , ucOnParcelInfoReply :: !(IORef (String -> String -> String -> String -> Double -> Double -> Double -> Float -> Int -> Int -> String -> Word32 -> IO ()))
    -- ^ ParcelInfoReply callback: parcelId, name, desc, simName, globalX, globalY, globalZ, dwell, area, salePrice, ownerId, flags
  , ucAttachCache :: !(IORef (Maybe AttachmentCache))
    -- ^ Avatar attachment cache for synthetic dedup on real ObjectUpdate arrival
  , ucSelfShelter :: !SelfShelter
    -- ^ Self-avatar shelter: caches appearance pre-TP, merges into ObjectUpdate at insert
  , ucSceneBuffer :: !(Maybe SceneBuffer)
    -- ^ Spillover buffer: if set, object updates enqueue here instead of direct FFI
  , ucTerrainState :: !TerrainState
    -- ^ Shared terrain state; handleLayerData blits decoded patches into its
    -- region heightmap buffer. Set once at newUdpConfig call time.
  , ucMarkerExtractor :: !(Maybe MS.MarkerExtractor)
    -- ^ Path 4 pre-pass marker recorder (Component 1). Nothing unless
    -- OPENGIRL_MARKER_EXTRACTION_ONLY=1 at startup.
  , ucMarkerScheduler :: !(Maybe MS.MarkerScheduler)
    -- ^ Path 4 marker schedule consumer (Component 4). Nothing unless
    -- OPENGIRL_GEOMETRY_ORACLE_SCHEDULED_MARKERS=<path> at startup.
  , ucMarkerHitFlagRef :: !(IORef Bool)
    -- ^ Path 4 main-loop signal: parseTerseBlob sets True when scheduler
    -- reports the next pending marker has been reached; main loop fires
    -- triggerOracleExport + consumeNextMarker on True + clears.
  , ucTerseMovedRef :: !(IORef IntSet.IntSet)
    -- ^ L3 slice-1 (2026-06-12): localIds touched by ImprovedTerseObjectUpdate
    -- since the render thread last drained. The writer of the C++ store inserts (writeThenNoteMoved);
    -- the draw loop swaps to empty once per frame and (a) patches the scene
    -- cache map surgically (updateTerse bumps only _transformGen, which the
    -- cache key ignores), (b) pokes transform-only updates into retained
    -- scene-graph records (terse = pos/rot/vel by definition — no re-dispatch).
  , ucNudgeYaw :: !(TVar (Maybe Double))
    -- ^ Post-TP movement-nudge (2026-06-17): when @Just δ@, the recv loop rotates
    -- the OUTBOUND AgentUpdate camera-frustum axes (CameraAt/Left/Up) by δ radians
    -- about the SL Z (up) axis before sending — WITHOUT touching the rendered
    -- camera (ucCameraSL is read-only here). This synthesizes the agent-camera
    -- motion the sim keys its interest-list re-eval on, forcing it to stream the
    -- full destination object set after a stationary auto-TP delivers only a
    -- partial set. Set/cleared by the main thread's post-TP driver; @Nothing@ =
    -- normal (no override). See app/OpenGirl.hs [TP-NUDGE].
  , ucPrimLights :: !(IORef (Map.Map Word32 PrimLight))
    -- ^ Indirect-lighting P0 (2026-07-05): prim point-light registry,
    -- localID → PrimLight from the ExtraParams LIGHT entry. UDP thread
    -- upserts on ObjectUpdate(Compressed), deletes on light-off updates and
    -- KillObject. The render loop joins this with objectsRaw each frame for
    -- world positions (registry itself carries NO position — objectsRaw is
    -- always current), builds the point-light tail of rendererSetLights.
  , ucChildEvent :: !(IORef (String -> LLSD -> IO ()))
  , ucChildAgentWire :: !(IORef (ByteString -> IO ()))
  , ucCircuitHealth :: !CH.CircuitHealth
    -- ^ Task #29: default-on per-circuit UDP/EQG health telemetry.
  , ucOnGroupNameReply :: !(IORef (LLUUID -> String -> IO ()))
    -- ^ UUIDGroupNameReply (Low 238) callback: groupID, group name (About Land names).
  , ucOnPayPriceReply :: !(IORef (PayPrice.PayPrice -> IO ()))
    -- ^ PayPriceReply (Low 162) callback: an object's default pay amount + quick-pay buttons (lane-PAY).
  , ucOnLoadURL :: !(IORef (ScriptPrompts.LoadURLMsg -> IO ()))
    -- ^ LoadURL (Low 194) callback: a script's llLoadURL, decoded by 'ScriptPrompts.parseLoadURL' (only offered, never opened).
  , ucOnScriptTeleport :: !(IORef (ScriptPrompts.ScriptTeleportMsg -> IO ()))
    -- ^ ScriptTeleportRequest (Low 195) callback: a script's llMapDestination, decoded by
    -- 'ScriptPrompts.parseScriptTeleport' (only offered; the teleport starts on the person's click).
  , ucOnRegionIDAndHandleReply :: !(IORef (LLUUID -> Word64 -> IO ()))
    -- ^ RegionIDAndHandleReply (Low 310) callback: region id, region handle, decoded by
    -- 'decodeRegionIDAndHandleReply' (Landmarks r2: the answer to 'sendRegionHandleRequest').
  , ucOnAssetUpload :: !(IORef (AU.UploadEvent -> IO ()))
    -- ^ The four messages of an asset upload (RequestXfer Low 156, AbortXfer Low 157, AssetUploadComplete
    -- Low 334, ConfirmXferPacket High 19), decoded. 'AU.runUpload' registers itself here while it runs.
  , ucBlocks :: !(IORef ABL.BlockFetch)
    -- ^ The account's block list ('ABL.blockListNow'). Stepped by the receive thread and the render thread, only
    -- through 'blockStep'.
  , ucBlocksFresh :: !(IORef (Maybe [ABL.BlockEntry]))
    -- ^ A list that has loaded and waits for 'blockListTick' to hand it to 'ucOnBlockList'.
  , ucOnBlockList :: !(IORef ([ABL.BlockEntry] -> IO ()))
    -- ^ The loaded list, once per login, on the RENDER thread (every other change of the blocks is made there too).
  , ucInbox :: !(IORef OM.Inbox)
    -- ^ Messages written while we were offline ("Viewer.OfflineMessages"): held until the block list counts.
  , ucOnStoredIM :: !(IORef (OM.StoredIM -> IO (OM.Leave (IO SFW.Saved))))
    -- ^ One of them, to be shown; receive thread, like 'ucOnIM'. Its answer: when the raw copy may go.
  , ucRawBook :: !(IORef (OM.RawBook (NS.Socket, Word32) (IO SFW.Saved)))
    -- ^ The raw copies of this login's stored messages, and the acknowledges that wait for them (socket, sequence).
  }

-- | Create a UdpConfig. Sequence starts at 3 (1=UseCircuitCode, 2=CompleteAgentMovement).
newUdpConfig :: NS.Socket -> LLUUID -> LLUUID -> Word32 -> TerrainState -> IO UdpConfig
newUdpConfig sock agentId sessionId circuitCode terrainSt = do
  sockRef <- newIORef sock
  seqR <- newIORef 3
  acksR <- newIORef []
  camTV <- newTVarIO (192, 64, 28, 1, 0, 0)  -- default: login pos, looking +X
  ctrlTV <- newTVarIO 0     -- no movement
  bodyYawTV <- newTVarIO (0/0 :: Float)  -- NaN until initialized from avatar's ObjectUpdate
  hsRef <- newIORef False
  reqRef <- newIORef Set.empty
  ackCntRef <- newIORef 0
  now <- getCurrentTime
  lastPktRef <- newIORef now
  aliveTV <- newTVarIO True
  regionRef <- newIORef ""
  waterRef <- newIORef 20.0
  flagsRef <- newIORef 0
  accessRef <- newIORef 0
  chatCbRef <- newIORef (\_ _ _ _ _ -> return ())
  onlineCbRef <- newIORef (\_ _ -> return ())
  nearbyCbRef <- newIORef (\_ _ _ -> return ())
  nameReplyCbRef <- newIORef (\_ _ _ -> return ())
  imCbRef <- newIORef (\_ _ _ _ _ -> return ())
  pktsRecvRef <- newIORef 0
  pktsSentRef <- newIORef 0
  bytesRecvRef <- newIORef 0
  bytesSentRef <- newIORef 0
  objPropsCbRef <- newIORef (\_ _ _ _ _ _ _ _ _ -> return ())
  moneyCbRef <- newIORef (\_ _ _ -> return ())
  scriptDialogCbRef <- newIORef (\_ _ _ _ _ -> return ())
  regionHandleRef <- newIORef 0
  simStatsCbRef <- newIORef (\_ _ _ _ _ -> return ())
  avatarPropsCbRef <- newIORef (\_ _ _ _ _ _ _ _ _ _ -> return ())
  parcelPropsCbRef <- newIORef (\_ _ _ _ _ _ _ _ _ _ -> return ())
  appearanceCbRef <- newIORef (\_ _ _ -> return ())
  bakedTexCacheRef <- newIORef ([] :: [LLUUID])
  soundTrigCbRef <- newIORef (\_ _ _ _ _ -> return ())
  animCbRef <- newIORef (\_ _ -> return ())
  objAnimCbRef <- newIORef (\_ _ -> return ())
  dirEventsCbRef <- newIORef (\_ -> return ())
  eventInfoCbRef <- newIORef (\_ _ _ _ _ _ _ _ _ _ _ _ _ _ _ -> return ())
  dirPeopleCbRef <- newIORef (\_ _ -> return ())
  dirPlacesCbRef <- newIORef (\_ -> return ())
  mapBlockCbRef <- newIORef (\_ -> return ())
  mapItemCbRef <- newIORef (\_ _ -> return ())
  invUpdateCbRef <- newIORef (\_ _ _ _ _ _ _ _ -> return ())
  groupMembersCbRef <- newIORef (\_ _ _ -> return ())
  groupProfileCbRef <- newIORef (\_ _ _ _ _ _ _ _ _ _ -> return ())
  agentGroupDataCbRef <- newIORef (\_ -> return ())
  dirGroupsCbRef <- newIORef (\_ -> return ())
  scriptQuestionCbRef <- newIORef (\_ _ _ _ _ -> return ())
  groupRoleDataCbRef <- newIORef (\_ _ -> return ())
  groupTitlesCbRef <- newIORef (\_ _ -> return ())
  groupNoticesListCbRef <- newIORef (\_ _ -> return ())
  grantRightsCbRef <- newIORef (\_ _ _ -> return ())
  tpFinishCbRef <- newIORef (\_ _ _ _ _ _ -> return ())
  tpFailedCbRef <- newIORef (\_ _ -> return ())
  tpLocalCbRef <- newIORef (\_ _ _ _ _ _ _ -> return ())
  killObjCbRef <- newIORef (\_ -> return ())
  timeMsgCbRef <- newIORef (\_ _ _ _ -> return ())
  parcelInfoCbRef <- newIORef (\_ _ _ _ _ _ _ _ _ _ _ _ -> return ())
  attachCacheRef <- newIORef Nothing
  selfShelter <- newSelfShelter agentId
  markerHitFlagRef <- newIORef False
  terseMovedRef <- newIORef IntSet.empty
  nudgeYawTV <- newTVarIO Nothing
  primLightsRef <- newIORef Map.empty
  childEventRef <- newIORef (\_ _ -> pure ())
  childAgentRef <- newIORef (\_ -> pure ())
  health <- CH.newCircuitHealth
  groupNameCbRef <- newIORef (\_ _ -> pure ())
  payPriceCbRef <- newIORef (\_ -> pure ())
  loadUrlCbRef <- newIORef (\_ -> pure ())
  scriptTpCbRef <- newIORef (\_ -> pure ())
  regionIdHandleCbRef <- newIORef (\_ _ -> pure ())
  assetUploadCbRef <- newIORef (\_ -> pure ())
  blocksRef <- newIORef ABL.blockFetchStart
  blocksFreshRef <- newIORef Nothing
  blockListCbRef <- newIORef (\_ -> pure ())
  inboxRef <- newIORef OM.inboxClosed
  rawBookRef <- newIORef OM.rawEmpty
  storedImCbRef <- newIORef (\_ -> pure OM.LeaveNot)
  return $ UdpConfig sockRef agentId sessionId circuitCode seqR acksR camTV ctrlTV bodyYawTV hsRef reqRef ackCntRef lastPktRef aliveTV regionRef waterRef flagsRef accessRef chatCbRef onlineCbRef nearbyCbRef nameReplyCbRef imCbRef pktsRecvRef pktsSentRef bytesRecvRef bytesSentRef objPropsCbRef moneyCbRef scriptDialogCbRef regionHandleRef simStatsCbRef avatarPropsCbRef parcelPropsCbRef appearanceCbRef bakedTexCacheRef soundTrigCbRef animCbRef objAnimCbRef dirEventsCbRef eventInfoCbRef dirPeopleCbRef dirPlacesCbRef mapBlockCbRef mapItemCbRef invUpdateCbRef groupMembersCbRef groupProfileCbRef agentGroupDataCbRef dirGroupsCbRef scriptQuestionCbRef groupRoleDataCbRef groupTitlesCbRef groupNoticesListCbRef grantRightsCbRef tpFinishCbRef tpFailedCbRef tpLocalCbRef killObjCbRef timeMsgCbRef parcelInfoCbRef attachCacheRef selfShelter Nothing terrainSt Nothing Nothing markerHitFlagRef terseMovedRef nudgeYawTV primLightsRef childEventRef childAgentRef health groupNameCbRef payPriceCbRef loadUrlCbRef scriptTpCbRef regionIdHandleCbRef assetUploadCbRef blocksRef blocksFreshRef blockListCbRef inboxRef storedImCbRef rawBookRef

-- | Run the receive loop until the circuit is dead or a teleport has replaced its socket.
-- [NO-END] The limit is for test programs (Just seconds). A person's session passes Nothing: no end by time. Both session
-- starts used to pass 86,400 s, so after a day in one region nobody listened to it any more, and 30 s later the person
-- was logged out with "connection lost".
-- Uses SO_RCVTIMEO (30ms) so recv returns on timeout for responsive AgentUpdate.
-- If readyGate is provided, signals it after socket is configured and before
-- entering the receive loop — caller can wait on this to ensure the receiver
-- is listening before sending CompleteAgentMovement.
runReceiveLoop :: UdpConfig -> Maybe Int -> Maybe (MVar ()) -> IO ()
runReceiveLoop = runReceiveLoopFor SD.circuitSilenceSec

-- | 'runReceiveLoop' with its own silence limit in seconds (udp-guard-selftest runs it with
-- a short one).  The limit holds for a silent circuit and for one whose recv keeps failing.
runReceiveLoopFor :: Double -> UdpConfig -> Maybe Int -> Maybe (MVar ()) -> IO ()
runReceiveLoopFor silenceLimitSec cfg testSeconds readyGate = do
  putStrLn $ "[UDP] Starting receive loop (" ++ maybe "no end by time" (\s -> show s ++ "s") testSeconds ++ ")..."
  -- Try to set SO_RCVTIMEO; some Linux kernels reject this via setSocketOption
  sock0 <- readIORef (ucSocketRef cfg)
  -- M19 audit: 30 is MICROSECONDS (network lib) -> 0ms on Windows = recv blocks
  -- with no timeout, which the loop below currently RELIES on: its recv-error
  -- handler counts every `Left exc` as a failing circuit (dead after silenceLimitSec)
  -- and logs it. Bumping this REQUIRES first making that handler treat
  -- WSAETIMEDOUT as a benign loop-back. Intentionally left block-until-packet.
  _ <- (try (NS.setSocketOption sock0 NS.RecvTimeOut 30) :: IO (Either SomeException ()))
  -- Falls through silently if unsupported — recv will just block
  -- Signal ready: socket is configured, about to enter recv loop
  case readyGate of
    Just gate -> putMVar gate ()
    Nothing   -> pure ()
  -- 2026-08-02: AgentUpdate is sent by a dedicated 10Hz heartbeat thread,
  -- DECOUPLED from this receive path. It used to be sent per-received-packet
  -- from this loop, which (a) mirrored a busy sim's inbound rate straight
  -- back at it — hundreds of AgentUpdates/s at a crowded region, every one
  -- flagged RELIABLE — and (b) fell SILENT whenever the sim paused, because
  -- recv blocks with no timeout: an inbound lull stopped our own liveness
  -- signal exactly when it mattered. The heartbeat exits when the circuit
  -- dies or the socket is swapped by a teleport (the new receive loop forks
  -- its own). Replay mode never had a live socket: no heartbeat.
  replayActiveHB <- NetReplay.isReplayActive
  if not replayActiveHB
    then void $ forkIO $ agentUpdateHeartbeat cfg sock0
    else
      -- === RADIUS-PROBE replay DRY RUN (diagnostic, DEFAULT OFF) ===
      -- Replay has no live socket, so the heartbeat is normally not forked at all —
      -- which would make the probe UNTESTABLE anywhere but a live owner session, and
      -- an instrument that cannot be tested off-live is how you ship one that never
      -- fired. When (and only when) the probe is armed we fork it anyway as a dry run:
      -- every send it makes dies at sendCounted's replay guard (:~6120), so no
      -- datagram leaves the box. What it DOES produce is the phase clock, the knob
      -- evaluation, and the [RADIUS-PROBE-WIRE] hexdump — the bench acceptance
      -- evidence. Disarmed, this branch is a single CAF Bool test and replay
      -- behaviour is bit-for-bit what it was.
      -- The [BODYROT] witness (OPENGIRL_BODYROT_LOG=1, the face-camera option's gate) needs
      -- the same dry run: it checks the BodyRotation each heartbeat WOULD send.
      when (RP.radiusProbeEnabled || bodyRotLogOn) $ do
        when RP.radiusProbeEnabled $
          putStrLn $ "[RADIUS-PROBE] replay DRY-RUN: forking the AgentUpdate heartbeat "
                  ++ "with the wire DEAD (sendCounted no-ops under replay). Every claim "
                  ++ "logged below is QUEUED, never sent; no arrival can be attributed "
                  ++ "to it. Machinery evidence only -- the radius question needs live."
        when bodyRotLogOn $
          putStrLn "[BODYROT] replay DRY-RUN: forking the AgentUpdate heartbeat with the wire DEAD (sends no-op under replay)"
        hFlush stdout
        void $ forkIO $ agentUpdateHeartbeat cfg sock0
  startTime <- getCurrentTime
  errCountRef <- newIORef (0 :: Int, startTime)  -- recv errors in a row, and since when
  rxEpoch <- CH.circuitHealthEpoch (ucCircuitHealth cfg)
  loop sock0 cfg rxEpoch (0 :: Int) startTime errCountRef
  where
    loop sock c rxEpoch n startT ecRef = do
      -- Check if circuit was killed externally
      alive <- atomically (readTVar (ucCircuitAlive c))
      if not alive
        then do
          flushAcks c
          putStrLn $ "[UDP] Receive loop exiting (circuit marked dead) after " ++ show n ++ " packets"
        else do
          now <- getCurrentTime
          ouShortTailReport now   -- [OU-SHORTTAIL] running line, <= 1 per 10 s, only when it changed
          let elapsed = diffUTCTime now startT
          -- Check for stale circuit (no packets for the session's own limit)
          lastPkt <- readIORef (ucLastPacketTime c)
          let stale = diffUTCTime now lastPkt
          when (n > 0 && realToFrac stale >= silenceLimitSec) $ do
            putStrLn $ "[UDP] No packets for " ++ show (round stale :: Int) ++ "s — circuit dead"
            CH.circuitHealthNoteStaleTimeout (ucCircuitHealth c)
            atomically $ writeTVar (ucCircuitAlive c) False
          if maybe False (\s -> elapsed >= fromIntegral s) testSeconds
            then do
              flushAcks c
              -- Print scene graph summary
              -- B0 (scene-graph→C++ migration): drop the ucSceneGraph TVar read
              -- (empty at steady state); the C++ scene count is authoritative.
              cppCount <- sceneGetCount
              putStrLn $ "[UDP] Receive loop ended after " ++ show n
                       ++ " packets (" ++ show (round elapsed :: Int) ++ "s)"
                       ++ ", scene: " ++ show cppCount ++ " objects (C++)"
            else do
              -- Network-replay hook (Phase 2a): bypass socket I/O when active.
              -- AgentUpdate is suppressed (no live socket) and packets are
              -- sourced from the replay queue (Viewer.NetworkReplay).
              replayActive <- NetReplay.isReplayActive
              if replayActive
                then do
                  mPkt <- NetReplay.takeNextReplayUdp
                  case mPkt of
                    Just pkt -> do
                      writeIORef (ucLastPacketTime c) now
                      modifyIORef' (ucPacketsRecv c) (+1)
                      modifyIORef' (ucBytesRecv c) (+ BS.length pkt)
                      CH.circuitHealthNoteRx (ucCircuitHealth c) rxEpoch (BS.length pkt)
                        (not (BS.null pkt) && (BS.index pkt 0 .&. LL_RESENT_FLAG) /= 0)
                      guardPacket pkt (handlePacket c pkt)
                      loop sock c rxEpoch (n + 1) startT ecRef
                    Nothing -> do
                      threadDelay 30000  -- match NSB.recv 30ms timeout cadence
                      loop sock c rxEpoch n startT ecRef
                else do
                  -- (AgentUpdate is sent by agentUpdateHeartbeat, not here.)
                  -- Socket cached at loop start — thread killed on teleport, new loop gets new socket
                  result <- try (NSB.recv sock 65536) :: IO (Either SomeException ByteString)
                  case result of
                    Left exc -> do
                      -- This `try` catches everything: a kill, a stack/heap overflow, a
                      -- blocked-forever or an exit request is NOT a recv error. Pass it on.
                      when (udpExcIsFatal exc) (throwIO exc)
                      -- Check if socket was swapped by teleport — if so, this is a stale loop
                      currentSock <- readIORef (ucSocketRef c)
                      if currentSock /= sock
                        then do
                          flushAcks c
                          putStrLn $ "[UDP] Recv loop exiting (socket replaced by teleport) after " ++ show n ++ " packets"
                        else do
                          -- Until 2026-12-22 the 50th error in a row (about 5 s) ended the
                          -- session: a pulled cable or Wi-Fi off never got the silence limit.
                          (ec, since0) <- readIORef ecRef
                          let ec' = ec + 1
                              since = if ec == 0 then now else since0
                              failingSec = realToFrac (diffUTCTime now since) :: Double
                          ec' `seq` writeIORef ecRef (ec', since)
                          when (ec' == 1 || ec' == 10 || ec' `mod` 100 == 0) $
                            putStrLn $ "[UDP] Recv error (#" ++ show ec' ++ "): " ++ show exc
                          if failingSec >= silenceLimitSec
                            then do
                              putStrLn $ "[UDP] " ++ show ec' ++ " recv errors in a row for "
                                ++ show (round failingSec :: Int) ++ "s — circuit dead"
                              atomically $ writeTVar (ucCircuitAlive c) False
                            else do
                              when (ec' >= 5) $ threadDelay 100000  -- 100ms backoff
                              pending <- readIORef (ucPendingAcks c)
                              if not (null pending) then flushAcks c else pure ()
                              loop sock c rxEpoch n startT ecRef
                    Right pkt
                      | BS.null pkt -> do
                          flushAcks c
                          putStrLn $ "[UDP] Connection closed after " ++ show n ++ " packets"
                          atomically $ writeTVar (ucCircuitAlive c) False
                      | otherwise -> do
                          -- 'now' is from before recv blocked: after a quiet minute it
                          -- would date this packet a minute back.
                          rxAt <- getCurrentTime
                          writeIORef ecRef (0, rxAt)  -- reset consecutive error count
                          writeIORef (ucLastPacketTime c) rxAt
                          modifyIORef' (ucPacketsRecv c) (+1)
                          modifyIORef' (ucBytesRecv c) (+ BS.length pkt)
                          CH.circuitHealthNoteRx (ucCircuitHealth c) rxEpoch (BS.length pkt)
                            ((BS.index pkt 0 .&. LL_RESENT_FLAG) /= 0)
                          -- A handler throw is logged ([UDP-THROW]) and the loop goes on;
                          -- the ack flush below still runs, so a reliable packet that
                          -- throws is acked once and not resent into the same throw.
                          guardPacket pkt (handlePacket c pkt)
                          -- Flush ACKs immediately — delayed ACKs cause sim to
                          -- retransmit RegionHandshake, resetting object delivery
                          pending <- readIORef (ucPendingAcks c)
                          if not (null pending) then flushAcks c else pure ()
                          loop sock c rxEpoch (n + 1) startT ecRef

-- | 10Hz AgentUpdate heartbeat — the viewer's liveness + camera signal to the
-- sim, matching mainline-viewer cadence. One per circuit: exits when the
-- circuit dies or the socket is replaced by a teleport (the new receive loop
-- forks its own). First send delayed 300ms so the initial ObjectUpdate can
-- seed bodyYaw/camera before we start reporting them (the old per-recv send
-- had the same property by construction).
-- Also carries the [TP-NUDGE] outbound camera-yaw oscillation: the sim
-- re-evals its interest list on agent-camera motion, so the post-TP nudge
-- rotates ONLY the outbound forward axis; the rendered camera is untouched.
agentUpdateHeartbeat :: UdpConfig -> NS.Socket -> IO ()
agentUpdateHeartbeat cfg mySock = do
  threadDelay 300000
  putStrLn "[UDP] AgentUpdate heartbeat started (10Hz)"
  -- DESCRIPTOR-RADIUS PROBE: arm the phase clock HERE, not at process start — this
  -- point is post-handshake, so the clock measures session time and login streaming
  -- lands inside the warm-up rather than inside phase 0. Idempotent, so a teleport
  -- (which forks a fresh heartbeat) does NOT restart the cycle; the monotonic phase
  -- index on every log line makes a mid-cycle TP visible instead of silent.
  when RP.radiusProbeEnabled $ do
    RP.radiusProbeArm
    putStrLn RP.radiusProbePrologue
  hFlush stdout
  let go = do
        alive <- atomically (readTVar (ucCircuitAlive cfg))
        cur <- readIORef (ucSocketRef cfg)
        if not alive || cur /= mySock
          then do
            putStrLn "[UDP] AgentUpdate heartbeat exiting (circuit dead or socket replaced)"
            hFlush stdout
          else do
            cs <- atomically (readTVar (ucCameraSL cfg))
            mNudge <- atomically (readTVar (ucNudgeYaw cfg))
            let (px',py',pz',fx',fy',fz') = cs
                (nfx, nfy, nfz) = case mNudge of
                  Nothing -> (fx', fy', fz')
                  Just d  -> let df = realToFrac d :: Float
                                 c' = cos df; s' = sin df
                             in ( fx' * c' - fy' * s'
                                , fx' * s' + fy' * c'
                                , fz' )
            r <- try (sendAgentUpdate cfg (px',py',pz') (nfx, nfy, nfz))
                   :: IO (Either SomeException ())
            case r of
              Left _  -> pure ()  -- transient send failure; the socket-replaced check exits us
              Right _ -> pure ()
            -- === DESCRIPTOR-RADIUS PROBE, phase + throttle lane (DEFAULT OFF) ===
            -- Both calls are `pure Nothing` when disarmed, so this whole block costs
            -- one CAF Bool test on the shipped path and emits nothing.
            -- The throttle re-assert rides THIS site deliberately: it is the same
            -- thread and the same 10 Hz cadence the AgentUpdate already uses, so no
            -- new lane and no new pin class is introduced (PIN TAXONOMY rule 2).
            -- Caps live in RadiusProbe (>=10 s between sends, <=12 per phase) and are
            -- enforced there, in code — not asserted here in prose.
            when RP.radiusProbeEnabled $ do
              mLine <- RP.radiusProbeTransitionLine
              case mLine of
                Just l  -> putStrLn l >> hFlush stdout
                Nothing -> pure ()
              mThr <- RP.radiusProbeThrottleDue
              case mThr of
                Nothing -> pure ()
                Just m  -> do
                  rt <- try (sendAgentThrottleWith cfg m)
                          :: IO (Either SomeException Int)
                  case rt of
                    Left _  -> pure ()
                    Right n -> do
                      RP.radiusProbeNoteThrottle n
                      replayT <- NetReplay.isReplayActive
                      putStrLn $ "[RADIUS-PROBE-THROTTLE] taskMult=" ++ show m
                              ++ " taskBytesPerSec=" ++ show (2000000 * m)
                              ++ " datagramBytes=" ++ show n
                              ++ " wire=" ++ (if replayT then "off-replay" else "on")
                      hFlush stdout
            threadDelay 100000
            go
  go

-- ---------------------------------------------------------------------------
-- Receive-thread guard (2026-11-18, lane-DEVTOOLS; paper udpthrow 582C6691, Envy READ 6F5853EB)
-- ---------------------------------------------------------------------------
-- Before this, nothing on the receive path caught a handler throw: one bad packet ended the
-- receive thread under a plain forkIO, ucCircuitAlive stayed True, and the session went on
-- with a dead circuit and no message.
--
-- PIN class: FREE. Not a frame node: these run on the UDP receive thread only (ByteString in,
-- one stdout line out). They force nothing new: no evaluate, no deepseq. A lazy value that a
-- handler stores and another thread reads later still throws THERE, outside the guard.

-- | Throws caught by 'guardPacket' since process start.
udpThrowCountRef :: IORef Int
udpThrowCountRef = unsafePerformIO (newIORef 0)
{-# NOINLINE udpThrowCountRef #-}

-- | First 4 body bytes of the packet being dispatched (empty before dispatch). Written by
-- 'dispatchMessage', read by 'guardPacket' only to name the message on a throw.
udpLastMsgRef :: IORef ByteString
udpLastMsgRef = unsafePerformIO (newIORef BS.empty)
{-# NOINLINE udpLastMsgRef #-}

-- | Exceptions the receive thread must never swallow: asynchronous ones (a kill, stack or
-- heap overflow, user interrupt, timeout), a blocked-forever (a deadlocked dependency does
-- not heal by reading the next packet) and an exit request.
udpExcIsFatal :: SomeException -> Bool
udpExcIsFatal e =
  case (fromException e :: Maybe SomeAsyncException) of
    Just _  -> True
    Nothing -> case (fromException e :: Maybe BlockedIndefinitelyOnMVar) of
      Just _  -> True
      Nothing -> case (fromException e :: Maybe BlockedIndefinitelyOnSTM) of
        Just _  -> True
        Nothing -> case (fromException e :: Maybe ExitCode) of
          Just _  -> True
          Nothing -> False
{-# INLINE udpExcIsFatal #-}

-- | The one line a caught throw prints. Total: every read below is length-guarded.
-- Arguments: running count, the first body bytes ('udpLastMsgRef'), the raw packet, the
-- exception text.
udpThrowLine :: Int -> ByteString -> ByteString -> String -> String
udpThrowLine n msgBytes pkt excText =
  "[UDP-THROW] n=" ++ show n ++ " msg=" ++ msgName
    ++ " seq=" ++ sq ++ " len=" ++ show (BS.length pkt)
    ++ " exc=" ++ take 160 (map oneLine excText)
  where
    ml = BS.length msgBytes
    at i = fromIntegral (BS.index msgBytes i) :: Int
    msgName
      | ml == 0                 = "header"
      | at 0 /= 0xFF            = "high/" ++ show (at 0)
      | ml >= 2 && at 1 /= 0xFF = "medium/" ++ show (at 1)
      | ml >= 4                 = "low/" ++ show (at 2 * 256 + at 3)
      | otherwise               = "short"
    sq | BS.length pkt >= 5 = show (getU32BE pkt 1)
       | otherwise          = "?"
    oneLine ch = if ch == '\n' || ch == '\r' then ' ' else ch
{-# INLINE udpThrowLine #-}

-- | Shape a: run one packet's handling; a synchronous throw is counted, logged with ONE
-- line and dropped, so the receive loop goes on with the next packet. Fatal exceptions
-- ('udpExcIsFatal') pass through. The line is printed for the first 20 throws and then for
-- every 1000th, so a handler that throws on every packet cannot flood the log.
guardPacket :: ByteString -> IO () -> IO ()
guardPacket pkt act = do
  writeIORef udpLastMsgRef BS.empty
  r <- try act :: IO (Either SomeException ())
  case r of
    Right () -> pure ()
    Left e
      | udpExcIsFatal e -> throwIO e
      | otherwise -> do
          n <- atomicModifyIORef' udpThrowCountRef (\k -> (k + 1, k + 1))
          when (n <= 20 || n `mod` 1000 == 0) $ do
            m <- readIORef udpLastMsgRef
            putStrLn (udpThrowLine n m pkt (show e))
            hFlush stdout
{-# INLINE guardPacket #-}

-- | Shape b: the last resort at the fork sites. If the receive loop ever leaves by an
-- exception, print one line and mark the circuit dead, so the existing "Circuit dead" path
-- ends the session with its message instead of a silent dead circuit. A loop whose socket
-- was already replaced (a teleport forked a new loop) is stale: its death is logged but
-- must not kill the new circuit. The exception is rethrown, so the thread ends as before.
receiveLoopLastResort :: UdpConfig -> IO () -> IO ()
receiveLoopLastResort cfg loopAct = do
  sock0 <- readIORef (ucSocketRef cfg)
  r <- try loopAct :: IO (Either SomeException ())
  case r of
    Right () -> pure ()
    Left e -> do
      cur <- readIORef (ucSocketRef cfg)
      let stale = cur /= sock0
      putStrLn $ "[UDP-RECV-DEAD] receive loop left by an exception"
              ++ (if stale then " (stale loop, socket replaced: circuit NOT marked dead)"
                           else " (circuit marked dead)")
              ++ " exc=" ++ take 160 (show e)
      hFlush stdout
      unless stale $ atomically (writeTVar (ucCircuitAlive cfg) False)
      throwIO e
{-# INLINE receiveLoopLastResort #-}

-- | Handle a single incoming UDP packet.
handlePacket :: UdpConfig -> ByteString -> IO ()
handlePacket cfg raw = do
  -- Network-replay capture: tee raw bytes (incl. runts) when active.
  -- Runts are part of network reality + exercise viewer's runt-skip path
  -- under replay; capturing them preserves replay fidelity.
  NetCap.captureUdpRecv raw
  let len = BS.length raw
  if len < LL_PACKET_ID_SIZE
    then putStrLn $ "[UDP] Runt packet (" ++ show len ++ " bytes), skipping"
    else do
      let flags = BS.index raw 0
          seqNum = getU32BE raw 1
          (stripped, _appendedAcks) = stripAppendedAcks flags raw
      -- [SELFNET] DOOR-1: circuit sequence continuity. A self-terse gap with
      -- lost==0 is the sim choosing not to send; with lost>0 it is a datagram
      -- we never saw (socket receive buffer overflow is the leading candidate:
      -- this loop parses inline, so any handler stall stops recv entirely).
      -- Resends carry the ORIGINAL sequence number, so they read as backwards
      -- steps and are counted as `ooo`, never as loss.
      when ((flags .&. LL_RESENT_FLAG) == 0) $ selfNetNoteSeq seqNum
      -- Byte 5 counts extra-header bytes that sit AFTER the message number, inside the
      -- zero-coded part (LLMessage.PacketHeader). 'decodeAfterAcks' zero-decodes and takes
      -- them out; with offset 0 it hands back the bytes after the 6-byte header unchanged.
      let extraLen = extraHeaderLen raw
      if (flags .&. LL_RELIABLE_FLAG) /= 0
        then modifyIORef' (ucPendingAcks cfg) (seqNum :)
        else pure ()
      case decodeAfterAcks flags extraLen stripped of
        Right (_extra, body) -> do
          when (extraLen /= 0) $ noteExtraHeader seqNum extraLen
          dispatchMessage cfg seqNum flags body
        Left rej -> noteExtraHeaderReject seqNum rej

-- | Datagrams read with a non-zero extra header, and datagrams dropped because the extra
-- header ran past the end. The first read is logged once; drops are logged for the first 20
-- and then every 1000th, so a sender that gets it wrong cannot flood the log.
udpExtraHeaderCountsRef :: IORef (Int, Int)
udpExtraHeaderCountsRef = unsafePerformIO (newIORef (0, 0))
{-# NOINLINE udpExtraHeaderCountsRef #-}

-- | (read with an extra header, dropped for an extra header past the end), since start.
udpExtraHeaderCounts :: IO (Int, Int)
udpExtraHeaderCounts = readIORef udpExtraHeaderCountsRef
{-# INLINE udpExtraHeaderCounts #-}

noteExtraHeader :: Word32 -> Int -> IO ()
noteExtraHeader seqNum off = do
  n <- atomicModifyIORef' udpExtraHeaderCountsRef (\(r, d) -> ((r + 1, d), r + 1))
  when (n == 1) $
    putStrLn $ "[UDP-XHDR] first datagram with an extra header: offset=" ++ show off
            ++ " seq=" ++ show seqNum ++ " (skipped after the message number)"

noteExtraHeaderReject :: Word32 -> RecvReject -> IO ()
noteExtraHeaderReject seqNum rej = do
  n <- atomicModifyIORef' udpExtraHeaderCountsRef (\(r, d) -> ((r, d + 1), d + 1))
  when (n <= 20 || n `mod` 1000 == 0) $
    putStrLn $ "[UDP-XHDR] dropped #" ++ show n ++ " seq=" ++ show seqNum ++ ": " ++ why
  where
    why = case rej of
      RecvExtraPastEnd off avail -> "offset " ++ show off ++ " runs past the datagram ("
                                    ++ show avail ++ " decoded bytes after the header)"
      RecvRunt l                 -> "runt (" ++ show l ++ " bytes)"

-- | KickUser body: TargetBlock (IP u32 + port u16) + AgentID + SessionID +
-- Reason (variable, u16 LE length). Total function; falls back to a generic line.
kickUserReason :: ByteString -> String
kickUserReason p
  | BS.length p >= 40 =
      let len = fromIntegral (BS.index p 38) + 256 * fromIntegral (BS.index p 39) :: Int
          raw = BS.take (min len 200) (BS.drop 40 p)
          txt = map (toEnum . fromIntegral) (BS.unpack (BS.filter (/= 0) raw))
      in if null txt then kickDefault else "The grid disconnected you: " ++ txt
  | otherwise = kickDefault
  where kickDefault = "The grid disconnected you (KickUser)."

-- | Dispatch a message based on its ID bytes.
dispatchMessage :: UdpConfig -> Word32 -> Word8 -> ByteString -> IO ()
dispatchMessage cfg seqNum flags body
  | BS.null body = putStrLn "[UDP] Empty message body"
  | otherwise = do
    -- Names the message for [UDP-THROW]. `body` is already evaluated by the BS.null guard
    -- above and BS.take is total, so the `$!` forces nothing new. (Replay SYNC mode calls
    -- this from the render thread with no guard around it: the write is then unread.)
    writeIORef udpLastMsgRef $! BS.take 4 body
    let b0 = BS.index body 0
    case b0 of
      _ | b0 /= 0xFF -> do
        let payload = BS.drop 1 body
        case b0 of
          1  -> handleStartPingCheck cfg payload >> storedTake cfg   -- every few seconds
          11 -> handleLayerData cfg payload
          12 -> handleObjectUpdate cfg payload
          13 -> handleObjectUpdateCompressed cfg payload
          14 -> handleObjectUpdateCached cfg payload
          15 -> handleTerseObjectUpdate cfg payload
          -- THE GHOST-LEAK ROOT (2026-06-10): KillObject is HIGH #16 in the LL
          -- message template (libremetaverse PacketType: ...15 ImprovedTerse,
          -- 16 KillObject, 17 TransferPacket). It was mis-wired as Low #1
          -- (= TestMessage) below, so NO kill was EVER processed live — every
          -- departed object/avatar stayed in the mirror forever (run-13: 25k →
          -- 66,949 objects over 5.5h; long-session FPS decay). The entire kill
          -- pipeline (blocking enqueueKill → consumer removeBatch → engine
          -- cascade-kill) existed but never received input.
          16 -> handleKillObject cfg payload
          19 -> handleAssetUpload cfg (fmap AU.GotConfirmXfer . AU.parseConfirmXfer) payload  -- High #19: ConfirmXferPacket
          18 -> forM_ (ABL.readXferPacket payload) $ \(i, num, bytes) ->   -- High #18: SendXferPacket (only the block list asks for one)
                  blockStep cfg (ABL.BiXfer i num bytes)
          20 -> handleAvatarAnimation cfg payload
          21 -> handleAvatarSitResponse cfg payload  -- High #21 (sit handshake step 2)
          23 -> handleParcelProperties cfg payload
          29 -> handleSoundTrigger cfg payload
          -- ObjectAnimation (pets / rideable animals). Every capture carries it here and NOT on
          -- the event queue (lane-PET-B P0 d73a4def: 48 / 64 / 231 packets, EQG 0); it used to
          -- fall into the `_ -> pure ()` below, so no animesh was ever animated.
          30 -> handleObjectAnimation cfg payload
          31 -> handleGenericStreamingMessage cfg payload
          _  -> noteUnhandled ("high:" ++ show b0) (BS.length payload)  -- unhandled high message ([UDP-UNHANDLED])

      0xFF | BS.length body >= 2 -> do
        let b1 = BS.index body 1
        case b1 of
          0xFF | BS.length body >= 4 -> do
            let lo = (fromIntegral (BS.index body 2) `shiftL` 8)
                   + fromIntegral (BS.index body 3) :: Word16
                payload = BS.drop 4 body
            case lo of
              -- Low #1 is TestMessage, NOT KillObject (which is High #16 —
              -- see the High dispatcher). The old `1 -> handleKillObject`
              -- wiring here meant kills never ran AND any real TestMessage
              -- would have parsed as kill ids and erased random lids (a
              -- latent Mode-B-style silent eraser). Deliberately unhandled.
              --
              -- 2026-06-10 DISPATCH AUDIT vs canonical message_template.msg
              -- (secondlife/viewer master, numbers frozen by the v2.0
              -- preservation rule): TEN receive entries were mis-numbered and
              -- had NEVER fired (their old numbers are messages the sim never
              -- sends a viewer). Corrected here; ObjectPropertiesFamily moved
              -- to the Medium dispatcher (it is Medium #10, not Low #9 =
              -- SimulatorReady).
              -- Dead-session signals (Viewer.SessionDeath). Low #152 DisableSimulator,
              -- #163 KickUser, #253 LogoutReply. Handlers only record; the render
              -- thread's 1 s tick decides.
              152    -> SD.noteDisableSimulator
              163    -> SD.noteDefinitive (kickUserReason payload)
              -- We only send LogoutRequest in sessionCleanup, after the frame
              -- loop has stopped, so a LogoutReply while running is unrequested.
              253    -> SD.noteDefinitive "The grid logged this session out."
              139    -> handleChatFromSimulator cfg payload
              140    -> handleSimStats cfg payload             -- Low #140
              190    -> handleScriptDialog cfg payload       -- Low #190 (was mis-wired 193 = RevokePermissions)
              194    -> handleLoadURL cfg payload            -- Low #194: LoadURL (llLoadURL; offered, never auto-opened)
              195    -> handleScriptTeleport cfg payload     -- Low #195: ScriptTeleportRequest (llMapDestination; offered only)
              148    -> handleRegionHandshake cfg payload
              149    -> putStrLn "[UDP] RegionHandshakeReply (echo?)"
              158    -> handleAvatarAppearance cfg payload
              236    -> handleUUIDNameReply cfg payload
              238    -> handleUUIDGroupNameReply cfg payload  -- Low #238
              250    -> handleAgentMovementComplete cfg payload  -- Low #250 (0x00FA)
              254    -> storedSaveRaw cfg seqNum flags payload >> handleImprovedInstantMessage cfg payload  -- Low #254
              171    -> handleAvatarPropertiesReply cfg payload  -- Low #171
              134    -> handleAlertMessage cfg payload       -- Low #134 (was mis-wired 218 = ParcelDwellRequest)
              135    -> handleAgentAlertMessage cfg payload  -- Low #135 [ALERT-TOAST] (was [UDP-UNHANDLED])
              35     -> handleDirPlacesReply cfg payload      -- Low #35: DirPlacesReply
              36     -> handleDirPeopleReply cfg payload      -- Low #36: DirPeopleReply
              37     -> handleDirEventsReply cfg payload      -- Low #37: DirEventsReply
              38     -> handleDirGroupsReply cfg payload      -- Low #38: DirGroupsReply
              180    -> handleEventInfoReply cfg payload      -- Low #180
              55     -> handleParcelInfoReply cfg payload     -- Low #55: ParcelInfoReply (was mis-wired 233 = CheckParcelAuctions)
              314    -> handleMoneyBalanceReply cfg payload  -- Low #314
              162    -> handlePayPriceReply cfg payload      -- Low #162: PayPriceReply (lane-PAY)
              267    -> handleUpdateCreateInventoryItem cfg payload  -- Low #267 (was mis-wired 284 = RemoveInventoryObjects)
              281    -> handleBulkUpdateInventoryUdp payload       -- Low #281: BulkUpdateInventory (the event queue has its own copy)
              -- Low #406 is MapLayerReply (DIFFERENT format) — was mis-routed
              -- to handleMapBlockReply; deliberately unhandled until a real
              -- MapLayerReply parser exists.
              409    -> handleMapBlockReply cfg payload      -- Low #409: MapBlockReply
              411    -> handleMapItemReply cfg payload       -- Low #411: MapItemReply
              310    -> handleRegionIDAndHandleReply cfg payload  -- Low #310: RegionIDAndHandleReply (Landmarks r2)
              156    -> handleAssetUpload cfg (fmap AU.GotRequestXfer . AU.parseRequestXfer) payload  -- Low #156: RequestXfer
              157    -> do   -- Low #157: AbortXfer. An upload of ours and the account's block list each know their own transfer
                handleAssetUpload cfg (fmap AU.GotAbortXfer . AU.parseAbortXfer) payload
                mapM_ (blockStep cfg . ABL.BiAbort) (ABL.readAbortXfer payload)
              334    -> handleAssetUpload cfg (fmap AU.GotUploadComplete . AU.parseAssetUploadComplete) payload  -- Low #334: AssetUploadComplete
              367    -> handleGroupMembersReply cfg payload  -- Low #367
              389    -> handleAgentGroupDataUpdate cfg payload  -- Low #389
              387    -> handleAgentDataUpdate cfg payload    -- Low #387 (RLV B2: the active group)
              352    -> handleGroupProfileReply cfg payload  -- Low #352
              188    -> handleScriptQuestion cfg payload     -- Low #188 (was mis-wired 345 = EjectGroupMemberRequest)
              372    -> handleGroupRoleDataReply cfg payload -- Low #372 (was mis-wired 371 = GroupRoleDataRequest)
              376    -> handleGroupTitlesReply cfg payload  -- Low #376 (was mis-wired 375 = GroupTitlesRequest)
              59     -> handleGroupNoticesListReply cfg payload  -- Low #59
              321    -> handleGrantUserRights cfg payload       -- Low #321: ChangeUserRights, the sim→viewer rights notification (was mis-wired 373 = GroupRoleMembersRequest; GrantUserRights 320 is the viewer→sim request)
              64     -> handleTeleportLocal cfg payload          -- Low #64: TeleportLocal
              73     -> handleTeleportStart cfg payload         -- Low #73: TeleportStart
              74     -> handleTeleportFailed cfg payload        -- Low #74: TeleportFailed
              69     -> handleTeleportFinish cfg payload        -- Low #69: TeleportFinish (UDPBlackListed, comes via EQG)
              322    -> handleOnlineNotification cfg payload True
              323    -> handleOnlineNotification cfg payload False
              150    -> handleSimulatorViewerTimeMessage cfg payload  -- Low #150
              318    -> forM_ (ABL.readMuteListUpdate payload) $ \(agent, file) ->        -- Low #318: MuteListUpdate
                          blockStep cfg (ABL.BiUpdate agent file)
              319    -> blockStep cfg ABL.BiUseCached                                      -- Low #319: UseCachedMuteList
              261 | ABL.readGenericMethod payload == Just (BS8.pack "emptymutelist") ->               -- Low #261: GenericMessage
                          blockStep cfg ABL.BiEmpty
              0xFFFB -> handlePacketAckMsg payload
              _      -> noteUnhandled ("low:" ++ show lo) (BS.length payload)  -- unhandled low message ([UDP-UNHANDLED])

          _ -> do
            let payload = BS.drop 2 body
            case b1 of
              6  -> handleCoarseLocationUpdate cfg payload
              10 -> handleObjectPropertiesFamily cfg payload  -- Medium #10 (was mis-wired Low 9 = SimulatorReady)
              13 -> handleAttachedSound cfg payload
              14 -> handleAttachedSoundGainChange cfg payload
              15 -> handlePreloadSound cfg payload
              _  -> noteUnhandled ("med:" ++ show b1) (BS.length payload)  -- unhandled medium: rate-limited, not silent ([UDP-UNHANDLED])

      _ -> putStrLn "[UDP] Truncated message ID"

-- ============================================================
-- Message Handlers
-- ============================================================

-- | Indirect-lighting P0: prim-light registry upsert/delete, shared by the
-- full + compressed ObjectUpdate paths.
primLightUpsert :: UdpConfig -> SceneObject -> Maybe PrimLight -> IO ()
primLightUpsert cfg obj mLight = do
  let lid = soLocalID obj
  _ <- atomicModifyIORef' (ucPrimLights cfg) $ \m ->
    case mLight of
      Just pl -> (Map.insert lid pl m, Map.lookup lid m /= Just pl)
      Nothing -> if Map.member lid m
                   then (Map.delete lid m, True)
                   else (m, False)
  pure ()

-- | Handle KillObject (High 16).
-- ObjectData block: variable count of [U32 LE ID].
handleKillObject :: UdpConfig -> ByteString -> IO ()
handleKillObject cfg payload = do
  let len = BS.length payload
  if len < 1
    then pure ()
    else do
      let count = fromIntegral (BS.index payload 0) :: Int
          ids = [ getU32LE payload (1 + i * 4)
                | i <- [0..count-1]
                , 1 + (i+1) * 4 <= len ]
      -- BUG-A5-010: snapshot fullIDs BEFORE removal so we can expire any
      -- corresponding synthetic-attachment cache entry. If the sim kills
      -- localID X (fullID F) and a synth keyed by F still lives in
      -- acSyntheticMap, the synth would outlive the kill and re-inject
      -- as a ghost on the next restoreCached call. Only do the lookup
      -- if an attachment cache is wired — otherwise expireByFullID is a
      -- no-op and the FFI calls are wasted.
      lidCollideNoteKill ids
      mAC <- readIORef (ucAttachCache cfg)
      -- Look up each killed lid ONCE — feeds BOTH the [KillMiss] diagnostic and
      -- the synthetic-cache expiry below. (Was gated on `mAC` to save FFI calls
      -- when no cache is wired; kills are rare — see [KillRx] — so the always-on
      -- lookup is cheap and lets [KillMiss] confirm the post-TP synthetic-detach
      -- failure class live.)
      fids <- mapM (\lid -> do
        synthetic <- scenePartShelterIsSynthetic lid
        if synthetic then pure Nothing else sceneGetObject lid) ids
      -- [KillMiss] (2026-07-05): killed lids with NO resident scene object.
      -- Post-TP a self attachment survives only as a SYNTHETIC snapshot (a
      -- different lid), so the sim's detach KillObject resolves to nothing here
      -- and the synthetic would leak — the exact symptom in
      -- memory/project_attach_detach_synthetic_snapshot_rootcause_2026-07-05.md.
      -- expireDetachedAttachment (InventoryHandler detach path) is what removes
      -- the synthetic proactively; this line just confirms the miss.
      let missIds = [ i | (i, Nothing) <- zip ids fids ]
      unless (null missIds) $ do
        -- Burst-throttle: aggregate the region-departure KillObject storm.
        now <- getMonotonicTime
        (lastT, cnt, tot) <- readIORef killMissBurstRef
        let newBurst = now - lastT > 2.0          -- >2s since last miss = new burst
            cnt' = if newBurst then 1 else cnt + 1
            tot' = (if newBurst then 0 else tot) + length missIds
        writeIORef killMissBurstRef (now, cnt', tot')
        when (cnt' == 1 || cnt' `mod` 10 == 0) $ do
          putStrLn $ "[KillMiss] " ++ show (length missIds) ++ "/" ++ show (length ids)
                   ++ " killed lids not resident (burst msg#" ++ show cnt'
                   ++ " burstMissed=" ++ show tot'
                   ++ " first: " ++ show (take 8 missIds) ++ ")"
          hFlush stdout
      -- [HUDKILL] (2026-08-06, zombie2 forensics). THE discriminator for the
      -- "my HUD vanished and the AO died" class: when a HUD linkset leaves the
      -- scene, this line says whether the SIM told us to remove it.
      --   present  => a genuine server-side detach/kill (HudCache's tombstone
      --               is then correct).
      --   ABSENT while [HUDABSENT]/[HUDCACHE] tombstone fire => WE dropped it
      --               (dedup sweep / synthetic expiry / classifier) and the
      --               tombstone is FALSE — the 2026-08-06 17:37 signature,
      --               where the HUD was provably still attached (it came back
      --               untouched on the 17:44 relog, att=8, ap=32).
      -- Kills are rare ([KillRx]) and HUD kills rarer still, so this is silent
      -- in normal operation and costs one Set-free list walk per kill message.
      do let hudKilledObjs = [ (i, o) | (i, Just o) <- zip ids fids
                                      , isHUDAttachment (csoState o) ]
             hudKilled = map fst hudKilledObjs
         unless (null hudKilled) $ do
           -- HUD-KILL TOMBSTONE (lane B 2026-10-01): hand the killed fullIDs to the render thread, which decides
           -- (Viewer.HudKill rule) whether this was a detach of one of OUR HUD roots. Append only, here.
           tKill <- getMonotonicTime
           hudKillEnqueue (map (csoFullId . snd) hudKilledObjs) tKill
           putStrLn $ "[HUDKILL] sim KillObject hit HUD prim lids=" ++ show hudKilled
                    ++ " (of " ++ show (length ids) ++ " killed) — server-side detach"
           when CH.circuitHealthEnabled $ do
             healthSnapshot <- CH.circuitHealthPeek (ucCircuitHealth cfg)
             putStrLn $ CH.formatHudKillCorrelation healthSnapshot hudKilled
           hFlush stdout
      -- [ObjWatch] kill trace for watched-mesh LIDs (see objWatchArrive).
      do watched <- readIORef objWatchLidsRef
         let killedWatched = [i | i <- ids, Set.member i watched]
         unless (null killedWatched) $ do
           putStrLn $ "[ObjWatch] KILL lids=" ++ show killedWatched
           hFlush stdout
      -- [KillRx] unconditional kill-volume gauge + tombstones (ghost-leak
      -- forensics; see killRxCountRef). First message prints immediately so a
      -- totally-dead kill channel is distinguishable from a quiet one.
      do nowK <- getMonotonicTime
         (m', i') <- atomicModifyIORef' killRxCountRef $ \(m, i) ->
           let r = (m + 1, i + length ids) in (r, r)
         when (m' == 1 || m' `mod` 50 == 0) $ do
           putStrLn $ "[KillRx] msgs=" ++ show m' ++ " ids=" ++ show i'
           hFlush stdout
         atomicModifyIORef' recentKillsRef $ \m ->
           let pruned = Map.filter (\t -> nowK - t < 120) m
           in (foldl' (\acc i -> Map.insert i nowK acc) pruned ids, ())
      -- C2 (2026-06-10): killed lids must leave BOTH re-request maps — a dead
      -- lid kept in the sweep is pure re-request noise, and (worse) the sim can
      -- REUSE the lid for a new object whose unsolicited resend then races our
      -- stale request (the provoked-KillObject × lid-reuse Mode-B signature).
      do atomicModifyIORef' (ucRequestedIDs cfg) $ \s ->
           (foldl' (flip Set.delete) s ids, ())
         atomicModifyIORef' objRequestTimesRef $ \m ->
           (foldl' (flip Map.delete) m ids, ())
         -- CRC probe memory: a killed lid can be reused by the sim for a NEW
         -- object whose first probe CRC could coincidentally match — evict.
         atomicModifyIORef' cachedProbeCrcRef $ \m ->
           (foldl' (flip Map.delete) m ids, ())
         -- Indirect-lighting P0: killed lids leave the prim-light registry
         -- (lid-reuse would otherwise wrongly light the reused object).
         atomicModifyIORef' (ucPrimLights cfg) $ \m ->
           (foldl' (flip Map.delete) m ids, ())
         SAI.forgetParentLIDs ids
      -- C++ scene graph: remove batch
      case ucSceneBuffer cfg of
        Just buf -> enqueueKill buf ids
        Nothing  -> applySceneKill ids
      -- Expire any matching synthetic-cache entries (no-op if none match).
      -- B3: expireByFullID now runs UDP-thread-safe — it only mutates the
      -- Haskell synth-map IORef and ENQUEUES the C++ removal onto the cache's
      -- deferred queue; the render thread drains + fullID-verifies it
      -- (drainExpireQueue). No direct C++-store mutation from this thread.
      case mAC of
        Just ac -> mapM_ (\mObj -> case mObj of
                    Just obj -> void $ expireByFullID ac (LLUUID (csoFullId obj))
                    Nothing  -> pure ()) fids
        Nothing -> pure ()
      cb <- readIORef (ucOnKillObject cfg)
      cb ids

-- | Handle SoundTrigger (High 29).
-- SoundData: SoundID(16) OwnerID(16) ObjectID(16) ParentID(16) Handle(8) Position(12) Gain(4) = 88
handleSoundTrigger :: UdpConfig -> ByteString -> IO ()
handleSoundTrigger cfg payload
  | BS.length payload < 88 = pure ()
  | otherwise = case uuidFromBytes (BS.take 16 payload) of
      Nothing -> pure ()
      Just soundId -> do
        let posX = getF32LE payload 72
            posY = getF32LE payload 76
            posZ = getF32LE payload 80
            gain = getF32LE payload 84
        cb <- readIORef (ucOnSoundTrigger cfg)
        cb soundId posX posY posZ gain

-- | Handle AttachedSound (Medium 13).
-- DataBlock: SoundID(16) ObjectID(16) OwnerID(16) Gain(4) Flags(1) = 53
handleAttachedSound :: UdpConfig -> ByteString -> IO ()
handleAttachedSound cfg payload
  | BS.length payload < 53 = pure ()
  | otherwise = do
      let mSoundId  = uuidFromBytes (BS.take 16 payload)
          mObjectId = uuidFromBytes (BS.take 16 (BS.drop 16 payload))
          gain      = getF32LE payload 48
          flags     = BS.index payload 52
      case mObjectId of
        Nothing -> pure ()
        Just objectId -> do
          -- Update the object's sound fields in the scene graph
          -- C++ scene graph: update sound by fullID
          sceneUpdateSound objectId mSoundId gain flags 20.0
          -- The loop index (Audio.LoopSoundIndex) follows an AttachedSound that starts or stops a loop without an
          -- object update. Only an object the scene holds (the index is keyed by its scene local id).
          lid <- sceneFindByUUID objectId
          when (lid /= 0) $ do
            epoch <- particleEnqueueEpoch
            publishLoopSoundSet epoch lid objectId
              (case mSoundId of { Just sid -> not (isNull sid) && flags .&. 1 /= 0; Nothing -> False })
          -- A LOOPED sound is state: the frame's sound pass reads soSoundUUID + the loop flag
          -- (Audio.SoundCache.updateAttachedSounds) and keeps the worker's loop set in step.
          -- A one-shot (llPlaySound: no loop flag) is an EVENT that scene state cannot show
          -- (a replay of the same sound leaves it unchanged), so it is queued for that pass,
          -- which plays it once at the object's position. Nothing plays twice.
          case mSoundId of
            Just sid | not (isNull sid), flags .&. 1 == 0, gain > 0 ->
              pushAttachedOneShot objectId sid gain
            _ -> pure ()

-- | Handle AttachedSoundGainChange (Medium 14).
-- DataBlock: ObjectID(16) Gain(4) = 20
handleAttachedSoundGainChange :: UdpConfig -> ByteString -> IO ()
handleAttachedSoundGainChange cfg payload
  | BS.length payload < 20 = pure ()
  | otherwise = case uuidFromBytes (BS.take 16 payload) of
      Nothing -> pure ()
      Just objectId -> do
        let gain = getF32LE payload 16
        -- C++ scene graph: update sound gain by fullID
        sceneUpdateSoundGain objectId gain

-- | Handle PreloadSound (Medium 15).
-- DataBlock Variable: count(U8) then per-block ObjectID(16) OwnerID(16) SoundID(16) = 48 each
-- Fire trigger callback with zero gain so the cache can preload.
handlePreloadSound :: UdpConfig -> ByteString -> IO ()
handlePreloadSound cfg payload
  | BS.length payload < 1 = pure ()
  | otherwise = do
      let count = fromIntegral (BS.index payload 0) :: Int
      cb <- readIORef (ucOnSoundTrigger cfg)
      mapM_ (\i -> do
        let off = 1 + i * 48
        when (BS.length payload >= off + 48) $
          case uuidFromBytes (BS.take 16 (BS.drop (off + 32) payload)) of
            Nothing -> pure ()
            Just soundId -> cb soundId 0 0 0 0
        ) [0..count-1]

-- | Handle ObjectPropertiesFamily (Medium 10).
-- ObjectData (message template): RequestFlags(4) ObjectID(16) OwnerID(16) GroupID(16)
--   BaseMask(4) OwnerMask(4) GroupMask(4) EveryoneMask(4) NextOwnerMask(4)
--   OwnershipCost(S32) SaleType(1) SalePrice(S32) Category(4)
--   LastOwnerID(16) Name(Var1) Description(Var1)
-- 09-27b: OwnershipCost was missing from this layout, so SaleType / SalePrice / Name were all read 4 bytes
-- early -- every name carried 3 bytes of LastOwnerID plus its own length byte (seen as Area Search names
-- like 3 replacement chars + 0x17 + "Mesh Hydrangea Bush 1f"), and sale type / price were wrong.
handleObjectPropertiesFamily :: UdpConfig -> ByteString -> IO ()
handleObjectPropertiesFamily cfg payload = do
  let len = BS.length payload
  -- Minimum: 4+16+16+16+4+4+4+4+4+4+1+4+4+16+1+1 = 103 bytes
  if len < 103
    then pure ()
    else do
      let objectId = uuidFromBytes (BS.take 16 (BS.drop 4 payload))
          ownerId = uuidFromBytes (BS.take 16 (BS.drop 20 payload))
          groupId = uuidFromBytes (BS.take 16 (BS.drop 36 payload))
          ownerMask = getU32LE payload 56
          nextOwnerMask = getU32LE payload 68
          saleType = BS.index payload 76
          salePrice = fromIntegral (getS32LE payload 77) :: Int
          -- Name starts at offset 101 (4+16+16+16+4+4+4+4+4+4+1+4+4+16 = 101)
          nameOff = 101
          nameLen = fromIntegral (BS.index payload nameOff) :: Int
          nameStart = nameOff + 1
      if nameStart + nameLen > len
        then pure ()
        else do
          let name = takeWhile (/= '\0') $ utf8Decode (BS.take nameLen (BS.drop nameStart payload))
              descOff = nameStart + nameLen
          desc <- if descOff < len
                  then do
                    let descLen = fromIntegral (BS.index payload descOff) :: Int
                        descStart = descOff + 1
                    if descStart + descLen <= len
                      then return $ takeWhile (/= '\0') $ utf8Decode (BS.take descLen (BS.drop descStart payload))
                      else return ""
                  else return ""
          -- Look up localID from scene graph by ObjectID (fullID)
          case objectId of
            Just oid -> do
              -- H3: ucSceneGraph is empty at steady state (objects live in the
              -- C++ scene via sceneInsert; the TVar is only transiently synced
              -- during TP). The old Map.elems scan therefore always returned
              -- localID 0, so downstream wireObjectProperties never matched ->
              -- right-click/object-info, pay-object, sale-info all broke.
              -- Resolve against the authoritative C++ scene (scene_find_by_uuid
              -- takes a shared_lock -> safe from this recv thread).
              localId <- sceneFindByUUID oid
              let ownerUUID = case ownerId of
                    Just o  -> o
                    Nothing -> nullUUID
                  groupUUID = case groupId of
                    Just g  -> g
                    Nothing -> nullUUID
              cb <- readIORef (ucOnObjectProps cfg)
              cb localId name ownerUUID desc groupUUID ownerMask nextOwnerMask saleType salePrice
            Nothing -> pure ()

-- | Handle MoneyBalanceReply (Low 314).
-- MoneyData: AgentID(16) TransactionID(16) TransactionSuccess(1) MoneyBalance(S32)
--   SquareMetersCredit(S32) SquareMetersCommitted(S32) Description(Var1)
handleMoneyBalanceReply :: UdpConfig -> ByteString -> IO ()
handleMoneyBalanceReply cfg payload = do
  let len = BS.length payload
  -- Minimum: 16+16+1+4+4+4+1 = 46 bytes
  if len < 46
    then pure ()
    else do
      let transOk = BS.index payload 32  -- offset 16+16 = 32
          balance = fromIntegral (getS32LE payload 33) :: Int  -- offset 32+1
          descOff = 45  -- 16+16+1+4+4+4
          descLen = fromIntegral (BS.index payload descOff) :: Int
          desc = if descOff + 1 + descLen <= len
                 then takeWhile (/= '\0') $ utf8Decode (BS.take descLen (BS.drop (descOff + 1) payload))
                 else ""
          credit = if transOk > 0 then 1 else (-1)
      cb <- readIORef (ucOnMoneyBalance cfg)
      cb balance credit desc

-- | Handle PayPriceReply (Low 162): ObjectID(16) DefaultPayPrice(S32) ButtonData(Variable: count U8, PayButton S32 each).
-- Decoded by 'PayPrice.decodePayPriceReply'; a short body is dropped.
handlePayPriceReply :: UdpConfig -> ByteString -> IO ()
handlePayPriceReply cfg payload =
  case PayPrice.decodePayPriceReply payload of
    Nothing -> putStrLn $ "[PAYPRICE] short PayPriceReply dropped (" ++ show (BS.length payload) ++ " bytes)"
    Just pp -> do
      putStrLn $ "[PAYPRICE] reply " ++ uuidToString (PayPrice.ppObjectID pp)
        ++ " default=" ++ show (PayPrice.ppDefault pp) ++ " buttons=" ++ show (PayPrice.ppButtons pp)
      cb <- readIORef (ucOnPayPriceReply cfg)
      cb pp

-- | Handle LoadURL (Low 194, Trusted, Unencoded): a script's llLoadURL. Decoded by 'ScriptPrompts.parseLoadURL'
-- (ObjectName V1, ObjectID, OwnerID, OwnerIsGroup, Message V1, URL V1); a short body is dropped. The callback only
-- shows a prompt: nothing opens until the person clicks Open.
handleLoadURL :: UdpConfig -> ByteString -> IO ()
handleLoadURL cfg payload =
  case ScriptPrompts.parseLoadURL payload of
    Nothing -> putStrLn $ "[LOADURL] short LoadURL dropped (" ++ show (BS.length payload) ++ " bytes)"
    Just m -> do
      putStrLn $ "[LOADURL] from object " ++ uuidToString (ScriptPrompts.luObjectID m)
        ++ " urlChars=" ++ show (T.length (ScriptPrompts.luURL m))
        ++ " openable=" ++ show (ScriptPrompts.loadUrlOpenable (ScriptPrompts.luURL m))
      cb <- readIORef (ucOnLoadURL cfg)
      cb m

-- | Handle ScriptTeleportRequest (Low 195, Trusted, Unencoded): a script's llMapDestination. Decoded by
-- 'ScriptPrompts.parseScriptTeleport' (ObjectName V1, SimName V1, SimPosition, LookAt, optional Options/Flags); a
-- short body is dropped. PIN_SOLE_FORCER(gsScriptTpPrompt): this UDP-thread handler fully evaluates the message (the
-- parser forces it); the callback publishes it and the render thread only reads it. Nothing moves until the person
-- clicks Teleport. An offer that is not usable ('ScriptPrompts.scriptTpGoable': blank region, or a position outside
-- the region box, NaN included) is logged and ignored here: the callback is not called, so no prompt (Envy 12-13).
handleScriptTeleport :: UdpConfig -> ByteString -> IO ()
handleScriptTeleport cfg payload =
  case ScriptPrompts.parseScriptTeleport payload of
    Nothing -> putStrLn $ "[SCRIPTTP] short ScriptTeleportRequest dropped (" ++ show (BS.length payload) ++ " bytes)"
    Just m
      | not (ScriptPrompts.scriptTpGoable m) ->
          putStrLn $ "[SCRIPTTP] ignored: not a usable destination: regionChars="
            ++ show (T.length (T.strip (ScriptPrompts.stSimName m)))
            ++ " pos=" ++ show (ScriptPrompts.stPosX m, ScriptPrompts.stPosY m, ScriptPrompts.stPosZ m)
      | otherwise -> do
          putStrLn $ "[SCRIPTTP] map destination offered: regionChars=" ++ show (T.length (ScriptPrompts.stSimName m))
            ++ " pos=" ++ show (round (ScriptPrompts.stPosX m) :: Int, round (ScriptPrompts.stPosY m) :: Int, round (ScriptPrompts.stPosZ m) :: Int)
            ++ " lookAt=" ++ show (ScriptPrompts.stLookX m, ScriptPrompts.stLookY m, ScriptPrompts.stLookZ m)
            ++ " flags=" ++ show (ScriptPrompts.stFlags m)
          cb <- readIORef (ucOnScriptTeleport cfg)
          cb m

-- | Handle ParcelProperties (High 23).
-- Fixed fields before Bitmap: 83 bytes
--   RequestResult(S32=4) + SequenceID(S32=4) + SnapSelection(BOOL=1) + SelfCount(S32=4)
--   + OtherCount(S32=4) + PublicCount(S32=4) + LocalID(S32=4) + OwnerID(UUID=16)
--   + IsGroupOwned(BOOL=1) + AuctionID(U32=4) + ReservedNewbie(BOOL=1) + ClaimDate(S32=4)
--   + ClaimPrice(S32=4) + RentPrice(S32=4) + AABBMin(Vec3=12) + AABBMax(Vec3=12) = 83
-- Then: Bitmap(Variable 2), 53 fixed bytes, Name(Var1), Desc(Var1), MusicURL(Var1)
handleParcelProperties :: UdpConfig -> ByteString -> IO ()
handleParcelProperties cfg payload = do
  let len = BS.length payload
  -- Note: ParcelProperties is UDPDeprecated on modern sims (sent via EventQueueGet).
  -- This handler still works for older sims that send it via UDP.
  -- Fixed header layout (before bitmap):
  -- 0: RequestResult(S32,4) SequenceID(S32,4) SnapSelection(BOOL,1) SelfCount(S32,4)
  --    OtherCount(S32,4) PublicCount(S32,4) LocalID(S32,4) OwnerID(UUID,16)
  --    IsGroupOwned(BOOL,1) AuctionID(U32,4) ReservedNewbie(BOOL,1)
  --    ClaimDate(S32,4) ClaimPrice(S32,4)
  --    RentPrice(S32,4) AABBMin(Vec3,12) AABBMax(Vec3,12)
  --    = 83 bytes, then Bitmap(Variable2)
  when (len >= 85) $ do
    let localId_ = fromIntegral (getS32LE payload 21) :: Int
        ownerIdStr = case uuidFromBytes (BS.take 16 (BS.drop 25 payload)) of
                       Just uid -> uuidToString uid
                       Nothing  -> ""
        _isGroupOwned = BS.index payload 41 /= 0
        bitmapLen = (fromIntegral (BS.index payload 83) `shiftL` 8)
                  + fromIntegral (BS.index payload 84) :: Int
        afterBitmap = 85 + bitmapLen
        -- After bitmap: MaxPrims(4) TotalPrims(4) OwnerPrims(4) GroupPrims(4) OtherPrims(4)
        -- SelectedPrims(4) ParcelPrimBonus(4) OtherCleanTime(4) ParcelFlags(4)
        -- SalePrice(4) Category(1) GroupID(16) PassPrice(4) PassHours(4) = 53 bytes
        parcelFlagsOff = afterBitmap + 32  -- 8*4 = 32 bytes to get to ParcelFlags
        salePriceOff = afterBitmap + 36
        categoryOff = afterBitmap + 40
        groupIdOff = afterBitmap + 41
        nameOff = afterBitmap + 53
        parcelFlags_ = if parcelFlagsOff + 4 <= len then getU32LE payload parcelFlagsOff else 0
        salePrice_ = if salePriceOff + 4 <= len then fromIntegral (getS32LE payload salePriceOff) :: Int else (-1)
        category_ = if categoryOff < len then fromIntegral (BS.index payload categoryOff) :: Int else 0
        groupIdStr = if groupIdOff + 16 <= len
                     then case uuidFromBytes (BS.take 16 (BS.drop groupIdOff payload)) of
                            Just uid -> uuidToString uid
                            Nothing  -> ""
                     else ""
        -- Compute area from AABB: (maxX-minX) * (maxY-minY)
        aabbMinX = if len >= 63 then getF32LE payload 59 else 0
        aabbMinY = if len >= 67 then getF32LE payload 63 else 0
        aabbMaxX = if len >= 75 then getF32LE payload 71 else 0
        aabbMaxY = if len >= 79 then getF32LE payload 75 else 0
        area_ = round ((aabbMaxX - aabbMinX) * (aabbMaxY - aabbMinY)) :: Int
    when (nameOff < len) $ do
      let nameLen = fromIntegral (BS.index payload nameOff) :: Int
          nameStart = nameOff + 1
      when (nameStart + nameLen <= len) $ do
        let name = takeWhile (/= '\0') $ utf8Decode (BS.take nameLen (BS.drop nameStart payload))
            descOff = nameStart + nameLen
        let (desc, descEnd) = if descOff < len
              then let descLen = fromIntegral (BS.index payload descOff) :: Int
                       descStart = descOff + 1
                   in if descStart + descLen <= len
                      then (takeWhile (/= '\0') $ utf8Decode (BS.take descLen (BS.drop descStart payload)), descStart + descLen)
                      else ("", descOff)
              else ("", descOff)
            -- MusicURL is the next Variable 1 field after Desc
            musicURL = if descEnd < len
              then let muLen = fromIntegral (BS.index payload descEnd) :: Int
                       muStart = descEnd + 1
                   in if muStart + muLen <= len
                      then takeWhile (/= '\0') $ utf8Decode (BS.take muLen (BS.drop muStart payload))
                      else ""
              else ""
        cb <- readIORef (ucOnParcelProps cfg)
        cb localId_ name desc musicURL ownerIdStr groupIdStr area_ parcelFlags_ salePrice_ category_

-- | Handle SimStats (Low 140).
-- Region: RegionX(U32) RegionY(U32) RegionFlags(U32) ObjectCapacity(U32) = 16 bytes
-- Stat: variable block count, each StatID(U32) + StatValue(F32) = 8 bytes
-- StatIDs: 0=TimeDilation, 1=SimFPS, 2=PhysicsFPS, 7=TotalPrim, 8=ActivePrim, 9=ActiveScript
handleSimStats :: UdpConfig -> ByteString -> IO ()
handleSimStats cfg payload = do
  let len = BS.length payload
  -- Region block = 16 bytes, then 1-byte count of Stat blocks
  if len < 17
    then pure ()
    else do
      let statCount = fromIntegral (BS.index payload 16) :: Int
          parseStats off remaining simF physF tdil scripts objects
            | remaining <= 0 = (simF, physF, tdil, scripts, objects)
            | off + 8 > len = (simF, physF, tdil, scripts, objects)
            | otherwise =
                let statId = getU32LE payload off
                    val = getF32LE payload (off + 4)
                in case statId of
                     0 -> parseStats (off+8) (remaining-1) simF physF val scripts objects
                     1 -> parseStats (off+8) (remaining-1) val physF tdil scripts objects
                     2 -> parseStats (off+8) (remaining-1) simF val tdil scripts objects
                     8 -> parseStats (off+8) (remaining-1) simF physF tdil scripts (round val)
                     9 -> parseStats (off+8) (remaining-1) simF physF tdil (round val) objects
                     _ -> parseStats (off+8) (remaining-1) simF physF tdil scripts objects
          (sF, pF, td, sc, ob) = parseStats 17 statCount 0 0 0 0 0
      cb <- readIORef (ucOnSimStats cfg)
      cb sF pF td sc ob

-- | Handle SimulatorViewerTimeMessage (Low #150).
-- Format: UsecSinceStart(U64) SecPerDay(U32) SecPerYear(U32) SunDirection(3xF32) SunPhase(F32) SunAngVelocity(3xF32)
handleSimulatorViewerTimeMessage :: UdpConfig -> ByteString -> IO ()
handleSimulatorViewerTimeMessage cfg payload
  | BS.length payload < 32 = pure ()  -- need at least through SunPhase
  | otherwise = do
      -- TimeInfo: UsecSinceStart(U64@0) SecPerDay(U32@8) SecPerYear(U32@12)
      --           SunDirection(3xF32@16) SunPhase(F32@28) ...
      let usecSinceStart = getU64LE payload 0
          secPerDayU     = getU32LE payload 8
          sunX  = getF32LE payload 16
          sunY  = getF32LE payload 20
          sunZ  = getF32LE payload 24
          phase = getF32LE payload 28
          regionTimeSec = fromIntegral usecSinceStart / 1000000 :: Double
          secPerDay     = fromIntegral secPerDayU :: Float
      cb <- readIORef (ucOnTimeMessage cfg)
      cb (sunX, sunY, sunZ) phase regionTimeSec secPerDay

-- | Handle AvatarPropertiesReply (Low 171).
-- AgentData: AgentID(16) AvatarID(16)
-- PropertiesData: ImageID(16) FLImageID(16) PartnerID(16)
--   AboutText(Var2) FLAboutText(Var1) BornOn(Var1) ProfileURL(Var1)
--   CharterMember(Var1) Flags(U32)
handleAvatarPropertiesReply :: UdpConfig -> ByteString -> IO ()
handleAvatarPropertiesReply cfg payload = do
  let len = BS.length payload
  -- AgentData: AgentID(16) + AvatarID(16) = 32 bytes
  -- PropertiesData starts at offset 32
  if len < 32 + 48 + 2  -- minimum: agent block + 3 UUIDs + var length
    then putStrLn "[UDP] AvatarPropertiesReply too short"
    else do
      let mkUUID off = case uuidFromBytes (BS.take 16 (BS.drop off payload)) of
                          Just u  -> u
                          Nothing -> nullUUID
          avatarId = mkUUID 16
          -- PropertiesData at offset 32
          imageId = mkUUID 32
          flImageId = mkUUID 48   -- kept: profile Save sends it back (ProfileEdit)
          partnerId = mkUUID 64
          -- AboutText is Var2 at offset 80
          aboutLen = if len > 81 then getU16LE payload 80 else 0
          aboutOff = 82
          aboutText = if fromIntegral aboutOff + fromIntegral aboutLen <= len
                      then takeWhile (/= '\0') $ utf8Decode (BS.take (fromIntegral aboutLen) (BS.drop aboutOff payload))
                      else ""
          -- FLAboutText is Var1 after about text
          flOff = aboutOff + fromIntegral aboutLen
          flLen = if flOff < len then fromIntegral (BS.index payload flOff) :: Int else 0
          flText = if flOff + 1 + flLen <= len
                   then takeWhile (/= '\0') $ utf8Decode (BS.take flLen (BS.drop (flOff + 1) payload))
                   else ""
          -- BornOn is Var1 after FL text
          bornOff = flOff + 1 + flLen
          bornLen = if bornOff < len then fromIntegral (BS.index payload bornOff) :: Int else 0
          bornOn = if bornOff + 1 + bornLen <= len
                   then takeWhile (/= '\0') $ utf8Decode (BS.take bornLen (BS.drop (bornOff + 1) payload))
                   else ""
          -- ProfileURL is Var1 after born date
          urlOff = bornOff + 1 + bornLen
          urlLen = if urlOff < len then fromIntegral (BS.index payload urlOff) :: Int else 0
          profileURL = if urlOff + 1 + urlLen <= len
                       then takeWhile (/= '\0') $ utf8Decode (BS.take urlLen (BS.drop (urlOff + 1) payload))
                       else ""
          -- CharterMember is Var1 after profile URL
          charterOff = urlOff + 1 + urlLen
          charterLen = if charterOff < len then fromIntegral (BS.index payload charterOff) :: Int else 0
          -- Flags is U32 after charter member
          flagsOff = charterOff + 1 + charterLen
          flags = if flagsOff + 4 <= len then getU32LE payload flagsOff else 0
      putStrLn $ "[UDP] AvatarPropertiesReply: avatar=" ++ maskAvatarId (uuidToString avatarId) ++ " born=" ++ bornOn ++ " about=" ++ maskFreeText aboutText
      cb <- readIORef (ucOnAvatarProps cfg)
      -- Last argument: the packet held every field to its end. A cut packet reads as empty texts, which a
      -- profile Save would send back over the real ones ([PROFILE-CUT]).
      cb avatarId imageId flImageId partnerId aboutText flText bornOn profileURL flags (flagsOff + 4 <= len)

-- | Handle AlertMessage (Low 134). AlertData: Message (Var1); decode in 'Viewer.AlertMessage'.
handleAlertMessage :: UdpConfig -> ByteString -> IO ()
handleAlertMessage cfg payload =
  case decodeAlertMessage payload of
    Just msg | not (null msg) -> routeAlert cfg "AlertMessage" msg
    _ -> pure ()

-- | Handle AgentAlertMessage (Low 135). AgentData: AgentID(16); AlertData: Modal(BOOL) Message(Var1).
-- [ALERT-TOAST] 2026-12-08: was [UDP-UNHANDLED]. Modal is logged and not acted on: a modal alert shows as
-- the same toast as any other, nothing modal opens (Envy 2026-12-08).
handleAgentAlertMessage :: UdpConfig -> ByteString -> IO ()
handleAgentAlertMessage cfg payload =
  case decodeAgentAlertMessage payload of
    Just (modal, msg) | not (null msg) -> routeAlert cfg ("AgentAlertMessage modal=" ++ show modal) msg
    Just _  -> pure ()
    Nothing -> putStrLn $ "[UDP] AgentAlertMessage too short len=" ++ show (BS.length payload)

-- | Both alerts take one path: stdout, the DJ panel's tap, then wireChat as sourceType 6, which keeps the
-- console + chat-history lines and adds the toast ('Viewer.AlertMessage.alertToast').
routeAlert :: UdpConfig -> String -> String -> IO ()
routeAlert cfg label msg = do
  putStrLn $ "[UDP] " ++ label ++ ": " ++ msg
  -- The DJ panel's parcel music write shows any alert that arrives while it checks.
  noteAlertText msg
  -- Route alerts through chat callback as system messages
  cb <- readIORef (ucOnChat cfg)
  cb "" msg 0 6 nullUUID  -- sourceType 6 = system alert

-- | Get signed 32-bit LE from ByteString at offset.
getS32LE :: ByteString -> Int -> Int32
getS32LE bs off =
  let w = getU32LE bs off
  in fromIntegral w :: Int32

-- | Handle ScriptDialog (Low 190).
-- Data: ObjectID(16) FirstName(Var1) LastName(Var1) ObjectName(Var1) Message(Var2)
--   ChatChannel(S32) ImageID(16)
-- Buttons: variable count of ButtonLabel(Var1)
handleScriptDialog :: UdpConfig -> ByteString -> IO ()
handleScriptDialog cfg payload = do
  let len = BS.length payload
  if len < 17
    then pure ()
    else do
      let objectId = uuidFromBytes (BS.take 16 payload)
          -- Parse FirstName (Var1 at offset 16)
          fnOff = 16
          fnLen = fromIntegral (BS.index payload fnOff) :: Int
          -- Parse LastName (Var1)
          lnOff = fnOff + 1 + fnLen
      if lnOff >= len then pure ()
      else do
        let lnLen = fromIntegral (BS.index payload lnOff) :: Int
            -- Parse ObjectName (Var1)
            onOff = lnOff + 1 + lnLen
        if onOff >= len then pure ()
        else do
          let onLen = fromIntegral (BS.index payload onOff) :: Int
              objName = takeWhile (/= '\0') $ utf8Decode (BS.take onLen (BS.drop (onOff + 1) payload))
              -- Parse Message (Var2)
              msgOff = onOff + 1 + onLen
          if msgOff + 2 > len then pure ()
          else do
            let msgLen = fromIntegral (getU16LE payload msgOff) :: Int
                message = takeWhile (/= '\0') $ utf8Decode (BS.take msgLen (BS.drop (msgOff + 2) payload))
                -- ChatChannel (S32) after message
                chOff = msgOff + 2 + msgLen
            if chOff + 4 > len then pure ()
            else do
              let channel = fromIntegral (getS32LE payload chOff) :: Int
                  -- ImageID (16 bytes) after channel
                  btnOff = chOff + 4 + 16
                  -- Parse Buttons block (variable count)
              if btnOff > len then pure ()
              else do
                let btnCount = if btnOff < len
                               then fromIntegral (BS.index payload btnOff) :: Int
                               else 0
                buttons <- parseButtons payload (btnOff + 1) btnCount
                case objectId of
                  Just oid -> do
                    cb <- readIORef (ucOnScriptDialog cfg)
                    cb oid objName message channel buttons
                  Nothing -> pure ()
  where
    parseButtons _ _ 0 = return []
    parseButtons bs off remaining
      | off >= BS.length bs = return []
      | otherwise = do
          let bLen = fromIntegral (BS.index bs off) :: Int
              label = takeWhile (/= '\0') $ utf8Decode (BS.take bLen (BS.drop (off + 1) bs))
          rest <- parseButtons bs (off + 1 + bLen) (remaining - 1)
          return (label : rest)

-- | Handle RegionHandshake (Low 148).
-- Wire format (post-zerocode) per message_template.msg:3127+:
--   RegionInfo Single:
--     RegionFlags(U32) SimAccess(U8) SimName(Var1)
--     SimOwner(LLUUID=16) IsEstateManager(BOOL=1)
--     WaterHeight(F32) BillableFactor(F32)
--     CacheID(LLUUID=16)
--     TerrainBase0..3(LLUUID=16 ea, 64 bytes, ignored — legacy)
--     TerrainDetail0..3(LLUUID=16 ea, 64 bytes, used by Stage C)
--     TerrainStartHeight{00,01,10,11}(F32, 4x4=16)
--     TerrainHeightRange{00,01,10,11}(F32, 4x4=16)
-- RegionInfo2+3+4 follow but this handler ignores them.
handleRegionHandshake :: UdpConfig -> ByteString -> IO ()
handleRegionHandshake cfg payload = do
  putStrLn "[UDP] === RegionHandshake ==="
  putStrLn "[TP] RegionHandshake received"
  if BS.length payload < 5
    then putStrLn "[UDP]   (payload too short to parse)"
    else do
      let regionFlags = getU32LE payload 0
          simAccess = BS.index payload 4
      writeIORef (ucRegionFlags cfg) regionFlags
      writeIORef (ucSimAccess cfg) simAccess
      putStrLn $ "[UDP]   RegionFlags: 0x" ++ hexU32 regionFlags
      putStrLn $ "[UDP]   SimAccess: " ++ show simAccess
      if BS.length payload > 5
        then do
          let nameLen = fromIntegral (BS.index payload 5) :: Int
          if BS.length payload >= 6 + nameLen
            then do
              -- [SIMNUL] the wire SimName carries its C NUL terminator: strip it once, before the stdout
              -- line too (a NUL in the log makes a plain grep call the whole log binary).
              let simName = filter (/= '\0') (utf8Decode (BS.take nameLen (BS.drop 6 payload)))
                  afterName = 6 + nameLen
              putStrLn $ "[UDP]   SimName: " ++ simName
              writeIORef (ucRegionName cfg) simName
              if BS.length payload >= afterName + 16 + 1 + 4
                then do
                  let wmOff = afterName + 16 + 1
                      waterBits = getU32LE payload wmOff
                      waterHeight = wordToFloat waterBits
                  writeIORef (ucWaterHeight cfg) waterHeight
                  putStrLn $ "[UDP]   WaterHeight: " ++ show waterHeight
                  -- Continue parsing past WaterHeight for Stage C terrain
                  -- authoritative fields. Cumulative offsets relative to
                  -- `afterName` (start of SimOwner):
                  --     0  SimOwner              (16)
                  --    16  IsEstateManager        (1)
                  --    17  WaterHeight  (F32)     (4)
                  --    21  BillableFactor (F32)   (4)
                  --    25  CacheID               (16)
                  --    41  TerrainBase0..3       (64)   legacy, ignored
                  --   105  TerrainDetail0..3     (64)   Stage C C.2
                  --   169  TerrainStartHeight{00,01,10,11} (16)
                  --   185  TerrainHeightRange{00,01,10,11} (16)
                  --   201  RegionInfo Single block end
                  let terrainEnd = afterName + 201
                  if BS.length payload >= terrainEnd
                    then do
                      let detail0Off = afterName + 105
                          detail1Off = afterName + 121
                          detail2Off = afterName + 137
                          detail3Off = afterName + 153
                          td0 = uuidFromBytes16 (BS.drop detail0Off payload)
                          td1 = uuidFromBytes16 (BS.drop detail1Off payload)
                          td2 = uuidFromBytes16 (BS.drop detail2Off payload)
                          td3 = uuidFromBytes16 (BS.drop detail3Off payload)
                          startOff  = afterName + 169
                          sh00 = getF32LE payload startOff
                          sh01 = getF32LE payload (startOff + 4)
                          sh10 = getF32LE payload (startOff + 8)
                          sh11 = getF32LE payload (startOff + 12)
                          rangeOff = afterName + 185
                          hr00 = getF32LE payload rangeOff
                          hr01 = getF32LE payload (rangeOff + 4)
                          hr10 = getF32LE payload (rangeOff + 8)
                          hr11 = getF32LE payload (rangeOff + 12)
                      putStrLn $ "[UDP]   TerrainDetail0: " ++ uuidToString td0
                      putStrLn $ "[UDP]   TerrainDetail1: " ++ uuidToString td1
                      putStrLn $ "[UDP]   TerrainDetail2: " ++ uuidToString td2
                      putStrLn $ "[UDP]   TerrainDetail3: " ++ uuidToString td3
                      putStrLn $ "[UDP]   TerrainStartHeight: "
                              ++ show sh00 ++ "/" ++ show sh01 ++ "/"
                              ++ show sh10 ++ "/" ++ show sh11
                      putStrLn $ "[UDP]   TerrainHeightRange: "
                              ++ show hr00 ++ "/" ++ show hr01 ++ "/"
                              ++ show hr10 ++ "/" ++ show hr11
                      applyHandshakeSplatParams (ucTerrainState cfg)
                        sh00 sh01 sh10 sh11 hr00 hr01 hr10 hr11
                      setPendingTerrainDetails (ucTerrainState cfg)
                        [td0, td1, td2, td3]
                    else putStrLn $ "[UDP]   (too short for Terrain anchors, "
                                 ++ "need " ++ show terrainEnd
                                 ++ " have " ++ show (BS.length payload) ++ ")"
                else putStrLn "[UDP]   (too short for WaterHeight)"
            else putStrLn $ "[UDP]   SimName: (truncated, len=" ++ show nameLen ++ ")"
        else pure ()
      sendRegionHandshakeReply cfg
      putStrLn "[UDP]   RegionHandshakeReply sent"
      -- Send AgentThrottle only on first handshake
      done <- readIORef (ucHandshakeDone cfg)
      if done
        then pure ()
        else do
          sendAgentThrottle cfg
          putStrLn "[UDP]   AgentThrottle sent (Task=2MB/s, Texture=1MB/s)"
          writeIORef (ucHandshakeDone cfg) True

-- | RegionHandshakeReply flags (2026-07-11 delivery-hole ROOT CAUSE).
-- Bit semantics (design-level, per the LL/Firestorm handshake contract):
--   bit0 (0x1) = viewer supports VOCache culling → sim pushes the region's
--                cacheable set as ObjectUpdateCached PROBES and treats kills as
--                authoritative against the viewer's cache;
--   bit1 (0x2) = "my cache file for this region is EMPTY — skip the probe
--                phase, send REAL full updates" (the designed fresh-install path);
--   bit2 (0x4) = supports server-side self appearance.
-- A fresh official viewer sends 7.  We shipped 5 with NO object cache at all —
-- i.e. "I hold a populated cache for this region, probe me" — so the sim
-- probe-announced objects we'd never seen (incl. our own HUD children on
-- relog), cache-culled/killed lids it never full-delivered, and left us at the
-- mercy of the fire-and-forget RequestMultipleObjects repair path (which is a
-- thin CRC-drift fixup, NOT a bulk-delivery channel).
--
-- 2026-07-11 A/B verdict (captures _hudcache_test4/7.nrpcap): under 7 (bit0
-- still set) the sim delivered the linkset but pure-TE changes (llSetColor /
-- llSetAlpha button flips) reached us for only SOME prims — the color-only
-- ones fell into the disabled probe pipeline.  Under **6** (NO cache-culling
-- bit: the sim has no probe machinery for us at all) every click flip arrived
-- as an immediate Full ObjectUpdate at sub-second cadence — Firestorm-parity
-- push delivery for a cache-less viewer.  Default is 6 until we implement a
-- real region object cache (then 5-with-populated-cache is the endgame).
-- OPENGIRL_RHR_FLAGS overrides for A/B (5 reproduces the delivery hole,
-- 7 reproduces the color-only-prim silence).
{-# NOINLINE rhrFlagsOverride #-}
rhrFlagsOverride :: Word32
rhrFlagsOverride = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_RHR_FLAGS"
  pure $ case mv >>= \s -> case reads s of [(n, "")] -> Just n; _ -> Nothing of
    Just n  -> n
    Nothing -> 6   -- cache EMPTY | self-appearance; NO cache-culling bit (pure push)

-- | Send RegionHandshakeReply (Low 149 = 0xFFFF0095).
sendRegionHandshakeReply :: UdpConfig -> IO ()
sendRegionHandshakeReply cfg = do
  seq_ <- nextSeq cfg
  putStrLn $ "[OBJREQ] RegionHandshakeReply flags=" ++ show rhrFlagsOverride
          ++ (if rhrFlagsOverride == 7 then " (cache-empty truth)" else " (OVERRIDE)")
  hFlush stdout
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x95]
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , packU32LE rhrFlagsOverride
        ]
  sendCounted cfg packet
  pure ()

-- | Send AgentThrottle (Low #74 = 0xFFFF004A) to set bandwidth allocation.
sendAgentThrottle :: UdpConfig -> IO ()
sendAgentThrottle cfg = do
  _ <- sendAgentThrottleWith cfg 1.0
  pure ()

-- | AgentThrottle with the Task (object) bucket scaled. @taskMult = 1.0@ reproduces
-- the shipped datagram BYTE FOR BYTE: 2,000,000 is exactly representable in Float and
-- @2000000 * 1.0@ is the same float, so the handshake send is unchanged.
--
-- The multiplier exists only for the DESCRIPTOR-RADIUS PROBE's throttle-re-assert
-- phase (@_SOLICITATION_SCOPE_2026-08-16.md@ ranked discriminator #3: the throttle is
-- sent ONCE at handshake, at :~1400, and never re-asserted as population climbs
-- 0→100). Returns the datagram length so the probe can count QUEUED bytes — under
-- replay 'sendCounted' no-ops, so "sent" would be a lie and "queued" is the truth.
sendAgentThrottleWith :: UdpConfig -> Float -> IO Int
sendAgentThrottleWith cfg taskMult = do
  seq_ <- nextSeq cfg
  let throttles = concatMap packF32
        [ 200000              -- Resend
        , 500000              -- Land
        ,  50000              -- Wind
        ,  50000              -- Cloud
        , 2000000 * taskMult  -- Task (objects — critical, 2MB/s at mult 1)
        , 1000000             -- Texture (1MB/s)
        , 500000              -- Asset
        ]
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x51]  -- Low #81: AgentThrottle (audit fix: was 74 = TeleportFailed)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , packU32LE (ucCircuitCode cfg)
        , packU32LE 0               -- GenCounter
        , [28]                      -- Throttle length (7 x F32 = 28 bytes)
        , throttles
        ]
  sendCounted cfg packet
  pure (BS.length packet)

-- | Handle ObjectUpdate (High 12) — FULL parse.
-- Wire format per message_template.msg:
--   RegionData Single: RegionHandle(U64) + TimeDilation(U16)
--   ObjectData Variable (1-byte count): per-block fields in template order
-- | True when a Path-4 marker extractor or scheduler is wired (oracle modes).
-- Gates the per-object localId→UUID recording below: that map's ONLY reader is
-- the terse-update marker hook (parseTerseBlob), which is itself gated on this
-- same condition. So in normal / perf / production runs (markers off) recording
-- is pure dead allocation (~one uuidToString String + one Map.insert per object
-- on the ObjectUpdate/Compressed hot path). When markers ARE active the behaviour
-- is identical to before.
markerActive :: UdpConfig -> Bool
markerActive cfg =
  case ucMarkerExtractor cfg of
    Just _  -> True
    Nothing -> case ucMarkerScheduler cfg of
                 Just _  -> True
                 Nothing -> False
{-# INLINE markerActive #-}

handleObjectUpdate :: UdpConfig -> ByteString -> IO ()
handleObjectUpdate cfg payload = do
  if BS.length payload < 11
    then putStrLn "[UDP] ObjectUpdate: too short"
    else do
      let regionHandle = getU64LE payload 0
          timeDilation = getU16LE payload 8
          objCount = fromIntegral (BS.index payload 10) :: Int
      when (regionHandle /= 0) $
        writeIORef (ucRegionHandle cfg) regionHandle
      lidCollideSetRegion regionHandle
      parseObjectBlocks cfg (BS.drop 11 payload) objCount 0

-- | Parse consecutive ObjectData blocks from ObjectUpdate.
-- Each block has fixed + variable fields in template order.
-- | [ObjWatch] (2026-06-10 brick-wall): arrival/kill trace for the Mystic Harbor
-- brick-overlay mesh family — the object FLAPS in/out of the scene map across
-- sessions (present in runs 1-5's nearbyAll, absent in run-6 after 25k objects
-- streamed) and we need to know whether the sim sent it, whether we killed it,
-- and what parent/raw-position it carries. Watched by MESH-asset uuid prefix
-- (stable across sessions, unlike LIDs). Throwaway diagnostic, prefix-match
-- cost is 4 bytes per mesh object. Kills resolve via the watched-LID set.
objWatchMeshPrefixes :: [BS.ByteString]
objWatchMeshPrefixes =
  [ BS.pack [0x26, 0x88, 0xfb, 0x6c]   -- 2688fb6c (brick overlay, 5be3efc8/d60eeaa5)
  , BS.pack [0xd0, 0xfd, 0xdf, 0xbc]   -- d0fddfbc-ish guard for the annotation target
  ]

{-# NOINLINE objWatchLidsRef #-}
objWatchLidsRef :: IORef (Set.Set Word32)
objWatchLidsRef = unsafePerformIO (newIORef Set.empty)

-- | RE-REQUEST SWEEP state (2026-06-10): localId → monotonic seconds of the
-- last RequestMultipleObjects that included it. Arrival deletes the entry
-- (and the ucRequestedIDs dedup entry) so the request lifecycle is
-- "requested-and-not-yet-arrived"; entries older than 20s are re-sent.
-- C2 hardening (2026-06-10 attack-plan CRITICAL): lid → (lastRequestTime,
-- attempts). Attempts cap the re-request loop (dead lids previously re-asked
-- every 20s FOREVER — a 20k-100k-lid reliable-packet storm); kills purge
-- entries; TP clears the map; the sweep picks OLDEST-first.
{-# NOINLINE objRequestTimesRef #-}
objRequestTimesRef :: IORef (Map.Map Word32 (Double, Int))
objRequestTimesRef = unsafePerformIO (newIORef Map.empty)

objRequestMaxAttempts :: Int
objRequestMaxAttempts = 4

-- | [TP-WEDGE] witness (2026-08-02): timestamp of the most recent
-- TeleportLocationRequest not yet answered by a TeleportStart. In the wedged
-- session the sim silently ignored 17 consecutive requests — the fingerprint
-- of a session the grid no longer considers present (EQ dead, IMs → email).
-- A request outstanding >10s now warns loudly instead of failing silently.
{-# NOINLINE tpRequestPendingRef #-}
tpRequestPendingRef :: IORef (Maybe UTCTime)
tpRequestPendingRef = unsafePerformIO (newIORef Nothing)

teleportRequestMark :: IO ()
teleportRequestMark = do
  t <- getCurrentTime
  writeIORef tpRequestPendingRef (Just t)

teleportRequestClear :: IO ()
teleportRequestClear = writeIORef tpRequestPendingRef Nothing

-- | ARRIVING BY A TELEPORT (12-23). A teleport and a walk or drive over a border take the same way through
-- 'resetForTeleport'. What belongs to a teleport alone has to ask here: a driver who is told to stand up behind a border
-- would be thrown out of the vehicle. The UDP and event queue threads write it BEFORE they hand the new region to the C++
-- handler (TeleportFinish: its region; CrossedRegion: Nothing), the render thread takes it once the new circuit is open.
-- One note only, where C++ lets a second hand-off wait: one that comes in before the arrival costs the first its flag, no more.
{-# NOINLINE tpFinishRegionRef #-}
tpFinishRegionRef :: IORef (Maybe Word64)
tpFinishRegionRef = unsafePerformIO (newIORef Nothing)

noteHandOff :: Maybe Word64 -> IO ()
noteHandOff = atomicWriteIORef tpFinishRegionRef

-- | Right after 'resetForTeleport', with the region we are in now: did a TeleportFinish bring us here? True once for each.
-- Then the first AgentUpdate to this region says "stand up" (0x00010000), as the Second Life viewer's does
-- (llviewermessage.cpp, process_teleport_finish, "Make sure we're standing"; https://github.com/secondlife/viewer, release
-- 6.6.13, LGPL-2.1, Copyright Linden Research, Inc.; the behaviour, not its code). We said it only to the region we left.
-- The update that carries the flag goes out once: if it is lost, nothing here sends it again. The old heartbeat can't take
-- it: it looks at its socket before it sends, and the new one starts 0.3 s after the new receive loop. PIN_RENDER.
arriveByTeleport :: UdpConfig -> Word64 -> IO Bool
arriveByTeleport cfg region = do
  byTeleport <- atomicModifyIORef' tpFinishRegionRef $ \was ->
    if was == Just region then (Nothing, True) else (was, False)
  when byTeleport $ sendStand cfg
  when byTeleport countTpArrival
  pure byTeleport

-- | How many teleports have ended so far, those inside a region too, walks over a border not. With each the watch over the
-- hover pose begins (Viewer.AnimationState.tpHoverStep, render thread). Counted by the render thread and, for a TeleportLocal, by
-- the UDP and event queue threads.
{-# NOINLINE tpArrivalsRef #-}
tpArrivalsRef :: IORef Int
tpArrivalsRef = unsafePerformIO (newIORef 0)

countTpArrival :: IO ()
countTpArrival = atomicModifyIORef' tpArrivalsRef (\n -> (n + 1, ()))

-- | The animations on the region's last list for us that have a source: an object plays them (one of our attachments, a thing
-- in the world), or we do. What the region started by itself has none. The UDP thread writes the set whole and forced, before
-- the animation state sees the list ('handleAvatarAnimation'); the render thread reads it.
{-# NOINLINE selfAnimSourcedRef #-}
selfAnimSourcedRef :: IORef (Set.Set LLUUID)
selfAnimSourcedRef = unsafePerformIO (newIORef Set.empty)

noteOwnAnimSources :: [(LLUUID, LLUUID)] -> IO ()
noteOwnAnimSources animSrcs =
  atomicWriteIORef selfAnimSourcedRef $! Set.fromList [ anim | (anim, source) <- animSrcs, source /= nullUUID ]

-- | [TP-NOREPLY] (lane-VIDEO 2026-12-13; owner log 12-13: after a dropped region crossing 14 teleport
-- requests got no answer and nothing on screen said why; the [TP-WEDGE] line went to the console only).
-- The net's one rule, pure: a request still unanswered 'tpNoReplySecs' or more after it was sent =
-- Just the whole seconds (the caller shows the plain-words notice once and clears the mark).
-- Answers that clear the mark: TeleportStart / TeleportFailed / TeleportFinish / TeleportLocal (UDP),
-- and the EQG TeleportFinish / TeleportLocal / TeleportFailed callbacks.
tpNoReplySecs :: Int
tpNoReplySecs = 10

-- | The notice the user sees (Envy's words, 12-13).
tpNoReplyNotice :: String
tpNoReplyNotice = "Lost contact with this region - please relog"

tpNoReplyDue :: Maybe UTCTime -> UTCTime -> Maybe Int
tpNoReplyDue Nothing _ = Nothing
tpNoReplyDue (Just t0) now =
  let s = floor (realToFrac (diffUTCTime now t0) :: Double) :: Int
  in if s >= tpNoReplySecs then Just s else Nothing

-- | When the unanswered teleport request was sent; Nothing = none outstanding.
teleportRequestPendingSince :: IO (Maybe UTCTime)
teleportRequestPendingSince = readIORef tpRequestPendingRef

-- | Seconds the current TP request has gone unanswered; Nothing if none pending.
teleportRequestStalledSecs :: IO (Maybe Int)
teleportRequestStalledSecs = do
  m <- readIORef tpRequestPendingRef
  case m of
    Nothing -> pure Nothing
    Just t0 -> do
      now <- getCurrentTime
      pure (Just (round (diffUTCTime now t0)))

-- | ObjectUpdate SHORT-TAIL tolerance ('parseOneObjectBlockTol'). Default ON; OPENGIRL_OU_SHORTTAIL=0 refuses
-- short tails again (the pre-2026-09-27 behaviour).
{-# NOINLINE ouShortTailEnabled #-}
ouShortTailEnabled :: Bool
ouShortTailEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_OU_SHORTTAIL"

-- | Accepted short tails: (count, available-bytes histogram, changed since the last [OU-SHORTTAIL] line).
{-# NOINLINE ouShortTailRef #-}
ouShortTailRef :: IORef (Int, Map.Map Int Int, Bool)
ouShortTailRef = unsafePerformIO (newIORef (0, Map.empty, False))

{-# NOINLINE ouShortTailLastPrintRef #-}
ouShortTailLastPrintRef :: IORef (Maybe UTCTime)
ouShortTailLastPrintRef = unsafePerformIO (newIORef Nothing)

ouShortTailNote :: Int -> IO ()
ouShortTailNote avail =
  atomicModifyIORef' ouShortTailRef (\(n, h, _) -> ((n + 1, Map.insertWith (+) avail 1 h, True), ()))

-- | Called once per received packet (receive loop): prints the running [OU-SHORTTAIL] line at most every
-- 10 s and only when it changed -- never per packet.
ouShortTailReport :: UTCTime -> IO ()
ouShortTailReport now = do
  (_, _, dirty) <- readIORef ouShortTailRef
  when dirty $ do
    lastP <- readIORef ouShortTailLastPrintRef
    when (maybe True (\t -> diffUTCTime now t >= 10) lastP) $ do
      writeIORef ouShortTailLastPrintRef (Just now)
      (n, h) <- atomicModifyIORef' ouShortTailRef (\(n', h', _) -> ((n', h', False), (n', h')))
      putStrLn $ "[OU-SHORTTAIL] n=" ++ show n ++ " avail="
              ++ foldr (\(a, c) s -> show a ++ "x" ++ show c ++ (if null s then "" else "," ++ s)) "" (Map.toDescList h)
              ++ " (packet-final ObjectData blocks accepted with an all-zero fixed tail < 66 B;"
              ++ " absent bytes = 0; OPENGIRL_OU_SHORTTAIL=0 refuses them)"
      hFlush stdout

-- | Exit-time FINAL [OU-SHORTTAIL] line (lane C follow-up, 09-27): the running line prints at most every 10 s
-- and only when it changed, so a session could end with its last count unprinted. Always printed once at
-- shutdown, n=0 included, so a run log states the total either way.
ouShortTailFinal :: IO ()
ouShortTailFinal = do
  (n, h, _) <- readIORef ouShortTailRef
  putStrLn $ "[OU-SHORTTAIL] FINAL n=" ++ show n ++ " avail="
          ++ (if Map.null h then "-" else foldr (\(a, c) s -> show a ++ "x" ++ show c ++ (if null s then "" else "," ++ s)) "" (Map.toDescList h))
          ++ " enabled=" ++ show ouShortTailEnabled
  hFlush stdout

-- | Terse-borne TextureEntry apply (2026-07-11 HUD headline fix). Default ON;
-- OPENGIRL_TERSE_TE=0 kill-switch for A/B (a terse TE that misparses would
-- corrupt an object's faces, so a fast revert lever earns its keep).
{-# NOINLINE terseTeEnabled #-}
terseTeEnabled :: Bool
terseTeEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_TERSE_TE"

-- | OPENGIRL_TERSE_TE_DIAG=1: print raw terse TE bytes next to the parsed
-- face-0 (tex + colour), first 40, to verify parse alignment on the wire.
{-# NOINLINE terseTeDiag #-}
terseTeDiag :: Bool
terseTeDiag = unsafePerformIO $ (== Just "1") <$> lookupEnv "OPENGIRL_TERSE_TE_DIAG"

{-# NOINLINE terseTeDiagCountRef #-}
terseTeDiagCountRef :: IORef Int
terseTeDiagCountRef = unsafePerformIO (newIORef 0)

-- | Re-request sweep: DEFAULT-ON (2026-06-17). The 20s sweep was the mechanism
-- that achieved teleport object-loading parity (2019d6a3) — Firestorm's
-- continuous requestCacheMisses drain. It was gated OFF on 2026-06-10 because,
-- once KillObject went live (95e50944 + cascade adec5455), re-requesting a
-- sim-rotated-out lid drew a KillObject reply that ERASED in-flight content
-- (froze regions). It is now KILL-AWARE: the sweep excludes lids tombstoned in
-- recentKillsRef (see the sweep site), so the friendly-fire path is closed and
-- the parity mechanism is safe to ship default-on.
--
-- OPENGIRL_OBJ_REREQ is now an OPT-OUT kill-switch: set it to "0" to disable
-- the sweep. Any other value (or unset) leaves it ON.
{-# NOINLINE objReReqEnabled #-}
objReReqEnabled :: Bool
objReReqEnabled = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_OBJ_REREQ"
  pure $! mv /= Just "0"

-- | GHOST-LEAK FORENSICS (2026-06-10, run-22 confirmed objRaw 24.8k→33.0k in
-- 30 min WITH cascade-kill live). Three counters-only probes, no behavior
-- change:
--   [KillRx]  cumulative KillObject messages/ids — proves kills arrive at all
--   [Rezz]    insert whose lid was killed <120s ago — the kill-then-arrive
--             resurrect race (in-flight ObjectUpdate reply lands after the
--             kill; no future kill ever comes → permanent ghost). Some hits
--             are legitimate sim lid-reuse; pcode/parent detail disambiguates.
{-# NOINLINE killRxCountRef #-}
killRxCountRef :: IORef (Int, Int)   -- (messages, ids)
killRxCountRef = unsafePerformIO (newIORef (0, 0))

-- [KillMiss] burst throttle (2026-07-05): region departure sends a storm of
-- KillObject messages, each previously logging its own "255/255 not resident"
-- line (60+ spam lines). Aggregate per burst: (lastMissTime, burstMsgCount,
-- burstMissedTotal). A >2s gap since the last miss starts a fresh burst. Print
-- only the FIRST miss-message of a burst OR every 10th, carrying the running
-- burst totals so total-miss visibility is preserved while the spam is cut.
{-# NOINLINE killMissBurstRef #-}
killMissBurstRef :: IORef (Double, Int, Int)   -- (lastMissTime, burstMsgs, burstMissed)
killMissBurstRef = unsafePerformIO (newIORef (0, 0, 0))

{-# NOINLINE recentKillsRef #-}
recentKillsRef :: IORef (Map.Map Word32 Double)   -- lid → kill time (TTL 120s)
recentKillsRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE rezzCountRef #-}
rezzCountRef :: IORef Int
rezzCountRef = unsafePerformIO (newIORef 0)

{-# NOINLINE attachItemFullIdRef #-}
-- | Inventory-item UUID → rezzed-object fullID bridge, sniffed from each
-- ObjectUpdate's "AttachItemID" NameValue. This is the ONLY link between what a
-- detach knows (the inventory item id, sent in DetachAttachmentIntoInv) and what
-- the synthetic-attachment caches are keyed by (the object fullID). It is a
-- module-global that PERSISTS across TP (deliberately NOT cleared in
-- resetForTeleport) so a post-TP detach — whose object survives only as a
-- synthetic snapshot — can still resolve item→object and expire the synthetic
-- (see expireDetachedAttachment). Only genuine attachments populate it
-- (non-attachment ObjectUpdates carry no AttachItemID). Bounded by
-- 'attachBridgeTakes'. Written on the UDP recv thread, read on the render thread —
-- all mutations are atomic.
attachItemFullIdRef :: IORef (Map.Map LLUUID LLUUID)
attachItemFullIdRef = unsafePerformIO (newIORef Map.empty)

-- | Last CRC we ACTED ON per lid from ObjectUpdateCached probes. A later probe
-- with a different CRC = the object CHANGED server-side (llSetColor/llSetTexture
-- bump the CRC) and must be re-requested even if the lid sits in the in-flight
-- dedup. Evicted on kill; cleared at TP with the dedup set. (2026-07-11
-- frozen-HUD-colors fix — the [HUD-TE] oracle showed records frozen session-long
-- while the script kept responding.)
{-# NOINLINE cachedProbeCrcRef #-}
cachedProbeCrcRef :: IORef (Map.Map Word32 Word32)
cachedProbeCrcRef = unsafePerformIO (newIORef Map.empty)

-- | Soft bound on the item→object bridge (worst case ~ attachments × avatars
-- seen this session). Known items always update; brand-new keys past the
-- cap are dropped, except our own (see 'attachBridgeTakes').
attachBridgeCap :: Int
attachBridgeCap = 8192

-- | Does the bridge take a new item? Up to the cap everybody's. Past it only our own: Detach, Wear and the locks ask
-- about those alone, and a crowd must not keep them out. While our avatar is not in the scene (local id 0), a thing
-- may be ours. Arguments: size of the bridge, our avatar's local id, the local id of the one who wears the thing.
attachBridgeTakes :: Int -> Word32 -> Word32 -> Bool
attachBridgeTakes size ourLid wearerLid = size < attachBridgeCap || ourLid == 0 || wearerLid == ourLid

-- | Reverse bridge lookup: the inventory item id whose worn object ROOT has
-- this fullID. Linear scan — the bridge is ≤ 'attachBridgeCap' and this runs
-- only on a HUD context-menu Detach click. Callers must pass the root's fullID:
-- a child prim has no AttachItemID, or the item of an earlier life, when it was
-- worn alone (26 of the 1,294 objects with an item in a recorded club).
lookupAttachItemByObject :: LLUUID -> IO (Maybe LLUUID)
lookupAttachItemByObject objId = do
  bridge <- readIORef attachItemFullIdRef
  case [ iid | (iid, obj) <- Map.toList bridge, obj == objId ] of
    (iid:_) -> pure (Just iid)
    []      -> pure Nothing

-- | Forward bridge lookup: the worn object ROOT fullID of this inventory item
-- (RLV B1 lock checks: which object a take-off would detach).
{-# INLINE lookupAttachObjectByItem #-}
lookupAttachObjectByItem :: LLUUID -> IO (Maybe LLUUID)
lookupAttachObjectByItem itemId = Map.lookup itemId <$> readIORef attachItemFullIdRef

-- | Does a real object of this inventory item hang in the scene now? The bridge alone does not say so: it keeps an item
-- whose object left without us (a script, the server, another viewer). A copy kept over a teleport does not count, nor
-- does a part of another thing that still carries this item from an earlier life.
wornObjectHere :: LLUUID -> IO Bool
wornObjectHere itemId = lookupAttachObjectByItem itemId >>= \known -> case known of
  Nothing  -> pure False
  Just obj -> do
    lid <- sceneFindByUUID obj
    if lid == 0 then pure False else (\copy part -> not (copy || part)) <$> scenePartShelterIsSynthetic lid <*> partOfThing lid

-- | Does this object hang on a thing, not on a person?
partOfThing :: Word32 -> IO Bool
partOfThing lid = do
  above <- maybe 0 csoParentId <$> sceneGetObject lid
  if above == 0 then pure False else maybe False ((/= 47) . csoPCode) <$> sceneGetObject above

-- | Record an item→object mapping (UDP recv thread; atomic — the render-thread
-- reader in 'expireDetachedAttachment' may run concurrently). Logs the first
-- capture + every 25th ([BRIDGE] line) — the eyes-fail diagnosis visibility:
-- a session whose bridge NEVER logs a capture explains every silent detach
-- miss (recordAttachItem never firing = the AttachItemID parse/route problem).
--
-- Both ids are COPIED before the store: the caller's objFullId is
-- @uuidFromBytes (BS.take 16 ...)@ over the ObjectUpdate packet, i.e. a slice
-- that shares the whole packet buffer, and this map lives all session (it
-- survives TP; up to 'attachBridgeCap' entries). A stored slice would keep its
-- source packet alive for the rest of the session; a copy holds 16 bytes. The
-- item id is fresh today, but is copied too so a future caller that passes a
-- slice cannot bring the retention back.
--
-- @wearerLid@ = the object's parent: the avatar that wears it.
recordAttachItem :: UdpConfig -> Word32 -> LLUUID -> LLUUID -> IO ()
recordAttachItem cfg wearerLid itemId0 objFullId0 = do
  let ownUUID (LLUUID b) = LLUUID (BS.copy b)
      !itemId    = ownUUID itemId0
      !objFullId = ownUUID objFullId0
  size <- Map.size <$> readIORef attachItemFullIdRef
  ourLid <- if size < attachBridgeCap then pure 0 else sceneFindByUUID (ucAgentId cfg)
  isNew <- atomicModifyIORef' attachItemFullIdRef $ \m ->
    if Map.member itemId m
      then (Map.insert itemId objFullId m, False)
      else if attachBridgeTakes size ourLid wearerLid
        -- One item for one object: a thing that was dropped and attached again from the ground is a new item, its old
        -- one is gone. Only a new row walks through the list.
        then (Map.insert itemId objFullId (Map.filter (/= objFullId) m), True)
        else (m, False)
  when isNew $ do
    n <- atomicModifyIORef' bridgeCaptureCountRef (\c -> (c + 1, c + 1))
    when (n == 1 || n `mod` 25 == 0) $ do
      sz <- Map.size <$> readIORef attachItemFullIdRef
      putStrLn $ "[BRIDGE] capture #" ++ show n
              ++ " item=" ++ take 8 (uuidToString itemId)
              ++ " obj=" ++ take 8 (uuidToString objFullId)
              ++ " size=" ++ show sz
      hFlush stdout

{-# NOINLINE bridgeCaptureCountRef #-}
bridgeCaptureCountRef :: IORef Int
bridgeCaptureCountRef = unsafePerformIO (newIORef 0)

-- | Extract the "AttachItemID" value from an ObjectUpdate NameValue blob. The
-- blob is newline-separated "Name TYPE CLASS SENDTO [=] Value" lines; the
-- attachment item id is the first UUID-shaped token on the AttachItemID line.
-- Returns Nothing for non-attachments (no such line) or an unparseable/null id.
-- The text of a full ObjectUpdate ends with a zero byte. It is cut off here: with it, the id at the end of the last
-- line was a word of 37 characters and no id, so the viewer did not know the item of any worn thing.
parseAttachItemID :: ByteString -> Maybe LLUUID
parseAttachItemID wholeBlob
  | BS.null blob = Nothing
  | otherwise = scanLines 0
  where
    !blob = BS.takeWhile (/= 0) wholeBlob
    !blobLength = BS.length blob

    scanLines !lineStart
      | lineStart >= blobLength = Nothing
      | otherwise =
          let !lineEnd = findLineEnd lineStart
              !nextLine = if lineEnd < blobLength then lineEnd + 1 else blobLength
              !firstStart = skipSpaces lineStart lineEnd
              !firstEnd = findTokenEnd firstStart lineEnd
          in if tokenEquals attachItemIDToken firstStart firstEnd
               then case scanUUIDTokens firstStart lineEnd of
                      Just uuid -> Just uuid
                      Nothing -> scanLines nextLine
               else scanLines nextLine

    findLineEnd !offset
      | offset >= blobLength = blobLength
      | BSU.unsafeIndex blob offset == 0x0A = offset
      | otherwise = findLineEnd (offset + 1)

    skipSpaces !offset !end
      | offset < end && isSpaceByte (BSU.unsafeIndex blob offset) = skipSpaces (offset + 1) end
      | otherwise = offset

    findTokenEnd !offset !end
      | offset < end && not (isSpaceByte (BSU.unsafeIndex blob offset)) =
          findTokenEnd (offset + 1) end
      | otherwise = offset

    tokenEquals expected !start !end
      | end - start /= BS.length expected = False
      | otherwise = go 0
      where
        go !i
          | i >= BS.length expected = True
          | BSU.unsafeIndex blob (start + i) /= BSU.unsafeIndex expected i = False
          | otherwise = go (i + 1)

    scanUUIDTokens !offset !lineEnd =
      let !tokenStart = skipSpaces offset lineEnd
      in if tokenStart >= lineEnd
           then Nothing
           else
             let !tokenEnd = findTokenEnd tokenStart lineEnd
             in case parseUUIDToken tokenStart tokenEnd of
                  Just uuid -> Just uuid
                  Nothing -> scanUUIDTokens tokenEnd lineEnd

    parseUUIDToken !start !end
      | tokenLength /= 35 && tokenLength /= 36 = Nothing
      | validateUUID start tokenLength 0 0 False = Just (LLUUID (createUUID start tokenLength))
      | otherwise = Nothing
      where
        !tokenLength = end - start

    validateUUID :: Int -> Int -> Int -> Int -> Bool -> Bool
    validateUUID !start !tokenLength !charOffset !byteIndex !anyNonZero
      | byteIndex >= 16 = anyNonZero
      | skippedUUIDPosition tokenLength charOffset =
          validateUUID start tokenLength (charOffset + 1) byteIndex anyNonZero
      | charOffset + 1 >= tokenLength = False
      | hi < 0 || lo < 0 = False
      | otherwise = validateUUID start tokenLength (charOffset + 2) (byteIndex + 1)
          (anyNonZero || byte /= 0)
      where
        hi = uuidHexNibbleValue (BSU.unsafeIndex blob (start + charOffset))
        lo = uuidHexNibbleValue (BSU.unsafeIndex blob (start + charOffset + 1))
        byte = (hi `shiftL` 4) .|. lo

    createUUID !start !tokenLength = BSI.unsafeCreate 16 $ \dst -> fill dst 0 0
      where
        fill !dst !charOffset !byteIndex
          | byteIndex >= 16 = pure ()
          | skippedUUIDPosition tokenLength charOffset = fill dst (charOffset + 1) byteIndex
          | otherwise = do
              let !hi = uuidHexNibbleValue (BSU.unsafeIndex blob (start + charOffset))
                  !lo = uuidHexNibbleValue (BSU.unsafeIndex blob (start + charOffset + 1))
                  !byte = (hi `shiftL` 4) .|. lo
              pokeByteOff dst byteIndex (fromIntegral byte :: Word8)
              fill dst (charOffset + 2) (byteIndex + 1)

-- | String/list reference implementation retained as the test oracle.
parseAttachItemIDSpec :: ByteString -> Maybe LLUUID
parseAttachItemIDSpec wholeBlob
  | BS.null blob = Nothing
  | otherwise = firstJust
      [ firstUUID (words l)
      | l <- lines (BS8.unpack blob)
      , case words l of { (w:_) -> w == "AttachItemID"; _ -> False } ]
  where
    blob = BS.takeWhile (/= 0) wholeBlob
    firstUUID []     = Nothing
    firstUUID (w:ws) = case uuidFromString w of
                         Just u | not (isNull u) -> Just u
                         _                        -> firstUUID ws
    firstJust []            = Nothing
    firstJust (Just x : _)  = Just x
    firstJust (Nothing : xs) = firstJust xs

{-# NOINLINE attachItemIDToken #-}
attachItemIDToken :: ByteString
attachItemIDToken = BS8.pack "AttachItemID"

isSpaceByte :: Word8 -> Bool
isSpaceByte = isSpace . chr . fromIntegral

skippedUUIDPosition :: Int -> Int -> Bool
skippedUUIDPosition tokenLength offset
  | tokenLength == 36 = offset == 8 || offset == 13 || offset == 18 || offset == 23
  | otherwise = offset == 8 || offset == 13 || offset == 18

uuidHexNibbleValue :: Word8 -> Int
uuidHexNibbleValue byte
  | byte >= 0x30 && byte <= 0x39 = fromIntegral (byte - 0x30)
  | byte >= 0x41 && byte <= 0x46 = fromIntegral (byte - 0x41 + 10)
  | byte >= 0x61 && byte <= 0x66 = fromIntegral (byte - 0x61 + 10)
  | otherwise = -1

-- | Proactively expire the synthetic snapshot of a just-detached attachment.
-- Called from the InventoryHandler detach path (runs on the render/frame thread).
--
-- WHY: post-TP a worn attachment can exist ONLY as a synthetic (shelter- or
-- attach-cache-injected) whose real localId is not resident, so the KillObject
-- the sim sends on detach can't be resolved (see the [KillMiss] path in
-- handleKillObject) and the synthetic stays visible forever. We bridge
-- item→object via the AttachItemID captured at ObjectUpdate parse time
-- ('attachItemFullIdRef'), then remove the synthetic.
--
-- SAFETY:
--  * Idempotent + a no-op for unknown items (resident/real attachments are left
--    to the normal sim KillObject path — never touched here).
--  * Only SYNTHETIC-range localIds (>= 0xFFE00000) are proactively killed, so a
--    REAL resident attachment (the working pre-TP detach path) is never removed
--    by us. expireByFullID likewise only matches entries in acSyntheticMap.
--  * Thread-safe: mirrors handleKillObject — expireByFullID enqueues the C++
--    removal onto acExpireQueueRef (drained + fullID-verified on the render
--    thread), enqueueKill appends to the SceneBuffer (drained on the render
--    thread). No direct cross-thread C++-store mutation.
expireDetachedAttachment :: UdpConfig -> LLUUID -> IO ()
expireDetachedAttachment cfg itemId = do
  bridge <- readIORef attachItemFullIdRef
  case Map.lookup itemId bridge of
    Nothing -> do
      -- Bridge MISS: resident objects are handled by the sim KillObject path,
      -- but a post-TP SYNTHETIC detach silently fails here — log it (the
      -- 2026-07-05 boots eyes-fail was invisible because this branch was silent).
      putStrLn $ "[DetachExpire] MISS item=" ++ take 8 (uuidToString itemId)
              ++ " bridgeSize=" ++ show (Map.size bridge)
      hFlush stdout
    Just objFullId -> do
      -- 1. AvatarAttachmentCache synthetic (Haskell map + deferred C++ removal).
      mAC <- readIORef (ucAttachCache cfg)
      acMatched <- case mAC of
        Just ac -> expireByFullID ac objFullId
        Nothing -> pure False
      -- Native and cache copies share UUID/epoch-scoped deferred expiry above.
      -- Never enqueue a naked LocalID: it may belong to a real arrival by drain.
      lid <- sceneFindByUUID objFullId
      isSynth <- scenePartShelterIsSynthetic lid
      -- A real object keeps its row until it has left the scene: if the message got lost, a second click still finds
      -- the item.
      when (lid == 0 || isSynth) $ atomicModifyIORef' attachItemFullIdRef (\m -> (Map.delete itemId m, ()))
      putStrLn $ "[DetachExpire] item=" ++ take 8 (uuidToString itemId)
               ++ " obj=" ++ take 8 (uuidToString objFullId)
               ++ " acMatched=" ++ show acMatched
               ++ " synLid=" ++ (if isSynth then show lid else "none")
      hFlush stdout

-- | Arrival bookkeeping for the re-request sweep: the object made it into the
-- pipeline, so clear its requested-state (a FUTURE ObjectUpdateCached for it
-- will re-request — correct, since our only "object cache" is the live scene
-- mirror, and this doubles as a recovery channel for mirror-erased objects).
objRequestArrived :: UdpConfig -> SceneObject -> IO ()
objRequestArrived cfg obj = do
  let lid = soLocalID obj
  atomicModifyIORef' (ucRequestedIDs cfg) (\s -> (Set.delete lid s, ()))
  mEntry <- atomicModifyIORef' objRequestTimesRef
              (\m -> (Map.delete lid m, Map.lookup lid m))
  -- [OBJREQ-HIT] request→arrival correlation (2026-07-11 delivery-hole trace):
  -- proves whether RequestMultipleObjects replies EVER come and how late.
  case mEntry of
    Nothing -> pure ()
    Just (t0, att) -> do
      nowT <- getMonotonicTime
      putStrLn $ "[OBJREQ-HIT] lid=" ++ show lid
              ++ " after=" ++ show (fromIntegral (round ((nowT - t0) * 10) :: Int) / 10 :: Double)
              ++ "s att=" ++ show att
              ++ " parent=" ++ show (soParentID obj)
              ++ " state=" ++ show (soState obj)
      hFlush stdout
  -- [Rezz] resurrect-after-kill detector (counter only; see recentKillsRef).
  tombs <- readIORef recentKillsRef
  case Map.lookup lid tombs of
    Nothing -> pure ()
    Just _  -> do
      n <- atomicModifyIORef' rezzCountRef (\c -> let c' = c + 1 in (c', c'))
      when (n <= 20 || n `mod` 100 == 0) $ do
        putStrLn $ "[Rezz] insert-after-kill lid=" ++ show lid
                ++ " pcode=" ++ show (soPCode obj)
                ++ " parent=" ++ show (soParentID obj)
                ++ " mesh=" ++ (case soMeshID obj of
                                  Just m  -> take 8 (uuidToString m)
                                  Nothing -> "NONE")
                ++ " total=" ++ show n
        hFlush stdout

-- | Self-avatar head-after-TP regression, Cause B (investigation aa2b32fbb /
-- task #9): when the shelter FAILS to capture the self pre-TP (~5-in-6 TPs, the
-- documented "[SHELTER] avatar body not found in scene"), tryShelterMerge returns
-- the incoming self body UNCHANGED — i.e. the body's TextureEntry still carries
-- baked-sentinel UUIDs (or null) at the baked TE indices. The self head resolves
-- its texture from the self body's soTextureIDs at those indices (DrawLoop
-- resolveBakedTexFromAvatar), so the head renders MISSING until a fragile +3s
-- ucBakedTexCacheRef reapply lands — which races the slow dense-region body
-- ObjectUpdate and often misses. AvatarAppearance (which carries the real baked
-- UUIDs) is only sent at login, NOT on TP.
--
-- Fix (investigation option a — eliminate the +3s race): UNCONDITIONALLY overlay
-- the login-cached baked UUIDs (ucBakedTexCacheRef) onto the incoming self body's
-- soTextureIDs at the baked TE indices, AT INSERT TIME, BEFORE the scene insert.
--
-- GUARDS:
--   * Only the SELF body (soFullID == ucAgentId && soPCode == 47).
--   * Only when ucBakedTexCacheRef is non-empty (login appearance known).
--   * Only overlay a slot that is currently a SENTINEL or NULL — never clobber a
--     real UUID the server actually sent (e.g. a successful shelter merge already
--     supplied the real bakes; this is then a no-op).
--   * Only overlay from a cache slot that holds a real (non-null, non-sentinel)
--     UUID.
--
-- Cause-A integration: after overlaying, publish the resulting baked UUID set to
-- the texture cache (setSelfBakedTextures) so they take the full-MIP exemption
-- immediately (same as the AvatarAppearance path). The existing +3s reapply in
-- OpenGirl.hs is kept as a harmless backstop.
overlaySelfBakedTextures :: UdpConfig -> SceneObject -> IO SceneObject
overlaySelfBakedTextures cfg obj
  | soFullID obj /= ucAgentId cfg || soPCode obj /= 47 = pure obj
  | otherwise = do
      cached <- readIORef (ucBakedTexCacheRef cfg)
      if null cached
        then pure obj
        else do
          let curV    = V.fromList (soTextureIDs obj)
              cacheV  = V.fromList cached
              nCur    = V.length curV
              nCache  = V.length cacheV
              -- A slot is "fillable" iff the current value is a sentinel or null
              -- AND the cache holds a real (non-null, non-sentinel) UUID there.
              fills =
                [ (i, c)
                | i <- bakedTEIndices
                , i < nCur, i < nCache
                , let cur = curV V.! i
                , isNull cur || isBakedSentinel cur
                , let c = cacheV V.! i
                , not (isNull c) && not (isBakedSentinel c)
                ]
          if null fills
            then pure obj
            else do
              let newV     = curV V.// fills
                  newTexIds = V.toList newV
                  obj'     = obj { soTextureIDs = newTexIds }
              -- Cause-A integration: full-MIP exemption for the applied bakes.
              setSelfBakedTextures (selfBakedFromTextureIDs newTexIds)
              putStrLn $ "[TP-BAKE-INSERT] self body baked UUIDs overlaid at insert"
                       ++ " (lid=" ++ show (soLocalID obj)
                       ++ " slots=" ++ show (length fills)
                       ++ " indices=" ++ show (map fst fills) ++ ")"
              hFlush stdout
              pure obj'

objWatchArrive :: String -> SceneObject -> IO ()
objWatchArrive src obj = do
  -- 2026-06-10 v2: ALSO trace SUBSEQUENT updates for an already-watched LID even
  -- when the re-send carries NO mesh id — run-10 disproved query truncation as
  -- the eraser; the new suspect is a partial re-send (compressed update without
  -- ExtraParams) whose mirror insert OVERWRITES the good entry with
  -- soMeshID=Nothing, which the mesh-keyed v1 watch could not see.
  watched <- readIORef objWatchLidsRef
  let lidKnown = Set.member (soLocalID obj) watched
      meshHit = case soMeshID obj of
        Just (LLUUID b) -> any (`BS.isPrefixOf` b) objWatchMeshPrefixes
        Nothing         -> False
  when (meshHit && not lidKnown) $
    modifyIORef' objWatchLidsRef (Set.insert (soLocalID obj))
  when (meshHit || lidKnown) $ do
    putStrLn $ "[ObjWatch] " ++ (if lidKnown then "UPDATE" else "ARRIVE")
            ++ " src=" ++ src
            ++ " lid=" ++ show (soLocalID obj)
            ++ " parent=" ++ show (soParentID obj)
            ++ " pcode=" ++ show (soPCode obj)
            ++ " pos=(" ++ show (soPosX obj) ++ "," ++ show (soPosY obj)
            ++ "," ++ show (soPosZ obj) ++ ")"
            ++ " mesh=" ++ (case soMeshID obj of
                              Just m  -> take 8 (uuidToString m)
                              Nothing -> "NONE")
            ++ " ntex=" ++ show (length (soTextureIDs obj))
            ++ " fullId=" ++ take 8 (uuidToString (soFullID obj))
    hFlush stdout

-- | [SELFPARENT] + the unseat edge (lane-BUG N5; AO FIX PAPER 6E723266, Envy READ OK 9ABD7B03): track
-- OUR avatar's ParentID as decoded from the server's ObjectUpdate / ObjectUpdateCompressed (the wire
-- value, before any scene-side reparent), in BOTH flavors. On a change the DEV flavor prints one line
-- (no name, no uuid; no frame number: this runs on the UDP thread, which has no frame counter; line
-- order places it); the user flavor prints nothing:
-- > [SELFPARENT] <old|none> -> <new> src=full|compressed lid=<self lid> t=<monotonic s>
-- A change from a seat S /= 0 to 0 is OUR unseat: 'unseatStopSeatAnims' stops what the seat's linkset
-- is still making us play. The fields read here are the ones SAI.noteFullParent / objAnimNoteUpdate
-- already read on this thread, before the object is published.
selfParentNote :: UdpConfig -> String -> SceneObject -> IO ()
selfParentNote cfg src obj =
  when (soFullID obj == ucAgentId cfg && soPCode obj == 47) $ do
    let new = soParentID obj
    old <- atomicModifyIORef' selfParentLastRef (\o -> (Just new, o))
    when (old /= Just new) $ do
      selfParentPrint src obj old new
      case old of
        Just s | s /= 0 && new == 0 -> unseatStopSeatAnims cfg s
        _                           -> pure ()

{-# NOINLINE selfParentLastRef #-}
selfParentLastRef :: IORef (Maybe Word32)
selfParentLastRef = unsafePerformIO (newIORef Nothing)

selfParentPrint :: String -> SceneObject -> Maybe Word32 -> Word32 -> IO ()
#ifndef BG_DEV_TOOLS
{-# INLINE selfParentPrint #-}
selfParentPrint _ _ _ _ = pure ()
#else
selfParentPrint src obj old new = do
  t <- getMonotonicTime
  putStrLn $ "[SELFPARENT] " ++ maybe "none" show old ++ " -> " ++ show new
          ++ " src=" ++ src ++ " lid=" ++ show (soLocalID obj)
          ++ " t=" ++ show (fromIntegral (round (t * 10) :: Int) / 10 :: Double)
  hFlush stdout
#endif

-- | AO FIX (lane-BUG, AO FIX PAPER 6E723266 sec 1): on OUR unseat edge (wire ParentID S -> 0), stop the
-- self animations a prim of the seat's linkset is still making us play. N5 (READ AE1E9A7C) saw the
-- server unseat us at both stands while its self AvatarAnimation kept both pose ids to the window's
-- end, so the AO could not win. Stopped = ids in 'selfAnimSrcRef' of class 2 (a world object) whose
-- source is in our scene and whose linkset root == the seat's linkset root, both walked by ParentID
-- now. Nothing else: our AO / HUDs (1), viewer-started (0), unknown (3), sources not found. ONE
-- AgentAnimation per edge, no retry. UDP thread, message-driven, not a frame node.
-- Default ON; OPENGIRL_UNSEAT_STOP_SEATANIMS=0 opts out. Under replay: logged as wouldStop only.
unseatStopSeatAnims :: UdpConfig -> Word32 -> IO ()
unseatStopSeatAnims cfg seat = do
  seatRoot <- rootOf seat (0 :: Int)
  cur <- readIORef selfAnimSrcRef
  hits <- fmap concat $ mapM (\(a, (s, c, _)) ->
            if c /= 2 || seatRoot == 0 then pure [] else do
              lid <- sceneFindByUUID s
              r <- if lid == 0 then pure 0 else rootOf lid (0 :: Int)
              pure [ a | r /= 0, r == seatRoot ]) (Map.toList cur)
  optOut <- lookupEnv "OPENGIRL_UNSEAT_STOP_SEATANIMS"
  replayOn <- NetReplay.isReplayActive
  let ids = unwords (map (take 8 . uuidToString) hits)
      hdr = "[SELFANIM] unseat seat=" ++ show seat ++ " root=" ++ show seatRoot ++ " n=" ++ show (length hits)
  if null hits
    then putStrLn (hdr ++ " (no seat-linkset anim listed)")
    else if optOut == Just "0" || replayOn
      then putStrLn (hdr ++ " wouldStop " ++ ids
                     ++ (if replayOn then " (replay)" else " (OPENGIRL_UNSEAT_STOP_SEATANIMS=0)"))
      else do
        sendAgentAnimation cfg [ (a, False) | a <- hits ]
        putStrLn (hdr ++ " STOP " ++ ids)
  hFlush stdout
  where
    rootOf lid d = do
      mrow <- sceneGetObject lid
      case mrow of
        Nothing -> pure 0
        Just row
          | csoParentId row == 0 || d >= 16 -> pure lid
          | otherwise -> rootOf (csoParentId row) (d + 1)

parseObjectBlocks :: UdpConfig -> ByteString -> Int -> Int -> IO ()
parseObjectBlocks _cfg _bs 0 _parsed = pure ()
parseObjectBlocks cfg bs remaining parsed = do
  case parseOneObjectBlockTol (ouShortTailEnabled && remaining == 1) bs of
    Nothing -> putStrLn $ "[UDP]   Parsed " ++ show parsed
                        ++ " object(s) (truncated at block " ++ show (parsed + 1) ++ ")"
    Just (obj, mLight, mAttachItem, rest, mShort) -> do
      mapM_ ouShortTailNote mShort
      -- Standing-avatar compressed-parent discriminator: full updates carry a
      -- fixed ParentID, so retain it in the diagnostic-only packet history.
      -- This never feeds the parser or scene object back.
      SAI.noteFullParent (soLocalID obj) (soParentID obj)
      selfParentNote cfg "full" obj
      -- Animesh senders (lane-PET-B step 1.1): an update for a watched sender UUID wakes it
      -- (POD queue; a no-op while no sender is waiting).
      objAnimNoteUpdate (soFullID obj) (soLocalID obj)
      -- Indirect-lighting P0: maintain the prim-light registry. Full updates
      -- carry complete ExtraParams, so ABSENT light == light turned off —
      -- delete, don't just skip (a lamp switched off must stop shining).
      primLightUpsert cfg obj mLight
      -- B3 R2 tripwire: synthetic localIds live at 0xFFE00000+. They are NOT
      -- disjoint-by-construction from sim localIds (sim lids are raw u32LE, no
      -- clamp), so a sim object arriving in that range can alias a synthetic.
      -- The drainExpireQueue fullID-verify already makes removal safe; this
      -- loud-warn surfaces the (expected-rare) collision so it is never silent.
      when (soLocalID obj >= 0xFFE00000) $ do
        putStrLn $ "[B3-WARN] sim ObjectUpdate localId=" ++ show (soLocalID obj)
                 ++ " >= 0xFFE00000 (synthetic range) — synth aliasing possible"
        hFlush stdout
      -- Patch 41-v3 (autonomous-geodiff 2026-05-22): log opcode 12 for 6650c45d.
      let LLUUID uuidBs = soFullID obj
      when (BS.take 4 uuidBs == BS.pack [0x66, 0x50, 0xc4, 0x5d]) $
        System.IO.hPutStrLn System.IO.stderr
          ("[OPCODE_LOG_12] uuid=6650c45d localId=" ++ show (soLocalID obj)
           ++ " soRotX=" ++ show (soRotX obj)
           ++ " soRotY=" ++ show (soRotY obj))
      -- Path 4 Component 1 (autonomous-geodiff 2026-05-22): record
      -- localId → UUID so parseTerseBlob can resolve it later. Gated on
      -- markerActive — the map's only reader is itself marker-gated, so when
      -- markers are off this String+Map.insert per object was dead allocation.
      when (markerActive cfg) $
        MS.recordObjectUuid (soLocalID obj) (uuidToString (soFullID obj))
      -- Item→object bridge: record AttachItemID → this object's fullID so a later
      -- detach can expire a post-TP synthetic snapshot (expireDetachedAttachment).
      case mAttachItem of
        Just itemId -> recordAttachItem cfg (soParentID obj) itemId (soFullID obj)
        Nothing     -> pure ()
      -- C++ scene graph: insert (flat memcpy, no lazy thunks)
      -- Shelter merge: if this object was sheltered pre-TP, merge cached appearance
      merged0 <- tryShelterMerge (ucSelfShelter cfg) obj
      -- Self-head-after-TP regression, Cause B: on a shelter MISS the self body
      -- still carries baked sentinels — overlay the login-cached baked UUIDs at
      -- the baked TE indices so the head renders immediately (no +3s race).
      merged <- overlaySelfBakedTextures cfg merged0
      objWatchArrive "full" merged
      objRequestArrived cfg merged
      case ucSceneBuffer cfg of
        Just buf -> enqueueInsert buf merged
        Nothing  -> applySceneInsert merged
      -- Log objects with GLTF render materials
      -- If this is our own avatar, initialize bodyYaw from server rotation
      -- (only once — when bodyYaw is still NaN, before any AgentUpdate overrides it)
      when (soFullID obj == ucAgentId cfg) $ do
        curYaw <- atomically (readTVar (ucBodyYaw cfg))
        when (isNaN curYaw) $ do
          let serverYaw = 2 * atan2 (soRotZ obj) (soRotW obj)
          atomically $ writeTVar (ucBodyYaw cfg) serverYaw
          when False $ putStrLn $ "[UDP] Avatar rotation from server: " ++ show (serverYaw * 180 / pi) ++ " deg"
      parseObjectBlocks cfg rest (remaining - 1) (parsed + 1)

-- | Parse one ObjectData block from the wire bytes.
-- Returns the SceneObject and remaining bytes, or Nothing if truncated.
--
-- Template field order (from message_template.msg):
--   ID(U32), State(U8), FullID(UUID), CRC(U32), PCode(U8), Material(U8),
--   ClickAction(U8), Scale(Vec3), ObjectData(Var1), ParentID(U32),
--   UpdateFlags(U32), PathCurve(U8), ProfileCurve(U8), PathBegin(U16),
--   PathEnd(U16), PathScaleX(U8), PathScaleY(U8), PathShearX(U8),
--   PathShearY(U8), PathTwist(S8), PathTwistBegin(S8), PathRadiusOffset(S8),
--   PathTaperX(S8), PathTaperY(S8), PathRevolutions(U8), PathSkew(S8),
--   ProfileBegin(U16), ProfileEnd(U16), ProfileHollow(U16),
--   TextureEntry(Var2), TextureAnim(Var1), NameValue(Var2), Data(Var2),
--   Text(Var1), TextColor(Fixed4), MediaURL(Var1), PSBlock(Var1),
--   ExtraParams(Var1), Sound(UUID), OwnerID(UUID), Gain(F32), Flags(U8),
--   Radius(F32), JointType(U8), JointPivot(Vec3), JointAxisOrAnchor(Vec3)
-- ---------------------------------------------------------------------------
-- [NANHUNT] CATALOG #13 -- do the NaN model matrices ORIGINATE or ARRIVE?
-- ---------------------------------------------------------------------------
-- A stable recurring set of static prims (lid=15944, 12123, 1991, 6888 at
-- TestVenue/Mystic Harbor) ships model matrices whose upper-left 3x3 is ALL NINE
-- elements NaN, on BOTH resolve arms (nanRef=9 nanShd=9), while translation
-- stays finite (dTrans=0.0).
--
-- That asymmetry is the whole lead. Translation is built by 'slToEngine' --
-- pure negation and permutation, no arithmetic whatsoever -- so a finite
-- translation PROVES the position wire floats are clean. Only two inlets feed
-- the 3x3 and nothing else: the rotation quaternion and the scale. So the NaN
-- entered through one of those two, and this probe samples both.
--
-- DETECTOR DISCIPLINE (pre-registered, and the reason this block exists):
-- 'x == NaN' is ALWAYS False and can therefore never detect anything. Only
-- isNaN/isInfinite appear below. A zero from this probe is worth NOTHING until
-- the NEGCTL positive control has been seen to fire.
--
-- NaN-UNSAFE GUARDS this probe deliberately samples AROUND. Each one silently
-- rewrites or passes a NaN precisely because every comparison against NaN is
-- False -- which is also how a NaN reaches production without tripping
-- anything:
--   * UdpCircuit :2215 / :2513   rw = if t > 0 then sqrt t else 0
--       t = 1 - rx^2 - ry^2 - rz^2. If any r component is NaN then t is NaN,
--       'NaN > 0' is False, and rw is silently rewritten to 0 while rx/ry/rz
--       stay NaN. The sanitiser eats the EVIDENCE, not the NaN.
--   * UdpCircuit :2221   omega noise gate 'omegaGate' (was: avx0^2+avy0^2+avz0^2 < 1.0e-4)
--       False for NaN, so a NaN angular velocity passes straight through.
--   * SceneDoubleBuffer :3165   applyAngVelFrom zero-guard 'avx == 0 && ...'
--       False for NaN, so a NaN angvel is NOT skipped: it reaches
--       's = sin halfA / speed' and poisons all four quaternion components --
--       which is exactly the 9-NaN-in-the-3x3 shape being investigated.
--
-- Ships default-ON (opt-OUT via OPENGIRL_NANHUNT=0) per the project's
-- ship-default-on rule. It is completely silent unless a non-finite value is
-- actually observed, so the default costs one finite-check per parsed object.

{-# NOINLINE nanhuntEnabled #-}
nanhuntEnabled :: Bool
nanhuntEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_NANHUNT"

-- | NEGCTL positive control. @OPENGIRL_NANHUNT_NEGCTL=<localId>@ injects one
-- known NaN into that object's rotation X at the wire sample point. Both the
-- wire probe here AND the downstream [RESOLVERELOC-VDRIFT] nanRef/nanShd must
-- light up for that lid. Seeing that is what licenses reading a later zero as
-- "no NaN present" rather than "detector never worked".
{-# NOINLINE nanhuntNegCtlLid #-}
nanhuntNegCtlLid :: Maybe Word32
nanhuntNegCtlLid = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_NANHUNT_NEGCTL"
  return $ case mv of
    Just s | [(n, "")] <- reads s -> Just n
    _                             -> Nothing

{-# NOINLINE nanhuntCountRef #-}
nanhuntCountRef :: IORef Int
nanhuntCountRef = unsafePerformIO (newIORef 0)

-- | Line cap: enough to show the whole recurring population without flooding a
-- cp1252 console out of the UDP thread.
nanhuntCap :: Int
nanhuntCap = 400

-- | The ONLY admissible non-finite test. Never '== NaN'.
{-# INLINE nhBad #-}
nhBad :: Float -> Bool
nhBad x = isNaN x || isInfinite x

-- | Emit a [NANHUNT] witness naming every non-finite wire field, then return
-- the value unchanged. Silent when everything is finite.
nanhuntWire :: String -> Word32 -> Word8 -> [(String, Float)] -> a -> a
nanhuntWire site lid pcode fields k
  | not nanhuntEnabled             = k
  | not (any (nhBad . snd) fields) = k
  | otherwise = unsafePerformIO $ do
      n <- atomicModifyIORef' nanhuntCountRef (\c -> (c + 1, c))
      if n >= nanhuntCap
        then return k
        else do
          hPutStrLn stderr
            ("[NANHUNT] site=" ++ site
             ++ " lid=" ++ show lid
             ++ " pcode=" ++ show pcode
             ++ " bad=" ++ show [nm | (nm, v) <- fields, nhBad v]
             ++ " all=" ++ show fields)
          hFlush stderr
          return k
{-# NOINLINE nanhuntWire #-}

-- | NEGCTL, lid-independent form. @OPENGIRL_NANHUNT_NEGCTL_FIRST=<n>@ poisons
-- the rotation X of the first @n@ objects parsed, whatever their localIds are.
--
-- This mode exists because the lid-targeted form CANNOT provide a positive
-- control here. Every one of the 60 [RESOLVERELOC-VDRIFT] rows in the reference
-- capture reads nanRef=9 nanShd=9, so every lid known to be present at the
-- venue is ALREADY non-finite; injecting a NaN into an object that is already
-- NaN proves exactly nothing about the detector. A positive control has to fire
-- on an object that would otherwise have been clean, and "the first n parsed"
-- is the only selector available before the run that guarantees that.
{-# NOINLINE nanhuntNegCtlFirst #-}
nanhuntNegCtlFirst :: Int
nanhuntNegCtlFirst = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_NANHUNT_NEGCTL_FIRST"
  return $ case mv of
    Just s | [(n, "")] <- reads s -> n
    _                             -> 0

{-# NOINLINE nanhuntInjCountRef #-}
nanhuntInjCountRef :: IORef Int
nanhuntInjCountRef = unsafePerformIO (newIORef 0)

-- | NEGCTL injector: replace rotation X with a known NaN, at the wire sample
-- point, so the ENTIRE downstream chain is exercised -- the wire probe here,
-- the angvel probe, and [RESOLVERELOC-VDRIFT]'s nanRef/nanShd. Confirming this
-- fires is what licenses reading a later zero as a real absence of NaN.
nanhuntInject :: Word32 -> Float -> Float
nanhuntInject lid rx
  | nanhuntNegCtlLid == Just lid = 0 / 0
  | nanhuntNegCtlFirst > 0 = unsafePerformIO $ do
      n <- atomicModifyIORef' nanhuntInjCountRef (\c -> (c + 1, c))
      return (if n < nanhuntNegCtlFirst then 0 / 0 else rx)
  | otherwise = rx
{-# NOINLINE nanhuntInject #-}

-- ---------------------------------------------------------------------------
-- [NANHUNT] NaN-SAFETY -- the FIX half of CATALOG #13 (2026-07-31).
-- ---------------------------------------------------------------------------
-- The probes above answer "born or arrived". The helpers below make the POISON
-- impossible either way -- and, the load-bearing part, make every intervention
-- VISIBLE. A silent sanitiser is precisely what gave this bug its invisibility;
-- nothing here is allowed to be silent.
--
-- Ships default-ON. @OPENGIRL_NANHUNT_GUARD=0@ reverts EVERY guard in this
-- family (here, SceneDoubleBuffer.applyAngVelFrom, OpenGirl.applyAngVel, and
-- both C++ copies) to the pre-fix comparison-only behaviour. That lever is
-- DIAGNOSTIC-ONLY: it exists so the original detectors can be proven against a
-- build that still poisons. It is not a supported runtime configuration.
{-# NOINLINE nanhuntGuardEnabled #-}
nanhuntGuardEnabled :: Bool
nanhuntGuardEnabled =
  unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_NANHUNT_GUARD"

{-# NOINLINE nanhuntSanCountRef #-}
nanhuntSanCountRef :: IORef Int
nanhuntSanCountRef = unsafePerformIO (newIORef 0)

{-# NOINLINE nanhuntOmegaCountRef #-}
nanhuntOmegaCountRef :: IORef Int
nanhuntOmegaCountRef = unsafePerformIO (newIORef 0)

-- | Rotation-quaternion sanitiser, ALL-FOUR-OR-NONE.
--
-- THE BUG THIS REPLACES. @rw = if t > 0 then sqrt t else 0@ with
-- @t = 1 - rx^2 - ry^2 - rz^2@. When any component is non-finite, t is NaN,
-- @NaN > 0@ is False, and rw was silently rewritten to 0 while rx/ry/rz stayed
-- NaN. That is a HALF-sanitised quaternion: it removes the one component whose
-- corruption would have been obvious and keeps the three that poison the model
-- matrix. It ate the EVIDENCE, not the NaN.
--
-- TWO CHANGES. (1) The decoders no longer rewrite rw -- @t > 0 || nhBad t@
-- sends a non-finite t through @sqrt@, so rw emerges NaN alongside its
-- siblings and the wire probe sees the TRUE four-component shape WITH the lid.
-- (2) Here, AFTER the wire probe has read the raw values, all four components
-- are replaced together, with a counted witness naming the raw offenders.
--
-- IDENTITY, NOT LAST-GOOD. This runs at parse time -- the object's first
-- appearance -- so there is no last-good rotation to fall back to. An unrotated
-- prim is wrong in a visible, recoverable way; a NaN model matrix is not.
--
-- Byte-identical on the clean path: finite inputs return the input tuple.
nanhuntSanitizeRot :: String -> Word32
                   -> Float -> Float -> Float -> Float
                   -> (Float, Float, Float, Float)
nanhuntSanitizeRot site lid rx ry rz rw
  | not nanhuntGuardEnabled                            = (rx, ry, rz, rw)
  | not (nhBad rx || nhBad ry || nhBad rz || nhBad rw) = (rx, ry, rz, rw)
  | otherwise = unsafePerformIO $ do
      n <- atomicModifyIORef' nanhuntSanCountRef (\c -> (c + 1, c))
      when (n < nanhuntCap) $
        hPutStrLn stderr
          ("[NANHUNT-SANITIZED] site=" ++ site ++ " lid=" ++ show lid
           ++ " field=rot"
           ++ " bad=" ++ show [ nm | (nm, v) <- [ ("rx", rx), ("ry", ry)
                                                , ("rz", rz), ("rw", rw) ]
                                   , nhBad v ]
           ++ " raw=" ++ show (rx, ry, rz, rw)
           ++ " -> identity (ALL FOUR replaced together)")
      return (0, 0, 0, 1)
{-# NOINLINE nanhuntSanitizeRot #-}

-- | TargetOmega effective angular velocity: @axis * spinRate * gain@
-- (ExtraParam 0x0040). THE NAMED BIRTH CANDIDATE for CATALOG #13.
--
-- Three reasons this is the most dangerous arithmetic on the parse path:
--
--   1. @0 * Infinity = NaN@. Two individually wire-legal floats make a NaN with
--      no non-finite value ever crossing the wire probe -- so the probe stays
--      silent and the object poisons anyway. A TargetOmega with a zero axis
--      component and an Inf spinRate (or gain) is exactly that shape.
--   2. It BYPASSES the omega noise gate entirely. The gate runs on the decoded
--      avx0/avy0/avz0; this override replaces them afterwards and is never
--      re-gated.
--   3. It can UNDERFLOW. A tiny-but-non-zero product passes the integrator's
--      @== 0@ zero-guard and then makes @speed = sqrt(underflow) = 0@, so
--      @s = sin 0 / 0@ is 0/0 = NaN. (Caught downstream by the integrator's
--      degenerate-speed guard, not here -- the product itself is finite.)
--
-- Guarded: a non-finite product becomes 0 (no spin), witnessed, with a verdict
-- that distinguishes an arriving NaN from one this multiply created.
nanhuntOmegaMul :: String -> Word32 -> String
                -> Float -> Float -> Float -> Float
nanhuntOmegaMul site lid axisNm tax sr g
  | not (nhBad p) = p
  | otherwise = unsafePerformIO $ do
      n <- atomicModifyIORef' nanhuntOmegaCountRef (\c -> (c + 1, c))
      when (n < nanhuntCap) $
        hPutStrLn stderr
          ("[NANHUNT-OMEGA] site=" ++ site ++ " lid=" ++ show lid
           ++ " axis=" ++ axisNm
           ++ " verdict=" ++ verdict
           ++ " tax=" ++ show tax ++ " sr=" ++ show sr ++ " g=" ++ show g
           ++ " product=" ++ show p
           ++ (if nanhuntGuardEnabled then " -> 0 (guarded, no spin)"
                                      else " -> PASSED (guard off)"))
      return (if nanhuntGuardEnabled then 0 else p)
  where
    p = tax * sr * g
    -- PROPAGATED       : a NaN was already on the wire; not our arithmetic.
    -- BORN-HERE-0xINF  : all-finite-or-Inf inputs, NaN out => THE 0*Inf birth.
    -- BORN-HERE-OVFLOW : finite inputs multiplied out of float range.
    verdict
      | isNaN tax || isNaN sr || isNaN g = "PROPAGATED"
      | isNaN p                          = "BORN-HERE-0xINF"
      | otherwise                        = "BORN-HERE-OVFLOW"
{-# NOINLINE nanhuntOmegaMul #-}

-- | Omega noise gate, non-finite branch made EXPLICIT.
--
-- The gate ('omegaGate') compares the squared speed with a limit. With
-- a non-finite component the sum is NaN, the comparison is False, and the value
-- passes through -- the right behaviour arrived at by accident, by the same
-- accident that hid this whole bug.
--
-- DELIBERATELY STILL PASS-THROUGH. Zeroing here would be the conservative
-- choice for safety and the WRONG choice for evidence: this gate sits UPSTREAM
-- of the wire probe, so a zero here blinds the only detector that can say "the
-- NaN arrived, and here is the lid it arrived on". Safety is supplied
-- downstream instead, where all four copies of the integrator now refuse a
-- non-finite omega. The observatory does not sanitise; the consumers do.
nanhuntOmegaGateNonFinite :: String -> (Float, Float, Float) -> (Float, Float, Float)
nanhuntOmegaGateNonFinite site v@(ax, ay, az) = unsafePerformIO $ do
  n <- atomicModifyIORef' nanhuntOmegaCountRef (\c -> (c + 1, c))
  when (n < nanhuntCap) $
    hPutStrLn stderr
      ("[NANHUNT-OMEGA] site=" ++ site ++ " gate=non-finite PASS-THROUGH"
       ++ " av=" ++ show v
       ++ " bad=" ++ show [ nm | (nm, x) <- [ ("avx", ax), ("avy", ay)
                                            , ("avz", az) ]
                               , nhBad x ]
       ++ " (safety is the integrator guard; this gate must not blind the wire probe)")
  return v
{-# NOINLINE nanhuntOmegaGateNonFinite #-}

-- | Which spins count. @step@ is the distance between two codes of the packing (0 for F32 fields): zero lies between
-- the two middle codes, so a component smaller than one step IS zero. Then a spin counts when its squared speed is
-- above 1.0e-5 (0.00316 rad/s). The first rule is needed for the +-256 packing: its two middle codes are 0.0039 rad/s,
-- on three axes 4.6e-5 squared, which the limit alone would let through. Compared with the Second Life Viewer,
-- indra/llmath/llquantize.h:70-84 and indra/newview/llviewerobject.cpp:7339-7346, commit 6ecec638.
omegaGate :: String -> Float -> (Float, Float, Float) -> (Float, Float, Float)
omegaGate site step (x0, y0, z0)
  | nhBad m2     = nanhuntOmegaGateNonFinite site (x0, y0, z0)
  | m2 <= 1.0e-5 = (0, 0, 0)
  | otherwise    = (x, y, z)
  where
    snap v = if abs v < step then 0 else v
    x = snap x0
    y = snap y0
    z = snap z0
    m2 = x*x + y*y + z*z

-- [PROJFIX] 2026-07-31 -- THE BIRTH SOURCE OF CATALOG #13, REMOVED.
--
-- ExtraParam type 0x0040 is PARAMS_LIGHT_IMAGE (projector), not TargetOmega.
-- The decoder read a projector's texture UUID bytes as an angular-velocity axis
-- plus spin rate; see the full derivation at the decode branch in
-- 'scanExtraParams'. This family parses that param and DISCARDS it (nothing in
-- the viewer renders projectors), leaving legitimate angular velocity to arrive
-- where it always did: the ObjectUpdate wire omega fields.
--
-- Ships default-ON per the ship-default-on rule. @OPENGIRL_PROJFIX=0@ is a pure
-- opt-OUT that restores the old (broken) TargetOmega decode bit-for-bit, so the
-- fix can be A/B'd against itself without a rebuild.
{-# NOINLINE projfixEnabled #-}
projfixEnabled :: Bool
projfixEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_PROJFIX"

-- | ANIMESH (lane D, 2026-09-24, the crumpled avatar a8293cea at Velvet).
-- ExtraParam 0x70 = EXTENDED_MESH: a U32 flags word whose bit 0x1 marks the
-- linkset as ANIMATED MESH, which deforms its own skeleton. We never parsed it,
-- so a worn animesh pet's rigged meshes were paired with the WEARER and their
-- joint-position overrides (a ~30 cm skeleton) were merged into the wearer's
-- skeleton, crumpling the avatar. The flag rides 'soSculptType' as
-- 'animeshSculptTypeBit' on non-sculpt objects (see Viewer.SceneTypes), which
-- the avatar-parent walks read. @count@ is the ExtraParams block count and
-- @blob@ the bytes after the count byte.
--
-- Ships default-ON. @OPENGIRL_ANIMESH_OWN_SKELETON=0@ is a pure opt-OUT: the
-- bit is never set, so every walk behaves exactly as before (unfixed).
{-# NOINLINE animeshOwnSkeletonEnabled #-}
animeshOwnSkeletonEnabled :: Bool
animeshOwnSkeletonEnabled =
  unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_ANIMESH_OWN_SKELETON"

extraParamsAnimesh :: Int -> ByteString -> Bool
extraParamsAnimesh count0 blob0 = animeshOwnSkeletonEnabled && go count0 blob0
  where
    go n bs
      | n <= 0 || BS.length bs < 6 = False
      | otherwise =
          let paramType = getU16LE bs 0
              paramSize = fromIntegral (getU32LE bs 2) :: Int
          in if BS.length bs < 6 + paramSize then False
             else if paramType == 0x70 && paramSize >= 4
                  then getU32LE bs 6 .&. 0x1 /= 0
                  else go (n - 1) (BS.drop (6 + paramSize) bs)

-- | Stamp the animesh flag onto the sculptType the object will carry. Sculpt
-- objects keep their real sculpt type (an animesh root is a mesh or a plain
-- prim in practice; a sculpt root simply stays unmarked).
--
-- CLASS HIDE (lane-PET 11-04, Envy ruling 3(b)): on a marked object the DRAW
-- bit ('animeshDrawSculptTypeBit') is cleared and set again iff the object is
-- ATTACHED (ParentID /= 0) on a DRAW-class attach point -- the State byte
-- carries the attach point nibble-swapped. The one class decision, made at
-- parse; every owner walk reads the bit. Unmarked objects are untouched.
-- Draw class = {40 Avatar Center, 1 Chest, 9 Spine} (lane-PET-B 11-05,
-- PETS-PLACEMENT-FIX-PREREG F2): 1 and 9 draw once the attachment resolve
-- composes their base rotation in the point's frame (PrimGeom attachment
-- branch). Skull 2 stays hidden (no skull pet seen right yet).
{-# INLINE markAnimeshSculptType #-}
markAnimeshSculptType :: Bool -> Bool -> Word32 -> Word8 -> Word8 -> Word8
markAnimeshSculptType isAnimesh isSc parentId state st
  | isAnimesh && not isSc =
      let marked = (st .&. complement animeshDrawSculptTypeBit) .|. animeshSculptTypeBit
          point = attachmentIDFromState state
      in if parentId /= 0 && (point == 40 || point == 1 || point == 9)
           then marked .|. animeshDrawSculptTypeBit else marked
  | otherwise = st

{-# NOINLINE projfixCountRef #-}
projfixCountRef :: IORef Int
projfixCountRef = unsafePerformIO (newIORef 0)

-- | Witness one discarded LIGHT_IMAGE ExtraParam and return the continuation
-- unchanged. Capped with the rest of the observatory ('nanhuntCap') because the
-- population is per-object-update, not per-object.
projfixNoteLightImage :: Word32 -> Int -> a -> a
projfixNoteLightImage lid sz k = unsafePerformIO $ do
  n <- atomicModifyIORef' projfixCountRef (\c -> (c + 1, c))
  when (n < nanhuntCap) $ do
    hPutStrLn stderr
      ("[PROJFIX] lid=" ++ show lid
       ++ " lightimage skipped (was misdecoded as TargetOmega)"
       ++ " bytes=" ++ show sz)
    hFlush stderr
  return k
{-# NOINLINE projfixNoteLightImage #-}

-- | NEGCTL count for the ANGULAR-VELOCITY chain.
{-# NOINLINE nanhuntNegCtlAngVel #-}
nanhuntNegCtlAngVel :: Int
nanhuntNegCtlAngVel = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_NANHUNT_NEGCTL_ANGVEL"
  return $ case mv of
    Just s | [(n, "")] <- reads s -> n
    _                             -> 0

{-# NOINLINE nanhuntAvInjCountRef #-}
nanhuntAvInjCountRef :: IORef Int
nanhuntAvInjCountRef = unsafePerformIO (newIORef 0)

-- | POSITIVE CONTROL for the angvel chain. @OPENGIRL_NANHUNT_NEGCTL_ANGVEL=<n>@.
--
-- WHY THE ROTATION NEGCTL WAS NOT ENOUGH. It poisons soRot*, which the
-- integrator READS but never TESTS -- so it exercises the wire probe and the
-- downstream drift oracle while leaving the angvel probe and its guard
-- completely untouched. Every control leg in the overnight hunt carried avx=0,
-- so the angvel detector was never exercised at all and its silence proved
-- nothing. Per the standing positive-control rule, a zero from a detector that
-- has never been seen to fire is not evidence.
--
-- Poisons soAngVelX of the first n objects that are ACTUALLY ROTATING (non-zero
-- decoded omega). A still object never reaches the integrator's non-trivial
-- branch, so poisoning one would prove nothing either.
nanhuntInjectAngVel :: Word32 -> Float -> Float -> Float -> Float
nanhuntInjectAngVel lid ax ay az
  | nanhuntNegCtlAngVel <= 0      = ax
  | ax == 0 && ay == 0 && az == 0 = ax   -- not rotating: nothing to prove
  | otherwise = unsafePerformIO $ do
      n <- atomicModifyIORef' nanhuntAvInjCountRef (\c -> (c + 1, c))
      if n >= nanhuntNegCtlAngVel
        then return ax
        else do
          hPutStrLn stderr
            ("[NANHUNT-NEGCTL] site=angvel-inject lid=" ++ show lid
             ++ " avx=" ++ show ax ++ " -> NaN"
             ++ " (rotating object; EXPECT [NANHUNT-GUARD] site=angvel downstream,"
             ++ " or [NANHUNT] site=angvel with OPENGIRL_NANHUNT_GUARD=0)")
          return (0 / 0)
{-# NOINLINE nanhuntInjectAngVel #-}

parseOneObjectBlock :: ByteString -> Maybe (SceneObject, Maybe PrimLight, Maybe LLUUID, ByteString)
parseOneObjectBlock bs = (\(o, l, a, r, _) -> (o, l, a, r)) <$> parseOneObjectBlockTol False bs

-- | 'parseOneObjectBlock' with the SHORT-TAIL tolerance (Envy ruling 2026-09-27, ON1 parent census 1752):
-- some packet-final ObjectData blocks reach the 66-byte fixed tail with fewer bytes left, the rest of a
-- trailing zero run (Sep20 TestVenue capture: 215 blocks, avail 65/34/33/29/28/62; e.g. parent 8c9ade35 /
-- LocalID 508347705, which was dropped). @tolerateShort@ is True only for the packet's LAST block (the
-- caller knows); the short tail is then accepted ONLY if avail >= 16 and every available byte is zero
-- (so the Sound UUID is null), and the absent bytes read as 0. Everything else stays refused. The 5th
-- component is @Just avail@ when a short tail was accepted.
parseOneObjectBlockTol :: Bool -> ByteString
                       -> Maybe (SceneObject, Maybe PrimLight, Maybe LLUUID, ByteString, Maybe Int)
parseOneObjectBlockTol tolerateShort bs = do
  -- Fixed fields before ObjectData variable field: 4+1+16+4+1+1+1+12 = 40 bytes
  guard (BS.length bs >= 40)
  let localId    = getU32LE bs 0
      state      = BS.index bs 4
      fullId     = case uuidFromBytes (BS.take 16 (BS.drop 5 bs)) of
                     Just u  -> u
                     Nothing -> nullUUID
      _crc       = getU32LE bs 21
      pcode      = BS.index bs 25
      material   = BS.index bs 26
      clickAct   = BS.index bs 27
      scaleX     = wordToFloat (getU32LE bs 28)
      scaleY     = wordToFloat (getU32LE bs 32)
      scaleZ     = wordToFloat (getU32LE bs 36)

  -- ObjectData: Variable 1 (1-byte length prefix)
  let off1 = 40
  guard (BS.length bs > off1)
  let objDataLen = fromIntegral (BS.index bs off1) :: Int
      off2 = off1 + 1 + objDataLen
  guard (BS.length bs >= off2)

  -- Parse position + rotation from the binary ObjectData blob
  let objDataBlob = BS.take objDataLen (BS.drop (off1 + 1) bs)
      (px, py, pz, rx, ry, rz, rw, vx, vy, vz, avx, avy, avz) =
        parseObjectDataBlob objDataBlob

  -- ParentID(U32) + UpdateFlags(U32) = 8 bytes
  guard (BS.length bs >= off2 + 8)
  let parentId   = getU32LE bs off2
      updFlags   = getU32LE bs (off2 + 4)
      off3 = off2 + 8

  -- Volume params: PathCurve(1)+ProfileCurve(1)+PathBegin(2)+PathEnd(2)+
  --   PathScaleX(1)+PathScaleY(1)+PathShearX(1)+PathShearY(1)+
  --   PathTwist(1)+PathTwistBegin(1)+PathRadiusOffset(1)+
  --   PathTaperX(1)+PathTaperY(1)+PathRevolutions(1)+PathSkew(1)+
  --   ProfileBegin(2)+ProfileEnd(2)+ProfileHollow(2) = 20 bytes
  guard (BS.length bs >= off3 + 20)
  let pathCurve    = BS.index bs off3
      profCurve    = BS.index bs (off3 + 1)
      pathBegin    = getU16LE bs (off3 + 2)
      pathEnd      = getU16LE bs (off3 + 4)
      pathScaleX   = BS.index bs (off3 + 6)
      pathScaleY   = BS.index bs (off3 + 7)
      pathShearX   = toS8 (BS.index bs (off3 + 8))
      pathShearY   = toS8 (BS.index bs (off3 + 9))
      pathTwist    = toS8 (BS.index bs (off3 + 10))
      pathTwistB   = toS8 (BS.index bs (off3 + 11))
      pathRadOff   = toS8 (BS.index bs (off3 + 12))
      pathTaperX   = toS8 (BS.index bs (off3 + 13))
      pathTaperY   = toS8 (BS.index bs (off3 + 14))
      pathRevs     = BS.index bs (off3 + 15)
      pathSkew     = toS8 (BS.index bs (off3 + 16))
      profBegin    = getU16LE bs (off3 + 17)
      profEnd      = getU16LE bs (off3 + 19)
  guard (BS.length bs >= off3 + 21)
  -- ProfileHollow is the last U16 at off3+19.. wait, let me recount
  -- off3+17 = profBegin (2 bytes), off3+19 = profEnd (2 bytes), off3+21 = profHollow (2 bytes)
  -- Total = 23 bytes from off3? No...
  -- PathCurve(1)=0, ProfileCurve(1)=1, PathBegin(2)=2, PathEnd(2)=4,
  -- PathScaleX(1)=6, PathScaleY(1)=7, PathShearX(1)=8, PathShearY(1)=9,
  -- PathTwist(1)=10, PathTwistBegin(1)=11, PathRadiusOffset(1)=12,
  -- PathTaperX(1)=13, PathTaperY(1)=14, PathRevolutions(1)=15, PathSkew(1)=16,
  -- ProfileBegin(2)=17, ProfileEnd(2)=19, ProfileHollow(2)=21
  -- Total: 23 bytes
  guard (BS.length bs >= off3 + 23)
  let profHollow   = getU16LE bs (off3 + 21)
      off4 = off3 + 23

  -- TextureEntry: Variable 2 (2-byte len prefix) — parse texture UUIDs
  guard (BS.length bs >= off4 + 2)
  let teLen = fromIntegral (getU16LE bs off4) :: Int
      off5  = off4 + 2 + teLen
  guard (BS.length bs >= off5)
  let teBlob = BS.take teLen (BS.drop (off4 + 2) bs)
      -- Parse the TE blob ONCE for both the face list and UUID list (perf:
      -- two separate parseTextureIDs/parseTextureEntry calls each rebuilt the
      -- full 45-record list — the #1 per-object ObjectUpdate allocator).
      (texFaces, texIDs) = if teLen > 0 then parseTextureEntryWithIDs teBlob else ([], [])
  -- TextureAnim: Variable 1 (1-byte len prefix)
  off6 <- skipVar1 bs off5
  let textureAnimBlock = Just (animSizeAtLeastOne (BS.take (off6-off5-1) (BS.drop (off5+1) bs)))
  -- NameValue: Variable 2 — skipped for geometry, but sniffed for AttachItemID
  -- (the inventory-item → object-fullID bridge used by expireDetachedAttachment
  -- to remove a post-TP synthetic on detach). skipVar2 already guards the bounds
  -- below, so the raw read is safe; the parse is ~free when nvLen==0 (non-attach).
  off7 <- skipVar2 bs off6
  let nvLen       = fromIntegral (getU16LE bs off6) :: Int
      nvBlob      = BS.take nvLen (BS.drop (off6 + 2) bs)
      mAttachItem = parseAttachItemID nvBlob
  -- Data: Variable 2 — for legacy trees (PCode 0xFF), byte 0 of this field is the
  -- species index (SL protocol: tree species rides in Data[0], NOT the State byte).
  guard (BS.length bs >= off7 + 2)
  let dataLen = fromIntegral (getU16LE bs off7) :: Int
      treeDataByte = if dataLen > 0 && BS.length bs > off7 + 2 then BS.index bs (off7 + 2) else 0
      off8 = off7 + 2 + dataLen
      -- Legacy tree: overload soState to carry the species (grass keeps its State byte).
      effState = if pcode == 0xFF then treeDataByte else state
  guard (BS.length bs >= off8)
  -- Text: Variable 1
  off9 <- skipVar1 bs off8
  -- TextColor: Fixed 4
  guard (BS.length bs >= off9 + 4)
  let off10 = off9 + 4
      -- [HOVERTEXT] A full update always carries Text + TextColor, so an empty Text is an explicit
      -- clear. Cut at the first NUL; COPY + force the bytes here (the blackholing rule). TextColor is
      -- read little-endian, i.e. byte 0 = R in the low byte, which is the engine's rgba layout.
      !hoverTxt = BS.copy (BS.takeWhile (/= 0) (BS.take (off9 - off8 - 1) (BS.drop (off8 + 1) bs)))
      -- Bang the colour word too: a lazy getU32LE would hold the whole packet until sceneInsert
      -- forces it, and the attachment / HUD caches re-insert the same SceneObject (blackholing rule).
      !rgbaW = getU32LE bs off9
      !hoverText = hoverTxt `seq` rgbaW `seq` Just (hoverTxt, rgbaW)
  -- MediaURL: Variable 1
  off11 <- skipVar1 bs off10
  -- PSBlock: preserve exact bytes; decode only at successful scene publication.
  off12 <- skipVar1 bs off11
  let particleBlock = Just (BS.take (off12-off11-1) (BS.drop (off11+1) bs))
  -- ExtraParams: Variable 1 — parse for sculpt/mesh UUID
  guard (BS.length bs > off12)
  let epLen = fromIntegral (BS.index bs off12) :: Int
      off13 = off12 + 1 + epLen
  guard (BS.length bs >= off13)
  let epBlob = BS.take epLen (BS.drop (off12 + 1) bs)
      (meshUUID, isSculptMap, sculptID, sculptTy0, renderMats, targetOmega, mLight) = parseExtraParams localId epBlob
      -- ANIMESH (lane D): epBlob here still carries its count byte.
      sculptTy = markAnimeshSculptType
                   (BS.length epBlob >= 1
                      && extraParamsAnimesh (fromIntegral (BS.index epBlob 0)) (BS.drop 1 epBlob))
                   isSculptMap parentId state sculptTy0
  -- Fixed tail: Sound(16) + OwnerID(16) + Gain(4) + Flags(1) + Radius(4)
  --           + JointType(1) + JointPivot(12) + JointAxisOrAnchor(12) = 66
  let availTail = BS.length bs - off13
      shortTail = availTail < 66
      tailHave  = BS.drop off13 bs   -- the whole available tail when shortTail
  guard (not shortTail || (tolerateShort && availTail >= 16 && BS.all (== 0) tailHave))
  let tailBs    = if shortTail then tailHave <> BS.replicate (66 - availTail) 0
                               else BS.take 66 tailHave
      mSndId    = uuidFromBytes (BS.take 16 tailBs)
      -- OwnerID at tail+16 (16 bytes) — skip for now
      sndGFull   = getF32LE tailBs 32
      sndFFull   = BS.index tailBs 36
      sndRFull   = getF32LE tailBs 37
      soundUUID  = case mSndId of
                     Just sid | not (isNull sid) -> Just sid
                     _ -> Nothing
      soundGain  = sndGFull
      soundFlags = sndFFull
      soundRadius = sndRFull
      off14 = off13 + 66

  let volParams = VolumeParams
        { vpPathCurve       = pathCurve
        , vpProfileCurve    = profCurve
        , vpPathBegin       = pathBegin
        , vpPathEnd         = pathEnd
        , vpPathScaleX      = pathScaleX
        , vpPathScaleY      = pathScaleY
        , vpPathShearX      = pathShearX
        , vpPathShearY      = pathShearY
        , vpPathTwist       = pathTwist
        , vpPathTwistBegin  = pathTwistB
        , vpPathRadiusOffset = pathRadOff
        , vpPathTaperX      = pathTaperX
        , vpPathTaperY      = pathTaperY
        , vpPathRevolutions = pathRevs
        , vpPathSkew        = pathSkew
        , vpProfileBegin    = profBegin
        , vpProfileEnd      = profEnd
        , vpProfileHollow   = profHollow
        }

  -- [NANHUNT] wire sample point, full ObjectUpdate. Every float here came from
  -- 'wordToFloat' -- a raw bit reinterpretation of in-bounds wire bytes, with
  -- no arithmetic -- EXCEPT rw, which the ':2215' guard may already have
  -- rewritten to 0. So a non-finite reading here means the NaN ARRIVED.
  -- (As of 2026-07-31 the ':2215' guard no longer rewrites rw — see the decoder
  -- note — so the four rotation values sampled here are now the RAW wire shape.)
  let rxN = nanhuntInject localId rx
  -- The effective angular velocity: TargetOmega's 'axis * spinRate * gain'
  -- override when present, else the gated wire omega. The multiply is the named
  -- NaN BIRTH candidate (0 * Inf) and bypasses the noise gate — guarded here.
  let avxE = case targetOmega of
               Just (tax,_,_,sr,g) -> nanhuntOmegaMul "wire-full" localId "x" tax sr g
               Nothing             -> avx
      avyE = case targetOmega of
               Just (_,tay,_,sr,g) -> nanhuntOmegaMul "wire-full" localId "y" tay sr g
               Nothing             -> avy
      avzE = case targetOmega of
               Just (_,_,taz,sr,g) -> nanhuntOmegaMul "wire-full" localId "z" taz sr g
               Nothing             -> avz
      -- Positive control for the angvel chain (default off; see nanhuntInjectAngVel).
      avxI = nanhuntInjectAngVel localId avxE avyE avzE
      -- ALL-FOUR-OR-NONE rotation sanitise, placed AFTER the wire sample list
      -- below reads the raw values, so the probe still reports the true shape.
      (rxS, ryS, rzS, rwS) = nanhuntSanitizeRot "wire-full" localId rxN ry rz rw
  let obj = nanhuntWire "wire-full" localId pcode
        [ ("rx", rxN), ("ry", ry), ("rz", rz), ("rw", rw)
        , ("px", px), ("py", py), ("pz", pz)
        , ("sx", scaleX), ("sy", scaleY), ("sz", scaleZ)
        , ("avx", avx), ("avy", avy), ("avz", avz)
        ] $ SceneObject
        { soLocalID     = localId
        , soFullID      = fullId
        , soPCode       = pcode
        , soMaterial    = material
        , soClickAction = clickAct
        , soState       = effState
        , soParentID    = parentId
        , soUpdateFlags = updFlags
        , soScaleX      = scaleX
        , soScaleY      = scaleY
        , soScaleZ      = scaleZ
        , soPosX        = px
        , soPosY        = py
        , soPosZ        = pz
        , soRotX        = rxS
        , soRotY        = ryS
        , soRotZ        = rzS
        , soRotW        = rwS
        , soVelX        = vx
        , soVelY        = vy
        , soVelZ        = vz
        , soAngVelX     = avxI
        , soAngVelY     = avyE
        , soAngVelZ     = avzE
        , soVolume      = volParams
        , soTextureIDs  = texIDs
        , soFaceData    = texFaces
        , soMeshID      = meshUUID
        , soIsSculpt    = isSculptMap
        , soSculptID    = sculptID
        , soSculptType  = sculptTy
        , soRenderMaterials = renderMats
        , soGLTFOverrides = Map.empty
        , soSoundUUID   = soundUUID
        , soSoundGain   = soundGain
        , soSoundFlags  = soundFlags
        , soReflectionExtraParams = Just epBlob
        , soTextureAnimBlock = textureAnimBlock
        , soParticleBlock = particleBlock
        , soHoverText = hoverText
        , soSoundRadius = soundRadius
        }

  pure ( obj, mLight, mAttachItem
       , if shortTail then BS.empty else BS.drop off14 bs
       , if shortTail then Just availTail else Nothing )

-- | Parse the ObjectData binary blob (60 bytes for objects, 76 for avatars).
-- Returns (posX, posY, posZ, rotX, rotY, rotZ, rotW, velX, velY, velZ, angVelX, angVelY, angVelZ).
-- Rotation is compressed: stored as Vec3 (X,Y,Z), W = sqrt(1 - X²-Y²-Z²).
parseObjectDataBlob :: ByteString -> (Float, Float, Float, Float, Float, Float, Float,
                                       Float, Float, Float, Float, Float, Float)
parseObjectDataBlob blob
  | blobLen == 76 || blobLen == 140 =
    -- Avatar: 16-byte collision plane, then same as 60-byte layout
    let off = 16
    in parseFrom off
  | blobLen == 60 || blobLen == 124 =
    parseFrom 0
  | blobLen == 48 =
    -- M27: 48-byte = a 16-byte Float32 collision plane, then the 32-byte
    -- U16-quantized block (avatar counterpart of the 60->76 relation).
    parseQuantized 16
  | blobLen == 32 =
    -- M27: fully U16-quantized compressed ObjectData (was a (0,0,0) stub that
    -- piled these objects at the world origin).
    parseQuantized 0
  | otherwise =
    (0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0)
  where
    blobLen = BS.length blob

    parseFrom off
      | BS.length blob < off + 60 = (0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0)
      | otherwise =
        let px  = wordToFloat (getU32LE blob off)
            py  = wordToFloat (getU32LE blob (off + 4))
            pz  = wordToFloat (getU32LE blob (off + 8))
            vx  = wordToFloat (getU32LE blob (off + 12))
            vy  = wordToFloat (getU32LE blob (off + 16))
            vz  = wordToFloat (getU32LE blob (off + 20))
            _ax = wordToFloat (getU32LE blob (off + 24))
            _ay = wordToFloat (getU32LE blob (off + 28))
            _az = wordToFloat (getU32LE blob (off + 32))
            -- Rotation: 3 floats (compressed quaternion)
            rx  = wordToFloat (getU32LE blob (off + 36))
            ry  = wordToFloat (getU32LE blob (off + 40))
            rz  = wordToFloat (getU32LE blob (off + 44))
            t   = 1.0 - rx*rx - ry*ry - rz*rz
            -- NaN-SAFE W RECONSTRUCTION (2026-07-31, CATALOG #13). The old form
            -- was 'if t > 0 then sqrt t else 0': for non-finite t, 'NaN > 0' is
            -- False, so rw was silently rewritten to 0 while rx/ry/rz stayed
            -- NaN -- a half-sanitised quaternion that ate the EVIDENCE and kept
            -- the poison. '|| nhBad t' routes a non-finite t through sqrt
            -- (sqrt NaN = NaN, sqrt (-Inf) = NaN) so all four components carry
            -- the corruption together and the lid-aware wire probe downstream
            -- can report the true shape. Byte-identical for finite t.
            rw  = if t > 0 || nhBad t then sqrt t else 0
            avx0 = wordToFloat (getU32LE blob (off + 48))
            avy0 = wordToFloat (getU32LE blob (off + 52))
            avz0 = wordToFloat (getU32LE blob (off + 56))
            -- Omega noise gate (2026-06-09 tilt fix — see the terse-decode comment).
            -- Non-finite branch made EXPLICIT (2026-07-31): the magnitude test is
            -- False for NaN, so a non-finite omega passed through by accident.
            -- It still passes through — on purpose — because this gate is
            -- UPSTREAM of the wire probe and zeroing here would blind the only
            -- lid-aware "the NaN arrived" detector. See nanhuntOmegaGateNonFinite.
            (avx, avy, avz) = omegaGate "objdata-60" 0 (avx0, avy0, avz0)
        in (px, py, pz, rx, ry, rz, rw, vx, vy, vz, avx, avy, avz)

    -- M27: decode the U16-quantized compressed ObjectData block at `base`
    -- (base=0 for the 32-byte form; base=16 for the 48-byte form, after its
    -- 16-byte Float32 collision plane). Layout per libopenmetaverse
    -- ObjectManager.cs case 32 (cross-checked vs the SL wiki ObjectUpdate page):
    --   pos U16x3 @+0, vel U16x3 @+6, accel U16x3 @+12 (on the wire, unused
    --   here), rotation FULL U16x4 quaternion @+18 (read W directly — NOT the
    --   compressed-3 sqrt form the 60-byte path uses), angvel U16x3 @+26.
    -- Dequant f = lo + (u16/65535)*(hi-lo), little-endian
    -- (UtilsConversions.UInt16ToFloat). Ranges: pos X/Y [-128,384], Z
    -- [-256,768]; vel/accel/angvel [-256,256]; rotation [-1,1].
    parseQuantized base
      | BS.length blob < base + 32 = (0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0)
      | otherwise =
        let deq off lo hi =
              let raw = fromIntegral (getU16LE blob off) :: Float
              in lo + (raw / 65535.0) * (hi - lo)
            px  = deq base        (-128) 384
            py  = deq (base + 2)  (-128) 384
            pz  = deq (base + 4)  (-256) 768
            vx  = deq (base + 6)  (-256) 256
            vy  = deq (base + 8)  (-256) 256
            vz  = deq (base + 10) (-256) 256
            -- accel @ base+12 (U16x3) is on the wire but the caller ignores it
            rx  = deq (base + 18) (-1) 1
            ry  = deq (base + 20) (-1) 1
            rz  = deq (base + 22) (-1) 1
            rw  = deq (base + 24) (-1) 1
            avx0 = deq (base + 26) (-256) 256
            avy0 = deq (base + 28) (-256) 256
            avz0 = deq (base + 30) (-256) 256
            -- Omega noise gate (2026-06-09 tilt fix — see the terse-decode comment).
            -- This ±256 rad/s U16 packing has the WORST half-step noise: ±0.004
            -- rad/s ≈ >100°/session under the global-clock integration.
            -- Non-finite branch made EXPLICIT (2026-07-31) — pass-through by
            -- design; see nanhuntOmegaGateNonFinite.
            (avx, avy, avz) = omegaGate "objdata-quant" (512 / 65535) (avx0, avy0, avz0)
        in (px, py, pz, rx, ry, rz, rw, vx, vy, vz, avx, avy, avz)

-- | Handle ObjectUpdateCached (High 14).
-- Sim sends (LocalID, CRC) probes for objects we might have cached.
-- Since we have no cache, reply with RequestMultipleObjects for all of them.
handleObjectUpdateCached :: UdpConfig -> ByteString -> IO ()
handleObjectUpdateCached cfg payload = do
  -- Same header as ObjectUpdate: RegionHandle(8) + TimeDilation(2) + Count(1)
  if BS.length payload < 11
    then putStrLn "[UDP] ObjectUpdateCached: too short"
    else do
      let objCount = fromIntegral (BS.index payload 10) :: Int
          entries = BS.drop 11 payload
          -- Each entry: ID(U32) + CRC(U32) + UpdateFlags(U32) = 12 bytes
          probes = [ (getU32LE entries (i * 12), getU32LE entries (i * 12 + 4))
                   | i <- [0 .. objCount - 1]
                   , BS.length entries >= (i + 1) * 12
                   ]
          localIDs = map fst probes
      if null localIDs
        then pure ()
        else do
          -- 2026-07-11 FROZEN-OBJECT FIX (yeuph: "HUD colors change a few times,
          -- slow, then stop forever"): the sim announces a CHANGED object we
          -- "have" as a Cached probe with a NEW CRC — a probe whose CRC differs
          -- from the last one we acted on MUST re-request even if the lid sits
          -- in the in-flight dedup (a stuck/never-answered request otherwise
          -- freezes that object for the whole session; see also the dead-list
          -- leak fixed in the sweep below). CRC memory is per-lid, recorded only
          -- for probes we act on; killed lids are evicted (:~768) and TP clears.
          crcMap <- readIORef cachedProbeCrcRef
          let crcChanged (lid, crc) = case Map.lookup lid crcMap of
                Just old -> old /= crc
                Nothing  -> False
              forceIDs = map fst (filter crcChanged probes)
          -- Deduplicate: only request objects we haven't already requested
          -- (CRC-changed probes bypass the dedup — see above).
          -- B2: atomically filter-and-record requested IDs in one CAS so two
          -- concurrent callers can't both request the same localIDs (the old
          -- read-then-modify could interleave and double-request / lose IDs).
          newIDs0 <- atomicModifyIORef' (ucRequestedIDs cfg) $ \req ->
                       let n = filter (\lid -> not (Set.member lid req)) localIDs
                       in (Set.union req (Set.fromList n), n)
          let newIDs = newIDs0 ++ filter (`notElem` newIDs0) forceIDs
          unless (null forceIDs) $ do
            putStrLn $ "[CACHED-CRC] " ++ show (length forceIDs)
                    ++ " changed-object probe(s) re-requested (lids "
                    ++ show (take 6 forceIDs) ++ ")"
            hFlush stdout
          -- Record the acted-on CRCs (request-time snapshot — a later probe with
          -- a different CRC re-triggers).
          unless (null newIDs) $ do
            let probeMap = Map.fromList probes
            atomicModifyIORef' cachedProbeCrcRef $ \m ->
              (foldl' (\acc lid -> maybe acc (\c -> Map.insert lid c acc)
                                     (Map.lookup lid probeMap)) m newIDs, ())
          unless (null newIDs) $ do
              let batches = chunk 255 newIDs
              mapM_ (sendRequestMultipleObjects cfg) batches
          -- RE-REQUEST SWEEP (2026-06-10, Mission-0/brick-wall Mode-A fix): the
          -- dedup set above is PERMANENT for the session (cleared only at TP+10s),
          -- so if the sim's ObjectUpdate reply to a RequestMultipleObjects never
          -- materializes (throttle drop / interest-list churn), that object is
          -- absent for the WHOLE session ([ObjWatch]: the Mystic Harbor brick
          -- panel was never delivered at all in runs 6+12 while present in 9-11).
          -- Track request times; entries still un-arrived after 20s are re-sent
          -- (arrival deletes from BOTH maps — see parseObjectBlocks /
          -- parseCompressedBlocks). Sweep runs on cached-update traffic (frequent
          -- while streaming; idle at steady state), capped 510/sweep.
          -- ⚠️ SWEEP RETIRED 2026-06-10 then RE-ARMED KILL-AWARE 2026-06-17.
          -- run-26 live forensics (yeuph at the controls) showed: re-requesting
          -- an id the sim has ROTATED OUT of the interest window draws a
          -- KILLOBJECT REPLY, not an object. With kills now actually processed
          -- (95e50944), each premature 20s retry ERASED in-flight/arrived
          -- content (spaceship TP: region filling 63→635 objects, sweep fired
          -- at t+20s, sim kill-replied 3,416 ids → mirror froze at 273 with 362
          -- cascade-killed children; the attempt-cap then permanently gave up on
          -- the region). That is why it was gated OFF.
          --
          -- THE FIX (parity restore): the sweep was the mechanism behind
          -- teleport object-loading parity (2019d6a3) = Firestorm's continuous
          -- requestCacheMisses drain. We re-arm it DEFAULT-ON but KILL-AWARE:
          -- the candidate filter now EXCLUDES any lid present in recentKillsRef
          -- (the 120s kill tombstone map written by handleKillObject). A
          -- tombstoned lid is one the sim has already killed/rotated-out, so it
          -- is exactly the id that would draw the content-erasing kill reply —
          -- excluding it closes the friendly-fire path. (handleKillObject also
          -- deletes killed lids from objRequestTimesRef, so most are already
          -- gone; the tombstone guard covers the race where a kill arrives
          -- between this map-build and the next, and where a lid was re-added.)
          do nowT <- getMonotonicTime
             unless (null newIDs) $
               atomicModifyIORef' objRequestTimesRef $ \m ->
                 (foldl' (\acc lid -> Map.insert lid (nowT, 1) acc) m newIDs, ())
             when objReReqEnabled $ do
               tombs <- readIORef recentKillsRef
               (stale, deadL) <- atomicModifyIORef' objRequestTimesRef $ \m ->
                 let cands  = sortOn (\(_, (t, _)) -> t)
                                [ (lid, ta) | (lid, ta@(t, a)) <- Map.toList m
                                            , nowT - t > 20.0
                                            , not (Map.member lid tombs) ]
                     (re, dead) = partition (\(_, (_, a)) -> a < objRequestMaxAttempts) cands
                     reL    = take 510 re
                     m1     = foldl' (\acc (lid, _) -> Map.delete lid acc) m dead
                     m2     = foldl' (\acc (lid, (_, a)) ->
                                        Map.insert lid (nowT, a + 1) acc) m1 reL
                 in (m2, (map fst reL, map fst dead))
               -- 2026-07-11 dead-list LEAK fix: gave-up lids must ALSO leave the
               -- in-flight dedup, else every future Cached probe for them is
               -- dropped and the object freezes for the session (paired with the
               -- CRC-changed bypass above; either alone closes the freeze, both
               -- together also heal the mirror-erased recovery channel).
               unless (null deadL) $
                 atomicModifyIORef' (ucRequestedIDs cfg) $ \s ->
                   (foldl' (flip Set.delete) s deadL, ())
               unless (null stale) $ do
                 putStrLn $ "[ObjReReq] re-requesting " ++ show (length stale)
                         ++ " objects un-arrived >20s"
                 hFlush stdout
                 mapM_ (sendRequestMultipleObjects cfg) (chunk 255 stale)

-- | [OBJREQ] wire experiments (2026-07-11 delivery-hole attack, handoff §7.2a).
-- OPENGIRL_CACHEMISS_TYPE overrides the CacheMissType byte (default 0 = full;
-- experiment: 1 = CRC).  Diagnostic knob for A/B-ing the dead reply loop, not a
-- feature gate.
{-# NOINLINE objReqCacheMissType #-}
objReqCacheMissType :: Word8
objReqCacheMissType = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_CACHEMISS_TYPE"
  pure $ case mv of Just "1" -> 1; _ -> 0

-- | Send RequestMultipleObjects (Medium #3) to request full data for cached objects.
sendRequestMultipleObjects :: UdpConfig -> [Word32] -> IO ()
sendRequestMultipleObjects cfg localIDs = do
  seq_ <- nextSeq cfg
  -- [OBJREQ] send trace: pairs with [OBJREQ-HIT] in objRequestArrived to decide
  -- whether the sim EVER answers these (the frozen-HUD delivery-hole question).
  putStrLn $ "[OBJREQ] sent n=" ++ show (length localIDs)
          ++ " missType=" ++ show objReqCacheMissType
          ++ " lids=" ++ show (take 8 localIDs)
  hFlush stdout
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0x03]   -- Medium message ID 3
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , [fromIntegral (length localIDs)]
        , concatMap (\lid -> [objReqCacheMissType] ++ packU32LE lid) localIDs  -- CacheMissType + LocalID
        ]
  sendCounted cfg packet
  pure ()

-- | Split a list into chunks of at most n elements.
chunk :: Int -> [a] -> [[a]]
chunk _ [] = []
chunk n xs = let (a, b) = splitAt n xs in a : chunk n b

-- | Handle ObjectUpdateCompressed (High 13).
-- Most common object delivery format. Sequential binary blob per Section 3 of reference.
handleObjectUpdateCompressed :: UdpConfig -> ByteString -> IO ()
handleObjectUpdateCompressed cfg payload = do
  if BS.length payload < 11
    then putStrLn "[UDP] ObjectUpdateCompressed: too short"
    else do
      let _regionHandle = getU64LE payload 0
          _timeDilation = getU16LE payload 8
          objCount = fromIntegral (BS.index payload 10) :: Int
      lidCollideSetRegion _regionHandle
      parseCompressedBlocks cfg (BS.drop 11 payload) objCount 0

-- | Parse consecutive compressed object blocks.
-- Each block: UpdateFlags(U32) + Data(Variable2: U16 len + blob)
parseCompressedBlocks :: UdpConfig -> ByteString -> Int -> Int -> IO ()
parseCompressedBlocks _cfg _bs 0 _parsed = pure ()
parseCompressedBlocks cfg bs remaining parsed = do
  -- Each block: UpdateFlags(4) + DataLen(2) + Data(DataLen)
  if BS.length bs < 6
    then pure ()
    else do
      let updFlags = getU32LE bs 0
          dataLen  = fromIntegral (getU16LE bs 4) :: Int
          rest     = BS.drop (6 + dataLen) bs
      if BS.length bs < 6 + dataLen
        then pure ()
        else do
          let dataBlob = BS.take dataLen (BS.drop 6 bs)
          -- Inspect raw field presence BEFORE parseCompressedBlob.  This keeps
          -- bit-clear, explicit zero, explicit nonzero, and bit-set truncation
          -- distinct even if the parser returns Nothing or stores parent zero.
          _ <- SAI.noteCompressedParent dataBlob
          case parseCompressedBlob updFlags dataBlob of
            Nothing ->
              parseCompressedBlocks cfg rest (remaining - 1) (parsed + 1)
            Just (obj, mLight, mAttachItemC) -> do
              selfParentNote cfg "compressed" obj
              -- Indirect-lighting P0: registry upsert/delete (compressed
              -- ExtraParams is always present, so absent == light off).
              primLightUpsert cfg obj mLight
              -- Animesh senders (lane-PET-B step 1.1): same wake as the full-update path.
              objAnimNoteUpdate (soFullID obj) (soLocalID obj)
              -- Patch 41-v3 (autonomous-geodiff 2026-05-22): message-type-asymmetry
              -- ROOT Layer 0 instrumentation. Log opcode 13 for 6650c45d UUID.
              when (BS.take 4 dataBlob == BS.pack [0x66, 0x50, 0xc4, 0x5d]) $
                System.IO.hPutStrLn System.IO.stderr
                  ("[OPCODE_LOG_13] uuid=6650c45d localId=" ++ show (soLocalID obj)
                   ++ " soRotX=" ++ show (soRotX obj)
                   ++ " soRotY=" ++ show (soRotY obj))
              -- Path 4 Component 1: record localId → UUID for terse lookup.
              -- Gated on markerActive (see handleObjectUpdate site): dead
              -- allocation when markers are off.
              when (markerActive cfg) $
                MS.recordObjectUuid (soLocalID obj) (uuidToString (soFullID obj))
              -- Item→object bridge (see attachItemFullIdRef / parseObjectBlocks).
              case mAttachItemC of
                Just itemId -> recordAttachItem cfg (soParentID obj) itemId (soFullID obj)
                Nothing     -> pure ()
              -- Force all lazy fields (see parseObjectBlocks for rationale)
              -- C++ scene graph: insert (flat memcpy, no lazy thunks)
              -- Shelter merge: if this object was sheltered pre-TP, merge cached appearance
              merged0 <- tryShelterMerge (ucSelfShelter cfg) obj
              -- Self-head-after-TP regression, Cause B (compressed path): overlay
              -- login-cached baked UUIDs onto the self body on a shelter miss.
              merged <- overlaySelfBakedTextures cfg merged0
              objWatchArrive "compressed" merged
              objRequestArrived cfg merged
              case ucSceneBuffer cfg of
                Just buf -> enqueueInsert buf merged
                Nothing  -> applySceneInsert merged
              parseCompressedBlocks cfg rest (remaining - 1) (parsed + 1)

-- | Parse the compressed data blob inside one ObjectUpdateCompressed block.
-- The blob starts at FullID (UpdateFlags was already read from the outer framing).
parseCompressedBlob :: Word32 -> ByteString -> Maybe (SceneObject, Maybe PrimLight, Maybe LLUUID)
parseCompressedBlob updFlags bs = do
  -- FullID(16) + LocalID(4) + PCode(1) + State(1) + CRC(4) + Material(1) +
  -- ClickAction(1) + Scale(12) + Position(12) + Rotation(12) + SpecialCode(4) +
  -- OwnerID(16) = 84 bytes
  guard (BS.length bs >= 84)
  let fullId     = case uuidFromBytes (BS.take 16 bs) of
                     Just u  -> u
                     Nothing -> nullUUID
      localId    = getU32LE bs 16
      pcode      = BS.index bs 20
      state      = BS.index bs 21
      _crc       = getU32LE bs 22
      material   = BS.index bs 26
      clickAct   = BS.index bs 27
      scaleX     = wordToFloat (getU32LE bs 28)
      scaleY     = wordToFloat (getU32LE bs 32)
      scaleZ     = wordToFloat (getU32LE bs 36)
      px         = wordToFloat (getU32LE bs 40)
      py         = wordToFloat (getU32LE bs 44)
      pz         = wordToFloat (getU32LE bs 48)
      -- Rotation: compressed quaternion (3 floats, W reconstructed)
      rx         = wordToFloat (getU32LE bs 52)
      ry         = wordToFloat (getU32LE bs 56)
      rz         = wordToFloat (getU32LE bs 60)
      t          = 1.0 - rx*rx - ry*ry - rz*rz
      -- NaN-SAFE W RECONSTRUCTION -- see the long note at the 60-byte decoder.
      -- Non-finite t must NOT be rewritten to a clean 0 while its siblings stay
      -- NaN; all four travel together to the wire probe. Byte-identical for
      -- finite t.
      rw         = if t > 0 || nhBad t then sqrt t else 0
      specCode   = getU32LE bs 64
      _ownerId   = BS.take 16 (BS.drop 68 bs)

  -- Parse conditional fields based on SpecialCode bits
  let off0 = 84

  -- 1. AngularVelocity (bit 7 = 0x80): 3x F32 = 12 bytes
  let (avx, avy, avz, off1) =
        if specCode `testBit` 7 && BS.length bs >= off0 + 12
        then ( wordToFloat (getU32LE bs off0)
             , wordToFloat (getU32LE bs (off0 + 4))
             , wordToFloat (getU32LE bs (off0 + 8))
             , off0 + 12 )
        else (0, 0, 0, off0)

  -- 2. ParentID (bit 5 = 0x20): U32 = 4 bytes
  let (parentId, off2) =
        if specCode `testBit` 5 && BS.length bs >= off1 + 4
        then (getU32LE bs off1, off1 + 4)
        else (0, off1)

  -- 3. TreeData (bit 1 = 0x02): U8 = 1 byte — for legacy trees this is the species index.
  (treeDataByteC, off3) <- if specCode `testBit` 1
          then do guard (BS.length bs > off2)
                  pure (BS.index bs off2, off2 + 1)
          else if specCode `testBit` 0
               -- ScratchPad (bit 0 = 0x01): Var1
               then do o <- skipVar1 bs off2
                       pure (0, o)
               else pure (0, off2)
  -- Legacy tree: overload soState to carry the species (grass keeps its State byte).
  let effState = if pcode == 0xFF then treeDataByteC else state

  -- 4. Text + TextColor (bit 2 = 0x04): null-term string + 4 bytes RGBA
  (off4, hoverText) <- if specCode `testBit` 2
          then do -- null-terminated string + TextColor
                  let findNull i
                        | i >= BS.length bs = Nothing
                        | BS.index bs i == 0 = Just (i + 1)
                        | otherwise = findNull (i + 1)
                  afterStr <- findNull off3
                  guard (BS.length bs >= afterStr + 4)
                  -- [HOVERTEXT] COPY + force the bytes at parse (the blackholing rule).
                  let !txt = BS.copy (BS.take (afterStr - 1 - off3) (BS.drop off3 bs))
                      !rgba = getU32LE bs afterStr
                  pure (afterStr + 4, Just (txt, rgba))
          -- [HOVERTEXT] A compressed update is the object's full state, so no 0x04 = no text = CLEAR.
          -- (Checked against the Blue Moon replay: the set/clear counters must not flip-flop.)
          else pure (off3, Just (BS.empty, 0))

  -- 5. MediaURL (bit 9 = 0x200): null-terminated string
  off5 <- if specCode `testBit` 9
          then do let findNull i
                        | i >= BS.length bs = Nothing
                        | BS.index bs i == 0 = Just (i + 1)
                        | otherwise = findNull (i + 1)
                  findNull off4
          else pure off4

  -- 6. Particles (bit 3 = 0x08): retain exact legacy payload.
  let particleBlock = if specCode `testBit` 3 then Just (BS.take 86 (BS.drop off5 bs)) else Nothing
  let off6 = if specCode `testBit` 3
             then off5 + 86
             else off5
  guard (BS.length bs >= off6)

  -- 7. ExtraParams: ALWAYS present (U8 count + typed blocks)
  guard (BS.length bs > off6)
  let epCountByte = BS.index bs off6
  off7 <- if epCountByte == 0
          then pure (off6 + 1)  -- just the count byte
          else do
            -- Parse through ExtraParams entries
            let skipEPs curOff 0 = pure curOff
                skipEPs curOff n = do
                  guard (BS.length bs >= curOff + 6)
                  let epSize = fromIntegral (getU32LE bs (curOff + 2)) :: Int
                  guard (BS.length bs >= curOff + 6 + epSize)
                  skipEPs (curOff + 6 + epSize) (n - 1)
            skipEPs (off6 + 1) (fromIntegral epCountByte :: Int)
  let epBlob = BS.take (off7 - off6 - 1) (BS.drop (off6 + 1) bs)
      (meshUUID, isSculptMap, sculptID, sculptTy0, renderMats, targetOmega, mLight) = parseExtraParamsCounted localId epCountByte epBlob
      -- ANIMESH (lane D): the count byte was consumed above; epBlob is the body.
      sculptTy = markAnimeshSculptType
                   (extraParamsAnimesh (fromIntegral epCountByte) epBlob)
                   isSculptMap parentId state sculptTy0

  -- 8. Sound (bit 4 = 0x10): UUID(16) + Gain(F32) + Flags(U8) + Radius(F32) = 25 bytes
  let (soundUUID, soundGain, soundFlags, soundRadius, off8) =
        if specCode `testBit` 4
        then let mSndId = uuidFromBytes (BS.take 16 (BS.drop off7 bs))
                 sndG   = getF32LE bs (off7 + 16)
                 sndF   = BS.index bs (off7 + 20)
                 sndR   = getF32LE bs (off7 + 21)
                 sndUUID = case mSndId of
                             Just sid | not (isNull sid) -> Just sid
                             _ -> Nothing
             in (sndUUID, sndG, sndF, sndR, off7 + 25)
        else (Nothing, 0, 0, 0, off7)
  guard (BS.length bs >= off8)

  -- 9. NameValue (bit 8 = 0x100): null-terminated string
  off9 <- if specCode `testBit` 8
          then do let findNull i
                        | i >= BS.length bs = Nothing
                        | BS.index bs i == 0 = Just (i + 1)
                        | otherwise = findNull (i + 1)
                  findNull off8
          else pure off8
  -- Sniff AttachItemID from the NameValue blob (item→object bridge; same purpose
  -- as the full-ObjectUpdate path — see attachItemFullIdRef). off8 is bounds-
  -- guarded above; takeWhile is self-bounding. ~free when bit 8 is clear.
  let nvBlobC      = if specCode `testBit` 8
                       then BS.takeWhile (/= 0) (BS.drop off8 bs)
                       else BS.empty
      mAttachItemC = parseAttachItemID nvBlobC

  -- Unconditional tail: PathParams(16) + ProfileParams(7) + TextureEntry(Var2)
  guard (BS.length bs >= off9 + 23)
  -- PathParams: 16 bytes
  let pathCurve    = BS.index bs off9
      pathBegin    = getU16LE bs (off9 + 1)
      pathEnd      = getU16LE bs (off9 + 3)
      pathScaleX   = BS.index bs (off9 + 5)
      pathScaleY   = BS.index bs (off9 + 6)
      pathShearX   = toS8 (BS.index bs (off9 + 7))
      pathShearY   = toS8 (BS.index bs (off9 + 8))
      pathTwist    = toS8 (BS.index bs (off9 + 9))
      pathTwistB   = toS8 (BS.index bs (off9 + 10))
      pathRadOff   = toS8 (BS.index bs (off9 + 11))
      pathTaperX   = toS8 (BS.index bs (off9 + 12))
      pathTaperY   = toS8 (BS.index bs (off9 + 13))
      pathRevs     = BS.index bs (off9 + 14)
      pathSkew     = toS8 (BS.index bs (off9 + 15))
  -- ProfileParams: 7 bytes (starting at off9 + 16)
  let profCurve    = BS.index bs (off9 + 16)
      profBegin    = getU16LE bs (off9 + 17)
      profEnd      = getU16LE bs (off9 + 19)
      profHollow   = getU16LE bs (off9 + 21)
      off10 = off9 + 23

  -- TextureEntry: S32 LE length prefix (4 bytes, NOT 2 — compressed format differs from standard)
  guard (BS.length bs >= off10 + 4)
  let teLen = fromIntegral (getU32LE bs off10) :: Int
      off11 = off10 + 4 + teLen
  guard (BS.length bs >= off11)
  let teBlob = BS.take teLen (BS.drop (off10 + 4) bs)
      -- Parse the TE blob ONCE for both the face list and UUID list (perf:
      -- two separate parseTextureIDs/parseTextureEntry calls each rebuilt the
      -- full 45-record list — the #1 per-object ObjectUpdate allocator).
      (texFaces, texIDs) = if teLen > 0 then parseTextureEntryWithIDs teBlob else ([], [])

  -- Compressed TextureAnim follows TE with a U32 byte count when bit6 is set.
  -- Without the bit the object has no animation: an empty block, which ends one that is running. Compared with the
  -- Second Life Viewer, indra/newview/llvovolume.cpp:504-528, commit 6ecec638.
  textureAnimBlock <- if specCode `testBit` 6 then do
    guard (BS.length bs >= off11+4)
    let n=fromIntegral(getU32LE bs off11) :: Int
    guard (n <= BS.length bs-off11-4)
    pure (Just (BS.take n (BS.drop(off11+4) bs)))
   else pure (Just BS.empty)

  let volParams = VolumeParams
        { vpPathCurve       = pathCurve
        , vpProfileCurve    = profCurve
        , vpPathBegin       = pathBegin
        , vpPathEnd         = pathEnd
        , vpPathScaleX      = pathScaleX
        , vpPathScaleY      = pathScaleY
        , vpPathShearX      = pathShearX
        , vpPathShearY      = pathShearY
        , vpPathTwist       = pathTwist
        , vpPathTwistBegin  = pathTwistB
        , vpPathRadiusOffset = pathRadOff
        , vpPathTaperX      = pathTaperX
        , vpPathTaperY      = pathTaperY
        , vpPathRevolutions = pathRevs
        , vpPathSkew        = pathSkew
        , vpProfileBegin    = profBegin
        , vpProfileEnd      = profEnd
        , vpProfileHollow   = profHollow
        }

  -- [NANHUNT] wire sample point, compressed ObjectUpdate. Same reasoning as the
  -- full path: these are raw 'wordToFloat' bit reinterpretations, so a
  -- non-finite reading here means the NaN ARRIVED rather than being born.
  let rxN = nanhuntInject localId rx
  -- Same treatment as the full path: TargetOmega multiply guarded, angvel
  -- positive-control hook, ALL-FOUR-OR-NONE rotation sanitise after the sample.
  let avxE = case targetOmega of
               Just (tax,_,_,sr,g) -> nanhuntOmegaMul "wire-compressed" localId "x" tax sr g
               Nothing             -> avx
      avyE = case targetOmega of
               Just (_,tay,_,sr,g) -> nanhuntOmegaMul "wire-compressed" localId "y" tay sr g
               Nothing             -> avy
      avzE = case targetOmega of
               Just (_,_,taz,sr,g) -> nanhuntOmegaMul "wire-compressed" localId "z" taz sr g
               Nothing             -> avz
      avxI = nanhuntInjectAngVel localId avxE avyE avzE
      (rxS, ryS, rzS, rwS) = nanhuntSanitizeRot "wire-compressed" localId rxN ry rz rw
  let obj = nanhuntWire "wire-compressed" localId pcode
        [ ("rx", rxN), ("ry", ry), ("rz", rz), ("rw", rw)
        , ("px", px), ("py", py), ("pz", pz)
        , ("sx", scaleX), ("sy", scaleY), ("sz", scaleZ)
        , ("avx", avx), ("avy", avy), ("avz", avz)
        ] $ SceneObject
        { soLocalID     = localId
        , soFullID      = fullId
        , soPCode       = pcode
        , soMaterial    = material
        , soClickAction = clickAct
        , soState       = effState
        , soParentID    = parentId
        , soUpdateFlags = updFlags
        , soScaleX      = scaleX
        , soScaleY      = scaleY
        , soScaleZ      = scaleZ
        , soPosX        = px
        , soPosY        = py
        , soPosZ        = pz
        , soRotX        = rxS
        , soRotY        = ryS
        , soRotZ        = rzS
        , soRotW        = rwS
        , soVelX        = 0
        , soVelY        = 0
        , soVelZ        = 0
        , soAngVelX     = avxI
        , soAngVelY     = avyE
        , soAngVelZ     = avzE
        , soVolume      = volParams
        , soTextureIDs  = texIDs
        , soFaceData    = texFaces
        , soMeshID      = meshUUID
        , soIsSculpt    = isSculptMap
        , soSculptID    = sculptID
        , soSculptType  = sculptTy
        , soRenderMaterials = renderMats
        , soGLTFOverrides = Map.empty
        , soSoundUUID   = soundUUID
        , soSoundGain   = soundGain
        , soSoundFlags  = soundFlags
        , soReflectionExtraParams = Just (BS.cons epCountByte epBlob)
        , soTextureAnimBlock = textureAnimBlock
        , soParticleBlock = particleBlock
        , soHoverText = hoverText
        , soSoundRadius = soundRadius
        }

  pure (obj, mLight, mAttachItemC)

-- | Handle AgentMovementComplete (Low #250).
-- AgentData: AgentID(16) SessionID(16) | Data: Position(12 = Vec3) LookAt(12 = Vec3) RegionHandle(8) Timestamp(4)
handleAgentMovementComplete :: UdpConfig -> ByteString -> IO ()
handleAgentMovementComplete cfg payload = do
  putStrLn "[TP] AgentMovementComplete received"
  -- [RESTART] region-entry epoch. Deliberately BEFORE the length check: a short
  -- packet still means we entered a region, and an instrument that only fires on
  -- well-formed packets cannot witness the malformed-arrival case.
  regionEntryMark
  let len = BS.length payload
  -- AgentData=32, Position=12, LookAt=12, RegionHandle=8, Timestamp=4 = 68
  if len < 68
    then putStrLn $ "[UDP] AgentMovementComplete: short (" ++ show len ++ " bytes)"
    else do
      let px = getF32LE payload 32
          py = getF32LE payload 36
          pz = getF32LE payload 40
          lx = getF32LE payload 44
          ly = getF32LE payload 48
          _lz = getF32LE payload 52
          rh = getU64LE payload 56
      writeIORef (ucRegionHandle cfg) rh
      -- Update camera to new position
      atomically $ writeTVar (ucCameraSL cfg) (px, py, pz, lx, ly, 0)
      putStrLn $ "[UDP] AgentMovementComplete: pos=(" ++ show px ++ "," ++ show py ++ "," ++ show pz ++ ")"
      -- [TERRAIN-CACHE] bind the terrain buffer to this region: a return
      -- starts from the region's cached heightfield (Viewer.Terrain).
      noteTerrainRegion (ucTerrainState cfg) rh

-- | CENSUS-V2 (2026-07-27): ELEMENT COUNTS of the circuit's LID-KEYED and
-- UUID-keyed long-lived maps, for the @[RETAINER-CENSUS]@ line in
-- "Viewer.Frame.PerfTrace".
--
-- Three of the four live at MODULE level ('unsafePerformIO' CAF IORefs), which is
-- why they need a reader here: nothing outside this module can name them, and
-- they are invisible to any context-based audit — they appear in no
-- 'TeleportContext' field, no 'PerfTraceCtx' field, and no constructor argument
-- list. A container that no ownership record mentions is exactly the kind that
-- gets missed, and the v1 census missed all of them.
--
-- COST: three O(1) 'Data.Map'/'Data.Set' sizes plus one; no traversal, no
-- allocation. Read-only.
--
-- WHAT EACH ROW MEANS (mutation-site audit, 2026-07-27):
--
--   reqIDs       'ucRequestedIDs' :: Set Word32. Every LID ever requested from
--                the sim this region (dedup for cache misses). No per-key delete;
--                emptied ONLY by 'resetForTeleport'. Its steady-state size is the
--                honest count of distinct LIDs the region has shown us, so it is
--                the best available DENOMINATOR for every other lid-keyed map in
--                the census: a lid-keyed map larger than 'reqIDs' is holding keys
--                from a PREVIOUS region.
--   objReqTimes  'objRequestTimesRef' :: Map Word32 (Double, Int). Per-LID request
--                time + attempt count. Cleared only by 'resetForTeleport'.
--                Explicitly cleared there with the comment "old-region lids must
--                not be sprayed at the new sim", i.e. its cross-region carry was
--                already recognised as a defect once.
--   attachBridge 'attachItemFullIdRef' :: Map LLUUID LLUUID. The attachment
--                item->object bridge. DELIBERATELY SURVIVES TELEPORT (its own
--                haddock says so: a post-TP detach must still resolve), bounded
--                only by the soft 'attachBridgeCap' of 8192. Carried as the
--                census's declared TP-SURVIVOR row: it is the one container here
--                that SHOULD NOT drop across a TP, so it doubles as a shape check
--                on the @[TP-CLEAR]@ readings — if everything drops including
--                this one, the clear is wider than the code says.
--
-- REJECTED, with reasons, so the next reader does not re-derive them:
-- 'objWatchLidsRef' is populated only from an explicit env-var watch list, so in
-- a normal run it is permanently empty — a witness that cannot move (see the
-- doc note in "Viewer.Frame.PerfTrace"). 'recentKillsRef' and 'cachedProbeCrcRef'
-- are lid-keyed but hold a Double / a Word32 respectively and are BOTH swept
-- (120 s TTL) or TP-cleared, so they are bounded by construction and cannot carry
-- GB-scale mass; they are logged at their clear sites by @[TP-CLEAR]@ instead,
-- where a failure-to-drop is still visible. 'ucPrimLights' is bounded by the
-- region's light-emitting prims and TP-cleared. The 'SceneBuffer' queue is a
-- BOUNDED 'TBQueue' — its depth cannot ratchet by construction, and reading it
-- would cost an STM transaction on the census path.
{-# INLINE udpCircuitCensus #-}
udpCircuitCensus :: UdpConfig -> IO [(String, Int)]
udpCircuitCensus cfg = do
  reqN  <- Set.size <$> readIORef (ucRequestedIDs cfg)
  reqTN <- Map.size <$> readIORef objRequestTimesRef
  brdgN <- Map.size <$> readIORef attachItemFullIdRef
  pure [ ("reqIDs",       reqN)
       , ("objReqTimes",  reqTN)
       , ("attachBridge", brdgN)
       ]

-- | Reset UdpConfig state for teleport to new sim.
-- Swaps the socket, resets sequence counter, clears pending acks,
-- clears scene graph, and marks circuit alive.
resetForTeleport :: UdpConfig -> NS.Socket -> IO ()
resetForTeleport cfg newSock = do
  -- R2-05: swap the socket, THEN close the old one. Swapping FIRST is load-bearing — the old
  -- recv thread is blocked in `recv` on the old socket; closing makes that recv throw, which the
  -- loop catches (`try` @ recv) and routes through the swap-check (`ucSocketRef` now /= the
  -- thread's cached socket, see `loop`) to a CLEAN exit. So closing both reclaims the fd
  -- immediately AND terminates the lingering old recv thread — vs the old "let GC handle it"
  -- which leaked the fd per TP and parked the thread until a stray packet (the try+swap-check
  -- already make the close safe). Guard old/=new so we never close the just-installed socket.
  oldSock <- readIORef (ucSocketRef cfg)
  writeIORef (ucSocketRef cfg) newSock
  when (oldSock /= newSock) $ do
    _ <- try (NS.close oldSock) :: IO (Either SomeException ())
    pure ()
  -- Reset sequence to 3 (1=UseCircuitCode, 2=CompleteAgentMovement already sent)
  writeIORef (ucSeqRef cfg) 3
  writeIORef (ucPendingAcks cfg) []
  writeIORef (ucHandshakeDone cfg) False
  now <- getCurrentTime
  writeIORef (ucLastPacketTime cfg) now
  atomically $ writeTVar (ucCircuitAlive cfg) True
  _ <- CH.circuitHealthReset (ucCircuitHealth cfg)
  -- The scene half is shared with the replay TP path (F1, 2026-09-29): resetSceneStateForTeleport.
  resetSceneStateForTeleport cfg

-- | The SCENE half of resetForTeleport: every region-scoped lid map, the scene buffer, the C++ scene graph and the
-- region terrain. No socket, sequence, ack, handshake or circuit-liveness state, so a REPLAY can run it on a
-- replayed teleport (F1, lane A 2026-09-29): without it a TP replay keeps the old region in a lid-keyed scene.
{-# INLINE resetSceneStateForTeleport #-}
resetSceneStateForTeleport :: UdpConfig -> IO ()
resetSceneStateForTeleport cfg = do
  lidCollideSceneClear "tp-reset"
  -- [TP-CLEAR] PRE-CLEAR SIZES (CENSUS-V2, 2026-07-27) — the circuit half.
  -- Emitted BEFORE the writeIORef wipes below, so the number printed is what the
  -- container HELD at the moment of the clear. Pair it with the same container's
  -- row in the NEXT [RETAINER-CENSUS] window (one per 9000 frames): a container
  -- that shows a pre-clear size here and a comparable size there has REFILLED
  -- (clear + census both live, normal); one that shows a pre-clear size here and
  -- a size that never dropped is the CONVICTION — the clear did not reach the
  -- generation the census is counting. Unconditional and outside any env gate,
  -- for the same reason the census is (three gated witnesses failed this week by
  -- being off in the arm that mattered).
  do preReq   <- Set.size <$> readIORef (ucRequestedIDs cfg)
     preCrc   <- Map.size <$> readIORef cachedProbeCrcRef
     preReqT  <- Map.size <$> readIORef objRequestTimesRef
     preLight <- Map.size <$> readIORef (ucPrimLights cfg)
     preKills <- Map.size <$> readIORef recentKillsRef
     preBrdg  <- Map.size <$> readIORef attachItemFullIdRef
     putStrLn $ "[TP-CLEAR] site=reset"
             ++ " reqIDs=" ++ show preReq
             ++ " probeCrc=" ++ show preCrc
             ++ " objReqTimes=" ++ show preReqT
             ++ " primLights=" ++ show preLight
             ++ " recentKills=" ++ show preKills
             ++ " attachBridge(KEPT)=" ++ show preBrdg
     hFlush stdout
  writeIORef (ucRequestedIDs cfg) Set.empty
  writeIORef cachedProbeCrcRef Map.empty  -- CRC probe memory resets with the dedup
  -- [TP-NUDGE] clear any in-flight post-TP nudge yaw override at TP-START. A
  -- bounded nudge burst from the PRIOR TP can still be oscillating ucNudgeYaw
  -- when a rapid second TP fires; without this clear the last frozen yaw would
  -- carry a stale outbound-camera offset into the new sim's reconnect window
  -- (~6s before the post-TP driver re-inits it). The OpenGirl-side nudge state
  -- refs are reset at TP-start in the TeleportHandler.
  atomically $ writeTVar (ucNudgeYaw cfg) Nothing
  writeIORef objRequestTimesRef Map.empty  -- C2: old-region lids must not be sprayed at the new sim
  -- Indirect-lighting P0: old-region prim lights die with the region — the new
  -- sim reuses localIDs, and a stale entry would light the wrong object.
  writeIORef (ucPrimLights cfg) Map.empty
  -- 2026-06-10 TP-flush fix: drain the SceneBuffer BEFORE sceneClear. The
  -- queue holds old-region ops whose post-clear replay re-inserted 273
  -- TestVenue-lid debris objects into the empty spaceship mirror (and old kills
  -- can erase new-region lids). See flushSceneBuffer for the full rationale.
  case ucSceneBuffer cfg of
    Just sb -> do
      nFlushed <- flushSceneBuffer sb
      when (nFlushed > 0) $ do
        putStrLn $ "[TP] flushed " ++ show nFlushed ++ " stale scene-buffer ops"
        hFlush stdout
    Nothing -> resetParticlePublication
  -- Cross-region lid spaces collide: kill tombstones must not survive a TP
  -- (post-TP [Rezz] hits were old-region tombstones matching new-region lids).
  writeIORef recentKillsRef Map.empty
  SAI.resetCompressedParentHistory
  -- C++ scene graph: clear — old region's objects are invalid
  sceneClear
  -- Clear region heightmap: new region's LayerData will repopulate.
  -- Engine GPU keeps the previous heightmap until the first full fill of the
  -- new region lands (acceptable short-lived staleness during TP gap).
  clearRegionTerrain (ucTerrainState cfg)
  -- Defensive re-apply of the terrain world-origin offset for the new
  -- region's VB. Engine `_worldOrigin` persists across TPs; making this
  -- explicit at each TP is the hook point for future cross-region
  -- visibility (derive offset from new regionHandle).
  resetTerrainForNewRegion (ucTerrainState cfg)
  putStrLn "[TP] State reset for new sim"
  hFlush stdout

-- ============================================================
-- Teleport Message Handlers
-- ============================================================

-- | Handle TeleportStart (Low #65). Informational — teleport has begun.
handleTeleportStart :: UdpConfig -> ByteString -> IO ()
handleTeleportStart _cfg payload = do
  teleportRequestClear  -- sim acknowledged the TP: the [TP-WEDGE] witness stands down
  let flags = if BS.length payload >= 4 then getU32LE payload 0 else 0
      msg = "[UDP] TeleportStart: flags=0x" ++ hexU32 flags
  putStrLn msg >> hFlush stdout

-- | Handle TeleportProgress (Low #66). Status update during teleport.
-- AgentData: AgentID(16) | Info: TeleportFlags(4) + Message(var1)
handleTeleportProgress :: UdpConfig -> ByteString -> IO ()
handleTeleportProgress _cfg payload = do
  let len = BS.length payload
  if len < 21
    then putStrLn "[UDP] TeleportProgress: too short"
    else do
      let flags = getU32LE payload 16
          msgLen = fromIntegral (BS.index payload 20) :: Int
          msg = if len >= 21 + msgLen
                then utf8Decode (BS.take msgLen (BS.drop 21 payload))
                else ""
      putStrLn $ "[UDP] TeleportProgress: flags=0x" ++ hexU32 flags ++ " msg=" ++ filter (/= '\0') msg
      hFlush stdout

-- | Handle TeleportFailed (Low #74). Body per the public message template:
-- Info { AgentID(16), Reason Variable 1 } + AlertInfo Variable { Message
-- Variable 1, ExtraParams Variable 1 }, decoded by the pure
-- decodeTeleportFailedBody (TeleportFailurePolicy; the gate fixture checks it).
-- The callback gets (display reason, alert token), the same pair as the EQG path.
handleTeleportFailed :: UdpConfig -> ByteString -> IO ()
handleTeleportFailed cfg payload = do
  teleportRequestClear  -- [TP-NOREPLY] the sim answered (a failure is an answer), whatever the body holds
  if BS.length payload < 17
    then putStrLn "[UDP] TeleportFailed: too short"
    else do
      let clean = filter (/= '\0') . utf8Decode
          (reason, alertToken) = case decodeTeleportFailedBody payload of
            Just (r, a) -> (clean r, clean a)
            Nothing     -> ("unknown", "")
          displayReason = selectTeleportFailureReason reason alertToken
      putStrLn $ "[UDP] TeleportFailed: " ++ reason ++ " alert=" ++ show alertToken
      hFlush stdout
      cb <- readIORef (ucOnTeleportFailed cfg)
      cb displayReason alertToken

-- | Handle TeleportFinish (Low #69). Critical — contains new sim connection info.
-- Info: AgentID(16) + LocationID(4) + SimIP(4,BE) + SimPort(2,BE) + RegionHandle(8,LE)
--       + SeedCapability(var2) + SimAccess(1) + TeleportFlags(4,LE)
handleTeleportFinish :: UdpConfig -> ByteString -> IO ()
handleTeleportFinish cfg payload = do
  teleportRequestClear
  let len = BS.length payload
  -- Minimum: 16+4+4+2+8+2 = 36 bytes before seed cap content
  if len < 36
    then putStrLn $ "[UDP] TeleportFinish: too short (" ++ show len ++ " bytes)"
    else do
      let -- SimIP at offset 20: 4 bytes network byte order (big-endian)
          ip0 = BS.index payload 20
          ip1 = BS.index payload 21
          ip2 = BS.index payload 22
          ip3 = BS.index payload 23
          simIp = show ip0 ++ "." ++ show ip1 ++ "." ++ show ip2 ++ "." ++ show ip3
          -- SimPort at offset 24: 2 bytes big-endian (network byte order)
          simPort = (fromIntegral (BS.index payload 24) `shiftL` 8)
                .|. fromIntegral (BS.index payload 25) :: Word16
          -- RegionHandle at offset 26: 8 bytes LE
          regionHandle = getU64LE payload 26
          -- SeedCapability at offset 34: Variable2 (2-byte LE length prefix + string)
          seedLen = fromIntegral (getU16LE payload 34) :: Int
          seedCap = if len >= 36 + seedLen
                    then filter (/= '\0') $ utf8Decode (BS.take seedLen (BS.drop 36 payload))
                    else ""
          afterSeed = 36 + seedLen
          -- SimAccess: 1 byte after seed cap
          simAccess = if len > afterSeed then BS.index payload afterSeed else 0
          -- TeleportFlags: 4 bytes LE after sim access
          tpFlags = if len >= afterSeed + 5 then getU32LE payload (afterSeed + 1) else 0
      let msg = "[UDP] TeleportFinish: sim=" ++ simIp ++ ":" ++ show simPort
                ++ " handle=" ++ show regionHandle
                ++ " seedCap=" ++ take 50 seedCap ++ "..."
                ++ " access=" ++ show simAccess
                ++ " flags=0x" ++ hexU32 tpFlags
      putStrLn msg >> hFlush stdout
      cb <- readIORef (ucOnTeleportFinish cfg)
      cb simIp simPort regionHandle seedCap simAccess tpFlags

-- | Handle TeleportLocal (Medium #156). Same-region teleport completion.
-- Info: AgentID(16) + LocationID(4) + Position(12) + LookAt(12) + TeleportFlags(4)
handleTeleportLocal :: UdpConfig -> ByteString -> IO ()
handleTeleportLocal cfg payload = do
  teleportRequestClear
  let len = BS.length payload
  if len < 48
    then putStrLn $ "[UDP] TeleportLocal: too short (" ++ show len ++ " bytes)"
    else do
      let px = getF32LE payload 20
          py = getF32LE payload 24
          pz = getF32LE payload 28
          lx = getF32LE payload 32
          ly = getF32LE payload 36
          lz = getF32LE payload 40
          flags = getU32LE payload 44
      putStrLn $ "[UDP] TeleportLocal: pos=(" ++ show px ++ "," ++ show py ++ "," ++ show pz ++ ")"
                ++ " lookat=(" ++ show lx ++ "," ++ show ly ++ "," ++ show lz ++ ")"
                ++ " flags=0x" ++ hexU32 flags
      hFlush stdout
      -- Update camera position for local TP
      atomically $ writeTVar (ucCameraSL cfg) (px, py, pz, lx, ly, 0)
      cb <- readIORef (ucOnTeleportLocal cfg)
      cb px py pz lx ly lz flags

-- | Handle StartPingCheck (High 1). Reply with CompletePingCheck (High 2).
handleStartPingCheck :: UdpConfig -> ByteString -> IO ()
handleStartPingCheck cfg payload = do
  if BS.length payload < 1
    then pure ()
    else do
      let pingId = BS.index payload 0
      seq_ <- nextSeq cfg
      let packet = BS.pack $ concat
            [ [0x00]
            , packU32BE seq_
            , [0]
            , [0x02]
            , [pingId]
            ]
      sendCounted cfg packet
      pure ()

-- | Handle LayerData (High 11): terrain/wind/cloud/water patches.
-- Wire layout (post-zerocode): u8 LayerID.Type, u16-LE LayerData.Data length,
-- then <Data>. Data begins with a 4-byte group header
-- (u16 stride, u8 patchSize, u8 layerType) followed by a bitstream of
-- patch headers + DCT coefficients terminated by END_OF_PATCHES (97).
--
-- Stage 2c: for LAND patches (0x10, size 16×16), run the full
-- decodePatchGroupHeader → decodePatchHeader-loop → decodePatch →
-- decompressPatch16 → applyPatchAt pipeline, then poke the engine with the
-- assembled region heightmap once full coverage (256 patches) is reached.
-- Non-LAND layer types are logged only (Stage B does not handle them).
-- 32×32 LAND_EXTENDED is logged + skipped (size-32 IDCT not ported).
{-# NOINLINE handleLayerData #-}
handleLayerData :: UdpConfig -> ByteString -> IO ()
handleLayerData cfg payload = do
  let len = BS.length payload
  if len < 3
    then putStrLn $ "[LAYER] short payload: " ++ show len ++ " bytes"
    else do
      let layerType = BS.index payload 0
          dataLen = fromIntegral (getU16LE payload 1) :: Int
          dataStart = 3
          dataAvail = len - dataStart
          -- Wire codes are ASCII chars, matching FS indra/newview/llvlmanager.cpp:
          --   LAND='L' (0x4c), WIND='7' (0x37), CLOUD='8' (0x38), WATER='W' (0x57);
          --   AURORA_LAND='M' (0x4d, 32x32 patches), AURORA_WIND='9' (0x39),
          --   AURORA_CLOUD=':' (0x3a), AURORA_WATER='X' (0x58).
          layerName = case layerType of
            0x4c -> "LAND"
            0x4d -> "LAND_EXTENDED"
            0x37 -> "WIND"
            0x39 -> "WIND_EXTENDED"
            0x38 -> "CLOUD"
            0x3a -> "CLOUD_EXTENDED"
            0x57 -> "WATER"
            0x58 -> "WATER_EXTENDED"
            _    -> "UNKNOWN"
      if dataLen > dataAvail || dataLen < 4
        then putStrLn $ "[LAYER] " ++ layerName ++ " (0x" ++ hexByte layerType
                     ++ ") declaredLen=" ++ show dataLen
                     ++ " avail=" ++ show dataAvail
                     ++ " — short or malformed"
        else do
          let dataBlob = BS.take dataLen (BS.drop dataStart payload)
          case layerType of
            0x4c -> decodeLandPatches cfg dataBlob dataLen False
            0x4d -> decodeLandPatches cfg dataBlob dataLen True
            _ -> do
              let stride    = getU16LE payload (dataStart + 0)
                  patchSize = BS.index payload (dataStart + 2)
                  groupType = BS.index payload (dataStart + 3)
              putStrLn $ "[LAYER] " ++ layerName ++ " (0x" ++ hexByte layerType
                       ++ ") bytes=" ++ show dataLen
                       ++ " stride=" ++ show stride
                       ++ " patchSize=" ++ show patchSize
                       ++ " groupType=0x" ++ hexByte groupType

-- | LAND (0x4c) / AURORA_LAND (0x4d): decode group header + iterate patch
-- headers + DCT coefficients, blit each decoded N×N patch into the region
-- heightmap, and trigger engine re-upload once full coverage is reached.
-- `isLarge` toggles between the size-16 normal path (stock SL) and the
-- size-32 Aurora path. The two paths share structure; only the DCT size,
-- patchID bit layout, and decompressPatch variant differ.
decodeLandPatches :: UdpConfig -> ByteString -> Int -> Bool -> IO ()
decodeLandPatches cfg dataBlob dataLen isLarge = do
  let terrainSt = ucTerrainState cfg
      br0       = PC.mkBitReader dataBlob
      (pgh, br1) = PC.decodePatchGroupHeader br0
      patchSize = PC.pghPatchSize pgh
      opcode    = if isLarge then "0x4d" else "0x4c"
      expected  = if isLarge then 32 else 16 :: Word8
  if patchSize /= expected
    then putStrLn $ "[LAYER] LAND (" ++ opcode ++ ") bytes=" ++ show dataLen
                 ++ " UNSUPPORTED patchSize=" ++ show patchSize
                 ++ " (expected " ++ show expected ++ ") — skipping"
    else do
      result <- try (evaluate =<< loopPatches terrainSt isLarge 0 br1)
      case (result :: Either SomeException Int) of
        Left e  -> putStrLn $ "[LAYER] LAND (" ++ opcode ++ ") decode threw: "
                           ++ show e
        Right n -> do
          total <- terrainPatchCount terrainSt
          putStrLn $ "[LAYER] LAND (" ++ opcode ++ ") bytes=" ++ show dataLen
                  ++ " stride=" ++ show (PC.pghStride pgh)
                  ++ " patchSize=" ++ show patchSize
                  ++ " decoded=" ++ show n
                  ++ " regionTotal=" ++ show total ++ "/256"
          maybeUploadReal terrainSt

-- | Read successive patch headers until END_OF_PATCHES, decoding each patch
-- and blitting it into the region heightmap. Returns the number of patches
-- decoded in this LayerData packet.
loopPatches :: TerrainState -> Bool -> Int -> PC.BitReader -> IO Int
loopPatches terrainSt isLarge n br = do
  let (mph, br') = PC.decodePatchHeader isLarge br
  case mph of
    Nothing -> pure n
    Just ph -> do
      let wbits    = fromIntegral (PC.phQuantWBits ph .&. 0x0F) + 2 :: Int
          psize    = if isLarge then 32 else 16 :: Int
          coeffLen = psize * psize
          (coeffs, br'') = PC.decodePatch psize wbits br'
          coeffVec = VU.fromListN coeffLen coeffs
          heights
            | isLarge   = PDCT.decompressPatch32 ph coeffVec
            | otherwise = PDCT.decompressPatch16 ph coeffVec
          pids     = PC.phPatchIDs ph
          -- Size-16: 5+5 bit patchIDs (max 32×32 patches).
          -- Size-32 Aurora: 16+16 bit patchIDs (multi-region grids).
          -- Fix A (2026-05-20 21:09 EDT): swap X/Y bit ordering to match
          -- FS llsurface.cpp:864-866 — X=HIGH bits, Y=LOW bits. Pre-fix
          -- BG had X=LOW, Y=HIGH which produces patch-level transpose +
          -- within-patch transpose = full heightmap transpose vs FS layout.
          -- Triple-verified at line level (AgentName + C/-FS + C/-BG).
          (patchX, patchY)
            | isLarge   = ( fromIntegral (shiftR pids 16        .&. 0xFFFF) :: Int  -- X=HIGH 16
                          , fromIntegral (pids                 .&. 0xFFFF) :: Int) -- Y=LOW 16
            | otherwise = ( fromIntegral (shiftR pids  5        .&. 0x1F)   :: Int  -- X=HIGH 5
                          , fromIntegral (pids                 .&. 0x1F)   :: Int) -- Y=LOW 5
      -- Log first decoded patch per region only, so diagnostic doesn't flood.
      before <- terrainPatchCount terrainSt
      when (before == 0) $ do
        let sampleH0   = VU.unsafeIndex heights 0
            midIdx     = (coeffLen `div` 2) + (psize `div` 2)
            sampleHMid = VU.unsafeIndex heights midIdx
            sampleHEnd = VU.unsafeIndex heights (coeffLen - 1)
        putStrLn $ "[TERRAIN] First patch hdr (size=" ++ show psize ++ "):"
                ++ " quant_wbits=0x" ++ hexByte (PC.phQuantWBits ph)
                ++ " dc_offset=" ++ show (PC.phDCOffset ph)
                ++ " range=" ++ show (PC.phRange ph)
                ++ " patchIDs=0x" ++ hexByte (fromIntegral pids :: Word8)
                ++ " -> patchXY=(" ++ show patchX ++ "," ++ show patchY ++ ")"
                ++ " wbits=" ++ show wbits
        putStrLn $ "[TERRAIN] First patch decoded heights: h[0]=" ++ show sampleH0
                ++ " h[" ++ show midIdx ++ "]=" ++ show sampleHMid
                ++ " h[" ++ show (coeffLen - 1) ++ "]=" ++ show sampleHEnd
      applyPatchAt terrainSt psize patchX patchY heights
      loopPatches terrainSt isLarge (n + 1) br''

-- | Handle ImprovedTerseObjectUpdate (High 15).
-- Updates position/rotation of existing objects in the scene graph.
handleTerseObjectUpdate :: UdpConfig -> ByteString -> IO ()
handleTerseObjectUpdate cfg payload = do
  if BS.length payload < 11
    then putStrLn "[UDP] TerseUpdate: too short"
    else do
      let _regionHandle = getU64LE payload 0
          _timeDilation = getU16LE payload 8
          objCount = if BS.length payload > 10
                     then fromIntegral (BS.index payload 10) :: Int
                     else 0
      parseTerseObjects cfg (BS.drop 11 payload) objCount 0

parseTerseObjects :: UdpConfig -> ByteString -> Int -> Int -> IO ()
parseTerseObjects _cfg _bs 0 _parsed = pure ()
parseTerseObjects cfg bs remaining parsed
  | BS.length bs < 1 =
      putStrLn $ "[UDP] TerseUpdate: " ++ show parsed ++ " object(s) (truncated)"
  | otherwise = do
      -- Data field: Variable 1 = 1-byte length prefix
      let dataLen = fromIntegral (BS.index bs 0) :: Int
      if BS.length bs < 1 + dataLen
        then putStrLn $ "[UDP] TerseUpdate: " ++ show parsed ++ " object(s) (truncated)"
        else do
          let blob = BS.take dataLen (BS.drop 1 bs)
          parseTerseBlob cfg blob parsed
          -- TextureEntry: Variable 2 = 2-byte length prefix
          let afterData = BS.drop (1 + dataLen) bs
          if BS.length afterData >= 2
            then do
              let teLen = fromIntegral (getU16LE afterData 0) :: Int
                  teBlob = BS.take teLen (BS.drop 2 afterData)
                  -- ⚠ TERSE TE HAS A 4-BYTE U32 LENGTH PREFIX that Full12's does
                  -- NOT (verified on the wire: Full12 teLen=199 head=[87,72,222,
                  -- 204,…]=UUID 5748decc; terse teLen=203 head=[199,0,0,0,87,72,
                  -- 222,204,…] = U32 len 199 THEN the identical TE). Passing the
                  -- whole blob to the TE parser misaligns it into garbage faces
                  -- (the pink-board corruption). Strip the 4-byte prefix to get
                  -- the raw TE the Full12 parser expects.
                  realTE = if BS.length teBlob >= 4 then BS.drop 4 teBlob else BS.empty
                  rest = BS.drop (2 + teLen) afterData
              -- TERSE-TE APPLY (2026-07-11, HUD headline root cause). The old
              -- handler dropped the TE blob here (`BS.drop (2+teLen)`), parsing
              -- terse for pos/rot only. But ImprovedTerseObjectUpdate carries a
              -- FULL TextureEntry for script-driven colour/alpha/texture flips,
              -- and SL HUD buttons are terse-DOMINANT (the green/red toggle in
              -- _hudcache_test4 sent 57 terse TEs / 19 distinct vs 4 Full12) — so
              -- every terse-borne flip was silently discarded (Firestorm applies
              -- it: llvovolume.cpp:490). Parse it and apply to the object's lid
              -- via the SAME content path the Full12 apply uses (updateFaceData/
              -- updateTextureIds → _generation bump → objectsRaw re-marshal → HUD
              -- draw-cache bust). Routed through the SceneBuffer consumer for
              -- thread-safety, exactly like the transform-only terse above.
              when (terseTeEnabled && teLen > 4 && BS.length blob >= 4) $ do
                let lid = getU32LE blob 0
                    (teFaces, teIDs) = parseTextureEntryWithIDs realTE
                when terseTeDiag $ do
                  n <- atomicModifyIORef' terseTeDiagCountRef (\c -> (c+1, c+1))
                  when (n <= 40) $ do
                    putStrLn $ "[TERSE-TE] lid=" ++ show lid ++ " teLen=" ++ show teLen
                            ++ " realTE24=" ++ show (BS.unpack (BS.take 24 realTE))
                            ++ " nFaces=" ++ show (length teFaces)
                            ++ (case teFaces of
                                  (te:_) -> " f0tex=" ++ take 8 (uuidToString (teID te))
                                          ++ " f0col=(" ++ show (teColorR te) ++ ","
                                          ++ show (teColorG te) ++ "," ++ show (teColorB te)
                                          ++ "," ++ show (teColorA te) ++ ")"
                                  [] -> " f0=none")
                    hFlush stdout
                unless (null teFaces && null teIDs) $
                  case ucSceneBuffer cfg of
                    Just buf -> enqueueFaceTE buf lid teIDs teFaces
                    Nothing  -> sceneUpdateTEByLid lid teIDs teFaces
              parseTerseObjects cfg rest (remaining - 1) (parsed + 1)
            else
              pure ()  -- end of terse block (no TE data) — silenced per-packet log

-- ============================================================================
-- [SELFNET] — the DOOR-1 discriminator: RECEIVE-side vs APPLY-side starvation
-- ============================================================================
-- The 2026-08-06 [SELFMOTION] corpus shows the self predictor freezing on the
-- stale cap for 20-40% of the frames of a moving second, with the last
-- authoritative position up to ~1 s old. `stale` in that line is measured at
-- the APPLY site: it is the age of the last CHANGE observed in the C++ scene
-- store, which sits behind the UDP thread -> SceneBuffer TBQueue -> consumer
-- thread -> scene_update_terse(mutex) chain. So the existing corpus CANNOT
-- distinguish three completely different defects:
--
--   (a) the sim never sent a self terse in that window  (sim cadence);
--   (b) the sim sent it and the datagram was lost       (socket buffer / wire);
--   (c) it arrived on time and OUR pipeline applied it late (queue / lock).
--
-- These counters are taken on the UDP receive thread, at the parse site, and
-- are read+reset by the [SELFMOTION] print so both numbers describe the SAME
-- second:
--
--   rxSelf   self terse blobs PARSED in the window
--   rxMoved  of those, how many carried a position different from the previous
--            one (a sim that re-sends an unchanged position is not starving us,
--            it is telling us we did not move)
--   rxAll    every terse blob parsed in the window (the denominator; proves the
--            circuit is alive even when rxSelf is 0)
--   rxStale  seconds since the last self terse was PARSED
--   rxGap    longest interval between consecutive self-terse parses in the window
--   lost     inbound sequence numbers the sim allocated and we never saw
--   ooo      packets whose sequence went backwards (resend / reorder; subtract
--            from `lost` before believing it)
--
-- Reading (this is the whole point of the instrument):
--   stale >> rxStale                    -> (c) WE are late. Client-side.
--   stale ~= rxStale, lost == 0         -> (a) the sim did not send it.
--   stale ~= rxStale, lost  > 0         -> (b) datagrams are being dropped.
--   rxSelf ~ 10/s but rxMoved ~ 0       -> the sim says we did not move.
--
-- Cost: a handful of IORef ops per terse blob (~66/s measured) and one 32-bit
-- compare per packet. Default ON for the same reason [SELFMOTION] is: the
-- defect is input-driven and the only oracle is a live session.

-- | [SELFNET] POSITIVE CONTROL (@OPENGIRL_SELFNET_NEGCTL=1@, DEFAULT OFF).
-- After the owner's session a zero in @lost@ reads identically for "no datagram
-- was ever lost" and "the loss detector is not wired to anything". Under this
-- flag exactly ONE self terse is skipped (so @rxGap@ registers a real hole) and
-- exactly ONE inbound sequence number is swallowed (so @lost@ registers 1) —
-- once per process. A dropped terse is the one packet class the protocol is
-- explicitly allowed to lose (state re-arrives continuously), so the induced
-- fault is harmless by construction, which is not true of any other message.
{-# NOINLINE selfNetNegCtl #-}
selfNetNegCtl :: Bool
selfNetNegCtl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SELFNET_NEGCTL"
  pure (v == Just "1")

-- | (self-terse skip fired, sequence swallow fired) — both one-shot.
{-# NOINLINE g_selfnet_inj #-}
g_selfnet_inj :: IORef (Bool, Bool)
g_selfnet_inj = unsafePerformIO (newIORef (False, False))

{-# NOINLINE g_selfnet_lid #-}
g_selfnet_lid :: IORef Word32
g_selfnet_lid = unsafePerformIO (newIORef 0)

-- ============================================================
-- [RESTART] region-entry epoch — the anim-restart-gap witness
-- ============================================================
--
-- WHY A GLOBAL AND NOT A CONTEXT FIELD. The one event that means "self has just
-- (re-)entered a region" is AgentMovementComplete (Low #250), and it fires for
-- BOTH halves of the class this counter exists to measure: once at login and
-- once per cross-region teleport. In the owner's 2026-08-06 morning session it
-- fired exactly three times (log lines 80, 9027, 18159) for one login and two
-- teleports — no false positives, no misses, and no same-region hop produced
-- one. Nothing else in the tree has that property: 'handlePendingTeleport' is
-- driven by the C++ TP state machine and never runs at login, and the login
-- path has no shared completion hook with the TP path.
--
-- The handler runs on the UDP receive thread and the reader is the render
-- thread, so this is a monotone generation counter rather than a payload: the
-- reader only ever compares it against the value it saw last frame, so a torn
-- read is impossible (Word64 write is atomic on the target) and a read that
-- lands one frame late costs one frame of window-open latency and nothing else.
-- Same discipline, and the same reasoning, as the g_selfnet_* counters above.
{-# NOINLINE g_region_entry_gen #-}
g_region_entry_gen :: IORef Word64
g_region_entry_gen = unsafePerformIO (newIORef 0)

-- | Bump the region-entry generation. Called from 'handleAgentMovementComplete'
-- on the UDP receive thread.
regionEntryMark :: IO ()
regionEntryMark = do
  t <- getMonotonicTime
  writeIORef g_region_entry_t $! t
  atomicModifyIORef' g_region_entry_gen (\ !g -> (g + 1, ()))

-- | Read the region-entry generation. Called once per frame on the render
-- thread; a change since the previous frame IS the region-entry event.
regionEntryGen :: IO Word64
regionEntryGen = readIORef g_region_entry_gen

-- | When the last region entry was marked ('getMonotonicTime', seconds); negative = none yet.
{-# NOINLINE g_region_entry_t #-}
g_region_entry_t :: IORef Double
g_region_entry_t = unsafePerformIO (newIORef (-1))

-- | Seconds since the last region entry (login or cross-region teleport); -1 before the first one.
regionEntryAge :: IO Double
regionEntryAge = do
  t0 <- readIORef g_region_entry_t
  t  <- getMonotonicTime
  pure $! if t0 < 0 then -1 else t - t0

-- ============================================================
-- [UDP-UNHANDLED] sim messages with no handler (Envy 11-10)
-- ============================================================
-- The three dispatch fall-throughs used to drop such a message silently, so a sim-side reason for "the camera turns
-- but movement snaps back" (the 11-10 Inspire Space Park TP) left nothing in the owner's log. Default ON, rate-limited:
--   * the first 3 of each message id per region entry print as they arrive (id, payload bytes, n, entry gen, t ms).
--     The per-id counts reset at each region entry ('regionEntryGen': login + every cross-region TP), so every
--     arrival shows what the sim sent in its first seconds;
--   * later ones are counted, and at most every 10 min one summary line prints the counts held back since the last.
-- Opt-out OPENGIRL_UDP_UNHANDLED_LOG=0. Cost: one IORef update per unhandled message (receive thread); no per-frame work.
{-# NOINLINE udpUnhandledLogOn #-}
udpUnhandledLogOn :: Bool
udpUnhandledLogOn = unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_UDP_UNHANDLED_LOG")

-- | (entry gen the per-id counts belong to, per-id count this entry, held-back count per id since the last summary,
-- time the summary window opened in s; 0 = not yet).
{-# NOINLINE g_udp_unhandled #-}
g_udp_unhandled :: IORef (Word64, Map.Map String Int, Map.Map String Int, Double)
g_udp_unhandled = unsafePerformIO (newIORef (maxBound, Map.empty, Map.empty, 0))

-- | The pure step (kept pure so the rate limit is tested on its own; the test splices this exact block).
-- Returns the new state and (this message's count in the current entry, the held-back counts when a summary is due).
-- UNHANDLED-STEP-BEGIN
unhandledStep :: Word64 -> Double -> String
              -> (Word64, Map.Map String Int, Map.Map String Int, Double)
              -> ((Word64, Map.Map String Int, Map.Map String Int, Double), (Int, Maybe (Map.Map String Int)))
unhandledStep gen now mid (g0, per0, held0, t0) =
  let !per1 = if g0 == gen then per0 else Map.empty
      !n1 = Map.findWithDefault 0 mid per1 + 1
      !per2 = Map.insert mid n1 per1
      !held1 = if n1 > 3 then Map.insertWith (+) mid 1 held0 else held0
      !t1 = if t0 == 0 then now else t0
      due = not (Map.null held1) && now - t1 >= 600
  in if due then ((gen, per2, Map.empty, now), (n1, Just held1))
            else ((gen, per2, held1, t1), (n1, Nothing))
-- UNHANDLED-STEP-END

noteUnhandled :: String -> Int -> IO ()
noteUnhandled mid plen = when udpUnhandledLogOn $ do
  gen <- regionEntryGen
  now <- getMonotonicTime
  (n, held) <- atomicModifyIORef' g_udp_unhandled (unhandledStep gen now mid)
  when (n <= 3) $
    putStrLn ("[UDP-UNHANDLED] msg=" ++ mid ++ " len=" ++ show plen ++ " n=" ++ show n
              ++ " entry=" ++ show gen ++ " t=" ++ show (round (now * 1000) :: Integer))
  case held of
    Just m  -> putStrLn ("[UDP-UNHANDLED] held back in the last <=10 min (entry=" ++ show gen ++ "): "
                         ++ unwords [k ++ "x" ++ show v | (k, v) <- Map.toList m])
    Nothing -> pure ()

-- | How many animations self was still PLAYING when the last teleport
-- anim-state wipe ran; @-1@ means no wipe has happened since this was last
-- read. Written by 'Viewer.TeleportHandler' Phase 2, read-and-reset by the
-- @[RESTART]@ region-entry readout.
--
-- WHY THIS EXISTS AT ALL — it is the difference between a label and a claim.
-- Without it the arrival readout can see that self is already animating but
-- CANNOT tell why, and the first version of this instrument printed
-- @path=held-last-pose@ for both causes. That is right at a teleport (the state
-- was carried across the wipe) and WRONG at login, where there is no previous
-- pose to hold and the truth is only "promotion finished before the first frame
-- anything could observe". The leg caught it doing exactly that on its login
-- arrival. A counter the teleport itself writes lets the arrival line report the
-- mechanism it actually has evidence for instead of guessing from the symptom.
{-# NOINLINE g_anim_carry #-}
g_anim_carry :: IORef Int
g_anim_carry = unsafePerformIO (newIORef (-1))

-- | Record that a teleport wipe just ran and left self with @n@ animations
-- playing (@0@ = the wipe took them, i.e. the pre-fix behaviour).
animCarryMark :: Int -> IO ()
animCarryMark !n = writeIORef g_anim_carry n

-- | Read-and-reset the carry count. @-1@ = this region entry was not preceded
-- by a teleport wipe (i.e. it is a login).
animCarryTake :: IO Int
animCarryTake = atomicModifyIORef' g_anim_carry (\c -> (-1, c))

-- | (rxSelf, rxMoved, rxAll, lastSelfT, maxGap, lastSelfPos)
{-# NOINLINE g_selfnet_rx #-}
g_selfnet_rx :: IORef (Int, Int, Int, Double, Double, (Float, Float, Float))
g_selfnet_rx = unsafePerformIO (newIORef (0, 0, 0, 0, 0, (0, 0, 0)))

-- | (lastSeq, lostCount, oooCount) — inbound circuit sequence tracking.
{-# NOINLINE g_selfnet_seq #-}
g_selfnet_seq :: IORef (Word32, Int, Int)
g_selfnet_seq = unsafePerformIO (newIORef (0, 0, 0))

-- | One [SELFNET] window, read-and-reset.
data SelfNetSnap = SelfNetSnap
  { snRxSelf  :: !Int      -- ^ self terse blobs parsed this window
  , snRxMoved :: !Int      -- ^ of those, position differed from the previous
  , snRxAll   :: !Int      -- ^ all terse blobs parsed this window
  , snRxStale :: !Double   -- ^ seconds since the last self terse was PARSED
  , snRxGap   :: !Double   -- ^ longest self-terse inter-arrival in the window
  , snLost    :: !Int      -- ^ inbound sequence numbers never seen
  , snOoo     :: !Int      -- ^ backwards sequence steps (resend / reorder)
  , snLidKnown :: !Bool    -- ^ False => self localId not yet identified; rx==0 means nothing
  }

-- | Publish the self avatar's scene localId to the receive thread. Called from
-- the render loop the moment the avatar is identified; idempotent and cheap.
selfNetSetLid :: Word32 -> IO ()
selfNetSetLid !lid = do
  cur <- readIORef g_selfnet_lid
  when (cur /= lid) $ writeIORef g_selfnet_lid lid

-- | Read-and-reset the window counters. Called once per [SELFMOTION] second on
-- the render thread; the counters are plain IORefs written only by the single
-- UDP receive thread, so a torn read costs at most one packet of accuracy and
-- never a crash (no atomicity is worth a lock on the receive path here).
selfNetSnapshot :: IO SelfNetSnap
selfNetSnapshot = do
  now <- getMonotonicTime
  lid <- readIORef g_selfnet_lid
  (rs, rm, ra, lastT, gap, lastP) <- readIORef g_selfnet_rx
  writeIORef g_selfnet_rx (0, 0, 0, lastT, 0, lastP)
  (sq, lost, ooo) <- readIORef g_selfnet_seq
  writeIORef g_selfnet_seq (sq, 0, 0)
  pure SelfNetSnap
    { snRxSelf = rs, snRxMoved = rm, snRxAll = ra
    , snRxStale = if lastT <= 0 then -1 else now - lastT
    , snRxGap = gap, snLost = lost, snOoo = ooo
    , snLidKnown = lid /= 0 }

-- | Record one parsed terse blob. Hot path: one IORef read + one modify.
{-# INLINE selfNetNoteTerse #-}
selfNetNoteTerse :: Word32 -> Float -> Float -> Float -> IO ()
selfNetNoteTerse !lid !px !py !pz = do
  selfLid <- readIORef g_selfnet_lid
  -- Positive control: swallow exactly one self terse. Not counted as received
  -- and not timestamped, so the NEXT one lands after a real hole and rxGap
  -- reports it — the same shape a lost datagram produces.
  skip <- if not selfNetNegCtl || selfLid == 0 || lid /= selfLid
            then pure False
            else atomicModifyIORef' g_selfnet_inj $ \(t, s) ->
                   if t then ((t, s), False) else ((True, s), True)
  -- Witness the injection explicitly. The first control leg showed `lost` and
  -- `ooo` moving together on nearly every replay second (reordering, not loss),
  -- so a single induced hole is invisible in that noise unless it announces
  -- itself. Read `lost - ooo` for the loss estimate; read this line for proof
  -- the injector ran at all.
  when skip $ do
    System.IO.hPutStrLn System.IO.stderr
      ("[SELFNET-NEGCTL] skipped ONE self terse (lid=" ++ show lid ++ ")")
    System.IO.hFlush System.IO.stderr
  if skip then pure () else
   if selfLid /= 0 && lid == selfLid
    then do
      now <- getMonotonicTime
      modifyIORef' g_selfnet_rx $ \(rs, rm, ra, lastT, gap, (opx, opy, opz)) ->
        let moved = px /= opx || py /= opy || pz /= opz
            gap'  = if lastT <= 0 then gap else max gap (now - lastT)
        in (rs + 1, if moved then rm + 1 else rm, ra + 1, now, gap', (px, py, pz))
    else modifyIORef' g_selfnet_rx $ \(rs, rm, ra, lastT, gap, lp) ->
           (rs, rm, ra + 1, lastT, gap, lp)

-- | Record one inbound packet's circuit sequence number. Forward jumps are
-- sequence values the sim allocated that never reached us; backwards steps are
-- resends or reordering and are counted separately rather than silently
-- swallowed, so the reader can tell a lossy circuit from a noisy one.
{-# INLINE selfNetNoteSeq #-}
selfNetNoteSeq :: Word32 -> IO ()
selfNetNoteSeq !sq0 = do
  -- Positive control: swallow exactly one sequence number so the NEXT packet
  -- reads as a forward jump of 1 and `lost` increments by exactly 1.
  swallow <- if not selfNetNegCtl then pure False
             else atomicModifyIORef' g_selfnet_inj $ \(t, s) ->
                    if s || sq0 < 200 then ((t, s), False) else ((t, True), True)
  when swallow $ do
    System.IO.hPutStrLn System.IO.stderr
      ("[SELFNET-NEGCTL] swallowed ONE inbound seq=" ++ show sq0
       ++ " -- the next packet must add exactly 1 to lost")
    System.IO.hFlush System.IO.stderr
  if swallow then pure () else selfNetNoteSeq' sq0

{-# INLINE selfNetNoteSeq' #-}
selfNetNoteSeq' :: Word32 -> IO ()
selfNetNoteSeq' !sq =
  modifyIORef' g_selfnet_seq $ \(lastSq, lost, ooo) ->
    if lastSq == 0
      then (sq, lost, ooo)
      else if sq > lastSq
        then let d = fromIntegral (sq - lastSq) - 1 :: Int
                 -- A jump of thousands is a circuit reset (teleport), not loss.
             in (sq, if d > 0 && d < 1000 then lost + d else lost, ooo)
        else (lastSq, lost, ooo + 1)

{-# NOINLINE g_path4_terse_entry_count_ref #-}
g_path4_terse_entry_count_ref :: IORef Int
g_path4_terse_entry_count_ref = unsafePerformIO (newIORef 0)

{-# NOINLINE g_path4_terse_resolved_count_ref #-}
g_path4_terse_resolved_count_ref :: IORef Int
g_path4_terse_resolved_count_ref = unsafePerformIO (newIORef 0)

parseTerseBlob :: UdpConfig -> ByteString -> Int -> IO ()
parseTerseBlob cfg blob idx
  | BS.length blob < 4 = pure ()
  | otherwise = do
      -- Path 4 DIAGNOSTIC (autonomous-geodiff 2026-05-22 smoke debug):
      -- count parseTerseBlob entries to verify the function is reached.
      do n <- atomicModifyIORef' g_path4_terse_entry_count_ref (\n -> (n+1, n+1))
         when (n `mod` 500 == 0) $ do
           r <- readIORef g_path4_terse_resolved_count_ref
           System.IO.hPutStrLn System.IO.stderr
             ("[PATH4-DIAG] parseTerseBlob entries=" ++ show n
              ++ " hook-resolved=" ++ show r)
      let localId = getU32LE blob 0
      if BS.length blob < 6
        then pure ()
        else do
          let _state = BS.index blob 4
              agentFlag = BS.index blob 5
              posOff = if agentFlag /= 0 then 6 + 16 else 6
          if BS.length blob < posOff + 12
            then pure ()
            else do
              let px = wordToFloat (getU32LE blob posOff)
                  py = wordToFloat (getU32LE blob (posOff + 4))
                  pz = wordToFloat (getU32LE blob (posOff + 8))
                  -- After position (12 bytes): velocity(6) + accel(6) + rotation(8) + angvel(6)
                  velOff = posOff + 12
                  accelOff = velOff + 6
                  rotOff = accelOff + 6
                  angvelOff = rotOff + 8
                  totalNeeded = angvelOff + 6
                  -- Dequantize U16 → Float with range [lo, hi]
                  deqU16 off lo hi =
                    let raw = fromIntegral (getU16LE blob off) :: Float
                    in lo + (raw / 65535.0) * (hi - lo)
                  -- Parse velocity, rotation, angular velocity if data available
                  hasFullData = BS.length blob >= totalNeeded
                  -- Velocity: quantized U16x3 [-128, 128]
                  vx = if hasFullData then deqU16 velOff (-128) 128 else 0
                  vy = if hasFullData then deqU16 (velOff+2) (-128) 128 else 0
                  vz = if hasFullData then deqU16 (velOff+4) (-128) 128 else 0
                  -- Rotation: quantized U16x4 [-1, 1] (XYZW quaternion)
                  rx = if hasFullData then deqU16 rotOff (-1) 1 else 0
                  ry = if hasFullData then deqU16 (rotOff+2) (-1) 1 else 0
                  rz = if hasFullData then deqU16 (rotOff+4) (-1) 1 else 0
                  rw = if hasFullData then deqU16 (rotOff+6) (-1) 1 else 1
                  -- Angular velocity: quantized U16x3 [-64, 64]
                  avx0 = if hasFullData then deqU16 angvelOff (-64) 64 else 0
                  avy0 = if hasFullData then deqU16 (angvelOff+2) (-64) 64 else 0
                  avz0 = if hasFullData then deqU16 (angvelOff+4) (-64) 64 else 0
                  -- Omega noise gate (2026-06-09 tilt fix): the U16 packing of a
                  -- STATIONARY object's zero angular velocity dequantizes to a
                  -- half-step of noise (±0.00098 rad/s here; ±0.004 on the ±256
                  -- ObjectData packing). Our omega integration multiplies angVel
                  -- by a session-long clock (OpenGirl.hs applyAngVel), so that
                  -- noise visibly tilts a static building ~15–27° over a long
                  -- session (TestVenue 2026-06-09). LL viewers cut this away —
                  -- do the same AT THE DECODER so every consumer (C++ scene
                  -- store, Haskell TVar, draw-cache surgical path) sees a true
                  -- zero. The rule is in 'omegaGate'.
                  -- Non-finite branch made EXPLICIT (2026-07-31) — pass-through
                  -- by design; see nanhuntOmegaGateNonFinite.
                  (avx, avy, avz) = omegaGate "terse" (128 / 65535) (avx0, avy0, avz0)
              -- Patch 41-v3 (autonomous-geodiff 2026-05-22): log opcode 15 terse for 6650c45d's localId.
              when (localId == 151803595) $
                System.IO.hPutStrLn System.IO.stderr
                  ("[OPCODE_LOG_15] uuid=6650c45d localId=" ++ show localId
                   ++ " rx=" ++ show rx ++ " ry=" ++ show ry
                   ++ " hasFullData=" ++ show hasFullData)
              -- [SELFNET] DOOR-1: record the RECEIVE-side arrival of this blob
              -- BEFORE it is handed to the SceneBuffer. Everything downstream of
              -- here (queue, consumer thread, scene mutex) is what [SELFMOTION]'s
              -- `stale` already measures; this timestamp is the only one taken
              -- before that pipeline, so the pair discriminates sim-silence from
              -- our own latency.
              selfNetNoteTerse localId px py pz
              -- C++ scene graph: terse update (pos/vel/rot/angvel)
              -- L3 slice-1 (2026-06-12): the moved lid is recorded for the render thread's
              -- transform-only path (drained once per frame). [TERSE-SETTLE] 2026-12-22: by whoever
              -- WRITES the store, after the write (the scene-buffer consumer live, this thread in
              -- replay), never here at receive time. Forced publish as before (writeThenNoteMoved).
              let !movedRef = ucTerseMovedRef cfg
              case ucSceneBuffer cfg of
                Just buf ->
                  if hasFullData
                    then enqueueTerse buf movedRef localId px py pz vx vy vz rx ry rz rw avx avy avz
                    else enqueueTerse buf movedRef localId px py pz 0 0 0 0 0 0 1 0 0 0
                Nothing -> writeThenNoteMoved movedRef localId $
                  if hasFullData
                    then sceneUpdateTerse localId px py pz vx vy vz rx ry rz rw avx avy avz
                    else sceneUpdateTerse localId px py pz 0 0 0 0 0 0 1 0 0 0
              -- B0 (scene-graph→C++ migration 2026-06-16): the terse forensic
              -- mirror that wrote terse pose into the ucSceneGraph TVar (old Patch 41,
              -- for the geodiff oracle's resolveWorldTransform) is DELETED. The
              -- authoritative terse write already happened via sceneUpdateTerse above;
              -- this mirror fed ONLY the env-gated-off geodiff/marker lane and was a
              -- GHC-blackholing-AV publish site (one of the 3 named scene-graph
              -- thunk-publish sites). See [[project_scenegraph_cpp_migration_scope_2026-06-16]].
              -- Path 4 Components 1+4 (autonomous-geodiff 2026-05-22):
              -- record (pre-pass) / consume (smoke) marker on this terse.
              -- Resolve UUID from SceneGraph (populated by earlier
              -- ObjectUpdate / ObjectUpdateCompressed). Pcap-frame from
              -- NetReplay. Skip silently if UUID not yet resolved or if
              -- neither mode is active.
              when (isJustExt cfg || isJustSched cfg) $ do
                -- Path 4 (autonomous-geodiff 2026-05-22): the Haskell
                -- SceneGraph TVar is not populated by the standard
                -- ObjectUpdate path (writes go directly to the C engine
                -- via ucSceneBuffer). Use the MarkerSchedule-maintained
                -- localId → UUID map populated by parseObjectBlocks /
                -- parseCompressedBlocks above.
                mUuidStr <- MS.lookupObjectUuid localId
                case mUuidStr of
                  Just uuidStr -> do
                    -- Path 4 DIAGNOSTIC: count hook-resolved UUIDs.
                    _ <- atomicModifyIORef' g_path4_terse_resolved_count_ref
                           (\n -> (n+1, n+1))
                    pcapFrame <- NetReplay.replayCurrentFrameIdx
                    case ucMarkerExtractor cfg of
                      Just me -> MS.recordTerseEvent me pcapFrame uuidStr 15
                      Nothing -> pure ()
                    case ucMarkerScheduler cfg of
                      Just sched -> do
                        hit <- MS.isMarkerReached sched pcapFrame uuidStr
                        when hit $ writeIORef (ucMarkerHitFlagRef cfg) True
                      Nothing -> pure ()
                  Nothing -> pure ()
  where
    isJustExt c = case ucMarkerExtractor c of Just _ -> True; Nothing -> False
    isJustSched c = case ucMarkerScheduler c of Just _ -> True; Nothing -> False

-- SL AgentUpdate control flags
agentControlAtPos, agentControlAtNeg :: Word32
agentControlLeftPos, agentControlLeftNeg :: Word32
agentControlUpPos, agentControlUpNeg :: Word32
agentControlYawPos, agentControlYawNeg :: Word32
agentControlFly, agentControlFastAt, agentControlFastLeft, agentControlMouselook :: Word32
agentControlAtPos     = 0x00000001  -- forward
agentControlAtNeg     = 0x00000002  -- backward
agentControlLeftPos   = 0x00000004  -- strafe left
agentControlLeftNeg   = 0x00000008  -- strafe right
agentControlUpPos     = 0x00000010  -- jump / fly up
agentControlUpNeg     = 0x00000020  -- crouch / fly down
agentControlYawPos    = 0x00000100  -- turn left
agentControlYawNeg    = 0x00000200  -- turn right
-- Bit index is what the sim decodes, so these must match
-- include/wrappers/indra_constants.h CONTROL_*_INDEX exactly. The four below
-- were each off by one or more index slots, which does not fail loudly — it
-- silently requests a DIFFERENT control. Cross-check against
-- indra_constants.h and the LLCommon.Types AGENT_CONTROL_* patterns before
-- touching any of them.
agentControlFly       = 0x00002000  -- flying          (CONTROL_FLY_INDEX = 13)
agentControlFastAt    = 0x00000400  -- running forward (CONTROL_FAST_AT_INDEX = 10)
agentControlFastLeft  = 0x00000800  -- running strafe  (CONTROL_FAST_LEFT_INDEX = 11)
agentControlMouselook = 0x00040000  -- mouselook mode  (CONTROL_MOUSELOOK_INDEX = 18)
-- | AGENT_CONTROL_FINISH_ANIM, a ONE-SHOT like STAND_UP (0x00010000): sendAgentUpdate clears
-- it after one send and sends that update RELIABLE. Source: wiki.secondlife.com/wiki/AgentUpdate
-- (oldid 1209173) control-flag table. NOT 0x40000000: that is AGENT_CONTROL_ML_LBUTTON_DOWN, a
-- mouselook left click. Set only by the CROUCH-ON-GROUND stand-up ladder (Viewer.AnimationState).
agentControlFinishAnim :: Word32
agentControlFinishAnim = 0x00008000

-- | SITTING ON THE GROUND. An update that carries this flag sits her down, and we hold it in every update while she sits.
-- So whatever ends the sitting has to take the flag away as well, or the next update sits her down again. Up to 12-23 only
-- Stand Up and a walk key did; a teleport said "stand up" once with the flag still riding along, and a seat said nothing.
agentControlSitOnGround :: Word32
agentControlSitOnGround = 0x00020000

data GroundSit
  = OffGround
  | OnGround           -- ^ she sits, the flag goes out with every update
  | OnGroundSeatAsked  -- ^ she sits and has asked for a seat: no flag, it could pull her off the seat again. If the region
                       --   refuses the seat, she still sits here: "Get up" stays on the screen and a walk key stands her up.
  deriving (Eq, Show)

-- | One for the process: there is one avatar. Every session begins with 'groundSitForget'. What ends a sit changes this and
-- the flag in 'ucControlFlags' in one step: the heartbeat, the event queue and the render thread all come here.
{-# NOINLINE groundSitVar #-}
groundSitVar :: TVar GroundSit
groundSitVar = unsafePerformIO (newTVarIO OffGround)

-- | "Sit on the ground": the frame loop's next 'groundSitStep' puts the flag on.
{-# INLINE groundSitStart #-}
groundSitStart :: IO ()
groundSitStart = atomically (writeTVar groundSitVar OnGround)

{-# INLINE groundSitForget #-}
groundSitForget :: IO ()
groundSitForget = atomically (writeTVar groundSitVar OffGround)

{-# INLINE isGroundSitting #-}
isGroundSitting :: IO Bool
isGroundSitting = (/= OffGround) <$> atomically (readTVar groundSitVar)

-- | The rule for one frame: does she walk, is she on a seat, how did she sit before.
{-# INLINE groundSitAfter #-}
groundSitAfter :: Bool -> Bool -> GroundSit -> GroundSit
groundSitAfter walking onSeat was = if walking || onSeat then OffGround else was

-- | Once a frame, inside the frame loop's write of the flags: keep the new state, and give back the flag that goes out.
{-# INLINE groundSitStep #-}
groundSitStep :: Bool -> Bool -> STM Word32
groundSitStep walking onSeat = do
  now <- groundSitAfter walking onSeat <$> readTVar groundSitVar
  writeTVar groundSitVar now
  pure (if now == OnGround then agentControlSitOnGround else 0)

-- | A teleport inside the region has ended ('arriveByTeleport' does it for one to another region). Our own request said
-- "stand up" before it went out; somebody's offer or a script's teleport did not. On a seat this does nothing.
{-# INLINE standFromGround #-}
standFromGround :: UdpConfig -> IO ()
standFromGround cfg = do
  sits <- isGroundSitting
  when sits $ sendStand cfg

-- | Re-send CompleteAgentMovement with a fresh sequence number.
-- Used as auto-recovery when login partially fails (0 skinned draws at frame 300).
-- Replay-mode: no-op (synth socket isn't connected to a real sim).
resendCompleteAgentMovement :: UdpConfig -> IO ()
resendCompleteAgentMovement cfg = do
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then pure ()
    else do
      seq_ <- nextSeq cfg
      let packet = BS.pack $ concat
            [ [LL_RELIABLE_FLAG]
            , packU32BE seq_
            , [0]
            , [0xFF, 0xFF, 0x00, 0xF9]     -- Low #249: CompleteAgentMovement
            , uuidBytes (ucAgentId cfg)
            , uuidBytes (ucSessionId cfg)
            , packU32LE (ucCircuitCode cfg)
            ]
      sock_ <- readIORef (ucSocketRef cfg)
      _ <- udpSendSafe "resendCAM" sock_ packet
      putStrLn $ "[UDP] Resent CompleteAgentMovement (seq=" ++ show seq_ ++ ") - recovery attempt"
      hFlush stdout

-- | Handle ChatFromSimulator (Low 139).
-- ChatData: FromName(var1) SourceID(UUID) OwnerID(UUID) SourceType(U8) ChatType(U8) Audible(U8) Position(Vec3) Message(var2)
handleChatFromSimulator :: UdpConfig -> ByteString -> IO ()
handleChatFromSimulator cfg payload = do
  let len = BS.length payload
  -- [CHATACCT] The four length guards below and the self-filter were SILENT
  -- `pure ()` returns -- a malformed or unexpected packet vanished with no trace,
  -- no counter and no log line. They are labelled now. The per-message rx/deliver
  -- firehose that produced the 2026-08-02 audit has been removed; these fire only
  -- on a packet we could not use, so they stay quiet in normal operation and are
  -- there the next time someone asks "are we dropping messages?".
  --
  -- That audit's result, for the record: rx=66, parse-drops=0, and ZERO avatar
  -- direct-speech events carried any text (all msgLen=0 -- the sim strips the body
  -- for out-of-range speakers; a nearby relay object carries the content). It also
  -- found a real leak that no one was looking for: 30 events discarded during
  -- login because ucOnChat was wired ~300 lines after the receive loop started.
  -- Fixed in OpenGirl.hs; re-measured at 0.
  if len < 1
    then putStrLn "[CHATACCT] drop=empty-payload"
    else do
      -- Variable-1: 1-byte length prefix for FromName
      let nameLen = fromIntegral (BS.index payload 0) :: Int
          nameStart = 1
      if len < nameStart + nameLen + 16 + 16 + 3 + 12 + 2
        then putStrLn ("[CHATACCT] drop=short-header len=" ++ show len
                      ++ " nameLen=" ++ show nameLen)
        else do
          let fromName = utf8Decode (BS.take nameLen (BS.drop nameStart payload))
              afterName = nameStart + nameLen
              -- Extract SourceID to filter self-messages
              sourceId = uuidFromBytes (BS.take 16 (BS.drop afterName payload))
              -- Skip SourceID (16) + OwnerID (16)
              sourceType = fromIntegral (BS.index payload (afterName + 32)) :: Int
              chatType   = fromIntegral (BS.index payload (afterName + 33)) :: Int
              -- Skip Audible (1) + Position (12) = 13 bytes
              msgOff = afterName + 34 + 13
          if len < msgOff + 2
            then putStrLn ("[CHATACCT] drop=short-msgoff len=" ++ show len
                          ++ " msgOff=" ++ show msgOff)
            else do
              -- Variable-2: 2-byte length prefix for Message
              let msgLen = fromIntegral (getU16LE payload msgOff) :: Int
                  msgStart = msgOff + 2
              if len < msgStart + msgLen
                then putStrLn ("[CHATACCT] drop=short-body len=" ++ show len
                              ++ " need=" ++ show (msgStart + msgLen))
                else do
                  let message = utf8Decode (BS.take msgLen (BS.drop msgStart payload))
                      -- Strip trailing null if present
                      cleanName = takeWhile (/= '\0') fromName
                      cleanMsg  = takeWhile (/= '\0') message
                      -- Filter out self-messages (server echoes our own chat back)
                      isSelf = case sourceId of
                        Just sid -> sid == ucAgentId cfg
                        Nothing  -> False
                  if isSelf
                    then pure ()   -- our own chat echoed back; expected, not a loss
                    else do
                      cb <- readIORef (ucOnChat cfg)
                      let srcUUID = case sourceId of
                            Just s  -> s
                            Nothing -> nullUUID
                      cb cleanName cleanMsg chatType sourceType srcUUID

-- | Handle ImprovedInstantMessage (Low 254).
-- AgentData: AgentID(16) SessionID(16)
-- MessageBlock: FromGroup(1) ToAgentID(16) ParentEstateID(4) RegionID(16) Position(12)
--   Offline(1) Dialog(1) ID(16) Timestamp(4) FromAgentName(Var1) Message(Var2) BinaryBucket(Var2)
handleImprovedInstantMessage :: UdpConfig -> ByteString -> IO ()
handleImprovedInstantMessage cfg payload = do
  let len = BS.length payload
  if len < 32
    then pure ()
    else do
      let mb = BS.drop 32 payload
          mbLen = BS.length mb
      -- [IM-NAMELEN] the name length byte sits at offset 71, so the block
      -- must hold 72 bytes before BS.index mb 71 below.
      if mbLen < 72
        then pure ()
        else do
          -- H14: per the MessageBlock layout above, Offline@49, Dialog@50, ID@51.
          -- The decode was one byte early — dialog read Offline (~0 = IM_ONLINE)
          -- and sessionId read Dialog + the first 15 ID bytes, so every inbound
          -- IM arrived as dialog 0 with a corrupt session id. (name-length@71
          -- below is a fixed offset and was already correct, proving the shift.)
          let dialog = fromIntegral (BS.index mb 50) :: Int
              sessionId = uuidFromBytes (BS.take 16 (BS.drop 51 mb))
              nameLen = fromIntegral (BS.index mb 71) :: Int
              nameStart = 72
          if mbLen < nameStart + nameLen + 2
            then pure ()
            else do
              let fromName = takeWhile (/= '\0') $ utf8Decode (BS.take nameLen (BS.drop nameStart mb))
                  msgOff = nameStart + nameLen
                  msgLen = fromIntegral (getU16LE mb msgOff) :: Int
                  msgStart = msgOff + 2
              if mbLen < msgStart + msgLen
                then pure ()
                else do
                  let message = takeWhile (/= '\0') $ utf8Decode (BS.take msgLen (BS.drop msgStart mb))
                      -- Extract FromAgentID from AgentData block (first 16 bytes of payload)
                      fromAgentId = uuidFromBytes (BS.take 16 payload)
                      imSessionId = case sessionId of
                        Just sid -> sid
                        Nothing  -> nullUUID
                      -- BinaryBucket (Var2) follows Message.
                      bucketOff = msgStart + msgLen
                      bucket = if mbLen >= bucketOff + 2
                               then BS.take (fromIntegral (getU16LE mb bucketOff)) (BS.drop (bucketOff + 2) mb)
                               else BS.empty
                      hexByte w = let hx = "0123456789abcdef"
                                  in [hx !! fromIntegral (w `div` 16), hx !! fromIntegral (w `mod` 16)]
                  -- [IM-BUCKET] fix #3: one line per group invitation that arrives (message LENGTH + bucket hex: never
                  -- the text, a person sends this log to us: [SEC-5]),
                  -- so the join-fee parse is built from real data; the docs we can read do not place the fee.
                  -- Object offer (9), 11-02: the same line plus the sender and the ID the answer goes back
                  -- with; the docs say nothing about 9's fields, so the live legs read them here.
                  -- Avatar inventory offer / accepted / declined (4 / 5 / 6), 11-18: the same line, so a run
                  -- log shows each one arriving (or not) without the chat panel, and the offer's real bucket.
                  -- Every line now ends with the sender and the ID (the invitation's too).
                  when (dialog `elem` map fromEnum [ IM_GROUP_INVITATION, IM_TASK_INVENTORY_OFFERED, IM_INVENTORY_OFFERED
                                                   , IM_INVENTORY_ACCEPTED, IM_INVENTORY_DECLINED ]) $ do
                    putStrLn $ "[IM-BUCKET] dialog=" ++ show dialog ++ " from=" ++ show (maskAvatarName fromName)
                            ++ " msg=" ++ maskFreeText message ++ " bucketLen=" ++ show (BS.length bucket)
                            -- The bytes only of an invitation, and only its 20 (join fee + role ID): the bucket of an
                            -- offer holds the item's name.
                            ++ (if dialog == fromEnum IM_GROUP_INVITATION then " hex=" ++ concatMap hexByte (BS.unpack (BS.take 20 bucket)) else "")
                            ++ " agent=" ++ maybe "?" (maskAvatarId . uuidToString) fromAgentId
                            ++ " id=" ++ uuidToString imSessionId
                    hFlush stdout
                  replaying <- NetReplay.isReplayActive
                  case fromAgentId of
                    Just faid | not replaying, OM.isStored (BS.index mb 49) (getU32LE mb 67) ->
                      storedArrive cfg (OM.StoredIM faid fromName message dialog imSessionId (getU32LE mb 67)
                                                     (OM.rawName (getU32LE mb 67) payload))
                    Just faid -> do
                      cb <- readIORef (ucOnIM cfg)
                      cb faid fromName message dialog imSessionId
                    Nothing -> pure ()

-- | A stored message, exactly as it came, BEFORE anything reads or filters it, in a file of its own. The grid's store is
-- empty after one pickup, so the packet is acknowledged only when that file is written ("Viewer.OfflineMessages",
-- 'OM.RawBook'); until then the grid sends it again. Nobody waits here: the disk's answer goes to a thread of its own
-- (PIN class FREE: strings and numbers), which sends the acknowledge.
storedSaveRaw :: UdpConfig -> Word32 -> Word8 -> ByteString -> IO ()
storedSaveRaw cfg seqNum flags payload =
  when (BS.length payload >= 103 && OM.isStored (BS.index payload 81) (getU32LE payload 99)) $ do
    replaying <- NetReplay.isReplayActive
    unless replaying $ do
      -- 'handlePacket' put it in just now, on this thread, and flushes after we return.
      modifyIORef' (ucPendingAcks cfg) (filter (/= seqNum))
      sock <- readIORef (ucSocketRef cfg)
      let hex w = [hx (w `shiftR` 4), hx (w .&. 15)]
          hx n = "0123456789abcdef" !! fromIntegral n
          name = OM.rawName (getU32LE payload 99) payload
          owed = [ (sock, seqNum) | (flags .&. LL_RELIABLE_FLAG) /= 0 ]
      (write, acks) <- atomicModifyIORef' (ucRawBook cfg) (OM.rawArrive name owed)
      mapM_ (storedAck cfg) acks
      when write $ do
        ended <- SFW.swSaveLinesTold (storedRawPath cfg name) SFW.EncUtf8 SFW.MkDir ($ concatMap hex (BS.unpack payload))
        void $ forkIO $ do
          ok <- (== SFW.SavedOk) <$> ended
          (late, leave) <- atomicModifyIORef' (ucRawBook cfg) (OM.rawSaved name ok)
          unless ok $ putStrLn "[OFFLINE-IM] one could not be saved: not acknowledged, the grid sends it again" >> hFlush stdout
          mapM_ (storedAck cfg) late
          storedRawLeave cfg name leave

storedRawPath :: UdpConfig -> String -> FilePath
storedRawPath cfg name = "offline_messages_raw/" ++ uuidToString (ucAgentId cfg) ++ "/" ++ name ++ ".txt"

-- | Acknowledge one packet, on the socket it came by: after a teleport the number would mean another packet, so nothing.
storedAck :: UdpConfig -> (NS.Socket, Word32) -> IO ()
storedAck cfg (sock, seqNum) = do
  cur <- readIORef (ucSocketRef cfg)
  when (cur == sock) $ do
    seq_ <- nextSeq cfg
    let packet = buildAckPacket seq_ [seqNum]
    ok <- udpSendSafe "storedAck" sock packet
    when ok $ do
      NetCap.captureUdpSend packet
      atomicModifyIORef' (ucPacketsSent cfg) (\n -> (n + 1, ()))
      atomicModifyIORef' (ucBytesSent cfg) (\n -> (n + BS.length packet, ()))

storedRawLeave :: UdpConfig -> String -> OM.Leave (IO SFW.Saved) -> IO ()
storedRawLeave cfg name leave = case leave of
  OM.LeaveNow       -> SFW.swDelete (storedRawPath cfg name)
  OM.LeaveAfter ans -> SFW.swDeleteAfter ans (storedRawPath cfg name)
  OM.LeaveAtLogout  -> pure ()
  OM.LeaveNot       -> pure ()

-- | For the logout. Call it BEFORE the histories are read; run what it returns after their save was queued, with that
-- save's answer: the raw copies of the messages that had been shown by the first call go if the save ended well.
storedRawAtLogout :: UdpConfig -> IO (IO SFW.Saved -> IO ())
storedRawAtLogout cfg = do
  names <- OM.rawAtLogout <$> readIORef (ucRawBook cfg)
  pure $ \ans -> mapM_ (SFW.swDeleteAfter ans . storedRawPath cfg) names

storedArrive :: UdpConfig -> OM.StoredIM -> IO ()
storedArrive cfg m = do
  double <- OM.inboxDouble m <$> readIORef (ucInbox cfg)     -- only this thread puts messages in
  when double $
    atomicModifyIORef' (ucRawBook cfg) (OM.rawShown (OM.siRaw m) OM.LeaveAtLogout) >>= storedRawLeave cfg (OM.siRaw m)
  out <- atomicModifyIORef' (ucInbox cfg) (OM.inboxArrive m)
  open <- OM.inboxIsOpen <$> readIORef (ucInbox cfg)
  unless open $ putStrLn "[OFFLINE-IM] one held: the block list has not loaded" >> hFlush stdout
  mapM_ (storedShow cfg) out

storedShow :: UdpConfig -> OM.StoredIM -> IO ()
storedShow cfg m = do
  cb <- readIORef (ucOnStoredIM cfg)
  leave <- cb m
  atomicModifyIORef' (ucRawBook cfg) (OM.rawShown (OM.siRaw m) leave) >>= storedRawLeave cfg (OM.siRaw m)

-- | The held ones, once the block list counts. Receive thread.
storedTake :: UdpConfig -> IO ()
storedTake cfg = atomicModifyIORef' (ucInbox cfg) OM.inboxTake >>= mapM_ (storedShow cfg)

-- | RetrieveInstantMessages (Low 255): send what people wrote while we were offline. Once per login, from
-- 'blockListTick', after the block list counts.
sendRetrieveInstantMessages :: UdpConfig -> IO ()
sendRetrieveInstantMessages cfg = do
  sendBlockBody cfg ([0xFF, 0xFF, 0x00, 0xFF] ++ uuidBytes (ucAgentId cfg) ++ uuidBytes (ucSessionId cfg))
  putStrLn "[OFFLINE-IM] asked for the messages written while we were away"
  hFlush stdout

-- | Send RezMultipleAttachmentsFromInv (Low #396 = 0xFFFF018C), zerocoded.
-- Rezzes attachment objects from inventory. Max 4 objects per packet.
-- Each tuple: (itemId, ownerId, attachPt, itemFlags, groupMask, everyoneMask, nextOwnerMask, name, description)
sendRezMultipleAttachments :: UdpConfig -> LLUUID
                           -> [(LLUUID, LLUUID, Word8, Word32, Word32, Word32, Word32, String, String)]
                           -> IO ()
sendRezMultipleAttachments _ _ [] = pure ()
sendRezMultipleAttachments cfg agentId items = do
  -- Generate a compound message UUID (all packets in batch share this)
  let compoundMsgId = nullUUID  -- server doesn't enforce uniqueness
      totalObjects = fromIntegral (length items) :: Word8
  -- Batch into groups of 4 (Firestorm OBJECTS_PER_PACKET = 4)
  let batches = batchList 4 items
  mapM_ (\(batchIdx, batch) -> do
    seq_ <- nextSeq cfg
    let -- Message body (before zero-coding)
        body = concat
          [ [0xFF, 0xFF, 0x01, 0x8C]    -- Low #396: RezMultipleAttachmentsFromInv
          -- AgentData (Single)
          , uuidBytes (ucAgentId cfg)    -- AgentID
          , uuidBytes (ucSessionId cfg)  -- SessionID
          -- HeaderData (Single)
          , uuidBytes compoundMsgId      -- CompoundMsgID
          , [totalObjects]               -- TotalObjects
          , [0]                                -- FirstDetachAll = FALSE (add, don't replace all)
          -- ObjectData (Variable)
          , [fromIntegral (length batch)]  -- Block count
          , concatMap encodeObject batch
          ]
        rawPacket = BS.pack $ concat
          [ [LL_RELIABLE_FLAG]           -- flags (zero-code flag added by setZeroCodingFlag)
          , packU32BE seq_
          , [0]                          -- no appended acks
          ] ++ body
        -- Apply zero-coding and set the flag
        encoded = setZeroCodingFlag (zeroCodeEncode rawPacket)
    sock_ <- readIORef (ucSocketRef cfg)
    _ <- udpSendSafe "rezMultiAttach" sock_ encoded
    putStrLn $ "[UDP] Sent RezMultipleAttachments packet " ++ show (batchIdx + 1)
             ++ "/" ++ show (length batches)
             ++ " (" ++ show (length batch) ++ " objects, seq=" ++ show seq_ ++ ")"
    hFlush stdout
    ) (zip [0::Int ..] batches)
  where
    encodeObject (itemId, ownerId, attachPt, itemFlags, groupMask, everyoneMask, nextOwnerMask, name, desc) =
      let nameBytes = utf8Bytes name ++ [0] :: [Word8]
          descBytes = utf8Bytes desc ++ [0] :: [Word8]
      in concat
        [ uuidBytes itemId              -- ItemID (UUID)
        , uuidBytes ownerId             -- OwnerID (UUID)
        , [attachPt]                    -- AttachmentPt (U8)
        , packU32LE itemFlags           -- ItemFlags (U32)
        , packU32LE groupMask           -- GroupMask (U32)
        , packU32LE everyoneMask        -- EveryoneMask (U32)
        , packU32LE nextOwnerMask       -- NextOwnerMask (U32)
        , [fromIntegral (length nameBytes)]  -- Name (Var1: 1-byte length prefix)
        , nameBytes
        , [fromIntegral (length descBytes)]  -- Description (Var1: 1-byte length prefix)
        , descBytes
        ]

-- | Split a list into batches of at most n elements.
batchList :: Int -> [a] -> [[a]]
batchList _ [] = []
batchList n xs = let (batch, rest) = splitAt n xs
                 in batch : batchList n rest



-- | Send UpdateInventoryFolder (Low #274 = 0xFFFF0112) to rename a folder
-- (or change its parent/type). This is the legacy UDP path the SL/Firestorm
-- viewers use; there is NO working HTTP capability for folder rename in the
-- current sim cap set (the old "UpdateInventoryFolder" cap does not exist).
--
-- Template (message_template.msg, Low 274 NotTrusted Unencoded):
--   AgentData  Single   { AgentID LLUUID, SessionID LLUUID }
--   FolderData Variable { FolderID LLUUID, ParentID LLUUID, Type S8, Name Variable 1 }
--
-- IMPORTANT: this message is Unencoded (NOT Zerocoded) — do not zero-code.
-- Pass folderType = -1 to keep the existing folder type unchanged.
sendUpdateInventoryFolder :: UdpConfig -> LLUUID -> LLUUID -> Int -> String -> IO ()
sendUpdateInventoryFolder cfg folderId parentId folderType name = do
  seq_ <- nextSeq cfg
  let nameBytes = utf8Bytes name ++ [0] :: [Word8]  -- NUL-terminated, length includes NUL
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]                          -- no appended acks
        , [0xFF, 0xFF, 0x01, 0x12]     -- Low #274: UpdateInventoryFolder
        -- AgentData (Single)
        , uuidBytes (ucAgentId cfg)    -- AgentID
        , uuidBytes (ucSessionId cfg)  -- SessionID
        -- FolderData (Variable) — one block
        , [1]                          -- block count
        , uuidBytes folderId           -- FolderID
        , uuidBytes parentId           -- ParentID
        , [fromIntegral folderType :: Word8]  -- Type (S8; -1 -> 0xFF two's-complement)
        , [fromIntegral (length nameBytes)]  -- Name length (Var1, includes NUL)
        , nameBytes
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent UpdateInventoryFolder (folder="
           ++ take 8 (uuidToString folderId) ++ "... name=" ++ show name
           ++ " parent=" ++ take 8 (uuidToString parentId) ++ "... seq=" ++ show seq_ ++ ")"
  hFlush stdout

-- | Send RemoveInventoryItem (Low #270 = 0xFFFF010E) to DELETE inventory
-- item(s). Primary use: remove a worn wearable's Current-Outfit-Folder LINK so
-- the sim rebakes it off — the correct wearable-removal path (silentDetach/#397
-- DetachAttachmentIntoInv is the ATTACHMENT message the sim ignores for clothing).
-- There is no working HTTP remove cap in this sim's cap set (same missing-cap
-- fate as move/rename), so this is the UDP fallback, mirroring
-- sendUpdateInventoryFolder above.
--
-- Opcode #270 is triangulated from two in-repo anchors — UpdateCreateInventoryItem
-- =#267 (the receive dispatch) and UpdateInventoryFolder=#274 (0x0112, the send
-- above) — which bracket RemoveInventoryItem at #270 (0x010E) in the canonical
-- message_template.msg order (Move/Copy/Remove-Item / ChangeFlags / SaveAsset /
-- CreateFolder). Confirm on the first live take-off.
--
-- Template (message_template.msg, Low 270 NotTrusted Unencoded):
--   AgentData     Single   { AgentID LLUUID, SessionID LLUUID }
--   InventoryData Variable { ItemID LLUUID }
-- IMPORTANT: Unencoded (NOT Zerocoded), like UpdateInventoryFolder.
--
-- CALLER CONTRACT (load-bearing): only ever pass COF-LINK item ids (which live in
-- the Current Outfit folder and are the ids tracked in the worn set). Passing a
-- real garment item id would PURGE the garment from inventory. Callers must
-- assert worn-set membership before calling.
sendRemoveInventoryItem :: UdpConfig -> [LLUUID] -> IO ()
sendRemoveInventoryItem _   []      = pure ()
sendRemoveInventoryItem cfg itemIds = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]                          -- no appended acks
        , [0xFF, 0xFF, 0x01, 0x0E]     -- Low #270: RemoveInventoryItem
        -- AgentData (Single)
        , uuidBytes (ucAgentId cfg)    -- AgentID
        , uuidBytes (ucSessionId cfg)  -- SessionID
        -- InventoryData (Variable) — one block per item id
        , [fromIntegral (length itemIds)]     -- block count
        , concatMap uuidBytes itemIds         -- ItemID per block
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent RemoveInventoryItem (" ++ show (length itemIds) ++ " item(s))"
  hFlush stdout

-- | Send MoveInventoryItem (Low #268 = 0xFFFF010C) to move inventory item(s)
-- into another folder (W4: Delete = move to Trash, and Cut / Paste). There is
-- no move cap in this sim's cap set and AISv3 does not implement item MOVE, so
-- this UDP message is the route. The sim answers with BulkUpdateInventory,
-- which the receive path already merges.
--
-- Template (the public SL wiki message page, Low NotTrusted Zerocoded):
--   AgentData     Single   { AgentID LLUUID, SessionID LLUUID, Stamp BOOL }
--   InventoryData Variable { ItemID LLUUID, FolderID LLUUID, NewName Variable 1 }
-- Sent unencoded with the zerocode header bit clear (the bit tells the
-- receiver, as for our other unencoded sends). Opcode #268 is triangulated as
-- #270 above was (UpdateCreateInventoryItem = #267, then Move, Copy, Remove =
-- #270); the first live move confirms it. Stamp = FALSE; NewName = the item's
-- current name (it keeps its name). At most 8 items per packet.
--
-- CALLER CONTRACT: the caller has guarded every move (Viewer.OutfitStore
-- 'moveRefusal': our own items only, nothing worn, nothing in the COF).
sendMoveInventoryItem :: UdpConfig -> [(LLUUID, LLUUID, String)] -> IO ()
sendMoveInventoryItem cfg moves = mapM_ sendBatch (batchList 8 moves)
  where
    sendBatch batch = do
      seq_ <- nextSeq cfg
      let block (itemId, folderId, name) =
            let nameBytes = take 254 (utf8Bytes name) ++ [0] :: [Word8]  -- NUL-terminated, Var1
            in concat [ uuidBytes itemId, uuidBytes folderId
                      , [fromIntegral (length nameBytes)], nameBytes ]
          packet = BS.pack $ concat
            [ [LL_RELIABLE_FLAG]
            , packU32BE seq_
            , [0]                          -- no appended acks
            , [0xFF, 0xFF, 0x01, 0x0C]     -- Low #268: MoveInventoryItem
            -- AgentData (Single)
            , uuidBytes (ucAgentId cfg)    -- AgentID
            , uuidBytes (ucSessionId cfg)  -- SessionID
            , [0]                          -- Stamp (BOOL) = FALSE
            -- InventoryData (Variable) — one block per item
            , [fromIntegral (length batch)]
            , concatMap block batch
            ]
      sendCounted cfg packet
      putStrLn $ "[UDP] Sent MoveInventoryItem (" ++ show (length batch) ++ " item(s) -> "
               ++ unwords [ take 8 (uuidToString f) | (_, f, _) <- take 1 batch ] ++ "... seq=" ++ show seq_ ++ ")"
      hFlush stdout

-- | [LIB] Send CopyInventoryItem (Low #269 = 0xFFFF010D, Zerocoded): copy ONE Library item into our
-- inventory (lane-GUI Library v1, 12-18). The bytes are 'Viewer.Library.copyInventoryItemPacket' (pure;
-- library-selftest checks them against the verbatim public message template). OldAgentID = the
-- Library owner; NewName = the item's name. The sim answers with BulkUpdateInventory, which the
-- receive path already merges (the caller also marks the destination folder stale itself).
sendCopyInventoryItem :: UdpConfig -> Word32 -> LLUUID -> LLUUID -> LLUUID -> String -> IO ()
sendCopyInventoryItem cfg callbackId oldAgentId oldItemId newFolderId newName = do
  seq_ <- nextSeq cfg
  sendCounted cfg (copyInventoryItemPacket (ucAgentId cfg) (ucSessionId cfg) seq_ callbackId
                                           oldAgentId oldItemId newFolderId newName)
  putStrLn $ "[UDP] Sent CopyInventoryItem cb=" ++ show callbackId ++ " item=" ++ take 8 (uuidToString oldItemId)
           ++ " -> " ++ take 8 (uuidToString newFolderId) ++ " seq=" ++ show seq_
  hFlush stdout

-- | Send CreateInventoryItem (Low #305 = 0xFFFF0131), zerocoded as the public message template marks
-- it (template sha8 1D133208, lines 6834-6852). The template has NO position field: the simulator
-- makes a landmark where the agent stands (to be proven by the landmarks leg). The answer is
-- UpdateCreateInventoryItem (Low #267, handleUpdateCreateInventoryItem), whose block carries our
-- CallbackID back. The new item lands in the folder through the existing reply callback.
sendCreateInventoryItem :: UdpConfig -> Word32 -> LLUUID -> Word32 -> Int -> Int -> String -> IO ()
sendCreateInventoryItem cfg callbackId folderId nextOwnerMask assetType invType name = do
  seq_ <- nextSeq cfg
  sendCounted cfg (createInventoryItemPacket (ucAgentId cfg) (ucSessionId cfg) seq_ callbackId folderId
                                             nextOwnerMask assetType invType name)

-- | Pure: the whole CreateInventoryItem packet (header, Low 305, AgentData, InventoryBlock in template
-- order), zerocoded with the flag set. TransactionID is null (no asset upload) and Description is "".
createInventoryItemPacket :: LLUUID -> LLUUID -> Word32 -> Word32 -> LLUUID -> Word32 -> Int -> Int -> String
                          -> ByteString
createInventoryItemPacket agentId sessionId seq_ callbackId folderId nextOwnerMask assetType invType name =
  let nameBytes = take 254 (utf8Bytes name) ++ [0] :: [Word8]   -- NUL-terminated, Var1
      raw = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]           -- flags (the zerocode flag is set below)
        , packU32BE seq_
        , [0]                          -- no appended acks
        , [0xFF, 0xFF, 0x01, 0x31]     -- Low #305: CreateInventoryItem
        -- AgentData (Single)
        , uuidBytes agentId            -- AgentID
        , uuidBytes sessionId          -- SessionID
        -- InventoryBlock (Single)
        , packU32LE callbackId         -- CallbackID (U32): the reply carries it back
        , uuidBytes folderId           -- FolderID
        , uuidBytes nullUUID           -- TransactionID: none
        , packU32LE nextOwnerMask      -- NextOwnerMask (U32)
        , [fromIntegral assetType]     -- Type (S8)
        , [fromIntegral invType]       -- InvType (S8)
        , [0]                          -- WearableType (U8)
        , [fromIntegral (length nameBytes)], nameBytes  -- Name (Variable 1)
        , [1, 0]                       -- Description (Variable 1) = ""
        ]
  in setZeroCodingFlag (zeroCodeEncode raw)

-- | Landmark creates waiting for their reply: CallbackID -> (name, monotonic send time). The counter
-- makes every CallbackID of a session distinct (the m31 gate checks 3 quick creates). Written by the
-- create path (render thread) and the reply handler (UDP receive thread): atomicModifyIORef' only,
-- and every new map is forced before it is published (Data.Map.Strict, values forced too), so no
-- thread ever forces a thunk another thread made. PIN class: FREE (POD map, any lane).
{-# NOINLINE landmarkCreatesRef #-}
landmarkCreatesRef :: IORef (Word32, Map.Map Word32 (String, Double))
landmarkCreatesRef = unsafePerformIO (newIORef (0, Map.empty))

-- | Register one landmark create; returns its CallbackID (1, 2, 3, ... in this session).
landmarkCreateBegin :: String -> IO Word32
landmarkCreateBegin name = do
  now <- getMonotonicTime
  atomicModifyIORef' landmarkCreatesRef $ \(n, m) ->
    let cb = n + 1
        m' = Map.insert cb (name, now) m
    in length name `seq` m' `seq` ((cb, m'), cb)

-- | A reply arrived for this CallbackID: True once if it was one of our pending landmark creates.
landmarkCreateReplied :: Word32 -> IO Bool
landmarkCreateReplied cb = atomicModifyIORef' landmarkCreatesRef $ \(n, m) ->
  let m' = Map.delete cb m in m' `seq` ((n, m'), Map.member cb m)

-- | Take every create sent more than @secs@ seconds ago with no reply (each is returned once).
-- Called every frame: with nothing pending it is one readIORef and no clock read.
landmarkCreateExpired :: Double -> IO [(Word32, String)]
landmarkCreateExpired secs = do
  (_, pending) <- readIORef landmarkCreatesRef
  if Map.null pending then pure [] else do
    now <- getMonotonicTime
    atomicModifyIORef' landmarkCreatesRef $ \(n, m) ->
      let (late, keep) = Map.partition (\(_, t) -> now - t > secs) m
          out = [ (cb, nm) | (cb, (nm, _)) <- Map.toList late ]
      in keep `seq` length out `seq` ((n, keep), out)

-- | Send AgentAnimation (High 5) to start or stop animations.
-- anims is a list of (animUUID, startFlag) where True = start, False = stop.
sendAgentAnimation :: UdpConfig -> [(LLUUID, Bool)] -> IO ()
sendAgentAnimation cfg anims = do
  seq_ <- nextSeq cfg
  let nAnims = length anims
      animBytes = concatMap (\(anim, start) ->
        uuidBytes anim ++ [if start then 1 else 0]) anims
      packet = BS.pack $ concat
        [ [0x00]  -- no flags (high frequency, not reliable)
        , packU32BE seq_
        , [0]  -- no appended acks
        , [5]  -- High #5: AgentAnimation
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , [fromIntegral nAnims]  -- block count
        ] ++ animBytes
        ++ [0]  -- PhysicalAvatarEventList: block count 0 (template :1717-1720; AO FIX PAPER 6E723266)
  sendCounted cfg packet
  -- [AGENTANIM] (lane-BUG P3, AO paper 9ED28247 sec 5): one line per call, so our own starts and
  -- stops are visible (the 11-08 log had none). Callers: the UI stop-all / play, the [FLYSYNC]
  -- stale-fly stop, the [SELFANIM] left-behind stop, the [SELFANIM] unseat stop. None runs per frame.
  putStrLn ("[AGENTANIM] send seq=" ++ show seq_ ++ " n=" ++ show nAnims ++ " "
            ++ unwords [ (if start then "start:" else "stop:") ++ take 8 (uuidToString a)
                       | (a, start) <- anims ])
  hFlush stdout

-- | Send GroupMembersRequest (Low #366).
-- GroupData: GroupID, RequestID (random UUID for tracking).
sendGroupMembersRequest :: UdpConfig -> LLUUID -> IO ()
sendGroupMembersRequest cfg groupId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x6E]  -- Low #366: GroupMembersRequest
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes groupId
        , uuidBytes groupId  -- RequestID = GroupID (use as correlation)
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent GroupMembersRequest for " ++ maskGroupId (uuidToString groupId) ++ "..."
  hFlush stdout

-- | Send GroupProfileRequest (Low #351 = 0x015F).
sendGroupProfileRequest :: UdpConfig -> LLUUID -> IO ()
sendGroupProfileRequest cfg groupId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x5F]  -- Low #351: GroupProfileRequest
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes groupId
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent GroupProfileRequest for " ++ maskGroupId (uuidToString groupId) ++ "..."
  hFlush stdout

-- | Send DirFindQuery (Low #31) for group search.
-- Uses QueryFlags = 4 (DFQ_GROUPS).
sendDirFindGroups :: UdpConfig -> LLUUID -> String -> Int -> IO ()
sendDirFindGroups cfg queryId searchText pageStart = do
  seq_ <- nextSeq cfg
  let queryBytes = utf8Bytes searchText ++ [0] :: [Word8]
      queryLen = length queryBytes
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x1F]  -- Low #31: DirFindQuery
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes queryId
        , [fromIntegral queryLen]  -- Var1 length
        , queryBytes
        , packU32LE 0x07000010  -- DFQ_GROUPS | DFQ_INC_PG | DFQ_INC_MATURE | DFQ_INC_ADULT
        , packS32LE (fromIntegral pageStart)
        ]
  sendCounted cfg packet
  putStrLn $ "[GROUPS] Sent DirFindQuery(groups): " ++ maskFreeText searchText
  hFlush stdout

-- | Send JoinGroupRequest (Low #339 = 0x0153).
sendJoinGroupRequest :: UdpConfig -> LLUUID -> IO ()
sendJoinGroupRequest cfg groupId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x57]  -- Low #343: JoinGroupRequest (audit fix: was 339 = CreateGroupRequest)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes groupId
        ]
  sendCounted cfg packet
  putStrLn $ "[GROUPS] Sent JoinGroupRequest for " ++ maskGroupId (uuidToString groupId) ++ "..."
  hFlush stdout

-- | Send InviteGroupRequest (Low #340 = 0x0154).
-- Invite an avatar to a group with a specific role.
sendInviteGroupRequest :: UdpConfig -> LLUUID -> LLUUID -> LLUUID -> IO ()
sendInviteGroupRequest cfg groupId inviteeId roleId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x5D]  -- Low #349: InviteGroupRequest (audit fix: was 340 = CreateGroupReply)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- GroupData:
        , uuidBytes groupId
        -- InviteData (1 block):
        , [1]  -- block count
        , uuidBytes inviteeId
        , uuidBytes roleId
        ]
  sendCounted cfg packet
  putStrLn $ "[GROUPS] Sent InviteGroupRequest: group=" ++ maskGroupId (uuidToString groupId)
          ++ " invitee=" ++ maskAvatarId (uuidToString inviteeId)
  hFlush stdout

-- | Send ScriptAnswerYes (Low #132 = 0x0084).
-- Grants script permissions to a scripted object.
sendScriptAnswerYes :: UdpConfig -> LLUUID -> LLUUID -> Int32 -> IO ()
sendScriptAnswerYes cfg taskId itemId questions = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x84]  -- Low #132: ScriptAnswerYes (audit fix: was 347 = LeaveGroupRequest)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes taskId
        , uuidBytes itemId
        , packS32LE questions
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent ScriptAnswerYes: permissions=" ++ show questions
  hFlush stdout

-- | Send EstateOwnerMessage (Low #260 = 0x0104) — kick avatar from estate.
-- Method "kickestate", parameter is the target agent UUID string.
sendEjectUser :: UdpConfig -> LLUUID -> IO ()
sendEjectUser cfg targetId = do
  seq_ <- nextSeq cfg
  let targetStr = uuidToString targetId
      targetBytes = utf8Bytes targetStr :: [Word8]
      nullUuid = replicate 16 0
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x04]  -- Low #260: EstateOwnerMessage
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , nullUuid                    -- TransactionID (zero)
        -- MethodData:
        , [fromIntegral (length ("kickestate" :: String))]
        , utf8Bytes ("kickestate" :: String)
        , nullUuid                    -- Invoice (zero)
        -- ParamList (1 block):
        , [1]  -- block count
        , [fromIntegral (length targetBytes)]
        , targetBytes
        ]
  sendCounted cfg packet
  putStrLn $ "[ESTATE] Sent EjectUser for " ++ maskAvatarId (uuidToString targetId) ++ "..."
  hFlush stdout

-- | Send EstateOwnerMessage (Low #260) — freeze avatar in estate.
-- Method "estateaccessdelta", flags=64 (EstateAccessBanAgent), parameter is target UUID.
sendFreezeUser :: UdpConfig -> LLUUID -> IO ()
sendFreezeUser cfg targetId = do
  seq_ <- nextSeq cfg
  let targetStr = uuidToString targetId
      targetBytes = utf8Bytes targetStr :: [Word8]
      nullUuid = replicate 16 0
      flagStr = "64"  -- ESTATE_ACCESS_BANNED_AGENT_ADD
      flagBytes = utf8Bytes flagStr :: [Word8]
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x04]  -- Low #260: EstateOwnerMessage
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , nullUuid                    -- TransactionID
        -- MethodData:
        , [fromIntegral (length ("estateaccessdelta" :: String))]
        , utf8Bytes ("estateaccessdelta" :: String)
        , nullUuid                    -- Invoice
        -- ParamList (2 blocks):
        , [2]  -- block count
        , [fromIntegral (length flagBytes)]
        , flagBytes
        , [fromIntegral (length targetBytes)]
        , targetBytes
        ]
  sendCounted cfg packet
  putStrLn $ "[ESTATE] Sent estate ban for " ++ maskAvatarId (uuidToString targetId) ++ "..."
  hFlush stdout

-- | Send TerminateFriendship (Low #192).
sendTerminateFriendship :: UdpConfig -> LLUUID -> IO ()
sendTerminateFriendship cfg friendId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x2C]  -- Low #300: TerminateFriendship (audit fix: was 192 = ForceScriptControlRelease)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes friendId
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent TerminateFriendship for " ++ maskAvatarId (uuidToString friendId) ++ "..."
  hFlush stdout

-- | Offer friendship: an instant message with dialog 38.  [A5] Its ID names OUR Calling Cards folder, where the new
-- card goes when they say yes (github.com/secondlife/viewer, release 26.4, indra/newview/llavataractions.cpp:1490).
-- We used to send the other person's own ID there.
sendFriendshipOffer :: UdpConfig -> LLUUID -> LLUUID -> String -> IO ()
sendFriendshipOffer cfg callingCards target myName =
  sendInstantMessage cfg target callingCards myName "" 38

-- | Answer a friendship offer.  [A5] Yes = AcceptFriendship (Low #297), no = DeclineFriendship (Low #298).  Both name
-- the offer by the ID its message came with; yes also names our Calling Cards folder, where the new card goes.  The
-- region holds the offer until one of the two arrives.  Linden's viewer sends the other person no IM of its own (39 /
-- 40), so neither do we.  Fields: Linden's message_template.msg.  Moment: github.com/secondlife/viewer, release 26.4
-- (e960123), indra/newview/llviewermessage.cpp:287 and :327.
sendFriendshipAnswer :: UdpConfig -> LLUUID -> Bool -> LLUUID -> IO ()
sendFriendshipAnswer cfg callingCards accept offerId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, if accept then 0x29 else 0x2A]
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes offerId
        , if accept then 1 : uuidBytes callingCards else []  -- FolderData, one entry
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent " ++ (if accept then "AcceptFriendship" else "DeclineFriendship")
  hFlush stdout

-- | Send GrantUserRights (Low #373 = 0x0175).
-- Grant or revoke friend permissions (online, map, edit).
-- rights: bitmask, 1 = sees us online, 2 = sees us on the map, 4 = may edit our objects
-- (github.com/secondlife/viewer, release 26.4 (e960123), indra/llinventory/lluserrelations.h:99-102).
sendGrantUserRights :: UdpConfig -> LLUUID -> Int -> IO ()
sendGrantUserRights cfg friendId rights = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x40]  -- Low #320: GrantUserRights (audit fix: was 373 = GroupRoleMembersRequest)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , [1]  -- Rights block count = 1
        , uuidBytes friendId
        , packU32LE (fromIntegral rights)
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent GrantUserRights to " ++ maskAvatarId (uuidToString friendId) ++ " rights=" ++ show rights
  hFlush stdout

-- | Send ActivateGroup (Low #348 = 0x015C).
-- Sets the agent's active group title.
sendActivateGroup :: UdpConfig -> LLUUID -> IO ()
sendActivateGroup cfg groupId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x70]  -- Low #368: ActivateGroup (audit fix: was 348 = LeaveGroupReply)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes groupId
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent ActivateGroup for " ++ maskGroupId (uuidToString groupId) ++ "..."
  hFlush stdout

-- | Send LeaveGroupRequest (Low #341 = 0x0155).
sendLeaveGroupRequest :: UdpConfig -> LLUUID -> IO ()
sendLeaveGroupRequest cfg groupId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x5B]  -- Low #347: LeaveGroupRequest (audit fix: was 341 = UpdateGroupInfo)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes groupId
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent LeaveGroupRequest for " ++ maskGroupId (uuidToString groupId) ++ "..."
  hFlush stdout

-- | Friend presence as the SIM last told us, keyed by UUID string.
--
-- ⭐ WHY THIS LIVES AT THE PROTOCOL LAYER, NOT IN THE GUI (2026-09-13).
-- The sim pushes the login-time presence snapshot (every friend already online)
-- as one or more OnlineNotification messages within the first seconds after
-- CompleteAgentMovement. The viewer's friends map does not exist yet at that
-- point: `OpenGirl.hs` forks the receive loop, binds `ucOnOnline` ~150 lines
-- later, and only seeds `gsFriends` from the login reply's buddy-list ~570 lines
-- after THAT. Every notification landing in that window used to be dropped —
-- `guiSetFriendOnline` is a `Map.adjust`, which is a silent no-op on a key that
-- is not there yet — and anything that did land was then overwritten by the
-- seed's `Map.insert` with online=False. Result: a friends list that showed
-- everyone offline until somebody happened to toggle.
--
-- Recording here fixes both halves at once, because this ref is live from
-- process start (before any callback binding) and survives the seed. The seed
-- replays it (`replayFriendOnlineSnapshot`). It is never cleared: friend
-- presence is grid-wide state, not region state, so it stays correct across
-- teleports and across the new UdpConfig a region change builds.
{-# NOINLINE friendOnlineSnapshotRef #-}
friendOnlineSnapshotRef :: IORef (Map.Map String Bool)
friendOnlineSnapshotRef = unsafePerformIO (newIORef Map.empty)

-- | Everything the sim has told us about friend presence so far.
friendOnlineSnapshot :: IO [(String, Bool)]
friendOnlineSnapshot = Map.toList <$> readIORef friendOnlineSnapshotRef

-- | Handle OnlineNotification (Low 322) / OfflineNotification (Low 323).
-- AgentBlock: Variable count of AgentID (UUID).
--
-- EVERY block is decoded, not just the first: the login presence snapshot is a
-- single message carrying one AgentBlock per online friend.
handleOnlineNotification :: UdpConfig -> ByteString -> Bool -> IO ()
handleOnlineNotification cfg payload isOnline = do
  let len = BS.length payload
  if len < 1
    then pure ()
    else do
      let count = fromIntegral (BS.index payload 0) :: Int
          agentIds =
            [ agentId
            | i <- [0 .. count - 1]
            , let off = 1 + i * 16
            , off + 16 <= len
            , Just agentId <- [uuidFromBytes (BS.take 16 (BS.drop off payload))]
            ]
      unless (null agentIds) $ do
        -- Record BEFORE dispatching: the callback may still be the startup
        -- no-op, and this ref is what the buddy-list seed replays from.
        modifyIORef' friendOnlineSnapshotRef $ \m ->
          foldl' (\acc a -> Map.insert (uuidToString a) isOnline acc) m agentIds
        cb <- readIORef (ucOnOnline cfg)
        cb agentIds isOnline

-- | Handle ChangeUserRights (Low 321).
-- AgentData: AgentID(16) = who gives the rights
-- Rights (variable): AgentRelated(16) = who gets them, RelatedRights(S32)
handleGrantUserRights :: UdpConfig -> ByteString -> IO ()
handleGrantUserRights cfg payload = do
  let len = BS.length payload
  -- ChangeUserRights (Low 321): AgentData = AgentID ONLY (16 bytes — not the
  -- 32-byte AgentID+SessionID of the outbound GrantUserRights request), then
  -- Rights count (1 byte) + count × (AgentRelated UUID 16 + RelatedRights S32).
  if len < 17
    then pure ()
    else do
      let count = fromIntegral (BS.index payload 16) :: Int
          giver = uuidFromBytes (BS.take 16 payload)
      cb <- readIORef (ucOnGrantRights cfg)
      mapM_ (\i -> do
        let off = 17 + i * 20  -- 16 (UUID) + 4 (S32)
        if off + 20 <= len
          then case (giver, uuidFromBytes (BS.take 16 (BS.drop off payload))) of
            (Just from, Just agentId) -> do
              let rights = getS32LE payload (off + 16)
              cb from agentId (fromIntegral rights)
            _ -> pure ()
          else pure ()
        ) [0..count-1]

-- | Handle UUIDNameReply (Low 236).
-- UUIDNameBlock (variable count): ID(UUID), FirstName(Var1), LastName(Var1)
handleUUIDNameReply :: UdpConfig -> ByteString -> IO ()
handleUUIDNameReply cfg payload = do
  let len = BS.length payload
  if len < 1
    then pure ()
    else do
      let count = fromIntegral (BS.index payload 0) :: Int
      cb <- readIORef (ucOnNameReply cfg)
      parseNames cb 1 count
  where
    parseNames _ _ 0 = pure ()
    parseNames cb off remaining = do
      let len = BS.length payload
      if off + 16 > len
        then pure ()
        else case uuidFromBytes (BS.take 16 (BS.drop off payload)) of
          Nothing -> pure ()
          Just agentId -> do
            let fnOff = off + 16
            if fnOff >= len
              then pure ()
              else do
                let fnLen = fromIntegral (BS.index payload fnOff) :: Int
                    firstName = utf8Decode (BS.take fnLen (BS.drop (fnOff + 1) payload))
                    lnOff = fnOff + 1 + fnLen
                if lnOff >= len
                  then pure ()
                  else do
                    let lnLen = fromIntegral (BS.index payload lnOff) :: Int
                        lastName = utf8Decode (BS.take lnLen (BS.drop (lnOff + 1) payload))
                        nextOff = lnOff + 1 + lnLen
                    cb agentId (takeWhile (/= '\0') firstName) (takeWhile (/= '\0') lastName)
                    parseNames cb nextOff (remaining - 1)

-- | Handle UUIDGroupNameReply (Low 238): each block is one group's ID + name.
handleUUIDGroupNameReply :: UdpConfig -> ByteString -> IO ()
handleUUIDGroupNameReply cfg payload = do
  cb <- readIORef (ucOnGroupNameReply cfg)
  mapM_ (uncurry cb) (NL.decodeUUIDGroupNameReply payload)

-- | Send UUIDGroupNameRequest (Low 237) to resolve group UUIDs to names, any group
-- (membership not needed). Batches of at most 50: 10 B header + 1 B count + 50 x 16 B = 811 B,
-- one UDP packet (255, the U8 count's limit, would be ~4 KB). About Land asks for <= 2.
sendUUIDGroupNameRequest :: UdpConfig -> [LLUUID] -> IO ()
sendUUIDGroupNameRequest _ [] = pure ()
sendUUIDGroupNameRequest cfg uuids = do
  let (now, later) = splitAt 50 uuids
  seq_ <- nextSeq cfg
  sendCounted cfg (NL.encodeUUIDGroupNameRequest seq_ now)
  sendUUIDGroupNameRequest cfg later

-- | Send UUIDNameRequest (Low 235) to resolve agent UUIDs to names.
-- UUIDNameBlock: variable count of ID (UUID). The count is one byte, so the ids go out
-- in packets of at most 50 (Viewer.NameRequestBatch), each with its own sequence number.
sendUUIDNameRequest :: UdpConfig -> [LLUUID] -> IO ()
sendUUIDNameRequest _ [] = pure ()
sendUUIDNameRequest cfg uuids =
  mapM_ (\batch -> do
          seq_ <- nextSeq cfg
          sendCounted cfg (NRB.nameRequestPacket seq_ (map uuidBytesRaw batch)))
        (NRB.nameRequestBatches uuids)
  where
    uuidBytesRaw uuid =
      let s = filter (/= '-') (uuidToString uuid)
      in hexToBytes s
    hexToBytes [] = []
    hexToBytes (a:b:rest) = hexByte a b : hexToBytes rest
    hexToBytes _ = []
    hexByte a b = fromIntegral (hexD a * 16 + hexD b)
    hexD c
      | c >= '0' && c <= '9' = fromEnum c - fromEnum '0'
      | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
      | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
      | otherwise = 0

-- | Handle CoarseLocationUpdate (Medium 6).
-- Location block: count(U8), then count * (X U8, Y U8, Z U8)
-- Index block: You(Int16), Prey(Int16)
-- AgentData block: count(U8), then count * UUID(16)
handleCoarseLocationUpdate :: UdpConfig -> ByteString -> IO ()
handleCoarseLocationUpdate cfg payload = do
  let len = BS.length payload
  if len < 1
    then pure ()
    else do
      let locCount = fromIntegral (BS.index payload 0) :: Int
          locEnd = 1 + locCount * 3
      if len < locEnd + 4  -- need Index block (4 bytes)
        then pure ()
        else do
          let positions = [ ( BS.index payload (1 + i*3)
                            , BS.index payload (1 + i*3 + 1)
                            , BS.index payload (1 + i*3 + 2)
                            ) | i <- [0..locCount-1] ]
              -- R2-16: "You" is a signed S16 (-1 = "no you"); getU16LE turned
              -- -1 into 65535. Masked today (consumers guard >=0 && <len), but
              -- decode it correctly.
              youIdx = getS16LE payload locEnd
              -- Skip Prey index (2 bytes)
              agentOff = locEnd + 4
          if len < agentOff + 1
            then pure ()
            else do
              let agentCount = fromIntegral (BS.index payload agentOff) :: Int
                  agents = [ case uuidFromBytes (BS.take 16 (BS.drop (agentOff + 1 + i*16) payload)) of
                               Just uid -> uid
                               Nothing  -> nullUUID
                           | i <- [0..agentCount-1]
                           , agentOff + 1 + (i+1)*16 <= len ]
              cb <- readIORef (ucOnNearby cfg)
              cb positions agents youIdx

-- | Send AgentUpdate (High 4) to tell the sim our camera + agent state.
-- Takes camera position and forward direction in SL coordinates.
-- Reads control flags from ucControlFlags TVar (set by main thread).
-- | Leg-only witness (OPENGIRL_BODYROT_LOG=1): one [BODYROT] line per AgentUpdate with the sent, drawn and camera
-- yaw, for the face-camera option's gate (sent == drawn while standing with the option OFF).
{-# NOINLINE bodyRotLogOn #-}
bodyRotLogOn :: Bool
bodyRotLogOn = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_BODYROT_LOG")

-- | Leg-only witness (OPENGIRL_CTLFLAGS_LOG=1, diagnostic, default OFF): one [CTLFLAGS] line per
-- AgentUpdate with the ControlFlags word that went out (CROUCH-ON-GROUND leg: counts the
-- 0x00008000 one-shots and proves 0x40000000 never goes out).
{-# NOINLINE ctlFlagsLogOn #-}
ctlFlagsLogOn :: Bool
ctlFlagsLogOn = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_CTLFLAGS_LOG")

sendAgentUpdate :: UdpConfig -> (Float,Float,Float) -> (Float,Float,Float) -> IO ()
sendAgentUpdate cfg (cx,cy,cz) (fx,fy,fz) = do
  seq_ <- nextSeq cfg
  controlFlags <- atomically $ do
    flags <- readTVar (ucControlFlags cfg)
    -- Clear one-shot flags (STAND_UP = 0x00010000, FINISH_ANIM = 0x00008000) after reading
    let oneShot = 0x00010000 .|. agentControlFinishAnim :: Word32
    when (flags .&. oneShot /= 0) $
      writeTVar (ucControlFlags cfg) $! (flags .&. complement oneShot)
    pure flags
  when ctlFlagsLogOn $
    putStrLn ("[CTLFLAGS] seq=" ++ show seq_ ++ " flags=0x" ++ showHex controlFlags "")
  when (controlFlags .&. agentControlFinishAnim /= 0) $ do
    putStrLn ("[STANDUP] finish-anim flag 0x8000 sent seq=" ++ show seq_)
    hFlush stdout
  -- === DESCRIPTOR-RADIUS PROBE hook (2026-08-17, diagnostic, DEFAULT OFF) ===
  -- Disarmed this returns ((cx,cy,cz), (fx,fy,fz), 128.0) — the exact values the
  -- shipped path used, so the NEGCTL is byte-identical by construction.
  -- Armed, it may rewrite the CAMERA claim (position + at/left/up) and the Far claim.
  -- It deliberately does NOT feed `yaw` below: bodyQuat stays derived from the TRUE
  -- forward, so the probe is never visible to another resident. Do not "simplify"
  -- this by routing yaw through pfwd — that turns a self-state claim into an
  -- outward-facing one, which the probe's safety scope forbids.
  ((pcx,pcy,pcz), pfwd, farClaim) <- RP.radiusProbeAgentOverride (cx,cy,cz) (fx,fy,fz)
  -- BodyRotation = the body yaw we DRAW (ucBodyYaw), not the camera heading (owner ruling 2026-09-24: "face the
  -- camera direction while standing" is an Avatars-panel option, default OFF). With the option ON the render loop
  -- keeps ucBodyYaw on the camera heading, so ON sends the camera yaw as before. NaN (not yet initialised from the
  -- avatar's first ObjectUpdate) falls back to the camera heading. The post-TP nudge still wobbles only the camera
  -- axes below (its interest-list purpose); it no longer turns the avatar for other residents.
  drawnYaw <- atomically (readTVar (ucBodyYaw cfg))
  let camYawSL = atan2 fy fx
      sentYaw = if isNaN drawnYaw then camYawSL else drawnYaw
  when bodyRotLogOn $
    putStrLn ("[BODYROT] seq=" ++ show seq_ ++ " sentYawDeg=" ++ show (sentYaw * 180 / pi)
              ++ " drawnYawDeg=" ++ show (drawnYaw * 180 / pi) ++ " camYawDeg=" ++ show (camYawSL * 180 / pi))
  let -- Body rotation: quaternion around Z for the drawn body yaw (see above)
      -- SL: X=forward, Y=left, Z=up. Yaw rotation around Z axis.
      yaw = sentYaw  -- angle from +X toward +Y in SL coords
      halfYaw = yaw / 2
      -- Quaternion for rotation around Z axis: (0, 0, sin(θ/2), cos(θ/2))
      -- Packed quaternion omits W (largest component), stores X,Y,Z
      bodyQuat = packVec3F 0 0 (sin halfYaw)
      headQuat = packVec3F 0 0 0  -- head rotation: identity (look direction from camera)
      cameraPos = packVec3F pcx pcy pcz
      -- SL convention: Z-up, X-forward, Y-left
      -- Compute left and up from forward via cross products
      slUp = (0, 0, 1) :: (Float, Float, Float)
      fwd  = vNorm3 pfwd
      left = vNorm3 (vCross3 slUp fwd)
      up   = vCross3 fwd left
      (ax,ay,az) = fwd
      (lx,ly,lz) = left
      (ux,uy,uz) = up
      cameraAt   = packVec3F ax ay az
      cameraLeft = packVec3F lx ly lz
      cameraUp   = packVec3F ux uy uz
      drawDist   = packF32 farClaim
      body = BS.pack $ concat
        [ [0x04]
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , bodyQuat
        , headQuat
        , [0]
        , cameraPos
        , cameraAt
        , cameraLeft
        , cameraUp
        , drawDist
        , packU32LE controlFlags
        , [0]
        ]
  -- 2026-08-02: AgentUpdate is UNRELIABLE in the LL protocol — it's a 10Hz
  -- telemetry stream; the next one supersedes a lost one. We used to flag
  -- every one RELIABLE (and send one per received packet), forcing the sim
  -- to ack hundreds/s at busy regions. Exception: a one-shot control flag
  -- (STAND_UP) must not be lost, so updates carrying one stay reliable.
  let oneShotFlags = 0x00010000 .|. agentControlFinishAnim :: Word32
      hdrFlag = if controlFlags .&. oneShotFlags /= 0 then LL_RELIABLE_FLAG else 0x00
  let packet = BS.pack (concat
        [ [hdrFlag]
        , packU32BE seq_
        , [0]
        ]) <> body
  -- === RADIUS-PROBE wire witness (diagnostic, DEFAULT OFF) ===
  -- Once per phase, hexdump the camera block that is about to go out. This is the
  -- evidence that a knob FIRED, independent of whether the datagram left the box —
  -- under replay `sendCounted` no-ops (:~6120), so nothing reaches a socket and the
  -- counters below read "queued", not "sent" (wire=off-replay says so on the line).
  -- The slice is [cameraPos .. drawDist] and deliberately STARTS AFTER the agent and
  -- session UUIDs: the session id is a bearer token and must not land in a log the
  -- owner may share. Offsets: 1 msgnum + 16 agent + 16 session + 12 bodyQuat
  -- + 12 headQuat + 1 state = 58; block = 4x12 vec + 4 far = 52.
  when RP.radiusProbeEnabled $ do
    RP.radiusProbeNoteAgentUpdate (BS.length packet)
    wit <- RP.radiusProbeWitnessDue
    when wit $ do
      st <- RP.radiusProbeState
      replayW <- NetReplay.isReplayActive
      putStrLn $ "[RADIUS-PROBE-WIRE] idx=" ++ show (RP.rpsIdx st)
              ++ " name=" ++ RP.rpPhaseName (RP.rpsPhase st)
              ++ " msg=AgentUpdate len=" ++ show (BS.length packet)
              ++ " truePos=(" ++ show cx ++ "," ++ show cy ++ "," ++ show cz ++ ")"
              ++ " claimPos=(" ++ show pcx ++ "," ++ show pcy ++ "," ++ show pcz ++ ")"
              ++ " trueFwd=(" ++ show fx ++ "," ++ show fy ++ "," ++ show fz ++ ")"
              ++ " far=" ++ show farClaim
              ++ " camBlock=" ++ RP.rpHexLine (BS.unpack (BS.take 52 (BS.drop 58 body)))
              ++ " wire=" ++ (if replayW then "off-replay" else "on")
      hFlush stdout
  sendCounted cfg packet
  pure ()

-- | Send LogoutRequest (Low #252 = 0xFFFF00FC) to cleanly terminate the circuit.
sendLogoutRequest :: UdpConfig -> IO ()
sendLogoutRequest cfg = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xFC]  -- Low #252: LogoutRequest
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        ]
  sendCounted cfg packet
  putStrLn "[UDP] Sent LogoutRequest"

-- | Translate the viewer-INTERNAL chat type (1=say, 2=shout, 3=whisper) to the
-- LL WIRE ChatType byte (0=whisper, 1=normal/say, 2=shout). Only whisper differs:
-- internal 3 -> wire 0. Say(1)->1 and shout(2)->2 are already wire-correct.
internalToWireChatType :: Int -> Int
internalToWireChatType 3 = 0   -- whisper: internal 3 -> wire 0
internalToWireChatType n = n   -- say(1)->1, shout(2)->2, others unchanged

-- | Send ChatFromViewer (Low 80) — sends a chat message to the sim.
-- chatType is the viewer-INTERNAL code (1=say, 2=shout, 3=whisper); it is
-- translated to the LL wire ChatType byte immediately before serialization.
sendChatFromViewer :: UdpConfig -> String -> Int -> Int -> IO ()
sendChatFromViewer cfg message chatType channel = do
  seq_ <- nextSeq cfg
  let msgBytes = utf8Bytes message ++ [0] :: [Word8]  -- null-terminated
      msgLen = length msgBytes  -- includes null terminator
      wireChatType = internalToWireChatType chatType  -- internal -> LL wire (whisper 3->0)
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x50]  -- Low #80: ChatFromViewer
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ChatData block:
        , [fromIntegral (msgLen .&. 0xFF), fromIntegral (msgLen `shiftR` 8)]  -- Message var2 length
        , msgBytes                                                              -- Message data
        , [fromIntegral wireChatType]                                           -- Type U8 (LL wire)
        , packS32LE (fromIntegral channel)                                      -- Channel S32
        ]
  sendCounted cfg packet
  pure ()

-- | Send an instant message.
-- dialog: IM type (0=normal, 41=typing start, 42=typing stop, etc.)
-- A line in a group's chat (17) and a group notice (32) carry one zero byte as their bucket, "nothing attached", as
-- Linden's viewer sends them.  [GROUP-BYTE] The grid refused six group lines of six without it (live, 2026-12-22).
sendInstantMessage :: UdpConfig -> LLUUID -> LLUUID -> String -> String -> Int -> IO ()
sendInstantMessage cfg toAgentId imSessionId fromName message dialog =
  sendInstantMessageBucket cfg toAgentId imSessionId fromName message dialog [0 | dialog `elem` [17, 32]]

-- | Build StartLure (Low #70).  Teleport offers are simulator requests, not
-- ImprovedInstantMessage dialog 22 packets sent directly to another agent.
-- The simulator mints the lure transaction and delivers that dialog to the
-- target.  Layout is the clean-room message_template.msg StartLure definition.
buildStartLurePacket :: Word32 -> LLUUID -> LLUUID -> Word8 -> String
                     -> [LLUUID] -> ByteString
buildStartLurePacket seqNum agentId sessionId lureType message targetIds =
  BS.pack $ concat
    [ [LL_RELIABLE_FLAG]
    , packU32BE seqNum
    , [0]
    , [0xFF, 0xFF, 0x00, 0x46]  -- Low #70: StartLure
    , uuidBytes agentId
    , uuidBytes sessionId
    , [lureType]
    , [fromIntegral (length msgBytes)]
    , msgBytes
    , [fromIntegral (length targetIds)]
    , concatMap uuidBytes targetIds
    ]
  where
    -- Message is Var1 and includes its terminating NUL.  Keep the field valid
    -- even if a future caller supplies an unexpectedly long custom message.
    msgBytes = take 254 (utf8Bytes message) ++ [0]

-- | Ask the current simulator to offer a teleport to one avatar.
sendTeleportOffer :: UdpConfig -> LLUUID -> String -> IO ()
sendTeleportOffer cfg targetId message = do
  seq_ <- nextSeq cfg
  let packet = buildStartLurePacket seq_ (ucAgentId cfg) (ucSessionId cfg)
                 (fromIntegral LURE_FLAG_NORMAL_LURE) message [targetId]
  sendCounted cfg packet

-- | Build TeleportLureRequest (Low #71), the accept response to an inbound
-- IM_LURE_USER.  Its LureID is the ImprovedInstantMessage MessageBlock.ID.
buildTeleportLureRequestPacket :: Word32 -> LLUUID -> LLUUID -> LLUUID
                               -> Word32 -> ByteString
buildTeleportLureRequestPacket seqNum agentId sessionId lureId teleportFlags =
  BS.pack $ concat
    [ [LL_RELIABLE_FLAG]
    , packU32BE seqNum
    , [0]
    , [0xFF, 0xFF, 0x00, 0x47]  -- Low #71: TeleportLureRequest
    , uuidBytes agentId
    , uuidBytes sessionId
    , uuidBytes lureId
    , packU32LE teleportFlags
    ]

-- | Accept a normal teleport lure.
sendTeleportLureRequest :: UdpConfig -> LLUUID -> IO ()
sendTeleportLureRequest cfg lureId = do
  seq_ <- nextSeq cfg
  sendCounted cfg $ buildTeleportLureRequestPacket seq_
    (ucAgentId cfg) (ucSessionId cfg) lureId TELEPORT_FLAGS_VIA_LURE

-- | Send ImprovedInstantMessage with a binary bucket (for inventory offers etc.).
-- Dialog 4: inventory offer. Binary bucket = [assetType]. Session ID = item UUID.
sendInstantMessageBucket :: UdpConfig -> LLUUID -> LLUUID -> String -> String -> Int -> [Word8] -> IO ()
sendInstantMessageBucket cfg toAgentId imSessionId fromName message dialog bucket = do
  seq_ <- nextSeq cfg
  sendCounted cfg (buildInstantMessagePacket seq_ (ucAgentId cfg) (ucSessionId cfg) toAgentId
    (messageNumber (ucAgentId cfg) toAgentId imSessionId dialog) fromName message dialog bucket)

-- | [TALK-NO] The number (the ID field) a message goes out with: sender, receiver, the number the caller gave, kind.
-- A talk between two people stands under the number both viewers work out from the two ids: the same one in both
-- directions, another one for every pair, and our own id for a line to ourselves (Linden's viewer 6ecec63,
-- indra/newview/llimview.cpp:2343 computeSessionID; it files a message under the number it carries, :3291).
-- We sent the receiver's own id.  This holds for a typed line (0), the answer of busy mode (20) and the typing
-- notices (41, 42).  A request to be teleported (26) carries none (llavataractions.cpp:541).  Every other kind keeps
-- the number it was given: the offer or the lure it answers, the item, the calling cards folder, the group.
{-# INLINE messageNumber #-}
messageNumber :: LLUUID -> LLUUID -> LLUUID -> Int -> LLUUID
messageNumber us them given dialog
  | dialog == 26 = nullUUID
  | dialog `notElem` [0, 20, 41, 42] = given
  | us == them = us
  | otherwise = LLUUID (BS.pack (zipWith xor (uuidBytes us) (uuidBytes them)))

{-# INLINE buildInstantMessagePacket #-}
-- | Build ImprovedInstantMessage (Low #254): sequence, agent, session, to, id, from name, message, dialog, bucket.
buildInstantMessagePacket :: Word32 -> LLUUID -> LLUUID -> LLUUID -> LLUUID -> String -> String -> Int -> [Word8] -> ByteString
buildInstantMessagePacket seq_ agentId sessionId toAgentId imSessionId fromName message dialog bucket =
  let nameBytes = utf8Bytes fromName ++ [0] :: [Word8]
      nameLen = length nameBytes
      msgBytes = utf8Bytes message ++ [0] :: [Word8]
      msgLen = length msgBytes
      bucketLen = length bucket
  in BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xFE]  -- Low #254: ImprovedInstantMessage
        -- AgentData:
        , uuidBytes agentId
        , uuidBytes sessionId
        -- MessageBlock:
        , [0]                                     -- FromGroup (BOOL = false)
        , uuidBytes toAgentId                     -- ToAgentID
        , packU32LE 0                             -- ParentEstateID
        , uuidBytes nullUUID                      -- RegionID
        , packVec3F 0 0 0                         -- Position
        , [0]                                     -- Offline (IM_ONLINE=0)
        , [fromIntegral dialog]                   -- Dialog
        , uuidBytes imSessionId                   -- ID (session ID = item UUID for offers)
        , packU32LE 0                             -- Timestamp
        , [fromIntegral nameLen]                  -- FromAgentName (Var1 length)
        , nameBytes                               -- FromAgentName data
        , [fromIntegral (msgLen .&. 0xFF), fromIntegral (msgLen `shiftR` 8)]  -- Message (Var2)
        , msgBytes                                -- Message data
        , [fromIntegral (bucketLen .&. 0xFF), fromIntegral (bucketLen `shiftR` 8)]  -- BinaryBucket (Var2)
        , bucket                                  -- BinaryBucket data
        ]

-- | Send ScriptDialogReply (Low 191). ButtonLabel is Variable 1: the label goes through ScriptPrompts.dialogReplyLabel (<= 254 UTF-8 bytes on a whole char + the NUL), so a long label never wraps the length byte.
sendScriptDialogReply :: UdpConfig -> LLUUID -> Int -> Int -> String -> IO ()
sendScriptDialogReply cfg objectId channel listIndex buttonLabel = do
  seq_ <- nextSeq cfg
  let labelBytes = BS.unpack (ScriptPrompts.dialogReplyLabel (T.pack buttonLabel)) ++ [0] :: [Word8]
      labelLen = length labelBytes
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xBF]  -- Low #191: ScriptDialogReply (audit fix: was 194 = LoadURL)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- Data:
        , uuidBytes objectId          -- ObjectID
        , packS32LE (fromIntegral channel)  -- ChatChannel
        , packS32LE (fromIntegral listIndex) -- ButtonIndex
        , [fromIntegral labelLen]     -- ButtonLabel (Var1 length)
        , labelBytes                  -- ButtonLabel data
        ]
  sendCounted cfg packet

-- | Send RequestObjectPropertiesFamily (Medium 5) to get object name/owner/desc.
-- Audit fix 2026-06-10: was sent as Low 267 = UpdateCreateInventoryItem — the
-- sim never answered, so area-search name resolution was silently dead.
sendRequestObjectProperties :: UdpConfig -> LLUUID -> IO ()
sendRequestObjectProperties cfg objectId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0x05]              -- Medium #5: RequestObjectPropertiesFamily
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ObjectData:
        , packU32LE 0               -- RequestFlags
        , uuidBytes objectId        -- ObjectID
        ]
  sendCounted cfg packet

-- | Send TeleportLandmarkRequest (Low #65 = 0x0041) with null landmark UUID = teleport home.
sendTeleportHome :: UdpConfig -> IO ()
sendTeleportHome cfg = do
  sendTeleportLandmarkRequest cfg nullUUID  -- LandmarkID = null → teleport home
  putStrLn "[UDP] Sent TeleportHome"

-- | Teleport to a landmark from the account's inventory: TeleportLandmarkRequest
-- (Low #65) with LandmarkID = the landmark item's ASSET id. The GUI reaches this
-- only through 'vaTeleportLandmark' (OpenGirl.hs), which owns the TP retry/state
-- path, exactly as 'vaTeleportHome' does for 'sendTeleportHome'.
sendTeleportLandmark :: UdpConfig -> LLUUID -> IO ()
sendTeleportLandmark cfg landmarkAsset = do
  sendTeleportLandmarkRequest cfg landmarkAsset
  putStrLn ("[UDP] Sent TeleportLandmarkRequest landmark=" ++ take 8 (uuidToString landmarkAsset))

-- | The one TeleportLandmarkRequest body (home = null id, landmark = asset id).
sendTeleportLandmarkRequest :: UdpConfig -> LLUUID -> IO ()
sendTeleportLandmarkRequest cfg landmarkId = do
  sendStand cfg  -- stand before TP (see sendTeleportToRegion)
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x41]  -- Low #65: TeleportLandmarkRequest
        -- Info block:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes landmarkId            -- LandmarkID
        ]
  sendCounted cfg packet
  teleportRequestMark  -- [TP-NOREPLY] home / landmark requests are covered by the net too

-- | Send MoneyBalanceRequest (Low #313 = 0x0139).
-- Requests the server to send a MoneyBalanceReply with current L$ balance.
sendMoneyBalanceRequest :: UdpConfig -> IO ()
sendMoneyBalanceRequest cfg = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x39]  -- Low #313: MoneyBalanceRequest
        -- AgentData block:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        ]
  sendCounted cfg packet
  putStrLn "[UDP] Sent MoneyBalanceRequest"

-- | One step of the block list's exchange ("Viewer.AccountBlockList"): any thread. Replay: nothing at all.
blockStep :: UdpConfig -> ABL.BlockIn -> IO ()
blockStep cfg ev = do
  replaying <- NetReplay.isReplayActive
  unless replaying $ do
    now <- getMonotonicTime
    -- The transfer id only has to differ from this circuit's earlier ones.
    let freshId = truncate (now * 1000000) :: Word64
    outs <- atomicModifyIORef' (ucBlocks cfg) (ABL.stepBlocks (ucAgentId cfg) now freshId ev)
    mapM_ act outs
  where
    act o = case o of
      ABL.BoAsk -> sendBlockBody cfg (ABL.muteListRequestBody (ucAgentId cfg) (ucSessionId cfg))
      ABL.BoRequestFile i file -> sendBlockBody cfg (ABL.requestXferBody i file)
      ABL.BoConfirm i num -> sendBlockBody cfg (ABL.confirmXferBody i num)
      ABL.BoLoaded es bad -> do
        say $ "loaded: " ++ show (length es) ++ " entries, " ++ show (Set.size (ABL.blockedPeople es))
              ++ " blocked people, " ++ show bad ++ " unreadable lines"
        writeIORef (ucBlocksFresh cfg) (Just es)
      ABL.BoNoList why -> say ("NOT loaded: " ++ why ++ "; only this PC's own blocks count, and messages from while we were away stay on the grid")
    say s = putStrLn ("[BLOCKLIST] " ++ s) >> hFlush stdout

-- | Reliable, one body per packet.
sendBlockBody :: UdpConfig -> [Word8] -> IO ()
sendBlockBody cfg body = do
  seq_ <- nextSeq cfg
  sendCounted cfg (BS.pack ([LL_RELIABLE_FLAG] ++ packU32BE seq_ ++ [0] ++ body))

-- | In world: ask for the account's block list. Only the first call per login asks.
startBlockList :: UdpConfig -> IO ()
startBlockList cfg = blockStep cfg ABL.BiStart

-- | Render thread, a few times a second: ask again when the grid is silent, and hand over a list that has loaded.
blockListTick :: UdpConfig -> IO ()
blockListTick cfg = do
  blockStep cfg ABL.BiTick
  fresh <- atomicModifyIORef' (ucBlocksFresh cfg) (\m -> (Nothing, m))
  forM_ fresh $ \es -> do
    readIORef (ucOnBlockList cfg) >>= \f -> f es
    atomicModifyIORef' (ucInbox cfg) (\ib -> (OM.inboxOpen ib, ()))
    sendRetrieveInstantMessages cfg

-- | Block / unblock a person in the account's list. The name may be empty.
sendBlockPerson, sendUnblockPerson :: UdpConfig -> LLUUID -> T.Text -> IO ()
sendBlockPerson cfg who name = sendBlockBody cfg (ABL.updateEntryBody (ucAgentId cfg) (ucSessionId cfg) who name)
sendUnblockPerson cfg who name = sendBlockBody cfg (ABL.removeEntryBody (ucAgentId cfg) (ucSessionId cfg) who name)

-- | [SET-HOME] The older way to set the home, for a region without the HomeLocation capability:
-- SetStartLocationRequest (Low 324, content in 'Viewer.SetHome'). The region answers with an alert.
sendSetStartLocation :: UdpConfig -> HomeSpot -> IO ()
sendSetStartLocation cfg spot = do
  seq_ <- nextSeq cfg
  sendCounted cfg $ BS.concat
    [ BS.pack ([LL_RELIABLE_FLAG] ++ packU32BE seq_ ++ [0])
    , homeStartMessage (BS.pack (uuidBytes (ucAgentId cfg))) (BS.pack (uuidBytes (ucSessionId cfg))) spot
    ]

-- | Send EstateCovenantRequest — not needed for teleport, but included for completeness.
-- Actually: TeleportLocationRequest (Low 64) for region teleport.
sendTeleportToRegion :: UdpConfig -> Word64 -> Float -> Float -> Float -> IO ()
sendTeleportToRegion cfg regionHandle x y z = do
  -- 2026-06-10: STAND BEFORE TP (LL-viewer behavior). yeuph TP'd while seated
  -- → arrived stuck sitting with the presentation frozen. The one-shot
  -- STAND_UP flag is harmless when not seated.
  sendStand cfg
  seq_ <- nextSeq cfg
  let rh = packU64LE regionHandle
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x3F]  -- Low #63: TeleportLocationRequest (Unencoded)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , rh                         -- RegionHandle (U64)
        , packVec3F x y z           -- Position
        , packVec3F 1 0 0           -- LookAt (forward)
        ]
  sendCounted cfg packet
  teleportRequestMark
  putStrLn $ "[UDP] Sent TeleportLocationRequest to (" ++ show x ++ "," ++ show y ++ "," ++ show z ++ ") handle=" ++ show regionHandle
  hFlush stdout

-- | Teleport within the current region using stored region handle.
sendTeleportLocal :: UdpConfig -> Float -> Float -> Float -> IO ()
sendTeleportLocal cfg x y z = do
  rh <- readIORef (ucRegionHandle cfg)
  if rh == 0
    then putStrLn "[UDP] Cannot teleport: no region handle yet"
    else sendTeleportToRegion cfg rh x y z

-- | Send ObjectGrab + ObjectDeGrab to touch/click an object (Low 117 + Low 118).
sendObjectTouch :: UdpConfig -> Word32 -> IO ()
sendObjectTouch cfg localId = sendObjectTouchAt cfg localId 0 0.5 0.5

-- | Touch an object at a SPECIFIC face + surface (s,t) coordinate, so the
-- receiving script's llDetectedTouchFace / llDetectedTouchST / llDetectedTouchUV
-- report the button the user actually hit. (2026-07-10 HUD verdict: a HUD's
-- buttons are distinguished by face/ST; the constant-center v1 made every button
-- look identical to the script → all acted as one on/off toggle.) faceIndex and
-- (s,t) in [0,1] are carried on BOTH the Grab (touch_start) and DeGrab (touch_end)
-- surface blocks; UV is set to the same (s,t) so scripts reading either field work.
{-# INLINE sendObjectTouchAt #-}
sendObjectTouchAt :: UdpConfig -> Word32 -> Int32 -> Float -> Float -> IO ()
sendObjectTouchAt cfg localId faceIdx sCoord tCoord =
  sendObjectTouchAtHit cfg localId faceIdx sCoord tCoord (0, 0, 0) (0, 0, 1)

-- | 'sendObjectTouchAt' plus the hit's region-space Position and Normal in the
-- SurfaceInfo block (llDetectedTouchPos / llDetectedTouchNormal). World clicks
-- (Viewer.WorldClick, lane-VIDEO 2026-12-13) know where the ray landed; the HUD
-- path keeps the old (0,0,0) / (0,0,1) through 'sendObjectTouchAt', byte-identical.
{-# INLINE sendObjectTouchAtHit #-}
sendObjectTouchAtHit :: UdpConfig -> Word32 -> Int32 -> Float -> Float
                     -> (Float, Float, Float) -> (Float, Float, Float) -> IO ()
sendObjectTouchAtHit cfg localId faceIdx sCoord tCoord hitPos hitNormal = do
  -- PIN_RENDER interaction: a retained attachment is display continuity, not
  -- a simulator LocalID. Sending its synthetic ID makes the simulator answer
  -- KillObject, which used to remove the HUD and poison its persistent cache.
  -- Use provenance, not a numeric cutoff (the native shelter allocates BELOW
  -- the older Haskell synthetic range). Real arrivals remain fully clickable.
  current <- sceneGetObject localId
  -- A retained draw can still be picked on the arrival frame. Resolve its UUID
  -- to the destination identity, then verify provenance again before sending.
  -- Never send a temporary ID or guess an old-region LocalID from the cache.
  target <- case current of
    Nothing -> pure Nothing
    Just picked -> do
      let uuid = LLUUID (csoFullId picked)
      liveId <- sceneFindByUUID uuid
      sheltered <- scenePartShelterIsSynthetic liveId
      live <- sceneGetObject liveId
      pure $ case live of
        Just obj | csoFullId obj == csoFullId picked
                 , liveId /= 0, not sheltered -> Just liveId
        _ -> Nothing
  case target of
    Just liveId -> do
      sendObjectTouchPacketsHit cfg liveId faceIdx sCoord tCoord hitPos hitNormal
      -- This press reached the script: cancel any replay still queued for it.
      hudTouchClearFor localId
    Nothing -> do
      -- 2026-09-13 (owner: "a weird HUD problem when I just launched test
      -- four"). Until now the word "deferred" was a lie of omission: the tap
      -- was printed and then DROPPED. Nothing retried it, and for a
      -- Viewer.HudCache ghost nothing ever could — its fullID is a previous
      -- session's, so the UUID-keyed promotion in the scene store can never
      -- match it. Remember the press (face + s/t included) and let
      -- Viewer.HudTouchDefer bind it to the authoritative row when one exists.
      putStrLn $ "[HUD-TOUCH] deferred lid=" ++ show localId
              ++ " (awaiting authoritative attachment/object arrival)"
      hFlush stdout
      case current of
        Just picked -> hudTouchDefer localId (LLUUID (csoFullId picked))
                                     faceIdx sCoord tCoord
        Nothing     -> pure ()   -- no row at all: nothing to bind later

{-# INLINE sendObjectTouchPackets #-}
sendObjectTouchPackets :: UdpConfig -> Word32 -> Int32 -> Float -> Float -> IO ()
sendObjectTouchPackets cfg localId faceIdx sCoord tCoord =
  sendObjectTouchPacketsHit cfg localId faceIdx sCoord tCoord (0, 0, 0) (0, 0, 1)

{-# INLINE sendObjectTouchPacketsHit #-}
sendObjectTouchPacketsHit :: UdpConfig -> Word32 -> Int32 -> Float -> Float
                          -> (Float, Float, Float) -> (Float, Float, Float) -> IO ()
sendObjectTouchPacketsHit cfg localId faceIdx sCoord tCoord (hpx, hpy, hpz) (hnx, hny, hnz) = do
  -- ObjectGrab (Low 117)
  seq1 <- nextSeq cfg
  let grabPacket = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq1
        , [0]
        , [0xFF, 0xFF, 0x00, 0x75]  -- Low #117: ObjectGrab
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ObjectData:
        , packU32LE localId              -- LocalID
        , packVec3F 0 0 0               -- GrabOffset (center)
        -- SurfaceInfo: 1 block
        , [1]                           -- variable block count
        , packVec3F sCoord tCoord 0      -- UVCoord (hit)
        , packVec3F sCoord tCoord 0      -- STCoord (hit)
        , packS32LE faceIdx              -- FaceIndex (hit)
        , packVec3F hpx hpy hpz         -- Position (region; 0,0,0 from the HUD path)
        , packVec3F hnx hny hnz         -- Normal (0,0,1 from the HUD path)
        , packVec3F 1 0 0               -- Binormal (right)
        ]
  sendCounted cfg grabPacket
  -- ObjectDeGrab (Low 119) — immediate release
  seq2 <- nextSeq cfg
  let degrabPacket = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq2
        , [0]
        , [0xFF, 0xFF, 0x00, 0x77]  -- Low #119: ObjectDeGrab (audit fix: was 118 = ObjectGrabUpdate)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ObjectData:
        , packU32LE localId              -- LocalID
        -- SurfaceInfo: 1 block
        , [1]
        , packVec3F sCoord tCoord 0
        , packVec3F sCoord tCoord 0
        , packS32LE faceIdx
        , packVec3F hpx hpy hpz
        , packVec3F hnx hny hnz
        , packVec3F 1 0 0
        ]
  sendCounted cfg degrabPacket

-- | Send ObjectSelect (Low 110) to tell the server we're selecting/editing objects.
sendObjectSelect :: UdpConfig -> [Word32] -> IO ()
sendObjectSelect cfg localIds = do
  seq_ <- nextSeq cfg
  let objectBlocks = concatMap (\lid ->
        packU32LE lid   -- ObjectLocalID
        ) localIds
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x6E]  -- Low #110: ObjectSelect
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ObjectData (variable block):
        , [fromIntegral (length localIds)]
        ]
      objectData = BS.pack objectBlocks
  sendCounted cfg (packet <> objectData)

-- | Send ObjectDeselect (Low 111) to tell the server we're done editing.
sendObjectDeselect :: UdpConfig -> [Word32] -> IO ()
sendObjectDeselect cfg localIds = do
  seq_ <- nextSeq cfg
  let objectBlocks = concatMap (\lid ->
        packU32LE lid
        ) localIds
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x6F]  -- Low #111: ObjectDeselect
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ObjectData (variable block):
        , [fromIntegral (length localIds)]
        ]
      objectData = BS.pack objectBlocks
  sendCounted cfg (packet <> objectData)

-- | Send MultipleObjectUpdate (Medium 2) to change position/rotation/scale.
-- updateType: 0x01 = position, 0x02 = rotation, 0x04 = scale
-- Rotation Data = 4 floats (x, y, z, w). The per-Type Data layout is not in the template
-- ("custom type"); public docs checked 2026-11-21 are silent: the live rotation test decides.
sendMultipleObjectUpdate :: UdpConfig -> Word32 -> Word8 -> [Float] -> IO ()
sendMultipleObjectUpdate cfg localId updateType floats = do
  seq_ <- nextSeq cfg
  let dataBytes = concatMap packF32 floats
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0x02]              -- Medium #2: MultipleObjectUpdate (audit fix: was Low 14 = RegionPresenceRequestByRegionID)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ObjectData (1 block):
        , [1]  -- block count
        , packU32LE localId
        , [updateType]
        -- Data: template Variable 1 = ONE length byte (a 2-byte length shifted every MOU by one)
        , [fromIntegral (length dataBytes)]
        , dataBytes
        ]
  sendCounted cfg packet

-- | Build Tools "Create Cube": send ObjectAdd (Medium 1) for a 'BP.cubeSide' box placed
-- 'BP.cubeAhead' m along our body heading, at our height (body: 'BP.objectAddBody').
-- Returns where it was placed (Right), or (Left) the user-facing reason nothing was sent:
-- our avatar is not in the scene yet, or is seated (a seated position is relative to the seat).
-- Render thread (UI event dispatch); the scene reads take the scene's shared lock.
sendCreateCube :: UdpConfig -> IO (Either String (Float, Float, Float))
sendCreateCube cfg = do
  lid <- sceneFindByUUID (ucAgentId cfg)
  mo <- if lid == 0 then pure Nothing else sceneGetObject lid
  case cToSceneObject <$> mo of
    Just so | soParentID so == 0 -> do
      yaw <- atomically (readTVar (ucBodyYaw cfg))
      let here@(hx, hy, hz) = (soPosX so, soPosY so, soPosZ so)
          heading = if isNaN yaw then 0 else yaw
          target@(tx, ty, tz) = BP.cubeTarget here heading
      seq_ <- nextSeq cfg
      -- RayStart = RayEnd = target. With RayStart = where we stand the region answered
      -- "Failed to place object at specified location" every time; with the target it
      -- created the cube (leg hlself3 2026-12-07: here, target, here, target in one session
      -- = refused, created, refused, created).
      sendCounted cfg $ BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , BP.objectAddBody (ucAgentId cfg) (ucSessionId cfg) target target BP.cubeSide
        ]
      putStrLn ("[BUILD] ObjectAdd sent side=" ++ show BP.cubeSide
                ++ " at=(" ++ dm tx ++ "," ++ dm ty ++ "," ++ dm tz ++ ")"
                ++ " from=(" ++ dm hx ++ "," ++ dm hy ++ "," ++ dm hz ++ ")")
      hFlush stdout
      pure (Right target)
    Just _ -> do
      putStrLn "[BUILD] ObjectAdd not sent: our avatar is seated"
      hFlush stdout
      pure (Left "Can't create a cube while seated. Stand up first.")
    Nothing -> do
      putStrLn "[BUILD] ObjectAdd not sent: our avatar is not in the scene"
      hFlush stdout
      pure (Left "Can't create a cube yet: your avatar hasn't loaded.")
  where
    dm :: Float -> String   -- metres to 2 decimals
    dm v = show (fromIntegral (round (v * 100) :: Int) / (100 :: Double))

-- | Object menu "Attach to Skull (Add)": send ObjectAttach (Low 112) for one of our own
-- in-world objects (body: 'BP.objectAttachBody'). @point@ carries the Add flag when the
-- attach must keep what is already on the point.
sendObjectAttach :: UdpConfig -> Word8 -> Word32 -> IO ()
sendObjectAttach cfg point lid = do
  seq_ <- nextSeq cfg
  sendCounted cfg $ BS.pack $ concat
    [ [LL_RELIABLE_FLAG]
    , packU32BE seq_
    , [0]
    , BP.objectAttachBody (ucAgentId cfg) (ucSessionId cfg) point lid
    ]
  putStrLn ("[BUILD] ObjectAttach lid=" ++ show lid ++ " pt=" ++ show (point .&. 0x7F)
            ++ (if point .&. BP.attachAddFlag /= 0 then " add" else " replace"))
  hFlush stdout

-- | [STEP-A] Object menu Take / Take Copy / Delete: DeRezObject for one of our in-world objects
-- into @folder@ (Objects, or Trash for Delete: never a purge), with a fresh transaction id
-- (printed, so a live leg can match the server's reply). 'BP.deRezMenuBody' decides; on
-- Left nothing is sent (pending Destination values, or the folder id not known yet).
sendDeRezMenu :: UdpConfig -> BP.DeRezAction -> LLUUID -> Word32 -> IO (Either String LLUUID)
sendDeRezMenu cfg act folder lid = do
  tx <- generateUUID
  case BP.deRezMenuBody (ucAgentId cfg) (ucSessionId cfg) act folder tx lid of
    Left why -> do
      putStrLn ("[BUILD] DeRezObject " ++ show act ++ " NOT sent lid=" ++ show lid ++ ": " ++ why)
      hFlush stdout
      pure (Left why)
    Right body -> do
      seq_ <- nextSeq cfg
      sendCounted cfg $ BS.pack $ BP.reliableFrame seq_ body
      putStrLn ("[BUILD] DeRezObject " ++ show act ++ " lid=" ++ show lid
                ++ " dest=" ++ show (BP.deRezDestination act)
                ++ " folder=" ++ uuidToString folder ++ " tx=" ++ uuidToString tx)
      hFlush stdout
      pure (Right tx)

-- | [STEP-A] Drop one of our worn attachments onto the ground: ObjectDrop (Low 114).
sendObjectDrop :: UdpConfig -> Word32 -> IO ()
sendObjectDrop cfg lid = do
  seq_ <- nextSeq cfg
  sendCounted cfg $ BS.pack $
    BP.reliableFrame seq_ (BP.objectDropBody (ucAgentId cfg) (ucSessionId cfg) lid)
  putStrLn ("[BUILD] ObjectDrop lid=" ++ show lid)
  hFlush stdout

-- | Send AgentRequestSit (High 6) to sit on an object.
-- Audit fix 2026-06-10: was sent as Low 22 = SetSimStatusInDatabase (a
-- trusted sim-internal message) — sitting never worked.
-- From the ground: the sit-on-the-ground flag stops BEFORE the request goes out ('OnGroundSeatAsked').
sendSitRequest :: UdpConfig -> LLUUID -> (Float, Float, Float) -> IO ()
sendSitRequest cfg targetId (ox, oy, oz) = do
  atomically $ do
    sit <- readTVar groundSitVar
    when (sit == OnGround) $ do
      writeTVar groundSitVar OnGroundSeatAsked
      flags <- readTVar (ucControlFlags cfg)
      writeTVar (ucControlFlags cfg) $! (flags .&. complement agentControlSitOnGround)
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0x06]                    -- High #6: AgentRequestSit
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- TargetObject:
        , uuidBytes targetId
        , packVec3F ox oy oz  -- Offset (sit position)
        ]
  sendCounted cfg packet

-- | Send SetAlwaysRun (Low 78) to toggle run mode server-side.
sendSetAlwaysRun :: UdpConfig -> Bool -> IO ()
sendSetAlwaysRun cfg run = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x58]  -- Low #88: SetAlwaysRun (audit fix: was 78 = AgentPause)
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , [if run then 1 else 0]    -- AlwaysRun (BOOL)
        ]
  sendCounted cfg packet
  putStrLn $ "[SetAlwaysRun] " ++ if run then "ON" else "OFF"

-- | Handle AvatarSitResponse (High 21) — the sim accepted our AgentRequestSit
-- and is telling us the seat target/transform. Complete the handshake by
-- sending AgentSit (High 7); without this the sit dies halfway (2026-06-10
-- live test: sitting had NEVER worked — first the request went out under a
-- wrong message number, then this response was never handled).
-- Wire: SitObject{ID 16} + SitTransform{AutoPilot U8, SitPosition 12,
-- SitRotation 12, CameraEyeOffset 12, CameraAtOffset 12, ForceMouselook U8}.
handleAvatarSitResponse :: UdpConfig -> ByteString -> IO ()
handleAvatarSitResponse cfg payload
  | BS.length payload < 66 = pure ()
  | otherwise = do
      let sitObj = case uuidFromBytes (BS.take 16 payload) of
                     Just u  -> take 8 (uuidToString u)
                     Nothing -> "?"
      putStrLn $ "[Sit] AvatarSitResponse from " ++ sitObj ++ " - confirming with AgentSit"
      hFlush stdout
      sendAgentSit cfg

-- | Send AgentSit (High 7) to confirm sitting.
-- Audit fix 2026-06-10: was sent as Low 23 = SetSimPresenceInDatabase.
sendAgentSit :: UdpConfig -> IO ()
sendAgentSit cfg = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0x07]                    -- High #7: AgentSit
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        ]
  sendCounted cfg packet

-- | Send AgentUpdate with stand flag (AGENT_CONTROL_STAND_UP = 1 << 16 = 0x00010000). It ends a sit on the ground too: Stand
-- Up, a teleport's request and its arrival all come through here.
sendStand :: UdpConfig -> IO ()
sendStand cfg = do
  atomically $ do
    writeTVar groundSitVar OffGround
    flags <- readTVar (ucControlFlags cfg)
    writeTVar (ucControlFlags cfg) $! ((flags .&. complement agentControlSitOnGround) .|. 0x00010000)

-- | Send MoneyTransferRequest (Low 311) to pay an object.
-- TransactionType 5008 = pay an object, 5001 = a gift to a person (TRANS_PAY_OBJECT and TRANS_GIFT in the Second Life viewer's
-- indra/llinventory/lltransactiontypes.h). Until 2026-12-24 we sent the two the wrong way round.
sendPayObject :: UdpConfig -> LLUUID -> Int -> String -> IO ()
sendPayObject cfg destId amount desc = do
  seq_ <- nextSeq cfg
  let descBytes = utf8Bytes desc ++ [0] :: [Word8]
      descLen = length descBytes
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x37]  -- Low #311: MoneyTransferRequest
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- MoneyData:
        , uuidBytes (ucAgentId cfg)    -- SourceID (me)
        , uuidBytes destId             -- DestID (object/avatar)
        , [0]                          -- Flags
        , packS32LE (fromIntegral amount)  -- Amount
        , [0]                          -- AggregatePermNextOwner
        , [0]                          -- AggregatePermInventory
        , packS32LE 5008               -- TransactionType: pay an object
        , [fromIntegral descLen]       -- Description (Var1)
        ] ++ descBytes
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent pay " ++ show amount ++ "L$ to object"

-- | Send MoneyTransferRequest (Low 311) to pay a person: type 5001, see 'sendPayObject'.
sendPayAvatar :: UdpConfig -> LLUUID -> Int -> String -> IO ()
sendPayAvatar cfg destId amount desc = do
  seq_ <- nextSeq cfg
  let descBytes = utf8Bytes desc ++ [0] :: [Word8]
      descLen = length descBytes
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x37]  -- Low #311: MoneyTransferRequest
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- MoneyData:
        , uuidBytes (ucAgentId cfg)    -- SourceID (me)
        , uuidBytes destId             -- DestID (avatar)
        , [0]                          -- Flags
        , packS32LE (fromIntegral amount)  -- Amount
        , [0]                          -- AggregatePermNextOwner
        , [0]                          -- AggregatePermInventory
        , packS32LE 5001               -- TransactionType: a gift to a person
        , [fromIntegral descLen]       -- Description (Var1)
        ] ++ descBytes
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent pay " ++ show amount ++ "L$ to avatar"

-- | Send RequestPayPrice (Low 161, NotTrusted, Unencoded): ObjectData Single { ObjectID LLUUID } — no AgentData block.
-- The region answers with PayPriceReply (Low 162): the object's default amount and quick-pay buttons (lane-PAY).
sendRequestPayPrice :: UdpConfig -> LLUUID -> IO ()
sendRequestPayPrice cfg objectId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xA1]  -- Low #161: RequestPayPrice
        , uuidBytes objectId          -- ObjectData.ObjectID
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent RequestPayPrice for " ++ uuidToString objectId

-- | Send AvatarPropertiesRequest (Low #175 = 0xFFFF00AF) to fetch a user's profile.
sendAvatarPropertiesRequest :: UdpConfig -> LLUUID -> IO ()
sendAvatarPropertiesRequest cfg avatarId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xA9]  -- Low #169: AvatarPropertiesRequest (audit fix: was 175 = AvatarInterestsUpdate)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , uuidBytes avatarId          -- AvatarID
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent AvatarPropertiesRequest for " ++ maskAvatarId (uuidToString avatarId)

-- | Send AvatarPropertiesUpdate (Low #174 = 0xFFFF00AE) to update our profile.
-- PropertiesData: ImageID(16), FLImageID(16), AboutText(Var2), FLAboutText(Var1),
--   AllowPublish(BOOL), MaturePublish(BOOL), ProfileURL(Var1)
-- The update sets EVERY one of these on the server, so the caller passes them all as last
-- read (Viewer.GUI.ProfileEdit.profileSave). Until 10-24 this hard-coded FLImageID null,
-- FLAboutText "", ProfileURL "" and the publish flags, and every Save blanked them.
sendAvatarPropertiesUpdate :: UdpConfig -> ProfileEdit.ProfileFields -> IO ()
sendAvatarPropertiesUpdate cfg pf = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xAE]  -- Low #174: AvatarPropertiesUpdate
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- PropertiesData:
        , ProfileEdit.avatarPropertiesUpdateBody pf
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent AvatarPropertiesUpdate about=" ++ show (BS.length (TE.encodeUtf8 (ProfileEdit.pfAbout pf)))
    ++ "B flAbout=" ++ show (BS.length (TE.encodeUtf8 (ProfileEdit.pfFLAbout pf)))
    ++ "B url=" ++ show (BS.length (TE.encodeUtf8 (ProfileEdit.pfURL pf)))
    ++ "B allowPublish=" ++ show (ProfileEdit.pfAllowPublish pf)
    ++ " maturePublish=" ++ show (ProfileEdit.pfMaturePublish pf)

-- | Send ParcelPropertiesRequest (Medium #11 = 0xFF0B) to get parcel info at position.
sendParcelPropertiesRequest :: UdpConfig -> Float -> Float -> IO ()
sendParcelPropertiesRequest cfg posX posY = do
  seq_ <- nextSeq cfg
  -- Request parcel at the agent's current position
  -- West/South = pos - 1, East/North = pos + 1 (small area around the point)
  let west  = posX - 1
      south = posY - 1
      east  = posX + 1
      north = posY + 1
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0x0B]  -- Medium #11: ParcelPropertiesRequest
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ParcelData:
        , packS32LE (-10000)  -- SequenceID (use -10000 as request marker)
        , packF32 west        -- West
        , packF32 south       -- South
        , packF32 east        -- East
        , packF32 north       -- North
        , [0]                 -- SnapSelection (False)
        ]
  sendCounted cfg packet
  -- The DJ parcel music write checks the agent stands inside the parcel it is about to
  -- change (both coordinates were forced on this thread by the packet above).
  noteParcelRequestPos posX posY

-- | Send ParcelPropertiesRequestByID (Low #197 = 0xFFFF00C5): one parcel's properties by
-- LocalID. The ParcelProperties reply (EventQueue) echoes our SequenceID.
sendParcelPropertiesRequestByID :: UdpConfig -> Int32 -> Int32 -> IO ()
sendParcelPropertiesRequestByID cfg seqId localId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xC5]  -- Low #197: ParcelPropertiesRequestByID
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- ParcelData:
        , packS32LE seqId     -- SequenceID
        , packS32LE localId   -- LocalID
        ]
  sendCounted cfg packet

-- | Send ParcelPropertiesUpdate (Low #198 = 0xFFFF00C6), reliable, not zero-coded. The
-- AgentData + ParcelData body comes from Viewer.ParcelMusicCore.encodeParcelUpdateBody.
-- RESTORE-ONLY (DJ parcel music): it cannot carry MediaData, so new music goes over the
-- ParcelPropertiesUpdate capability; this puts a snapshot back if that cap misread a field.
sendParcelPropertiesUpdate :: UdpConfig -> ByteString -> IO ()
sendParcelPropertiesUpdate cfg body = do
  seq_ <- nextSeq cfg
  let header = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xC6]  -- Low #198: ParcelPropertiesUpdate
        ]
  sendCounted cfg (header <> body)

-- | Pack Word64 as 8 bytes little-endian.
packU64LE :: Word64 -> [Word8]
packU64LE w =
  [ fromIntegral w
  , fromIntegral (w `shiftR` 8)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 24)
  , fromIntegral (w `shiftR` 32)
  , fromIntegral (w `shiftR` 40)
  , fromIntegral (w `shiftR` 48)
  , fromIntegral (w `shiftR` 56)
  ]

-- | Pack Int32 as 4 bytes little-endian (signed).
packS32LE :: Int32 -> [Word8]
packS32LE w =
  let u = fromIntegral w :: Word32
  in [ fromIntegral u
     , fromIntegral (u `shiftR` 8)
     , fromIntegral (u `shiftR` 16)
     , fromIntegral (u `shiftR` 24)
     ]

-- | Check if the circuit is still alive (no prolonged packet loss or errors).
isCircuitAlive :: UdpConfig -> IO Bool
isCircuitAlive cfg = atomically (readTVar (ucCircuitAlive cfg))

-- | Read network stats: (packetsRecv, packetsSent, bytesRecv, bytesSent)
udpNetworkStats :: UdpConfig -> IO (Int, Int, Int, Int)
udpNetworkStats cfg = do
  pr <- readIORef (ucPacketsRecv cfg)
  ps <- readIORef (ucPacketsSent cfg)
  br <- readIORef (ucBytesRecv cfg)
  bs <- readIORef (ucBytesSent cfg)
  return (pr, ps, br, bs)

-- | What an AvatarAppearance carries after its slider bytes. Both fields are evaluated (no thunk leaves the
-- receive thread).
data AppearanceTail = AppearanceTail
  { atCofVersion :: !(Maybe Int32)
    -- ^ AppearanceData, CofVersion: which version of the outfit folder this appearance was made from.
  , atHover      :: !(Maybe (V3 Float))
    -- ^ AppearanceHover, HoverHeight in metres.
  } deriving (Eq, Show)

-- | The blocks after the slider bytes, from the public message template (all little endian):
--
-- > AppearanceData  Variable (1-byte count) { AppearanceVersion U8, CofVersion S32, Flags U32 }   9 bytes each
-- > AppearanceHover Variable (1-byte count) { HoverHeight LLVector3 }                            12 bytes each
--
-- Of several blocks the first counts. A block that is missing or cut short is Nothing, and so is a hover that is not
-- finite or more than 10 m up or down. Total on every input.
parseAppearanceTail :: ByteString -> AppearanceTail
parseAppearanceTail bs = AppearanceTail cof hover
  where
    len = BS.length bs
    countAt o = if o < len then fromIntegral (BS.index bs o) else 0 :: Int
    nData    = countAt 0
    hoverOff = 1 + 9 * nData
    nHover   = countAt hoverOff
    cof | nData >= 1 && len >= 10 = let !v = getS32LE bs 2 in Just v
        | otherwise               = Nothing
    hover | nHover >= 1 && len >= hoverOff + 13 =
              let !v@(V3 x y z) = V3 (getF32LE bs (hoverOff + 1)) (getF32LE bs (hoverOff + 5)) (getF32LE bs (hoverOff + 9))
              in if all finite [x, y, z] && abs z <= 10 then Just v else Nothing
          | otherwise = Nothing
    finite x = not (isNaN x || isInfinite x)

-- | Handle AvatarAppearance (Low 158, zerocoded).
-- Layout: Sender { ID: UUID(16), IsTrial: BOOL(1) }
--         ObjectData { TextureEntry: Variable2 }
--         VisualParam { Variable1 count, each entry = 1 U8 }
--         then 'parseAppearanceTail' (AttachmentBlock after it is not read)
-- We extract the sender UUID, the visual param U8 array, the outfit version and the hover height.
handleAvatarAppearance :: UdpConfig -> ByteString -> IO ()
handleAvatarAppearance cfg payload = do
  let len = BS.length payload
  -- Sender block: UUID(16) + IsTrial(1) = 17 bytes
  if len < 17
    then pure ()
    else do
      let senderBS = BS.take 16 payload
      case uuidFromBytes senderBS of
        Nothing -> pure ()
        Just senderId -> do
          -- Skip Sender block (17 bytes)
          -- ObjectData block: TextureEntry is Variable2 (2-byte length prefix)
          let odOff = 17
          if odOff + 2 > len
            then pure ()
            else do
              let teLen = fromIntegral (getU16LE payload odOff) :: Int
                  teBlob = BS.take teLen (BS.drop (odOff + 2) payload)
                  vpOff = odOff + 2 + teLen
              -- Update avatar's baked texture IDs in C++ scene graph.
              -- Without this, post-TP avatars keep sentinel UUIDs from the initial
              -- ObjectUpdate and baked textures are never re-requested.
              -- Uses sceneUpdateTextureIds to avoid bumping _transformGen.
              when (teLen > 0) $ do
                let texIds = parseTextureIDs teBlob
                sceneUpdateTextureIds senderId texIds
                -- Cache baked UUIDs for self-avatar (reapplied post-TP)
                when (senderId == ucAgentId cfg) $ do
                  writeIORef (ucBakedTexCacheRef cfg) texIds
                  -- Self-baked TP-regression fix (2026-06-17): publish the self's
                  -- baked-TE UUIDs to the texture cache so its decode + sharpen paths
                  -- always take them to full MIP (discard 0), exempt from the VRAM
                  -- pressure boost + the sharpen hard-ceiling. Fires at login and on
                  -- every appearance update (UDP thread). The post-TP refresh (where
                  -- AvatarAppearance is NOT resent) is handled in the [TP-BAKED] path.
                  setSelfBakedTextures (selfBakedFromTextureIDs texIds)
              -- VisualParam block: Variable1 (1-byte count of entries, each = 1 U8)
              if vpOff >= len
                then pure ()
                else do
                  let vpCount = fromIntegral (BS.index payload vpOff) :: Int
                      vpStart = vpOff + 1
                  if vpStart + vpCount > len
                    then pure ()
                    else do
                      let vpBytes = BS.unpack (BS.take vpCount (BS.drop vpStart payload))
                          !tailA  = parseAppearanceTail (BS.drop (vpStart + vpCount) payload)
                      cb <- readIORef (ucOnAppearance cfg)
                      cb senderId vpBytes tailA

-- | Handle AvatarAnimation (High 20).
-- Wire format: Sender block (16-byte UUID), AnimationList variable block
-- (1-byte count, then N × (16-byte animID + 4-byte S32 seqID)).
-- AnimationSourceList and PhysicalAvatarEventList blocks follow — we skip them.
handleAvatarAnimation :: UdpConfig -> ByteString -> IO ()
handleAvatarAnimation cfg payload = do
  when (BS.length payload >= 17) $ do
    let senderId = case uuidFromBytes (BS.take 16 payload) of
                     Just u  -> u
                     Nothing -> nullUUID
        animCount = fromIntegral (BS.index payload 16) :: Int
        parseAnims _ 0 acc = pure (reverse acc)
        parseAnims off n acc
          | off + 20 > BS.length payload = pure (reverse acc)
          | otherwise = do
              let animId = case uuidFromBytes (BS.take 16 (BS.drop off payload)) of
                             Just u  -> u
                             Nothing -> nullUUID
                  seqId = fromIntegral (getU32LE payload (off + 16)) :: Int32
              parseAnims (off + 20) (n - 1) ((animId, seqId) : acc)
    anims <- parseAnims 17 animCount []
    -- [SELFANIM] AnimationSourceList follows the AnimationList: 1-byte count, then one 16-byte
    -- source ObjectID per animation, in the same order. Read for SELF only.
    when (senderId == ucAgentId cfg) $ do
      let srcOff = 17 + 20 * length anims
          srcCount = if srcOff < BS.length payload then fromIntegral (BS.index payload srcOff) :: Int else 0
          sources = [ maybe nullUUID id (uuidFromBytes (BS.take 16 (BS.drop (srcOff + 1 + 16 * i) payload)))
                    | i <- [0 .. srcCount - 1], srcOff + 1 + 16 * (i + 1) <= BS.length payload ]
          animSrcs = zip (map fst anims) (sources ++ repeat nullUUID)
      noteOwnAnimSources animSrcs
      selfAnimLeftBehind cfg animSrcs
    cb <- readIORef (ucOnAnimation cfg)
    cb senderId anims

-- | Handle ObjectAnimation (High 30): the animations of an animated-mesh linkset (lane-PET-B
-- H2, PETB-P0-RESULT d73a4def). Wire format: Sender block (16-byte prim UUID), AnimationList
-- variable block (1-byte count, then N x (16-byte animID + 4-byte S32 seqID)); the list is the
-- sender's FULL current set. A body that ENDS after the sender (no count byte; 26 of the 64 in
-- the rmat2 capture) is count 0 = stop-all, not a malformed packet. Any other length mismatch
-- is dropped and counted ([ANIMESH-ANIM] udpBad=). UDP thread: POD out only.
handleObjectAnimation :: UdpConfig -> ByteString -> IO ()
handleObjectAnimation cfg payload
  | len < 16  = objAnimNoteUdpBad
  | otherwise = case uuidFromBytes (BS.take 16 payload) of
      Nothing -> objAnimNoteUdpBad
      Just senderId
        | len == 16           -> deliver senderId []
        | len == 17 + 20 * n  -> deliver senderId [ (anim i, sq i) | i <- [0 .. n - 1] ]
        | otherwise           -> objAnimNoteUdpBad
  where
    len = BS.length payload
    n   = fromIntegral (BS.index payload 16) :: Int   -- only forced when len > 16
    anim i = maybe nullUUID id (uuidFromBytes (BS.take 16 (BS.drop (17 + 20 * i) payload)))
    sq i   = fromIntegral (getU32LE payload (17 + 20 * i + 16)) :: Int32
    deliver s xs = do
      cb <- readIORef (ucOnObjectAnimation cfg)
      cb s xs

-- | [SELFANIM] Every self animation's source, how it was classified and in which region, as of the
-- last self AvatarAnimation. Class: 0 = started by us / no source, 1 = one of OUR attachments (AO,
-- HUD), 2 = a world object (a dance ball, a pose stand, another avatar's object), 3 = unknown (source
-- not in the scene when it arrived). UDP thread only.
{-# NOINLINE selfAnimSrcRef #-}
selfAnimSrcRef :: IORef (Map.Map LLUUID (LLUUID, Int, String))
selfAnimSrcRef = unsafePerformIO (newIORef Map.empty)

-- | [SELFANIM] Stop the animations a WORLD OBJECT in the region we just left is still making us play
-- (bug batch 2, section 3: the dance kept playing after a TP; its ball stayed behind, so nothing
-- ever stopped it). On a self AvatarAnimation in region R, an animation that is still signalled and
-- was classified as a world object (class 2) while we were in ANOTHER region gets ONE AgentAnimation
-- stop. Our own AO / HUD anims (class 1), viewer-started anims (class 0) and anything that could not
-- be classified in the old region (class 3) are never touched: classification uses the OLD region's
-- evidence, never "source not found here". Under replay: logged as wouldStop only.
-- Default ON; OPENGIRL_TP_STOP_LEFTBEHIND=0 opts out.
selfAnimLeftBehind :: UdpConfig -> [(LLUUID, LLUUID)] -> IO ()
selfAnimLeftBehind cfg animSrcs = do
  region <- readIORef (ucRegionName cfg)
  prev <- readIORef selfAnimSrcRef
  classified <- mapM (\(a, s) -> do c <- classify s; pure (a, (s, c, region))) animSrcs
  let leftBehind = [ a | (a, _) <- animSrcs
                       , Just (_, 2, r0) <- [Map.lookup a prev]
                       , not (null r0), r0 /= region ]
  -- VETO (Envy review 09-27): a region CROSSING also changes the region name. The sit/drive anim of
  -- a vehicle or seat we took ACROSS the border was classified as a world object in the old region,
  -- but that object came with us. Never stop an anim whose source object is in the scene RIGHT NOW:
  -- after a real TP the old region's dance ball is gone, so the stop still fires; a vehicle or seat
  -- that came along (our current sit parent included) is present and is kept. Also covers a self
  -- AvatarAnimation that lands before the new region's handshake has updated ucRegionName.
  present <- mapM (\a -> case Map.lookup a prev of
                           Just (s, _, _) -> (/= 0) <$> sceneFindByUUID s
                           Nothing        -> pure False) leftBehind
  let kept = [ a | (a, True) <- zip leftBehind present ]
      stopIds = [ a | (a, False) <- zip leftBehind present ]
      -- A STOPPED anim keeps its old CLASS (a later message here cannot re-classify it from
      -- "source not found here") but takes THIS region, so it gets exactly ONE stop, never a stop
      -- per message if the sim keeps signalling it. A KEPT one (its source is here) is
      -- re-classified in this region like any other, so it is not re-checked on every message.
      next = Map.fromList [ (a, case Map.lookup a prev of
                                  Just (s0, c0, _) | a `elem` stopIds -> (s0, c0, region)
                                  _ -> e)
                          | (a, e) <- classified ]
  writeIORef selfAnimSrcRef next
  -- P2 (lane-BUG, Envy 50D93619): also print when an anim's SOURCE or CLASS changes with the id
  -- set unchanged (before, a c1 -> c3 flip on the same ids printed nothing). Region is not compared.
  let srcCls = Map.map (\(s, c, _) -> (s, c))
  when (srcCls prev /= srcCls next) $ do
    putStrLn ("[SELFANIM] rx region=" ++ region ++ " n=" ++ show (length animSrcs) ++ " "
              ++ unwords [ take 8 (uuidToString a) ++ ":" ++ srcKey s ++ ":c" ++ show c
                         | (a, (s, c, _)) <- classified ])
    hFlush stdout
  unless (null kept) $ do
    putStrLn ("[SELFANIM] left-behind KEEP (source present) n=" ++ show (length kept) ++ " "
              ++ unwords (map (take 8 . uuidToString) kept))
    hFlush stdout
  unless (null stopIds) $ do
    optOut <- lookupEnv "OPENGIRL_TP_STOP_LEFTBEHIND"
    replayOn <- NetReplay.isReplayActive
    let leftBehind' = stopIds
        ids = unwords (map (take 8 . uuidToString) leftBehind')
    if optOut == Just "0" || replayOn
      then putStrLn ("[SELFANIM] left-behind wouldStop n=" ++ show (length leftBehind') ++ " " ++ ids
                     ++ (if replayOn then " (replay)" else " (OPENGIRL_TP_STOP_LEFTBEHIND=0)"))
      else do
        sendAgentAnimation cfg [ (a, False) | a <- leftBehind' ]
        putStrLn ("[SELFANIM] left-behind STOP n=" ++ show (length leftBehind') ++ " " ++ ids
                  ++ " (started by a world object in the region we left)")
    hFlush stdout
  where
    self = ucAgentId cfg
    -- What we started ourselves has our own key as its source: in the log that is av#xxxx.
    srcKey s | s == self = maskAvatarId (uuidToString s)
             | otherwise = take 8 (uuidToString s)
    classify s
      | s == nullUUID || s == self = pure 0
      | otherwise = do
          lid <- sceneFindByUUID s
          if lid == 0 then pure 3 else walk lid (0 :: Int)
    -- Up the parent chain: reaching OUR avatar row means one of our attachments.
    walk lid d = do
      mrow <- sceneGetObject lid
      case mrow of
        Nothing -> pure 3
        Just row
          | LLUUID (csoFullId row) == self -> pure 1
          | csoParentId row == 0 || d >= 16 -> pure 2
          | otherwise -> walk (csoParentId row) (d + 1)

-- | Handle GenericStreamingMessage (High 31).
-- Wire format: MethodData { Method U16 }, DataBlock { Data Variable2 }
-- Method 0x4175 = GLTF material override: LLSD Notation with id/te/od fields.
handleGenericStreamingMessage :: UdpConfig -> ByteString -> IO ()
handleGenericStreamingMessage cfg payload = do
  -- Both blocks are Single, so neither carries a block-count byte:
  -- U16 method @0, then U16 length @2 + data @4. (The old reader assumed a count byte
  -- and read the method at @1, which can never equal 0x4175 when bytes @0..1 are 75 41:
  -- every UDP override was dropped here, live and in replay.)
  when (BS.length payload >= 2) $ do
    let method = getU16LE payload 0 :: Word16
    when (method == 0x4175) $ do
      let dataOff = 2  -- past MethodData block
      when (BS.length payload >= dataOff + 2) $ do
        let dataLen = fromIntegral (getU16LE payload dataOff) :: Int
            dataBlob = BS.take dataLen (BS.drop (dataOff + 2) payload)
        handleGLTFMaterialOverride cfg dataBlob

-- | Handle GLTF material override (method 0x4175).
-- LLSD Notation payload: { id: localObjectID, te: [faceIndices], od: [overrideData] }
-- Each od entry has: tex (4 UUIDs: base/normal/ORM/emissive), bc (RGBA), am, ac, ds
handleGLTFMaterialOverride :: UdpConfig -> ByteString -> IO ()
handleGLTFMaterialOverride cfg dataBlob = do
  case deserializeNotation dataBlob of
    Left _err -> pure ()
    Right llsd -> case llsd of
      LLSDMap m -> do
        let localID = fromIntegral (asInteger (Map.findWithDefault (LLSDInteger 0) "id" m)) :: Word32
            teArray = case Map.lookup "te" m of
              Just (LLSDArray arr) -> V.toList arr
              _ -> []
            odArray = case Map.lookup "od" m of
              Just (LLSDArray arr) -> V.toList arr
              _ -> []
        -- Extract per-face base color texture UUIDs from parallel te/od arrays
        let faceOverrides = [ (fromIntegral (asInteger te) :: Word8, baseColorFromOverride od)
                            | (te, od) <- zip teArray odArray ]
        -- [OVR-BC] factors first, so the texture update's journal entry (if any) re-walks
        -- the face against them; a factor-only change journals on its own.
        when (localID /= 0) $
          mapM_ (\(te, od) -> applyGLTFOverrideFactors localID (fromIntegral (asInteger te)) od)
                (zip teArray odArray)
        when (localID /= 0 && not (null faceOverrides)) $
          -- C++ scene graph: update GLTF overrides per face
          mapM_ (\(fi, mUUID) -> case mUUID of
            Just uuid | not (isNull uuid) -> sceneUpdateGLTFOverride localID fi uuid
            -- [OVR-MRE] gap 3a: no base texture in the entry (tex absent / slot 0 empty)
            -- clears a prior base-texture override (null uuid = drop the face's entry).
            _ -> sceneUpdateGLTFOverride localID fi nullUUID
            ) faceOverrides
      _ -> pure ()

-- | [OVR-BC] (lane-HP 11-08, Envy ruling BC_CARRY) Carry one face's override factors to the
-- scene store: bc (4 reals, linear RGBA), am (alpha mode 0/1/2), ac (alpha cutoff), ds
-- (double-sided). A field is overridden only when present and valid; the entry replaces
-- the face's previous override, so an entry with none of them clears the face (the
-- material asset's values again). Shared by the UDP and EQ paths.
{-# INLINE applyGLTFOverrideFactors #-}
applyGLTFOverrideFactors :: Word32 -> Word8 -> LLSD -> IO ()
applyGLTFOverrideFactors lid face od = do
  let m = case od of { LLSDMap mm -> mm; _ -> Map.empty }
      num v = case v of
        LLSDReal x    -> Just x
        LLSDInteger i -> Just (fromIntegral i)
        _             -> Nothing
      finite x = not (isNaN x || isInfinite x)
      bc = case Map.lookup "bc" m of
        Just (LLSDArray arr) | V.length arr >= 4
                             , Just cs <- mapM num (take 4 (V.toList arr))
                             , all finite cs -> Just (map (\c -> realToFrac (max 0 (min 1 c)) :: Float) cs)
        _ -> Nothing
      am = case Map.lookup "am" m of
        Just v | Just x <- num v, x >= 0, x <= 2, x == fromIntegral (round x :: Int)
               -> Just (fromIntegral (round x :: Int) :: Word8)
        _ -> Nothing
      ac = case Map.lookup "ac" m of
        Just v | Just x <- num v, finite x, x >= 0 -> Just (realToFrac x :: Float)
        _ -> Nothing
      ds = case Map.lookup "ds" m of
        Just (LLSDBool bv) -> Just (if bv then 1 else 0 :: Word8)
        Just v | Just x <- num v, x == 0 || x == 1 -> Just (if x == 1 then 1 else 0)
        _ -> Nothing
      -- [OVR-MRE] (Envy ruling BCCARRY_B2B4) mf / rf (reals), ec (emissive RGB; a 4th
      -- element, if any, is ignored); glTF range [0,1].
      unit x = realToFrac (max 0 (min 1 x)) :: Float
      mf = case Map.lookup "mf" m of { Just v | Just x <- num v, finite x -> Just (unit x); _ -> Nothing }
      rf = case Map.lookup "rf" m of { Just v | Just x <- num v, finite x -> Just (unit x); _ -> Nothing }
      ec = case Map.lookup "ec" m of
        Just (LLSDArray arr) | V.length arr >= 3
                             , Just cs <- mapM num (take 3 (V.toList arr))
                             , all finite cs -> Just (map unit cs)
        _ -> Nothing
      flagOf f mb = maybe 0 (const f) mb :: Word8
      mask = flagOf 1 bc + flagOf 2 am + flagOf 4 ac + flagOf 8 ds
           + flagOf 16 mf + flagOf 32 rf + flagOf 64 ec
      (r, g, b, a) = case bc of { Just [r', g', b', a'] -> (r', g', b', a'); _ -> (1, 1, 1, 1) }
      (er, eg, eb) = case ec of { Just [x, y, z] -> (x, y, z); _ -> (0, 0, 0) }
  sceneUpdateGLTFOverrideFactors lid face mask r g b a
    (maybe 0 id am) (maybe 0 id ac) (maybe 0 id ds)
    (maybe 0 id mf) (maybe 0 id rf) er eg eb

-- | Extract base color texture UUID from a GLTF override LLSD entry.
-- The 'tex' field is an array of 4 UUIDs: [baseColor, normal, ORM, emissive]
baseColorFromOverride :: LLSD -> Maybe LLUUID
baseColorFromOverride (LLSDMap m) =
  case Map.lookup "tex" m of
    Just (LLSDArray arr) | V.length arr >= 1 ->
      let uuid = asUUID (arr V.! 0)
      in if isNull uuid then Nothing else Just uuid
    _ -> Nothing
baseColorFromOverride _ = Nothing

-- | Parse ExtraParams blob to find mesh asset UUID and sculpt status.
-- Wire format: [U8 count] then for each: [U16 LE type] [S32 LE size] [data...]
-- PARAMS_SCULPT=0x30 or PARAMS_MESH=0x60: 17 bytes = 16-byte UUID + 1-byte sculpt type
-- PARAMS_RENDER_MATERIAL=0x80: U8 count, then per entry: U8 te_idx + 16-byte UUID
-- Mesh if (sculptType & 0x07) == 5; sculpt map if 1-4, and also if 0 with a picture
-- (drawn without stitching, like a plane; compared with the Second Life Viewer, indra/llmath/llvolume.cpp:3240-3285,
-- commit 6ecec638); 0 without a picture is no sculpt. A sculpt keeps its two marks in the returned type:
-- 0x40 = inside-out, 0x80 = mirrored (Viewer.SculptCache turns the shape). A mesh does not: 0x80 on a non-sculpt is
-- our own animated-mesh mark (Viewer.Animesh).
-- Returns (meshUUID, isSculptMap, sculptID, sculptType, renderMaterials)
-- | Returns (meshUUID, isSculptMap, sculptID, sculptType, renderMaterials, targetOmega, light)
-- targetOmega is a VESTIGIAL slot as of the 2026-07-31 [PROJFIX]: its only
-- producer was the misidentified 0x0040 branch, so it is now always Nothing
-- unless @OPENGIRL_PROJFIX=0@ restores the old decode. Angular velocity comes
-- from the ObjectUpdate wire fields; see the decode branch below.
-- Light (indirect-lighting P0 2026-07-05) = Just PrimLight from ExtraParam 0x10:
-- Color RGBA (A = intensity byte) + Radius F32 + Cutoff F32 + Falloff F32.
--
-- The leading Word32 is the object's localId, carried for witness lines only --
-- it never influences the parse.
parseExtraParams :: Word32 -> ByteString -> (Maybe LLUUID, Bool, Maybe LLUUID, Word8, Map.Map Word8 LLUUID, Maybe (Float,Float,Float,Float,Float), Maybe PrimLight)
parseExtraParams lid blob
  | BS.length blob < 1 = emptyExtraParams
  | otherwise = parseExtraParamsCounted lid (BS.index blob 0) (BS.drop 1 blob)

-- | Original count-prefixed parser retained as the behavioral oracle.
parseExtraParamsSpec :: Word32 -> ByteString -> (Maybe LLUUID, Bool, Maybe LLUUID, Word8, Map.Map Word8 LLUUID, Maybe (Float,Float,Float,Float,Float), Maybe PrimLight)
parseExtraParamsSpec lid blob
  | BS.length blob < 1 = emptyExtraParams
  | otherwise =
    let count = fromIntegral (BS.index blob 0) :: Int
    in scanExtraParamsSpec lid (BS.drop 1 blob) count Nothing False Nothing 0 Map.empty Nothing Nothing

emptyExtraParams :: (Maybe LLUUID, Bool, Maybe LLUUID, Word8, Map.Map Word8 LLUUID, Maybe (Float,Float,Float,Float,Float), Maybe PrimLight)
emptyExtraParams = (Nothing, False, Nothing, 0, Map.empty, Nothing, Nothing)

-- | Parse an ExtraParams body whose count byte was already consumed.
parseExtraParamsCounted :: Word32 -> Word8 -> ByteString -> (Maybe LLUUID, Bool, Maybe LLUUID, Word8, Map.Map Word8 LLUUID, Maybe (Float,Float,Float,Float,Float), Maybe PrimLight)
parseExtraParamsCounted lid count blob =
  scanExtraParams lid blob (fromIntegral count) Nothing False Nothing 0 Map.empty Nothing Nothing

scanExtraParams :: Word32 -> ByteString -> Int -> Maybe LLUUID -> Bool -> Maybe LLUUID -> Word8 -> Map.Map Word8 LLUUID -> Maybe (Float,Float,Float,Float,Float) -> Maybe PrimLight -> (Maybe LLUUID, Bool, Maybe LLUUID, Word8, Map.Map Word8 LLUUID, Maybe (Float,Float,Float,Float,Float), Maybe PrimLight)
scanExtraParams _ _ 0 msh isSc scId scTy rm omega lgt = (msh, isSc, scId, scTy, rm, omega, finalLight lgt)
scanExtraParams _ bs _ msh isSc scId scTy rm omega lgt | BS.length bs < 6 = (msh, isSc, scId, scTy, rm, omega, finalLight lgt)
scanExtraParams lid bs n msh isSc scId scTy rm omega lgt =
  let paramType = getU16LE bs 0
      paramSize = fromIntegral (getU32LE bs 2) :: Int
      dataStart = 6
      rest = BS.drop (dataStart + paramSize) bs
  in if BS.length bs < dataStart + paramSize
     then (msh, isSc, scId, scTy, rm, omega, finalLight lgt)
     else if (paramType == 0x30 || paramType == 0x60) && paramSize >= 17
          then let uuidBS = BS.take 16 (BS.drop dataStart bs)
                   sculptType = BS.index bs (dataStart + 16)
                   st = sculptType .&. 0x07
               in if st == 5
                  then scanExtraParams lid rest (n-1) (uuidFromBytes uuidBS) False Nothing 0 rm omega lgt
                  else if st <= 4 && (st /= 0 || maybe False (not . isNull) (uuidFromBytes uuidBS))
                       then scanExtraParams lid rest (n-1) msh True (uuidFromBytes uuidBS) (st .|. (sculptType .&. 0xC0)) rm omega lgt
                       else scanExtraParams lid rest (n-1) msh isSc scId scTy rm omega lgt
          else if paramType == 0x80 && paramSize >= 1
          then let epData = BS.take paramSize (BS.drop dataStart bs)
                   cnt = fromIntegral (BS.index epData 0) :: Int
                   entries = parseRenderMatEntries (BS.drop 1 epData) cnt
               in scanExtraParams lid rest (n-1) msh isSc scId scTy (Map.union entries rm) omega lgt
          -- 0x0040 = PARAMS_LIGHT_IMAGE (projector). NOT TargetOmega.
          --
          -- [PROJFIX 2026-07-31] THE BIRTH SOURCE OF CATALOG #13, FIXED HERE.
          --
          -- This branch used to decode 0x0040 as
          --     axis(Vec3=12) + spinRate(F32=4) + gain(F32=4)
          -- and hand 'axis * spinRate * gain' to the angular-velocity integrator.
          -- MEASURED at TestVenue 2026-07-31 (_nh_negctl_on2.err.txt): it fired on ~18+
          -- lids per leg and yielded NON-PHYSICAL values, identical across every
          -- object that hit it:
          --     tax=-5.3162797e11  tay=1.0319353e10  taz=-3.9753674e29
          --     sr =3.0205129e35   g  =0.5
          -- Real llTargetOmega axes are unit vectors and spin rates are ~0.05-10
          -- rad/s. 'tax*sr*g' then overflowed to +/-Infinity (400 [NANHUNT-OMEGA]
          -- BORN-HERE-OVFLOW witnesses, cap-limited) or stayed finite-but-absurd
          -- (avy = -4.6969113e30), and the latter overflowed float32 INSIDE the
          -- angVel integrator's sqrt -> speed = Infinity -> sin/cos(Infinity) =
          -- NaN in all four quaternion components = the 9-NaN 3x3 signature.
          -- The visible symptom, eye-witnessed by the project owner: TestVenue's club
          -- projector lights spinning at ~3-4 Hz that nothing ever scripted.
          --
          -- WHY 0x0040 IS LIGHT_IMAGE. The (index+1)*0x10 rule this file verifies
          -- two comments below, applied to our own NetworkDataType enum
          -- (LLPrimitive/Primitive.hs:62-72), gives:
          --   FLEXIBLE 0x10, LIGHT 0x20, SCULPT 0x30, LIGHT_IMAGE 0x40,
          --   RESERVED 0x50, MESH 0x60, EXTENDED_MESH 0x70, RENDER_MATERIAL 0x80
          -- -- which matches the 0x30 / 0x60 / 0x80 this file already treats as
          -- confirmed, and matches the LL protocol. The enum contains no
          -- TargetOmega member at all: LL sends llTargetOmega in the ObjectUpdate
          -- ANGULAR VELOCITY wire field, never as an ExtraParam. LightImage is
          -- UUID(16) + Vec3 params(12) = 28 bytes, which passed 'paramSize >= 20';
          -- the old read reinterpreted the projector TEXTURE UUID's raw bytes as
          -- ax/ay/az/spinRate (hence the astronomical junk) and the first float of
          -- the params Vec3 as gain (hence the plausible, constant 0.5).
          --
          -- Same bug class as the lesson recorded three comments below
          -- ("First-launch lesson: 0x10 parsed FLEXIBLE blobs as garbage lights").
          --
          -- PARSE AND DECODE [LLAW 2026-10-01; L* compose on master 4d88d5e3, 2026-10-06]: 'decodeLightImage' puts the
          -- projector on this block's PrimLight so the renderer draws its cone + ambiance (local_light.glsl). The E kit also
          -- recorded the payload in Viewer.ProjectorRegistry (the projector-texture request path of the RMAT line); that module
          -- is not on master and is not part of L*, so only the LLAW decode is kept here. The omega half of PROJFIX is UNCHANGED:
          -- this branch contributes nothing to 'omega', so legitimate spin still arrives from the ObjectUpdate wire fields
          -- ('Nothing -> avx/avy/avz' arm).
          else if paramType == 0x0040
          then if projfixEnabled
               then projfixNoteLightImage lid paramSize
                      (scanExtraParams lid rest (n-1) msh isSc scId scTy rm omega
                         (withLightImage (decodeLightImage (BS.take paramSize (BS.drop dataStart bs))) lgt))
               else if paramSize >= 20
                    -- OPENGIRL_PROJFIX=0: the pre-fix decode, bit-for-bit.
                    then let ax = getF32LE bs dataStart
                             ay = getF32LE bs (dataStart + 4)
                             az = getF32LE bs (dataStart + 8)
                             spinRate = getF32LE bs (dataStart + 12)
                             gain = getF32LE bs (dataStart + 16)
                         in scanExtraParams lid rest (n-1) msh isSc scId scTy rm (Just (ax, ay, az, spinRate, gain)) lgt
                    else scanExtraParams lid rest (n-1) msh isSc scId scTy rm omega lgt
          -- 0x20 = LIGHT: Color RGBA(4, A=intensity) + Radius F32 + Cutoff F32
          -- + Falloff F32 = 16 bytes. Type code verified against our own
          -- LLPrimitive NetworkDataType enum: (index+1)*0x10 → FLEXIBLE=0x10,
          -- LIGHT=0x20, SCULPT=0x30 (matches the known 0x30/0x60/0x80 above).
          -- First-launch lesson: 0x10 parsed FLEXIBLE blobs as garbage lights.
          else if paramType == 0x20 && paramSize >= 16
          then let cr = fromIntegral (BS.index bs dataStart)       / 255
                   cg = fromIntegral (BS.index bs (dataStart + 1)) / 255
                   cb = fromIntegral (BS.index bs (dataStart + 2)) / 255
                   ci = fromIntegral (BS.index bs (dataStart + 3)) / 255
                   lRadius  = getF32LE bs (dataStart + 4)
                   -- Cutoff at +8 unused for P0 (spotlights are a
                   -- projector feature; point lights ignore it).
                   lFalloff = getF32LE bs (dataStart + 12)
               in scanExtraParams lid rest (n-1) msh isSc scId scTy rm omega
                    (Just (PrimLight cr cg cb ci lRadius lFalloff (lgt >>= plImage)))
          else scanExtraParams lid rest (n-1) msh isSc scId scTy rm omega lgt

-- | TextureAnim of a full update (mode, face, size X, size Y, then three F32): without the SMOOTH bit (0x10) the
-- picture is a grid of frames, and a grid has at least one column and one row, so a size of 0 is read as 1. A
-- compressed update is taken as it is. Compared with the Second Life Viewer,
-- indra/llprimitive/lltextureanim.cpp:139-148 (full) and :169-172 (compressed), commit 6ecec638.
animSizeAtLeastOne :: ByteString -> ByteString
animSizeAtLeastOne b
  | BS.length b == 16, not (BS.index b 0 `testBit` 4), BS.any (== 0) size =
      BS.concat [BS.take 2 b, BS.map (max 1) size, BS.drop 4 b]
  | otherwise = b
  where size = BS.take 2 (BS.drop 2 b)

-- | [LLAW 2026-10-01] PARAMS_LIGHT_IMAGE (0x40) payload: texture UUID(16) +
-- FOV F32 + focus F32 + ambiance F32 = 28 bytes (public SL protocol). A short
-- block or a NULL texture is "not a projector" (public: a projector is a light
-- with a texture). Built strictly so no thunk rides into the light registry.
decodeLightImage :: ByteString -> Maybe LightImage
decodeLightImage payload
  | BS.length payload < 28 = Nothing
  | otherwise = case uuidFromBytes (BS.take 16 payload) of
      Just tex | not (isNull tex) ->
        let !fov = getF32LE payload 16
            !foc = getF32LE payload 20
            !amb = getF32LE payload 24
            !li  = LightImage tex fov foc amb
        in Just li
      _ -> Nothing

-- | LIGHT (0x20) and LIGHT_IMAGE (0x40) may come in either order inside one
-- ExtraParams block. An image seen before the LIGHT entry rides on a
-- placeholder (intensity -1, impossible for a wire byte /255); the LIGHT entry
-- then rebuilds the light and keeps the image, and 'finalLight' drops a
-- placeholder that no LIGHT entry claimed (an image alone is not a light).
withLightImage :: Maybe LightImage -> Maybe PrimLight -> Maybe PrimLight
withLightImage Nothing lgt = lgt
withLightImage img (Just pl) = Just pl { plImage = img }
withLightImage img Nothing = Just (PrimLight 0 0 0 (-1) 0 0 img)

finalLight :: Maybe PrimLight -> Maybe PrimLight
finalLight (Just pl) | plIntensity pl < 0 = Nothing
finalLight lgt = lgt

-- Parse PARAMS_RENDER_MATERIAL entries: U8 te_idx + 16-byte UUID each
parseRenderMatEntries :: ByteString -> Int -> Map.Map Word8 LLUUID
parseRenderMatEntries _ 0 = Map.empty
parseRenderMatEntries bs n
  | BS.length bs < 17 = Map.empty
  | otherwise =
      let teIdx = BS.index bs 0
          uuidBS = BS.take 16 (BS.drop 1 bs)
      in case uuidFromBytes uuidBS of
           Just uuid -> Map.insert teIdx uuid (parseRenderMatEntries (BS.drop 17 bs) (n-1))
           Nothing   -> parseRenderMatEntries (BS.drop 17 bs) (n-1)

scanExtraParamsSpec :: Word32 -> ByteString -> Int -> Maybe LLUUID -> Bool -> Maybe LLUUID -> Word8 -> Map.Map Word8 LLUUID -> Maybe (Float,Float,Float,Float,Float) -> Maybe PrimLight -> (Maybe LLUUID, Bool, Maybe LLUUID, Word8, Map.Map Word8 LLUUID, Maybe (Float,Float,Float,Float,Float), Maybe PrimLight)
scanExtraParamsSpec _ _ 0 msh isSc scId scTy rm omega lgt = (msh, isSc, scId, scTy, rm, omega, finalLight lgt)
scanExtraParamsSpec _ bs _ msh isSc scId scTy rm omega lgt | BS.length bs < 6 = (msh, isSc, scId, scTy, rm, omega, finalLight lgt)
scanExtraParamsSpec lid bs n msh isSc scId scTy rm omega lgt =
  let paramType = getU16LE bs 0
      paramSize = fromIntegral (getU32LE bs 2) :: Int
      dataStart = 6
      rest = BS.drop (dataStart + paramSize) bs
  in if BS.length bs < dataStart + paramSize
     then (msh, isSc, scId, scTy, rm, omega, finalLight lgt)
     else if (paramType == 0x30 || paramType == 0x60) && paramSize >= 17
          then let uuidBS = BS.take 16 (BS.drop dataStart bs)
                   sculptType = BS.index bs (dataStart + 16)
                   st = sculptType .&. 0x07
               in if st == 5
                  then scanExtraParamsSpec lid rest (n-1) (uuidFromBytes uuidBS) False Nothing 0 rm omega lgt
                  else if st <= 4 && (st /= 0 || maybe False (not . isNull) (uuidFromBytes uuidBS))
                       then scanExtraParamsSpec lid rest (n-1) msh True (uuidFromBytes uuidBS) (st .|. (sculptType .&. 0xC0)) rm omega lgt
                       else scanExtraParamsSpec lid rest (n-1) msh isSc scId scTy rm omega lgt
          else if paramType == 0x80 && paramSize >= 1
          then let epData = BS.take paramSize (BS.drop dataStart bs)
                   cnt = fromIntegral (BS.index epData 0) :: Int
                   entries = parseRenderMatEntriesSpec (BS.drop 1 epData) cnt
               in scanExtraParamsSpec lid rest (n-1) msh isSc scId scTy (Map.union entries rm) omega lgt
          -- 0x0040 = PARAMS_LIGHT_IMAGE. Mirrors the live parser's [PROJFIX]
          -- branch exactly (see scanExtraParams) -- this copy is the behavioral
          -- oracle, so it must track the fix or it stops being one.
          else if paramType == 0x0040
          then if projfixEnabled
               then projfixNoteLightImage lid paramSize
                      (scanExtraParamsSpec lid rest (n-1) msh isSc scId scTy rm omega
                         (withLightImage (decodeLightImage (BS.take paramSize (BS.drop dataStart bs))) lgt))
               else if paramSize >= 20
                    then let ax = getF32LE bs dataStart
                             ay = getF32LE bs (dataStart + 4)
                             az = getF32LE bs (dataStart + 8)
                             spinRate = getF32LE bs (dataStart + 12)
                             gain = getF32LE bs (dataStart + 16)
                         in scanExtraParamsSpec lid rest (n-1) msh isSc scId scTy rm (Just (ax, ay, az, spinRate, gain)) lgt
                    else scanExtraParamsSpec lid rest (n-1) msh isSc scId scTy rm omega lgt
          else if paramType == 0x20 && paramSize >= 16
          then let cr = fromIntegral (BS.index bs dataStart)       / 255
                   cg = fromIntegral (BS.index bs (dataStart + 1)) / 255
                   cb = fromIntegral (BS.index bs (dataStart + 2)) / 255
                   ci = fromIntegral (BS.index bs (dataStart + 3)) / 255
                   lRadius  = getF32LE bs (dataStart + 4)
                   lFalloff = getF32LE bs (dataStart + 12)
               in scanExtraParamsSpec lid rest (n-1) msh isSc scId scTy rm omega
                    (Just (PrimLight cr cg cb ci lRadius lFalloff (lgt >>= plImage)))
          else scanExtraParamsSpec lid rest (n-1) msh isSc scId scTy rm omega lgt

parseRenderMatEntriesSpec :: ByteString -> Int -> Map.Map Word8 LLUUID
parseRenderMatEntriesSpec _ 0 = Map.empty
parseRenderMatEntriesSpec bs n
  | BS.length bs < 17 = Map.empty
  | otherwise =
      let teIdx = BS.index bs 0
          uuidBS = BS.take 16 (BS.drop 1 bs)
      in case uuidFromBytes uuidBS of
           Just uuid -> Map.insert teIdx uuid (parseRenderMatEntriesSpec (BS.drop 17 bs) (n-1))
           Nothing   -> parseRenderMatEntriesSpec (BS.drop 17 bs) (n-1)

-- | Backward-compatible: parse only mesh UUID from ExtraParams.
-- lid 0 = "no object context"; only the mesh component is demanded, so the
-- [PROJFIX] witness thunk in the omega slot is never forced from here.
parseMeshUUID :: ByteString -> Maybe LLUUID
parseMeshUUID bs = let (m, _, _, _, _, _, _) = parseExtraParams 0 bs in m

-- | Cross product for 3-tuples.
vCross3 :: (Float,Float,Float) -> (Float,Float,Float) -> (Float,Float,Float)
vCross3 (a,b,c) (x,y,z) = (b*z - c*y, c*x - a*z, a*y - b*x)

-- | Normalize a 3-tuple vector.
vNorm3 :: (Float,Float,Float) -> (Float,Float,Float)
vNorm3 (x,y,z) =
  let l = sqrt (x*x + y*y + z*z)
  in if l < 1e-12 then (1,0,0) else (x/l, y/l, z/l)

-- | Handle incoming PacketAck message (Fixed 0xFFFFFFFB).
handlePacketAckMsg :: ByteString -> IO ()
handlePacketAckMsg _payload = pure ()  -- silenced for performance

-- | Flush pending acks by sending a PacketAck message.
flushAcks :: UdpConfig -> IO ()
flushAcks cfg = do
  acks <- readIORef (ucPendingAcks cfg)
  case acks of
    [] -> pure ()
    _  -> do
      writeIORef (ucPendingAcks cfg) []
      seq_ <- nextSeq cfg
      let ackCount = length acks
          packet = buildAckPacket seq_ acks
      sendCounted cfg packet
      modifyIORef' (ucAcksSent cfg) (+ ackCount)
      pure ()

-- | Build a PacketAck directly into its final strict ByteString.
buildAckPacket :: Word32 -> [Word32] -> ByteString
buildAckPacket seqNum acks = BSI.unsafeCreate (11 + 4 * ackCount) $ \dst -> do
  pokeByteOff dst 0 (0 :: Word8)
  pokeAckU32BE dst 1 seqNum
  pokeByteOff dst 5 (0 :: Word8)
  -- PacketAck is Fixed 0xFFFFFFFB. Do not change this to Low #251 (FF FF 00 FB).
  pokeByteOff dst 6 (0xFF :: Word8)
  pokeByteOff dst 7 (0xFF :: Word8)
  pokeByteOff dst 8 (0xFF :: Word8)
  pokeByteOff dst 9 (0xFB :: Word8)
  pokeByteOff dst 10 (fromIntegral ackCount :: Word8)
  let writeAcks !_ [] = pure ()
      writeAcks !offset (ack : rest) = do
        pokeAckU32LE dst offset ack
        writeAcks (offset + 4) rest
  writeAcks 11 acks
  where
    ackCount = length acks

-- | Original concat/pack implementation retained as the behavioral oracle.
buildAckPacketSpec :: Word32 -> [Word32] -> ByteString
buildAckPacketSpec seqNum acks = BS.pack $ concat
  [ [0x00]
  , packU32BE seqNum
  , [0]
  , [0xFF, 0xFF, 0xFF, 0xFB]
  , [fromIntegral (length acks)]
  , concatMap packU32LE acks
  ]

pokeAckU32BE :: Ptr Word8 -> Int -> Word32 -> IO ()
pokeAckU32BE ptr offset value = do
  pokeByteOff ptr offset (fromIntegral (value `shiftR` 24) :: Word8)
  pokeByteOff ptr (offset + 1) (fromIntegral (value `shiftR` 16) :: Word8)
  pokeByteOff ptr (offset + 2) (fromIntegral (value `shiftR` 8) :: Word8)
  pokeByteOff ptr (offset + 3) (fromIntegral value :: Word8)

pokeAckU32LE :: Ptr Word8 -> Int -> Word32 -> IO ()
pokeAckU32LE ptr offset value = do
  pokeByteOff ptr offset (fromIntegral value :: Word8)
  pokeByteOff ptr (offset + 1) (fromIntegral (value `shiftR` 8) :: Word8)
  pokeByteOff ptr (offset + 2) (fromIntegral (value `shiftR` 16) :: Word8)
  pokeByteOff ptr (offset + 3) (fromIntegral (value `shiftR` 24) :: Word8)

-- ============================================================
-- Helpers
-- ============================================================

-- | BUG-A5-002: encode a Haskell String to UTF-8 byte list for wire egress.
-- Replaces the prior `map (fromIntegral . fromEnum)` Latin-1-truncating
-- pattern, which dropped the high bits of any non-ASCII Unicode codepoint
-- (silently corrupting accented characters, CJK, emoji, etc.).
-- Use at all wire-egress sites where a Haskell String becomes a Word8 list
-- bound for the LL protocol.
utf8Bytes :: String -> [Word8]
utf8Bytes = BS.unpack . TE.encodeUtf8 . T.pack

-- | BUG-A5-003: decode a UTF-8 ByteString from wire ingress to Haskell
-- String, using lenient replacement on invalid sequences. Replaces the
-- prior `BS8.unpack` Latin-1-decoding pattern, which yielded incorrect
-- characters for any non-ASCII byte sequence on the wire. Lenient (rather
-- than strict) decoding chosen because sim-side may have truncated
-- mid-codepoint; replacement-char (U+FFFD) is preferable to a runtime
-- exception in the UDP receive path.
utf8Decode :: ByteString -> String
utf8Decode = T.unpack . TE.decodeUtf8With TEE.lenientDecode

-- | Maybe-style guard for pure parsing.
guard :: Bool -> Maybe ()
guard True  = Just ()
guard False = Nothing

-- | Skip a Variable 1 field (1-byte length prefix + data). Returns new offset.
skipVar1 :: ByteString -> Int -> Maybe Int
skipVar1 bs off = do
  guard (BS.length bs > off)
  let len = fromIntegral (BS.index bs off) :: Int
  guard (BS.length bs >= off + 1 + len)
  pure (off + 1 + len)

-- | Skip a Variable 2 field (2-byte LE length prefix + data). Returns new offset.
skipVar2 :: ByteString -> Int -> Maybe Int
skipVar2 bs off = do
  guard (BS.length bs >= off + 2)
  let len = fromIntegral (getU16LE bs off) :: Int
  guard (BS.length bs >= off + 2 + len)
  pure (off + 2 + len)

-- | Convert unsigned byte to signed S8 value.
toS8 :: Word8 -> Int
toS8 w = let i = fromIntegral w :: Int
          in if i >= 128 then i - 256 else i

-- | Cross-thread counter for throttled [UDP-SEND-ERR] logging (sends run on
-- main + recv + EQG + audio threads).
{-# NOINLINE udpSendErrRef #-}
udpSendErrRef :: IORef Int
udpSendErrRef = unsafePerformIO (newIORef 0)

-- | Send a UDP datagram without letting an IOException escape (throttled
-- context log + one immediate retry). An uncaught
-- @Network.Socket.sendBuf: invalid argument@ on the main thread took the
-- whole viewer down at the 2026-07-06 morning gate (winsock was mid-teardown
-- after an engine-arena AV); the same escape path would fire on any
-- transient send failure (e.g. WSAECONNRESET from an ICMP port-unreachable
-- on a connected UDP socket). UDP is lossy by contract — drop-and-log beats
-- process death; senders with hard reliability needs already run their own
-- retry loops (retryCircuit, resendCompleteAgentMovement, sim-side resend
-- requests). Returns whether the send went out.
udpSendSafe :: String -> NS.Socket -> ByteString -> IO Bool
udpSendSafe site sock pkt = go True
  where
    go firstTry = do
      r <- try (NSB.send sock pkt) :: IO (Either IOException Int)
      case r of
        Right _ -> pure True
        Left e  -> do
          n <- atomicModifyIORef' udpSendErrRef (\c -> (c + 1, c + 1))
          -- Throttle: a dead socket layer would otherwise spam every frame
          -- (ungated-telemetry class). First 5, then every 500th.
          when (n <= 5 || n `mod` 500 == 0) $ do
            peerR <- try (NS.getPeerName sock) :: IO (Either SomeException NS.SockAddr)
            putStrLn $ "[UDP-SEND-ERR] site=" ++ site
                     ++ " peer=" ++ either (const "?") show peerR
                     ++ " bytes=" ++ show (BS.length pkt)
                     ++ " err=" ++ show e
                     ++ " total=" ++ show n
                     ++ (if firstTry then " (retrying once)" else " (dropped)")
            hFlush stdout
          -- Retry IMMEDIATELY (no delay): the recoverable case is a latched
          -- WSAECONNRESET from a prior datagram's ICMP port-unreachable, which a
          -- fresh send clears; a delay only adds render-thread latency and cannot
          -- help the winsock-teardown case (dead either way).
          if firstTry then go False else pure False

-- | Send a packet and count bytes/packets.
--
-- Network-replay (Phase 2a HC#3): when active, no-op the send. The
-- synth UDP socket isn't connected to a real sim and would EINVAL on
-- sendBuf. Replay-mode bypasses are concentrated here so individual
-- sender functions (sendChat / sendAgentAnimation / handleStartPingCheck
-- response / flushAcks / etc.) don't need per-callsite guards.
sendCounted :: UdpConfig -> ByteString -> IO ()
sendCounted cfg pkt = do
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then pure ()
    else do
      sock_ <- readIORef (ucSocketRef cfg)
      ok <- udpSendSafe "sendCounted" sock_ pkt
      -- R2-17: atomic — sendCounted runs from recv + main (+ audio/EQG) threads
      -- under -N; the bare modifyIORef' RMW lost increments (cosmetic stats, but
      -- nextSeq is atomic for the same reason — match it).
      when ok $ do
        -- Capture only traffic the socket accepted.  Format v1 already defines
        -- UDP_SEND; without this wire the capture could show a missing object
        -- update but could not say whether our RequestMultipleObjects ever left
        -- the viewer.  Replay never reaches this branch.
        NetCap.captureUdpSend pkt
        -- Latest successful home camera claim only. The callback stores bytes;
        -- it never sends child traffic or rewrites this home datagram.
        when (BS.length pkt == 121 && BS.index pkt 6 == 4) $ do
          childWire <- readIORef (ucChildAgentWire cfg)
          childWire pkt
        atomicModifyIORef' (ucPacketsSent cfg) (\n -> (n + 1, ()))
        atomicModifyIORef' (ucBytesSent cfg) (\n -> (n + BS.length pkt, ()))

-- | Get next outgoing sequence number and increment.
-- BUG-A5-001 fix: atomic read-modify-write. Prior bare readIORef +
-- writeIORef pattern was non-atomic — concurrent UDP sends from
-- multiple threads (main game loop, audio thread, EQG, replay) could
-- read the same s and write s+1 twice, producing duplicate sequence
-- numbers on the wire. The 19+ call sites across this module all run
-- in IO contexts that can interleave.
{-# INLINE nextSeq #-}
nextSeq :: UdpConfig -> IO Word32
nextSeq cfg = atomicModifyIORef' (ucSeqRef cfg) (\s -> (s + 1, s))

-- | Read big-endian U32 from ByteString at offset.
getU32BE :: ByteString -> Int -> Word32
getU32BE bs off =
  (fromIntegral (BS.index bs off)       `shiftL` 24) +
  (fromIntegral (BS.index bs (off + 1)) `shiftL` 16) +
  (fromIntegral (BS.index bs (off + 2)) `shiftL` 8) +
   fromIntegral (BS.index bs (off + 3))

-- | Read little-endian U32 from ByteString at offset.
getU32LE :: ByteString -> Int -> Word32
getU32LE bs off =
   fromIntegral (BS.index bs off) +
  (fromIntegral (BS.index bs (off + 1)) `shiftL` 8) +
  (fromIntegral (BS.index bs (off + 2)) `shiftL` 16) +
  (fromIntegral (BS.index bs (off + 3)) `shiftL` 24)

-- | Read little-endian U16 from ByteString at offset.
getU16LE :: ByteString -> Int -> Word16
getU16LE bs off =
   fromIntegral (BS.index bs off) +
  (fromIntegral (BS.index bs (off + 1)) `shiftL` 8)

-- | Read little-endian S16 from ByteString at offset.
getS16LE :: ByteString -> Int -> Int
getS16LE bs off =
  let u = fromIntegral (getU16LE bs off) :: Int
  in if u >= 32768 then u - 65536 else u

-- | Read little-endian U64 from ByteString at offset.
getU64LE :: ByteString -> Int -> Word64
getU64LE bs off = sum
  [ fromIntegral (BS.index bs (off + i)) `shiftL` (i * 8)
  | i <- [0..7]
  ]

-- | Read little-endian Float32 from ByteString at offset.
getF32LE :: ByteString -> Int -> Float
getF32LE bs off = wordToFloat (getU32LE bs off)

-- | Reinterpret Word32 bits as Float (IEEE 754).
wordToFloat :: Word32 -> Float
wordToFloat w = unsafePerformIO $ alloca $ \ptr -> do
  poke ptr w
  peek (castPtr ptr)

-- | Read little-endian F64 (Double) from ByteString at offset.
getF64LE :: ByteString -> Int -> Double
getF64LE bs off =
  let lo = fromIntegral (getU32LE bs off) :: Word64
      hi = fromIntegral (getU32LE bs (off + 4)) :: Word64
      w64 = lo .|. (hi `shiftL` 32)
  in wordToDouble w64

-- | Reinterpret Word64 bits as Double (IEEE 754).
wordToDouble :: Word64 -> Double
wordToDouble w = unsafePerformIO $ alloca $ \ptr -> do
  poke ptr w
  peek (castPtr ptr)

-- | Show a float with 2 decimal places.
showF :: Float -> String
showF f
  | f < 0     = "-" ++ showF (negate f)
  | otherwise =
    let i = round (f * 100) :: Int
        s = show i
        (whole, frac) = splitAt (length s - 2) s
    in if length s <= 2
       then "0." ++ replicate (2 - length s) '0' ++ s
       else whole ++ "." ++ frac

-- | Pack a Float as 4 bytes little-endian (IEEE 754).
packF32 :: Float -> [Word8]
packF32 f = packU32LE (floatToWord f)

-- | Reinterpret Float bits as Word32.
floatToWord :: Float -> Word32
floatToWord f = unsafePerformIO $ alloca $ \ptr -> do
  poke ptr f
  peek (castPtr ptr)

-- | Pack 3 Floats as 12 bytes LE (Vec3).
packVec3F :: Float -> Float -> Float -> [Word8]
packVec3F x y z = packF32 x ++ packF32 y ++ packF32 z

-- | Pack Word32 as 4 bytes big-endian.
packU32BE :: Word32 -> [Word8]
packU32BE w =
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 8)
  , fromIntegral w
  ]

-- | Pack Word32 as 4 bytes little-endian.
packU16LE :: Word16 -> [Word8]
packU16LE w =
  [ fromIntegral w
  , fromIntegral (w `shiftR` 8)
  ]

packU32LE :: Word32 -> [Word8]
packU32LE w =
  [ fromIntegral w
  , fromIntegral (w `shiftR` 8)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 24)
  ]

-- | Extract 16 raw bytes from a UUID.
uuidBytes :: LLUUID -> [Word8]
uuidBytes uuid =
  let s = filter (/= '-') (uuidToString uuid)
  in hexStringToBytes s

hexStringToBytes :: String -> [Word8]
hexStringToBytes [] = []
hexStringToBytes (a:b:rest) = hexToByte a b : hexStringToBytes rest
hexStringToBytes _ = []

hexToByte :: Char -> Char -> Word8
hexToByte a b = fromIntegral (hexDigit a * 16 + hexDigit b)
  where
    hexDigit c
      | c >= '0' && c <= '9' = fromEnum c - fromEnum '0'
      | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
      | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
      | otherwise = 0

-- | Hex formatting helpers.
hexByte :: Word8 -> String
hexByte w = [hexNibble (w `shiftR` 4), hexNibble (w .&. 0x0F)]

hexU16 :: Word16 -> String
hexU16 w = hexByte (fromIntegral (w `shiftR` 8)) ++ hexByte (fromIntegral w)

hexU32 :: Word32 -> String
hexU32 w = hexU16 (fromIntegral (w `shiftR` 16)) ++ hexU16 (fromIntegral w)

hexU64 :: Word64 -> String
hexU64 w = hexU32 (fromIntegral (w `shiftR` 32)) ++ hexU32 (fromIntegral w)

hexNibble :: Word8 -> Char
hexNibble n
  | n < 10    = toEnum (fromEnum '0' + fromIntegral n)
  | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

-- ============================================================
-- Event Search: DirFindQuery / DirEventsReply / EventInfoRequest / EventInfoReply
-- ============================================================

-- | Send DirFindQuery (Low #31 = 0xFF,0xFF,0x00,0x1F) for event search.
-- queryText format: "mode|category|searchText" where mode is "u" for upcoming
-- or a day offset number. category is 0 for Any or a specific category ID.
sendDirFindEvents :: UdpConfig -> LLUUID -> String -> Word32 -> Word32 -> Int -> IO ()
sendDirFindEvents cfg queryId searchText category queryFlags pageStart = do
  seq_ <- nextSeq cfg
  let -- Build query text: "u|category|searchText" for upcoming events
      queryStr = "u|" ++ show category ++ "|" ++ searchText
      queryBytes = utf8Bytes queryStr ++ [0] :: [Word8]
      queryLen = length queryBytes
      -- Ensure DFQ_DATE_EVENTS (0x20) and maturity flags are always set
      flags = queryFlags .|. 0x07000020  -- DFQ_DATE_EVENTS | PG | Mature | Adult
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x1F]  -- Low #31: DirFindQuery
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- QueryData:
        , uuidBytes queryId
        , [fromIntegral queryLen]  -- Var1 length
        , queryBytes
        , packU32LE flags
        , packS32LE (fromIntegral pageStart)
        ]
  sendCounted cfg packet
  putStrLn $ "[EVENTS] Sent DirFindQuery: category=" ++ show category ++ " text=" ++ maskFreeText searchText ++ " flags=" ++ show flags

-- | Send EventInfoRequest (Low #179 = 0xFF,0xFF,0x00,0xB3).
sendEventInfoRequest :: UdpConfig -> Word32 -> IO ()
sendEventInfoRequest cfg eventId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xB3]  -- Low #179: EventInfoRequest
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- EventData:
        , packU32LE eventId
        ]
  sendCounted cfg packet
  putStrLn $ "[EVENTS] Sent EventInfoRequest for event #" ++ show eventId

-- | Send ParcelInfoRequest (Low #232 = 0xFF,0xFF,0x00,0xE8).
-- Data block: ParcelID (UUID).
{-# INLINE sendParcelInfoRequest #-}
sendParcelInfoRequest :: UdpConfig -> LLUUID -> IO ()
sendParcelInfoRequest cfg parcelId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x36]  -- Low #54: ParcelInfoRequest (audit fix: was 232 = CancelAuction)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- Data:
        , uuidBytes parcelId
        ]
  sendCounted cfg packet
  putStrLn $ "[PARCEL] Sent ParcelInfoRequest for " ++ uuidToString parcelId

-- | Handle ParcelInfoReply (Low #233).
-- AgentData: AgentID(16)
-- Data: ParcelID(16), OwnerID(16), Name(Var1), Desc(Var1),
--       ActualArea(S32), BillableArea(S32), Flags(U8),
--       GlobalX(F32), GlobalY(F32), GlobalZ(F32),
--       SimName(Var1), SnapshotID(16), Dwell(F32),
--       SalePrice(S32), AuctionID(S32)
handleParcelInfoReply :: UdpConfig -> ByteString -> IO ()
handleParcelInfoReply cfg payload = do
  let len = BS.length payload
  -- AgentData: AgentID(16) = 16 bytes
  -- Data starts at offset 16
  when (len >= 16 + 32 + 1) $ do
    let parcelId = uuidToString (uuidFromBytes16 (BS.take 16 (BS.drop 16 payload)))
        ownerId  = uuidToString (uuidFromBytes16 (BS.take 16 (BS.drop 32 payload)))
        -- Name (Var1)
        (name, afterName) = readVar1 payload 48 len
        -- Desc (Var1)
        (desc, afterDesc) = readVar1 payload afterName len
    when (afterDesc + 8 + 1 > len) $ pure ()  -- safety check
    let actualArea  = if afterDesc + 4 <= len then fromIntegral (getS32LE payload afterDesc) else 0
        -- BillableArea (S32)
        afterBill = afterDesc + 8
        -- Flags (U8)
        flags = if afterBill < len then fromIntegral (BS.index payload afterBill) :: Word32 else 0
        afterFlags = afterBill + 1
        -- GlobalX, GlobalY, GlobalZ (F32 each)
        globalX = if afterFlags + 4 <= len then realToFrac (getF32LE payload afterFlags) else 0
        globalY = if afterFlags + 8 <= len then realToFrac (getF32LE payload (afterFlags + 4)) else 0
        globalZ = if afterFlags + 12 <= len then realToFrac (getF32LE payload (afterFlags + 8)) else 0
        afterPos = afterFlags + 12
        -- SimName (Var1)
        (simName, afterSim) = readVar1 payload afterPos len
        -- SnapshotID (UUID)
        snapshotId = if afterSim + 16 <= len
                     then uuidToString (uuidFromBytes16 (BS.take 16 (BS.drop afterSim payload)))
                     else "00000000-0000-0000-0000-000000000000"
        afterSnap = afterSim + 16
        -- Dwell (F32)
        dwell = if afterSnap + 4 <= len then getF32LE payload afterSnap else 0
        -- SalePrice (S32)
        salePrice = if afterSnap + 8 <= len then fromIntegral (getS32LE payload (afterSnap + 4)) else 0
    putStrLn $ "[PARCEL] ParcelInfoReply: " ++ name ++ " @ " ++ simName
    cb <- readIORef (ucOnParcelInfoReply cfg)
    cb parcelId name desc simName globalX globalY globalZ dwell actualArea salePrice ownerId flags

-- | Handle DirEventsReply (Low #37).
-- AgentData: AgentID (16)
-- QueryData: QueryID (16)
-- QueryReplies (variable): OwnerID(16), Name(Var1), EventID(U32), Date(Var1), UnixTime(U32), EventFlags(U32)
-- StatusData (variable): Status(U32)
handleDirEventsReply :: UdpConfig -> ByteString -> IO ()
handleDirEventsReply cfg payload = do
  let len = BS.length payload
  -- No StatusData on wire — blockCount at offset 32
  if len < 33
    then putStrLn "[EVENTS] DirEventsReply too short"
    else do
      let blockCount = fromIntegral (BS.index payload 32) :: Int
          -- Parse variable block of event results
          parseResults off 0 acc = (reverse acc, off)
          parseResults off n acc
            | off + 16 + 1 > len = (reverse acc, off)
            | otherwise =
              let -- OwnerID (16 bytes)
                  ownerIdStr = uuidToString (uuidFromBytes16 (BS.take 16 (BS.drop off payload)))
                  -- Name (Var1)
                  (name, afterName) = readVar1 payload (off + 16) len
              in if afterName + 4 + 1 > len then (reverse acc, off) else
                let -- EventID (U32)
                    eventId = getU32LE payload afterName
                    -- Date (Var1)
                    (date, afterDate) = readVar1 payload (afterName + 4) len
                in if afterDate + 8 > len then (reverse acc, off) else
                  let -- UnixTime (U32) + EventFlags (U32)
                      unixTime = getU32LE payload afterDate
                      eventFlags = getU32LE payload (afterDate + 4)
                      result = (eventId, name, date, unixTime, eventFlags)
                  in parseResults (afterDate + 8) (n - 1) (result : acc)
          (results, _endOff) = parseResults 33 blockCount []
      putStrLn $ "[EVENTS] DirEventsReply: " ++ show (length results) ++ " events"
      cb <- readIORef (ucOnDirEventsReply cfg)
      cb results

-- | Handle EventInfoReply (Low #180).
-- AgentData: AgentID (16)
-- EventData: EventID(U32), Creator(Var1), Name(Var1), Category(Var1), Desc(Var2),
--   Date(Var1), DateUTC(U32), Duration(U32), Cover(U32), Amount(U32),
--   SimName(Var1), GlobalPos(3xF64=24), EventFlags(U32)
handleEventInfoReply :: UdpConfig -> ByteString -> IO ()
handleEventInfoReply cfg payload = do
  let len = BS.length payload
  if len < 20  -- 16 AgentID + 4 EventID minimum
    then putStrLn "[EVENTS] EventInfoReply too short"
    else do
      let off0 = 16  -- skip AgentID
          eventId = getU32LE payload off0
          off1 = off0 + 4
          -- Creator (Var1)
          (creator, off2) = readVar1 payload off1 len
          -- Name (Var1)
          (name, off3) = readVar1 payload off2 len
          -- Category (Var1)
          (category, off4) = readVar1 payload off3 len
          -- Desc (Var2)
          (desc, off5) = readVar2 payload off4 len
          -- Date (Var1)
          (date, off6) = readVar1 payload off5 len
      if off6 + 4 + 4 + 4 + 4 + 1 > len
        then putStrLn "[EVENTS] EventInfoReply truncated at fixed fields"
        else do
          let dateUTC = getU32LE payload off6
              duration = getU32LE payload (off6 + 4)
              cover = getU32LE payload (off6 + 8)
              amount = getU32LE payload (off6 + 12)
              off7 = off6 + 16
              -- SimName (Var1)
              (simName, off8) = readVar1 payload off7 len
          if off8 + 24 + 4 > len
            then putStrLn "[EVENTS] EventInfoReply truncated at GlobalPos"
            else do
              let globalX = getF64LE payload off8
                  globalY = getF64LE payload (off8 + 8)
                  globalZ = getF64LE payload (off8 + 16)
                  eventFlags = getU32LE payload (off8 + 24)
              putStrLn $ "[EVENTS] EventInfoReply: " ++ name ++ " at " ++ simName
              cb <- readIORef (ucOnEventInfoReply cfg)
              cb eventId creator name category desc date dateUTC duration cover amount
                 simName globalX globalY globalZ eventFlags

-- People Search: DirFindQuery (with DFQ_PEOPLE) / DirPeopleReply
-- ============================================================

-- | Send DirFindQuery (Low #31) for people search.
-- Uses DFQ_PEOPLE flag. queryText is the name to search for.
sendDirFindPeople :: UdpConfig -> LLUUID -> String -> Word32 -> Int -> IO ()
sendDirFindPeople cfg queryId searchText queryFlags pageStart =
  case PeopleProtocol.encodePeopleQueryBytes (PeopleText.pack searchText) of
    Left message -> putStrLn ("[PEOPLE] Rejected query: " ++ PeopleText.unpack message)
    Right encoded -> do
      seq_ <- nextSeq cfg
      let queryBytes = BS.unpack encoded
          packet = BS.pack $ concat
            [ [LL_RELIABLE_FLAG], packU32BE seq_, [0], [0xFF,0xFF,0x00,0x1F]
            , uuidBytes (ucAgentId cfg), uuidBytes (ucSessionId cfg), uuidBytes queryId
            , [fromIntegral (BS.length encoded)],queryBytes,packU32LE queryFlags
            , packS32LE (fromIntegral pageStart) ]
      sendCounted cfg packet
      putStrLn ("[PEOPLE] Sent DirFindQuery qid=" ++ uuidToString queryId ++ " offset=" ++ show pageStart)

-- | Handle DirPeopleReply (Low #36).
-- AgentData: AgentID (16)
-- QueryData: QueryID (16)
-- QueryReplies (variable): AgentID(16), FirstName(Var1), LastName(Var1), Group(Var1), Online(BOOL=1),
--   Reputation(S32=4). There is NO Flags field: the old decoder skipped 4 more bytes per record, so every record
--   after the first decoded as garbage ("?$??Gera") and the parse ran out of payload early (live 09-28: 18
--   results for "linden"). Measured on the live replies (burner, Hyles): with a 5-byte tail every reply's
--   declared block count consumes the payload EXACTLY (32 blocks = 1311 bytes, ...; 101 results for "linden").
--   The witness line prints blocks / bytes and the parse end; a reply that does not end exactly is dropped
--   (logged), never shown as garbage.
handleDirPeopleReply :: UdpConfig -> ByteString -> IO ()
handleDirPeopleReply cfg payload =
  case PeopleProtocol.decodePeopleReply payload of
    Left message -> putStrLn ("[PEOPLE] DROPPED: " ++ PeopleText.unpack message)
    Right reply
      | PeopleProtocol.prAgentID reply /= ucAgentId cfg ->
          putStrLn "[PEOPLE] DROPPED: reply belongs to another agent"
      | otherwise -> do
          cb <- readIORef (ucOnDirPeopleReply cfg)
          cb (PeopleProtocol.prQueryID reply) (PeopleProtocol.prPeople reply)

-- Places Search: DirFindQuery (with DFQ_DWELL_SORT) / DirPlacesReply
-- ===================================================================

-- | Send DirFindQuery (Low #31) for places search.
-- Uses DFQ_DWELL_SORT flag. queryText is the place name to search for.
sendDirFindPlaces :: UdpConfig -> LLUUID -> String -> Word32 -> Int -> IO ()
sendDirFindPlaces cfg queryId searchText queryFlags pageStart = do
  seq_ <- nextSeq cfg
  let queryBytes = utf8Bytes searchText ++ [0] :: [Word8]
      queryLen = length queryBytes
      simNameBytes = [0] :: [Word8]  -- empty SimName (Var1: 1-byte len + no data)
      packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x21]  -- Low #33: DirPlacesQuery
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- QueryData:
        , uuidBytes queryId
        , [fromIntegral queryLen]  -- Var1 length
        , queryBytes
        , packU32LE queryFlags
        , [0xFF]                   -- Category: S8 = -1 (Any)
        , [0]                      -- SimName: Var1 len=0 (empty, search all regions)
        , packS32LE (fromIntegral pageStart)
        ]
  sendCounted cfg packet
  putStrLn $ "[PLACES] Sent DirPlacesQuery: " ++ maskFreeText searchText ++ " flags=" ++ show queryFlags

-- | Handle DirPlacesReply (Low #35).
-- AgentData: AgentID (16)
-- QueryData: QueryID (16)
-- QueryReplies (variable): ParcelID(16), Name(Var1), ForSale(BOOL=1), Auction(BOOL=1), Dwell(F32=4)
-- StatusData: Status (U32=4)
handleDirPlacesReply :: UdpConfig -> ByteString -> IO ()
handleDirPlacesReply cfg payload = do
  let len = BS.length payload
  -- Layout: AgentID(16) + QueryID(16) + StatusData{Status U32}(4) + blockCount(1) + results
  -- Layout: AgentData Single(16) + QueryData Variable(1 count + 16×N) + QueryReplies Variable(1 count + entries)
  -- With QueryData count=1: AgentID(16) + qdCount(1) + QueryID(16) = 33, then qrCount(1) at 33, data at 34
  let qdCount = if len > 16 then fromIntegral (BS.index payload 16) :: Int else 0
      qrOff = 17 + qdCount * 16  -- skip over variable QueryData block
  if len < qrOff + 1
    then putStrLn "[PLACES] DirPlacesReply too short"
    else do
      let blockCount = fromIntegral (BS.index payload qrOff) :: Int
          dataOff = qrOff + 1
          parseResults off 0 acc = (reverse acc, off)
          parseResults off n acc
            | off + 16 + 1 > len = (reverse acc, off)
            | otherwise =
              let parcelIdStr = uuidToString (uuidFromBytes16 (BS.take 16 (BS.drop off payload)))
                  (name, off2) = readVar1 payload (off + 16) len
              in if off2 + 1 + 1 + 4 > len then (reverse acc, off) else
                let forSale = BS.index payload off2 /= 0
                    auction = BS.index payload (off2 + 1) /= 0
                    dwell   = getF32LE payload (off2 + 2)
                    nextOff = off2 + 2 + 4
                    result = (parcelIdStr, name, forSale, auction, dwell)
                in parseResults nextOff (n - 1) (result : acc)
          (results, _endOff) = parseResults dataOff blockCount []
      putStrLn $ "[PLACES] DirPlacesReply: " ++ show (length results) ++ " results (blockCount=" ++ show blockCount ++ ")"
      cb <- readIORef (ucOnDirPlacesReply cfg)
      cb results

-- | Read a Variable-1 string (1-byte length prefix) from ByteString.
readVar1 :: ByteString -> Int -> Int -> (String, Int)
readVar1 bs off maxLen
  | off >= maxLen = ("", off)
  | otherwise =
    let sLen = fromIntegral (BS.index bs off) :: Int
        sOff = off + 1
        s = if sOff + sLen <= maxLen
            then decodeVar (BS.take sLen (BS.drop sOff bs))
            else ""
    in (s, sOff + sLen)

-- | Read a Variable-2 string (2-byte LE length prefix) from ByteString.
readVar2 :: ByteString -> Int -> Int -> (String, Int)
readVar2 bs off maxLen
  | off + 2 > maxLen = ("", off)
  | otherwise =
    let sLen = fromIntegral (getU16LE bs off) :: Int
        sOff = off + 2
        s = if sOff + sLen <= maxLen
            then decodeVar (BS.take sLen (BS.drop sOff bs))
            else ""
    in (s, sOff + sLen)

-- | Decode a null-terminated UTF-8 ByteString to String.
decodeVar :: ByteString -> String
decodeVar raw =
  let trimmed = BS.takeWhile (/= 0) raw
  in T.unpack (TE.decodeUtf8With (\_ _ -> Just '?') trimmed)

-- | Construct UUID from 16 bytes (no version validation).
uuidFromBytes16 :: ByteString -> LLUUID
uuidFromBytes16 bs = LLUUID (BS.take 16 bs)

-- ============================================================
-- World Map: MapBlockRequest (Low #405) / MapBlockReply (Low #406)
-- ============================================================

-- | Send MapBlockRequest for a grid region range.
-- minX/maxX/minY/maxY are grid coordinates (not global meters).
sendMapBlockRequest :: UdpConfig -> Word16 -> Word16 -> Word16 -> Word16 -> IO ()
sendMapBlockRequest cfg minX maxX minY maxY = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x97]  -- Low #407: MapBlockRequest (audit fix: was 405 = MapLayerRequest)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , packU32LE 0   -- Flags (0 = normal request)
        , packU32LE 0   -- EstateID (0)
        , [0]           -- Godlike = False
        -- PositionData:
        , packU16LE minX
        , packU16LE maxX
        , packU16LE minY
        , packU16LE maxY
        ]
  sendCounted cfg packet

-- | Send MapNameRequest (Low #407) — search for a region by name on the grid.
-- The server responds with MapBlockReply for matching regions.
sendMapNameRequest :: UdpConfig -> String -> IO ()
sendMapNameRequest cfg name = do
  seq_ <- nextSeq cfg
  let nameBytes = utf8Bytes name ++ [0] :: [Word8]
      nameLen = min 255 (length nameBytes)
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x98]  -- Low #408: MapNameRequest (audit fix: was 407 = MapBlockRequest — the map "worked" via this collision)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , packU32LE 0   -- Flags (0)
        , packU32LE 0   -- EstateID (0)
        , [0]           -- Godlike = False
        -- NameData:
        , [fromIntegral nameLen]
        , take nameLen nameBytes
        ]
  sendCounted cfg packet
  putStrLn $ "[MAP] Sent MapNameRequest for " ++ maskFreeText name

-- ============================================================
-- World Map ITEMS: MapItemRequest (Low #410) / MapItemReply (Low #411)
-- ============================================================
--
-- WHY THIS EXISTS (2026-08-01): MapBlockReply carries an `Agents` U8 per
-- region, and 'handleMapBlockReply' parses it — but LL's own viewer reads
-- that byte and then throws it away (processMapBlockReply passes only
-- name/image/access/flags to insertRegion). The avatar counts the SL world
-- map actually renders come from MapItemReply with ItemType =
-- MAP_ITEM_AGENT_LOCATIONS. Treat MapBlockReply.Agents as legacy and
-- cross-check it against this; do not rank on it alone.

-- | MAP_ITEM_AGENT_LOCATIONS — per-agent-cluster locations. Each reply Data
-- block's `extra` field is the agent count at that cluster.
mapItemAgentLocations :: Word32
mapItemAgentLocations = 6

-- | MAP_ITEM_TELEHUB — useful as a liveness control: a region with a telehub
-- answers this even when it holds zero avatars, which distinguishes
-- "no agents here" from "the sim ignored our item request entirely".
mapItemTelehub :: Word32
mapItemTelehub = 1

-- | Region handle from map grid coordinates.
-- handle = (globalX << 32) | globalY, where global* are metres and each
-- region is 256m on a side. This is the value MapItemRequest wants, and it is
-- also exactly the handle 'sendTeleportToRegion' takes — so a map sweep
-- doubles as a teleport-target database.
regionHandleFromGrid :: Word16 -> Word16 -> Word64
regionHandleFromGrid gx gy =
  (fromIntegral gx * 256) `shiftL` 32 .|. (fromIntegral gy * 256)

-- | Send MapItemRequest (Low #410) for one item type in one region.
-- Passing regionHandle = 0 makes the sim fill in the agent's CURRENT region
-- (per the template's "filled in on sim" comment) — handy as a self-test that
-- the wiring works before sweeping remote handles.
sendMapItemRequest :: UdpConfig -> Word32 -> Word64 -> IO ()
sendMapItemRequest cfg itemType regionHandle = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x9A]  -- Low #410: MapItemRequest
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        , packU32LE 0   -- Flags (0)
        , packU32LE 0   -- EstateID (filled in on sim)
        , [0]           -- Godlike = False
        -- RequestData:
        , packU32LE itemType
        , packU64LE regionHandle
        ]
  sendCounted cfg packet

-- ============================================================
-- Region id -> region handle: RegionHandleRequest (Low #309) / RegionIDAndHandleReply (Low #310)
-- ============================================================
--
-- Landmarks r2 (lane-GUI 2026-12-17). The live grid's landmark asset names its region by
-- @region_id@ only (no @region_handle@ line); MapItemRequest wants the handle. The public
-- message_template.msg (sha8 14A49A24):
--   :6902 RegionHandleRequest    Low 309 NotTrusted Unencoded  RequestBlock Single { RegionID LLUUID }
--         (no AgentData block)
--   :6910 RegionIDAndHandleReply Low 310 Trusted Unencoded     ReplyBlock Single { RegionID LLUUID } { RegionHandle U64 }
-- The bodies below are what follows the 4-byte message number; U64 is little-endian on the wire.

-- | RegionHandleRequest's body: the region id (16 bytes).
encodeRegionHandleRequest :: LLUUID -> ByteString
encodeRegionHandleRequest rid = BS.pack (uuidBytes rid)

-- | The inverse of 'encodeRegionHandleRequest' (QC + gate). Bytes past the block are ignored.
decodeRegionHandleRequest :: ByteString -> Maybe LLUUID
decodeRegionHandleRequest body
  | BS.length body >= 16 = let !rid = LLUUID (BS.copy (BS.take 16 body)) in Just rid
  | otherwise            = Nothing

-- | RegionIDAndHandleReply's body: region id (16), then the handle (U64 little-endian, 8) = 24 bytes.
encodeRegionIDAndHandleReply :: LLUUID -> Word64 -> ByteString
encodeRegionIDAndHandleReply rid h = BS.pack (uuidBytes rid ++ packU64LE h)

-- | Decode RegionIDAndHandleReply's body. Shorter than 24 bytes = Nothing; bytes past the block are
-- ignored. The id is copied out of the packet buffer and both fields are forced.
decodeRegionIDAndHandleReply :: ByteString -> Maybe (LLUUID, Word64)
decodeRegionIDAndHandleReply body
  | BS.length body >= 24 =
      let !rid = LLUUID (BS.copy (BS.take 16 body))
          !h   = getU64LE body 16
      in Just (rid, h)
  | otherwise = Nothing

-- | The whole RegionHandleRequest packet: reliable, the given sequence number, no extra header.
regionHandleRequestPacket :: Word32 -> LLUUID -> ByteString
regionHandleRequestPacket seq_ rid = BS.append
  (BS.pack (concat [ [LL_RELIABLE_FLAG], packU32BE seq_, [0], [0xFF, 0xFF, 0x01, 0x35] ]))  -- Low #309
  (encodeRegionHandleRequest rid)

-- | Send RegionHandleRequest (Low #309): the sim answers with RegionIDAndHandleReply (Low #310),
-- delivered to 'ucOnRegionIDAndHandleReply'.
sendRegionHandleRequest :: UdpConfig -> LLUUID -> IO ()
sendRegionHandleRequest cfg rid = do
  seq_ <- nextSeq cfg
  sendCounted cfg (regionHandleRequestPacket seq_ rid)

-- | Handle RegionIDAndHandleReply (Low #310).
handleRegionIDAndHandleReply :: UdpConfig -> ByteString -> IO ()
handleRegionIDAndHandleReply cfg payload =
  case decodeRegionIDAndHandleReply payload of
    Nothing -> putStrLn $ "[Landmarks] short RegionIDAndHandleReply dropped (" ++ show (BS.length payload) ++ " bytes)"
    Just (rid, h) -> do
      cb <- readIORef (ucOnRegionIDAndHandleReply cfg)
      cb rid h

-- ============================================================
-- [ASSETUP] Asset upload: the bytes and the state machine are Viewer.Avatar.AssetUpload (pure).
-- ============================================================

-- | What 'AU.runUpload' needs from this circuit. A packet goes to the region we are in when it is sent
-- ('sendCounted' reads the socket that a teleport swaps). A packet sent again keeps its old number, so
-- it does not go through 'nextSeq'.
assetUploadLink :: UdpConfig -> AU.UploadLink
assetUploadLink cfg = AU.UploadLink
  { AU.ulNextSeq = nextSeq cfg
  , AU.ulSend    = sendCounted cfg
  , AU.ulNow     = getMonotonicTime
  , AU.ulListen  = writeIORef (ucOnAssetUpload cfg)
  }

-- | One of the server's four upload messages: decode it and hand it to whoever is registered (nobody =
-- ignored). The event is forced here, on the receive thread, and holds no part of the packet buffer.
handleAssetUpload :: UdpConfig -> (ByteString -> Maybe AU.UploadEvent) -> ByteString -> IO ()
handleAssetUpload cfg decode payload = case decode payload of
  Nothing -> putStrLn $ "[ASSETUP] message of a wrong length dropped (" ++ show (BS.length payload) ++ " bytes)"
  Just !ev -> do
    cb <- readIORef (ucOnAssetUpload cfg)
    cb ev

-- | Handle MapItemReply (Low #411).
-- AgentData: AgentID(16) + Flags(U32,4)          = 20
-- RequestData: ItemType(U32,4)                   -> 24
-- Data block count (U8) at 24, blocks start at 25.
-- Each Data block: X(U32), Y(U32), ID(UUID,16), Extra(S32), Extra2(S32),
--                  Name(Variable1)
handleMapItemReply :: UdpConfig -> ByteString -> IO ()
handleMapItemReply cfg payload = do
  let maxLen = BS.length payload
  when (maxLen >= 25) $ do
    let itemType = getU32LE payload 20
        blockStart = 25
        -- Fixed part of a block is 4+4+16+4+4 = 32 bytes, then a Variable1
        -- name. Mirror handleMapBlockReply's R2-03 discipline: verify the
        -- WHOLE block (including the variable name) fits before indexing, so
        -- a truncated tail can never produce out-of-bounds thunks that escape
        -- lazily into a consumer on another thread.
        parseBlocks off acc
          | off + 33 > maxLen = reverse acc   -- 32 fixed + >=1 name length byte
          | otherwise =
            let gx     = getU32LE payload off
                gy     = getU32LE payload (off + 4)
                iid    = uuidFromBytes16 (BS.take 16 (BS.drop (off + 8) payload))
                extra  = getS32LE payload (off + 24)
                extra2 = getS32LE payload (off + 28)
                (nm, nmEnd) = readVar1 payload (off + 32) maxLen
            in if nmEnd > maxLen
               then reverse acc
               else parseBlocks nmEnd ((gx, gy, iid, extra, extra2, nm) : acc)
        results = parseBlocks blockStart []
    cb <- readIORef (ucOnMapItemReply cfg)
    cb itemType results

-- | Handle MapBlockReply (Low #406).
-- Data blocks: X(U16), Y(U16), Name(Variable1), Access(U8), RegionFlags(U32),
-- WaterHeight(U8), Agents(U8), MapImageID(UUID)
-- | Handle GroupMembersReply (Low #367).
-- AgentData: AgentID (16 bytes)
-- GroupData: GroupID (16), RequestID (16), MemberCount (S32)
-- MemberData[] (variable count): AgentID(16), Contribution(S32), OnlineStatus(var1),
--   AgentPowers(U64), Title(var1), IsOwner(BOOL=1byte)
handleGroupMembersReply :: UdpConfig -> ByteString -> IO ()
handleGroupMembersReply cfg payload = do
  let maxLen = BS.length payload
  when (maxLen >= 52) $ do  -- 16 (agent) + 16 (groupId) + 16 (requestId) + 4 (memberCount) = 52
    case uuidFromBytes (BS.take 16 (BS.drop 16 payload)) of
      Nothing -> pure ()
      Just groupId -> do
        let memberCount = fromIntegral (getS32LE payload 48) :: Int
            -- MemberData: the block count (U8) at offset 52, the blocks from 53
            parseMembers off acc
              | off + 16 > maxLen = reverse acc
              | otherwise =
                case uuidFromBytes (BS.take 16 (BS.drop off payload)) of
                  Nothing -> reverse acc
                  Just agentId ->
                    let -- contribution = getS32LE payload (off + 16)
                        (onlineStr, endOnline) = readVar1 payload (off + 20) maxLen
                        -- agentPowers = 8 bytes at endOnline
                        (title, endTitle) = readVar1 payload (endOnline + 8) maxLen
                        isOwner = if endTitle < maxLen then BS.index payload endTitle /= 0 else False
                        nextOff = endTitle + 1
                        online = onlineStr == "Online"
                        member = (agentId, title, online, isOwner)
                    in parseMembers nextOff (member : acc)
            -- An empty answer comes as one block with a null id, not as no block.
            members = filter (\(agentId, _, _, _) -> agentId /= nullUUID) (parseMembers 53 [])
        putStrLn $ "[UDP] GroupMembersReply: " ++ show (length members) ++ "/" ++ show memberCount ++ " members for " ++ maskGroupId (uuidToString groupId)
        hFlush stdout
        cb <- readIORef (ucOnGroupMembersReply cfg)
        cb groupId memberCount members

-- | Handle AgentGroupDataUpdate (Low #389) — the agent's authoritative group
-- list over UDP. Modern SL sims deliver this over the event queue instead
-- (see @EventQueue.handleAgentGroupDataUpdate@); OpenSim and older sims send
-- the UDP form, so both transports feed the same wiring.
--
-- Template blocks:
--   AgentData (Single):   AgentID(16)
--   GroupData (Variable): count(U8), then per block
--       GroupID(16) GroupPowers(U64:8) AcceptNotices(BOOL:1)
--       GroupInsigniaID(16) Contribution(S32:4) GroupName(Variable1)
--   (A trailing NewGroupData block exists in newer templates; ignored here.)
--
-- ⚠ The whole point of this message is that it REPLACES the group list, so a
-- mis-parse would blank the Groups panel. Three guards, all structural:
-- the AgentID must be OUR agent, every one of the @count@ blocks must fit
-- inside the payload, and every group name must be non-empty. Any failure
-- drops the message instead of applying a partial list.
handleAgentGroupDataUpdate :: UdpConfig -> ByteString -> IO ()
handleAgentGroupDataUpdate cfg payload = do
  let maxLen = BS.length payload
  when (maxLen >= 17) $
    case uuidFromBytes (BS.take 16 payload) of
      Just agentId | agentId == ucAgentId cfg -> do
        let count = fromIntegral (BS.index payload 16) :: Int
            -- 16 GroupID + 8 GroupPowers + 1 AcceptNotices
            -- + 16 GroupInsigniaID + 4 Contribution = 45 fixed bytes
            fixedLen = 45
            parseGroups 0 _   acc = Just (reverse acc)
            parseGroups n off acc
              | off + fixedLen >= maxLen = Nothing   -- no room for the name len byte either
              | otherwise =
                case uuidFromBytes (BS.take 16 (BS.drop off payload)) of
                  Nothing -> Nothing
                  Just gid ->
                    let (gname, endName) = readVar1 payload (off + fixedLen) maxLen
                    in if null gname || endName > maxLen
                         then Nothing
                         else parseGroups (n - 1 :: Int) endName
                                          ((uuidToString gid, gname) : acc)
        case parseGroups count 17 [] of
          Nothing -> do
            putStrLn $ "[Groups] AgentGroupDataUpdate: malformed payload ("
                    ++ show count ++ " claimed, " ++ show maxLen ++ " bytes) — ignored"
            hFlush stdout
          Just groups -> do
            cb <- readIORef (ucOnAgentGroupDataUpdate cfg)
            cb groups
      _ -> pure ()   -- not addressed to us: not our group list

-- | RLV B2: AgentDataUpdate (Low #387, template sha8 1D133208 line 8473). AgentData Single:
-- AgentID(16), FirstName(var1), LastName(var1), GroupTitle(var1), ActiveGroupID(16),
-- GroupPowers(8), GroupName(var1). Only the active group is used: 'rlvSetActiveGroup'
-- (the @getgroup reply). PIN class: PIN_SOLE_FORCER(udp-agentdata), UDP receive thread only.
handleAgentDataUpdate :: UdpConfig -> ByteString -> IO ()
handleAgentDataUpdate cfg payload =
  case parseAgentDataUpdate payload of
    Just (aid, gid, gname) | aid == ucAgentId cfg -> do
      rlvSetActiveGroup (isNull gid) (T.dropWhileEnd (== '\0') (T.pack gname))   -- SL strings carry a trailing NUL
      putStrLn $ "[RLV] AgentDataUpdate: active group "
              ++ (if isNull gid then "none" else maskGroupId (uuidToString gid) ++ " " ++ maskGroupName (takeWhile (/= '\0') gname))
      hFlush stdout
    Just _  -> pure ()   -- not about us
    Nothing -> putStrLn ("[RLV] AgentDataUpdate: malformed (" ++ show (BS.length payload) ++ " bytes)")
                 >> hFlush stdout

-- | The AgentDataUpdate fields RLV reads: (AgentID, ActiveGroupID, GroupName). Pure; Nothing
-- when the body is shorter than its fields say.
parseAgentDataUpdate :: ByteString -> Maybe (LLUUID, LLUUID, String)
parseAgentDataUpdate payload = do
  let maxLen = BS.length payload
  if maxLen < 16 + 3 + 16 + 8 + 1 then Nothing else do
    aid <- uuidFromBytes (BS.take 16 payload)
    let (_first, o1) = readVar1 payload 16 maxLen
        (_last,  o2) = readVar1 payload o1 maxLen
        (_title, o3) = readVar1 payload o2 maxLen
    if o3 + 16 + 8 + 1 > maxLen then Nothing else do
      gid <- uuidFromBytes (BS.take 16 (BS.drop o3 payload))
      let (gname, o4) = readVar1 payload (o3 + 24) maxLen
      if o4 > maxLen then Nothing else Just (aid, gid, gname)

-- | RLV B2: send AgentDataUpdateRequest (Low #386 = 0x0182, NotTrusted Unencoded; template
-- line 8459): AgentID, SessionID. The reply is AgentDataUpdate ('handleAgentDataUpdate').
sendAgentDataUpdateRequest :: UdpConfig -> IO ()
sendAgentDataUpdateRequest cfg = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x82]  -- Low #386: AgentDataUpdateRequest
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        ]
  sendCounted cfg packet

-- | Handle ScriptQuestion (Low #345 = 0x0159).
-- Data: TaskID(16), ItemID(16), ObjectName(Var1), ObjectOwner(Var1), Questions(S32:4)
handleScriptQuestion :: UdpConfig -> ByteString -> IO ()
handleScriptQuestion cfg payload = do
  let len = BS.length payload
  when (len >= 32) $ do
    case (uuidFromBytes (BS.take 16 payload), uuidFromBytes (BS.take 16 (BS.drop 16 payload))) of
      (Just taskId, Just itemId) -> do
        let (objName, off2) = readVar1 payload 32 len
            (ownerName, off3) = readVar1 payload off2 len
            questions = if off3 + 4 <= len then getS32LE payload off3 else 0
        putStrLn $ "[UDP] ScriptQuestion: " ++ objName ++ " asks permissions " ++ show questions
        hFlush stdout
        cb <- readIORef (ucOnScriptQuestion cfg)
        cb taskId itemId objName ownerName questions
      _ -> pure ()

-- | Handle DirGroupsReply (Low #36).
-- AgentData: AgentID (16)
-- QueryData: QueryID (16)
-- QueryReplies[]: GroupID(16), GroupName(Var1), Members(S32:4), SearchOrder(F32:4)
handleDirGroupsReply :: UdpConfig -> ByteString -> IO ()
handleDirGroupsReply cfg payload = do
  let len = BS.length payload
  if len < 33  -- 16 AgentID + 16 QueryID + 1 block count
    then putStrLn "[GROUPS] DirGroupsReply too short"
    else do
      let blockCount = fromIntegral (BS.index payload 32) :: Int
          parseResults off 0 acc = (reverse acc, off)
          parseResults off n acc
            | off + 16 + 1 > len = (reverse acc, off)
            | otherwise =
              let groupIdStr = uuidToString (uuidFromBytes16 (BS.take 16 (BS.drop off payload)))
                  (name, off2) = readVar1 payload (off + 16) len
              in if off2 + 8 > len then (reverse acc, off) else
                let members = fromIntegral (getS32LE payload off2) :: Int
                    searchOrder = getF32LE payload (off2 + 4)
                    nextOff = off2 + 8
                    result = (groupIdStr, name, members, searchOrder)
                in parseResults nextOff (n - 1) (result : acc)
          (blocks, _endOff) = parseResults 33 blockCount []
          -- An empty answer comes as one block with a null id, not as no block.
          results = filter (\(gid, _, _, _) -> gid /= uuidToString nullUUID) blocks
      putStrLn $ "[GROUPS] DirGroupsReply: " ++ show (length results) ++ " results"
      hFlush stdout
      cb <- readIORef (ucOnDirGroupsReply cfg)
      cb results

-- | Handle GroupProfileReply (Low #352).
-- AgentData: AgentID(16)
-- GroupData: GroupID(16), Name(Var1), Charter(Var2), ShowInList(1),
--   MemberTitle(Var1), PowersMask(U64:8), InsigniaID(16), FounderID(16),
--   MembershipFee(S32:4), OpenEnrollment(1), Money(S32:4),
--   GroupMembershipCount(S32:4), GroupRolesCount(S32:4)
handleGroupProfileReply :: UdpConfig -> ByteString -> IO ()
handleGroupProfileReply cfg payload = do
  let maxLen = BS.length payload
  when (maxLen >= 32) $ do
    case uuidFromBytes (BS.take 16 (BS.drop 16 payload)) of  -- skip AgentID(16)
      Nothing -> pure ()
      Just groupId -> do
        let (name, afterName) = readVar1 payload 32 maxLen
            (charter, afterCharter) = readVar2 payload afterName maxLen
            showInList = if afterCharter < maxLen then BS.index payload afterCharter /= 0 else False
            -- skip MemberTitle (var1), PowersMask (8), InsigniaID (16)
            (_memberTitle, afterTitle) = readVar1 payload (afterCharter + 1) maxLen
            afterPowers = afterTitle + 8   -- skip U64 PowersMask
            afterInsignia = afterPowers + 16  -- skip InsigniaID UUID
            -- FounderID (16)
            founderId = case uuidFromBytes (BS.take 16 (BS.drop afterInsignia payload)) of
                          Just fid -> fid
                          Nothing  -> nullUUID
            afterFounder = afterInsignia + 16
            -- MembershipFee (S32), OpenEnrollment (1), Money (S32), MemberCount (S32), RoleCount (S32)
            membershipFee = if afterFounder + 4 <= maxLen then fromIntegral (getS32LE payload afterFounder) else 0
            openEnroll = if afterFounder + 5 <= maxLen then BS.index payload (afterFounder + 4) /= 0 else False
            money = if afterFounder + 9 <= maxLen then fromIntegral (getS32LE payload (afterFounder + 5)) else 0
            memberCount = if afterFounder + 13 <= maxLen then fromIntegral (getS32LE payload (afterFounder + 9)) else 0
            roleCount = if afterFounder + 17 <= maxLen then fromIntegral (getS32LE payload (afterFounder + 13)) else 0
        putStrLn $ "[UDP] GroupProfileReply: " ++ maskGroupName (takeWhile (/= '\0') name) ++ " (" ++ show memberCount ++ " members, " ++ show roleCount ++ " roles)"
        hFlush stdout
        cb <- readIORef (ucOnGroupProfileReply cfg)
        cb groupId name charter showInList founderId membershipFee openEnroll money memberCount roleCount

-- | Handle GroupRoleDataReply (Low #371).
-- AgentData: AgentID(16)
-- GroupData: GroupID(16), RequestID(16), RoleCount(S32:4)
-- RoleData[] (variable): RoleID(16), Name(Var1), Title(Var1), Description(Var1), Powers(U64:8), Members(U32:4)
handleGroupRoleDataReply :: UdpConfig -> ByteString -> IO ()
handleGroupRoleDataReply cfg payload = do
  let maxLen = BS.length payload
  when (maxLen >= 52) $ do
    case uuidFromBytes (BS.take 16 (BS.drop 16 payload)) of  -- skip AgentID(16)
      Nothing -> pure ()
      Just groupId -> do
        -- RoleData: the block count (U8) at offset 52, the blocks from 53
        let parseRoles off acc
              | off + 16 > maxLen = reverse acc
              | otherwise =
                let roleId = case uuidFromBytes (BS.take 16 (BS.drop off payload)) of
                               Just rid -> uuidToString rid
                               Nothing  -> ""
                    (name, afterName) = readVar1 payload (off + 16) maxLen
                    (title, afterTitle) = readVar1 payload afterName maxLen
                    (desc, afterDesc) = readVar1 payload afterTitle maxLen
                    -- Powers U64 (8 bytes) + Members U32 (4 bytes)
                    memberCount = if afterDesc + 12 <= maxLen
                                  then fromIntegral (getU32LE payload (afterDesc + 8))
                                  else 0
                    nextOff = afterDesc + 12
                in parseRoles nextOff ((roleId, name, title, desc, memberCount) : acc)
            -- An empty answer comes as one blank block. The null id alone is not blank: it is the Everyone role.
            blank (roleId, name, title, desc, _) =
              roleId == uuidToString nullUUID && all (all (== '\0')) [name, title, desc]
            roles = filter (not . blank) (parseRoles 53 [])
        putStrLn $ "[UDP] GroupRoleDataReply: " ++ show (length roles) ++ " roles"
        hFlush stdout
        cb <- readIORef (ucOnGroupRoleDataReply cfg)
        cb groupId roles

-- | Send GroupRoleDataRequest (Low #370 = 0xFFFF0172).
sendGroupRoleDataRequest :: UdpConfig -> LLUUID -> IO ()
sendGroupRoleDataRequest cfg groupId = do
  seq_ <- nextSeq cfg
  reqId <- nextSeq cfg  -- reuse seq counter for request ID
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x73]  -- Low #371: GroupRoleDataRequest (audit fix: was 370 = SetGroupAcceptNotices)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- GroupData:
        , uuidBytes groupId                   -- GroupID
        , uuidBytes nullUUID                  -- RequestID (can be null)
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent GroupRoleDataRequest for " ++ maskGroupId (uuidToString groupId)

-- | Handle GroupTitlesReply (Low #375).
-- AgentData: AgentID(16), GroupID(16), RequestID(16)
-- GroupData[] (variable): Title(Var1), RoleID(16), Selected(BOOL:1)
handleGroupTitlesReply :: UdpConfig -> ByteString -> IO ()
handleGroupTitlesReply cfg payload = do
  let maxLen = BS.length payload
  when (maxLen >= 48) $ do
    -- AgentID(16) + GroupID(16) + RequestID(16) = 48 bytes header, then the block count (U8)
    case uuidFromBytes (BS.take 16 (BS.drop 16 payload)) of
      Nothing -> pure ()
      Just groupId -> do
        let parseTitles off acc
              | off >= maxLen = reverse acc
              | otherwise =
                let (title, afterTitle) = readVar1 payload off maxLen
                    roleId = if afterTitle + 16 <= maxLen
                             then case uuidFromBytes (BS.take 16 (BS.drop afterTitle payload)) of
                                    Just rid -> uuidToString rid
                                    Nothing  -> ""
                             else ""
                    selected = if afterTitle + 17 <= maxLen
                               then BS.index payload (afterTitle + 16) /= 0
                               else False
                    nextOff = afterTitle + 17
                in parseTitles nextOff ((roleId, title, selected) : acc)
            titles = parseTitles 49 []
        putStrLn $ "[UDP] GroupTitlesReply: " ++ show (length titles) ++ " titles"
        hFlush stdout
        cb <- readIORef (ucOnGroupTitlesReply cfg)
        cb groupId titles

-- | Send GroupTitlesRequest (Low #374 = 0xFFFF0176).
sendGroupTitlesRequest :: UdpConfig -> LLUUID -> IO ()
sendGroupTitlesRequest cfg groupId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x77]  -- Low #375: GroupTitlesRequest (audit fix: was 374 = GroupRoleMembersReply)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- GroupData:
        , uuidBytes groupId                   -- GroupID
        , uuidBytes nullUUID                  -- RequestID
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent GroupTitlesRequest for " ++ maskGroupId (uuidToString groupId)

-- | Send GroupTitleUpdate (Low #376 = 0xFFFF0178).
-- Sets the active group title (by role UUID).
sendGroupTitleUpdate :: UdpConfig -> LLUUID -> LLUUID -> IO ()
sendGroupTitleUpdate cfg groupId roleId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x01, 0x79]  -- Low #377: GroupTitleUpdate (audit fix: was 376 = GroupTitlesReply)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- AgentData (cont):
        , uuidBytes groupId                   -- GroupID
        , uuidBytes roleId                    -- TitleRoleID
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent GroupTitleUpdate"

-- | Send GroupNoticesListRequest (Low #58 = 0xFFFF003A).
sendGroupNoticesListRequest :: UdpConfig -> LLUUID -> IO ()
sendGroupNoticesListRequest cfg groupId = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0x3A]  -- Low #58: GroupNoticesListRequest
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- Data:
        , uuidBytes groupId
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent GroupNoticesListRequest for " ++ maskGroupId (uuidToString groupId)

-- | Send GroupNoticeRequest (Low #60 = 0xFFFF003C) for one notice's text; the answer is an
-- ImprovedInstantMessage, dialog 37 (MessageWiring). Bytes from the pure, QC'd builder.
sendGroupNoticeRequest :: UdpConfig -> LLUUID -> IO ()
sendGroupNoticeRequest cfg noticeId = do
  seq_ <- nextSeq cfg
  sendCounted cfg $ GNB.groupNoticeRequestBytes seq_
    (BS.pack (uuidBytes (ucAgentId cfg))) (BS.pack (uuidBytes (ucSessionId cfg))) (BS.pack (uuidBytes noticeId))
  putStrLn $ "[UDP] Sent GroupNoticeRequest for " ++ take 8 (uuidToString noticeId)

-- | Handle GroupNoticesListReply (Low #59 = 0x3B).
-- AgentData: AgentID(16), GroupID(16)
-- Data[] (variable): NoticeID(16), Timestamp(U32), FromName(Var2), Subject(Var2), HasAttachment(BOOL:1), AssetType(U8)
handleGroupNoticesListReply :: UdpConfig -> ByteString -> IO ()
handleGroupNoticesListReply cfg payload = do
  let maxLen = BS.length payload
  when (maxLen >= 32) $ do
    let mGroupId = uuidFromBytes (BS.take 16 (BS.drop 16 payload))  -- skip AgentID(16)
        dataStart = 33  -- after AgentID(16) + GroupID(16) + the block count (U8)
        parseNotices off acc
          | off + 22 > maxLen = reverse acc
          | otherwise =
            let mNoticeId = uuidFromBytes (BS.take 16 (BS.drop off payload))
                timestamp = getU32LE payload (off + 16)
                (fromName, nameEnd) = readVar2 payload (off + 20) maxLen
                (subject, subjEnd) = readVar2 payload nameEnd maxLen
                hasAttach = if subjEnd < maxLen then BS.index payload subjEnd /= 0 else False
                assetType = if subjEnd + 1 < maxLen then BS.index payload (subjEnd + 1) else 0
                nextOff = subjEnd + 2
            in case mNoticeId of
                Just nid -> parseNotices nextOff ((nid, timestamp, fromName, subject, hasAttach, assetType) : acc)
                Nothing  -> reverse acc  -- malformed, stop
        notices = parseNotices dataStart []
    case mGroupId of
      Just gid -> do
        putStrLn $ "[UDP] GroupNoticesListReply: " ++ show (length notices) ++ " notices"
        hFlush stdout
        cb <- readIORef (ucOnGroupNoticesListReply cfg)
        cb gid notices
      Nothing -> pure ()

handleMapBlockReply :: UdpConfig -> ByteString -> IO ()
handleMapBlockReply cfg payload = do
  let maxLen = BS.length payload
  when (maxLen >= 21) $ do
    -- Skip AgentData block (16 bytes agentID + 4 bytes flags) + 1 byte block count
    let blockStart = 21
        -- Count remaining blocks: each is at least 2+2+1+1+4+1+1+16 = 28 bytes + name
        parseBlocks off acc
          | off + 28 > maxLen = reverse acc
          | otherwise =
            let gx = getU16LE payload off
                gy = getU16LE payload (off + 2)
                (name, nameEnd) = readVar1 payload (off + 4) maxLen
            -- R2-03: the off+28 guard reserves only a minimum, but readVar1
            -- extends nameEnd by the variable name length; the access/rflags/
            -- water/agents reads (nameEnd..+6) plus the 16-byte MapImageID then
            -- overrun on a long region name (SL names routinely >16 chars),
            -- producing OOB BS.index thunks that escape lazily into
            -- MapRegionInfo's strict fields and crash the RENDER thread when the
            -- World Map panel renders. Terminate if the block tail doesn't fit.
            in if nameEnd + 7 + 16 > maxLen || null name || name == "\NUL"
               then reverse acc  -- truncated tail or sentinel block = end
               else
                 let access = BS.index payload nameEnd
                     rflags = getU32LE payload (nameEnd + 1)
                     _water = BS.index payload (nameEnd + 5)
                     agents = BS.index payload (nameEnd + 6)
                     -- Skip MapImageID (16 bytes) after agents byte
                     nextOff = nameEnd + 7 + 16
                     result = (gx, gy, name, access, rflags, agents)
                 in parseBlocks nextOff (result : acc)
        results = parseBlocks blockStart []
        -- Filter out (0,0) sentinel/alias entries — not valid region locations
        filtered = [r | r@(gx, gy, _, _, _, _) <- results, gx /= 0 || gy /= 0]
    putStrLn $ "[MAP] MapBlockReply: " ++ show (length filtered) ++ " regions"
    cb <- readIORef (ucOnMapBlockReply cfg)
    cb filtered

-- | Handle UpdateCreateInventoryItem (Low #267).
-- Sent by server when items are created or given to us. The block parse is pure, below.
handleUpdateCreateInventoryItem :: UdpConfig -> ByteString -> IO ()
handleUpdateCreateInventoryItem cfg payload = do
  let items = parseUpdateCreateInventoryItem payload
  putStrLn $ "[INV] UpdateCreateInventoryItem: " ++ show (length items) ++ " items"
  cb <- readIORef (ucOnInventoryUpdate cfg)
  mapM_ (\(iid, fid, name, at, aid, desc, created, _, flags) ->
    cb iid fid name at aid desc created flags) items
  -- Landmarks S3: a reply to one of OUR landmark creates, matched by CallbackID (once per create).
  mapM_ (\(iid, _, _, _, _, _, _, cbId, _) -> do
    ours <- landmarkCreateReplied cbId
    when ours $ putStrLn ("[Landmarks] created cb=" ++ show cbId ++ " id8=" ++ take 8 (uuidToString iid))
                  >> hFlush stdout) items

-- | The UpdateCreateInventoryItem (Low #267) blocks, pure (the m31 gate feeds it a body built from
-- the public message template, sha8 1D133208 lines 6021-6054). Per block:
-- (ItemID, FolderID, Name, Type, AssetID, Description, CreationDate, CallbackID, Flags).
-- AgentData: AgentID(16) + SimApproved(1) + TransactionID(16) = 33 bytes.
-- InventoryData is Variable: its count byte is at 33 and the first block starts at 34. (Before
-- 2026-11-23 the parse started at 33, one byte early: every field came out shifted by one byte.)
-- Per InventoryData block:
--   ItemID(16), FolderID(16), CallbackID(4), CreatorID(16), OwnerID(16),
--   GroupID(16), BaseMask(4), OwnerMask(4), GroupMask(4), EveryoneMask(4),
--   NextOwnerMask(4), GroupOwned(1), AssetID(16), Type(1), InvType(1),
--   Flags(4), SaleType(1), SalePrice(4), Name(var1), Description(var1),
--   CreationDate(4), CRC(4)
parseUpdateCreateInventoryItem :: ByteString -> [(LLUUID, LLUUID, String, Int, LLUUID, String, Int, Word32, Int)]
parseUpdateCreateInventoryItem payload
  | maxLen < 34 = []
  | otherwise = take nBlocks (parseItems 34)  -- at most the count byte's number of blocks
  where
    maxLen = BS.length payload
    nBlocks = fromIntegral (BS.index payload 33) :: Int
    parseItems off
      | off + 143 > maxLen = []  -- minimum block size before var fields
      | otherwise =
        let itemId  = LLUUID (BS.take 16 (BS.drop off payload))
            folderId = LLUUID (BS.take 16 (BS.drop (off + 16) payload))
            cbId = getU32LE payload (off + 32)  -- CallbackID (the reply to our own create carries ours)
            -- Skip callbackID(4) + creatorID(16) + ownerID(16) + groupID(16)
            -- + baseMask(4) + ownerMask(4) + groupMask(4) + everyoneMask(4)
            -- + nextOwnerMask(4) + groupOwned(1)
            assetOff = off + 32 + 4 + 16 + 16 + 16 + 4 + 4 + 4 + 4 + 4 + 1  -- = off+105
            assetId = LLUUID (BS.take 16 (BS.drop assetOff payload))
            assetType = fromIntegral (BS.index payload (assetOff + 16)) :: Int
            _invType = BS.index payload (assetOff + 17)
            flags = fromIntegral (getU32LE payload (assetOff + 18)) :: Int  -- RLV B2: wearable type / attach point
            -- Skip flags(4) + saleType(1) + salePrice(4)
            nameOff = assetOff + 18 + 4 + 1 + 4  -- = assetOff + 27
            (name, descOff) = readVar1 payload nameOff maxLen
            (desc, nextOff0) = readVar1 payload descOff maxLen
        -- R2-01: readVar1 returns the advanced offset (sOff+sLen) EVEN when
        -- it overruns maxLen, so nextOff0 can exceed the payload; the
        -- CreationDate/CRC getU32LE then BS.index OOB and — forced
        -- synchronously on the recv thread via the strict ieCreatedAt field —
        -- kills the recv loop (circuit dead). Stop parsing a truncated/
        -- overrun block instead of throwing.
        in if nextOff0 + 8 > maxLen
             then []
             else
               let createdAt = fromIntegral (getU32LE payload nextOff0) :: Int
                   _crc      = getU32LE payload (nextOff0 + 4)
                   nextOff   = nextOff0 + 8
               in (itemId, folderId, name, assetType, assetId, desc, createdAt, cbId, flags) : parseItems nextOff

-- | Handle BulkUpdateInventory over UDP (Low #281). The event-queue copy of this message is handled
-- in EventQueue.handleBulkUpdateInventory; the public pages do not say which path, if either, tells
-- a receiver about an accepted inventory offer, so both print a line. Parse: Viewer.InventoryBulk.
-- PIN class: PIN_SOLE_FORCER(udp-inventory). Runs on the UDP receive thread only, never on the frame
-- path. The folder-id strings are forced whole HERE (the length sum) before notifyInventoryDirty
-- hands them on: the same discipline as the event-queue path's `force` and as
-- MessageWiring.wireInventoryNames. "Stale" goes through the one function the event-queue path uses,
-- Viewer.InventoryDirty.notifyInventoryDirty (-> the preload worker's stale set,
-- InventoryHandler.startInventoryPreload); this handler writes no state of its own.
handleBulkUpdateInventoryUdp :: ByteString -> IO ()
handleBulkUpdateInventoryUdp payload = case parseBulkUpdateInventory payload of
  Nothing -> putStrLn ("[INV] BulkUpdateInventory(UDP): short packet, len=" ++ show (BS.length payload)) >> hFlush stdout
  Just bu -> do
    -- A parse that did not fit the packet marks NOTHING stale (its ids may be read from wrong offsets:
    -- the layout is the wiki page's and no live packet has been seen); the line then carries the
    -- packet's first bytes, so the layout can be corrected from our own data.
    let fids = if buComplete bu then bulkStaleFolders bu else []
        hexByte w = let hx = "0123456789abcdef" in [hx !! fromIntegral (w `div` 16), hx !! fromIntegral (w `mod` 16)]
    _ <- evaluate (sum (map length fids))
    putStrLn ("[INV] BulkUpdateInventory(UDP): tx=" ++ take 8 (uuidToString (buTransaction bu))
              ++ " folders=" ++ show (length (buFolders bu)) ++ " items=" ++ show (length (buItemFolders bu))
              ++ " itemFolders=" ++ drop 1 (concatMap ((',' :) . take 8 . uuidToString) (take 16 (buItemFolders bu)))
              ++ " stale=" ++ show (length fids)
              ++ (if buComplete bu then "" else " TRUNCATED len=" ++ show (BS.length payload)
                                                 ++ " hex=" ++ concatMap hexByte (BS.unpack (BS.take 54 (BS.drop 16 payload)))))
    hFlush stdout
    notifyInventoryDirty fids

-- | Send FreezeUser (Low #168 = 0x00A8; 281 is BulkUpdateInventory, handled above).
-- flags: 0 = unfreeze, 1 = freeze.
sendRealFreezeUser :: UdpConfig -> LLUUID -> Bool -> IO ()
sendRealFreezeUser cfg targetId doFreeze = do
  seq_ <- nextSeq cfg
  let packet = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , packU32BE seq_
        , [0]
        , [0xFF, 0xFF, 0x00, 0xA8]  -- Low #168: FreezeUser (audit fix: was 281 = BulkUpdateInventory)
        -- AgentData:
        , uuidBytes (ucAgentId cfg)
        , uuidBytes (ucSessionId cfg)
        -- Data:
        , uuidBytes targetId
        , [if doFreeze then 0x00 else 0x01]  -- Flags: 0=freeze, 1=unfreeze
        ]
  sendCounted cfg packet
  putStrLn $ "[UDP] Sent FreezeUser (" ++ (if doFreeze then "freeze" else "unfreeze")
          ++ ") for " ++ maskAvatarId (uuidToString targetId) ++ "..."
  hFlush stdout

-- | Send DeRezObject (Low 291), destination 9 = return to owner. [STEP-A]: the bytes come from
-- 'BP.reliableFrame' + 'BP.deRezReturnBody' with a fresh transaction id; Properties'
-- bp_returnBytesUnchanged holds them equal to this function's pre-STEP-A packet (a frozen copy
-- there), framing included, except TransactionID + PacketNumber (wire rows ROWS.txt 775153B2).
sendReturnObject :: UdpConfig -> Word32 -> IO ()
sendReturnObject cfg localId = do
  seq_ <- nextSeq cfg
  tx <- generateUUID
  sendCounted cfg $ BS.pack $
    BP.reliableFrame seq_ (BP.deRezReturnBody (ucAgentId cfg) (ucSessionId cfg) tx localId)
  putStrLn $ "[UDP] Sent DeRezObject (return) for local " ++ show localId
  hFlush stdout
