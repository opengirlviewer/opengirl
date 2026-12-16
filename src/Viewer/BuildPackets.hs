-- | Viewer.BuildPackets: the message bodies behind two build actions.
--
--   * Build Tools "Create Cube"           -> ObjectAdd     (a 0.3 m box, 2 m ahead of us)
--   * object menu "Attach to Skull (Add)" -> ObjectAttach  (one of OUR in-world objects)
--   * [STEP-A] object menu Take / Take Copy / Delete / Return -> DeRezObject; Drop -> ObjectDrop
--
-- Pure: no IO, no state. A body starts at the message number and runs to the last field; the
-- senders ('Viewer.UdpCircuit.sendCreateCube' / 'sendObjectAttach') put the packet header in
-- front (flags, sequence, extra byte). 'Viewer.Properties' checks both bodies byte by byte
-- against a layout written out separately there.
--
-- == Sources (clean room)
--
-- * Field order and types: the PUBLIC Second Life master message template,
--   github.com/secondlife/master-message-template message_template.msg (raw sha256
--   1d133208d8efd2b9761759eac9188e30c9853e381a6493e585f9e306343ae6f4, fetched 2026-12-06):
--   ObjectAdd = Medium 1 (:1828-1872), ObjectAttach = Low 112 (:2405-2418).
-- * The path / profile bytes (the template gives only their quanta): the inverse of our own
--   receive-side decoder, 'Viewer.Volume.dequantizeParams'.
-- * LLQuaternion on the wire = x, y, z as F32 (w dropped), as our AgentUpdate sender packs it.
-- * PCode 9 = a prim ('Viewer.Oracle'), material 3 = wood ('LLPrimitive.MaterialCodes').
module Viewer.BuildPackets
  ( objectAddBody
  , objectAttachBody
  , cubeVolumeParams
  , cubeTarget
  , cubeSide
  , cubeAhead
  , attachPointSkull
  , attachAddFlag
  , attachSkullAdd
    -- [STEP-A] DeRezObject (Take / Take Copy / Delete / Return) + ObjectDrop
  , reliableFrame
  , deRezObjectBody
  , deRezReturnBody
  , deRezReturn
  , deRezReturnPacketNumber
  , deRezPlaceholder
  , deRezTake
  , deRezTakeCopy
  , deRezTrash
  , deRezValuePending
  , DeRezAction(..)
  , deRezDestination
  , deRezPacketNumber
  , deRezMenuBody
  , objectDropBody
  , attachMenuFirstId
  , attachMenuPoints
  ) where

import Data.Bits ((.|.), shiftR)
import qualified Data.ByteString as BS
import Data.Word (Word8, Word32)
import GHC.Float (castFloatToWord32)

import LLCommon.UUID (LLUUID, uuidBytes, nullUUID)

-- | Edge length of the created cube, metres.
{-# INLINE cubeSide #-}
cubeSide :: Float
cubeSide = 0.3

-- | How far ahead of the avatar the cube is placed, metres.
{-# INLINE cubeAhead #-}
cubeAhead :: Float
cubeAhead = 2.0

-- | Attachment point 2 = Skull.
{-# INLINE attachPointSkull #-}
attachPointSkull :: Word8
attachPointSkull = 2

-- | The Add flag on an attachment point: keep what is already attached there. Without it the
-- attach REPLACES ("Wear") whatever sits on the point. The same flag our inventory Add sends.
{-# INLINE attachAddFlag #-}
attachAddFlag :: Word8
attachAddFlag = 0x80

-- | The point byte "Attach to Skull (Add)" sends.
{-# INLINE attachSkullAdd #-}
attachSkullAdd :: Word8
attachSkullAdd = attachPointSkull .|. attachAddFlag

-- | Where the cube goes: 'cubeAhead' metres along the body heading (radians about +Z, SL frame:
-- X east, Y north), at the avatar's own height.
{-# INLINE cubeTarget #-}
cubeTarget :: (Float, Float, Float) -> Float -> (Float, Float, Float)
cubeTarget (x, y, z) yaw = (x + cubeAhead * cos yaw, y + cubeAhead * sin yaw, z)

-- | The 23 path / profile bytes of a plain box: a LINE path, a SQUARE profile, nothing cut,
-- hollowed, twisted, sheared or tapered. Each value decodes, through
-- 'Viewer.Volume.dequantizeParams', to the unit default noted beside it.
{-# INLINE cubeVolumeParams #-}
cubeVolumeParams :: [Word8]
cubeVolumeParams =
  [ 0x10          -- PathCurve        U8   LINE (Volume.PATH_LINE)
  , 0x01          -- ProfileCurve     U8   SQUARE (Volume.PROFILE_SQUARE), no hole type
  , 0, 0          -- PathBegin        U16  0 -> 0.0
  , 0, 0          -- PathEnd          U16  0 -> 1.0 - 0 = 1.0
  , 100           -- PathScaleX       U8   100 -> (200 - 100) * 0.01 = 1.0
  , 100           -- PathScaleY       U8   1.0
  , 0             -- PathShearX       S8
  , 0             -- PathShearY       S8
  , 0             -- PathTwist        S8
  , 0             -- PathTwistBegin   S8
  , 0             -- PathRadiusOffset S8
  , 0             -- PathTaperX       S8
  , 0             -- PathTaperY       S8
  , 0             -- PathRevolutions  U8   0 -> 0 * 0.015 + 1 = 1.0
  , 0             -- PathSkew         S8
  , 0, 0          -- ProfileBegin     U16  0.0
  , 0, 0          -- ProfileEnd       U16  0 -> 1.0
  , 0, 0          -- ProfileHollow    U16  0.0
  ]

-- | ObjectAdd (Medium 1): a 'cubeVolumeParams' box with edge @side@, placed at @target@
-- (BypassRaycast 1 = no ray test). The caller passes the target as RayStart too: a RayStart
-- at where we stand was refused by the region (leg hlself3, 2026-12-07). Default texture,
-- not physical, not created selected, no group.
{-# INLINE objectAddBody #-}
objectAddBody :: LLUUID -> LLUUID -> (Float, Float, Float) -> (Float, Float, Float) -> Float -> [Word8]
objectAddBody agent session rayStart target side = concat
  [ [0xFF, 0x01]                  -- Medium 1: ObjectAdd
  -- AgentData (Single)
  , uuid agent                    -- AgentID       LLUUID
  , uuid session                  -- SessionID     LLUUID
  , uuid nullUUID                 -- GroupID       LLUUID   none
  -- ObjectData (Single)
  , [9]                           -- PCode         U8       9 = prim
  , [3]                           -- Material      U8       3 = wood
  , u32 0                         -- AddFlags      U32      not physical, not created selected
  , cubeVolumeParams              -- PathCurve .. ProfileHollow (23 bytes)
  , [1]                           -- BypassRaycast U8       place at RayEnd
  , vec3 rayStart                 -- RayStart      LLVector3
  , vec3 target                   -- RayEnd        LLVector3
  , uuid nullUUID                 -- RayTargetID   LLUUID
  , [0]                           -- RayEndIsIntersection U8
  , vec3 (side, side, side)       -- Scale         LLVector3
  , vec3 (0, 0, 0)                -- Rotation      LLQuaternion  identity
  , [0]                           -- State         U8       not an attachment
  ]

-- | ObjectAttach (Low 112): attach our in-world object @lid@ at @point@ (| 'attachAddFlag' =
-- keep what is already there), with no extra rotation.
{-# INLINE objectAttachBody #-}
objectAttachBody :: LLUUID -> LLUUID -> Word8 -> Word32 -> [Word8]
objectAttachBody agent session point lid = concat
  [ [0xFF, 0xFF, 0x00, 0x70]      -- Low 112: ObjectAttach
  -- AgentData (Single)
  , uuid agent                    -- AgentID         LLUUID
  , uuid session                  -- SessionID       LLUUID
  , [point]                       -- AttachmentPoint U8
  -- ObjectData (Variable)
  , [1]                           -- block count
  , u32 lid                       -- ObjectLocalID   U32
  , vec3 (0, 0, 0)                -- Rotation        LLQuaternion  identity
  ]

-- ================================================================
-- [STEP-A] DeRezObject (Low 291) + ObjectDrop (Low 114). Template (same sha256 as above):
-- DeRezObject :6529-6548, ObjectDrop :2435-2447. The template gives the LAYOUT only, not the
-- Destination VALUES. The one value our code already sent before this module had it is
-- 9 = return to owner (the old UdpCircuit.sendReturnObject). Take 4 / Take Copy 1 / Trash 6
-- are tool-party WIRE DATA through Envy (2026-12-07: ROWS.txt sha8 775153B2, one BoxName
-- session; its Return row reads 9 too). 'deRezPlaceholder' stays as the pending marker:
-- the world menu refuses a pending value ('deRezMenuBody' = Left), and Properties'
-- bp_deRezDestValuesSet FAILS if one comes back.
-- ================================================================

-- | The packet header our reliable UDP senders put in front of a body: flags 0x40 (reliable),
-- the sequence number big-endian, extra-header length 0.
{-# INLINE reliableFrame #-}
reliableFrame :: Word32 -> [Word8] -> [Word8]
reliableFrame seq_ body = 0x40 : beU32 seq_ ++ [0] ++ body

-- | DeRezObject (Low 291) for one object: GroupID, Destination, DestinationID (the folder the
-- result goes to, or null), TransactionID, PacketCount 1 / PacketNumber @pktNum@ (per action:
-- 'deRezPacketNumber', 'deRezReturnPacketNumber'), one ObjectLocalID.
{-# INLINE deRezObjectBody #-}
deRezObjectBody :: LLUUID -> LLUUID -> LLUUID -> Word8 -> LLUUID -> LLUUID -> Word8 -> Word32 -> [Word8]
deRezObjectBody agent session group dest destId txId pktNum lid = concat
  [ [0xFF, 0xFF, 0x01, 0x23]      -- Low 291: DeRezObject
  -- AgentData (Single)
  , uuid agent                    -- AgentID         LLUUID
  , uuid session                  -- SessionID       LLUUID
  -- AgentBlock (Single)
  , uuid group                    -- GroupID         LLUUID
  , [dest]                        -- Destination     U8
  , uuid destId                   -- DestinationID   LLUUID
  , uuid txId                     -- TransactionID   LLUUID
  , [1]                           -- PacketCount     U8
  , [pktNum]                      -- PacketNumber    U8
  -- ObjectData (Variable)
  , [1]                           -- block count
  , u32 lid                       -- ObjectLocalID   U32
  ]

-- | Return to owner: destination 9, no group, no folder, the caller's fresh transaction id,
-- PacketNumber 0. The id + PacketNumber match the wire rows (ROWS.txt 775153B2: Return =
-- TransactionID not all-zero, PacketNumber 0); before 2026-12-07 Return sent a null id + 1.
{-# INLINE deRezReturnBody #-}
deRezReturnBody :: LLUUID -> LLUUID -> LLUUID -> Word32 -> [Word8]
deRezReturnBody agent session txId lid =
  deRezObjectBody agent session nullUUID deRezReturn nullUUID txId deRezReturnPacketNumber lid

-- | Return's PacketNumber on the wire: 0 (ROWS.txt 775153B2).
{-# INLINE deRezReturnPacketNumber #-}
deRezReturnPacketNumber :: Word8
deRezReturnPacketNumber = 0

-- | Destination 9 = return to owner (the value our Return sent before STEP A).
{-# INLINE deRezReturn #-}
deRezReturn :: Word8
deRezReturn = 9

-- | Marks a Destination value we do not have from a clean source yet.
{-# INLINE deRezPlaceholder #-}
deRezPlaceholder :: Word8
deRezPlaceholder = 0xFF

-- | Take (into the Objects folder): 4 (tool-party wire data, ROWS.txt 775153B2).
{-# INLINE deRezTake #-}
deRezTake :: Word8
deRezTake = 4

-- | Take Copy (into the Objects folder): 1 (tool-party wire data, ROWS.txt 775153B2).
{-# INLINE deRezTakeCopy #-}
deRezTakeCopy :: Word8
deRezTakeCopy = 1

-- | Delete = into the Trash folder (never a purge): 6 (tool-party wire data, ROWS.txt 775153B2).
{-# INLINE deRezTrash #-}
deRezTrash :: Word8
deRezTrash = 6

{-# INLINE deRezValuePending #-}
deRezValuePending :: Word8 -> Bool
deRezValuePending = (== deRezPlaceholder)

-- | The three world-menu DeRez actions.
data DeRezAction = DeRezTake | DeRezTakeCopy | DeRezDelete
  deriving (Eq, Show, Enum, Bounded)

{-# INLINE deRezDestination #-}
deRezDestination :: DeRezAction -> Word8
deRezDestination DeRezTake     = deRezTake
deRezDestination DeRezTakeCopy = deRezTakeCopy
deRezDestination DeRezDelete   = deRezTrash

-- | PacketNumber per menu action, as on the wire (ROWS.txt 775153B2): Take 0, Take Copy 0,
-- Delete 1, each with PacketCount 1.
{-# INLINE deRezPacketNumber #-}
deRezPacketNumber :: DeRezAction -> Word8
deRezPacketNumber DeRezTake     = 0
deRezPacketNumber DeRezTakeCopy = 0
deRezPacketNumber DeRezDelete   = 1

-- | The world-menu decision for one object: the DeRezObject body, or why no packet goes.
-- @folder@ = the Objects folder (Take / Take Copy) or the Trash folder (Delete). No packet
-- while the folder id is not known yet, or while the action's Destination value is pending
-- (checked in that order, so the folder guard is testable while the values are pending).
{-# INLINE deRezMenuBody #-}
deRezMenuBody :: LLUUID -> LLUUID -> DeRezAction -> LLUUID -> LLUUID -> Word32 -> Either String [Word8]
deRezMenuBody agent session act folder txId lid
  | folder == nullUUID     = Left (if act == DeRezDelete then "Trash folder id unknown"
                                                         else "Objects folder id unknown")
  | deRezValuePending dest = Left "pending destination values"
  | otherwise              = Right (deRezObjectBody agent session nullUUID dest folder txId
                                                    (deRezPacketNumber act) lid)
  where dest = deRezDestination act

-- | ObjectDrop (Low 114): drop our worn attachment @lid@ onto the ground.
{-# INLINE objectDropBody #-}
objectDropBody :: LLUUID -> LLUUID -> Word32 -> [Word8]
objectDropBody agent session lid = concat
  [ [0xFF, 0xFF, 0x00, 0x72]      -- Low 114: ObjectDrop
  , uuid agent                    -- AgentID         LLUUID
  , uuid session                  -- SessionID       LLUUID
  , [1]                           -- ObjectData block count
  , u32 lid                       -- ObjectLocalID   U32
  ]

-- | The world menu's "Attach..." list: button id 'attachMenuFirstId' + i for the i-th point.
{-# INLINE attachMenuFirstId #-}
attachMenuFirstId :: Int
attachMenuFirstId = 4340

-- | Every body attachment point (no HUD points), in our table's order: (id, point, name).
{-# INLINE attachMenuPoints #-}
attachMenuPoints :: [(Word8, String)] -> [(Int, Word8, String)]
attachMenuPoints names =
  [ (attachMenuFirstId + i, p, n)
  | (i, (p, n)) <- zip [0 ..] [ pn | pn@(p0, _) <- names, p0 < 31 || p0 > 38 ] ]

uuid :: LLUUID -> [Word8]
uuid = BS.unpack . uuidBytes

beU32 :: Word32 -> [Word8]
beU32 w = [ fromIntegral (w `shiftR` s) | s <- [24, 16, 8, 0] ]

u32 :: Word32 -> [Word8]
u32 w = [ fromIntegral (w `shiftR` s) | s <- [0, 8, 16, 24] ]

vec3 :: (Float, Float, Float) -> [Word8]
vec3 (x, y, z) = concatMap (u32 . castFloatToWord32) [x, y, z]
