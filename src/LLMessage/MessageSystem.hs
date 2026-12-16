{-# LANGUAGE PatternSynonyms #-}
-- | LLMessageSystem replacement — core UDP message system.
-- Replaces message.h / message.cpp. This is the central hub for building,
-- sending, and receiving SL protocol messages over UDP.
--
-- Messages are structured as: Template → Blocks → Variables.
-- Each message is identified by a template name and message number.
module LLMessage.MessageSystem
  ( -- * Message system
    MessageSystem(..)
  , newMessageSystem
    -- * Message building
  , MsgVarData(..)
  , MsgBlockData(..)
  , MsgData(..)
  , newMsgData
  , newMsgBlockData
    -- * Building API
  , msNewMessage
  , msNextBlock
  , msAddU8
  , msAddU16
  , msAddU32
  , msAddU64
  , msAddS8
  , msAddS16
  , msAddS32
  , msAddF32
  , msAddF64
  , msAddBool
  , msAddString
  , msAddUUID
  , msAddVector3
  , msAddVector3d
  , msAddVector4
  , msAddQuaternion
  , msAddBinaryData
  , msAddIPAddr
  , msAddIPPort
    -- * Reading API (from received message)
  , msGetU8
  , msGetU16
  , msGetU32
  , msGetU64
  , msGetS8
  , msGetS16
  , msGetS32
  , msGetF32
  , msGetF64
  , msGetBool
  , msGetString
  , msGetUUID
  , msGetVector3
  , msGetVector3d
  , msGetVector4
  , msGetQuaternion
  , msGetBinaryData
  , msGetIPAddr
  , msGetIPPort
    -- * Template management
  , msRegisterTemplate
  , msLookupTemplate
  , msLookupTemplateByNumber
    -- * Message state
  , msGetCurrentMsgName
  , msGetCurrentSender
  , msGetMessageSize
  , msIsMessageBuilt
    -- * Handler registration
  , msSetHandler
  , msSetHandlerTrust
    -- * Circuit integration
  , msEnableCircuit
  , msDisableCircuit
    -- * Packet header constants
  , pattern PHL_FLAGS
  , pattern PHL_PACKET_ID
  , pattern PHL_OFFSET
  , pattern PACKET_HEADER_SIZE
    -- * Constants
  , pattern MAX_BUFFER_SIZE
  , pattern MAX_BLOCKS
  ) where

import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int8, Int16, Int32)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import GHC.Float (castFloatToWord32, castDoubleToWord64,
                  castWord32ToFloat, castWord64ToDouble)
import LLCommon.UUID (LLUUID, uuidBytes, uuidFromBytes)
import LLMessage.Host (LLHost, nullHost)
import LLMessage.Circuit (Circuit, CircuitCode, circuitAdd, circuitRemove)
import LLMessage.MessageTemplate

-- ============================================================
-- Packet header layout constants
-- ============================================================

-- | Byte offset of flags in packet header.
pattern PHL_FLAGS :: Int
pattern PHL_FLAGS = 0

-- | Byte offset of packet ID in packet header.
pattern PHL_PACKET_ID :: Int
pattern PHL_PACKET_ID = 1

-- | Byte offset past the header (start of message name).
pattern PHL_OFFSET :: Int
pattern PHL_OFFSET = 5

-- | Total packet header size (flags + packet ID).
pattern PACKET_HEADER_SIZE :: Int
pattern PACKET_HEADER_SIZE = 6

-- | Maximum buffer size for a single message.
pattern MAX_BUFFER_SIZE :: Int
pattern MAX_BUFFER_SIZE = 0x2000  -- 8192

-- | Maximum number of blocks in a single message.
pattern MAX_BLOCKS :: Int
pattern MAX_BLOCKS = 255

-- ============================================================
-- Runtime message data structures
-- ============================================================

-- | Runtime variable data — holds the actual value for one variable.
data MsgVarData = MsgVarData
  { vdName :: !String
  , vdType :: !MsgVariableType
  , vdData :: !ByteString
  } deriving (Show, Eq)

-- | Runtime block data — holds all variable data for one block instance.
data MsgBlockData = MsgBlockData
  { bdName       :: !String
  , bdBlockNum   :: !Int32
  , bdVariables  :: !(Map.Map String MsgVarData)
  , bdTotalSize  :: !Int32
  } deriving (Show, Eq)

-- | Runtime message data — holds all blocks for a complete message.
data MsgData = MsgData
  { mdName       :: !String
  , mdBlocks     :: !(Map.Map String [MsgBlockData])
  , mdTotalSize  :: !Int32
  } deriving (Show, Eq)

-- | Create an empty message data.
newMsgData :: String -> MsgData
newMsgData name = MsgData
  { mdName = name
  , mdBlocks = Map.empty
  , mdTotalSize = 0
  }

-- | Create an empty block data.
newMsgBlockData :: String -> Int32 -> MsgBlockData
newMsgBlockData name blockNum = MsgBlockData
  { bdName = name
  , bdBlockNum = blockNum
  , bdVariables = Map.empty
  , bdTotalSize = 0
  }

-- ============================================================
-- Message handler type
-- ============================================================

-- | Handler for incoming messages.
type MessageHandler = MessageSystem -> IO ()

-- ============================================================
-- Message system state
-- ============================================================

-- | The core message system — manages templates, circuits, and message state.
data MessageSystem = MessageSystem
  { -- Template registry
    msTemplates         :: !(IORef (Map.Map String MessageTemplate))
  , msTemplatesByNumber :: !(IORef (Map.Map Word32 MessageTemplate))
    -- Current outgoing message being built
  , msCurrentOut        :: !(IORef (Maybe MsgData))
  , msCurrentOutBlock   :: !(IORef (Maybe String))  -- ^ Current block being added to
  , msCurrentOutBlockNum :: !(IORef Int32)            -- ^ Current block instance number
    -- Current incoming message (received)
  , msCurrentIn         :: !(IORef (Maybe MsgData))
  , msCurrentSender     :: !(IORef LLHost)
    -- Handlers
  , msHandlers          :: !(IORef (Map.Map String MessageHandler))
  , msHandlerTrust      :: !(IORef (Map.Map String MsgTrust))
    -- Circuit manager
  , msCircuit           :: !Circuit
    -- Statistics
  , msPacketsIn         :: !(IORef Word32)
  , msPacketsOut        :: !(IORef Word32)
  , msBytesIn           :: !(IORef Word64)
  , msBytesOut          :: !(IORef Word64)
  , msMessagesIn        :: !(IORef Word32)
  , msMessagesOut       :: !(IORef Word32)
  }

-- | Create a new message system.
newMessageSystem :: Circuit -> IO MessageSystem
newMessageSystem circ = MessageSystem
  <$> newIORef Map.empty
  <*> newIORef Map.empty
  <*> newIORef Nothing
  <*> newIORef Nothing
  <*> newIORef 0
  <*> newIORef Nothing
  <*> newIORef nullHost
  <*> newIORef Map.empty
  <*> newIORef Map.empty
  <*> pure circ
  <*> newIORef 0
  <*> newIORef 0
  <*> newIORef 0
  <*> newIORef 0
  <*> newIORef 0
  <*> newIORef 0

-- ============================================================
-- Template management
-- ============================================================

-- | Register a message template.
msRegisterTemplate :: MessageSystem -> MessageTemplate -> IO ()
msRegisterTemplate ms tpl = do
  modifyIORef' (msTemplates ms) (Map.insert (mtName tpl) tpl)
  modifyIORef' (msTemplatesByNumber ms) (Map.insert (mtMessageNumber tpl) tpl)

-- | Look up a template by name.
msLookupTemplate :: MessageSystem -> String -> IO (Maybe MessageTemplate)
msLookupTemplate ms name =
  Map.lookup name <$> readIORef (msTemplates ms)

-- | Look up a template by message number.
msLookupTemplateByNumber :: MessageSystem -> Word32 -> IO (Maybe MessageTemplate)
msLookupTemplateByNumber ms num =
  Map.lookup num <$> readIORef (msTemplatesByNumber ms)

-- ============================================================
-- Message building API
-- ============================================================

-- | Start building a new outgoing message.
msNewMessage :: MessageSystem -> String -> IO Bool
msNewMessage ms name = do
  tpl <- msLookupTemplate ms name
  case tpl of
    Nothing -> pure False
    Just _  -> do
      writeIORef (msCurrentOut ms) (Just (newMsgData name))
      writeIORef (msCurrentOutBlock ms) Nothing
      writeIORef (msCurrentOutBlockNum ms) 0
      pure True

-- | Start a new block instance in the current outgoing message.
msNextBlock :: MessageSystem -> String -> IO Bool
msNextBlock ms blockName = do
  mMsg <- readIORef (msCurrentOut ms)
  case mMsg of
    Nothing -> pure False
    Just msg -> do
      let existing = Map.findWithDefault [] blockName (mdBlocks msg)
          blockNum = fromIntegral (length existing)
          newBlock = newMsgBlockData blockName blockNum
          msg' = msg { mdBlocks = Map.insert blockName (existing ++ [newBlock]) (mdBlocks msg) }
      writeIORef (msCurrentOut ms) (Just msg')
      writeIORef (msCurrentOutBlock ms) (Just blockName)
      writeIORef (msCurrentOutBlockNum ms) blockNum
      pure True

-- | Add variable data to the current block of the outgoing message.
addVarToCurrentBlock :: MessageSystem -> String -> MsgVariableType -> ByteString -> IO Bool
addVarToCurrentBlock ms varName varType dat = do
  mMsg <- readIORef (msCurrentOut ms)
  mBlock <- readIORef (msCurrentOutBlock ms)
  blockNum <- readIORef (msCurrentOutBlockNum ms)
  case (mMsg, mBlock) of
    (Just msg, Just blockName) -> do
      let varData = MsgVarData varName varType dat
          blocks = Map.findWithDefault [] blockName (mdBlocks msg)
          idx = fromIntegral blockNum
      if idx < length blocks
        then do
          let blk = blocks !! idx
              blk' = blk { bdVariables = Map.insert varName varData (bdVariables blk)
                         , bdTotalSize = bdTotalSize blk + fromIntegral (BS.length dat) }
              blocks' = take idx blocks ++ [blk'] ++ drop (idx + 1) blocks
              msg' = msg { mdBlocks = Map.insert blockName blocks' (mdBlocks msg)
                         , mdTotalSize = mdTotalSize msg + fromIntegral (BS.length dat) }
          writeIORef (msCurrentOut ms) (Just msg')
          pure True
        else pure False
    _ -> pure False

-- | Helper to encode a value to little-endian ByteString.
leU8 :: Word8 -> ByteString
leU8 w = BS.singleton w

leU16 :: Word16 -> ByteString
leU16 w = BS.pack [fromIntegral w, fromIntegral (w `div` 256)]

leU32 :: Word32 -> ByteString
leU32 w = BS.pack [ fromIntegral w
                   , fromIntegral (w `div` 0x100)
                   , fromIntegral (w `div` 0x10000)
                   , fromIntegral (w `div` 0x1000000) ]

leU64 :: Word64 -> ByteString
leU64 w = BS.pack [ fromIntegral (w `div` (256^i)) | i <- [0..7 :: Int] ]

leS8 :: Int8 -> ByteString
leS8 = leU8 . fromIntegral

leS16 :: Int16 -> ByteString
leS16 = leU16 . fromIntegral

leS32 :: Int32 -> ByteString
leS32 = leU32 . fromIntegral

leF32 :: Float -> ByteString
leF32 = leU32 . castFloatToWord32

leF64 :: Double -> ByteString
leF64 = leU64 . castDoubleToWord64

-- Individual "add" methods for building messages:

msAddU8 :: MessageSystem -> String -> Word8 -> IO Bool
msAddU8 ms name v = addVarToCurrentBlock ms name MVT_U8 (leU8 v)

msAddU16 :: MessageSystem -> String -> Word16 -> IO Bool
msAddU16 ms name v = addVarToCurrentBlock ms name MVT_U16 (leU16 v)

msAddU32 :: MessageSystem -> String -> Word32 -> IO Bool
msAddU32 ms name v = addVarToCurrentBlock ms name MVT_U32 (leU32 v)

msAddU64 :: MessageSystem -> String -> Word64 -> IO Bool
msAddU64 ms name v = addVarToCurrentBlock ms name MVT_U64 (leU64 v)

msAddS8 :: MessageSystem -> String -> Int8 -> IO Bool
msAddS8 ms name v = addVarToCurrentBlock ms name MVT_S8 (leS8 v)

msAddS16 :: MessageSystem -> String -> Int16 -> IO Bool
msAddS16 ms name v = addVarToCurrentBlock ms name MVT_S16 (leS16 v)

msAddS32 :: MessageSystem -> String -> Int32 -> IO Bool
msAddS32 ms name v = addVarToCurrentBlock ms name MVT_S32 (leS32 v)

msAddF32 :: MessageSystem -> String -> Float -> IO Bool
msAddF32 ms name v = addVarToCurrentBlock ms name MVT_F32 (leF32 v)

msAddF64 :: MessageSystem -> String -> Double -> IO Bool
msAddF64 ms name v = addVarToCurrentBlock ms name MVT_F64 (leF64 v)

msAddBool :: MessageSystem -> String -> Bool -> IO Bool
msAddBool ms name v = addVarToCurrentBlock ms name MVT_BOOL (leU8 (if v then 1 else 0))

msAddString :: MessageSystem -> String -> String -> IO Bool
msAddString ms name v =
  let bs = BS.pack (map (fromIntegral . fromEnum) v ++ [0])  -- null-terminated
  in addVarToCurrentBlock ms name MVT_VARIABLE bs

msAddUUID :: MessageSystem -> String -> LLUUID -> IO Bool
msAddUUID ms name v = addVarToCurrentBlock ms name MVT_LLUUID (uuidBytes v)

-- | Add a 3-component vector (12 bytes: 3 x F32).
msAddVector3 :: MessageSystem -> String -> (Float, Float, Float) -> IO Bool
msAddVector3 ms name (x, y, z) =
  addVarToCurrentBlock ms name MVT_LLVector3 (leF32 x <> leF32 y <> leF32 z)

-- | Add a 3-component double vector (24 bytes: 3 x F64).
msAddVector3d :: MessageSystem -> String -> (Double, Double, Double) -> IO Bool
msAddVector3d ms name (x, y, z) =
  addVarToCurrentBlock ms name MVT_LLVector3d (leF64 x <> leF64 y <> leF64 z)

-- | Add a 4-component vector (16 bytes: 4 x F32).
msAddVector4 :: MessageSystem -> String -> (Float, Float, Float, Float) -> IO Bool
msAddVector4 ms name (x, y, z, w) =
  addVarToCurrentBlock ms name MVT_LLVector4 (leF32 x <> leF32 y <> leF32 z <> leF32 w)

-- | Add a quaternion (12 bytes: 3 x F32 — w is inferred).
msAddQuaternion :: MessageSystem -> String -> (Float, Float, Float) -> IO Bool
msAddQuaternion ms name (x, y, z) =
  addVarToCurrentBlock ms name MVT_LLQuaternion (leF32 x <> leF32 y <> leF32 z)

msAddBinaryData :: MessageSystem -> String -> ByteString -> IO Bool
msAddBinaryData ms name dat = addVarToCurrentBlock ms name MVT_VARIABLE dat

msAddIPAddr :: MessageSystem -> String -> Word32 -> IO Bool
msAddIPAddr ms name v = addVarToCurrentBlock ms name MVT_IP_ADDR (leU32 v)

msAddIPPort :: MessageSystem -> String -> Word16 -> IO Bool
msAddIPPort ms name v = addVarToCurrentBlock ms name MVT_IP_PORT (leU16 v)

-- ============================================================
-- Reading API (from received message)
-- ============================================================

-- | Get variable data from the current received message.
getVarFromMsg :: MsgData -> String -> String -> Int -> Maybe ByteString
getVarFromMsg msg blockName varName blockIdx =
  case Map.lookup blockName (mdBlocks msg) of
    Nothing -> Nothing
    Just blocks
      | blockIdx >= length blocks -> Nothing
      | otherwise ->
        let blk = blocks !! blockIdx
        in vdData <$> Map.lookup varName (bdVariables blk)

-- | Read helpers — extract from current incoming message.
msGetFromCurrent :: MessageSystem -> String -> String -> Int -> IO (Maybe ByteString)
msGetFromCurrent ms blockName varName blockIdx = do
  mMsg <- readIORef (msCurrentIn ms)
  pure $ case mMsg of
    Nothing  -> Nothing
    Just msg -> getVarFromMsg msg blockName varName blockIdx

-- Helper: decode LE bytes to values
decU8 :: ByteString -> Word8
decU8 bs = BS.index bs 0

decU16 :: ByteString -> Word16
decU16 bs = fromIntegral (BS.index bs 0) + fromIntegral (BS.index bs 1) * 256

decU32 :: ByteString -> Word32
decU32 bs = sum [ fromIntegral (BS.index bs i) * (256 ^ i) | i <- [0..3] ]

decU64 :: ByteString -> Word64
decU64 bs = sum [ fromIntegral (BS.index bs i) * (256 ^ i) | i <- [0..7] ]

decF32 :: ByteString -> Float
decF32 = castWord32ToFloat . decU32

decF64 :: ByteString -> Double
decF64 = castWord64ToDouble . decU64

msGetU8 :: MessageSystem -> String -> String -> Int -> IO (Maybe Word8)
msGetU8 ms blk var idx = fmap decU8 <$> msGetFromCurrent ms blk var idx

msGetU16 :: MessageSystem -> String -> String -> Int -> IO (Maybe Word16)
msGetU16 ms blk var idx = fmap decU16 <$> msGetFromCurrent ms blk var idx

msGetU32 :: MessageSystem -> String -> String -> Int -> IO (Maybe Word32)
msGetU32 ms blk var idx = fmap decU32 <$> msGetFromCurrent ms blk var idx

msGetU64 :: MessageSystem -> String -> String -> Int -> IO (Maybe Word64)
msGetU64 ms blk var idx = fmap decU64 <$> msGetFromCurrent ms blk var idx

msGetS8 :: MessageSystem -> String -> String -> Int -> IO (Maybe Int8)
msGetS8 ms blk var idx = fmap (fromIntegral . decU8) <$> msGetFromCurrent ms blk var idx

msGetS16 :: MessageSystem -> String -> String -> Int -> IO (Maybe Int16)
msGetS16 ms blk var idx = fmap (fromIntegral . decU16) <$> msGetFromCurrent ms blk var idx

msGetS32 :: MessageSystem -> String -> String -> Int -> IO (Maybe Int32)
msGetS32 ms blk var idx = fmap (fromIntegral . decU32) <$> msGetFromCurrent ms blk var idx

msGetF32 :: MessageSystem -> String -> String -> Int -> IO (Maybe Float)
msGetF32 ms blk var idx = fmap decF32 <$> msGetFromCurrent ms blk var idx

msGetF64 :: MessageSystem -> String -> String -> Int -> IO (Maybe Double)
msGetF64 ms blk var idx = fmap decF64 <$> msGetFromCurrent ms blk var idx

msGetBool :: MessageSystem -> String -> String -> Int -> IO (Maybe Bool)
msGetBool ms blk var idx = fmap (\b -> decU8 b /= 0) <$> msGetFromCurrent ms blk var idx

msGetString :: MessageSystem -> String -> String -> Int -> IO (Maybe String)
msGetString ms blk var idx = do
  mbs <- msGetFromCurrent ms blk var idx
  pure $ case mbs of
    Nothing -> Nothing
    Just bs -> Just $ map (toEnum . fromIntegral) $ takeWhile (/= 0) $ BS.unpack bs

msGetUUID :: MessageSystem -> String -> String -> Int -> IO (Maybe LLUUID)
msGetUUID ms blk var idx = do
  mbs <- msGetFromCurrent ms blk var idx
  pure $ mbs >>= uuidFromBytes

msGetVector3 :: MessageSystem -> String -> String -> Int -> IO (Maybe (Float, Float, Float))
msGetVector3 ms blk var idx = do
  mbs <- msGetFromCurrent ms blk var idx
  pure $ case mbs of
    Just bs | BS.length bs >= 12 ->
      Just ( decF32 (BS.take 4 bs)
           , decF32 (BS.take 4 (BS.drop 4 bs))
           , decF32 (BS.take 4 (BS.drop 8 bs)) )
    _ -> Nothing

msGetVector3d :: MessageSystem -> String -> String -> Int -> IO (Maybe (Double, Double, Double))
msGetVector3d ms blk var idx = do
  mbs <- msGetFromCurrent ms blk var idx
  pure $ case mbs of
    Just bs | BS.length bs >= 24 ->
      Just ( decF64 (BS.take 8 bs)
           , decF64 (BS.take 8 (BS.drop 8 bs))
           , decF64 (BS.take 8 (BS.drop 16 bs)) )
    _ -> Nothing

msGetVector4 :: MessageSystem -> String -> String -> Int -> IO (Maybe (Float, Float, Float, Float))
msGetVector4 ms blk var idx = do
  mbs <- msGetFromCurrent ms blk var idx
  pure $ case mbs of
    Just bs | BS.length bs >= 16 ->
      Just ( decF32 (BS.take 4 bs)
           , decF32 (BS.take 4 (BS.drop 4 bs))
           , decF32 (BS.take 4 (BS.drop 8 bs))
           , decF32 (BS.take 4 (BS.drop 12 bs)) )
    _ -> Nothing

msGetQuaternion :: MessageSystem -> String -> String -> Int -> IO (Maybe (Float, Float, Float))
msGetQuaternion ms blk var idx = do
  mbs <- msGetFromCurrent ms blk var idx
  pure $ case mbs of
    Just bs | BS.length bs >= 12 ->
      Just ( decF32 (BS.take 4 bs)
           , decF32 (BS.take 4 (BS.drop 4 bs))
           , decF32 (BS.take 4 (BS.drop 8 bs)) )
    _ -> Nothing

msGetBinaryData :: MessageSystem -> String -> String -> Int -> IO (Maybe ByteString)
msGetBinaryData ms blk var idx = msGetFromCurrent ms blk var idx

msGetIPAddr :: MessageSystem -> String -> String -> Int -> IO (Maybe Word32)
msGetIPAddr ms blk var idx = fmap decU32 <$> msGetFromCurrent ms blk var idx

msGetIPPort :: MessageSystem -> String -> String -> Int -> IO (Maybe Word16)
msGetIPPort ms blk var idx = fmap decU16 <$> msGetFromCurrent ms blk var idx

-- ============================================================
-- Message state queries
-- ============================================================

-- | Get the name of the current outgoing message being built.
msGetCurrentMsgName :: MessageSystem -> IO (Maybe String)
msGetCurrentMsgName ms = do
  mMsg <- readIORef (msCurrentOut ms)
  pure (mdName <$> mMsg)

-- | Get the sender of the current received message.
msGetCurrentSender :: MessageSystem -> IO LLHost
msGetCurrentSender ms = readIORef (msCurrentSender ms)

-- | Get the size of the current outgoing message.
msGetMessageSize :: MessageSystem -> IO Int32
msGetMessageSize ms = do
  mMsg <- readIORef (msCurrentOut ms)
  pure $ case mMsg of
    Nothing  -> 0
    Just msg -> mdTotalSize msg

-- | Check if an outgoing message is currently being built.
msIsMessageBuilt :: MessageSystem -> IO Bool
msIsMessageBuilt ms = do
  mMsg <- readIORef (msCurrentOut ms)
  pure $ case mMsg of
    Nothing -> False
    Just _  -> True

-- ============================================================
-- Handler registration
-- ============================================================

-- | Set a handler function for a message type.
msSetHandler :: MessageSystem -> String -> MessageHandler -> IO ()
msSetHandler ms name handler =
  modifyIORef' (msHandlers ms) (Map.insert name handler)

-- | Set the trust level required for a message handler.
msSetHandlerTrust :: MessageSystem -> String -> MsgTrust -> IO ()
msSetHandlerTrust ms name trust =
  modifyIORef' (msHandlerTrust ms) (Map.insert name trust)

-- ============================================================
-- Circuit integration
-- ============================================================

-- | Enable a circuit to a host.
msEnableCircuit :: MessageSystem -> LLHost -> CircuitCode -> IO ()
msEnableCircuit ms host code = do
  _ <- circuitAdd (msCircuit ms) host code
  pure ()

-- | Disable (remove) a circuit.
msDisableCircuit :: MessageSystem -> LLHost -> IO ()
msDisableCircuit ms host = circuitRemove (msCircuit ms) host
