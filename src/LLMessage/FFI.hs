{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llmessage — drop-in replacement for Firestorm's llmessage.lib
--
-- Global message system singleton accessed via gMessageSystem in C++.
-- All functions operate on a single global MessageSystem IORef.
module LLMessage.FFI where

import Foreign.C.Types
import Foreign.C.String
import Foreign.Ptr
import Foreign.Storable
import Foreign.Marshal.Array
import Foreign.Marshal.Alloc
import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int8, Int16, Int32)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (nullUUID, uuidFromBytes, uuidFromString, uuidBytes)
import LLMessage.Host
import LLMessage.Circuit (newCircuit)
import LLMessage.MessageSystem

-- ============================================================
-- Global message system singleton
-- ============================================================

{-# NOINLINE globalMsgSys #-}
globalMsgSys :: IORef (Maybe MessageSystem)
globalMsgSys = unsafePerformIO (newIORef Nothing)

-- | Initialize the global message system. Must be called once at startup.
foreign export ccall llmsg_init :: IO CInt
llmsg_init :: IO CInt
llmsg_init = do
  existing <- readIORef globalMsgSys
  case existing of
    Just _  -> pure 0  -- already initialized
    Nothing -> do
      circ <- newCircuit
      ms <- newMessageSystem circ
      writeIORef globalMsgSys (Just ms)
      pure 1

-- | Shut down the global message system.
foreign export ccall llmsg_shutdown :: IO ()
llmsg_shutdown :: IO ()
llmsg_shutdown = writeIORef globalMsgSys Nothing

-- | Helper: get the global message system, returns Nothing if not initialized.
getMS :: IO (Maybe MessageSystem)
getMS = readIORef globalMsgSys

-- | Helper: run an action on the global message system.
withMS :: (MessageSystem -> IO a) -> a -> IO a
withMS f def = do
  mms <- getMS
  case mms of
    Just ms -> f ms
    Nothing -> pure def

-- ============================================================
-- Message Building (send path)
-- ============================================================

-- | Start building a new outgoing message.
-- @void llmsg_new_message(const char* name)@
foreign export ccall llmsg_new_message :: CString -> IO ()
llmsg_new_message :: CString -> IO ()
llmsg_new_message cstr = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msNewMessage ms name) False
  pure ()

-- | Start the next block in the outgoing message.
-- @void llmsg_next_block(const char* block_name)@
foreign export ccall llmsg_next_block :: CString -> IO ()
llmsg_next_block :: CString -> IO ()
llmsg_next_block cstr = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msNextBlock ms name) False
  pure ()

-- | Add a U8 variable to the current block.
foreign export ccall llmsg_add_u8 :: CString -> Word8 -> IO ()
llmsg_add_u8 :: CString -> Word8 -> IO ()
llmsg_add_u8 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddU8 ms name val) False; pure ()

-- | Add a U16 variable.
foreign export ccall llmsg_add_u16 :: CString -> Word16 -> IO ()
llmsg_add_u16 :: CString -> Word16 -> IO ()
llmsg_add_u16 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddU16 ms name val) False; pure ()

-- | Add a U32 variable.
foreign export ccall llmsg_add_u32 :: CString -> Word32 -> IO ()
llmsg_add_u32 :: CString -> Word32 -> IO ()
llmsg_add_u32 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddU32 ms name val) False; pure ()

-- | Add a U64 variable.
foreign export ccall llmsg_add_u64 :: CString -> Word64 -> IO ()
llmsg_add_u64 :: CString -> Word64 -> IO ()
llmsg_add_u64 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddU64 ms name val) False; pure ()

-- | Add an S8 variable.
foreign export ccall llmsg_add_s8 :: CString -> Int8 -> IO ()
llmsg_add_s8 :: CString -> Int8 -> IO ()
llmsg_add_s8 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddS8 ms name val) False; pure ()

-- | Add an S16 variable.
foreign export ccall llmsg_add_s16 :: CString -> Int16 -> IO ()
llmsg_add_s16 :: CString -> Int16 -> IO ()
llmsg_add_s16 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddS16 ms name val) False; pure ()

-- | Add an S32 variable.
foreign export ccall llmsg_add_s32 :: CString -> Int32 -> IO ()
llmsg_add_s32 :: CString -> Int32 -> IO ()
llmsg_add_s32 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddS32 ms name val) False; pure ()

-- | Add an F32 variable.
foreign export ccall llmsg_add_f32 :: CString -> CFloat -> IO ()
llmsg_add_f32 :: CString -> CFloat -> IO ()
llmsg_add_f32 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddF32 ms name (realToFrac val)) False; pure ()

-- | Add an F64 variable.
foreign export ccall llmsg_add_f64 :: CString -> CDouble -> IO ()
llmsg_add_f64 :: CString -> CDouble -> IO ()
llmsg_add_f64 cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddF64 ms name (realToFrac val)) False; pure ()

-- | Add a BOOL variable.
foreign export ccall llmsg_add_bool :: CString -> CInt -> IO ()
llmsg_add_bool :: CString -> CInt -> IO ()
llmsg_add_bool cstr val = do
  name <- peekCString cstr
  _ <- withMS (\ms -> msAddBool ms name (val /= 0)) False; pure ()

-- | Add a string variable.
foreign export ccall llmsg_add_string :: CString -> CString -> IO ()
llmsg_add_string :: CString -> CString -> IO ()
llmsg_add_string nameStr valStr = do
  name <- peekCString nameStr
  val <- peekCString valStr
  _ <- withMS (\ms -> msAddString ms name val) False; pure ()

-- | Add a UUID variable (from 16 raw bytes).
foreign export ccall llmsg_add_uuid :: CString -> Ptr Word8 -> IO ()
llmsg_add_uuid :: CString -> Ptr Word8 -> IO ()
llmsg_add_uuid nameStr uuidPtr = do
  name <- peekCString nameStr
  bytes <- peekArray 16 uuidPtr
  -- BUG-A6-025: actually convert the 16 raw bytes to LLUUID instead of
  -- discarding them and passing nullUUID. Prior code silently zeroed
  -- every outbound UUID field whose value came in via this FFI entry —
  -- any message-field add-UUID call went to the wire as the null UUID,
  -- masking caller bugs and producing malformed messages where the
  -- receiving handler expected a real ID.
  let uuid = maybe nullUUID id (uuidFromBytes (BS.pack bytes))
  _ <- withMS (\ms -> msAddUUID ms name uuid) False; pure ()

-- | Add a UUID variable from string.
foreign export ccall llmsg_add_uuid_string :: CString -> CString -> IO ()
llmsg_add_uuid_string :: CString -> CString -> IO ()
llmsg_add_uuid_string nameStr uuidStr = do
  name <- peekCString nameStr
  str <- peekCString uuidStr
  let uuid = case uuidFromString str of
               Just u  -> u
               Nothing -> nullUUID
  _ <- withMS (\ms -> msAddUUID ms name uuid) False; pure ()

-- | Add Vector3 (3 floats).
foreign export ccall llmsg_add_vector3 :: CString -> Ptr CFloat -> IO ()
llmsg_add_vector3 :: CString -> Ptr CFloat -> IO ()
llmsg_add_vector3 nameStr vecPtr = do
  name <- peekCString nameStr
  x <- peekElemOff vecPtr 0
  y <- peekElemOff vecPtr 1
  z <- peekElemOff vecPtr 2
  _ <- withMS (\ms -> msAddVector3 ms name (realToFrac x, realToFrac y, realToFrac z)) False; pure ()

-- | Add Quaternion (4 floats: x,y,z,w).
foreign export ccall llmsg_add_quat :: CString -> Ptr CFloat -> IO ()
llmsg_add_quat :: CString -> Ptr CFloat -> IO ()
llmsg_add_quat nameStr quatPtr = do
  name <- peekCString nameStr
  x <- peekElemOff quatPtr 0
  y <- peekElemOff quatPtr 1
  z <- peekElemOff quatPtr 2
  -- w is derived from unit constraint; msAddQuaternion takes (x,y,z) only
  _ <- withMS (\ms -> msAddQuaternion ms name (realToFrac x, realToFrac y, realToFrac z)) False; pure ()

-- | Add binary data.
foreign export ccall llmsg_add_binary :: CString -> Ptr Word8 -> CInt -> IO ()
llmsg_add_binary :: CString -> Ptr Word8 -> CInt -> IO ()
llmsg_add_binary nameStr dataPtr len = do
  name <- peekCString nameStr
  bytes <- peekArray (fromIntegral len) dataPtr
  _ <- withMS (\ms -> msAddBinaryData ms name (BS.pack bytes)) False; pure ()

-- ============================================================
-- Message Reading (receive path)
-- ============================================================

-- | Get U8 from received message.
foreign export ccall llmsg_get_u8 :: CString -> CString -> CInt -> IO Word8
llmsg_get_u8 :: CString -> CString -> CInt -> IO Word8
llmsg_get_u8 blockStr varStr blockIdx = do
  block <- peekCString blockStr
  var <- peekCString varStr
  r <- withMS (\ms -> msGetU8 ms block var (fromIntegral blockIdx)) Nothing
  pure (maybe 0 id r)

-- | Get U32 from received message.
foreign export ccall llmsg_get_u32 :: CString -> CString -> CInt -> IO Word32
llmsg_get_u32 :: CString -> CString -> CInt -> IO Word32
llmsg_get_u32 blockStr varStr blockIdx = do
  block <- peekCString blockStr
  var <- peekCString varStr
  r <- withMS (\ms -> msGetU32 ms block var (fromIntegral blockIdx)) Nothing
  pure (maybe 0 id r)

-- | Get S32 from received message.
foreign export ccall llmsg_get_s32 :: CString -> CString -> CInt -> IO Int32
llmsg_get_s32 :: CString -> CString -> CInt -> IO Int32
llmsg_get_s32 blockStr varStr blockIdx = do
  block <- peekCString blockStr
  var <- peekCString varStr
  r <- withMS (\ms -> msGetS32 ms block var (fromIntegral blockIdx)) Nothing
  pure (maybe 0 id r)

-- | Get F32 from received message.
foreign export ccall llmsg_get_f32 :: CString -> CString -> CInt -> IO CFloat
llmsg_get_f32 :: CString -> CString -> CInt -> IO CFloat
llmsg_get_f32 blockStr varStr blockIdx = do
  block <- peekCString blockStr
  var <- peekCString varStr
  r <- withMS (\ms -> msGetF32 ms block var (fromIntegral blockIdx)) Nothing
  pure (realToFrac (maybe 0.0 id r))

-- | Get UUID from received message. Writes 16 bytes to output buffer.
foreign export ccall llmsg_get_uuid :: CString -> CString -> CInt -> Ptr Word8 -> IO ()
llmsg_get_uuid :: CString -> CString -> CInt -> Ptr Word8 -> IO ()
llmsg_get_uuid blockStr varStr blockIdx outPtr = do
  block <- peekCString blockStr
  var <- peekCString varStr
  r <- withMS (\ms -> msGetUUID ms block var (fromIntegral blockIdx)) Nothing
  let uuid = maybe nullUUID id r
  let bs = uuidBytes uuid
  if BS.length bs >= 16
    then pokeArray outPtr (BS.unpack (BS.take 16 bs))
    else pokeArray outPtr (replicate 16 0)

-- | Get string from received message. Caller must free returned string.
foreign export ccall llmsg_get_string :: CString -> CString -> CInt -> IO CString
llmsg_get_string :: CString -> CString -> CInt -> IO CString
llmsg_get_string blockStr varStr blockIdx = do
  block <- peekCString blockStr
  var <- peekCString varStr
  r <- withMS (\ms -> msGetString ms block var (fromIntegral blockIdx)) Nothing
  newCString (maybe "" id r)

-- | Get BOOL from received message.
foreign export ccall llmsg_get_bool :: CString -> CString -> CInt -> IO CInt
llmsg_get_bool :: CString -> CString -> CInt -> IO CInt
llmsg_get_bool blockStr varStr blockIdx = do
  block <- peekCString blockStr
  var <- peekCString varStr
  r <- withMS (\ms -> msGetBool ms block var (fromIntegral blockIdx)) Nothing
  pure (if maybe False id r then 1 else 0)

-- | Get number of blocks with given name in received message.
foreign export ccall llmsg_get_number_of_blocks :: CString -> IO CInt
llmsg_get_number_of_blocks :: CString -> IO CInt
llmsg_get_number_of_blocks blockStr = do
  block <- peekCString blockStr
  withMS (\ms -> do
    mIn <- readIORef (msCurrentIn ms)
    case mIn of
      Just md -> case Map.lookup block (mdBlocks md) of
        Just blocks -> pure (fromIntegral (length blocks))
        Nothing     -> pure 0
      Nothing -> pure 0
    ) 0

-- | Get the sender host as "a.b.c.d:port". Caller must free.
foreign export ccall llmsg_get_sender :: IO CString
llmsg_get_sender :: IO CString
llmsg_get_sender = do
  host <- withMS (\ms -> readIORef (msCurrentSender ms)) nullHost
  newCString (hostToString host)

-- | Get sender IP as U32.
foreign export ccall llmsg_get_sender_ip :: IO Word32
llmsg_get_sender_ip :: IO Word32
llmsg_get_sender_ip =
  withMS (\ms -> hostIP <$> readIORef (msCurrentSender ms)) 0

-- | Get sender port as U16.
foreign export ccall llmsg_get_sender_port :: IO Word16
llmsg_get_sender_port :: IO Word16
llmsg_get_sender_port =
  withMS (\ms -> hostPort <$> readIORef (msCurrentSender ms)) 0

-- ============================================================
-- Handler Registration
-- ============================================================

-- | Register a message handler callback (function pointer from C).
-- The C function receives the message name as a const char*.
foreign export ccall llmsg_set_handler :: CString -> FunPtr (CString -> IO ()) -> IO ()
llmsg_set_handler :: CString -> FunPtr (CString -> IO ()) -> IO ()
llmsg_set_handler nameStr _handlerFP = do
  name <- peekCString nameStr
  -- Store a wrapper handler that calls back to C via the function pointer
  -- For now, register a no-op handler (actual callback dispatch requires
  -- dynamic foreign pointer wrapping)
  withMS (\ms -> msSetHandler ms name (\_ -> pure ())) ()

-- ============================================================
-- Circuit Management
-- ============================================================

-- | Enable a circuit to a host.
-- @void llmsg_enable_circuit(uint32_t ip, uint16_t port, uint32_t circuit_code)@
foreign export ccall llmsg_enable_circuit :: Word32 -> Word16 -> Word32 -> IO ()
llmsg_enable_circuit :: Word32 -> Word16 -> Word32 -> IO ()
llmsg_enable_circuit ip port circuitCode = do
  let host = LLHost ip port
  withMS (\ms -> msEnableCircuit ms host circuitCode) ()

-- | Disable a circuit to a host.
foreign export ccall llmsg_disable_circuit :: Word32 -> Word16 -> IO ()
llmsg_disable_circuit :: Word32 -> Word16 -> IO ()
llmsg_disable_circuit ip port = do
  let host = LLHost ip port
  withMS (\ms -> msDisableCircuit ms host) ()

-- ============================================================
-- Host Operations
-- ============================================================

-- | Create a host from IP and port. Returns packed U64 handle.
foreign export ccall llhost_create :: Word32 -> Word16 -> IO Word64
llhost_create :: Word32 -> Word16 -> IO Word64
llhost_create ip port = pure (fromIntegral ip * 65536 + fromIntegral port)

-- | Format host as "a.b.c.d:port" string. Caller must free.
foreign export ccall llhost_to_string :: Word32 -> Word16 -> IO CString
llhost_to_string :: Word32 -> Word16 -> IO CString
llhost_to_string ip port = newCString (hostToString (LLHost ip port))

-- | Check if host is valid (non-null).
foreign export ccall llhost_is_ok :: Word32 -> Word16 -> IO CInt
llhost_is_ok :: Word32 -> Word16 -> IO CInt
llhost_is_ok ip port = pure (if hostIsOk (LLHost ip port) then 1 else 0)

-- ============================================================
-- Message State Queries
-- ============================================================

-- | Get the name of the current outgoing message. Caller must free.
foreign export ccall llmsg_get_current_msg_name :: IO CString
llmsg_get_current_msg_name :: IO CString
llmsg_get_current_msg_name = do
  name <- withMS (\ms -> msGetCurrentMsgName ms) Nothing
  case name of
    Just n  -> newCString n
    Nothing -> newCString ""

-- | Check if a message is currently being built.
foreign export ccall llmsg_is_building :: IO CInt
llmsg_is_building :: IO CInt
llmsg_is_building = do
  built <- withMS (\ms -> msIsMessageBuilt ms) False
  pure (if built then 1 else 0)

-- | Get the current message size in bytes.
foreign export ccall llmsg_get_message_size :: IO CInt
llmsg_get_message_size :: IO CInt
llmsg_get_message_size = do
  sz <- withMS (\ms -> msGetMessageSize ms) 0
  pure (fromIntegral sz)

-- | Free a C string allocated by llmsg_* functions.
foreign export ccall llmsg_free_string :: CString -> IO ()
llmsg_free_string :: CString -> IO ()
llmsg_free_string ptr = if ptr == nullPtr then pure () else free ptr
