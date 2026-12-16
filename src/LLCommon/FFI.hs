{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llcommon — drop-in replacement for Firestorm's llcommon.lib
module LLCommon.FFI where

import Foreign.C.Types
import Foreign.C.String
import Foreign.Ptr
import Foreign.Storable
import Foreign.Marshal.Array
import Foreign.Marshal.Alloc
import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Map.Strict as Map
-- Data.Vector not needed in FFI layer
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID
import LLCommon.LLSD
import LLCommon.LLSDSerialize
import LLCommon.AssetType (LLAssetType, assetTypeName)

-- ============================================================
-- Global state for opaque handle management
-- ============================================================

-- LLUUID handles: stored in a global map keyed by handle ID
{-# NOINLINE nextHandle #-}
nextHandle :: IORef Word64
nextHandle = unsafePerformIO (newIORef 1)

{-# NOINLINE uuidStore #-}
uuidStore :: IORef (Map.Map Word64 LLUUID)
uuidStore = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE llsdStore #-}
llsdStore :: IORef (Map.Map Word64 LLSD)
llsdStore = unsafePerformIO (newIORef Map.empty)

allocHandle :: IO Word64
allocHandle = do
  h <- readIORef nextHandle
  modifyIORef' nextHandle (+1)
  pure h

-- ============================================================
-- UUID FFI
-- ============================================================

-- | Create a null UUID. Returns handle.
foreign export ccall lluuid_create_null :: IO Word64
lluuid_create_null :: IO Word64
lluuid_create_null = do
  h <- allocHandle
  modifyIORef' uuidStore (Map.insert h nullUUID)
  pure h

-- | Create UUID from 16 raw bytes.
foreign export ccall lluuid_create_from_bytes :: Ptr Word8 -> IO Word64
lluuid_create_from_bytes :: Ptr Word8 -> IO Word64
lluuid_create_from_bytes ptr = do
  bytes <- peekArray 16 ptr
  let uuid = case uuidFromBytes (BS.pack bytes) of
        Just u  -> u
        Nothing -> nullUUID
  h <- allocHandle
  modifyIORef' uuidStore (Map.insert h uuid)
  pure h

-- | Create UUID from string (36-char dashed hex).
foreign export ccall lluuid_create_from_string :: CString -> IO Word64
lluuid_create_from_string :: CString -> IO Word64
lluuid_create_from_string cstr = do
  str <- peekCString cstr
  let uuid = case uuidFromString str of
        Just u  -> u
        Nothing -> nullUUID
  h <- allocHandle
  modifyIORef' uuidStore (Map.insert h uuid)
  pure h

-- | Generate a random UUID.
foreign export ccall lluuid_generate :: IO Word64
lluuid_generate :: IO Word64
lluuid_generate = do
  uuid <- generateUUID
  h <- allocHandle
  modifyIORef' uuidStore (Map.insert h uuid)
  pure h

-- | Destroy a UUID handle.
foreign export ccall lluuid_destroy :: Word64 -> IO ()
lluuid_destroy :: Word64 -> IO ()
lluuid_destroy h = modifyIORef' uuidStore (Map.delete h)

-- | Check if UUID is null.
foreign export ccall lluuid_is_null :: Word64 -> IO CInt
lluuid_is_null :: Word64 -> IO CInt
lluuid_is_null h = do
  store <- readIORef uuidStore
  case Map.lookup h store of
    Just u  -> pure (if isNull u then 1 else 0)
    Nothing -> pure 1

-- | Write UUID string to buffer (37 bytes including null terminator).
foreign export ccall lluuid_to_string :: Word64 -> CString -> IO ()
lluuid_to_string :: Word64 -> CString -> IO ()
lluuid_to_string h outBuf = do
  store <- readIORef uuidStore
  case Map.lookup h store of
    Just u -> do
      let s = uuidToString u
      pokeArray outBuf (map castCharToCChar s ++ [0])
    Nothing -> do
      let s = uuidToString nullUUID
      pokeArray outBuf (map castCharToCChar s ++ [0])

-- | Copy UUID raw bytes to buffer (16 bytes).
foreign export ccall lluuid_get_bytes :: Word64 -> Ptr Word8 -> IO ()
lluuid_get_bytes :: Word64 -> Ptr Word8 -> IO ()
lluuid_get_bytes h outBuf = do
  store <- readIORef uuidStore
  case Map.lookup h store of
    Just u -> BSU.unsafeUseAsCStringLen (uuidBytes u) $ \(p, _) ->
      copyArray outBuf (castPtr p) 16
    Nothing -> pokeArray outBuf (replicate 16 0)

-- | Get CRC32 of UUID.
foreign export ccall lluuid_get_crc32 :: Word64 -> IO Word32
lluuid_get_crc32 :: Word64 -> IO Word32
lluuid_get_crc32 h = do
  store <- readIORef uuidStore
  case Map.lookup h store of
    Just u  -> pure (getCRC32 u)
    Nothing -> pure 0

-- | Compare two UUIDs. Returns -1, 0, or 1.
foreign export ccall lluuid_compare :: Word64 -> Word64 -> IO CInt
lluuid_compare :: Word64 -> Word64 -> IO CInt
lluuid_compare h1 h2 = do
  store <- readIORef uuidStore
  let u1 = Map.findWithDefault nullUUID h1 store
      u2 = Map.findWithDefault nullUUID h2 store
  pure $ case compare u1 u2 of
    LT -> -1
    EQ -> 0
    GT -> 1

-- | XOR two UUIDs, returns new handle.
foreign export ccall lluuid_xor :: Word64 -> Word64 -> IO Word64
lluuid_xor :: Word64 -> Word64 -> IO Word64
lluuid_xor h1 h2 = do
  store <- readIORef uuidStore
  let u1 = Map.findWithDefault nullUUID h1 store
      u2 = Map.findWithDefault nullUUID h2 store
      result = uuidXor u1 u2
  h <- allocHandle
  modifyIORef' uuidStore (Map.insert h result)
  pure h

-- | MD5 combine two UUIDs, returns new handle.
foreign export ccall lluuid_combine :: Word64 -> Word64 -> IO Word64
lluuid_combine :: Word64 -> Word64 -> IO Word64
lluuid_combine h1 h2 = do
  store <- readIORef uuidStore
  let u1 = Map.findWithDefault nullUUID h1 store
      u2 = Map.findWithDefault nullUUID h2 store
      result = uuidCombine u1 u2
  h <- allocHandle
  modifyIORef' uuidStore (Map.insert h result)
  pure h

-- ============================================================
-- LLSD FFI
-- ============================================================

-- | Create undefined LLSD. Returns handle.
foreign export ccall llsd_create_undef :: IO Word64
llsd_create_undef :: IO Word64
llsd_create_undef = do
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h LLSDUndefined)
  pure h

-- | Create boolean LLSD.
foreign export ccall llsd_create_bool :: CInt -> IO Word64
llsd_create_bool :: CInt -> IO Word64
llsd_create_bool b = do
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h (LLSDBool (b /= 0)))
  pure h

-- | Create integer LLSD.
foreign export ccall llsd_create_integer :: Int32 -> IO Word64
llsd_create_integer :: Int32 -> IO Word64
llsd_create_integer i = do
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h (LLSDInteger i))
  pure h

-- | Create real LLSD.
foreign export ccall llsd_create_real :: CDouble -> IO Word64
llsd_create_real :: CDouble -> IO Word64
llsd_create_real r = do
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h (LLSDReal (realToFrac r)))
  pure h

-- | Create string LLSD.
foreign export ccall llsd_create_string :: CString -> IO Word64
llsd_create_string :: CString -> IO Word64
llsd_create_string cstr = do
  str <- peekCString cstr
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h (LLSDString str))
  pure h

-- | Destroy LLSD handle.
foreign export ccall llsd_destroy :: Word64 -> IO ()
llsd_destroy :: Word64 -> IO ()
llsd_destroy h = modifyIORef' llsdStore (Map.delete h)

-- | Get LLSD type tag (returns enum value matching C++ LLSD::Type).
foreign export ccall llsd_get_type :: Word64 -> IO CInt
llsd_get_type :: Word64 -> IO CInt
llsd_get_type h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> pure (fromIntegral (fromEnum (llsdType v)))
    Nothing -> pure 0  -- TypeUndefined

-- | Get LLSD as boolean.
foreign export ccall llsd_as_boolean :: Word64 -> IO CInt
llsd_as_boolean :: Word64 -> IO CInt
llsd_as_boolean h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> pure (if asBoolean v then 1 else 0)
    Nothing -> pure 0

-- | Get LLSD as integer.
foreign export ccall llsd_as_integer :: Word64 -> IO Int32
llsd_as_integer :: Word64 -> IO Int32
llsd_as_integer h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> pure (asInteger v)
    Nothing -> pure 0

-- | Get LLSD as real.
foreign export ccall llsd_as_real :: Word64 -> IO CDouble
llsd_as_real :: Word64 -> IO CDouble
llsd_as_real h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> pure (realToFrac (asReal v))
    Nothing -> pure 0.0

-- | Get LLSD as string. Caller must free the returned string.
foreign export ccall llsd_as_string :: Word64 -> IO CString
llsd_as_string :: Word64 -> IO CString
llsd_as_string h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> newCString (asString v)
    Nothing -> newCString ""

-- | Serialize LLSD to binary format. Returns pointer and sets length.
foreign export ccall llsd_serialize_binary :: Word64 -> Ptr CInt -> IO (Ptr Word8)
llsd_serialize_binary :: Word64 -> Ptr CInt -> IO (Ptr Word8)
llsd_serialize_binary h lenPtr = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v -> do
      let bs = serializeBinary v
      poke lenPtr (fromIntegral (BS.length bs))
      ptr <- mallocArray (BS.length bs)
      BSU.unsafeUseAsCStringLen bs $ \(src, len) ->
        copyArray ptr (castPtr src) len
      pure ptr
    Nothing -> do
      poke lenPtr 0
      pure nullPtr

-- | Deserialize binary LLSD. Returns handle.
foreign export ccall llsd_deserialize_binary :: Ptr Word8 -> CInt -> IO Word64
llsd_deserialize_binary :: Ptr Word8 -> CInt -> IO Word64
llsd_deserialize_binary ptr len = do
  bytes <- peekArray (fromIntegral len) ptr
  let bs = BS.pack bytes
  case deserializeBinary bs of
    Right val -> do
      h <- allocHandle
      modifyIORef' llsdStore (Map.insert h val)
      pure h
    Left _ -> do
      h <- allocHandle
      modifyIORef' llsdStore (Map.insert h LLSDUndefined)
      pure h

-- ============================================================
-- LLSD Map Operations
-- ============================================================

-- | Create empty LLSD map. Returns handle.
foreign export ccall llsd_create_map :: IO Word64
llsd_create_map :: IO Word64
llsd_create_map = do
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h llsdEmptyMap)
  pure h

-- | Create empty LLSD array. Returns handle.
foreign export ccall llsd_create_array :: IO Word64
llsd_create_array :: IO Word64
llsd_create_array = do
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h llsdEmptyArray)
  pure h

-- | Check if LLSD map has key. Returns 1 if present, 0 if not.
foreign export ccall llsd_map_has :: Word64 -> CString -> IO CInt
llsd_map_has :: Word64 -> CString -> IO CInt
llsd_map_has h keyStr = do
  store <- readIORef llsdStore
  key <- peekCString keyStr
  case Map.lookup h store of
    Just v  -> pure (if mapHas key v then 1 else 0)
    Nothing -> pure 0

-- | Get value from LLSD map by key. Returns new handle.
foreign export ccall llsd_map_get :: Word64 -> CString -> IO Word64
llsd_map_get :: Word64 -> CString -> IO Word64
llsd_map_get h keyStr = do
  store <- readIORef llsdStore
  key <- peekCString keyStr
  let val = case Map.lookup h store of
              Just v  -> mapGet key v
              Nothing -> LLSDUndefined
  nh <- allocHandle
  modifyIORef' llsdStore (Map.insert nh val)
  pure nh

-- | Insert key-value pair into LLSD map. Modifies the map in-place (by handle).
foreign export ccall llsd_map_insert :: Word64 -> CString -> Word64 -> IO ()
llsd_map_insert :: Word64 -> CString -> Word64 -> IO ()
llsd_map_insert mapH keyStr valH = do
  store <- readIORef llsdStore
  key <- peekCString keyStr
  let m = Map.findWithDefault llsdEmptyMap mapH store
      v = Map.findWithDefault LLSDUndefined valH store
  modifyIORef' llsdStore (Map.insert mapH (mapInsert key v m))

-- | Erase key from LLSD map.
foreign export ccall llsd_map_erase :: Word64 -> CString -> IO ()
llsd_map_erase :: Word64 -> CString -> IO ()
llsd_map_erase h keyStr = do
  store <- readIORef llsdStore
  key <- peekCString keyStr
  case Map.lookup h store of
    Just v  -> modifyIORef' llsdStore (Map.insert h (mapErase key v))
    Nothing -> pure ()

-- | Get map size.
foreign export ccall llsd_map_size :: Word64 -> IO CInt
llsd_map_size :: Word64 -> IO CInt
llsd_map_size h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> pure (fromIntegral (mapSize v))
    Nothing -> pure 0

-- ============================================================
-- LLSD Array Operations
-- ============================================================

-- | Get element from LLSD array by index. Returns new handle.
foreign export ccall llsd_array_get :: Word64 -> CInt -> IO Word64
llsd_array_get :: Word64 -> CInt -> IO Word64
llsd_array_get h idx = do
  store <- readIORef llsdStore
  let val = case Map.lookup h store of
              Just v  -> arrayGet (fromIntegral idx) v
              Nothing -> LLSDUndefined
  nh <- allocHandle
  modifyIORef' llsdStore (Map.insert nh val)
  pure nh

-- | Append value to LLSD array.
foreign export ccall llsd_array_append :: Word64 -> Word64 -> IO ()
llsd_array_append :: Word64 -> Word64 -> IO ()
llsd_array_append arrH valH = do
  store <- readIORef llsdStore
  let arr = Map.findWithDefault llsdEmptyArray arrH store
      val = Map.findWithDefault LLSDUndefined valH store
  modifyIORef' llsdStore (Map.insert arrH (arrayAppend val arr))

-- | Get array size.
foreign export ccall llsd_array_size :: Word64 -> IO CInt
llsd_array_size :: Word64 -> IO CInt
llsd_array_size h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> pure (fromIntegral (arraySize v))
    Nothing -> pure 0

-- ============================================================
-- LLSD UUID / Date operations
-- ============================================================

-- | Create LLSD from UUID handle.
foreign export ccall llsd_create_uuid :: Word64 -> IO Word64
llsd_create_uuid :: Word64 -> IO Word64
llsd_create_uuid uuidH = do
  uStore <- readIORef uuidStore
  let uuid = Map.findWithDefault nullUUID uuidH uStore
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h (LLSDUUID uuid))
  pure h

-- | Get UUID from LLSD. Returns UUID handle.
foreign export ccall llsd_as_uuid :: Word64 -> IO Word64
llsd_as_uuid :: Word64 -> IO Word64
llsd_as_uuid h = do
  store <- readIORef llsdStore
  let uuid = case Map.lookup h store of
               Just v  -> asUUID v
               Nothing -> nullUUID
  uh <- allocHandle
  modifyIORef' uuidStore (Map.insert uh uuid)
  pure uh

-- | Create LLSD date from seconds since epoch.
foreign export ccall llsd_create_date :: CDouble -> IO Word64
llsd_create_date :: CDouble -> IO Word64
llsd_create_date secs = do
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h (LLSDDate (LLDate (realToFrac secs))))
  pure h

-- | Create LLSD URI.
foreign export ccall llsd_create_uri :: CString -> IO Word64
llsd_create_uri :: CString -> IO Word64
llsd_create_uri cstr = do
  str <- peekCString cstr
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h (LLSDURI str))
  pure h

-- | Create LLSD binary from raw bytes.
foreign export ccall llsd_create_binary :: Ptr Word8 -> CInt -> IO Word64
llsd_create_binary :: Ptr Word8 -> CInt -> IO Word64
llsd_create_binary ptr len = do
  bytes <- peekArray (fromIntegral len) ptr
  h <- allocHandle
  modifyIORef' llsdStore (Map.insert h (LLSDBinary (BS.pack bytes)))
  pure h

-- | Check if LLSD is defined.
foreign export ccall llsd_is_defined :: Word64 -> IO CInt
llsd_is_defined :: Word64 -> IO CInt
llsd_is_defined h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> pure (if isDefined v then 1 else 0)
    Nothing -> pure 0

-- | Serialize LLSD to XML format. Caller must free returned string.
foreign export ccall llsd_serialize_xml :: Word64 -> IO CString
llsd_serialize_xml :: Word64 -> IO CString
llsd_serialize_xml h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> newCString (BS8.unpack (serializeXML v))
    Nothing -> newCString ""

-- | Serialize LLSD to notation format. Caller must free returned string.
foreign export ccall llsd_serialize_notation :: Word64 -> IO CString
llsd_serialize_notation :: Word64 -> IO CString
llsd_serialize_notation h = do
  store <- readIORef llsdStore
  case Map.lookup h store of
    Just v  -> newCString (BS8.unpack (serializeNotation v))
    Nothing -> newCString ""

-- | Free a C string allocated by llsd_as_string / llsd_serialize_*.
foreign export ccall llcommon_free_string :: CString -> IO ()
llcommon_free_string :: CString -> IO ()
llcommon_free_string ptr = if ptr == nullPtr then pure () else free ptr

-- ============================================================
-- LLDate FFI
-- ============================================================

{-# NOINLINE dateStore #-}
dateStore :: IORef (Map.Map Word64 LLDate)
dateStore = unsafePerformIO (newIORef Map.empty)

-- | Create LLDate from seconds since epoch.
foreign export ccall lldate_create :: CDouble -> IO Word64
lldate_create :: CDouble -> IO Word64
lldate_create secs = do
  h <- allocHandle
  modifyIORef' dateStore (Map.insert h (LLDate (realToFrac secs)))
  pure h

-- | Get seconds since epoch from LLDate handle.
foreign export ccall lldate_seconds_since_epoch :: Word64 -> IO CDouble
lldate_seconds_since_epoch :: Word64 -> IO CDouble
lldate_seconds_since_epoch h = do
  store <- readIORef dateStore
  case Map.lookup h store of
    Just (LLDate d) -> pure (realToFrac d)
    Nothing         -> pure 0.0

-- | Check if LLDate is null (epoch).
foreign export ccall lldate_is_null :: Word64 -> IO CInt
lldate_is_null :: Word64 -> IO CInt
lldate_is_null h = do
  store <- readIORef dateStore
  case Map.lookup h store of
    Just (LLDate d) -> pure (if d == 0.0 then 1 else 0)
    Nothing         -> pure 1

-- | Destroy a LLDate handle.
foreign export ccall lldate_destroy :: Word64 -> IO ()
lldate_destroy :: Word64 -> IO ()
lldate_destroy h = modifyIORef' dateStore (Map.delete h)

-- ============================================================
-- Asset Type FFI
-- ============================================================

-- | Look up asset type name from enum value (S32 on C side, Int8 internally).
-- Caller must free returned string.
foreign export ccall llasset_type_name :: Int32 -> IO CString
llasset_type_name :: Int32 -> IO CString
llasset_type_name at = newCString (assetTypeName (fromIntegral at :: LLAssetType))
