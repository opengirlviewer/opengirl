-- | LLDataPacker replacement — binary data packing/unpacking.
-- Used for serializing prim data, texture entries, particle systems, etc.
-- Provides both a mutable packer (for incremental building) and pure encode/decode.
module LLMessage.DataPacker
  ( -- * Data Packer (mutable, for building messages)
    DataPacker
  , newDataPacker
  , packerFromByteString
  , packerToByteString
  , packerReset
  , packerSize
    -- * Pack operations
  , packU8, packU16, packU32, packU64
  , packS8, packS16, packS32
  , packF32, packF64
  , packBool
  , packString
  , packBinaryData
  , packUUID
    -- * Unpack operations
  , unpackU8, unpackU16, unpackU32, unpackU64
  , unpackS8, unpackS16, unpackS32
  , unpackF32, unpackF64
  , unpackBool
  , unpackString
  , unpackBinaryData
  , unpackUUID
  ) where

import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Int (Int8, Int16, Int32)
import Data.Bits (shiftL, shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (chr, ord)
import GHC.Float (castFloatToWord32, castWord32ToFloat,
                  castDoubleToWord64, castWord64ToDouble)

import LLCommon.UUID (LLUUID(..), nullUUID, uuidBytes, uuidFromBytes)

-- | Mutable data packer with read/write cursors.
data DataPacker = DataPacker
  { dpBuffer :: !(IORef ByteString)  -- accumulated data
  , dpReadPos :: !(IORef Int)        -- current read position
  }

newDataPacker :: IO DataPacker
newDataPacker = DataPacker <$> newIORef BS.empty <*> newIORef 0

packerFromByteString :: ByteString -> IO DataPacker
packerFromByteString bs = DataPacker <$> newIORef bs <*> newIORef 0

packerToByteString :: DataPacker -> IO ByteString
packerToByteString dp = readIORef (dpBuffer dp)

packerReset :: DataPacker -> IO ()
packerReset dp = do
  writeIORef (dpBuffer dp) BS.empty
  writeIORef (dpReadPos dp) 0

packerSize :: DataPacker -> IO Int
packerSize dp = BS.length <$> readIORef (dpBuffer dp)

-- ============================================================
-- Pack operations (append to buffer, little-endian)
-- ============================================================

packU8 :: DataPacker -> Word8 -> IO ()
packU8 dp v = modifyIORef' (dpBuffer dp) (`BS.append` BS.singleton v)

packU16 :: DataPacker -> Word16 -> IO ()
packU16 dp v = modifyIORef' (dpBuffer dp) (`BS.append` BS.pack
  [ fromIntegral (v .&. 0xFF)
  , fromIntegral ((v `shiftR` 8) .&. 0xFF) ])

packU32 :: DataPacker -> Word32 -> IO ()
packU32 dp v = modifyIORef' (dpBuffer dp) (`BS.append` BS.pack
  [ fromIntegral (v .&. 0xFF)
  , fromIntegral ((v `shiftR` 8) .&. 0xFF)
  , fromIntegral ((v `shiftR` 16) .&. 0xFF)
  , fromIntegral ((v `shiftR` 24) .&. 0xFF) ])

packU64 :: DataPacker -> Word64 -> IO ()
packU64 dp v = modifyIORef' (dpBuffer dp) (`BS.append` BS.pack
  [ fromIntegral (v .&. 0xFF)
  , fromIntegral ((v `shiftR` 8) .&. 0xFF)
  , fromIntegral ((v `shiftR` 16) .&. 0xFF)
  , fromIntegral ((v `shiftR` 24) .&. 0xFF)
  , fromIntegral ((v `shiftR` 32) .&. 0xFF)
  , fromIntegral ((v `shiftR` 40) .&. 0xFF)
  , fromIntegral ((v `shiftR` 48) .&. 0xFF)
  , fromIntegral ((v `shiftR` 56) .&. 0xFF) ])

packS8 :: DataPacker -> Int8 -> IO ()
packS8 dp v = packU8 dp (fromIntegral v)

packS16 :: DataPacker -> Int16 -> IO ()
packS16 dp v = packU16 dp (fromIntegral v)

packS32 :: DataPacker -> Int32 -> IO ()
packS32 dp v = packU32 dp (fromIntegral v)

packF32 :: DataPacker -> Float -> IO ()
packF32 dp v = packU32 dp (floatToWord32 v)

packF64 :: DataPacker -> Double -> IO ()
packF64 dp v = packU64 dp (doubleToWord64 v)

packBool :: DataPacker -> Bool -> IO ()
packBool dp b = packU8 dp (if b then 1 else 0)

-- | Pack a null-terminated string. Writes length (U16) + chars + null.
packString :: DataPacker -> String -> IO ()
packString dp s = do
  let bs = BS.pack (map (fromIntegral . ord) s ++ [0])
  packU16 dp (fromIntegral (BS.length bs))
  modifyIORef' (dpBuffer dp) (`BS.append` bs)

-- | Pack binary data with length prefix (S32).
packBinaryData :: DataPacker -> ByteString -> IO ()
packBinaryData dp bs = do
  packS32 dp (fromIntegral (BS.length bs))
  modifyIORef' (dpBuffer dp) (`BS.append` bs)

-- | Pack a UUID (16 raw bytes).
packUUID :: DataPacker -> LLUUID -> IO ()
packUUID dp uuid = modifyIORef' (dpBuffer dp) (`BS.append` uuidBytes uuid)

-- ============================================================
-- Unpack operations (read from buffer, little-endian)
-- ============================================================

readBytes :: DataPacker -> Int -> IO ByteString
readBytes dp n = do
  buf <- readIORef (dpBuffer dp)
  pos <- readIORef (dpReadPos dp)
  let chunk = BS.take n (BS.drop pos buf)
  writeIORef (dpReadPos dp) (pos + n)
  pure chunk

unpackU8 :: DataPacker -> IO Word8
unpackU8 dp = do
  bs <- readBytes dp 1
  pure $ if BS.null bs then 0 else BS.index bs 0

unpackU16 :: DataPacker -> IO Word16
unpackU16 dp = do
  bs <- readBytes dp 2
  pure $ if BS.length bs < 2 then 0
    else fromIntegral (BS.index bs 0)
       + fromIntegral (BS.index bs 1) `shiftL` 8

unpackU32 :: DataPacker -> IO Word32
unpackU32 dp = do
  bs <- readBytes dp 4
  pure $ if BS.length bs < 4 then 0
    else fromIntegral (BS.index bs 0)
       + fromIntegral (BS.index bs 1) `shiftL` 8
       + fromIntegral (BS.index bs 2) `shiftL` 16
       + fromIntegral (BS.index bs 3) `shiftL` 24

unpackU64 :: DataPacker -> IO Word64
unpackU64 dp = do
  bs <- readBytes dp 8
  pure $ if BS.length bs < 8 then 0
    else fromIntegral (BS.index bs 0)
       + fromIntegral (BS.index bs 1) `shiftL` 8
       + fromIntegral (BS.index bs 2) `shiftL` 16
       + fromIntegral (BS.index bs 3) `shiftL` 24
       + fromIntegral (BS.index bs 4) `shiftL` 32
       + fromIntegral (BS.index bs 5) `shiftL` 40
       + fromIntegral (BS.index bs 6) `shiftL` 48
       + fromIntegral (BS.index bs 7) `shiftL` 56

unpackS8 :: DataPacker -> IO Int8
unpackS8 dp = fromIntegral <$> unpackU8 dp

unpackS16 :: DataPacker -> IO Int16
unpackS16 dp = fromIntegral <$> unpackU16 dp

unpackS32 :: DataPacker -> IO Int32
unpackS32 dp = fromIntegral <$> unpackU32 dp

unpackF32 :: DataPacker -> IO Float
unpackF32 dp = word32ToFloat <$> unpackU32 dp

unpackF64 :: DataPacker -> IO Double
unpackF64 dp = word64ToDouble <$> unpackU64 dp

unpackBool :: DataPacker -> IO Bool
unpackBool dp = (/= 0) <$> unpackU8 dp

-- | Unpack a null-terminated string (reads U16 length prefix + data).
unpackString :: DataPacker -> IO String
unpackString dp = do
  len <- unpackU16 dp
  bs <- readBytes dp (fromIntegral len)
  -- Remove trailing null if present
  let str = map (chr . fromIntegral) (BS.unpack bs)
  pure $ takeWhile (/= '\0') str

-- | Unpack binary data (reads S32 length prefix + data).
unpackBinaryData :: DataPacker -> IO ByteString
unpackBinaryData dp = do
  len <- unpackS32 dp
  readBytes dp (fromIntegral (max 0 len))

-- | Unpack a UUID (16 raw bytes).
unpackUUID :: DataPacker -> IO LLUUID
unpackUUID dp = do
  bs <- readBytes dp 16
  pure $ case uuidFromBytes bs of
    Just uuid -> uuid
    Nothing   -> nullUUID

-- ============================================================
-- Float <-> Word bit reinterpretation (GHC.Float, GHC >= 9.2)
-- ============================================================

floatToWord32 :: Float -> Word32
floatToWord32 = castFloatToWord32

word32ToFloat :: Word32 -> Float
word32ToFloat = castWord32ToFloat

doubleToWord64 :: Double -> Word64
doubleToWord64 = castDoubleToWord64

word64ToDouble :: Word64 -> Double
word64ToDouble = castWord64ToDouble
