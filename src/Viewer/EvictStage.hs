{-# LANGUAGE ForeignFunctionInterface #-}
-- | PIN_RENDER: state access and stage entry. No worker may call these helpers.
-- Readback serves the existing eps-drift diagnostic only; production uses EvictStageRun.
module Viewer.EvictStage where

import Control.Monad (forM)
import Data.Int
import Data.Word
import Foreign
import qualified Data.ByteString as BS
import LLCommon.UUID (LLUUID(..))
import Renderer.MeshBuffersFFI


foreign import ccall unsafe "mesh_lod_seed"
  seed :: Ptr MeshBuffersC -> Int32 -> IO ()
foreign import ccall unsafe "mesh_lod_snapshot"
  snapshotC :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "mesh_lod_memo"
  memoC :: Ptr Word8 -> Int32 -> IO ()
foreign import ccall unsafe "mesh_lod_inflight"
  inflightC :: Ptr Word8 -> IO ()
foreign import ccall unsafe "mesh_lod_outcome"
  outcomeC :: Ptr Word8 -> Word64 -> Int32 -> IO ()
foreign import ccall unsafe "mesh_lod_clear_all"
  clear :: IO ()
foreign import ccall unsafe "lod_staging_apply_frame"
  applyFrame :: Ptr LodStagedItemC -> Ptr (Ptr MeshBuffersC) -> Word64 -> IO Int32
foreign import ccall unsafe "mesh_buffers_swap_active_lod_level"
  swapLevel :: Ptr MeshBuffersC -> Word64 -> Word64 -> Word32 -> Ptr MeshBuffersRange -> Word32 -> Int32 -> IO Int32

-- FREE: POD diagnostic row. UUID order maps exactly to Viewer's big-endian MeshKey.
data State = State !LLUUID !Int !Int !Int !Bool !Bool !(Maybe Word64) !Word64 !Word32

{-# INLINE withUUID #-}
withUUID :: LLUUID -> (Ptr Word8 -> IO a) -> IO a
withUUID (LLUUID b) f = BS.useAsCString b (f . castPtr)

{-# INLINE snapshot #-}
snapshot :: IO [State]
snapshot = do
  n <- snapshotC nullPtr 0
  allocaBytes (fromIntegral n * 56) $ \p -> do
    n' <- snapshotC p n
    if n' > n then ioError (userError "LOD inventory changed on render thread") else
      forM [0 .. fromIntegral n' - 1] $ \i -> do
        let r = p `plusPtr` (i * 56)
        u <- LLUUID <$> BS.packCStringLen (castPtr r, 16)
        l <- peekByteOff r 16 :: IO Int32
        h <- peekByteOff r 20 :: IO Int32
        b <- peekByteOff r 24 :: IO Int32
        k <- peekByteOff r 28 :: IO Word8
        f <- peekByteOff r 29 :: IO Word8
        valid <- peekByteOff r 30 :: IO Word8
        t <- peekByteOff r 32
        e <- peekByteOff r 40
        tier <- peekByteOff r 48
        pure (State u (fromIntegral l) (fromIntegral h) (fromIntegral b) (k /= 0) (f /= 0) (if valid == 0 then Nothing else Just t) e tier)

foreign import ccall unsafe "mesh_lod_telemetry"
  telemetry :: Ptr Word64 -> IO ()
