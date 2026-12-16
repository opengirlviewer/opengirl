{-# LANGUAGE ForeignFunctionInterface #-}
-- [TEXANIM] Scene-application observations of TextureAnim blocks, forwarded to the engine.
-- The engine (engine/texanim_runtime.h) owns the clock, the restart rule (bytes only), the per-face
-- material copies and the per-frame evaluation; this module only says which block each object carries.
-- Every observed block is forwarded (identical resends included: the engine counts them for the census);
-- an explicit empty or OFF block, a kill, or a local ID reused by another UUID clears it.
module Viewer.TextureAnimPublication
 ( publishTextureAnimInsert, publishTextureAnimKill, textureAnimFrame, textureAnimSerial
 , textureAnimHudMaterial, textureAnimHudBuild
 ) where
import Data.IORef
import Data.Bits ((.&.))
import Data.Int (Int32)
import Data.Word
import Control.Monad (forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Map.Strict as M
import Foreign.Ptr (Ptr, castPtr)
import System.IO.Unsafe (unsafePerformIO)
import LLCommon.UUID (LLUUID, uuidBytes)
import Viewer.SceneTypes

foreign import ccall unsafe "renderer_texanim_set"
  c_texanimSet :: Word32 -> Ptr Word8 -> Ptr Word8 -> Word64 -> IO Int32
foreign import ccall unsafe "renderer_texanim_clear"
  c_texanimClear :: Word32 -> Word64 -> IO ()
foreign import ccall unsafe "renderer_texanim_frame"
  c_texanimFrame :: IO Int32
foreign import ccall unsafe "renderer_texanim_serial"
  c_texanimSerial :: Word32 -> IO Word64
-- safe: a first use mints the face's material copy (engine resource lock)
foreign import ccall safe "renderer_texanim_hud_material"
  c_texanimHudMaterial :: Word32 -> Ptr Word8 -> Word32 -> Word64 -> IO Word64
foreign import ccall unsafe "renderer_texanim_hud_build"
  c_texanimHudBuild :: Int32 -> IO ()

-- (epoch, animated local IDs -> UUID). Epoch is the shared scene epoch captured at the SceneBuffer enqueue.
{-# NOINLINE state #-}
state :: IORef (Integer, M.Map Word32 LLUUID)
state = unsafePerformIO (newIORef (0, M.empty))

epochWord :: Integer -> Word64
epochWord e = fromInteger (max 0 (min (toInteger (maxBound :: Word64)) e))

data Action = Ignore | Set | Clear | ClearThenSet

publishTextureAnimInsert :: Integer -> SceneObject -> IO ()
publishTextureAnimInsert epoch obj = do
  let lid = soLocalID obj
      uuid = soFullID obj
      live bytes = BS.length bytes == 16 && (BS.head bytes .&. 1) /= 0
  act <- atomicModifyIORef' state $ \(e0, m0) ->
    if epoch < e0 then ((e0, m0), Ignore) else
    let m = if epoch > e0 then M.empty else m0
        prior = M.lookup lid m
        reused = maybe False (/= uuid) prior
    in case soTextureAnimBlock obj of
         Just bytes | live bytes -> ((epoch, M.insert lid uuid m), if reused then ClearThenSet else Set)
         Just _ | prior /= Nothing -> ((epoch, M.delete lid m), Clear)
         Nothing | reused -> ((epoch, M.delete lid m), Clear)
         _ -> ((epoch, m), Ignore)
  let ew = epochWord epoch
      set bytes = do
        r <- BSU.unsafeUseAsCString (uuidBytes uuid) $ \u ->
               BSU.unsafeUseAsCString bytes $ \b -> c_texanimSet lid (castPtr u) (castPtr b) ew
        when (r /= 0) $ do   -- malformed (non-finite floats): the face keeps its base look
          c_texanimClear lid ew
          atomicModifyIORef' state (\(e, m) -> ((e, M.delete lid m), ()))
  case (act, soTextureAnimBlock obj) of
    (Set, Just bytes) -> set bytes
    (ClearThenSet, Just bytes) -> c_texanimClear lid ew >> set bytes
    (Clear, _) -> c_texanimClear lid ew
    _ -> pure ()

publishTextureAnimKill :: Integer -> [Word32] -> IO ()
publishTextureAnimKill epoch lids = do
  gone <- atomicModifyIORef' state $ \(e0, m0) ->
    if epoch < e0 then ((e0, m0), []) else
    let m = if epoch > e0 then M.empty else m0
        hit = filter (`M.member` m) lids
    in ((epoch, foldr M.delete m hit), hit)
  forM_ gone $ \lid -> c_texanimClear lid (epochWord epoch)

-- hs-render, once per frame before the draw build: True when the animated face set may have changed.
textureAnimFrame :: IO Bool
textureAnimFrame = (/= 0) <$> c_texanimFrame

-- HUD fingerprint term: moves whenever this local ID's animation source changes (0 = none).
textureAnimSerial :: Word32 -> IO Word64
textureAnimSerial = c_texanimSerial

-- HUD draw: this face's animated material copy, or the base material unchanged.
textureAnimHudMaterial :: Word32 -> LLUUID -> Int -> Word64 -> IO Word64
textureAnimHudMaterial lid uuid face base
  | base == 0 || face < 0 = pure base
  | otherwise = BSU.unsafeUseAsCString (uuidBytes uuid) $ \u ->
      c_texanimHudMaterial lid (castPtr u) (fromIntegral face) base

-- Bracket a HUD rebuild: False opens it, True closes it (retires HUD copies the new array no longer names).
textureAnimHudBuild :: Bool -> IO ()
textureAnimHudBuild closing = c_texanimHudBuild (if closing then 1 else 0)
