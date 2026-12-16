-- | MAT S3 "SHARP MATERIAL MAPS" (lane-MAT 2026-10-30).
--
-- Owner ruling 10-29 07:34 (ledger row 380, "L1 OK"): map-only textures (bump + shine)
-- may sit at 1 texel per screen pixel while colour stays at 2, with a Graphics-menu
-- switch whose default is picked from the GPU ("big VRAM keeps sharp, low VRAM saves").
-- Envy ruling 10-29 08:3x (ENVY_RULING_ALPHA_LIMITS_AUDIT_AUTO_SPEC_2026-10-29.md:33):
-- the Auto line is a largest-DEVICE_LOCAL-heap of 7,500 MB -- his RTX 3070 = SHARP,
-- BoxName's RTX 2060 and BoxName's 4 GB iGPU = SAVE. The line moves only on a measurement.
--
--   SHARP = today: map-only textures keep 'vramBufferSteps' (1) of headroom over the
--           screen floor, i.e. ~2 texels per pixel, exactly like colour.
--   SAVE  = map-only textures are admitted AT the raw screen floor (1 texel per pixel)
--           and re-fit does not sharpen them back by the headroom step.
--
-- The mode resolves, highest first:
--   1. OPENGIRL_MAP_SHARP=0 -> SAVE, =1 -> SHARP (env override, for gates and A/Bs);
--   2. the persisted Graphics setting "Sharp material maps": On / Off;
--   3. Auto (the default): 'mapSharpAutoForHeapMB' on the engine's main heap
--      (renderer_vram_scale's mainHeapMB, the value AutoPreset.hs reads too). A heap of
--      0 (not known yet) resolves to SAVE, the VRAM-safe side, and prints so.
--
-- This module only holds state: TextureCache applies the mode (decode admission + the
-- re-fit sharpen filter), AssetCollect publishes the map-only set, the GUI writes the
-- setting. No dependencies on any of them, so there is no import cycle.
-- PIN_RENDER writes (GUI, init, the collect swap); decode workers only read IORefs.
module Viewer.MapSharp
  ( MapSharpSetting(..)
  , mapSharpSettingFromInt
  , mapSharpSettingToInt
  , mapSharpAutoLineMB
  , mapSharpAutoForHeapMB
  , mapSharpEnvOverride
  , initMapSharpHeap
  , setMapSharpSetting
  , getMapSharpSetting
  , mapSharpOn
  , mapSharpHeapMB
  , setMapOnlyTextures
  , getMapOnlyTextures
  , mapSaveTextures
  , isMapSaveTexture
  ) where

import Control.Monad (when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Set as Set
import Data.Word (Word32)
import Foreign (Ptr, alloca, peek)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID)

-- | The Graphics-menu setting. Persisted as 0 / 1 / 2 (preferences.txt
-- "SharpMaterialMaps=").
data MapSharpSetting = MapSharpAuto | MapSharpOn | MapSharpOff
  deriving (Eq, Show)

{-# INLINE mapSharpSettingFromInt #-}
mapSharpSettingFromInt :: Int -> MapSharpSetting
mapSharpSettingFromInt 1 = MapSharpOn
mapSharpSettingFromInt 2 = MapSharpOff
mapSharpSettingFromInt _ = MapSharpAuto

{-# INLINE mapSharpSettingToInt #-}
mapSharpSettingToInt :: MapSharpSetting -> Int
mapSharpSettingToInt MapSharpAuto = 0
mapSharpSettingToInt MapSharpOn   = 1
mapSharpSettingToInt MapSharpOff  = 2

-- | Envy 10-29 :33 -- the v1 Auto line, MB of the largest DEVICE_LOCAL heap.
{-# INLINE mapSharpAutoLineMB #-}
mapSharpAutoLineMB :: Int
mapSharpAutoLineMB = 7500

-- | The ONE place the Auto rule lives, so AutoPreset.hs can take it over when it is
-- wired (its "sharp maps ON from 7.5 GB" call is this function). True = SHARP.
{-# INLINE mapSharpAutoForHeapMB #-}
mapSharpAutoForHeapMB :: Int -> Bool
mapSharpAutoForHeapMB heapMB = heapMB >= mapSharpAutoLineMB

{-# NOINLINE envOverride #-}
envOverride :: Maybe Bool
envOverride = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MAP_SHARP"
  pure $! case v of
    Just "0" -> Just False
    Just "1" -> Just True
    _        -> Nothing

-- | The OPENGIRL_MAP_SHARP test override (Just True = SHARP, Just False = SAVE), so the
-- Graphics tab can say the buttons are fixed for this run.
{-# INLINE mapSharpEnvOverride #-}
mapSharpEnvOverride :: Maybe Bool
mapSharpEnvOverride = envOverride

{-# NOINLINE settingRef #-}
settingRef :: IORef MapSharpSetting
settingRef = unsafePerformIO (newIORef MapSharpAuto)

{-# NOINLINE heapRef #-}
heapRef :: IORef Int
heapRef = unsafePerformIO (newIORef 0)

-- | The resolved mode, recomputed on every input change so the hot readers are one
-- readIORef. Starts SAVE (heap unknown), matching the rule's own unknown case.
{-# NOINLINE sharpRef #-}
sharpRef :: IORef Bool
sharpRef = unsafePerformIO (newIORef False)

-- | AssetCollect's map-only request set (RICH2 MAT2), mirrored here at each collect swap.
{-# NOINLINE mapOnlyRef #-}
mapOnlyRef :: IORef (Set.Set LLUUID)
mapOnlyRef = unsafePerformIO (newIORef Set.empty)

foreign import ccall unsafe "renderer_vram_scale"
  c_ms_renderer_vram_scale
    :: Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO ()

resolve :: String -> IO ()
resolve why = do
  setting <- readIORef settingRef
  heap    <- readIORef heapRef
  old     <- readIORef sharpRef
  let (sharp, source) = case envOverride of
        Just b  -> (b, "env OPENGIRL_MAP_SHARP")
        Nothing -> case setting of
          MapSharpOn   -> (True,  "menu On")
          MapSharpOff  -> (False, "menu Off")
          MapSharpAuto -> (mapSharpAutoForHeapMB heap, "auto")
  writeIORef sharpRef sharp
  when (why == "init" || sharp /= old || why == "setting") $ do
    putStrLn $ "[MAT-MAPS] mode=" ++ (if sharp then "SHARP" else "SAVE")
            ++ " source=" ++ source ++ " heapMB=" ++ show heap
            ++ " line=" ++ show mapSharpAutoLineMB ++ " setting=" ++ show setting
            ++ " why=" ++ why
            ++ (if heap <= 0 && setting == MapSharpAuto && envOverride == Nothing
                  then " (heap unknown -> SAVE, the VRAM-safe side)" else "")
    hFlush stdout

-- | Read the engine's main heap once the Vulkan device exists (call right after
-- rendererInit, next to setRefitVendorGate) and resolve the mode.
{-# INLINE initMapSharpHeap #-}
initMapSharpHeap :: IO ()
initMapSharpHeap = do
  heap <- alloca $ \pHeap -> alloca $ \pBudget -> alloca $ \pVtx -> alloca $ \pIdx -> alloca $ \pGuard -> do
    c_ms_renderer_vram_scale pHeap pBudget pVtx pIdx pGuard
    peek pHeap
  writeIORef heapRef (fromIntegral heap)
  resolve "init"

-- | The Graphics setting changed (menu click or preferences load).
{-# INLINE setMapSharpSetting #-}
setMapSharpSetting :: MapSharpSetting -> IO ()
setMapSharpSetting s = do
  writeIORef settingRef s
  resolve "setting"

{-# INLINE getMapSharpSetting #-}
getMapSharpSetting :: IO MapSharpSetting
getMapSharpSetting = readIORef settingRef

-- | True = SHARP (today's behaviour), False = SAVE.
{-# INLINE mapSharpOn #-}
mapSharpOn :: IO Bool
mapSharpOn = readIORef sharpRef

-- | The heap the Auto rule read (0 = not read yet), for the menu's "Auto" label.
{-# INLINE mapSharpHeapMB #-}
mapSharpHeapMB :: IO Int
mapSharpHeapMB = readIORef heapRef

{-# INLINE setMapOnlyTextures #-}
setMapOnlyTextures :: Set.Set LLUUID -> IO ()
setMapOnlyTextures s = Set.size s `seq` writeIORef mapOnlyRef s

-- | The mirrored map-only set, whatever the mode (for the [MAT-MAPS-CENSUS] counter).
{-# INLINE getMapOnlyTextures #-}
getMapOnlyTextures :: IO (Set.Set LLUUID)
getMapOnlyTextures = readIORef mapOnlyRef

-- | The map-only set while SAVE is in force; empty while SHARP (so a caller can skip
-- its whole filter with one Set.null).
{-# INLINE mapSaveTextures #-}
mapSaveTextures :: IO (Set.Set LLUUID)
mapSaveTextures = do
  sharp <- readIORef sharpRef
  if sharp then pure Set.empty else readIORef mapOnlyRef

{-# INLINE isMapSaveTexture #-}
isMapSaveTexture :: LLUUID -> IO Bool
isMapSaveTexture u = do
  sharp <- readIORef sharpRef
  if sharp then pure False else Set.member u <$> readIORef mapOnlyRef
