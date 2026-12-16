{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Viewer.CollectFFI — COLLECT RIP rung 1 (2026-09-04): bindings to
-- engine/collect_accum.{h,cpp}, the C++ port of the sharded collect sweep's
-- per-object fold (app/OpenGirl.hs cshardFoldObj) and the eight non-avatar
-- Set/Map lanes of 'CShard'. Spec: _COLLECT_RIP_SPEC_2026-09-04.md §1 rung 1.
--
-- Everything that crosses is POD. The caller (render thread) pokes one
-- 'CollectRow' per folded 'SceneObject' from the already-forced bundle
-- @nearbyAll@ — the sole forcer of that domain stays on hs-render — with the
-- world position PARENT-RESOLVED here by the caller (same Map.lookup the Haskell
-- fold does), so the row is snapshot-exact. The C++ side reads the S4 sighted
-- lists itself and keeps its own copy of the GLTF material→textures table
-- (fed through 'collectSetMaterial' whenever the cache version moves).
--
-- Every exported function carries {-# INLINE #-} (module-extraction rule:
-- GHC binary-layout sensitivity breaks TP without them).
module Viewer.CollectFFI
  ( CollectLane(..)
  , CollectFoldStats(..)
  , CollectContribRow
  , collectVerifySizes
  , collectReset
  , collectSetCamera
  , collectClearMaterials
  , collectSetMaterial
  , collectMaterialCount
  , collectNegCtl
  , collectFoldRows
  , collectExportSet
  , collectExportMapOnly
  , collectExportMapOnlyF3
  , collectExportMap
  , collectExportSculpt
  ) where

import Control.Monad (forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, withArray)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff, peekElemOff)

import LLCommon.UUID (LLUUID(..))
import Viewer.SceneTypes (SceneObject(..))

-- ---------------------------------------------------------------------------
-- C imports (all `unsafe`: render-thread-only, no callbacks, bounded work)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "collect_sizeof_row"     c_collect_sizeof_row     :: IO Word32
foreign import ccall unsafe "collect_sizeof_contrib" c_collect_sizeof_contrib :: IO Word32
foreign import ccall unsafe "collect_reset"          c_collect_reset          :: IO ()
foreign import ccall unsafe "collect_set_camera"     c_collect_set_camera     :: Float -> Float -> Float -> IO ()
foreign import ccall unsafe "collect_clear_materials" c_collect_clear_materials :: IO ()
foreign import ccall unsafe "collect_set_material_v2"   c_collect_set_material   :: Ptr Word8 -> Ptr Word8 -> IO ()
foreign import ccall unsafe "collect_material_count" c_collect_material_count :: IO Word32
foreign import ccall unsafe "collect_negctl"         c_collect_negctl         :: Word8 -> IO ()
foreign import ccall unsafe "collect_fold"
  c_collect_fold :: Ptr Word8 -> Word32 -> Ptr Word8 -> Word32
                 -> Ptr Word32 -> Word32 -> Word8 -> Word8
                 -> Ptr Word8 -> Word32 -> Ptr Word32 -> Ptr Word32 -> IO Word64
foreign import ccall unsafe "collect_contrib_count"  c_collect_contrib_count  :: IO Word32
foreign import ccall unsafe "collect_contrib_export" c_collect_contrib_export :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "collect_export_count"   c_collect_export_count   :: Word32 -> IO Word32
foreign import ccall unsafe "collect_export"
  c_collect_export :: Word32 -> Ptr Word8 -> Ptr Float -> Ptr Word8 -> Word32 -> IO Word32

-- | The eight exported lanes (collect_accum.h COLLECT_LANE_*).
data CollectLane = LaneTex | LaneMesh | LaneMat | LaneSculpt | LaneAvMesh | LaneAvTex | LaneDist | LaneSize
  deriving (Eq, Show, Enum, Bounded)

laneCode :: CollectLane -> Word32
laneCode = fromIntegral . fromEnum
{-# INLINE laneCode #-}

-- | collect_fold's outStats[8].
data CollectFoldStats = CollectFoldStats
  { cfsRows        :: !Int
  , cfsSightedLids :: !Int
  , cfsSightedTex  :: !Int
  , cfsSightedMat  :: !Int
  , cfsS4Calls     :: !Int
  , cfsParChunks   :: !Int
  , cfsDistN       :: !Int   -- ^ accumulator dist size (or the batch contrib count under withContrib)
  , cfsSizeN       :: !Int
  } deriving (Show)

-- | One batch contribution: (uuid, Just minD2 | Nothing, Just maxOsz | Nothing).
type CollectContribRow = (LLUUID, Maybe Float, Maybe Float)

rowSize, contribSize :: Int
rowSize = 87
contribSize = 26

-- | Boot-time layout assertion (the pack(1) row/contrib sizes). Returns the C sizes.
{-# INLINE collectVerifySizes #-}
collectVerifySizes :: IO (Bool, Int, Int)
collectVerifySizes = do
  r <- c_collect_sizeof_row
  c <- c_collect_sizeof_contrib
  pure (fromIntegral r == rowSize && fromIntegral c == contribSize, fromIntegral r, fromIntegral c)

{-# INLINE collectReset #-}
collectReset :: IO ()
collectReset = c_collect_reset

{-# INLINE collectSetCamera #-}
collectSetCamera :: Float -> Float -> Float -> IO ()
collectSetCamera = c_collect_set_camera

{-# INLINE collectClearMaterials #-}
collectClearMaterials :: IO ()
collectClearMaterials = c_collect_clear_materials

-- | Existing POD feed, widened to all ten authored glTF texture slots.
-- Null slots remain explicit; C++ owns request membership and priority.
{-# INLINE collectSetMaterial #-}
collectSetMaterial :: LLUUID -> [LLUUID] -> IO ()
collectSetMaterial matId tex10 =
  allocaBytes 16 $ \mp ->
    allocaBytes 160 $ \tp -> do
      fillBytes tp 0 160
      pokeUuidAt mp 0 matId
      forM_ (zip [0 .. 9 :: Int] tex10) $ \(k, u) -> pokeUuidAt tp (k * 16) u
      c_collect_set_material mp tp

{-# INLINE collectMaterialCount #-}
collectMaterialCount :: IO Int
collectMaterialCount = fromIntegral <$> c_collect_material_count

{-# INLINE collectNegCtl #-}
collectNegCtl :: Bool -> IO ()
collectNegCtl on = c_collect_negctl (if on then 1 else 0)

-- | Copy a UUID's 16 bytes to @p+off@, zero-filling a short ByteString exactly as
-- SceneFFI.pokeUUID does.
{-# INLINE pokeUuidAt #-}
pokeUuidAt :: Ptr Word8 -> Int -> LLUUID -> IO ()
pokeUuidAt p off (LLUUID bs) = do
  let dst = p `plusPtr` off :: Ptr Word8
      n   = BS.length bs
  if n >= 16
    then BSU.unsafeUseAsCString bs $ \src -> copyBytes dst (castPtr src) 16
    else do
      fillBytes dst 0 16
      when (n > 0) $ BSU.unsafeUseAsCString bs $ \src -> copyBytes dst (castPtr src) n

{-# INLINE peekUuidAt #-}
peekUuidAt :: Ptr Word8 -> Int -> IO LLUUID
peekUuidAt p off = LLUUID <$> BS.packCStringLen (castPtr (p `plusPtr` off), 16)

-- | Fold a batch of objects into the C++ accumulator.
--   rows        : (object, parent-resolved world position) — resolved by the CALLER
--                 with the same @Map.lookup plid nearbyAll@ cshardFoldObj uses.
--   avLidCls    : the classification set, FIXED for the whole batch.
--   sightedDist : OPENGIRL_SIGHTED_DIST (S4 textures key dist/size).
--   withContrib : return the batch's own (uuid, min d2, max osz) for the 1b patch.
-- Returns (store generation read under the S4 lock, stats, contributions).
{-# INLINE collectFoldRows #-}
collectFoldRows :: [(SceneObject, (Float, Float, Float))] -> [Word32] -> Bool -> Bool
                -> IO (Word64, CollectFoldStats, [CollectContribRow])
collectFoldRows [] _ _ _ = pure (0, CollectFoldStats 0 0 0 0 0 0 0 0, [])
collectFoldRows rows avLidCls sightedDist withContrib = do
  let n = length rows
      poolN = sum [ length (soTextureIDs so) + Map.size (soGLTFOverrides so) + Map.size (soRenderMaterials so)
                  | (so, _) <- rows ]
  allocaBytes (n * rowSize) $ \rp ->
    allocaBytes (max 16 (poolN * 16)) $ \pp ->
      withArray avLidCls $ \cp ->
        allocaArray 8 $ \sp -> do
              -- poke rows + pool
              let go !_ !_ [] = pure ()
                  go !i !pOff ((so, (wx, wy, wz)) : rest) = do
                    let base = i * rowSize
                        texs = soTextureIDs so
                        ovs  = Map.elems (soGLTFOverrides so)
                        mats = Map.elems (soRenderMaterials so)
                        nT = length texs; nO = length ovs; nM = length mats
                    pokeByteOff rp (base + 0)  (soLocalID so)
                    pokeByteOff rp (base + 4)  (soParentID so)
                    pokeByteOff rp (base + 8)  (soPCode so)
                    pokeByteOff rp (base + 9)  (maybe (0 :: Word8) (const 1) (soMeshID so))
                    pokeByteOff rp (base + 10) (if soIsSculpt so then 1 else 0 :: Word8)
                    pokeByteOff rp (base + 11) (maybe (0 :: Word8) (const 1) (soSculptID so))
                    pokeByteOff rp (base + 12) (soSculptType so)
                    pokeByteOff rp (base + 13) wx
                    pokeByteOff rp (base + 17) wy
                    pokeByteOff rp (base + 21) wz
                    pokeByteOff rp (base + 25) (soScaleX so)
                    pokeByteOff rp (base + 29) (soScaleY so)
                    pokeByteOff rp (base + 33) (soScaleZ so)
                    case soMeshID so of
                      Just m  -> pokeUuidAt rp (base + 37) m
                      Nothing -> fillBytes (rp `plusPtr` (base + 37)) 0 16
                    case soSculptID so of
                      Just s  -> pokeUuidAt rp (base + 53) s
                      Nothing -> fillBytes (rp `plusPtr` (base + 53)) 0 16
                    pokeByteOff rp (base + 69) (fromIntegral pOff :: Word32)
                    pokeByteOff rp (base + 73) (fromIntegral nT :: Word16)
                    pokeByteOff rp (base + 75) (fromIntegral (pOff + nT) :: Word32)
                    pokeByteOff rp (base + 79) (fromIntegral nO :: Word16)
                    pokeByteOff rp (base + 81) (fromIntegral (pOff + nT + nO) :: Word32)
                    pokeByteOff rp (base + 85) (fromIntegral nM :: Word16)
                    forM_ (zip [pOff ..] (texs ++ ovs ++ mats)) $ \(k, u) -> pokeUuidAt pp (k * 16) u
                    go (i + 1) (pOff + nT + nO + nM) rest
              go 0 0 rows
              gen <- c_collect_fold rp (fromIntegral n) pp (fromIntegral poolN)
                       cp (fromIntegral (length avLidCls))
                       (if sightedDist then 1 else 0) (if withContrib then 1 else 0)
                       nullPtr 0 nullPtr sp
              st <- peekArray 8 sp
              let stats = case map fromIntegral st of
                    [a, b, c, d, e, f, g, h] -> CollectFoldStats a b c d e f g h
                    _                        -> CollectFoldStats 0 0 0 0 0 0 0 0
              -- Two-step contribution export: exact regardless of batch size.
              contribs <- if not withContrib then pure [] else do
                nC <- fromIntegral <$> c_collect_contrib_count
                if nC == 0 then pure [] else
                  allocaBytes (nC * contribSize) $ \ctp -> do
                    nW <- fromIntegral <$> c_collect_contrib_export ctp (fromIntegral nC)
                    mapM (\i -> do
                        let o = i * contribSize
                        u   <- peekUuidAt ctp o
                        d2  <- peekByteOff ctp (o + 16) :: IO Float
                        osz <- peekByteOff ctp (o + 20) :: IO Float
                        hd  <- peekByteOff ctp (o + 24) :: IO Word8
                        ho  <- peekByteOff ctp (o + 25) :: IO Word8
                        pure (u, if hd /= 0 then Just d2 else Nothing, if ho /= 0 then Just osz else Nothing))
                      [0 .. nW - 1]
              pure (gen, stats, contribs)

-- | Export a set lane, ascending in Ord LLUUID (memcmp) — feed Set.fromDistinctAscList.
{-# INLINE collectExportSet #-}
collectExportSet :: CollectLane -> IO [LLUUID]
collectExportSet lane = do
  cnt <- fromIntegral <$> c_collect_export_count (laneCode lane)
  if cnt == 0 then pure [] else
    allocaBytes (cnt * 16) $ \up -> do
      n <- fromIntegral <$> c_collect_export (laneCode lane) up nullPtr nullPtr (fromIntegral cnt)
      mapM (\i -> peekUuidAt up (i * 16)) [0 .. n - 1]


-- | RICH2 MAT2: the authored legacy normal/specular maps that no other source put in
-- the request set (COLLECT_LANE_MAPONLY = 9, outside the eight oracle lanes). A
-- request-ORDER hint only: diffuse first, maps after. Ascending, like the set lanes.
{-# INLINE collectExportMapOnly #-}
collectExportMapOnly :: IO [LLUUID]
collectExportMapOnly = do
  cnt <- fromIntegral <$> c_collect_export_count 9
  if cnt == 0 then pure [] else
    allocaBytes (cnt * 16) $ \up -> do
      n <- fromIntegral <$> c_collect_export 9 up nullPtr nullPtr (fromIntegral cnt)
      mapM (\i -> peekUuidAt up (i * 16)) [0 .. n - 1]

-- | MAT S9: the pre-S9 map-only set (COLLECT_LANE_MAPONLY_F3 = 10: mapTex minus texNonMap),
-- read only by the F3 in-frustum map admission so its coverage is unchanged. Export it
-- AFTER 'collectExportMapOnly' at the same swap. Ascending, like the set lanes.
{-# INLINE collectExportMapOnlyF3 #-}
collectExportMapOnlyF3 :: IO [LLUUID]
collectExportMapOnlyF3 = do
  cnt <- fromIntegral <$> c_collect_export_count 10
  if cnt == 0 then pure [] else
    allocaBytes (cnt * 16) $ \up -> do
      n <- fromIntegral <$> c_collect_export 10 up nullPtr nullPtr (fromIntegral cnt)
      mapM (\i -> peekUuidAt up (i * 16)) [0 .. n - 1]
-- | Export a map lane (dist / size), ascending — feed Map.fromDistinctAscList.
{-# INLINE collectExportMap #-}
collectExportMap :: CollectLane -> IO [(LLUUID, Float)]
collectExportMap lane = do
  cnt <- fromIntegral <$> c_collect_export_count (laneCode lane)
  if cnt == 0 then pure [] else
    allocaBytes (cnt * 16) $ \up ->
      allocaArray cnt $ \vp -> do
        n <- fromIntegral <$> c_collect_export (laneCode lane) up vp nullPtr (fromIntegral cnt)
        mapM (\i -> do u <- peekUuidAt up (i * 16); v <- peekElemOff vp i; pure (u, v)) [0 .. n - 1]

-- | Export the sculpt lane as (id, type), ascending in Ord (LLUUID, Word8).
{-# INLINE collectExportSculpt #-}
collectExportSculpt :: IO [(LLUUID, Word8)]
collectExportSculpt = do
  cnt <- fromIntegral <$> c_collect_export_count (laneCode LaneSculpt)
  if cnt == 0 then pure [] else
    allocaBytes (cnt * 16) $ \up ->
      allocaArray cnt $ \tp -> do
        n <- fromIntegral <$> c_collect_export (laneCode LaneSculpt) up nullPtr tp (fromIntegral cnt)
        mapM (\i -> do u <- peekUuidAt up (i * 16); t <- peekElemOff tp i; pure (u, t)) [0 .. n - 1]
