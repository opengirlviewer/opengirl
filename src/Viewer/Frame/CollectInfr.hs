{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | COLLECT-INFR: the swap's sighted effective-texture and full-count build.
-- PIN_RENDER: raw arena/native scratch ownership, FFI boundary and diagnostics.
-- PIN_SOLE_FORCER(collect-infr-material-snapshot): material projection and output
-- construction, on the existing render caller only. No Haskell lane is added.
-- The C++ transform is FREE; publication remains in the caller's ordered chain.
module Viewer.Frame.CollectInfr
  ( InfrAssets(..), collectInfrAssets, collectInfrCsvHeader, collectInfrCsv ) where

import Control.Monad (forM, forM_, when)
import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, withArray)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peek, peekElemOff, pokeElemOff)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID(..), isNull, nullUUID)
import Viewer.GLTFMaterialCache (GLTFMatEntry, gltfMatTextureUUIDs)

type Rows = [([LLUUID], [LLUUID])]
data InfrAssets = InfrAssets
  { iaContrib :: !(Map.Map Word32 [LLUUID])
  , iaMaterials :: !(Map.Map Word32 [LLUUID])
  , iaRefs :: !(Map.Map LLUUID Int)
  } deriving (Eq)

foreign import ccall unsafe "scene_referenced_asset_uuids"
  c_assets :: Ptr Word32 -> Word32 -> Ptr Word8 -> Word32 -> Ptr Word16
           -> Ptr Word8 -> Word32 -> Ptr Word16 -> Ptr Word32 -> Ptr Word32 -> IO Word64
foreign import ccall unsafe "collect_infr_abi" c_abi :: IO Word32
foreign import ccall unsafe "collect_infr_build"
  c_build :: Ptr Word8 -> Word32 -> Ptr Word16 -> Ptr Word8 -> Word32 -> Ptr Word16
          -> Word32 -> Ptr Word8 -> Word32 -> Ptr (Ptr Word8) -> Ptr (Ptr Word32)
          -> Ptr (Ptr Word32) -> Ptr (Ptr Word32) -> Ptr Word32 -> IO Word32

{-# NOINLINE enabled #-}
enabled :: Bool
enabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_COLLECT_INFR_PACK"
{-# NOINLINE oracleEvery #-}
oracleEvery :: Int
oracleEvery = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_COLLECT_INFR_ORACLE_EVERY"
  -- Oracle default-OFF (perf arc; diagnostics-default-off law). 0 disables via the
  -- `oracleEvery > 0` guard below; force >0 at gate time to prove byte-identity.
  pure $ max 0 $ maybe 0 id (v >>= readMaybe)
{-# NOINLINE negctl #-}
negctl :: Bool
negctl = unsafePerformIO $ (== Just "1") <$> lookupEnv "OPENGIRL_COLLECT_INFR_NEGCTL"
{-# NOINLINE abiOk #-}
abiOk :: Bool
abiOk = unsafePerformIO $ (== 131248) <$> c_abi

-- RICH2 S4 bound:45 ordinary +16 overrides +32 legacy maps =93 UUIDs.
-- Material projection retains all ten authored glTF slots; ABI2 prevents an old
-- five-slot native reader from consuming the widened176-byte material rows.
-- One reusable raw arena, geometrically grown. UUID results COPY out; no list
-- or ByteString slice can retain/alias this mutable arena after the call.
{-# NOINLINE arenaRef #-}
arenaRef :: IORef (Maybe (Int, ForeignPtr Word8))
arenaRef = unsafePerformIO $ newIORef Nothing

data Raw = Raw
  { rawGen :: !Word64, rawTex :: !(Ptr Word8), rawMat :: !(Ptr Word8)
  , rawTC :: !(Ptr Word16), rawMC :: !(Ptr Word16)
  , rawNT :: !Int, rawNM :: !Int, rawReadMs :: !Double, rawGrow :: !Int
  }

ms :: Word64 -> Word64 -> Double
ms a b = fromIntegral (b - a) / 1000000

-- Only called after the material table's exact 16-byte validation.
pokeUuidAt :: Ptr Word8 -> Int -> LLUUID -> IO ()
pokeUuidAt p off (LLUUID bs) = BSU.unsafeUseAsCString bs $ \src ->
  copyBytes (p `plusPtr` off) (castPtr src) 16

withRaw :: [Word32] -> (Raw -> IO a) -> IO a
withRaw lids k | not enabled = withRawLegacy lids k
withRaw lids k = do
  let n = length lids
      texCap = n * 93
      matCap = n * 32
      bytes = n * 8 + (texCap + matCap) * 16 + 8
  old <- readIORef arenaRef
  (arena, grew) <- case old of
    Just (cap, fp) | cap >= bytes -> pure (fp, 0)
    _ -> do
      let cap = max bytes (maybe 65536 ((2 *) . fst) old)
      fp <- mallocForeignPtrBytes cap
      writeIORef arenaRef (Just (cap, fp))
      pure (fp, 1)
  withForeignPtr arena $ \p -> do
    let lp = castPtr p
        tc = castPtr (p `plusPtr` (n * 4))
        mc = castPtr (p `plusPtr` (n * 6))
        tp = p `plusPtr` (n * 8)
        mp = tp `plusPtr` (texCap * 16)
        tt = castPtr (mp `plusPtr` (matCap * 16))
        mt = tt `plusPtr` 4
    forM_ (zip [0..] lids) $ \(i, lid) -> pokeElemOff lp i lid
    t0 <- getMonotonicTimeNSec
    gen <- c_assets lp (fromIntegral n) tp (fromIntegral texCap) tc
             mp (fromIntegral matCap) mc tt mt
    t1 <- getMonotonicTimeNSec
    nt <- fromIntegral <$> peek (tt :: Ptr Word32)
    nm <- fromIntegral <$> peek (mt :: Ptr Word32)
    k $ Raw gen tp mp tc mc (min texCap nt) (min matCap nm) (ms t0 t1) grew

-- Opt-out retains the legacy wrapper's temporary allocation shape as well as
-- its decode/fold. The extra scalar reads only let both arms expose one S4
-- timing bracket. No persistent raw/native scratch is acquired in this arm.
withRawLegacy :: [Word32] -> (Raw -> IO a) -> IO a
withRawLegacy lids k = do
  let n = length lids; texCap = n * 93; matCap = n * 32
  withArray lids $ \lp ->
    allocaBytes (texCap * 16) $ \tp -> allocaBytes (matCap * 16) $ \mp ->
      allocaArray n $ \tc -> allocaArray n $ \mc ->
        alloca $ \tt -> alloca $ \mt -> do
          t0 <- getMonotonicTimeNSec
          gen <- c_assets lp (fromIntegral n) tp (fromIntegral texCap) tc
                   mp (fromIntegral matCap) mc tt mt
          t1 <- getMonotonicTimeNSec
          nt <- fromIntegral <$> peek tt
          nm <- fromIntegral <$> peek mt
          k $ Raw gen tp mp tc mc (min texCap nt) (min matCap nm) (ms t0 t1) 0

-- Same prefix/clipping/0xffff rules and per-UUID copy as SceneFFI's legacy
-- decoder. The reference consumes THIS capture, never a second scene read.
decodePool :: Int -> Ptr Word8 -> Int -> Ptr Word16 -> IO [[LLUUID]]
decodePool n p cap cp = do
  counts <- peekArray n cp
  let go !_ [] = pure []
      go !off (c:cs) = do
        let cnt = if c == 0xffff then 0 else min (fromIntegral c) (cap - off)
        us <- forM [0 .. cnt - 1] $ \i ->
          LLUUID <$> BS.packCStringLen (castPtr (p `plusPtr` ((off + i) * 16)), 16)
        rest <- go (off + cnt) cs
        pure (us : rest)
  go 0 counts

decodeRaw :: Int -> Raw -> IO Rows
decodeRaw n r = zip <$> decodePool n (rawTex r) (rawNT r) (rawTC r)
                   <*> decodePool n (rawMat r) (rawNM r) (rawMC r)

legacy :: [Word32] -> Map.Map LLUUID GLTFMatEntry -> Rows -> InfrAssets
legacy lids materials rows =
  let contrib = Map.fromList
        [ (lid, Set.toAscList $ Set.fromList
            [ u | u <- ts ++ [ t | m <- mats, Just e <- [Map.lookup m materials]
                                   , t <- gltfMatTextureUUIDs e ], not (isNull u) ])
        | (lid, (ts, mats)) <- zip lids rows ]
  in InfrAssets contrib (Map.fromList (zip lids (map snd rows)))
       (Map.fromListWith (+) [ (u, 1) | us <- Map.elems contrib, u <- us ])

-- No hashing or tolerance in the oracle. Map equality checks every LID, each
-- ordered UUID byte string and the integer counts, including empty rows.
perturbReference :: InfrAssets -> InfrAssets
perturbReference a = a { iaRefs = case Map.lookupMin (iaRefs a) of
  Nothing -> Map.singleton nullUUID 1
  Just (u, c) -> Map.insert u (c + 1) (iaRefs a) }

build :: [Word32] -> Map.Map LLUUID GLTFMatEntry -> Raw -> IO (Maybe (InfrAssets, Int, Int, Int))
build lids materials r = do
  let rows = [ (u, gltfMatTextureUUIDs e) | (u, e) <- Map.toAscList materials ]
      validUuid (LLUUID bs) = BS.length bs == 16
      valid = and (zipWith (<) lids (drop 1 lids))
           && all (\(u, ts) -> validUuid u && length ts <= 10 && all validUuid ts) rows
      n = length lids
  if not abiOk || not valid then pure Nothing else
    allocaBytes (max 176 (length rows * 176)) $ \materialsPtr ->
      alloca $ \dictOut -> alloca $ \refsOut -> alloca $ \offsOut -> alloca $ \idxOut ->
        allocaArray 4 $ \sp -> do
          fillBytes materialsPtr 0 (length rows * 176)
          forM_ (zip [0..] rows) $ \(i, (u, ts)) -> do
            pokeUuidAt materialsPtr (i * 176) u
            forM_ (zip [0..] ts) $ \(j, t) -> pokeUuidAt materialsPtr (i * 176 + 16 + j * 16) t
          ok <- c_build (rawTex r) (fromIntegral (rawNT r)) (rawTC r)
                  (rawMat r) (fromIntegral (rawNM r)) (rawMC r) (fromIntegral n)
                  materialsPtr (fromIntegral (length rows)) dictOut refsOut offsOut idxOut sp
          if ok /= 1 then pure Nothing else do
            [uniqueN, outN, grew, kib] <- map fromIntegral <$> peekArray 4 sp
            dp <- peek dictOut; rp <- peek refsOut; op <- peek offsOut; ip <- peek idxOut
            dict <- V.generateM uniqueN $ \i ->
              LLUUID <$> BS.packCStringLen (castPtr (dp `plusPtr` (i * 16)), 16)
            contrib <- forM (zip [0..] lids) $ \(i, lid) -> do
              lo <- fromIntegral <$> peekElemOff op i
              hi <- fromIntegral <$> peekElemOff op (i + 1)
              us <- forM [lo .. hi - 1] $ \j -> do
                ix <- fromIntegral <$> peekElemOff ip j
                -- Force each copied value, so saved contributions retain only
                -- their UUIDs, never a thunk retaining the whole dictionary.
                let !u = dict V.! ix
                pure u
              pure (lid, us)
            counts <- forM [0 .. uniqueN - 1] $ \i -> do
              c <- fromIntegral <$> peekElemOff rp i
              let !u = dict V.! i
              pure (u, c)
            mats <- decodePool n (rawMat r) (rawNM r) (rawMC r)
            let !a = InfrAssets (Map.fromDistinctAscList contrib)
                       (Map.fromDistinctAscList (zip lids mats)) (Map.fromDistinctAscList counts)
            pure $ Just (a, outN, grew, kib)

data Totals = Totals !Int !Int !Int !Int -- calls, comparisons, mismatches, refused
{-# NOINLINE totalsRef #-}
totalsRef :: IORef Totals
totalsRef = unsafePerformIO $ newIORef (Totals 0 0 0 0)

{-# NOINLINE perfRef #-}
perfRef :: IORef (Int, String)
perfRef = unsafePerformIO $ newIORef (-1, "")

-- | Default-ON. Left is the legacy decoder's raw rows; the caller's original
-- texOf expression is retained verbatim for opt-out and fail-closed fallback.
-- Native/reference always share one asset capture and one material snapshot.
{-# INLINE collectInfrAssets #-}
collectInfrAssets :: Int -> [Word32] -> Map.Map LLUUID GLTFMatEntry
                  -> IO (Word64, Either Rows InfrAssets)
collectInfrAssets = runCollectInfrAssets

-- Keep the large oracle/witness body out of the app's monolithic simplifier;
-- the exported entry retains the repository's required INLINE wrapper.
{-# NOINLINE runCollectInfrAssets #-}
runCollectInfrAssets :: Int -> [Word32] -> Map.Map LLUUID GLTFMatEntry
                     -> IO (Word64, Either Rows InfrAssets)
runCollectInfrAssets frame lids materials = do
  Totals prev cmp mism refused <- readIORef totalsRef
  let pass = prev + 1
      check = enabled && (negctl || (oracleEvery > 0 && (pass == 1 || pass `mod` oracleEvery == 0)))
  when (pass == 1) $ do
    putStrLn $ "[COLLECT-INFR] " ++ (if enabled then "ON" else "OFF")
      ++ " env=OPENGIRL_COLLECT_INFR_PACK oracleEvery=" ++ show oracleEvery
      ++ " negctl=" ++ show negctl ++ " EPS=0 pin=PIN_RENDER kernel=FREE"
    hFlush stdout
  t0 <- getMonotonicTimeNSec
  withRaw lids $ \r -> do
    t1 <- getMonotonicTimeNSec
    got <- if enabled then build lids materials r else pure Nothing
    legacyRows <- case got of
      Nothing -> decodeRaw (length lids) r
      Just _ -> pure []
    t2 <- getMonotonicTimeNSec
    (bad, checkedRows) <- case got of
      Just (a, _, _, _) | check -> do
        rows <- decodeRaw (length lids) r
        let ref = legacy lids materials rows
            -- Force the REAL comparison first even in a negative-control leg.
            !realBad = a /= ref
            !negativeBad = negctl && a /= perturbReference ref
            !different = realBad || negativeBad
        putStrLn $ "[COLLECT-INFR-ORACLE] " ++ (if different then "DRIFT" else "PASS")
          ++ " f=" ++ show frame ++ " pass=" ++ show pass ++ " rows=" ++ show (length lids)
          ++ " unique=" ++ show (Map.size (iaRefs a)) ++ " EPS=0"
          ++ " real=" ++ show (fromEnum realBad) ++ " neg=" ++ show (fromEnum negativeBad)
        when different $ hPutStrLn stderr $ "[COLLECT-INFR-ORACLE] DRIFT f=" ++ show frame
          ++ (if negctl && not realBad then " NEGCTL expected" else " REAL: legacy fallback")
        hFlush stdout
        pure (different, if realBad then Just rows else Nothing)
      _ -> pure (False, Nothing)
    t3 <- getMonotonicTimeNSec
    let compared = case got of { Just _ -> check; _ -> False }
        fellBack = enabled && (case got of { Nothing -> True; _ -> False })
                   || case checkedRows of { Just _ -> True; _ -> False }
        cmp' = cmp + fromEnum compared
        mism' = mism + fromEnum bad
        refused' = refused + fromEnum fellBack
        (outN, uniqueN, grows, kib) = case got of
          Just (a, out, grow, cap) -> (out, Map.size (iaRefs a), grow + rawGrow r, cap)
          Nothing -> (0, 0, rawGrow r, 0)
        suffix = concatMap (\v -> ',' : showFFloat (Just 4) v "")
                   [ms t0 t1 - rawReadMs r, rawReadMs r, ms t1 t2, if compared then ms t2 t3 else 0]
              ++ concatMap ((',' :) . show) [rawNT r + rawNM r, outN, uniqueN, grows, 1 :: Int]
    writeIORef perfRef (frame, suffix)
    writeIORef totalsRef $! Totals pass cmp' mism' refused'
    when (pass == 1 || pass `mod` 8 == 0 || compared || bad || fellBack) $ do
      putStrLn $ "[COLLECT-INFR] f=" ++ show frame ++ " passes=" ++ show pass
        ++ " rows=" ++ show (length lids) ++ " raw=" ++ show (rawNT r + rawNM r)
        ++ " out=" ++ show outN ++ " unique=" ++ show uniqueN ++ " grows=" ++ show grows
        ++ " nativeKiB=" ++ show kib ++ " cmp=" ++ show cmp' ++ " mism=" ++ show mism'
        ++ " refused=" ++ show refused'
      hFlush stdout
    pure (rawGen r, case checkedRows of
      Just rows -> Left rows
      Nothing -> case got of { Just (a, _, _, _) -> Right a; Nothing -> Left legacyRows })

{-# INLINE collectInfrCsvHeader #-}
collectInfrCsvHeader :: String
collectInfrCsvHeader = ",colInfrPrepMs,colInfrReadMs,colInfrBuildMs,colInfrOracleMs,colInfrRawN,colInfrOutN,colInfrUniqueN,colInfrGrowN,colInfrPassN"

-- | Frame-keyed: cache-hit/non-swap frames report zeros, even when CSV logging
-- was disabled for an earlier swap. PIN_RENDER; never forces scene payloads.
{-# INLINE collectInfrCsv #-}
collectInfrCsv :: Int -> IO String
collectInfrCsv frame = do
  (f, suffix) <- readIORef perfRef
  pure $ if frame == f then suffix else ",0,0,0,0,0,0,0,0,0"
